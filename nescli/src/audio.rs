//! Audio sink selection and the CLI's per-frame audio driver.
//!
//! `--audio-out` picks one live sink (a cpal output stream or none);
//! [`NesAudioDriver`] owns the shared [`AudioOutput`] plus the recording
//! sender so every backend drains the frame at the same cadence.

use crate::recording_send::RecordingSendPolicy;
use anyhow::Result;
use nes_audio::{AUDIO_SAMPLE_RATE, AudioOutput};
use std::{cell::Cell, rc::Rc, sync::mpsc};

/// CLI audio sink. Single source for `--audio-out`.
#[derive(clap::ValueEnum, Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum AudioOut {
    /// cpal output stream (requires the `cpal` feature).
    #[default]
    Cpal,
    /// No live audio. `--output` recording keeps its track.
    None,
}

/// Unified audio driver: one optional live output plus the recording channel.
///
/// `None` live audio (`--audio-out none`) skips device initialization while
/// the `--output` ffmpeg track keeps flowing through `sample_buf`/
/// `send_policy`. Interactive mode passes `audio_tx = None`, movie mode its
/// recording channel. The fast-forward skip flag is shared with
/// `FastForwardState` via `Rc` because `NesMachine` exposes `render_mut()` but
/// no `audio_mut()`.
pub struct NesAudioDriver {
    live: Option<AudioOutput>,
    audio_tx: Option<mpsc::Sender<Vec<u8>>>,
    sample_buf: Vec<f32>,
    ff_skip: Rc<Cell<bool>>,
    send_policy: RecordingSendPolicy,
}

impl NesAudioDriver {
    pub fn new(
        live: Option<AudioOutput>,
        audio_tx: Option<mpsc::Sender<Vec<u8>>>,
        ff_skip: Rc<Cell<bool>>,
        trim_frames: u32,
    ) -> Self {
        Self {
            live,
            audio_tx,
            sample_buf: Vec::new(),
            ff_skip,
            send_policy: RecordingSendPolicy::new(trim_frames),
        }
    }

    pub fn push_samples(&mut self, samples: &[f32]) {
        if let Some(live) = self.live.as_mut() {
            live.push_samples(samples);
        }
        if self.audio_tx.is_some() {
            self.sample_buf.extend_from_slice(samples);
        }
    }

    pub fn flush_frame(&mut self) {
        if let Some(live) = self.live.as_mut() {
            live.flush_frame();
        }
        let send_audio = self.send_policy.should_send(self.ff_skip.get());
        if let Some(ref tx) = self.audio_tx {
            if !self.sample_buf.is_empty() && send_audio {
                let bytes: Vec<u8> = self
                    .sample_buf
                    .iter()
                    .flat_map(|s| s.to_le_bytes())
                    .collect();
                let _ = tx.send(bytes);
            }
            self.sample_buf.clear();
        }
    }
}

/// The driver-facing audio operations, forwarded to the inherent methods so
/// `FrameDriver` depends on the trait, not on this type.
impl crate::frame_driver::AudioSink for NesAudioDriver {
    fn push_samples(&mut self, samples: &[f32]) {
        NesAudioDriver::push_samples(self, samples);
    }

    fn flush_frame(&mut self) {
        NesAudioDriver::flush_frame(self);
    }
}

/// Open the live sink for `audio_out` and wire it into the shared driver.
pub fn create_audio_driver(
    audio_out: AudioOut,
    audio_tx: Option<mpsc::Sender<Vec<u8>>>,
    ff_skip: Rc<Cell<bool>>,
    trim_frames: u32,
) -> Result<NesAudioDriver> {
    let live: Option<AudioOutput> = match audio_out {
        AudioOut::None => None,
        AudioOut::Cpal => {
            #[cfg(feature = "cpal")]
            {
                Some(AudioOutput::new(Box::new(nes_audio::CpalAudioSink::open(
                    AUDIO_SAMPLE_RATE as u32,
                )?)))
            }
            #[cfg(not(feature = "cpal"))]
            {
                anyhow::bail!(
                    "built without cpal feature (audio_out={audio_out:?}); rebuild with --features cpal to use --audio-out cpal"
                )
            }
        }
    };
    Ok(NesAudioDriver::new(live, audio_tx, ff_skip, trim_frames))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn audio_out_defaults_to_cpal() {
        assert_eq!(AudioOut::default(), AudioOut::Cpal);
    }
}
