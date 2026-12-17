//! Audio sink selection and the shared per-frame audio driver.
//!
//! `--audio-out` picks one live sink (an SDL audio queue, a cpal output
//! stream, or none); [`NesAudioDriver`] owns chunking and the recording
//! sender so every backend drains the frame at the same cadence.

use crate::recording_send::RecordingSendPolicy;
use anyhow::Result;
use nes_core::audio_chunk::ChunkedAudioPush;
use std::{cell::Cell, rc::Rc, sync::mpsc};

/// Live audio output a backend feeds, one chunk at a time.
///
/// Implemented by the SDL queue and the cpal stream; the driver only sees
/// this seam, so chunking and recording policy stay backend-independent.
pub trait LiveAudio {
    fn push(&mut self, chunk: &[f32]);
}

/// CLI audio sink. Single source for `--audio-out`.
#[derive(clap::ValueEnum, Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum AudioOut {
    /// SDL2 audio queue (current behavior).
    #[default]
    Sdl,
    /// cpal output stream (requires the `cpal` feature).
    Cpal,
    /// No live audio. `--output` recording keeps its track.
    None,
}

/// The core sample rate every live sink consumes.
#[cfg_attr(not(any(feature = "sdl", feature = "cpal")), allow(dead_code))]
pub const AUDIO_SAMPLE_RATE: i32 = nes_core::nes::apu::Apu::SAMPLE_RATE as i32;
/// Shared desktop chunk cadence, re-exported for the backends.
#[cfg_attr(not(any(feature = "sdl", feature = "cpal")), allow(unused_imports))]
pub use nes_core::audio_chunk::AUDIO_CHUNK_SAMPLES;

/// SDL queue pressure threshold: half a second of mono f32 audio.
#[cfg(feature = "sdl")]
const SDL_AUDIO_MAX_QUEUED_BYTES: u32 = (AUDIO_SAMPLE_RATE as u32) * 4 / 2;

/// Unified audio driver: one optional live sink plus the recording channel.
///
/// `None` live audio (`--audio-out none`) skips device initialization while
/// the `--output` ffmpeg track keeps flowing through `sample_buf`/
/// `send_policy`. Interactive mode passes `audio_tx = None`, movie mode its
/// recording channel. The fast-forward skip flag is shared with
/// `FastForwardState` via `Rc` because `NesMachine` exposes `render_mut()` but
/// no `audio_mut()`.
pub struct NesAudioDriver {
    live: Option<Box<dyn LiveAudio>>,
    chunker: ChunkedAudioPush,
    audio_tx: Option<mpsc::Sender<Vec<u8>>>,
    sample_buf: Vec<f32>,
    ff_skip: Rc<Cell<bool>>,
    send_policy: RecordingSendPolicy,
}

impl NesAudioDriver {
    pub fn new(
        live: Option<Box<dyn LiveAudio>>,
        audio_tx: Option<mpsc::Sender<Vec<u8>>>,
        ff_skip: Rc<Cell<bool>>,
        trim_frames: u32,
    ) -> Self {
        Self {
            live,
            chunker: ChunkedAudioPush::new(),
            audio_tx,
            sample_buf: Vec::new(),
            ff_skip,
            send_policy: RecordingSendPolicy::new(trim_frames),
        }
    }

    pub fn push_samples(&mut self, samples: &[f32]) {
        if let Some(live) = self.live.as_mut() {
            self.chunker.push(samples, |chunk| live.push(chunk));
        }
        if self.audio_tx.is_some() {
            self.sample_buf.extend_from_slice(samples);
        }
    }

    pub fn flush_frame(&mut self) {
        if let Some(live) = self.live.as_mut() {
            self.chunker.flush(|chunk| live.push(chunk));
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
///
/// `sdl_context` is only needed by the SDL queue; a cpal run works with
/// `None`, including builds without the SDL feature.
pub fn create_audio_driver(
    sdl_context: Option<&crate::sdl::SdlContext>,
    audio_out: AudioOut,
    audio_tx: Option<mpsc::Sender<Vec<u8>>>,
    ff_skip: Rc<Cell<bool>>,
    trim_frames: u32,
) -> Result<NesAudioDriver> {
    let _ = sdl_context;
    let live: Option<Box<dyn LiveAudio>> = match audio_out {
        AudioOut::None => None,
        AudioOut::Sdl => {
            #[cfg(feature = "sdl")]
            {
                let context = sdl_context
                    .ok_or_else(|| anyhow::anyhow!("SDL context missing for --audio-out sdl"))?;
                Some(Box::new(SdlAudioQueue::open(context)?))
            }
            #[cfg(not(feature = "sdl"))]
            {
                anyhow::bail!(
                    "built without sdl feature (audio_out={audio_out:?}); rebuild with --features sdl to use --audio-out sdl"
                )
            }
        }
        AudioOut::Cpal => {
            #[cfg(feature = "cpal")]
            {
                Some(Box::new(crate::cpal_audio::CpalAudioSink::open()?))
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

/// Live sink over the SDL audio queue.
#[cfg(feature = "sdl")]
struct SdlAudioQueue {
    queue: sdl2::audio::AudioQueue<f32>,
}

#[cfg(feature = "sdl")]
impl SdlAudioQueue {
    fn open(context: &sdl2::Sdl) -> Result<Self> {
        use sdl2::audio::AudioSpecDesired;
        let audio_subsystem = context.audio().map_err(|e| anyhow::anyhow!(e))?;
        let spec = AudioSpecDesired {
            freq: Some(AUDIO_SAMPLE_RATE),
            channels: Some(1),
            samples: Some(AUDIO_CHUNK_SAMPLES as u16),
        };
        let queue = audio_subsystem
            .open_queue::<f32, _>(None, &spec)
            .map_err(|e| anyhow::anyhow!(e))?;
        queue.resume();
        Ok(Self { queue })
    }
}

#[cfg(feature = "sdl")]
impl LiveAudio for SdlAudioQueue {
    fn push(&mut self, chunk: &[f32]) {
        if self.queue.size() >= SDL_AUDIO_MAX_QUEUED_BYTES {
            return;
        }
        self.queue
            .queue_audio(chunk)
            .expect("failed to queue SDL audio samples");
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn audio_out_defaults_to_sdl() {
        assert_eq!(AudioOut::default(), AudioOut::Sdl);
    }

    /// SDL chunks at the shared desktop cadence: the chunk size the queue
    /// threshold derives from is the 1024-sample playback cadence, so a
    /// change here must be a deliberate cross-sink decision. The rate
    /// itself stays at the `Apu::SAMPLE_RATE` associated path (#142).
    #[cfg(feature = "sdl")]
    #[test]
    fn sdl_chunks_at_the_shared_desktop_cadence() {
        assert_eq!(AUDIO_CHUNK_SAMPLES, 1024);
        assert_eq!(
            AUDIO_SAMPLE_RATE,
            nes_core::nes::apu::Apu::SAMPLE_RATE as i32
        );
        assert_eq!(
            SDL_AUDIO_MAX_QUEUED_BYTES,
            (AUDIO_SAMPLE_RATE as u32) * 4 / 2,
            "queue-pressure threshold stays a half-second of mono f32 audio"
        );
    }
}
