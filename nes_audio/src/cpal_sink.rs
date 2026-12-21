//! cpal live audio sink.
//!
//! cpal is callback-pull: the device asks for interleaved samples on its own
//! thread. The emulation thread pushes 1024-sample mono chunks into a bounded
//! channel; the callback drains them, converts mono to the device channel
//! count, converts to the device sample format, and linearly resamples when
//! the device rate differs from [`AUDIO_SAMPLE_RATE`].

use crate::{AUDIO_CHUNK_SAMPLES, AUDIO_SAMPLE_RATE, LiveAudio};
use anyhow::{Context as _, Result};
use cpal::{
    Device, FromSample, Sample, SampleFormat, SizedSample, Stream, StreamConfig,
    SupportedStreamConfig, SupportedStreamConfigRange,
    traits::{DeviceTrait, HostTrait, StreamTrait},
};
use std::{
    collections::VecDeque,
    sync::{
        Arc,
        atomic::{AtomicBool, Ordering},
        mpsc::{self, Receiver, SyncSender},
    },
};

/// Half a second of audio in chunks: the queue-pressure budget.
const QUEUE_CHUNKS: usize = (AUDIO_SAMPLE_RATE as usize) / 2 / AUDIO_CHUNK_SAMPLES;

/// Live cpal output stream.
pub struct CpalAudioSink {
    /// Dropping the stream stops playback; the field only keeps it alive.
    _stream: Stream,
    tx: SyncSender<Vec<f32>>,
    /// Read by the audio callback; set by [`LiveAudio::set_muted`].
    muted: Arc<AtomicBool>,
}

impl CpalAudioSink {
    pub fn open() -> Result<Self> {
        let host = cpal::default_host();
        let device = host
            .default_output_device()
            .context("no default cpal output device")?;
        let config = choose_output_config(&device)?;
        let (tx, rx) = mpsc::sync_channel(QUEUE_CHUNKS);
        let muted = Arc::new(AtomicBool::new(false));
        let stream = build_stream(&device, &config, rx, Arc::clone(&muted))?;
        stream
            .play()
            .context("failed to start cpal output stream")?;
        Ok(Self {
            _stream: stream,
            tx,
            muted,
        })
    }
}

impl LiveAudio for CpalAudioSink {
    fn push(&mut self, chunk: &[f32]) {
        // A full queue means the device is behind: drop this chunk on queue
        // pressure. A disconnected receiver means the stream is gone; there
        // is nothing left to feed.
        let _ = self.tx.try_send(chunk.to_vec());
    }

    fn set_muted(&mut self, muted: bool) {
        self.muted.store(muted, Ordering::Relaxed);
    }
}

/// The device's default config, or a 44100 Hz variant when one is offered.
///
/// 44.1 kHz avoids resampling (the NES rate); among 44100-capable ranges we
/// prefer f32, then i16/u16, then the fewest channels.
fn choose_output_config(device: &Device) -> Result<SupportedStreamConfig> {
    let default = device
        .default_output_config()
        .context("failed to query cpal default output config")?;
    let ranges: Vec<SupportedStreamConfigRange> = device
        .supported_output_configs()
        .context("failed to query cpal output configs")?
        .collect();
    Ok(preferred_44100(&ranges).unwrap_or(default))
}

/// The best 44100 Hz config across `ranges`, if any range covers it.
fn preferred_44100(ranges: &[SupportedStreamConfigRange]) -> Option<SupportedStreamConfig> {
    ranges
        .iter()
        .filter(|range| is_supported_sample_format(range.sample_format()))
        .filter_map(|range| range.try_with_sample_rate(AUDIO_SAMPLE_RATE as u32))
        .min_by_key(|config| {
            (
                sample_format_rank(config.sample_format()),
                config.channels(),
            )
        })
}

/// Formats `build_stream` can drive; others fall back to the default config
/// (or a clear error there).
fn is_supported_sample_format(format: SampleFormat) -> bool {
    matches!(
        format,
        SampleFormat::I8
            | SampleFormat::I16
            | SampleFormat::I32
            | SampleFormat::I64
            | SampleFormat::U8
            | SampleFormat::U16
            | SampleFormat::U32
            | SampleFormat::U64
            | SampleFormat::F32
            | SampleFormat::F64
    )
}

fn sample_format_rank(format: SampleFormat) -> u8 {
    match format {
        SampleFormat::F32 => 0,
        SampleFormat::I16 => 1,
        SampleFormat::U16 => 2,
        _ => 3,
    }
}

fn build_stream(
    device: &Device,
    config: &SupportedStreamConfig,
    rx: Receiver<Vec<f32>>,
    muted: Arc<AtomicBool>,
) -> Result<Stream> {
    let stream_config = config.config();
    let error_callback = |error: cpal::Error| log::error!("cpal stream error: {error}");
    match config.sample_format() {
        SampleFormat::F32 => {
            build_typed_stream::<f32>(device, stream_config, rx, error_callback, muted)
        }
        SampleFormat::I16 => {
            build_typed_stream::<i16>(device, stream_config, rx, error_callback, muted)
        }
        SampleFormat::U16 => {
            build_typed_stream::<u16>(device, stream_config, rx, error_callback, muted)
        }
        SampleFormat::I8 => {
            build_typed_stream::<i8>(device, stream_config, rx, error_callback, muted)
        }
        SampleFormat::I32 => {
            build_typed_stream::<i32>(device, stream_config, rx, error_callback, muted)
        }
        SampleFormat::I64 => {
            build_typed_stream::<i64>(device, stream_config, rx, error_callback, muted)
        }
        SampleFormat::U8 => {
            build_typed_stream::<u8>(device, stream_config, rx, error_callback, muted)
        }
        SampleFormat::U32 => {
            build_typed_stream::<u32>(device, stream_config, rx, error_callback, muted)
        }
        SampleFormat::U64 => {
            build_typed_stream::<u64>(device, stream_config, rx, error_callback, muted)
        }
        SampleFormat::F64 => {
            build_typed_stream::<f64>(device, stream_config, rx, error_callback, muted)
        }
        other => anyhow::bail!("unsupported cpal sample format {other}"),
    }
}

fn build_typed_stream<T>(
    device: &Device,
    config: StreamConfig,
    rx: Receiver<Vec<f32>>,
    error_callback: impl FnMut(cpal::Error) + Send + 'static,
    muted: Arc<AtomicBool>,
) -> Result<Stream>
where
    T: SizedSample + FromSample<f32>,
{
    let channels = config.channels as usize;
    let mut feeder = SampleFeeder::new(rx, config.sample_rate);
    device
        .build_output_stream(
            config,
            move |data: &mut [T], _: &cpal::OutputCallbackInfo| {
                fill_output(data, channels, &mut feeder, muted.load(Ordering::Relaxed));
            },
            error_callback,
            None,
        )
        .context("failed to build cpal output stream")
}

/// Fill interleaved `data` from the mono feeder, duplicating each sample
/// across the device's channels.
fn fill_output<T>(data: &mut [T], channels: usize, feeder: &mut SampleFeeder, muted: bool)
where
    T: Sample + FromSample<f32>,
{
    for frame in data.chunks_mut(channels) {
        let sample = feeder.next_sample();
        // Still drain the feeder while muted: queued audio is discarded, so
        // unmuting resumes with fresh samples instead of a stale burst.
        let value = T::from_sample(if muted { 0.0 } else { sample });
        for sample in frame.iter_mut() {
            *sample = value;
        }
    }
}

/// Pulls mono f32 samples from the chunk channel, resampling when needed.
struct SampleFeeder {
    rx: Receiver<Vec<f32>>,
    current: Vec<f32>,
    offset: usize,
    /// Input samples per output sample; `None` when the device runs at 44.1 kHz.
    step: Option<f64>,
    /// Fractional position between `pending[0]` and `pending[1]`.
    pos: f64,
    /// Lookahead buffer used only when resampling.
    pending: VecDeque<f32>,
}

impl SampleFeeder {
    fn new(rx: Receiver<Vec<f32>>, device_rate: u32) -> Self {
        let step = (device_rate != AUDIO_SAMPLE_RATE as u32)
            .then(|| AUDIO_SAMPLE_RATE as f64 / device_rate as f64);
        Self {
            rx,
            current: Vec::new(),
            offset: 0,
            step,
            pos: 0.0,
            pending: VecDeque::new(),
        }
    }

    fn next_sample(&mut self) -> f32 {
        if self.step.is_some() {
            self.next_resampled()
        } else {
            self.next_raw().unwrap_or(0.0)
        }
    }

    /// Next input sample, or `None` while the device callback outruns the
    /// emulation thread (the caller fills silence).
    fn next_raw(&mut self) -> Option<f32> {
        loop {
            if let Some(sample) = self.current.get(self.offset) {
                self.offset += 1;
                return Some(*sample);
            }
            match self.rx.try_recv() {
                Ok(chunk) => {
                    self.current = chunk;
                    self.offset = 0;
                }
                Err(_) => return None,
            }
        }
    }

    fn next_resampled(&mut self) -> f32 {
        while self.pending.len() < 2 {
            match self.next_raw() {
                Some(sample) => self.pending.push_back(sample),
                None => break,
            }
        }
        let Some(&a) = self.pending.front() else {
            return 0.0;
        };
        let out = match self.pending.get(1) {
            Some(&b) => a + (b - a) * self.pos as f32,
            // At an exact sample position the next sample has zero weight, so
            // the last buffered sample is still exact.
            None if self.pos == 0.0 => a,
            // Otherwise wait for the next sample; silence covers the gap.
            None => return 0.0,
        };
        let step = match self.step {
            Some(step) => step,
            None => return self.next_raw().unwrap_or(0.0),
        };
        self.pos += step;
        while self.pos >= 1.0 {
            if self.pending.pop_front().is_some() {
                self.pos -= 1.0;
            } else {
                self.pos = 0.0;
                break;
            }
        }
        out
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use cpal::SupportedBufferSize;

    fn feeder_with(samples: &[f32], device_rate: u32) -> SampleFeeder {
        let (tx, rx) = mpsc::sync_channel(4);
        tx.send(samples.to_vec()).unwrap();
        SampleFeeder::new(rx, device_rate)
    }

    fn range(channels: u16, format: SampleFormat) -> SupportedStreamConfigRange {
        SupportedStreamConfigRange::new(
            channels,
            8000,
            192_000,
            SupportedBufferSize::Unknown,
            format,
        )
    }

    #[test]
    fn identity_rate_passes_samples_through() {
        let mut feeder = feeder_with(&[0.25, -0.5], AUDIO_SAMPLE_RATE as u32);
        assert_eq!(feeder.next_sample(), 0.25);
        assert_eq!(feeder.next_sample(), -0.5);
    }

    #[test]
    fn underrun_is_silence() {
        let (_tx, rx) = mpsc::sync_channel(1);
        let mut feeder = SampleFeeder::new(rx, AUDIO_SAMPLE_RATE as u32);
        assert_eq!(feeder.next_sample(), 0.0);
    }

    #[test]
    fn resamples_linearly_when_the_device_rate_differs() {
        // 88.2 kHz output means half an input sample per output sample.
        let mut feeder = feeder_with(&[0.0, 1.0, 2.0], 88_200);
        let out: Vec<f32> = (0..5).map(|_| feeder.next_sample()).collect();
        assert_eq!(out, vec![0.0, 0.5, 1.0, 1.5, 2.0]);
    }

    #[test]
    fn downsamples_by_skipping_consumed_lookahead() {
        // 22.05 kHz output means two input samples per output sample.
        let mut feeder = feeder_with(&[0.0, 1.0, 2.0, 3.0], 22_050);
        let out: Vec<f32> = (0..2).map(|_| feeder.next_sample()).collect();
        assert_eq!(out, vec![0.0, 2.0]);
    }

    #[test]
    fn mono_is_duplicated_across_every_channel() {
        let mut feeder = feeder_with(&[1.0, 2.0], AUDIO_SAMPLE_RATE as u32);
        let mut out = [0.0f32; 4];
        fill_output(&mut out, 2, &mut feeder, false);
        assert_eq!(out, [1.0, 1.0, 2.0, 2.0]);
    }

    #[test]
    fn muted_output_is_silence_but_still_drains_the_queue() {
        let mut feeder = feeder_with(&[1.0, 2.0], AUDIO_SAMPLE_RATE as u32);
        let mut out = [0.0f32; 2];
        fill_output(&mut out, 1, &mut feeder, true);
        assert_eq!(out, [0.0, 0.0]);
        assert_eq!(
            feeder.next_raw(),
            None,
            "muted playback consumed the queued samples"
        );
    }

    #[test]
    fn prefers_f32_over_channel_count_at_44100() {
        let ranges = [
            range(2, SampleFormat::I16),
            range(2, SampleFormat::F32),
            range(1, SampleFormat::I16),
        ];
        let chosen = preferred_44100(&ranges).expect("44100 is supported");
        assert_eq!(chosen.sample_format(), SampleFormat::F32);
        assert_eq!(chosen.channels(), 2);
        assert_eq!(chosen.sample_rate(), AUDIO_SAMPLE_RATE as u32);
    }

    #[test]
    fn prefers_mono_among_equal_formats() {
        let ranges = [range(2, SampleFormat::F32), range(1, SampleFormat::F32)];
        let chosen = preferred_44100(&ranges).expect("44100 is supported");
        assert_eq!(chosen.channels(), 1);
    }

    #[test]
    fn falls_back_when_no_range_covers_44100() {
        let range = SupportedStreamConfigRange::new(
            2,
            48_000,
            192_000,
            SupportedBufferSize::Unknown,
            SampleFormat::F32,
        );
        assert_eq!(preferred_44100(&[range]), None);
    }

    #[test]
    fn skips_sample_formats_the_stream_cannot_build() {
        let range = range(1, SampleFormat::I24);
        assert_eq!(preferred_44100(&[range]), None);
    }
}
