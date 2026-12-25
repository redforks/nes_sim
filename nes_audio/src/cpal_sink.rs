//! cpal live audio sink.
//!
//! cpal is callback-pull: the device asks for interleaved samples on its own
//! thread. The emulation thread pushes chunks into a bounded channel, either
//! 1024 mono samples or 1024 interleaved left/right frames depending on the
//! opened mode; the callback drains them, converts to the device channel
//! count, converts to the device sample format, and linearly resamples when
//! the device rate differs from the rate the caller feeds. The Stereo Widener
//! runs only in the mono-input mode; the Stereo APU Mix's stereo path bypasses
//! it.

use crate::{AUDIO_CHUNK_SAMPLES, LiveAudio, MIN_STEREO_WIDTH, clamp_stereo_width};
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
        atomic::{AtomicBool, AtomicU32, Ordering},
        mpsc::{self, Receiver, SyncSender},
    },
};

/// Half a second of audio in chunks at `device_rate`: the queue-pressure
/// budget, sized from the Device Sample Rate the stream actually opened at.
/// The chunks themselves carry samples at the input (APU) rate; only this
/// budget follows the opened device rate.
fn queue_chunks(device_rate: u32) -> usize {
    ((device_rate as usize) / 2 / AUDIO_CHUNK_SAMPLES).max(1)
}

/// One interleaved left/right frame as the feeder carries it.
type StereoFrame = [f32; 2];

/// One queued chunk tagged with the sink generation that pushed it.
///
/// A discard bumps the generation instead of reaching into the channel, so
/// the callback can drop chunks queued before it while chunks pushed
/// afterwards still play.
struct QueuedChunk {
    generation: u32,
    samples: Vec<f32>,
}

/// Delay of the widened copy, in milliseconds.
const WIDENER_DELAY_MS: f32 = 4.0;
/// Corner of the one-pole high-pass that keeps bass centered.
const WIDENER_HIGH_PASS_HZ: f32 = 400.0;

/// The playback settings the UI thread sets and the audio callback reads.
/// Grouped so the opener and the callback pass one value instead of a
/// growing parameter list.
#[derive(Clone)]
struct PlaybackControls {
    muted: Arc<AtomicBool>,
    stereo_width: Arc<AtomicU32>,
    /// Bumped by every discard; queued chunks carry the value they were
    /// pushed under, so the callback can tell stale audio from new.
    generation: Arc<AtomicU32>,
}

impl PlaybackControls {
    fn new() -> Self {
        Self {
            muted: Arc::new(AtomicBool::new(false)),
            stereo_width: Arc::new(AtomicU32::new(MIN_STEREO_WIDTH.to_bits())),
            generation: Arc::new(AtomicU32::new(0)),
        }
    }

    fn set_muted(&self, muted: bool) {
        self.muted.store(muted, Ordering::Relaxed);
    }

    fn set_stereo_width(&self, width: f32) {
        self.stereo_width
            .store(clamp_stereo_width(width).to_bits(), Ordering::Relaxed);
    }

    fn muted(&self) -> bool {
        self.muted.load(Ordering::Relaxed)
    }

    fn stereo_width(&self) -> f32 {
        f32::from_bits(self.stereo_width.load(Ordering::Relaxed))
    }

    /// Mark every chunk queued so far as stale. Mute and Stereo Width are
    /// separate settings and stay untouched.
    fn discard(&self) {
        self.generation.fetch_add(1, Ordering::Relaxed);
    }

    fn generation(&self) -> u32 {
        self.generation.load(Ordering::Relaxed)
    }

    fn generation_handle(&self) -> Arc<AtomicU32> {
        Arc::clone(&self.generation)
    }
}

/// Live cpal output stream.
pub struct CpalAudioSink {
    /// Dropping the stream stops playback; the field only keeps it alive.
    _stream: Stream,
    tx: SyncSender<QueuedChunk>,
    /// Whether the queue carries mono samples or interleaved left/right
    /// frames, decided when the stream is opened.
    input: InputMode,
    /// The playback settings shared with the audio callback.
    controls: PlaybackControls,
}

impl CpalAudioSink {
    /// Open the mono-preferring stream for a caller producing samples at
    /// `preferred_rate`.
    ///
    /// `preferred_rate` is the rate the caller feeds the sink at, and the
    /// **Device Sample Rate** the device-config choice tries first. When the
    /// device does not offer it the existing fallback applies: the device's
    /// default config, with linear resampling from `preferred_rate`.
    pub fn open(preferred_rate: u32) -> Result<Self> {
        Self::open_request(
            preferred_rate,
            ChannelRequest::MonoPreferred,
            InputMode::Mono,
        )
    }

    /// Open a stream that can carry the Stereo Widener's left/right pair: a
    /// two-channel config at `preferred_rate` when the device offers one,
    /// else its two-channel default. A device with no two-channel config
    /// fails instead of silently playing mono.
    pub fn open_stereo(preferred_rate: u32) -> Result<Self> {
        Self::open_request(preferred_rate, ChannelRequest::Stereo, InputMode::Mono)
    }

    /// Open the Stereo APU Mix path: the queue carries interleaved
    /// left/right frames and the widener is bypassed. One- and two-channel
    /// devices are both usable (two preferred); a one-channel device receives
    /// the `(L+R)/2` fold-down.
    pub fn open_stereo_mix(preferred_rate: u32) -> Result<Self> {
        Self::open_request(preferred_rate, ChannelRequest::StereoMix, InputMode::Stereo)
    }

    fn open_request(
        preferred_rate: u32,
        request: ChannelRequest,
        input: InputMode,
    ) -> Result<Self> {
        let host = cpal::default_host();
        let device = host
            .default_output_device()
            .context("no default cpal output device")?;
        let config = choose_output_config(&device, request, preferred_rate)?;
        let (tx, rx) = mpsc::sync_channel::<QueuedChunk>(queue_chunks(config.sample_rate()));
        let controls = PlaybackControls::new();
        let stream = build_stream(
            &device,
            &config,
            rx,
            preferred_rate,
            input,
            controls.clone(),
        )?;
        stream
            .play()
            .context("failed to start cpal output stream")?;
        Ok(Self {
            _stream: stream,
            tx,
            input,
            controls,
        })
    }
}

impl CpalAudioSink {
    /// Queue one chunk under the current generation. A full queue means the
    /// device is behind, so the newest chunk is dropped (queue pressure); a
    /// disconnected receiver means the stream is gone and there is nothing
    /// left to feed.
    fn enqueue(&mut self, samples: Vec<f32>) {
        let chunk = QueuedChunk {
            generation: self.controls.generation(),
            samples,
        };
        let _ = self.tx.try_send(chunk);
    }
}

impl LiveAudio for CpalAudioSink {
    fn push(&mut self, chunk: &[f32]) {
        let payload = match self.input {
            InputMode::Mono => chunk.to_vec(),
            // A mono push into a stereo-input stream duplicates each sample,
            // so the feeder still sees whole pairs.
            InputMode::Stereo => chunk.iter().flat_map(|&sample| [sample, sample]).collect(),
        };
        self.enqueue(payload);
    }

    fn push_stereo(&mut self, chunk: &[f32]) {
        let payload = match self.input {
            InputMode::Stereo => chunk.to_vec(),
            // A stereo push into a mono stream folds each pair down.
            InputMode::Mono => chunk
                .as_chunks::<2>()
                .0
                .iter()
                .map(|pair| (pair[0] + pair[1]) * 0.5)
                .collect(),
        };
        self.enqueue(payload);
    }

    fn set_muted(&mut self, muted: bool) {
        self.controls.set_muted(muted);
    }

    fn set_stereo_width(&mut self, width: f32) {
        self.controls.set_stereo_width(width);
    }

    fn discard(&mut self) {
        self.controls.discard();
    }
}

/// What the sink's sample queue carries.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum InputMode {
    /// One f32 per frame; the widener may expand it at the device.
    Mono,
    /// Interleaved left/right pairs from the Stereo APU Mix.
    Stereo,
}

impl InputMode {
    /// Interleaved samples per frame: 1 for mono, 2 for stereo.
    fn frame_len(self) -> usize {
        match self {
            Self::Mono => 1,
            Self::Stereo => 2,
        }
    }

    fn is_stereo(self) -> bool {
        self == Self::Stereo
    }
}

/// What the opener needs from the device's channel count.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum ChannelRequest {
    /// No stereo stage in play: keep the existing fewest-channels (mono)
    /// preference.
    MonoPreferred,
    /// The Stereo Widener is on: only a two-channel config can carry L/R.
    Stereo,
    /// The Stereo APU Mix is on: one channel folds `(L+R)/2`, two carry the
    /// pair, and two is preferred.
    StereoMix,
}

impl ChannelRequest {
    /// Whether a range with this channel count can serve the request.
    fn accepts(self, channels: u16) -> bool {
        match self {
            Self::MonoPreferred => true,
            Self::Stereo => channels == 2,
            Self::StereoMix => matches!(channels, 1 | 2),
        }
    }

    /// Tie-break among accepted ranges; lower wins. Only the Stereo APU Mix
    /// sees both one and two channels, and there two is the real stereo path
    /// while one is a fold-down fallback.
    fn channel_rank(self, channels: u16) -> u8 {
        match self {
            Self::StereoMix if channels == 2 => 0,
            Self::StereoMix => 1,
            // Fewest channels for the mono preference; the stereo request
            // only ever sees two.
            _ => channels as u8,
        }
    }

    /// Sort key for one accepted range. The Stereo APU Mix prefers the channel
    /// count before the sample format (two channels is a real pair, one is a
    /// fallback); every other request keeps the established format-first
    /// order.
    fn preference_key(self, config: &SupportedStreamConfig) -> (u8, u8) {
        let format = sample_format_rank(config.sample_format()).unwrap_or(u8::MAX);
        let channels = self.channel_rank(config.channels());
        match self {
            Self::StereoMix => (channels, format),
            _ => (format, channels),
        }
    }
}

/// The device's default config, or a variant at `preferred_rate` when one is
/// offered.
///
/// `preferred_rate` is the rate the caller feeds the sink at, so opening the
/// device there avoids resampling; among ranges covering it we prefer f32,
/// then i16/u16, then the request's channel preference (fewest for mono, the
/// two-channel pair for the Stereo APU Mix). The widener request never falls
/// back to a mono default: it fails, so the caller can report the device and
/// revert the toggle. The mix accepts a one- or two-channel default because
/// one channel can still fold down.
fn choose_output_config(
    device: &Device,
    request: ChannelRequest,
    preferred_rate: u32,
) -> Result<SupportedStreamConfig> {
    let default = device
        .default_output_config()
        .context("failed to query cpal default output config")?;
    let ranges: Vec<SupportedStreamConfigRange> = device
        .supported_output_configs()
        .context("failed to query cpal output configs")?
        .collect();
    if let Some(config) = preferred_config(&ranges, request, preferred_rate) {
        return Ok(config);
    }
    match request {
        ChannelRequest::MonoPreferred => Ok(default),
        ChannelRequest::Stereo if default.channels() == 2 => Ok(default),
        ChannelRequest::Stereo => anyhow::bail!(
            "no two-channel cpal output config (the default has {} channel{})",
            default.channels(),
            if default.channels() == 1 { "" } else { "s" }
        ),
        ChannelRequest::StereoMix if matches!(default.channels(), 1 | 2) => Ok(default),
        ChannelRequest::StereoMix => anyhow::bail!(
            "no one- or two-channel cpal output config (the default has {} channels)",
            default.channels()
        ),
    }
}

/// The best config at `rate` across `ranges` for `request`, if any range
/// covers it.
fn preferred_config(
    ranges: &[SupportedStreamConfigRange],
    request: ChannelRequest,
    rate: u32,
) -> Option<SupportedStreamConfig> {
    ranges
        .iter()
        .filter(|range| is_supported_sample_format(range.sample_format()))
        .filter(|range| request.accepts(range.channels()))
        .filter_map(|range| range.try_with_sample_rate(rate))
        .min_by_key(|config| request.preference_key(config))
}

/// Rank of a sample format `build_stream` can drive, best first; `None` for a
/// format it cannot. The one list of supported formats: the config choice and
/// the stream dispatch both read it.
fn sample_format_rank(format: SampleFormat) -> Option<u8> {
    match format {
        SampleFormat::F32 => Some(0),
        SampleFormat::I16 => Some(1),
        SampleFormat::U16 => Some(2),
        SampleFormat::I8
        | SampleFormat::I32
        | SampleFormat::I64
        | SampleFormat::U8
        | SampleFormat::U32
        | SampleFormat::U64
        | SampleFormat::F64 => Some(3),
        _ => None,
    }
}

/// Whether `build_stream` has an arm for `format`.
fn is_supported_sample_format(format: SampleFormat) -> bool {
    sample_format_rank(format).is_some()
}

fn build_stream(
    device: &Device,
    config: &SupportedStreamConfig,
    rx: Receiver<QueuedChunk>,
    preferred_rate: u32,
    input: InputMode,
    controls: PlaybackControls,
) -> Result<Stream> {
    let stream_config = config.config();
    let error_callback = |error: cpal::Error| log::error!("cpal stream error: {error}");
    // One arm per format the sink can drive, so the argument list is written
    // once instead of ten times.
    macro_rules! build {
        ($sample:ty) => {
            build_typed_stream::<$sample>(
                device,
                stream_config,
                rx,
                preferred_rate,
                input,
                error_callback,
                controls,
            )
        };
    }
    match config.sample_format() {
        SampleFormat::F32 => build!(f32),
        SampleFormat::I16 => build!(i16),
        SampleFormat::U16 => build!(u16),
        SampleFormat::I8 => build!(i8),
        SampleFormat::I32 => build!(i32),
        SampleFormat::I64 => build!(i64),
        SampleFormat::U8 => build!(u8),
        SampleFormat::U32 => build!(u32),
        SampleFormat::U64 => build!(u64),
        SampleFormat::F64 => build!(f64),
        other => anyhow::bail!("unsupported cpal sample format {other}"),
    }
}

/// The callback's per-stream state: the current playback settings plus the
/// widener's running delay/high-pass state.
struct PlaybackState {
    muted: bool,
    width: f32,
    widener: StereoWidener,
}

fn build_typed_stream<T>(
    device: &Device,
    config: StreamConfig,
    rx: Receiver<QueuedChunk>,
    preferred_rate: u32,
    input: InputMode,
    error_callback: impl FnMut(cpal::Error) + Send + 'static,
    controls: PlaybackControls,
) -> Result<Stream>
where
    T: SizedSample + FromSample<f32>,
{
    let channels = config.channels as usize;
    let mut feeder = SampleFeeder::with_generation(
        rx,
        preferred_rate,
        config.sample_rate,
        input,
        controls.generation_handle(),
    );
    // The delay length and high-pass coefficient depend on the device rate,
    // after resampling; allocate the delay line here, never in the callback.
    let mut state = PlaybackState {
        muted: false,
        width: MIN_STEREO_WIDTH,
        widener: StereoWidener::new(config.sample_rate),
    };
    device
        .build_output_stream(
            config,
            move |data: &mut [T], _: &cpal::OutputCallbackInfo| {
                state.muted = controls.muted();
                state.width = controls.stereo_width();
                fill_output(data, channels, &mut feeder, &mut state);
            },
            error_callback,
            None,
        )
        .context("failed to build cpal output stream")
}

/// Fill interleaved `data` from the feeder, widening mono into the first
/// channel pair or placing an already-interleaved stereo pair, then convert
/// to the device sample format.
///
/// One channel carries the mono sample, or the stereo fold-down
/// `(L+R)/2`. Two or more channels carry the left/right pair; any channel
/// past the pair is silent. A stereo feeder bypasses the widener (the Stereo
/// APU Mix has already placed the channels). Muted frames still pull the
/// feeder and advance the widener state, but every channel is written as
/// zero.
fn fill_output<T>(
    data: &mut [T],
    channels: usize,
    feeder: &mut SampleFeeder,
    state: &mut PlaybackState,
) where
    T: Sample + FromSample<f32>,
{
    for frame in data.chunks_mut(channels) {
        let input = feeder.next_frame();
        // Always run the widener on a stereo-capable mono frame, even while
        // muted: its delay line and high-pass state stay in step with the
        // stream, so unmuting resumes instead of replaying a stale burst.
        let (left, right) = if feeder.is_stereo() {
            (input[0].clamp(-1.0, 1.0), input[1].clamp(-1.0, 1.0))
        } else if channels >= 2 {
            let sample = input[0];
            let side = state.widener.next_side(sample);
            (
                (sample + state.width * side).clamp(-1.0, 1.0),
                (sample - state.width * side).clamp(-1.0, 1.0),
            )
        } else {
            let mono = input[0].clamp(-1.0, 1.0);
            (mono, mono)
        };
        for (channel, slot) in frame.iter_mut().enumerate() {
            let value = if state.muted {
                0.0
            } else if channels == 1 {
                (left + right) * 0.5
            } else if channel == 0 {
                left
            } else if channel == 1 {
                right
            } else {
                0.0
            };
            *slot = T::from_sample(value);
        }
    }
}

/// Complementary-comb stereo widener.
///
/// A delayed copy of the mono input is high-passed into a side signal `s`.
/// The left channel gets `x + width * s` and the right `x - width * s`, so the
/// mono sum stays `2x` and only the high-passed (non-bass) part is spread.
struct StereoWidener {
    /// Circular delay line, allocated once when the stream is built.
    delay: Vec<f32>,
    index: usize,
    /// One-pole high-pass coefficient for the device rate.
    high_pass_coeff: f32,
    high_pass_prev: f32,
    delayed_prev: f32,
}

impl StereoWidener {
    fn new(sample_rate: u32) -> Self {
        let rate = sample_rate.max(1) as f32;
        let delay_len = ((WIDENER_DELAY_MS / 1000.0) * rate).round().max(1.0) as usize;
        let high_pass_coeff =
            1.0 / (1.0 + 2.0 * std::f32::consts::PI * WIDENER_HIGH_PASS_HZ / rate);
        Self {
            delay: vec![0.0; delay_len],
            index: 0,
            high_pass_coeff,
            high_pass_prev: 0.0,
            delayed_prev: 0.0,
        }
    }

    /// Feed one mono sample, advance the delay/high-pass state and return
    /// the high-passed delayed side signal.
    fn next_side(&mut self, input: f32) -> f32 {
        let delayed = self.delay[self.index];
        self.delay[self.index] = input;
        self.index += 1;
        if self.index == self.delay.len() {
            self.index = 0;
        }
        let side = self.high_pass_coeff * (self.high_pass_prev + delayed - self.delayed_prev);
        self.high_pass_prev = side;
        self.delayed_prev = delayed;
        side
    }
}

/// Pulls f32 frames from the chunk channel, resampling when needed.
///
/// A frame is one sample for a mono stream or one interleaved left/right pair
/// for the Stereo APU Mix. Both sides of a pair share one resampling position
/// and step, so the pair stays aligned.
struct SampleFeeder {
    rx: Receiver<QueuedChunk>,
    current: Vec<f32>,
    offset: usize,
    /// What the queue carries: the one source of truth for the frame length.
    input: InputMode,
    /// Input samples per output sample; `None` when the input and the device
    /// run at the same rate.
    step: Option<f64>,
    /// Fractional position between `pending[0]` and `pending[1]`.
    pos: f64,
    /// Lookahead buffer used only when resampling.
    pending: VecDeque<StereoFrame>,
    /// The sink's discard generation, shared with the pushing side.
    generation: Arc<AtomicU32>,
    /// The generation `current`, `pending` and `pos` belong to.
    seen_generation: u32,
}

impl SampleFeeder {
    #[cfg(test)]
    fn new(rx: Receiver<QueuedChunk>, input_rate: u32, device_rate: u32) -> Self {
        Self::with_input(rx, input_rate, device_rate, InputMode::Mono)
    }

    #[cfg(test)]
    fn stereo(rx: Receiver<QueuedChunk>, input_rate: u32, device_rate: u32) -> Self {
        Self::with_input(rx, input_rate, device_rate, InputMode::Stereo)
    }

    #[cfg(test)]
    fn with_input(
        rx: Receiver<QueuedChunk>,
        input_rate: u32,
        device_rate: u32,
        input: InputMode,
    ) -> Self {
        Self::with_generation(
            rx,
            input_rate,
            device_rate,
            input,
            Arc::new(AtomicU32::new(0)),
        )
    }

    /// `input_rate` is the rate the queued samples were produced at (the APU
    /// Sample Rate); `device_rate` is the rate the opened stream runs at.
    fn with_generation(
        rx: Receiver<QueuedChunk>,
        input_rate: u32,
        device_rate: u32,
        input: InputMode,
        generation: Arc<AtomicU32>,
    ) -> Self {
        let input_rate = input_rate.max(1);
        let device_rate = device_rate.max(1);
        let step = (device_rate != input_rate).then_some(input_rate as f64 / device_rate as f64);
        let seen_generation = generation.load(Ordering::Relaxed);
        Self {
            rx,
            current: Vec::new(),
            offset: 0,
            input,
            step,
            pos: 0.0,
            pending: VecDeque::new(),
            generation,
            seen_generation,
        }
    }

    /// Take a new discard generation: audio staged under an older one is
    /// stale, so the partially played chunk and the resampler lookahead are
    /// dropped. A no-op while the generation is unchanged.
    fn adopt_generation(&mut self, generation: u32) {
        if generation == self.seen_generation {
            return;
        }
        self.seen_generation = generation;
        self.current.clear();
        self.offset = 0;
        self.pending.clear();
        self.pos = 0.0;
    }

    fn is_stereo(&self) -> bool {
        self.input.is_stereo()
    }

    /// Next mono sample (the left component of the next frame).
    #[cfg(test)]
    fn next_sample(&mut self) -> f32 {
        self.next_frame()[0]
    }

    /// Next frame as `[left, right]`; a mono stream repeats its sample.
    fn next_frame(&mut self) -> StereoFrame {
        self.adopt_generation(self.generation.load(Ordering::Relaxed));
        if self.step.is_some() {
            self.next_resampled()
        } else {
            self.next_raw_frame().unwrap_or([0.0; 2])
        }
    }

    /// Next input frame, or `None` while the device callback outruns the
    /// emulation thread (the caller fills silence).
    fn next_raw_frame(&mut self) -> Option<StereoFrame> {
        loop {
            if self.offset < self.current.len() {
                if self.input.frame_len() == 2 && self.offset + 1 < self.current.len() {
                    let frame = [self.current[self.offset], self.current[self.offset + 1]];
                    self.offset += 2;
                    return Some(frame);
                }
                // Mono, or a dangling sample at the end of a stereo chunk:
                // carry it on both sides so nothing is dropped.
                let sample = self.current[self.offset];
                self.offset += 1;
                return Some([sample, sample]);
            }
            match self.rx.try_recv() {
                Ok(chunk) => {
                    // Queued before the latest discard: stale, never played.
                    if chunk.generation < self.seen_generation {
                        continue;
                    }
                    self.adopt_generation(chunk.generation);
                    self.current = chunk.samples;
                    self.offset = 0;
                }
                Err(_) => return None,
            }
        }
    }

    fn next_resampled(&mut self) -> StereoFrame {
        while self.pending.len() < 2 {
            match self.next_raw_frame() {
                Some(frame) => self.pending.push_back(frame),
                None => break,
            }
        }
        let Some(&a) = self.pending.front() else {
            return [0.0; 2];
        };
        let out = match self.pending.get(1) {
            Some(&b) => [
                a[0] + (b[0] - a[0]) * self.pos as f32,
                a[1] + (b[1] - a[1]) * self.pos as f32,
            ],
            // At an exact sample position the next sample has zero weight, so
            // the last buffered sample is still exact.
            None if self.pos == 0.0 => a,
            // Otherwise wait for the next sample; silence covers the gap.
            None => return [0.0; 2],
        };
        let step = match self.step {
            Some(step) => step,
            None => return self.next_raw_frame().unwrap_or([0.0; 2]),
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

    /// Next raw mono sample (for tests that assert queue draining).
    #[cfg(test)]
    fn next_raw(&mut self) -> Option<f32> {
        self.next_raw_frame().map(|frame| frame[0])
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use cpal::SupportedBufferSize;

    /// The rates a caller may ask for: the APU Sample Rate choices.
    const RATES: [u32; 6] = [11_025, 22_050, 32_000, 44_100, 48_000, 96_000];

    fn queued(generation: u32, samples: &[f32]) -> QueuedChunk {
        QueuedChunk {
            generation,
            samples: samples.to_vec(),
        }
    }

    /// The default input rate: what the core APU produces.
    const RATE: u32 = crate::AUDIO_SAMPLE_RATE;

    fn feeder_with(samples: &[f32], device_rate: u32) -> SampleFeeder {
        feeder_at(samples, RATE, device_rate)
    }

    fn feeder_at(samples: &[f32], input_rate: u32, device_rate: u32) -> SampleFeeder {
        let (tx, rx) = mpsc::sync_channel(4);
        tx.send(queued(0, samples)).unwrap();
        SampleFeeder::new(rx, input_rate, device_rate)
    }

    fn stereo_feeder_with(samples: &[f32], device_rate: u32) -> SampleFeeder {
        stereo_feeder_at(samples, RATE, device_rate)
    }

    fn stereo_feeder_at(samples: &[f32], input_rate: u32, device_rate: u32) -> SampleFeeder {
        let (tx, rx) = mpsc::sync_channel(4);
        tx.send(queued(0, samples)).unwrap();
        SampleFeeder::stereo(rx, input_rate, device_rate)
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
        for rate in RATES {
            let mut feeder = feeder_at(&[0.25, -0.5], rate, rate);
            assert_eq!(feeder.next_sample(), 0.25, "rate {rate}");
            assert_eq!(feeder.next_sample(), -0.5, "rate {rate}");
        }
    }

    #[test]
    fn discard_drops_queued_chunks_and_later_chunks_play() {
        let generation = Arc::new(AtomicU32::new(0));
        let (tx, rx) = mpsc::sync_channel(4);
        tx.send(queued(0, &[1.0, 2.0])).unwrap();
        tx.send(queued(0, &[3.0, 4.0])).unwrap();
        let mut feeder =
            SampleFeeder::with_generation(rx, RATE, RATE, InputMode::Mono, generation.clone());
        assert_eq!(feeder.next_sample(), 1.0);

        generation.fetch_add(1, Ordering::Relaxed);
        tx.send(queued(1, &[5.0, 6.0])).unwrap();

        assert_eq!(feeder.next_sample(), 5.0, "the staged tail was dropped");
        assert_eq!(
            feeder.next_sample(),
            6.0,
            "the chunk queued before the discard was dropped, the later one played"
        );
        assert_eq!(feeder.next_raw(), None);
    }

    #[test]
    fn discard_clears_the_resampler_lookahead() {
        for rate in RATES {
            let generation = Arc::new(AtomicU32::new(0));
            let (tx, rx) = mpsc::sync_channel(4);
            tx.send(queued(0, &[0.0, 1.0, 2.0])).unwrap();
            let mut feeder = SampleFeeder::with_generation(
                rx,
                rate,
                rate * 2,
                InputMode::Mono,
                generation.clone(),
            );
            assert_eq!(
                feeder.next_sample(),
                0.0,
                "interpolated with the lookahead at {rate}"
            );

            generation.fetch_add(1, Ordering::Relaxed);

            assert_eq!(
                feeder.next_sample(),
                0.0,
                "the stale lookahead frame must not interpolate into the next output at {rate}"
            );
        }
    }

    #[test]
    fn underrun_is_silence() {
        for rate in RATES {
            let (_tx, rx) = mpsc::sync_channel(1);
            let mut feeder = SampleFeeder::new(rx, rate, rate);
            assert_eq!(feeder.next_sample(), 0.0, "rate {rate}");
        }
    }

    #[test]
    fn resamples_linearly_when_the_device_rate_differs() {
        // Twice the input rate means half an input sample per output sample.
        for rate in RATES {
            let mut feeder = feeder_at(&[0.0, 1.0, 2.0], rate, rate * 2);
            let out: Vec<f32> = (0..5).map(|_| feeder.next_sample()).collect();
            assert_eq!(out, vec![0.0, 0.5, 1.0, 1.5, 2.0], "rate {rate}");
        }
    }

    #[test]
    fn downsamples_by_skipping_consumed_lookahead() {
        // Half the input rate means two input samples per output sample.
        for rate in RATES.into_iter().filter(|rate| rate % 2 == 0) {
            let mut feeder = feeder_at(&[0.0, 1.0, 2.0, 3.0], rate, rate / 2);
            let out: Vec<f32> = (0..2).map(|_| feeder.next_sample()).collect();
            assert_eq!(out, vec![0.0, 2.0], "rate {rate}");
        }
    }

    #[test]
    fn stereo_frames_keep_their_pair_aligned_through_resampling() {
        // Twice the input rate: half an input frame per output frame. Both
        // sides interpolate at the same position, so the difference inside
        // each pair stays constant (here 1.0) at every step.
        for rate in RATES {
            let mut feeder = stereo_feeder_at(&[0.0, 1.0, 2.0, 3.0], rate, rate * 2);
            let out: Vec<[f32; 2]> = (0..3).map(|_| feeder.next_frame()).collect();
            assert_eq!(out, [[0.0, 1.0], [1.0, 2.0], [2.0, 3.0]], "rate {rate}");
        }
    }

    #[test]
    fn a_one_channel_device_folds_a_stereo_pair_to_its_average() {
        let mut feeder = stereo_feeder_with(&[0.5, -0.25], RATE);
        let mut state = playback_state(1.0);
        let mut out = [0.0f32; 1];
        fill_output(&mut out, 1, &mut feeder, &mut state);
        assert_eq!(out, [0.125]);
    }

    #[test]
    fn a_stereo_device_gets_the_pair_on_its_first_two_channels() {
        let mut feeder = stereo_feeder_with(&[0.25, -0.5, 0.75, -0.25], RATE);
        let mut state = playback_state(1.0);
        let mut out = [0.0f32; 12];
        fill_output(&mut out, 6, &mut feeder, &mut state);
        assert_eq!(
            out,
            [
                0.25, -0.5, 0.0, 0.0, 0.0, 0.0, 0.75, -0.25, 0.0, 0.0, 0.0, 0.0
            ]
        );
    }

    #[test]
    fn stereo_input_bypasses_the_widener() {
        // With full width a mono feeder would spread these samples; the
        // already-placed pair must pass through untouched (both in range).
        let input = [0.5, 0.25, -0.5, -0.25, 0.5, 0.25];
        let mut feeder = stereo_feeder_with(&input, RATE);
        let mut state = playback_state(1.0);
        let mut out = vec![0.0f32; input.len()];
        fill_output(&mut out, 2, &mut feeder, &mut state);
        assert_eq!(out.as_slice(), input.as_slice());
    }

    #[test]
    fn muted_stereo_output_is_silence_but_still_drains_the_queue() {
        let mut feeder = stereo_feeder_with(&[1.0, 2.0], RATE);
        let mut state = playback_state(0.0);
        state.muted = true;
        let mut out = [0.0f32; 2];
        fill_output(&mut out, 2, &mut feeder, &mut state);
        assert_eq!(out, [0.0, 0.0]);
        assert_eq!(
            feeder.next_raw(),
            None,
            "muted playback consumed the frames"
        );
    }

    fn widener() -> StereoWidener {
        StereoWidener::new(RATE)
    }

    fn playback_state(width: f32) -> PlaybackState {
        PlaybackState {
            muted: false,
            width,
            widener: widener(),
        }
    }

    fn render(samples: &[f32], channels: usize, width: f32) -> Vec<f32> {
        let mut feeder = feeder_with(samples, RATE);
        let mut state = playback_state(width);
        let mut out = vec![0.0f32; samples.len() * channels];
        fill_output(&mut out, channels, &mut feeder, &mut state);
        out
    }

    #[test]
    fn width_zero_is_bit_identical_for_in_range_mono_on_a_stereo_device() {
        // The acceptance criterion is narrowed to in-range input on a
        // two-channel device: the clamp and the explicit channel mapping own
        // the out-of-range and multi-channel cases (see the tests below).
        let mut feeder = feeder_with(&[0.25, -0.5], RATE);
        let mut state = playback_state(0.0);
        let mut out = [0.0f32; 4];
        fill_output(&mut out, 2, &mut feeder, &mut state);
        assert_eq!(out, [0.25, 0.25, -0.5, -0.5]);
    }

    #[test]
    fn positive_width_makes_left_and_right_differ() {
        let input: Vec<f32> = (0..512)
            .map(|i| if i % 2 == 0 { 0.5 } else { -0.5 })
            .collect();
        let out = render(&input, 2, 1.0);
        assert!(
            out.chunks(2).skip(200).any(|pair| pair[0] != pair[1]),
            "the widened channels are identical"
        );
    }

    #[test]
    fn the_mono_sum_is_twice_the_input_for_non_clipping_signal() {
        // Alternating +/-0.1 never reaches the clamp, so L + R == 2x exactly
        // up to float rounding.
        let input: Vec<f32> = (0..512)
            .map(|i| if i % 2 == 0 { 0.1 } else { -0.1 })
            .collect();
        let out = render(&input, 2, 1.0);
        for (frame, pair) in out.chunks(2).enumerate() {
            let sum = pair[0] + pair[1];
            assert!(
                (sum - 2.0 * input[frame]).abs() < 1e-6,
                "frame {frame}: L + R = {sum}, expected {}",
                2.0 * input[frame]
            );
        }
    }

    #[test]
    fn a_constant_input_stays_centered() {
        // The one-pole high-pass removes DC, so a steady level leaves both
        // channels equal and unshifted once the delay line has settled.
        let out = render(&[0.5; 600], 2, 1.0);
        for pair in out.chunks(2).skip(400) {
            assert!((pair[0] - pair[1]).abs() < 1e-3, "not centered: {pair:?}");
            assert!((pair[0] - 0.5).abs() < 1e-3, "level shifted: {pair:?}");
        }
    }

    #[test]
    fn each_channel_is_clamped_to_the_unit_range() {
        let mut feeder = feeder_with(&[2.0, -2.0], RATE);
        let mut state = playback_state(0.0);
        let mut out = [0.0f32; 4];
        fill_output(&mut out, 2, &mut feeder, &mut state);
        assert_eq!(out, [1.0, 1.0, -1.0, -1.0]);
    }

    #[test]
    fn a_mono_device_bypasses_the_widener() {
        let mut feeder = feeder_with(&[0.5, -0.25], RATE);
        let mut state = playback_state(1.0);
        let mut out = [0.0f32; 2];
        fill_output(&mut out, 1, &mut feeder, &mut state);
        assert_eq!(out, [0.5, -0.25]);
    }

    #[test]
    fn a_multi_channel_device_fills_only_the_first_pair() {
        // At width 0 the old sink copied the mono sample into every channel;
        // the explicit channel-mapping rule wins: only the first pair carries
        // audio and the remaining channels stay silent.
        let mut feeder = feeder_with(&[0.5, -0.5], RATE);
        let mut state = playback_state(0.0);
        let mut out = [0.0f32; 8];
        fill_output(&mut out, 4, &mut feeder, &mut state);
        assert_eq!(out, [0.5, 0.5, 0.0, 0.0, -0.5, -0.5, 0.0, 0.0]);
    }

    #[test]
    fn muted_output_is_silence_but_still_drains_the_queue() {
        let mut feeder = feeder_with(&[1.0, 2.0], RATE);
        let mut state = playback_state(0.0);
        state.muted = true;
        let mut out = [0.0f32; 2];
        fill_output(&mut out, 1, &mut feeder, &mut state);
        assert_eq!(out, [0.0, 0.0]);
        assert_eq!(
            feeder.next_raw(),
            None,
            "muted playback consumed the queued samples"
        );
    }

    /// The unmuted tail after a muted block of `delay` frames, run twice:
    /// once letting the muted frames advance the widener, once draining the
    /// same samples without touching it. The impulse echo is only consumed in
    /// the first run, so the second must replay it.
    fn after_muted_block(advance_while_muted: bool) -> Vec<f32> {
        let delay = widener().delay.len();
        // One impulse followed by silence.
        let mut samples = vec![0.0; 3 * delay];
        samples[0] = 1.0;
        let mut feeder = feeder_with(&samples, RATE);
        let mut state = playback_state(1.0);

        // Just short of the echo: it is still at the head of the delay line.
        let mut before = vec![0.0f32; delay * 2];
        fill_output(&mut before, 2, &mut feeder, &mut state);

        if advance_while_muted {
            state.muted = true;
            let mut muted = vec![0.0f32; delay * 2];
            fill_output(&mut muted, 2, &mut feeder, &mut state);
            state.muted = false;
        } else {
            // What the next block would see if muted frames skipped the
            // widener: the feeder drains but its state stands still.
            for _ in 0..delay {
                let _ = feeder.next_sample();
            }
        }

        let mut after = vec![0.0f32; delay * 2];
        fill_output(&mut after, 2, &mut feeder, &mut state);
        after
    }

    #[test]
    fn muting_still_advances_the_widener_state() {
        let advanced = after_muted_block(true);
        let control = after_muted_block(false);

        assert!(
            advanced.iter().all(|value| value.abs() < 0.01),
            "the muted echo replayed after unmuting: {advanced:?}"
        );
        assert!(
            control.iter().any(|value| value.abs() > 0.5),
            "the control must replay the echo, so the test can fail: {control:?}"
        );
    }

    #[test]
    fn the_delay_follows_the_device_sample_rate() {
        // The comb delay is 4 ms measured at the device rate, after
        // resampling: 176 samples at 44.1 kHz, 192 at 48 kHz, and so on.
        let echo_at = |rate: u32| {
            let mut widener = StereoWidener::new(rate);
            (0..1000)
                .find(|&n| widener.next_side(if n == 0 { 1.0 } else { 0.0 }) != 0.0)
                .expect("the delayed impulse returns")
        };
        assert_eq!(echo_at(44_100), 176);
        assert_eq!(echo_at(48_000), 192);
        for rate in RATES {
            let expected = ((WIDENER_DELAY_MS / 1000.0) * rate as f32).round().max(1.0) as usize;
            assert_eq!(echo_at(rate), expected, "rate {rate}");
        }
    }

    #[test]
    fn a_constant_signal_survives_every_rate_pair() {
        // Linear interpolation of a constant is exact at any ratio, so this
        // pins the resampling position math across every input/device pair.
        for input_rate in RATES {
            for device_rate in RATES {
                let mut feeder = feeder_at(&[1.0; 1024], input_rate, device_rate);
                for n in 0..64 {
                    assert!(
                        (feeder.next_sample() - 1.0).abs() < 1e-6,
                        "{input_rate} -> {device_rate} at output {n}"
                    );
                }
            }
        }
    }

    #[test]
    fn the_queue_holds_about_half_a_second_at_the_opened_device_rate() {
        // Worked values: half a second in 1024-sample chunks, rounded down.
        assert_eq!(queue_chunks(11_025), 5);
        assert_eq!(queue_chunks(44_100), 21);
        assert_eq!(queue_chunks(48_000), 23);
        assert_eq!(queue_chunks(96_000), 46);
        for rate in RATES {
            let held = queue_chunks(rate) * AUDIO_CHUNK_SAMPLES;
            assert!(
                held <= rate as usize / 2,
                "rate {rate} must not hold more than half a second"
            );
            assert!(
                rate as usize / 2 - held < AUDIO_CHUNK_SAMPLES,
                "rate {rate} holds about half a second"
            );
        }
    }

    #[test]
    fn prefers_f32_over_channel_count_at_every_rate() {
        let ranges = [
            range(2, SampleFormat::I16),
            range(2, SampleFormat::F32),
            range(1, SampleFormat::I16),
        ];
        for rate in RATES {
            let chosen = preferred_config(&ranges, ChannelRequest::MonoPreferred, rate)
                .unwrap_or_else(|| panic!("{rate} is supported"));
            assert_eq!(chosen.sample_format(), SampleFormat::F32, "rate {rate}");
            assert_eq!(chosen.channels(), 2, "rate {rate}");
            assert_eq!(chosen.sample_rate(), rate);
        }
    }

    #[test]
    fn prefers_mono_among_equal_formats() {
        let ranges = [range(2, SampleFormat::F32), range(1, SampleFormat::F32)];
        for rate in RATES {
            let chosen = preferred_config(&ranges, ChannelRequest::MonoPreferred, rate)
                .unwrap_or_else(|| panic!("{rate} is supported"));
            assert_eq!(chosen.channels(), 1, "rate {rate}");
        }
    }

    #[test]
    fn falls_back_when_no_range_covers_the_preferred_rate() {
        let range = SupportedStreamConfigRange::new(
            2,
            48_000,
            192_000,
            SupportedBufferSize::Unknown,
            SampleFormat::F32,
        );
        assert_eq!(
            preferred_config(&[range], ChannelRequest::MonoPreferred, 44_100),
            None
        );
        assert!(
            preferred_config(&[range], ChannelRequest::MonoPreferred, 48_000).is_some(),
            "the same range still covers the rate it declares"
        );
    }

    #[test]
    fn a_stereo_request_selects_the_two_channel_config() {
        let ranges = [
            range(1, SampleFormat::F32),
            range(6, SampleFormat::F32),
            range(2, SampleFormat::F32),
        ];
        for rate in RATES {
            let chosen = preferred_config(&ranges, ChannelRequest::Stereo, rate)
                .unwrap_or_else(|| panic!("{rate} stereo is supported"));
            assert_eq!(chosen.channels(), 2, "rate {rate}");
            assert_eq!(chosen.sample_rate(), rate);
        }
    }

    #[test]
    fn a_stereo_request_finds_no_config_among_mono_ranges() {
        let ranges = [range(1, SampleFormat::F32), range(1, SampleFormat::I16)];
        for rate in RATES {
            assert_eq!(
                preferred_config(&ranges, ChannelRequest::Stereo, rate),
                None
            );
        }
    }

    #[test]
    fn a_stereo_mix_request_prefers_two_channels_over_a_one_channel_fold_down() {
        let ranges = [range(1, SampleFormat::F32), range(2, SampleFormat::I16)];
        for rate in RATES {
            let chosen = preferred_config(&ranges, ChannelRequest::StereoMix, rate)
                .unwrap_or_else(|| panic!("{rate} is supported"));
            assert_eq!(
                chosen.channels(),
                2,
                "the real stereo pair wins over the mono fold-down at {rate}, even at a worse format"
            );
        }
    }

    #[test]
    fn a_stereo_mix_request_accepts_a_one_channel_device() {
        let ranges = [range(1, SampleFormat::F32)];
        for rate in RATES {
            let chosen = preferred_config(&ranges, ChannelRequest::StereoMix, rate)
                .unwrap_or_else(|| panic!("one channel can fold down at {rate}"));
            assert_eq!(chosen.channels(), 1);
        }
    }

    #[test]
    fn a_stereo_mix_request_rejects_more_than_two_channels() {
        let ranges = [range(6, SampleFormat::F32)];
        for rate in RATES {
            assert_eq!(
                preferred_config(&ranges, ChannelRequest::StereoMix, rate),
                None
            );
        }
    }

    #[test]
    fn a_stereo_request_still_prefers_f32_among_two_channel_ranges() {
        let ranges = [range(2, SampleFormat::I16), range(2, SampleFormat::F32)];
        for rate in RATES {
            let chosen = preferred_config(&ranges, ChannelRequest::Stereo, rate)
                .unwrap_or_else(|| panic!("{rate} stereo is supported"));
            assert_eq!(chosen.sample_format(), SampleFormat::F32);
        }
    }

    #[test]
    fn skips_sample_formats_the_stream_cannot_build() {
        let range = range(1, SampleFormat::I24);
        for rate in RATES {
            assert_eq!(
                preferred_config(&[range], ChannelRequest::MonoPreferred, rate),
                None
            );
        }
    }
}
