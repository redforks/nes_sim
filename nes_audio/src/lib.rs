//! Shared live audio output for the desktop front ends.
//!
//! [`AudioOutput`] owns the per-frame chunker and one [`LiveAudio`] sink, so
//! every front end drains a frame the same way: push the frame's samples,
//! then flush the partial tail. The cpal sink lives here behind the `cpal`
//! feature; the trait and the chunker compile without it.

use nes_core::audio_chunk::ChunkedAudioPush;

#[cfg(feature = "cpal")]
mod cpal_sink;
#[cfg(feature = "cpal")]
pub use cpal_sink::CpalAudioSink;

/// The core sample rate, and the rate existing front ends feed live sinks at.
/// A sink may be opened at another rate (see `CpalAudioSink::open`).
#[cfg_attr(not(feature = "cpal"), allow(dead_code))]
pub const AUDIO_SAMPLE_RATE: i32 = nes_core::nes::apu::Apu::SAMPLE_RATE as i32;

/// Bounds of the Stereo Width setting.
pub const MIN_STEREO_WIDTH: f32 = 0.0;
pub const MAX_STEREO_WIDTH: f32 = 1.0;

/// Default Stereo Width for the GUI setting. The sink itself starts at width
/// zero so front ends that never set it keep the plain mono duplication.
pub const DEFAULT_STEREO_WIDTH: f32 = 0.5;

/// Clamp a Stereo Width to the setting bounds.
///
/// A non-finite value (`NaN` or an infinity) collapses to
/// [`MIN_STEREO_WIDTH`], the no-widening width, so a corrupted setting can
/// never widen the image. One policy is shared by the GUI's load/repair path
/// and the sink's setter.
pub fn clamp_stereo_width(width: f32) -> f32 {
    if width.is_finite() {
        width.clamp(MIN_STEREO_WIDTH, MAX_STEREO_WIDTH)
    } else {
        MIN_STEREO_WIDTH
    }
}

/// Shared desktop chunk cadence, re-exported for the backends.
pub use nes_core::audio_chunk::AUDIO_CHUNK_SAMPLES;

/// Interleaved stereo samples per emitted chunk: one frame is one left/right
/// pair, so a chunk carries [`AUDIO_CHUNK_SAMPLES`] whole frames and never
/// splits a pair.
pub const AUDIO_STEREO_CHUNK_SAMPLES: usize = AUDIO_CHUNK_SAMPLES * 2;

/// Live audio output a backend feeds, one chunk at a time.
///
/// The cpal stream implements it; [`AudioOutput`] only sees this seam, so
/// chunking stays backend-independent and testable with a fake sink.
pub trait LiveAudio {
    fn push(&mut self, chunk: &[f32]);

    /// Push interleaved left/right frames. The default folds each pair to
    /// `(L+R)/2` and feeds the mono path, so a sink with no stereo stage still
    /// plays; the cpal sink overrides it to map the pair onto the device.
    fn push_stereo(&mut self, chunk: &[f32]) {
        let mut mono = [0.0f32; AUDIO_CHUNK_SAMPLES];
        for frames in chunk.chunks(AUDIO_STEREO_CHUNK_SAMPLES) {
            for (slot, pair) in mono.iter_mut().zip(frames.as_chunks::<2>().0) {
                *slot = (pair[0] + pair[1]) * 0.5;
            }
            let len = frames.len() / 2;
            self.push(&mono[..len]);
        }
    }

    /// Silence playback without stopping the stream. The default is a no-op
    /// for sinks that do not buffer; a buffered sink overrides it.
    fn set_muted(&mut self, _muted: bool) {}

    /// Set the Stereo Width applied to the live output. The default is a
    /// no-op for sinks without a stereo stage; the cpal sink overrides it.
    fn set_stereo_width(&mut self, _width: f32) {}

    /// Drop audio already queued for playback without reopening the stream.
    /// The default is a no-op for sinks that do not buffer; a buffered sink
    /// overrides it. It is independent of mute and Stereo Width, which keep
    /// their settings, and later pushes play normally.
    fn discard(&mut self) {}
}

/// Accumulates interleaved left/right samples and releases whole-frame
/// chunks. The staging length is always even because every push carries
/// whole pairs and the chunk size is even, so an emitted chunk never splits
/// a pair.
#[derive(Debug, Default, Clone)]
struct ChunkedStereoPush {
    staging: Vec<f32>,
}

impl ChunkedStereoPush {
    fn new() -> Self {
        Self {
            staging: Vec::with_capacity(AUDIO_STEREO_CHUNK_SAMPLES),
        }
    }

    /// Append interleaved frames, emitting every full chunk in order.
    /// A trailing partial chunk stays staged.
    fn push(&mut self, samples: &[f32], mut emit: impl FnMut(&[f32])) {
        // Only whole pairs join the staging buffer; a dangling sample can
        // never shift later pairs by one.
        let whole = samples.len() / 2 * 2;
        self.staging.extend_from_slice(&samples[..whole]);
        let full = self.staging.len() / AUDIO_STEREO_CHUNK_SAMPLES * AUDIO_STEREO_CHUNK_SAMPLES;
        for chunk in self.staging[..full]
            .as_chunks::<AUDIO_STEREO_CHUNK_SAMPLES>()
            .0
        {
            emit(chunk);
        }
        self.staging.drain(..full);
    }

    /// Release the staged partial tail, if any.
    fn flush(&mut self, mut emit: impl FnMut(&[f32])) {
        if !self.staging.is_empty() {
            emit(&self.staging);
            self.staging.clear();
        }
    }
}

/// One live sink fed at the shared desktop chunk cadence.
///
/// Owns the chunker so every front end pushes frame samples and flushes the
/// frame tail the same way.
pub struct AudioOutput {
    sink: Box<dyn LiveAudio>,
    chunker: ChunkedAudioPush,
    stereo_chunker: ChunkedStereoPush,
}

impl AudioOutput {
    pub fn new(sink: Box<dyn LiveAudio>) -> Self {
        Self {
            sink,
            chunker: ChunkedAudioPush::new(),
            stereo_chunker: ChunkedStereoPush::new(),
        }
    }

    /// Feed one frame's mono samples; full 1024-sample chunks go to the sink
    /// in order and a partial tail stays staged.
    pub fn push_samples(&mut self, samples: &[f32]) {
        let Self { sink, chunker, .. } = self;
        chunker.push(samples, |chunk| sink.push(chunk));
    }

    /// Release the staged partial tail at frame end. No-op when the frame
    /// ended on a chunk boundary.
    pub fn flush_frame(&mut self) {
        let Self { sink, chunker, .. } = self;
        chunker.flush(|chunk| sink.push(chunk));
    }

    /// Feed one frame's interleaved left/right samples; chunks are whole
    /// frames, so a pair never splits, and a partial tail stays staged.
    pub fn push_stereo_samples(&mut self, samples: &[f32]) {
        let Self {
            sink,
            stereo_chunker,
            ..
        } = self;
        stereo_chunker.push(samples, |chunk| sink.push_stereo(chunk));
    }

    /// Release the staged stereo tail at frame end.
    pub fn flush_stereo_frame(&mut self) {
        let Self {
            sink,
            stereo_chunker,
            ..
        } = self;
        stereo_chunker.flush(|chunk| sink.push_stereo(chunk));
    }

    /// Mute or unmute the sink without dropping the stream.
    pub fn set_muted(&mut self, muted: bool) {
        self.sink.set_muted(muted);
    }

    /// Set the Stereo Width on the sink without dropping the stream.
    pub fn set_stereo_width(&mut self, width: f32) {
        self.sink.set_stereo_width(width);
    }

    /// Drop the audio already queued in the sink without reopening the
    /// stream. Mute and Stereo Width are untouched, and later pushes play
    /// normally.
    pub fn discard(&mut self) {
        self.sink.discard();
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::{
        cell::{Cell, RefCell},
        rc::Rc,
    };

    /// Records emitted chunks through shared state, so a test can inspect
    /// them after the [`AudioOutput`] call returns.
    #[derive(Clone, Default)]
    struct FakeSink {
        chunks: Rc<RefCell<Vec<Vec<f32>>>>,
        discards: Rc<Cell<usize>>,
        muted: Rc<Cell<bool>>,
        stereo_width: Rc<Cell<f32>>,
    }

    impl LiveAudio for FakeSink {
        fn push(&mut self, chunk: &[f32]) {
            self.chunks.borrow_mut().push(chunk.to_vec());
        }

        fn set_muted(&mut self, muted: bool) {
            self.muted.set(muted);
        }

        fn set_stereo_width(&mut self, width: f32) {
            self.stereo_width.set(width);
        }

        fn discard(&mut self) {
            self.chunks.borrow_mut().clear();
            self.discards.set(self.discards.get() + 1);
        }
    }

    fn output() -> (AudioOutput, FakeSink) {
        let sink = FakeSink::default();
        (AudioOutput::new(Box::new(sink.clone())), sink)
    }

    fn samples(range: std::ops::Range<usize>) -> Vec<f32> {
        range.map(|i| i as f32).collect()
    }

    #[test]
    fn full_chunks_emit_in_order_across_frame_boundaries() {
        let (mut output, sink) = output();
        // Two frames whose sizes straddle the 1024-sample boundary: the first
        // full chunk is completed by the second frame's push.
        output.push_samples(&samples(0..300));
        output.push_samples(&samples(300..1100));
        assert_eq!(sink.chunks.borrow().len(), 1);
        assert_eq!(sink.chunks.borrow()[0], samples(0..1024));

        output.push_samples(&samples(1100..2100));
        assert_eq!(
            sink.chunks.borrow().as_slice(),
            &[samples(0..1024), samples(1024..2048)]
        );
    }

    #[test]
    fn flush_frame_releases_a_partial_tail() {
        let (mut output, sink) = output();
        output.push_samples(&samples(0..100));
        assert!(sink.chunks.borrow().is_empty(), "partial tail stays staged");

        output.flush_frame();
        assert_eq!(sink.chunks.borrow().as_slice(), &[samples(0..100)]);

        // A second flush has nothing left to release.
        output.flush_frame();
        assert_eq!(sink.chunks.borrow().len(), 1);
    }

    #[test]
    fn empty_push_and_flush_emit_nothing() {
        let (mut output, sink) = output();
        output.push_samples(&[]);
        output.flush_frame();
        assert!(sink.chunks.borrow().is_empty());
    }

    #[test]
    fn stereo_width_is_clamped_and_non_finite_never_widens() {
        assert_eq!(clamp_stereo_width(0.25), 0.25);
        assert_eq!(clamp_stereo_width(-1.0), MIN_STEREO_WIDTH);
        assert_eq!(clamp_stereo_width(9.0), MAX_STEREO_WIDTH);
        for non_finite in [f32::NAN, f32::INFINITY, f32::NEG_INFINITY] {
            assert_eq!(
                clamp_stereo_width(non_finite),
                MIN_STEREO_WIDTH,
                "{non_finite} must never widen"
            );
        }
    }

    #[test]
    fn set_muted_reaches_the_sink() {
        let (mut output, sink) = output();

        output.set_muted(true);
        assert!(sink.muted.get());

        output.set_muted(false);
        assert!(!sink.muted.get());
    }

    #[test]
    fn set_stereo_width_reaches_the_sink() {
        let (mut output, sink) = output();

        output.set_stereo_width(0.75);
        assert_eq!(sink.stereo_width.get(), 0.75);

        output.set_stereo_width(0.0);
        assert_eq!(sink.stereo_width.get(), 0.0);
    }

    #[test]
    fn discard_drops_queued_chunks_and_keeps_mute_and_width() {
        let (mut output, sink) = output();
        output.push_samples(&samples(0..AUDIO_CHUNK_SAMPLES));
        output.push_samples(&samples(0..AUDIO_CHUNK_SAMPLES));
        output.set_muted(true);
        output.set_stereo_width(0.75);
        assert_eq!(sink.chunks.borrow().len(), 2);

        output.discard();

        assert!(
            sink.chunks.borrow().is_empty(),
            "every queued chunk is gone"
        );
        assert_eq!(sink.discards.get(), 1);
        assert!(sink.muted.get(), "discard is independent of mute");
        assert_eq!(
            sink.stereo_width.get(),
            0.75,
            "discard is independent of stereo width"
        );

        // Later pushes play normally.
        output.push_samples(&samples(0..AUDIO_CHUNK_SAMPLES));
        assert_eq!(
            sink.chunks.borrow().as_slice(),
            &[samples(0..AUDIO_CHUNK_SAMPLES)]
        );
    }

    #[test]
    fn discard_is_a_no_op_for_a_sink_without_a_queue() {
        struct MinimalSink;

        impl LiveAudio for MinimalSink {
            fn push(&mut self, _chunk: &[f32]) {}
        }

        // The trait default must let a sink that only pushes still compile
        // and be discarded.
        let mut output = AudioOutput::new(Box::new(MinimalSink));
        output.discard();
    }

    #[test]
    fn exact_multiple_needs_no_flush_tail() {
        let (mut output, sink) = output();
        output.push_samples(&samples(0..AUDIO_CHUNK_SAMPLES));
        output.flush_frame();
        assert_eq!(
            sink.chunks.borrow().as_slice(),
            &[samples(0..AUDIO_CHUNK_SAMPLES)]
        );
    }

    #[test]
    fn stereo_chunks_carry_whole_frames() {
        let (mut output, sink) = output();
        let input: Vec<f32> = (0..AUDIO_STEREO_CHUNK_SAMPLES).map(|i| i as f32).collect();

        output.push_stereo_samples(&input);

        // The fake sink has no stereo stage, so the default fold-down
        // receives the whole chunk: one mono sample per input pair.
        let expected: Vec<f32> = input
            .as_chunks::<2>()
            .0
            .iter()
            .map(|pair| (pair[0] + pair[1]) * 0.5)
            .collect();
        assert_eq!(sink.chunks.borrow().as_slice(), &[expected]);
    }

    #[test]
    fn a_stereo_pair_is_never_split_across_pushes() {
        let (mut output, sink) = output();

        // One and a half pairs: only the whole pair is staged.
        output.push_stereo_samples(&[1.0, 3.0, 5.0]);
        assert!(sink.chunks.borrow().is_empty());

        output.push_stereo_samples(&[7.0, 9.0]);
        output.flush_stereo_frame();

        assert_eq!(
            sink.chunks.borrow().as_slice(),
            &[vec![2.0, 8.0]],
            "the dropped dangling sample never shifts the next pair"
        );
    }

    #[test]
    fn stereo_flush_releases_a_partial_tail() {
        let (mut output, sink) = output();
        output.push_stereo_samples(&[0.5, -0.5]);
        assert!(sink.chunks.borrow().is_empty());

        output.flush_stereo_frame();
        assert_eq!(sink.chunks.borrow().as_slice(), &[vec![0.0]]);

        output.flush_stereo_frame();
        assert_eq!(sink.chunks.borrow().len(), 1);
    }
}
