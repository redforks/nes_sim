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

/// The core sample rate every live sink consumes.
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

/// Live audio output a backend feeds, one chunk at a time.
///
/// The cpal stream implements it; [`AudioOutput`] only sees this seam, so
/// chunking stays backend-independent and testable with a fake sink.
pub trait LiveAudio {
    fn push(&mut self, chunk: &[f32]);

    /// Silence playback without stopping the stream. The default is a no-op
    /// for sinks that do not buffer; a buffered sink overrides it.
    fn set_muted(&mut self, _muted: bool) {}

    /// Set the Stereo Width applied to the live output. The default is a
    /// no-op for sinks without a stereo stage; the cpal sink overrides it.
    fn set_stereo_width(&mut self, _width: f32) {}
}

/// One live sink fed at the shared desktop chunk cadence.
///
/// Owns the chunker so every front end pushes frame samples and flushes the
/// frame tail the same way.
pub struct AudioOutput {
    sink: Box<dyn LiveAudio>,
    chunker: ChunkedAudioPush,
}

impl AudioOutput {
    pub fn new(sink: Box<dyn LiveAudio>) -> Self {
        Self {
            sink,
            chunker: ChunkedAudioPush::new(),
        }
    }

    /// Feed one frame's mono samples; full 1024-sample chunks go to the sink
    /// in order and a partial tail stays staged.
    pub fn push_samples(&mut self, samples: &[f32]) {
        let Self { sink, chunker } = self;
        chunker.push(samples, |chunk| sink.push(chunk));
    }

    /// Release the staged partial tail at frame end. No-op when the frame
    /// ended on a chunk boundary.
    pub fn flush_frame(&mut self) {
        let Self { sink, chunker } = self;
        chunker.flush(|chunk| sink.push(chunk));
    }

    /// Mute or unmute the sink without dropping the stream.
    pub fn set_muted(&mut self, muted: bool) {
        self.sink.set_muted(muted);
    }

    /// Set the Stereo Width on the sink without dropping the stream.
    pub fn set_stereo_width(&mut self, width: f32) {
        self.sink.set_stereo_width(width);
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
    fn exact_multiple_needs_no_flush_tail() {
        let (mut output, sink) = output();
        output.push_samples(&samples(0..AUDIO_CHUNK_SAMPLES));
        output.flush_frame();
        assert_eq!(
            sink.chunks.borrow().as_slice(),
            &[samples(0..AUDIO_CHUNK_SAMPLES)]
        );
    }
}
