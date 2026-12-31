//! Canonical NTSC machine timing.
//!
//! Every front end paces emulation from these constants instead of restating
//! "60 fps": the PPU produces one frame every 341 x 262 PPU dots at the
//! master clock (three dots per CPU cycle), which is 60.0985 Hz, not 60 Hz.
//! Display refresh and audio-device rates are presentation concerns and never
//! redefine the emulated frame.

use core::time::Duration;

/// NTSC CPU clock in Hz.
pub const CPU_CLOCK_HZ: u32 = 1_789_773;

/// PPU/master clock in Hz: three PPU dots per CPU cycle.
pub const MASTER_CLOCK_HZ: u64 = 3 * CPU_CLOCK_HZ as u64;

/// PPU dots in one NTSC frame: 341 dots x 262 scanlines.
pub const DOTS_PER_FRAME: u64 = 341 * 262;

/// Exact NTSC frame rate as a rational: master clock / dots per frame
/// (5,369,319 / 89,342 ≈ 60.0985 Hz). Used where a rational rate is required
/// (the ffmpeg recording input rate).
pub const FRAME_RATE_NUMERATOR: u64 = MASTER_CLOCK_HZ;
pub const FRAME_RATE_DENOMINATOR: u64 = DOTS_PER_FRAME;

/// Wall-clock duration of one NTSC frame: 89,342 dots at 5,369,319 Hz
/// (16,639,354.07 ns, rounded down to whole nanoseconds).
pub const FRAME_DURATION: Duration =
    Duration::from_nanos((DOTS_PER_FRAME * 1_000_000_000) / MASTER_CLOCK_HZ);

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn frame_duration_matches_ntsc_geometry() {
        assert_eq!(DOTS_PER_FRAME, 89_342);
        assert_eq!(MASTER_CLOCK_HZ, 5_369_319);
        assert_eq!(FRAME_DURATION.as_nanos(), 16_639_354);
        let fps = MASTER_CLOCK_HZ as f64 / DOTS_PER_FRAME as f64;
        assert!((fps - 60.098_486_7).abs() < 1e-6, "fps = {fps}");
        assert_eq!(FRAME_RATE_NUMERATOR, 5_369_319);
        assert_eq!(FRAME_RATE_DENOMINATOR, 89_342);
    }
}
