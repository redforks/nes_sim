//! Attenuation-only pan gains for the Stereo APU Mix (spec #311).
//!
//! Pan is placement, not a level boost: the panned-to side stays at unity
//! and the opposite side attenuates, so a pan weight can only lower a
//! channel's contribution and the existing mixer table ranges stay legal.
//! Center is `1.0 / 1.0`, the all-unity case that reproduces the mono mix
//! bit-for-bit on both sides.

/// Left/right gain pair applied to one channel's raw level before the
/// nonlinear pulse/TND curves.
#[derive(Debug, Clone, Copy, PartialEq)]
pub(super) struct PanGains {
    pub(super) left: f32,
    pub(super) right: f32,
}

impl PanGains {
    /// Unity on both sides: the channel sits at the center of the image.
    pub(super) const CENTER: Self = Self {
        left: 1.0,
        right: 1.0,
    };

    /// Attenuation-only balance law for a pan position `p` in `-1..=1`
    /// (positions outside the range are clamped):
    ///
    /// `gL = 1 - max(0, p)` and `gR = 1 + min(0, p)`.
    ///
    /// Both gains stay in `0..=1`: panning never boosts a channel, so the
    /// weighted sums can never exceed the mono path's legal ranges.
    pub(super) const fn from_pan(p: f32) -> Self {
        let p = if p < -1.0 {
            -1.0
        } else if p > 1.0 {
            1.0
        } else {
            p
        };
        Self {
            left: if p > 0.0 { 1.0 - p } else { 1.0 },
            right: if p < 0.0 { 1.0 + p } else { 1.0 },
        }
    }
}

/// Fixed pan position of each source: Pulse 1 sits slightly left, Pulse 2
/// slightly right, and the MMC5 pulse channels mirror them. Triangle, noise,
/// DMC and MMC5 PCM stay centered.
const PULSE_PAN: f32 = 0.25;

/// Per-source pan gains for every level the mixer consumes. MMC5 pulse
/// channels follow the APU pulse placement; MMC5 PCM stays centered.
#[derive(Debug, Clone, Copy)]
pub(super) struct ChannelPans {
    pub(super) pulse1: PanGains,
    pub(super) pulse2: PanGains,
    pub(super) triangle: PanGains,
    pub(super) noise: PanGains,
    pub(super) dmc: PanGains,
    pub(super) expansion_pulse1: PanGains,
    pub(super) expansion_pulse2: PanGains,
    pub(super) expansion_pcm: PanGains,
}

impl ChannelPans {
    /// Every source centered: the stereo pair equals the mono mix on both
    /// sides, which is what the all-unity identity tests compare against.
    pub(super) const CENTERED: Self = Self {
        pulse1: PanGains::CENTER,
        pulse2: PanGains::CENTER,
        triangle: PanGains::CENTER,
        noise: PanGains::CENTER,
        dmc: PanGains::CENTER,
        expansion_pulse1: PanGains::CENTER,
        expansion_pulse2: PanGains::CENTER,
        expansion_pcm: PanGains::CENTER,
    };
}

/// Active placement for the mix: the two APU pulse channels (and their MMC5
/// mirrors) are separated slightly, everything else stays centered.
pub(super) const CHANNEL_PANS: ChannelPans = ChannelPans {
    pulse1: PanGains::from_pan(-PULSE_PAN),
    pulse2: PanGains::from_pan(PULSE_PAN),
    expansion_pulse1: PanGains::from_pan(-PULSE_PAN),
    expansion_pulse2: PanGains::from_pan(PULSE_PAN),
    ..ChannelPans::CENTERED
};

#[cfg(test)]
mod tests {
    use super::*;

    fn expected(p: f32) -> (f32, f32) {
        (1.0 - p.max(0.0), 1.0 + p.min(0.0))
    }

    #[test]
    fn pan_law_matches_the_attenuation_only_formula() {
        for p in [-1.0, -0.75, -0.25, 0.0, 0.25, 0.5, 1.0] {
            let gains = PanGains::from_pan(p);
            let (left, right) = expected(p);
            assert_eq!(gains.left, left, "left gain at {p}");
            assert_eq!(gains.right, right, "right gain at {p}");
        }
    }

    #[test]
    fn pan_positions_outside_the_range_are_clamped() {
        assert_eq!(PanGains::from_pan(-2.0), PanGains::from_pan(-1.0));
        assert_eq!(PanGains::from_pan(3.0), PanGains::from_pan(1.0));
    }

    #[test]
    fn center_is_unity_and_no_pan_ever_boosts_a_channel() {
        assert_eq!(PanGains::from_pan(0.0), PanGains::CENTER);
        for i in -100..=100 {
            let gains = PanGains::from_pan(i as f32 / 100.0);
            assert!(gains.left <= 1.0, "left gain at {i} is not boosted");
            assert!(gains.right <= 1.0, "right gain at {i} is not boosted");
            assert!(gains.left >= 0.0 && gains.right >= 0.0);
        }
    }

    #[test]
    fn active_placement_separates_pulses_and_centers_everything_else() {
        assert_eq!(CHANNEL_PANS.pulse1, PanGains::from_pan(-0.25));
        assert_eq!(CHANNEL_PANS.pulse2, PanGains::from_pan(0.25));
        // MMC5 pulse channels mirror the APU pair.
        assert_eq!(CHANNEL_PANS.expansion_pulse1, CHANNEL_PANS.pulse1);
        assert_eq!(CHANNEL_PANS.expansion_pulse2, CHANNEL_PANS.pulse2);
        for centered in [
            CHANNEL_PANS.triangle,
            CHANNEL_PANS.noise,
            CHANNEL_PANS.dmc,
            CHANNEL_PANS.expansion_pcm,
        ] {
            assert_eq!(centered, PanGains::CENTER);
        }
        // Left-leaning pulse 1 attenuates the right side only, and the
        // right-leaning pulse 2 is its mirror image.
        const {
            assert!(CHANNEL_PANS.pulse1.left > CHANNEL_PANS.pulse1.right);
            assert!(CHANNEL_PANS.pulse2.right > CHANNEL_PANS.pulse2.left);
        }
        assert_eq!(CHANNEL_PANS.pulse1.left, CHANNEL_PANS.pulse2.right);
        assert_eq!(CHANNEL_PANS.pulse1.right, CHANNEL_PANS.pulse2.left);
    }
}
