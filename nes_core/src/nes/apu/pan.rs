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
}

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
    /// Every source centered. The contract stage of the Stereo APU Mix:
    /// the stereo pair equals the mono mix on both sides. Fixed placement
    /// (pulse 1 left, pulse 2 right, ...) arrives in #320/#321 by changing
    /// this constant, not the mix path.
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

/// Active placement for the mix. Centered during the contract stage;
/// fixed per-channel placement replaces this constant in #320/#321.
pub(super) const CHANNEL_PANS: ChannelPans = ChannelPans::CENTERED;
