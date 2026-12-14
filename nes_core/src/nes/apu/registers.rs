#![allow(dead_code)]
use modular_bitfield::prelude::*;

#[bitfield]
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub(super) struct SweepBits {
    pub(super) shift: B3,
    pub(super) negate: bool,
    pub(crate) period: B3,
    pub(super) enabled: bool,
}

#[bitfield]
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub(crate) struct PulseControlBits {
    pub(super) volume: B4,
    pub(super) constant_volume: bool,
    pub(crate) loop_and_is_halt: bool,
    pub(crate) duty: B2,
}

#[bitfield]
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub(crate) struct LengthTimerHigh3Bits {
    pub(crate) high3: B3,
    pub(crate) length_idx: B5,
}

#[bitfield]
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub(super) struct TriangleControlBits {
    pub(crate) counter: B7,
    pub(crate) loop_and_is_halt: bool,
}

#[bitfield]
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub(super) struct NoiseControlBits {
    pub(super) volume: B4,
    pub(super) constant_volume: bool,
    pub(crate) loop_and_is_halt: bool,
    #[skip]
    __: B2,
}

#[bitfield]
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub(super) struct NoisePeriod {
    pub(crate) period: B4,
    #[skip]
    __: B3,
    pub(crate) is_halt: bool,
}

#[bitfield]
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub(super) struct NoiseLength {
    #[skip]
    __: B3,
    pub(crate) length_idx: B5,
}

#[bitfield]
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub(super) struct DmcIRQLoopFreq {
    pub(super) freq: B4,
    #[skip]
    __: B2,
    pub(super) loop_flag: bool,
    pub(crate) irq_enabled: bool,
}

#[bitfield]
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub(super) struct ControlFlags {
    pub(super) pulse1_enabled: bool,
    pub(super) pulse2_enabled: bool,
    pub(super) triangle_enabled: bool,
    pub(super) noise_enabled: bool,
    pub(super) dmc_enabled: bool,
    #[skip]
    __: B3,
}

#[bitfield]
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub(super) struct APUStatus {
    pub(super) pulse1_enabled: bool,
    pub(super) pulse2_enabled: bool,
    pub(super) triangle_enabled: bool,
    pub(super) noise_enabled: bool,
    pub(super) dmc_enabled: bool,
    #[skip]
    __: B1,
    pub(crate) frame_interrupt: bool,
    pub(super) dmc_interrupt: bool,
}

#[derive(Specifier, Debug, Clone, Copy, Default, PartialEq, Eq)]
#[bits = 1]
pub(super) enum FrameSequencerMode {
    #[default]
    FourStep,
    FiveStep,
}

#[bitfield]
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub(super) struct FrameSequencerBits {
    #[skip]
    __: B6,
    pub(super) disable_interrupt: bool,
    #[bits = 1]
    pub(crate) mode: FrameSequencerMode,
}

#[bitfield]
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub(super) struct DmcDacBits {
    pub(super) dac_value: B7,
    #[skip]
    __: B1,
}
