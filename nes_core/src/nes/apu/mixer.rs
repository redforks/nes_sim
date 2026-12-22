use super::pan::ChannelPans;

const CPU_CLOCK_HZ: u32 = 1_789_773;

/// The two nonlinear mixer curves, written once: the lookup tables below and
/// the fractional-weight stereo path both evaluate these, so the constants
/// cannot drift apart.
const fn pulse_curve(level: f32) -> f32 {
    95.88 / ((8128.0 / level) + 100.0)
}

const fn tnd_curve(input: f32) -> f32 {
    159.79 / ((1.0 / input) + 100.0)
}

/// Sampled nonlinear-mix curves: the per-entry scalar expressions below are
/// exactly the `mix()` formulas, evaluated once at build time, so each table
/// load is bit-identical to the division it replaces (pinned by
/// `mix_tables_match_formula`). This trades five `f32` divisions per emitted
/// sample (~735 per frame) for table loads plus the two divisions the closed
/// form still needs.
///
/// Sizes cover every legal channel level: pulse sums four 0-15 levels
/// (max 60), triangle/noise are 4-bit, DMC is 7-bit, MMC5 PCM is 8-bit.
const PULSE_MIX_TABLE: [f32; 61] = {
    let mut table = [0.0f32; 61];
    let mut i = 1usize;
    while i < 61 {
        table[i] = pulse_curve(i as f32);
        i += 1;
    }
    table
};

const TRIANGLE_PART_TABLE: [f32; 16] = {
    let mut table = [0.0f32; 16];
    let mut i = 1usize;
    while i < 16 {
        table[i] = (i as f32) / 8227.0;
        i += 1;
    }
    table
};

const NOISE_PART_TABLE: [f32; 16] = {
    let mut table = [0.0f32; 16];
    let mut i = 1usize;
    while i < 16 {
        table[i] = (i as f32) / 12241.0;
        i += 1;
    }
    table
};

const DMC_PART_TABLE: [f32; 128] = {
    let mut table = [0.0f32; 128];
    let mut i = 1usize;
    while i < 128 {
        table[i] = (i as f32) / 22638.0;
        i += 1;
    }
    table
};

const PCM_PART_TABLE: [f32; 256] = {
    let mut table = [0.0f32; 256];
    let mut i = 1usize;
    while i < 256 {
        table[i] = (i as f32) / 22638.0;
        i += 1;
    }
    table
};

pub(super) struct Mixer {
    sample_accumulator: u32,
    sample_rate: u32,
    dc_last_input: f32,
    dc_last_output: f32,
}

/// One channel level set as the mixer consumes it: the raw per-channel
/// outputs (0-15 for pulse/triangle/noise, 0-127 for DMC, plus the MMC5
/// expansion levels). Shared by the mono and stereo paths so both always
/// read the same channel values.
#[derive(Debug, Clone, Copy)]
pub(super) struct ChannelLevels {
    pub(super) pulse1: u8,
    pub(super) pulse2: u8,
    pub(super) triangle: u8,
    /// Noise level for the left side (the mono generator).
    pub(super) noise: u8,
    /// Noise level for the right side (the decorrelated stereo generator).
    pub(super) noise_right: u8,
    pub(super) dmc: u8,
    pub(super) expansion_pulse1: u8,
    pub(super) expansion_pulse2: u8,
    pub(super) expansion_pcm: u8,
}

/// One DC-blocking high-pass stage with the mono path's coefficient and
/// output clamp. The Stereo APU Mix owns one per side; their state is host
/// presentation state and is deliberately excluded from save states.
#[derive(Debug, Default, Clone, Copy)]
struct DcBlocker {
    last_input: f32,
    last_output: f32,
}

impl DcBlocker {
    #[inline]
    fn process(&mut self, input: f32) -> f32 {
        dc_block(input, &mut self.last_input, &mut self.last_output)
    }

    fn reset(&mut self) {
        *self = Self::default();
    }
}

/// The Stereo APU Mix's own output stage: two independent DC blockers (and
/// therefore two independent clamps), one per side.
#[derive(Debug, Default)]
pub(super) struct StereoMixer {
    left: DcBlocker,
    right: DcBlocker,
}

impl StereoMixer {
    /// Drop both sides' filter memory. Called when the setting toggles, on
    /// hard reset, and on save-state restore (the state is not saved).
    pub(super) fn reset(&mut self) {
        self.left.reset();
        self.right.reset();
    }

    /// Mix one sample into an interleaved L/R pair (`(left, right)`).
    ///
    /// Pan weights scale each channel's raw level before the nonlinear
    /// curves, and each curve runs once per side. With every weight at
    /// unity the weighted sums are bit-identical to the mono path's integer
    /// sums, so the pair reproduces the mono sample exactly.
    #[inline]
    pub(super) fn mix_sample(&mut self, levels: ChannelLevels, pans: &ChannelPans) -> (f32, f32) {
        let left = mix_weighted(
            levels.pulse1 as f32 * pans.pulse1.left
                + levels.pulse2 as f32 * pans.pulse2.left
                + levels.expansion_pulse1 as f32 * pans.expansion_pulse1.left
                + levels.expansion_pulse2 as f32 * pans.expansion_pulse2.left,
            levels.triangle as f32 / 8227.0
                + levels.noise as f32 / 12241.0
                + levels.dmc as f32 / 22638.0
                + levels.expansion_pcm as f32 / 22638.0,
        );
        let right = mix_weighted(
            levels.pulse1 as f32 * pans.pulse1.right
                + levels.pulse2 as f32 * pans.pulse2.right
                + levels.expansion_pulse1 as f32 * pans.expansion_pulse1.right
                + levels.expansion_pulse2 as f32 * pans.expansion_pulse2.right,
            levels.triangle as f32 / 8227.0
                + levels.noise_right as f32 / 12241.0
                + levels.dmc as f32 / 22638.0
                + levels.expansion_pcm as f32 / 22638.0,
        );
        (self.left.process(left), self.right.process(right))
    }
}

/// Full [`Mixer`] state for save-states (ticket #184): the resample
/// accumulator plus the DC-blocking filter memory as raw `f32` bits.
/// `sample_rate` is a fixed construction constant, never saved.
#[derive(Debug, Clone, Copy)]
pub(crate) struct MixerState {
    pub(crate) sample_accumulator: u32,
    pub(crate) dc_last_input_bits: u32,
    pub(crate) dc_last_output_bits: u32,
}

impl Mixer {
    /// Capture the mixer state.
    pub(crate) fn capture_mixer_state(&self) -> MixerState {
        MixerState {
            sample_accumulator: self.sample_accumulator,
            dc_last_input_bits: self.dc_last_input.to_bits(),
            dc_last_output_bits: self.dc_last_output.to_bits(),
        }
    }

    /// Restore a state previously produced by [`Self::capture_mixer_state`].
    pub(crate) fn restore_mixer_state(&mut self, s: &MixerState) {
        self.sample_accumulator = s.sample_accumulator;
        self.dc_last_input = f32::from_bits(s.dc_last_input_bits);
        self.dc_last_output = f32::from_bits(s.dc_last_output_bits);
    }
}

impl Mixer {
    pub(crate) fn new(sample_rate: u32) -> Self {
        Self {
            sample_accumulator: 0,
            sample_rate,
            dc_last_input: 0.0,
            dc_last_output: 0.0,
        }
    }

    /// Advance the sample-phase accumulator by one CPU cycle. The caller
    /// runs this every tick, so a sample crossing is detected on the exact
    /// cycle it happens even when the rest of the APU body is skipped.
    #[inline(always)]
    pub(super) fn advance_one(&mut self) {
        self.sample_accumulator = self.sample_accumulator.wrapping_add(self.sample_rate);
    }

    /// True once the accumulator has crossed a sample boundary.
    #[inline(always)]
    pub(super) fn sample_due(&self) -> bool {
        self.sample_accumulator >= CPU_CLOCK_HZ
    }

    /// Consume one sample crossing.
    #[inline(always)]
    pub(super) fn take_sample(&mut self) {
        self.sample_accumulator -= CPU_CLOCK_HZ;
    }

    /// Mix one APU sample, adding `expansion` (MMC5 pulse1/pulse2/PCM) levels.
    /// All-zero expansion — every non-MMC5 board — is bit-identical to the
    /// APU-alone mix (`x + 0.0 == x`, and the zero-sum branch is unchanged).
    #[inline]
    pub(super) fn mix_sample(
        &mut self,
        pulse: u16,
        triangle: u8,
        noise: u8,
        dmc: u8,
        expansion_pcm: u8,
    ) -> f32 {
        let input = mix(pulse, triangle, noise, dmc, expansion_pcm);
        dc_block(input, &mut self.dc_last_input, &mut self.dc_last_output)
    }
}

/// One DC-blocking high-pass step, shared by the mono and stereo paths so
/// their coefficients can never drift apart. The caller owns the filter
/// memory; the output is clamped to the device range.
#[inline]
fn dc_block(input: f32, last_input: &mut f32, last_output: &mut f32) -> f32 {
    let output = input - *last_input + (0.995 * *last_output);
    *last_input = input;
    *last_output = output;
    output.clamp(-1.0, 1.0)
}

/// Weighted counterpart of [`mix`] for the stereo sides: the same two
/// nonlinear curves, evaluated from `f32` raw sums so fractional pan gains
/// can feed them. At integer inputs the scalar expressions are bit-identical
/// to the table entries (pinned by `mix_tables_match_formula`).
#[inline]
fn mix_weighted(pulse: f32, tnd_input: f32) -> f32 {
    let pulse_mix = if pulse == 0.0 {
        0.0
    } else {
        pulse_curve(pulse)
    };
    let tnd_mix = if tnd_input == 0.0 {
        0.0
    } else {
        tnd_curve(tnd_input)
    };
    pulse_mix + tnd_mix
}

fn mix(pulse: u16, triangle: u8, noise: u8, dmc: u8, expansion_pcm: u8) -> f32 {
    // MMC5 pulse channels join the APU pulses under the same nonlinear
    // curve (one shared analog node on hardware); the 8-bit MMC5 PCM DAC
    // joins the TND side with the DMC weight, so full scale is twice as
    // loud as the 7-bit APU DMC (NESdev MMC5 audio page).
    //
    // The curves are table-driven (see above): the loads replay the exact
    // scalar expressions in the same left-associative order, so the mix
    // stays bit-identical while the per-sample divisions drop from five
    // to two.
    debug_assert!((pulse as usize) < PULSE_MIX_TABLE.len());
    // SAFETY: `pulse` sums four 0-15 channel levels (max 60); the table has
    // 61 entries, and the `u8` part-table indices always land in range.
    let (pulse_mix, tnd_input) = unsafe {
        (
            *PULSE_MIX_TABLE.get_unchecked(pulse as usize),
            *TRIANGLE_PART_TABLE.get_unchecked(triangle as usize)
                + *NOISE_PART_TABLE.get_unchecked(noise as usize)
                + *DMC_PART_TABLE.get_unchecked(dmc as usize)
                + *PCM_PART_TABLE.get_unchecked(expansion_pcm as usize),
        )
    };

    let tnd_mix = if tnd_input == 0.0 {
        0.0
    } else {
        tnd_curve(tnd_input)
    };

    pulse_mix + tnd_mix
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::nes::apu::CHANNEL_PANS;

    /// The lookup tables must be bit-identical to the scalar expressions
    /// they replace: entry-wise equality plus the same left-associative
    /// summation order in `mix()` makes the table path exact by
    /// construction, and the grid below checks the assembled mix.
    #[test]
    fn mix_tables_match_formula() {
        for (i, entry) in PULSE_MIX_TABLE.iter().enumerate() {
            let expected = if i == 0 {
                0.0f32
            } else {
                95.88 / ((8128.0 / (i as f32)) + 100.0)
            };
            assert_eq!(entry.to_bits(), expected.to_bits(), "pulse entry {i}");
        }
        for (i, entry) in TRIANGLE_PART_TABLE.iter().enumerate() {
            assert_eq!(
                entry.to_bits(),
                ((i as f32) / 8227.0).to_bits(),
                "triangle entry {i}"
            );
        }
        for (i, entry) in NOISE_PART_TABLE.iter().enumerate() {
            assert_eq!(
                entry.to_bits(),
                ((i as f32) / 12241.0).to_bits(),
                "noise entry {i}"
            );
        }
        for (i, entry) in DMC_PART_TABLE.iter().enumerate() {
            assert_eq!(
                entry.to_bits(),
                ((i as f32) / 22638.0).to_bits(),
                "dmc entry {i}"
            );
        }
        for (i, entry) in PCM_PART_TABLE.iter().enumerate() {
            assert_eq!(
                entry.to_bits(),
                ((i as f32) / 22638.0).to_bits(),
                "pcm entry {i}"
            );
        }
        for pulse in [0u16, 1, 7, 15, 30, 45, 60] {
            for triangle in [0u8, 1, 5, 15] {
                for noise in [0u8, 3, 15] {
                    for dmc in [0u8, 1, 64, 127] {
                        for pcm in [0u8, 1, 128, 255] {
                            let pulse_sum = pulse as f32;
                            let pulse_mix = if pulse_sum == 0.0 {
                                0.0
                            } else {
                                95.88 / ((8128.0 / pulse_sum) + 100.0)
                            };
                            let tnd_input = triangle as f32 / 8227.0
                                + noise as f32 / 12241.0
                                + dmc as f32 / 22638.0
                                + pcm as f32 / 22638.0;
                            let tnd_mix = if tnd_input == 0.0 {
                                0.0
                            } else {
                                159.79 / ((1.0 / tnd_input) + 100.0)
                            };
                            let expected = pulse_mix + tnd_mix;
                            assert_eq!(
                                mix(pulse, triangle, noise, dmc, pcm).to_bits(),
                                expected.to_bits(),
                                "mix({pulse}, {triangle}, {noise}, {dmc}, {pcm})",
                            );
                        }
                    }
                }
            }
        }
    }

    // --- Stereo placement (spec #311, ticket #320) -----------------------

    /// A level set with every channel silent, so each test drives exactly
    /// one source.
    fn silent() -> ChannelLevels {
        ChannelLevels {
            pulse1: 0,
            pulse2: 0,
            triangle: 0,
            noise: 0,
            noise_right: 0,
            dmc: 0,
            expansion_pulse1: 0,
            expansion_pulse2: 0,
            expansion_pcm: 0,
        }
    }

    fn pan_of(source: ChannelLevels, pans: &ChannelPans) -> (f32, f32) {
        StereoMixer::default().mix_sample(source, pans)
    }

    #[test]
    fn panned_pulses_differ_between_sides_without_boosting() {
        let pulse1 = ChannelLevels {
            pulse1: 15,
            ..silent()
        };
        let (left, right) = pan_of(pulse1, &CHANNEL_PANS);
        assert!(left > right, "pulse 1 leans left: {left} vs {right}");
        // The panned-to side is untouched; the other side is attenuated by
        // the pan weight applied to the raw level before the curve.
        assert_eq!(left.to_bits(), mix(15, 0, 0, 0, 0).to_bits());
        assert_eq!(right.to_bits(), mix_weighted(15.0 * 0.75, 0.0).to_bits());

        let pulse2 = ChannelLevels {
            pulse2: 15,
            ..silent()
        };
        let (left, right) = pan_of(pulse2, &CHANNEL_PANS);
        assert!(right > left, "pulse 2 leans right: {left} vs {right}");
        assert_eq!(right.to_bits(), mix(15, 0, 0, 0, 0).to_bits());
        assert_eq!(left.to_bits(), mix_weighted(15.0 * 0.75, 0.0).to_bits());
    }

    #[test]
    fn mmc5_pulses_mirror_the_apu_pulse_placement() {
        for level in [1u8, 7, 15] {
            let apu1 = ChannelLevels {
                pulse1: level,
                ..silent()
            };
            let mmc51 = ChannelLevels {
                expansion_pulse1: level,
                ..silent()
            };
            assert_eq!(
                pan_of(apu1, &CHANNEL_PANS),
                pan_of(mmc51, &CHANNEL_PANS),
                "MMC5 pulse 1 mirrors APU pulse 1 at {level}"
            );

            let apu2 = ChannelLevels {
                pulse2: level,
                ..silent()
            };
            let mmc52 = ChannelLevels {
                expansion_pulse2: level,
                ..silent()
            };
            assert_eq!(
                pan_of(apu2, &CHANNEL_PANS),
                pan_of(mmc52, &CHANNEL_PANS),
                "MMC5 pulse 2 mirrors APU pulse 2 at {level}"
            );
        }
    }

    #[test]
    fn triangle_dmc_noise_and_pcm_stay_centered() {
        for source in [
            ChannelLevels {
                triangle: 15,
                ..silent()
            },
            ChannelLevels {
                dmc: 127,
                ..silent()
            },
            ChannelLevels {
                expansion_pcm: 255,
                ..silent()
            },
        ] {
            let (left, right) = pan_of(source, &CHANNEL_PANS);
            assert_eq!(left.to_bits(), right.to_bits(), "{source:?} is centered");
        }
        // Noise is the exception: its two generators are decorrelated, but
        // each side still receives its own generator at unity.
        let noise = ChannelLevels {
            noise: 15,
            noise_right: 3,
            ..silent()
        };
        let (left, right) = pan_of(noise, &CHANNEL_PANS);
        assert_eq!(left.to_bits(), mix(0, 0, 15, 0, 0).to_bits());
        assert_eq!(right.to_bits(), mix(0, 0, 3, 0, 0).to_bits());
        // And the centered triangle/DMC sides equal the mono sample.
        let triangle = ChannelLevels {
            triangle: 9,
            ..silent()
        };
        let (left, right) = pan_of(triangle, &CHANNEL_PANS);
        assert_eq!(left.to_bits(), mix(0, 9, 0, 0, 0).to_bits());
        assert_eq!(right.to_bits(), mix(0, 9, 0, 0, 0).to_bits());
        let dmc = ChannelLevels {
            dmc: 64,
            ..silent()
        };
        let (left, right) = pan_of(dmc, &CHANNEL_PANS);
        assert_eq!(left.to_bits(), mix(0, 0, 0, 64, 0).to_bits());
        assert_eq!(right.to_bits(), mix(0, 0, 0, 64, 0).to_bits());
    }

    #[test]
    fn centered_pans_are_bit_identical_to_the_mono_mix() {
        for pulse in [0u8, 1, 7, 15] {
            for triangle in [0u8, 1, 15] {
                for noise in [0u8, 3, 15] {
                    for dmc in [0u8, 64, 127] {
                        for pcm in [0u8, 128, 255] {
                            let levels = ChannelLevels {
                                pulse1: pulse,
                                pulse2: pulse,
                                triangle,
                                noise,
                                noise_right: noise,
                                dmc,
                                expansion_pulse1: pulse,
                                expansion_pulse2: pulse,
                                expansion_pcm: pcm,
                            };
                            let (left, right) = pan_of(levels, &ChannelPans::CENTERED);
                            // Compare against the mono *output* stage (DC
                            // blocker + clamp), not the raw curve.
                            let mono = Mixer::new(44_100).mix_sample(
                                pulse as u16 * 4,
                                triangle,
                                noise,
                                dmc,
                                pcm,
                            );
                            assert_eq!(left.to_bits(), mono.to_bits());
                            assert_eq!(right.to_bits(), mono.to_bits());
                        }
                    }
                }
            }
        }
    }

    #[test]
    fn each_stereo_side_clamps_independently() {
        // Levels that drive the mix past full scale on both sides.
        let hot = ChannelLevels {
            pulse1: 15,
            pulse2: 15,
            triangle: 15,
            noise: 15,
            noise_right: 15,
            dmc: 127,
            expansion_pulse1: 15,
            expansion_pulse2: 15,
            expansion_pcm: 255,
        };
        let (left, right) = pan_of(hot, &CHANNEL_PANS);
        assert_eq!(left, 1.0, "left side clamps");
        assert_eq!(right, 1.0, "right side clamps");
    }
}
