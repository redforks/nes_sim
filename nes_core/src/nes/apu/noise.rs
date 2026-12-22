use super::*;

const NOISE_PERIOD_TABLE: [u16; 16] = [
    4, 8, 16, 32, 64, 96, 128, 160, 202, 254, 380, 508, 762, 1016, 2034, 4068,
];

/// The left generator's feedback taps: the NES's documented long (bit 1)
/// and short (bit 6) primitive polynomials.
const LEFT_TAP_LONG: u8 = 1;
const LEFT_TAP_SHORT: u8 = 6;

/// The right generator's taps: different primitive polynomials over the same
/// 15-bit register, so the two sides decorrelate instead of tracking each
/// other. Long mode is another full-period polynomial (32767); short mode
/// keeps the NES's short period but visits a different sequence.
const RIGHT_TAP_LONG: u8 = 4;
const RIGHT_TAP_SHORT: u8 = 9;

#[derive(Debug)]
struct Shifter {
    val: u16,
}

impl Shifter {
    fn tick(&mut self, tap: u8) {
        let feedback = (self.val ^ (self.val >> tap)) & 0x0001;
        self.val = (self.val >> 1) | (feedback << 14);
    }
}

impl Default for Shifter {
    fn default() -> Self {
        Self { val: 1 }
    }
}

/// Deterministic nonzero seed for the stereo-only right generator, derived
/// from the left LFSR. The saved left state is the only noise state in the
/// snapshot, so restore re-derives the right sequence from it; keeping the
/// result nonzero keeps the right generator out of the all-zero lock state.
fn right_seed(left: u16) -> u16 {
    let mixed = (left.rotate_left(7) ^ 0x2A55) & 0x7FFF;
    if mixed == 0 { 0x5A5A } else { mixed }
}

#[derive(Debug)]
pub(super) struct Noise {
    timer: DeadlineTimer,
    length: LengthControl,
    envelope: Envelope,
    /// Cached [`Envelope::output`], refreshed on tick/configure/restore
    /// (same contract as [`super::pulse::Pulse`]'s cache).
    envelope_output: u8,
    /// Shared short-mode setting ($400E bit 7) for both generators.
    short_mode: bool,
    /// The mono (left) generator: the only one in the save format.
    shifter: Shifter,
    /// Stereo-only right generator: never serialized; re-seeded from the
    /// left one on power-up, restore, hard reset and Stereo Mix toggle.
    right_noise: Shifter,
}

impl Default for Noise {
    fn default() -> Self {
        let shifter = Shifter::default();
        let right_noise = Shifter {
            val: right_seed(shifter.val),
        };
        Self {
            // $400E powers up cleared: rate index 0, so load entry 0 - 1 to
            // match what writing that index produces (see write_period).
            timer: DeadlineTimer::new(NOISE_PERIOD_TABLE[0] - 1),
            length: LengthControl::default(),
            envelope: Envelope::default(),
            envelope_output: Envelope::default().output(),
            short_mode: false,
            shifter,
            right_noise,
        }
    }
}

/// Full [`Noise`] channel state for save-states (ticket #184).
#[derive(Debug, Clone)]
pub(crate) struct NoiseState {
    pub(crate) timer_period: u16,
    pub(crate) timer_counter: u16,
    pub(crate) length_counter: u8,
    pub(crate) length_halt: bool,
    pub(crate) length_enabled: bool,
    pub(crate) envelope_period: u8,
    pub(crate) envelope_divider_counter: u8,
    pub(crate) envelope_counter: u8,
    pub(crate) envelope_loop: bool,
    pub(crate) envelope_disabled: bool,
    pub(crate) envelope_reset_pending: bool,
    pub(crate) shifter_short_mode: bool,
    pub(crate) shifter_val: u16,
}

impl Noise {
    /// Capture the full channel state.
    pub(crate) fn capture_noise_state(&self, now: u64) -> NoiseState {
        NoiseState {
            timer_period: self.timer.period(),
            timer_counter: self.timer.counter(now),
            length_counter: self.length.counter_value(),
            length_halt: self.length.is_halt(),
            length_enabled: self.length.is_enabled(),
            envelope_period: self.envelope.divider_period(),
            envelope_divider_counter: self.envelope.divider_counter(),
            envelope_counter: self.envelope.counter_value(),
            envelope_loop: self.envelope.loop_enabled(),
            envelope_disabled: self.envelope.is_disabled(),
            envelope_reset_pending: self.envelope.reset_pending(),
            shifter_short_mode: self.short_mode,
            shifter_val: self.shifter.val,
        }
    }

    /// Restore a state previously produced by [`Self::capture_noise_state`].
    pub(crate) fn restore_noise_state(&mut self, s: &NoiseState) {
        self.timer.restore(s.timer_period, s.timer_counter);
        self.length
            .restore(s.length_counter, s.length_halt, s.length_enabled);
        self.envelope.restore(
            s.envelope_period,
            s.envelope_divider_counter,
            s.envelope_counter,
            s.envelope_loop,
            s.envelope_disabled,
            s.envelope_reset_pending,
        );
        self.envelope_output = self.envelope.output();
        self.short_mode = s.shifter_short_mode;
        self.shifter.val = s.shifter_val;
        // The right generator is not saved: re-seed it from the restored left
        // state so a load is deterministic.
        self.reset_stereo();
    }

    /// Re-seed the stereo-only right generator from the left one. Called by
    /// the Stereo Mix toggle, hard reset and save restore; soft reset leaves
    /// it alone like the rest of the mono APU state.
    pub(super) fn reset_stereo(&mut self) {
        self.right_noise.val = right_seed(self.shifter.val);
    }
}

impl Noise {
    pub(crate) fn set_enabled(&mut self, enabled: bool) {
        self.length.set_enabled(enabled);
    }

    pub(super) fn write_envelope(&mut self, value: NoiseControlBits) {
        self.envelope.config(value.into_bytes()[0]);
        self.envelope_output = self.envelope.output();
        self.length.set_halt(value.loop_and_is_halt());
    }

    pub(super) fn write_period(&mut self, value: NoisePeriod) {
        // https://www.nesdev.org/wiki/APU_Noise — "The period determines how
        // many CPU cycles happen between shift register clocks": table entries
        // already are CPU-cycle intervals. The divider fires once per
        // period + 1 ticks, so loading entry - 1 makes the shift interval
        // equal the documented entry for all sixteen rates.
        self.timer
            .set_period(NOISE_PERIOD_TABLE[value.period() as usize] - 1);
        self.short_mode = value.is_halt();
    }

    pub(super) fn write_length(&mut self, value: NoiseLength, suppress_length: bool) {
        if !suppress_length {
            self.length.load(value.length_idx());
        }
        self.envelope.request_reset();
    }

    /// Next firing tick of the rate timer (see `DeadlineTimer::deadline`).
    pub(crate) fn timer_deadline(&self) -> u64 {
        self.timer.deadline()
    }

    #[inline(always)]
    pub(super) fn tick_timer(&mut self, now: u64) {
        if self.timer.tick(now) {
            // Both generators share the timer and short-mode setting, and
            // both keep clocking even while the Stereo Mix is off, so
            // enabling it never replays a stale burst.
            let (left_tap, right_tap) = if self.short_mode {
                (LEFT_TAP_SHORT, RIGHT_TAP_SHORT)
            } else {
                (LEFT_TAP_LONG, RIGHT_TAP_LONG)
            };
            self.shifter.tick(left_tap);
            self.right_noise.tick(right_tap);
        }
    }

    #[inline(always)]
    pub(super) fn tick_envelope(&mut self) {
        self.envelope.tick();
        self.envelope_output = self.envelope.output();
    }

    pub(super) fn tick_length(&mut self) -> bool {
        self.length.tick()
    }

    pub(crate) fn output(&self) -> u8 {
        self.output_of(self.shifter.val)
    }

    /// Right side of the Stereo APU Mix: the same shared gate and envelope,
    /// read against the second generator. Unity per side, no extra gain.
    pub(super) fn output_right(&self) -> u8 {
        self.output_of(self.right_noise.val)
    }

    #[inline(always)]
    fn output_of(&self, val: u16) -> u8 {
        // Bit 0 of the shift register drives the DAC to zero; a zero length
        // counter closes the channel gate. Keep this branchless: the LFSR bit
        // changes often enough that a branch here mispredicts constantly.
        let gate = ((val & 1 == 0) & !self.length.is_zero()) as u8;
        self.envelope_output * gate
    }

    pub(super) fn status_bit(&self) -> bool {
        !self.length.is_zero()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn period_from(tap: u8, start: u16) -> usize {
        let mut shifter = Shifter { val: start };
        let mut steps = 0;
        loop {
            shifter.tick(tap);
            steps += 1;
            if shifter.val == start {
                return steps;
            }
        }
    }

    fn period(tap: u8) -> usize {
        period_from(tap, Shifter::default().val)
    }

    /// One period of the sequence a generator visits from `start`.
    fn sequence(tap: u8, start: u16) -> Vec<u16> {
        let mut shifter = Shifter { val: start };
        let mut out = Vec::new();
        loop {
            out.push(shifter.val);
            shifter.tick(tap);
            if shifter.val == start {
                return out;
            }
        }
    }

    #[test]
    fn right_generator_uses_a_different_full_period_polynomial() {
        assert_eq!(period(LEFT_TAP_LONG), 32767);
        assert_eq!(period(RIGHT_TAP_LONG), 32767);
        assert_ne!(LEFT_TAP_LONG, RIGHT_TAP_LONG);

        // Seeded from the left state, the right sequence still diverges:
        // different polynomial, not a phase shift of the same one.
        let mut left = Shifter::default();
        let mut right = Shifter {
            val: right_seed(left.val),
        };
        let mut differed = false;
        for _ in 0..1_000 {
            left.tick(LEFT_TAP_LONG);
            right.tick(RIGHT_TAP_LONG);
            differed |= left.val != right.val;
        }
        assert!(differed);
    }

    #[test]
    fn right_generator_uses_a_different_short_mode_polynomial() {
        // Short mode is the NES's 93-step sequence for the left generator;
        // the right one runs its own polynomial with the same period but a
        // different state order, so it is not just a phase shift.
        assert_eq!(period(LEFT_TAP_SHORT), 93);
        let right_start = right_seed(Shifter::default().val);
        assert_eq!(period_from(RIGHT_TAP_SHORT, right_start), 93);

        let left = sequence(LEFT_TAP_SHORT, Shifter::default().val);
        let right = sequence(RIGHT_TAP_SHORT, right_start);
        assert_ne!(left, right);
        assert!(
            !(0..left.len())
                .any(|shift| (0..left.len()).all(|i| left[(i + shift) % left.len()] == right[i])),
            "the right short sequence is a phase shift of the left one"
        );
    }
}
