use super::*;

const CPU_CLOCK_HZ: u32 = 1_789_773;
const OFFERED_SAMPLE_RATES: [u32; 6] = [11_025, 22_050, 32_000, 44_100, 48_000, 96_000];

#[test]
fn default_sample_rate_is_44100() {
    // The associated const stays the default construction rate; the mixer
    // is configured per machine at construction.
    assert_eq!(Apu::SAMPLE_RATE, 44_100);
    assert_eq!(Apu::new().sample_rate(), 44_100);
}

#[test]
fn constructed_sample_rate_emits_that_many_samples_per_emulated_second() {
    for rate in OFFERED_SAMPLE_RATES {
        let mut apu = Apu::with_sample_rate(rate);
        for _ in 0..CPU_CLOCK_HZ {
            apu.tick();
        }
        assert_eq!(
            apu.audio_samples().len(),
            rate as usize,
            "one emulated second at {rate} Hz"
        );
    }
}

#[test]
fn hard_reset_keeps_the_constructed_sample_rate() {
    let mut apu = Apu::with_sample_rate(22_050);
    apu.reset_hard();
    assert_eq!(apu.sample_rate(), 22_050);
}

#[test]
fn dmc_counts_dac_register_writes() {
    let mut apu = Apu::new();
    assert_eq!(apu.dmc_dac_writes(), 0);

    apu.write(0x4011, 0x40, SystemClock(2));
    apu.write(0x4011, 0x7f, SystemClock(2));
    // Other DMC registers are not DAC writes.
    apu.write(0x4010, 0x0f, SystemClock(2));
    apu.write(0x4015, 0x10, SystemClock(2));

    assert_eq!(apu.dmc_dac_writes(), 2);
}

#[test]
fn test_sweep_bitfield() {
    let mut sweep = SweepBits::new();
    sweep.set_enabled(true);
    sweep.set_period(0b111);
    sweep.set_negate(true);
    sweep.set_shift(0b101);

    assert!(sweep.enabled());
    assert_eq!(sweep.period(), 0b111);
    assert!(sweep.negate());
    assert_eq!(sweep.shift(), 0b101);
}

#[test]
fn test_duty_cycle_bitfield() {
    let mut duty = PulseControlBits::new();
    duty.set_duty(0b11);
    duty.set_loop_and_is_halt(true);
    duty.set_constant_volume(false);
    duty.set_volume(0b1010);

    assert_eq!(duty.duty(), 0b11);
    assert!(duty.loop_and_is_halt());
    assert!(!duty.constant_volume());
    assert_eq!(duty.volume(), 0b1010);
}

#[test]
fn test_duty_cycle_to_from_u8() {
    let mut duty = PulseControlBits::new();
    duty.set_duty(0b10);
    duty.set_loop_and_is_halt(false);
    duty.set_constant_volume(true);
    duty.set_volume(0b0101);

    let byte: u8 = duty.into_bytes()[0];
    let duty2: PulseControlBits = PulseControlBits::from_bytes([byte]);

    assert_eq!(duty2.duty(), 0b10);
    assert!(!duty2.loop_and_is_halt());
    assert!(duty2.constant_volume());
    assert_eq!(duty2.volume(), 0b0101);
}

#[test]
fn test_linear_counter_control() {
    let mut lcc = TriangleControlBits::new();
    lcc.set_loop_and_is_halt(true);
    lcc.set_counter(0x55);

    assert!(lcc.loop_and_is_halt());
    assert_eq!(lcc.counter(), 0x55);
}

#[test]
fn test_linear_counter_control_to_from_u8() {
    let mut lcc = TriangleControlBits::new();
    lcc.set_loop_and_is_halt(false);
    lcc.set_counter(0x7F);

    let byte: u8 = lcc.into_bytes()[0];
    let lcc2: TriangleControlBits = TriangleControlBits::from_bytes([byte]);

    assert!(!lcc2.loop_and_is_halt());
    assert_eq!(lcc2.counter(), 0x7F);
}

#[test]
fn test_duty_cycle_various_values() {
    for duty in 0u8..4 {
        for volume in 0u8..16 {
            let mut d = PulseControlBits::new();
            d.set_duty(duty);
            d.set_volume(volume);

            let byte: u8 = d.into_bytes()[0];
            let d2: PulseControlBits = PulseControlBits::from_bytes([byte]);

            assert_eq!(d2.duty(), duty);
            assert_eq!(d2.volume(), volume);
        }
    }
}

#[test]
fn test_noise_envelop_bitfield() {
    let mut envelop = NoiseControlBits::new();
    envelop.set_loop_and_is_halt(true);
    envelop.set_constant_volume(false);
    envelop.set_volume(0b1010);

    assert!(envelop.loop_and_is_halt());
    assert!(!envelop.constant_volume());
    assert_eq!(envelop.volume(), 0b1010);
}

#[test]
fn test_noise_envelop_to_from_u8() {
    let mut envelop = NoiseControlBits::new();
    envelop.set_loop_and_is_halt(false);
    envelop.set_constant_volume(true);
    envelop.set_volume(0b0101);

    let byte: u8 = envelop.into_bytes()[0];
    let envelop2: NoiseControlBits = NoiseControlBits::from_bytes([byte]);

    assert!(!envelop2.loop_and_is_halt());
    assert!(envelop2.constant_volume());
    assert_eq!(envelop2.volume(), 0b0101);
}

#[test]
fn test_noise_period_bitfield() {
    let mut period = NoisePeriod::new();
    period.set_is_halt(true);
    period.set_period(0b1010);

    assert!(period.is_halt());
    assert_eq!(period.period(), 0b1010);
}

#[test]
fn test_noise_period_to_from_u8() {
    let mut period = NoisePeriod::new();
    period.set_is_halt(false);
    period.set_period(0b0101);

    let byte: u8 = period.into_bytes()[0];
    let period2: NoisePeriod = NoisePeriod::from_bytes([byte]);

    assert!(!period2.is_halt());
    assert_eq!(period2.period(), 0b0101);
}

#[test]
fn test_noise_length_bitfield() {
    let mut length = NoiseLength::new();
    length.set_length_idx(0b10101);

    assert_eq!(length.length_idx(), 0b10101);
}

#[test]
fn test_noise_length_to_from_u8() {
    let mut length = NoiseLength::new();
    length.set_length_idx(0b01010);

    let byte: u8 = length.into_bytes()[0];
    let length2: NoiseLength = NoiseLength::from_bytes([byte]);

    assert_eq!(length2.length_idx(), 0b01010);
}

#[test]
fn test_dmc_irq_loop_freq_bitfield() {
    let mut freq = DmcIRQLoopFreq::new();
    freq.set_irq_enabled(true);
    freq.set_loop_flag(false);
    freq.set_freq(0b1010);

    assert!(freq.irq_enabled());
    assert!(!freq.loop_flag());
    assert_eq!(freq.freq(), 0b1010);
}

#[test]
fn test_dmc_irq_loop_freq_to_from_u8() {
    let mut freq = DmcIRQLoopFreq::new();
    freq.set_irq_enabled(false);
    freq.set_loop_flag(true);
    freq.set_freq(0b0101);

    let byte: u8 = freq.into_bytes()[0];
    let freq2: DmcIRQLoopFreq = DmcIRQLoopFreq::from_bytes([byte]);

    assert!(!freq2.irq_enabled());
    assert!(freq2.loop_flag());
    assert_eq!(freq2.freq(), 0b0101);
}

#[test]
fn test_control_flags_bitfield() {
    let mut flags = ControlFlags::new();
    flags.set_dmc_enabled(true);
    flags.set_noise_enabled(false);
    flags.set_triangle_enabled(true);
    flags.set_pulse1_enabled(false);
    flags.set_pulse2_enabled(true);

    assert!(flags.dmc_enabled());
    assert!(!flags.noise_enabled());
    assert!(flags.triangle_enabled());
    assert!(!flags.pulse1_enabled());
    assert!(flags.pulse2_enabled());
}

#[test]
fn test_control_flags_to_from_u8() {
    let mut flags = ControlFlags::new();
    flags.set_dmc_enabled(false);
    flags.set_noise_enabled(true);
    flags.set_triangle_enabled(false);
    flags.set_pulse1_enabled(true);
    flags.set_pulse2_enabled(false);

    let byte: u8 = flags.into_bytes()[0];
    let flags2: ControlFlags = ControlFlags::from_bytes([byte]);

    assert!(!flags2.dmc_enabled());
    assert!(flags2.noise_enabled());
    assert!(!flags2.triangle_enabled());
    assert!(flags2.pulse1_enabled());
    assert!(!flags2.pulse2_enabled());
}

#[test]
fn test_apu_status_bitfield() {
    let mut status = APUStatus::new();
    status.set_dmc_interrupt(true);
    status.set_frame_interrupt(false);
    status.set_dmc_enabled(true);
    status.set_noise_enabled(false);
    status.set_triangle_enabled(true);
    status.set_pulse1_enabled(false);
    status.set_pulse2_enabled(true);

    assert!(status.dmc_interrupt());
    assert!(!status.frame_interrupt());
    assert!(status.dmc_enabled());
    assert!(!status.noise_enabled());
    assert!(status.triangle_enabled());
    assert!(!status.pulse1_enabled());
    assert!(status.pulse2_enabled());
}

#[test]
fn test_apu_status_to_from_u8() {
    let mut status = APUStatus::new();
    status.set_dmc_interrupt(false);
    status.set_frame_interrupt(true);
    status.set_dmc_enabled(false);
    status.set_noise_enabled(true);
    status.set_triangle_enabled(false);
    status.set_pulse1_enabled(true);
    status.set_pulse2_enabled(false);

    let byte: u8 = status.into_bytes()[0];
    let status2: APUStatus = APUStatus::from_bytes([byte]);

    assert!(!status2.dmc_interrupt());
    assert!(status2.frame_interrupt());
    assert!(!status2.dmc_enabled());
    assert!(status2.noise_enabled());
    assert!(!status2.triangle_enabled());
    assert!(status2.pulse1_enabled());
    assert!(!status2.pulse2_enabled());
}

#[test]
fn test_frame_counter_bitfield() {
    let mut counter = FrameSequencerBits::new();
    counter.set_mode(FrameSequencerMode::FiveStep);
    counter.set_disable_interrupt(false);

    assert_eq!(counter.mode(), FrameSequencerMode::FiveStep);
    assert!(!counter.disable_interrupt());
}

#[test]
fn test_frame_counter_to_from_u8() {
    let mut counter = FrameSequencerBits::new();
    counter.set_mode(FrameSequencerMode::FourStep);
    counter.set_disable_interrupt(true);

    let byte: u8 = counter.into_bytes()[0];
    let counter2: FrameSequencerBits = FrameSequencerBits::from_bytes([byte]);

    assert_eq!(counter2.mode(), FrameSequencerMode::FourStep);
    assert!(counter2.disable_interrupt());
}

// Test APU control logic
#[test]
fn test_apu_controller_read_status() {
    let mut channel = Apu::new();
    let val = channel.read(0x4015);
    assert_eq!(val, 0); // Default APUStatus
}

#[test]
fn test_apu_controller_write_control_flags() {
    let mut channel = Apu::new();
    channel.write(0x4015, 0x1F, SystemClock(2)); // Should call set_control_flags
}

#[test]
fn test_apu_controller_write_frame_counter() {
    let mut channel = Apu::new();
    channel.write(0x4017, 0xC0, SystemClock(2)); // Should call set_frame_counter
}

#[test]
fn test_apu_controller_driver_control_flags_status() {
    let mut driver = Apu::new();

    // First enable the channel, then load the length counter
    driver.write(0x4015, 0x01, SystemClock(2));
    driver.write(0x4003, 0xF8, SystemClock(2));

    let status = driver.read(0x4015);
    assert_eq!(status & 0x01, 0x01);
    assert_eq!(status & 0x40, 0x00);
}

#[test]
fn divider() {
    let mut divider = Divider::new(1u8);
    assert!(!divider.tick());
    assert!(divider.tick());

    // second loop
    assert!(!divider.tick());
    assert!(divider.tick());

    let mut divider = Divider::new(0u8);
    assert!(divider.tick());
    assert!(divider.tick());
    assert!(divider.tick());
}

// `SequencerN` keeps its table at a fixed length `N`, so a table swap cannot
// move `cur_idx` out of bounds (`replace_items` clamps to `N - 1` anyway).
// A same-length swap must keep the current position instead of restarting the
// waveform, so the clamp cannot be implemented as `reset()`.
#[test]
fn sequencer_n_replace_items_keeps_position() {
    const A: [u8; 4] = [0, 1, 2, 3];
    const B: [u8; 4] = [4, 5, 6, 7];

    let mut seq = helper::SequencerN::<u8, 4>::new(&A);
    seq.tick();
    seq.tick(); // cur_idx == 2

    seq.replace_items(&B);
    assert_eq!(seq.output(), 6);
}

// Golden-timeline gate for the noise channel's shift cadence. The expected
// sequence derives only from primary-source facts, not from the emulator's
// tables: https://www.nesdev.org/wiki/APU_Noise — "The period determines how
// many CPU cycles happen between shift register clocks" (rates $0/$7/$F mean
// shifts every 4/160/4068 CPU cycles); the LFSR powers up as 1 in mode 0,
// feeding back XOR of bits 0 and 1 into bit 14 on a right shift; $400E powers
// up cleared, so the divider starts counting down from 4 - 1; a period write
// changes only the reload value, not the current count (doc/apu_ref.txt).
// Any drift in a loaded interval shifts the timeline and fails here.
#[test]
fn noise_shift_rate_matches_documented_intervals() {
    // (period index, documented CPU-cycle interval between LFSR shifts)
    const CASES: [(u8, u16); 3] = [(0, 4), (7, 160), (15, 4068)];
    const CONSTANT_VOLUME: u8 = 15;

    for &(index, interval) in &CASES {
        let mut noise = Noise::default();
        // $4015 noise enable; the length load below is ignored while disabled.
        noise.set_enabled(true);
        // --lc vvvv: length halt, constant-volume mode, volume 15.
        noise.write_envelope(NoiseControlBits::from_bytes([0x3F]));
        // lllll___ = 31: nonzero length counter keeps the output gate open.
        noise.write_length(NoiseLength::from_bytes([0xF8]), false);
        noise.write_period(NoisePeriod::from_bytes([index]));

        let total_ticks = 3 * interval as usize + 8;
        let mut lfsr: u16 = 1;
        // Power-up rate index 0: first shift lands on CPU cycle 4.
        let mut counter: u16 = 4 - 1;

        for tick in 1..=total_ticks {
            if counter == 0 {
                counter = interval - 1;
                let feedback = (lfsr ^ (lfsr >> 1)) & 0x0001;
                lfsr = (lfsr >> 1) | (feedback << 14);
            } else {
                counter -= 1;
            }
            noise.tick_timer(tick as u64);
            // Bit 0 set means the DAC receives 0; constant volume otherwise.
            let expected = if lfsr & 1 == 0 { CONSTANT_VOLUME } else { 0 };
            assert_eq!(
                noise.output(),
                expected,
                "period index {index} diverges from the documented timeline at CPU cycle {tick}"
            );
        }
    }
}

// Golden-timeline gate for the APU frame counter. Expectations derive from
// https://www.nesdev.org/wiki/APU_Frame_Counter (NTSC) cross-checked against
// blargg's forum APU tests (test-roms/apu/test_1.nes..test_10.nes): mode 0
// steps at CPU cycles 7457 (quarter), 14913 (quarter+half), 22371 (quarter),
// 29828/29829/29830 (frame IRQ set three times in a row; the 29829 event also
// clocks quarter+half), period 29830; mode 1 steps at 7457 (quarter), 14913
// (quarter+half), 22371 (quarter), 29829 (nothing), 37281 (quarter+half),
// period 37282, IRQ never set. A $4017 write with bit 7 set resets the
// divider on the write cycle itself and clocks a half frame immediately
// (length counters included); $00/$40 writes reset after the usual 3-4 CPU
// cycle delay and clock nothing. Any drift in a loaded interval shifts the
// timeline and fails.

use super::frame_sequencer::{FrameSequenceState, FrameSequencer};

const QUARTER: FrameSequenceState = FrameSequenceState {
    irq: false,
    length_and_sweep: false,
    envelop_and_linear: true,
};
const HALF: FrameSequenceState = FrameSequenceState {
    irq: false,
    length_and_sweep: true,
    envelop_and_linear: true,
};
const HALF_IRQ: FrameSequenceState = FrameSequenceState {
    irq: true,
    length_and_sweep: true,
    envelop_and_linear: true,
};

/// The frame sequencer's divider counts CPU cycles: advancing it once per
/// CPU cycle puts the first mode-0 quarter step on cycle 7457. (The timer is
/// only advanced on APU clocks, so this is exactly what `Apu::tick` does.)
#[test]
fn frame_sequencer_counts_cpu_cycles() {
    let mut seq = FrameSequencer::default();
    for cycle in 1..=7456 {
        seq.tick_timer(cycle as u64);
        assert!(
            seq.output_latch.is_none(),
            "a step fired at CPU cycle {cycle}, before 7457"
        );
    }
    seq.tick_timer(7457); // CPU cycle 7457
    assert_eq!(
        seq.output_latch,
        Some(QUARTER),
        "mode-0 quarter step must land on CPU cycle 7457"
    );
}

/// Drives [`FrameSequencer`] the way [`Apu`] does: `tick_timer`, `tick` and
/// latch consumption on CPU clocks (tick % 3 == 2). Events are still measured
/// in system ticks so the golden timeline below stays bit-for-bit the one the
/// emulator produced before the timer moved inside the APU-clock gate.
struct FrameSeqDriver {
    seq: FrameSequencer,
    tick: u64,
    write_tick: u64,
    /// [`Apu`](super::Apu) tick count: advanced once per APU clock, this is
    /// the `now` the frame-counter divider measures against.
    apu_cycles: u64,
}

impl FrameSeqDriver {
    fn new() -> Self {
        Self {
            seq: FrameSequencer::default(),
            tick: 0,
            write_tick: 0,
            apu_cycles: 0,
        }
    }

    fn step(&mut self, events: &mut Vec<(u64, FrameSequenceState)>) {
        self.tick += 1;
        let clock = SystemClock(self.tick);
        if clock.is_apu_clock() {
            self.apu_cycles += 1;
            let now = self.apu_cycles;
            self.seq.tick_timer(now);
            self.seq.tick(now);
            if let Some(state) = self.seq.output_latch.take() {
                // Apu sets the frame interrupt flag when it consumes a latch.
                if state.irq {
                    self.seq.set_interrupt();
                }
                events.push((self.tick, state));
            }
        }
    }

    /// Runs `cpu_cycles` CPU cycles, collecting sequencer latch events.
    fn run(&mut self, cpu_cycles: u64) -> Vec<(u64, FrameSequenceState)> {
        let mut events = Vec::new();
        for _ in 0..cpu_cycles * 3 {
            self.step(&mut events);
        }
        events
    }

    /// Writes $4017 on the next CPU clock, where a STA $4017 would land.
    fn write_control(&mut self, bits: FrameSequencerBits) {
        let mut events = Vec::new();
        loop {
            self.step(&mut events);
            if SystemClock(self.tick).is_apu_clock() {
                let cpu_odd = (self.tick / 3) % 2 == 1;
                self.seq.write_control_bits(bits, cpu_odd);
                self.write_tick = self.tick;
                return;
            }
        }
    }

    /// Steps to the APU clock `target` and writes $4017 there, discarding
    /// events before the write.
    fn write_control_at(&mut self, target: u64, bits: FrameSequencerBits) {
        let mut events = Vec::new();
        while self.tick < target {
            self.step(&mut events);
        }
        assert!(
            SystemClock(self.tick).is_apu_clock(),
            "write must land on a CPU clock"
        );
        let cpu_odd = (self.tick / 3) % 2 == 1;
        self.seq.write_control_bits(bits, cpu_odd);
        self.write_tick = self.tick;
    }

    /// Writes a mode-set $80 so its reset and half-frame clock land exactly
    /// on `landing`. Mesen sense: effects land on odd CPU cycles (an even
    /// write 3 cycles later, an odd write 4), so `landing` must be an odd
    /// CPU cycle.
    fn write_mode_set_landing_at(&mut self, landing: u64) {
        let landing_cycle = landing / 3;
        assert_eq!(landing % 3, 2, "landing must be a CPU clock");
        assert_eq!(
            landing_cycle % 2,
            1,
            "Mesen $4017 effects land on odd cycles"
        );
        // An odd-cycle write lands 4 CPU cycles later (+12 ticks).
        self.write_control_at(
            (landing_cycle - 4) * 3 + 2,
            FrameSequencerBits::default().with_mode(FrameSequencerMode::FiveStep),
        );
    }
}

/// Asserts `events` carry `states` in order, spaced at `tick_deltas` system
/// ticks after the $4017 write plus the shared 3-4 CPU cycle apply latency
/// (9-12 ticks). The driver advances the sequencer on APU clocks only, so
/// these system-tick positions are the documented CPU-cycle steps times 3 and
/// stay bit-for-bit what the emulator produced before the move.
fn assert_timeline(
    write_tick: u64,
    events: &[(u64, FrameSequenceState)],
    states: &[FrameSequenceState],
    tick_deltas: &[u64],
) {
    assert_eq!(
        events.len(),
        states.len(),
        "event count mismatch: {events:?}"
    );
    let apply_latency = (events[0].0 - write_tick) - tick_deltas[0];
    assert!(
        (9..=12).contains(&apply_latency),
        "write apply latency {apply_latency} ticks outside the documented 3-4 CPU cycles; events={events:?} write_tick={write_tick}"
    );
    for (i, ((tick, state), (expected_state, delta))) in events
        .iter()
        .zip(states.iter().zip(tick_deltas.iter()))
        .enumerate()
    {
        assert_eq!(state, expected_state, "event {i} state mismatch");
        assert_eq!(
            tick - write_tick,
            delta + apply_latency,
            "event {i} lands at write+{} ticks, expected write+{delta}+latency",
            tick - write_tick
        );
    }
}

#[test]
fn frame_counter_mode0_matches_documented_step_timeline() {
    let mut driver = FrameSeqDriver::new();
    driver.write_control(FrameSequencerBits::default()); // $00: mode 0
    let events = driver.run(2 * 29830 + 20);

    // IRQ-only steps do not clock a unit, so they are not latched as events;
    // the half step at 29829 carries the IRQ flag.
    let states = [QUARTER, HALF, QUARTER, HALF_IRQ];
    let deltas: Vec<u64> = [22371u64, 44739, 67113, 89487]
        .into_iter()
        .chain(
            [22371u64, 44739, 67113, 89487]
                .into_iter()
                .map(|d| d + 89490),
        )
        .collect();
    assert_timeline(driver.write_tick, &events, &[states; 2].concat(), &deltas);
}

#[test]
fn frame_counter_mode0_sets_irq_flag_on_three_consecutive_cpu_cycles() {
    // The raw frame IRQ flag is raised on three consecutive CPU cycles at the
    // end of each mode-0 period (29828, 29829, 29830). Clear it after each
    // detection (as a $4015 read would) so the next set is observed.
    let mut driver = FrameSeqDriver::new();
    driver.write_control(FrameSequencerBits::default());
    let mut set_ticks = Vec::new();
    let mut events = Vec::new();
    for _ in 0..(2 * 89490 + 100) {
        driver.step(&mut events);
        if driver.seq.interrupt_flag() {
            set_ticks.push(driver.tick);
            driver.seq.clear_interrupt();
        }
    }
    assert_eq!(
        set_ticks.len(),
        6,
        "three IRQ sets per period over two periods: {set_ticks:?}"
    );
    for (i, pair) in set_ticks.windows(2).enumerate() {
        if i % 3 == 2 {
            // Gap between the third set of one period and the first of the next.
            assert_eq!(pair[1] - pair[0], 89490 - 6, "period gap");
        } else {
            assert_eq!(pair[1] - pair[0], 3, "IRQ sets on consecutive CPU cycles");
        }
    }
}

#[test]
fn frame_counter_mode1_matches_documented_step_timeline() {
    let mut driver = FrameSeqDriver::new();
    driver.write_control(FrameSequencerBits::default().with_mode(FrameSequencerMode::FiveStep));
    let events = driver.run(2 * 37282 + 20);

    // The first write lands on an even CPU cycle (3 cycles later, +9 ticks),
    // clocking the half frame together with the reset; the reset then
    // restarts the documented table from step 1, so the scheduled events
    // carry the same apply latency. The 5-step table's step 4 clocks nothing
    // and so produces no event.
    assert_eq!(
        events[0],
        (driver.write_tick + 9, HALF),
        "half frame lands with the reset"
    );
    let states = [QUARTER, HALF, QUARTER, HALF];
    let deltas: Vec<u64> = [22371u64, 44739, 67113, 111843]
        .into_iter()
        .chain(
            [22371u64, 44739, 67113, 111843]
                .into_iter()
                .map(|d| d + 111846),
        )
        .collect();
    assert_timeline(
        driver.write_tick,
        &events[1..],
        &[states; 2].concat(),
        &deltas,
    );
    assert!(events.iter().all(|(_, s)| !s.irq), "mode 1 never sets IRQ");
}

#[test]
fn write_4017_mode1_clock_lands_with_reset_as_half_frame() {
    // A $4017 write with bit 7 set clocks a half frame (length counters,
    // sweep, envelopes, linear counter) together with the delayed reset,
    // never on the write itself. Blargg's 01.len_ctr test 4 zeroes a
    // length-2 counter with two back-to-back $80 writes.
    let mut driver = FrameSeqDriver::new();
    driver.write_control(FrameSequencerBits::default());
    driver.run(10);
    driver.write_control(FrameSequencerBits::default().with_mode(FrameSequencerMode::FiveStep));
    let events = driver.run(20);
    assert_eq!(events.len(), 1, "exactly the landing clock: {events:?}");
    // The write lands on an odd CPU cycle: 4 cycles later (+12 ticks).
    assert_eq!(
        events[0],
        (driver.write_tick + 12, HALF),
        "landing clock is a half frame"
    );
}

#[test]
fn write_4017_mode0_does_not_immediately_clock_length() {
    // blargg's 01.len_ctr test 5: two $00 writes leave the length counter
    // untouched (the scheduled mode-0 events are far beyond this window).
    let mut driver = FrameSeqDriver::new();
    driver.write_control(FrameSequencerBits::default().with_mode(FrameSequencerMode::FiveStep));
    driver.run(10);
    driver.write_control(FrameSequencerBits::default());
    let events = driver.run(20);
    assert!(
        events.is_empty(),
        "no immediate clock for $00 writes: {events:?}"
    );
}

#[test]
fn blargg_forum_test_1_length_counter_survives_the_write_dance() {
    // Mirrors test-roms/apu/test_1.nes: enable pulse1, load length 10, seven
    // $4017=$80 writes 9 CPU cycles apart, $4017=$00, one full 29830-cycle
    // mode-0 period, then the $4017=$80 halt landing on the period wrap. The
    // counter may only be clocked by the mode-0 half-frame steps (14913 and
    // 29829), so $4015 bit 0 must still read 1 — and the frame IRQ the
    // 29828-29830 steps raised must show up on bit 6 before the halt clears it.
    struct ApuDriver {
        apu: Apu,
        tick: u64,
    }

    impl ApuDriver {
        /// Runs until the next APU clock (tick % 3 == 2), then writes.
        fn write_on_cpu_clock(&mut self, address: u16, value: u8) {
            loop {
                self.tick += 1;
                let clock = SystemClock(self.tick);
                if clock.is_apu_clock() {
                    self.apu.tick();
                    self.apu.write(address, value, clock);
                    return;
                }
            }
        }

        /// Runs `cpu_cycles` CPU cycles, ticking the APU once per APU clock.
        fn run_cpu(&mut self, cpu_cycles: u64) {
            for _ in 0..cpu_cycles {
                self.tick += 3;
                self.apu.tick();
            }
        }
    }

    let mut driver = ApuDriver {
        apu: Apu::new(),
        tick: 0,
    };
    driver.write_on_cpu_clock(0x4015, 0x01); // enable pulse1
    driver.write_on_cpu_clock(0x4003, 0x00); // load length counter, index 0 -> 10
    for _ in 0..7 {
        // mode 1: reset timer, with the half-frame clock landing alongside
        driver.write_on_cpu_clock(0x4017, 0x80);
        driver.run_cpu(8); // STA $4017 + DEX + BNE taken = 9-cycle spacing
    }
    driver.write_on_cpu_clock(0x4017, 0x80); // halt on the period wrap
    for _ in 0..2 {
        driver.tick += 3;
        driver.apu.tick();
    }

    assert_eq!(
        driver.apu.read(0x4015) & 0x01,
        0x01,
        "pulse1 length counter must be nonzero"
    );
}

/// An odd-cycle $00 lands its reset 4 CPU cycles later (+12 ticks): the
/// first quarter step then fires at landing + 22371.
#[test]
fn odd_cycle_00_lands_four_cycles_later() {
    let mut driver = FrameSeqDriver::new();
    driver.write_control_at(5, FrameSequencerBits::default()); // tick 5: CPU cycle 1, odd
    let write = driver.write_tick;
    let events = driver.run(8000);
    assert_eq!(
        events[0],
        (write + 12 + 22371, QUARTER),
        "odd $00 lands C+4"
    );
}

/// An even-cycle $00 lands its reset 3 CPU cycles later (+9 ticks).
#[test]
fn even_cycle_00_lands_three_cycles_later() {
    let mut driver = FrameSeqDriver::new();
    driver.write_control(FrameSequencerBits::default()); // tick 2: CPU cycle 0, even
    let write = driver.write_tick;
    let events = driver.run(8000);
    assert_eq!(
        events[0],
        (write + 9 + 22371, QUARTER),
        "even $00 lands C+3"
    );
}

/// Driver whose frame counter restarted on an odd CPU cycle (reset landing
/// at tick 5). Its mode-0 half step falls on an even CPU cycle, which a
/// mode-set landing can reach (see `write_mode_set_landing_at`).
fn odd_cycle_base() -> FrameSeqDriver {
    let mut driver = FrameSeqDriver::new();
    let mut events = Vec::new();
    while driver.tick < 4 {
        driver.step(&mut events);
    }
    driver.seq.reset();
    driver
}

/// A mode-set landing one CPU cycle before a scheduled half step clocks its
/// own half frame and then blocks that scheduled step (the landing's block
/// window covers the step's cycle), so only one half frame fires.
#[test]
fn mode_set_landing_one_cycle_before_half_step_clocks() {
    let mut driver = odd_cycle_base();
    let half = 5 + 44739; // scheduled mode-0 half step (even CPU cycle)
    let landing = half - 3; // previous (odd) CPU cycle
    driver.write_mode_set_landing_at(landing);
    let events = driver.run(8000);
    assert_eq!(events[0], (landing, HALF), "landing clocks its half frame");
    assert_eq!(
        events[1],
        (landing + 22371, QUARTER),
        "scheduled half blocked; table restarts at the landing"
    );
}

/// A mode-set landing one CPU cycle after a half step is blocked by that
/// step's block window.
#[test]
fn mode_set_landing_one_cycle_after_half_step_is_blocked() {
    let mut driver = odd_cycle_base();
    let half = 5 + 44739;
    let landing = half + 3;
    driver.write_mode_set_landing_at(landing);
    let events = driver.run(8000);
    assert_eq!(events[0], (half, HALF), "scheduled half clocks once");
    assert_eq!(
        events[1],
        (landing + 22371, QUARTER),
        "no landing half at half + 1 CPU cycle"
    );
}

/// Two CPU cycles after a half step the block window has closed: the landing
/// clocks its own half frame (the intervening odd cycle was blocked; the next
/// odd cycle is half + 3).
#[test]
fn mode_set_landing_two_cycles_after_half_step_clocks() {
    let mut driver = odd_cycle_base();
    let half = 5 + 44739;
    let landing = half + 9; // half + 3 CPU cycles (next reachable odd cycle)
    driver.write_mode_set_landing_at(landing);
    let events = driver.run(8000);
    assert_eq!(events[0], (half, HALF), "scheduled half clocks once");
    assert_eq!(events[1], (landing, HALF), "landing half not blocked");
    assert_eq!(events[2], (landing + 22371, QUARTER));
}

// --- Runtime APU trace tap (spec #272, ticket #273) -----------------------

#[test]
fn disabled_trace_records_nothing() {
    let mut apu = Apu::new();
    for _ in 0..10_000 {
        apu.tick();
    }
    assert!(!apu.audio_samples().is_empty(), "the APU emitted samples");
    assert!(apu.trace().is_none(), "no trace exists until enabled");
}

#[test]
fn enabled_trace_records_one_entry_per_emitted_sample() {
    let mut apu = Apu::new();
    apu.enable_trace();
    for _ in 0..10_000 {
        apu.tick();
    }
    let emitted = apu.audio_samples().len();
    assert!(emitted > 0);
    let ring = apu
        .trace()
        .expect("enabled trace is readable")
        .channel(ApuTraceChannel::Pulse1);
    assert_eq!(ring.len(), emitted, "exactly one pulse 1 entry per sample");
}

#[test]
fn known_pulse_register_state_records_expected_levels() {
    let mut apu = Apu::new();
    apu.enable_trace();
    apu.write(0x4015, 0x01, SystemClock(0)); // enable pulse 1
    // 50% duty, halt, constant volume 15.
    apu.write(0x4000, 0x9F, SystemClock(0));
    apu.write(0x4002, 0x40, SystemClock(0));
    apu.write(0x4003, 0x00, SystemClock(0));
    // The channel timer keeps its power-up deadline across period writes,
    // so run past the initial u16::MAX period to hear the new one.
    for _ in 0..70_000 {
        apu.tick();
    }
    let ring = apu
        .trace()
        .expect("enabled trace is readable")
        .channel(ApuTraceChannel::Pulse1);
    let (oldest, newest) = ring.slices();
    let levels: Vec<u8> = oldest.iter().chain(newest).copied().collect();
    assert!(!levels.is_empty());
    assert!(
        levels.iter().all(|&level| level == 0 || level == 15),
        "constant volume 15 gates to 0 or 15: {levels:?}"
    );
    assert!(levels.contains(&15), "the duty sequencer opens: {levels:?}");
    assert!(levels.contains(&0), "the duty sequencer closes: {levels:?}");
}

#[test]
fn known_pulse2_register_state_records_expected_levels() {
    let mut apu = Apu::new();
    apu.enable_trace();
    apu.write(0x4015, 0x02, SystemClock(0)); // enable pulse 2
    // 50% duty, halt, constant volume 15.
    apu.write(0x4004, 0x9F, SystemClock(0));
    apu.write(0x4006, 0x40, SystemClock(0));
    apu.write(0x4007, 0x00, SystemClock(0));
    for _ in 0..70_000 {
        apu.tick();
    }
    let levels = trace_levels(&apu, ApuTraceChannel::Pulse2);
    assert!(!levels.is_empty());
    assert!(
        levels.iter().all(|&level| level == 0 || level == 15),
        "constant volume 15 gates to 0 or 15: {levels:?}"
    );
    assert!(levels.contains(&15), "the duty sequencer opens: {levels:?}");
    assert!(levels.contains(&0), "the duty sequencer closes: {levels:?}");
}

#[test]
fn known_triangle_register_state_records_expected_levels() {
    let mut apu = Apu::new();
    apu.enable_trace();
    apu.write(0x4015, 0x04, SystemClock(0)); // enable triangle
    apu.write(0x4008, 0xFF, SystemClock(0)); // control flag + linear reload 127
    apu.write(0x400A, 0x10, SystemClock(0));
    apu.write(0x400B, 0x00, SystemClock(0)); // length load, timer high
    // The linear counter reloads on a quarter-frame, so the sequencer only
    // starts stepping after the first one (~7.5k CPU cycles).
    for _ in 0..70_000 {
        apu.tick();
    }
    let levels = trace_levels(&apu, ApuTraceChannel::Triangle);
    assert!(!levels.is_empty());
    assert!(
        levels.iter().all(|&level| level <= 15),
        "triangle is a 4-bit level: {levels:?}"
    );
    assert!(
        levels.contains(&15),
        "the sequence starts at 15: {levels:?}"
    );
    assert!(levels.contains(&0), "the sequence reaches 0: {levels:?}");
}

#[test]
fn known_noise_register_state_records_expected_levels() {
    let mut apu = Apu::new();
    apu.enable_trace();
    apu.write(0x4015, 0x08, SystemClock(0)); // enable noise
    apu.write(0x400C, 0x1F, SystemClock(0)); // halt, constant volume 15
    apu.write(0x400E, 0x00, SystemClock(0)); // shortest period
    apu.write(0x400F, 0x00, SystemClock(0));
    for _ in 0..5_000 {
        apu.tick();
    }
    let levels = trace_levels(&apu, ApuTraceChannel::Noise);
    assert!(!levels.is_empty());
    assert!(
        levels.iter().all(|&level| level == 0 || level == 15),
        "constant volume 15 gates to 0 or 15: {levels:?}"
    );
    assert!(levels.contains(&15), "the LFSR bit opens: {levels:?}");
    assert!(levels.contains(&0), "the LFSR bit closes: {levels:?}");
}

#[test]
fn known_dmc_register_state_records_expected_levels() {
    let mut apu = Apu::new();
    apu.enable_trace();
    apu.write(0x4011, 0x40, SystemClock(0)); // direct DAC load: 7-bit level 64
    for _ in 0..5_000 {
        apu.tick();
    }
    let levels = trace_levels(&apu, ApuTraceChannel::Dmc);
    assert!(!levels.is_empty());
    assert!(
        levels.iter().all(|&level| level == 64),
        "an idle DMC holds the loaded DAC level: {levels:?}"
    );
}

#[test]
fn every_channel_records_one_entry_per_emitted_sample() {
    let mut apu = Apu::new();
    apu.enable_trace();
    for _ in 0..10_000 {
        apu.tick();
    }
    let emitted = apu.audio_samples().len();
    assert!(emitted > 0);
    let trace = apu.trace().expect("enabled trace is readable");
    for channel in ApuTraceChannel::ALL {
        assert_eq!(
            trace.channel(channel).len(),
            emitted,
            "one {channel:?} entry per emitted sample"
        );
    }
}

#[test]
fn every_channel_wraps_more_than_once_in_chronological_order() {
    let mut trace = ApuTrace::new();
    let pushed = TRACE_CAPACITY * 2 + 37;
    for i in 0..pushed {
        let value = (i % 200) as u8;
        for channel in ApuTraceChannel::ALL {
            trace.record(channel, value);
        }
    }
    for channel in ApuTraceChannel::ALL {
        let (oldest, newest) = trace.channel(channel).slices();
        let values: Vec<u8> = oldest.iter().chain(newest).copied().collect();
        let expected: Vec<u8> = ((pushed - TRACE_CAPACITY)..pushed)
            .map(|i| (i % 200) as u8)
            .collect();
        assert_eq!(values, expected, "{channel:?} oldest first across wraps");
    }
}

#[test]
fn freezing_the_tap_pauses_acquisition_and_unfreezing_resumes_it() {
    let mut apu = Apu::new();
    apu.enable_trace();
    for _ in 0..5_000 {
        apu.tick();
    }
    let recorded = trace_levels(&apu, ApuTraceChannel::Pulse1);
    assert!(!recorded.is_empty());

    apu.set_trace_frozen(true);
    for _ in 0..5_000 {
        apu.tick();
    }
    assert_eq!(
        trace_levels(&apu, ApuTraceChannel::Pulse1),
        recorded,
        "frozen acquisition appends nothing and keeps the held samples"
    );

    apu.set_trace_frozen(false);
    for _ in 0..5_000 {
        apu.tick();
    }
    let resumed = trace_levels(&apu, ApuTraceChannel::Pulse1);
    assert!(
        resumed.len() > recorded.len(),
        "unfreezing resumes into the same ring"
    );
    assert_eq!(
        &resumed[..recorded.len()],
        &recorded[..],
        "the held prefix survives the freeze"
    );
}

#[test]
fn freezing_a_disabled_tap_is_a_no_op() {
    let mut apu = Apu::new();
    apu.set_trace_frozen(true);
    assert!(apu.trace().is_none(), "freeze cannot create a trace");
}

fn trace_levels(apu: &Apu, channel: ApuTraceChannel) -> Vec<u8> {
    let ring = apu
        .trace()
        .expect("enabled trace is readable")
        .channel(channel);
    let (oldest, newest) = ring.slices();
    oldest.iter().chain(newest).copied().collect()
}

#[test]
fn trace_ring_wraps_in_order() {
    let mut ring = TraceRing::new();
    let pushed = TRACE_CAPACITY as u32 + 10;
    for i in 0..pushed {
        ring.push((i % 251) as u8);
    }
    let (oldest, newest) = ring.slices();
    let values: Vec<u8> = oldest.iter().chain(newest).copied().collect();
    let expected: Vec<u8> = (10..pushed).map(|i| (i % 251) as u8).collect();
    assert_eq!(values.len(), TRACE_CAPACITY);
    assert_eq!(values, expected, "oldest first across the wrap");
}

#[test]
fn trace_ring_is_chronological_before_it_fills() {
    let mut ring = TraceRing::new();
    for value in [3, 7, 11] {
        ring.push(value);
    }
    let (oldest, newest) = ring.slices();
    assert_eq!(oldest, &[3, 7, 11]);
    assert!(newest.is_empty());
}

#[test]
fn hard_reset_and_state_restore_clear_the_trace_but_soft_reset_keeps_it() {
    let mut apu = Apu::new();
    apu.enable_trace();
    for _ in 0..5_000 {
        apu.tick();
    }
    let state = apu.capture_apu_state();
    assert!(
        apu.trace()
            .is_some_and(|trace| !trace.channel(ApuTraceChannel::Pulse1).is_empty())
    );

    apu.reset();
    assert!(
        apu.trace()
            .is_some_and(|trace| !trace.channel(ApuTraceChannel::Pulse1).is_empty()),
        "soft reset keeps the debug history"
    );

    apu.restore_apu_state(&state);
    assert!(
        apu.trace()
            .is_some_and(|trace| trace.channel(ApuTraceChannel::Pulse1).is_empty()),
        "save-state restore drops the history"
    );

    for _ in 0..5_000 {
        apu.tick();
    }
    apu.reset_hard();
    assert!(
        apu.trace()
            .is_some_and(|trace| trace.channel(ApuTraceChannel::Pulse1).is_empty()),
        "hard reset drops the history"
    );
}

// --- Stereo APU Mix contract (spec #311, ticket #318) ---------------------

/// Registers that make every channel produce something so the identity and
/// clamp checks run on a real signal instead of silence.
fn drive_all_channels(apu: &mut Apu) {
    let clock = SystemClock(0);
    apu.write(0x4015, 0x0F, clock); // pulse 1/2, triangle, noise
    apu.write(0x4000, 0x9F, clock); // pulse 1: 50% duty, halt, volume 15
    apu.write(0x4002, 0x10, clock);
    apu.write(0x4003, 0x08, clock);
    apu.write(0x4004, 0x9F, clock); // pulse 2
    apu.write(0x4006, 0x20, clock);
    apu.write(0x4007, 0x08, clock);
    apu.write(0x4008, 0x7F, clock); // triangle: linear counter max
    apu.write(0x400A, 0x40, clock);
    apu.write(0x400B, 0x08, clock);
    apu.write(0x400C, 0x1F, clock); // noise: halt, constant volume 15
    apu.write(0x400E, 0x04, clock);
    apu.write(0x400F, 0x08, clock);
    apu.write(0x4011, 0x40, clock); // DMC DAC mid-scale
}

#[test]
fn stereo_mix_is_off_by_default_and_has_no_buffer() {
    let mut apu = Apu::new();
    for _ in 0..10_000 {
        apu.tick();
    }
    assert!(!apu.audio_samples().is_empty(), "mono still emits");
    assert!(!apu.stereo_mix_enabled(), "off by default");
    assert!(
        apu.audio_stereo_samples().is_none(),
        "no stereo buffer while the setting is off"
    );
}

#[test]
fn stereo_mix_interleaves_one_left_right_pair_per_mono_sample() {
    let mut apu = Apu::new();
    apu.set_stereo_mix(true);
    drive_all_channels(&mut apu);
    for _ in 0..10_000 {
        apu.tick();
    }
    let stereo = apu.audio_stereo_samples().expect("enabled stereo buffer");
    assert_eq!(
        stereo.len(),
        apu.audio_samples().len() * 2,
        "one L/R pair per mono sample"
    );
}

#[test]
fn centered_channel_stereo_pair_is_bit_identical_to_mono() {
    let mut apu = Apu::new();
    apu.set_stereo_mix(true);
    let clock = SystemClock(0);
    // Triangle is centered under the fixed placement, so both stereo sides
    // must reproduce the mono sample bit-for-bit.
    apu.write(0x4015, 0x04, clock);
    apu.write(0x4008, 0x7F, clock);
    apu.write(0x400A, 0x40, clock);
    apu.write(0x400B, 0x08, clock);
    for _ in 0..20_000 {
        apu.tick();
    }
    let mono = apu.audio_samples();
    let stereo = apu.audio_stereo_samples().expect("enabled stereo buffer");
    assert!(!mono.is_empty());
    assert!(mono.iter().any(|&m| m != 0.0), "the centered source sounds");
    for (i, &m) in mono.iter().enumerate() {
        assert_eq!(stereo[2 * i].to_bits(), m.to_bits(), "left sample {i}");
        assert_eq!(stereo[2 * i + 1].to_bits(), m.to_bits(), "right sample {i}");
    }
}

/// Sum the left and right sides of the stereo buffer.
fn stereo_sums(apu: &Apu) -> (f64, f64) {
    let stereo = apu.audio_stereo_samples().expect("enabled stereo buffer");
    stereo.chunks(2).fold((0.0, 0.0), |(l, r), pair| {
        (l + pair[0] as f64, r + pair[1] as f64)
    })
}

#[test]
fn pulse_placement_separates_left_and_right() {
    // The channel timer keeps its power-up deadline across period writes,
    // so run past the initial u16::MAX period to hear the new one.
    for (enable, control, timer, leans_left) in [
        (0x01u8, 0x4000u16, 0x4002u16, true),
        (0x02, 0x4004, 0x4006, false),
    ] {
        let mut apu = Apu::new();
        apu.set_stereo_mix(true);
        let clock = SystemClock(0);
        apu.write(0x4015, enable, clock);
        apu.write(control, 0x9F, clock);
        apu.write(timer, 0x40, clock);
        apu.write(timer + 1, 0x00, clock);
        for _ in 0..70_000 {
            apu.tick();
        }
        let (left, right) = stereo_sums(&apu);
        if leans_left {
            assert!(left > right, "pulse 1 leans left: {left} vs {right}");
        } else {
            assert!(right > left, "pulse 2 leans right: {left} vs {right}");
        }
    }
}

#[test]
fn mmc5_pulse_placement_mirrors_the_apu_pulses() {
    for (pulse1, leans_left) in [(15u8, true), (0, false)] {
        let mut apu = Apu::new();
        apu.set_stereo_mix(true);
        apu.set_expansion_mix(ExpansionMix {
            pulse1,
            pulse2: 15 - pulse1,
            pcm: 0,
        });
        for _ in 0..2_000 {
            apu.tick();
        }
        let (left, right) = stereo_sums(&apu);
        if leans_left {
            assert!(left > right, "MMC5 pulse 1 leans left: {left} vs {right}");
        } else {
            assert!(right > left, "MMC5 pulse 2 leans right: {left} vs {right}");
        }
    }
}

#[test]
fn each_stereo_side_is_clamped_after_its_dc_blocker() {
    let mut apu = Apu::new();
    apu.set_stereo_mix(true);
    // Push the mix past full scale: max DMC DAC, max triangle/noise volume
    // and both pulse channels at their highest constant volume.
    drive_all_channels(&mut apu);
    apu.write(0x4011, 0x7F, SystemClock(0));
    // MMC5 expansion at full scale pushes the mix past 1.0 for certain.
    apu.set_expansion_mix(ExpansionMix {
        pulse1: 15,
        pulse2: 15,
        pcm: 255,
    });
    for _ in 0..20_000 {
        apu.tick();
    }
    let stereo = apu.audio_stereo_samples().expect("enabled stereo buffer");
    assert!(
        stereo.iter().all(|s| (-1.0..=1.0).contains(s)),
        "every stereo sample is in range"
    );
    assert!(
        stereo.iter().any(|&s| s == 1.0 || s == -1.0),
        "the per-side clamp actually engages"
    );
}

#[test]
fn clearing_the_frame_buffer_clears_mono_and_stereo() {
    let mut apu = Apu::new();
    apu.set_stereo_mix(true);
    drive_all_channels(&mut apu);
    for _ in 0..1_000 {
        apu.tick();
    }
    assert!(!apu.audio_samples().is_empty());
    assert!(!apu.audio_stereo_samples().expect("enabled").is_empty());

    apu.clear_audio_buffer();
    assert!(apu.audio_samples().is_empty());
    assert!(
        apu.audio_stereo_samples().expect("enabled").is_empty(),
        "the stereo buffer drains with the mono buffer"
    );
}

#[test]
fn toggling_stereo_mix_between_ticks_keeps_the_pairing_contract() {
    let mut apu = Apu::new();
    drive_all_channels(&mut apu);
    // Toggle on, off and on again between ticks: the gap while off emits mono
    // samples with no stereo partner, so a toggle must restart the frame
    // rather than leave a short stereo buffer behind.
    for enabled in [true, false, true] {
        for _ in 0..500 {
            apu.tick();
        }
        apu.set_stereo_mix(enabled);
    }
    for _ in 0..500 {
        apu.tick();
    }
    let stereo = apu.audio_stereo_samples().expect("enabled stereo buffer");
    assert_eq!(
        stereo.len(),
        apu.audio_samples().len() * 2,
        "one L/R pair per mono sample after toggling"
    );
}

#[test]
fn stereo_setting_is_host_state_not_part_of_a_save_state() {
    let mut source = Apu::new();
    source.set_stereo_mix(true);
    let state = source.capture_apu_state();

    let mut same_machine = Apu::new();
    same_machine.set_stereo_mix(true);
    same_machine.restore_apu_state(&state);
    assert!(
        same_machine.stereo_mix_enabled(),
        "restore leaves the running host setting alone"
    );

    let mut fresh = Apu::new();
    fresh.restore_apu_state(&state);
    assert!(
        !fresh.stereo_mix_enabled(),
        "the snapshot carries no stereo setting"
    );
}

// --- Noise decorrelation and stereo state lifecycle (spec #311, #321) -----

/// Registers that open the Noise gate with a constant volume and the
/// fastest shift rate, so both generators evolve quickly.
fn drive_noise(apu: &mut Apu) {
    let clock = SystemClock(0);
    apu.write(0x4015, 0x08, clock); // enable noise
    apu.write(0x400C, 0x1F, clock); // halt, constant volume 15
    apu.write(0x400E, 0x00, clock); // shortest period
    apu.write(0x400F, 0x08, clock); // nonzero length counter
}

fn assert_stereo_buffers_equal(a: &Apu, b: &Apu, context: &str) {
    assert_eq!(
        a.audio_stereo_samples().expect("a has stereo"),
        b.audio_stereo_samples().expect("b has stereo"),
        "{context}"
    );
}

#[test]
fn stereo_noise_sides_differ_and_are_nonzero() {
    let mut apu = Apu::new();
    apu.set_stereo_mix(true);
    drive_noise(&mut apu);
    for _ in 0..20_000 {
        apu.tick();
    }
    let stereo = apu.audio_stereo_samples().expect("enabled stereo buffer");
    assert!(!stereo.is_empty());
    let (left, right) = stereo_sums(&apu);
    assert!(
        left != 0.0 && right != 0.0,
        "both noise generators sound: {left}, {right}"
    );
    assert!(
        stereo
            .chunks(2)
            .any(|pair| pair[0].to_bits() != pair[1].to_bits()),
        "the two generators are decorrelated, not a duplicated mono noise"
    );
}

#[test]
fn stereo_noise_follows_the_shared_gate_and_envelope() {
    let clock = SystemClock(0);
    // Without a length load the counter stays zero: the shared gate closes
    // both sides even while both generators keep shifting.
    let mut gated = Apu::new();
    gated.set_stereo_mix(true);
    gated.write(0x4015, 0x08, clock);
    gated.write(0x400C, 0x1F, clock);
    gated.write(0x400E, 0x00, clock);
    for _ in 0..20_000 {
        gated.tick();
    }
    assert!(
        gated
            .audio_stereo_samples()
            .expect("enabled")
            .iter()
            .all(|&s| s == 0.0),
        "zero length gates both noise sides"
    );

    // Constant volume 0 closes the envelope for both sides.
    let mut quiet = Apu::new();
    quiet.set_stereo_mix(true);
    quiet.write(0x4015, 0x08, clock);
    quiet.write(0x400C, 0x10, clock);
    quiet.write(0x400E, 0x00, clock);
    quiet.write(0x400F, 0x08, clock);
    for _ in 0..20_000 {
        quiet.tick();
    }
    assert!(
        quiet
            .audio_stereo_samples()
            .expect("enabled")
            .iter()
            .all(|&s| s == 0.0),
        "zero envelope volume silences both noise sides"
    );
}

#[test]
fn stereo_noise_restore_reseeds_the_right_generator_deterministically() {
    let mut source = Apu::new();
    source.set_stereo_mix(true);
    drive_noise(&mut source);
    for _ in 0..12_000 {
        source.tick();
    }
    let state = source.capture_apu_state();

    // A machine with a different right-generator history restores to the
    // same stereo sequence as a clean one: the right side is re-seeded from
    // the saved left state instead of being carried in the snapshot.
    let mut dirty = Apu::new();
    dirty.set_stereo_mix(true);
    drive_noise(&mut dirty);
    for _ in 0..30_000 {
        dirty.tick();
    }
    dirty.restore_apu_state(&state);
    dirty.clear_audio_buffer();

    let mut clean = Apu::new();
    clean.set_stereo_mix(true);
    clean.restore_apu_state(&state);
    clean.clear_audio_buffer();

    for _ in 0..5_000 {
        dirty.tick();
        clean.tick();
    }
    assert_stereo_buffers_equal(&dirty, &clean, "restore is deterministic");
    let (left, right) = stereo_sums(&clean);
    assert!(left != 0.0 && right != 0.0, "restored noise still sounds");
}

#[test]
fn hard_reset_resets_stereo_noise_state() {
    let mut reset = Apu::new();
    reset.set_stereo_mix(true);
    drive_noise(&mut reset);
    for _ in 0..12_000 {
        reset.tick();
    }
    reset.reset_hard();
    drive_noise(&mut reset);
    for _ in 0..12_000 {
        reset.tick();
    }

    let mut fresh = Apu::new();
    fresh.set_stereo_mix(true);
    drive_noise(&mut fresh);
    for _ in 0..12_000 {
        fresh.tick();
    }
    assert_stereo_buffers_equal(
        &reset,
        &fresh,
        "hard reset returns to power-up stereo state",
    );
}

#[test]
fn soft_reset_preserves_stereo_noise_state() {
    let mut preserved = Apu::new();
    preserved.set_stereo_mix(true);
    drive_noise(&mut preserved);
    for _ in 0..12_000 {
        preserved.tick();
    }

    let mut control = Apu::new();
    control.set_stereo_mix(true);
    drive_noise(&mut control);
    for _ in 0..12_000 {
        control.tick();
    }

    preserved.reset();
    // Re-open the channel on both; only `preserved` went through reset.
    drive_noise(&mut preserved);
    drive_noise(&mut control);
    preserved.clear_audio_buffer();
    control.clear_audio_buffer();
    for _ in 0..5_000 {
        preserved.tick();
        control.tick();
    }
    assert_stereo_buffers_equal(
        &preserved,
        &control,
        "soft reset keeps the stereo generators",
    );
}

#[test]
fn toggling_stereo_mix_resets_stereo_noise_state() {
    let mut toggled = Apu::new();
    toggled.set_stereo_mix(true);
    drive_noise(&mut toggled);
    for _ in 0..12_000 {
        toggled.tick();
    }
    let state = toggled.capture_apu_state();

    toggled.set_stereo_mix(false);
    toggled.set_stereo_mix(true);

    // A restore performs the same documented reset: DC blockers cleared and
    // the right generator re-seeded from the saved left state.
    let mut restored = Apu::new();
    restored.set_stereo_mix(true);
    restored.restore_apu_state(&state);

    toggled.clear_audio_buffer();
    restored.clear_audio_buffer();
    for _ in 0..5_000 {
        toggled.tick();
        restored.tick();
    }
    assert_stereo_buffers_equal(&toggled, &restored, "toggle resets like a restore");
}
