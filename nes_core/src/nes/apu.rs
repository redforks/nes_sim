mod dmc;
mod frame_sequencer;
/// Shared with the MMC5 dedicated audio unit (`mapper::mmc5_audio`): its
/// pulse channels reuse the APU envelope/length/timer blocks so the two
/// can never drift apart.
pub(crate) mod helper;
mod mixer;
mod noise;
mod pan;
mod pulse;
pub(crate) mod registers;
mod trace;
mod triangle;

pub(crate) use dmc::{DmcDmaRequestState, DmcState};
pub(crate) use frame_sequencer::{
    FrameCounterModeTag, FrameCounterState, LatchedFrameStepState, PendingFrameModeState,
};
pub(crate) use mixer::MixerState;
pub(crate) use noise::NoiseState;
pub(crate) use pulse::PulseState;
pub use trace::{ApuTrace, ApuTraceChannel, TRACE_CAPACITY, TraceRing};
pub(crate) use triangle::TriangleState;

use crate::{SystemClock, nes::dmc_dma::DmcDmaType};
use dmc::Dmc;
use frame_sequencer::{FrameSequenceState, FrameSequencer};
use helper::{DeadlineTimer, Divider, Envelope, LengthControl};
use mixer::{ChannelLevels, Mixer, StereoMixer};
use noise::Noise;
use pan::CHANNEL_PANS;
use pulse::Pulse;
use triangle::Triangle;

/// Expansion-audio channel levels mixed with the APU output on each tick.
///
/// Zeros when the cartridge provides no expansion audio (every non-MMC5
/// board), so the mix stays bit-identical to the APU alone. Produced by
/// [`crate::nes::mapper::Cartridge::tick_audio`] once per CPU cycle.
#[derive(Debug, Default, Clone, Copy, PartialEq, Eq)]
pub(crate) struct ExpansionMix {
    /// First MMC5 pulse channel output (0-15).
    pub(crate) pulse1: u8,
    /// Second MMC5 pulse channel output (0-15).
    pub(crate) pulse2: u8,
    /// MMC5 PCM DAC latch (0-255, 8-bit unlike the 7-bit APU DMC DAC).
    pub(crate) pcm: u8,
}
use registers::{
    APUStatus, ControlFlags, DmcDacBits, DmcIRQLoopFreq, FrameSequencerBits, FrameSequencerMode,
    LengthTimerHigh3Bits, NoiseControlBits, NoiseLength, NoisePeriod, PulseControlBits, SweepBits,
    TriangleControlBits,
};

pub struct Apu {
    pulse1: Pulse,
    pulse2: Pulse,
    triangle: Triangle,
    noise: Noise,
    dmc: Dmc,
    mixer: Mixer,
    /// The mixer's output rate, fixed for this machine's lifetime (a
    /// construction parameter, kept so a hard reset rebuilds the mixer at
    /// the same rate). Host configuration: never part of save states.
    sample_rate: u32,
    /// Mixed output samples for the current frame (`f32` mono).
    /// Filled by `tick`, cleared at each `process_frame` start, served
    /// zero-copy via `audio_samples` / `audio_bytes`.
    ///
    /// Retired (intentional, ticket #144): the pre-owned-buffer `AudioDriver`
    /// per-sample `push_sample`/`flush` callbacks into host drivers. Sinks
    /// now borrow each frame's buffer instead; see the drain contract on
    /// [`crate::NesMachine::process_frame`].
    audio_buffer: Vec<f32>,
    /// Whether the Stereo APU Mix is enabled (host presentation state, off
    /// by default and never serialized). Decides whether `tick` fills the
    /// interleaved stereo buffer and whether `FrameOutput` carries it.
    stereo_enabled: bool,
    /// The stereo output stage: two DC blockers (one per side) with their
    /// own clamps. Its state is excluded from save states.
    stereo_mixer: StereoMixer,
    /// Interleaved left/right samples for the current frame, paired with
    /// `audio_buffer` (two entries per mono sample). Only filled while
    /// `stereo_enabled`; cleared with the mono buffer at frame start.
    audio_stereo_buffer: Vec<f32>,
    /// Latest expansion-audio levels, latched by `set_expansion_mix` ahead
    /// of `tick` so the mixer sees them without changing `tick`'s shape.
    expansion: ExpansionMix,
    frame_sequencer: FrameSequencer,
    /// Monotonic APU tick counter: the epoch for the audio-rate
    /// [`DeadlineTimer`]s. Bumped once per [`Self::tick`]; deliberately
    /// outside [`ApuState`] (like the audio buffer, it is not part of the
    /// save format) — [`Self::restore_apu_state`] zeroes it and the timer
    /// restores re-anchor their deadlines against that epoch.
    tick_count: u64,
    /// Per-channel latch recording length clocks that decremented a nonzero
    /// counter (pulse1, pulse2, triangle, noise) on this very APU tick. A
    /// reload-register write landing on the same tick loses the
    /// read-modify-write race on hardware and must not reload — blargg's
    /// 11.len_reload_timing test 5. Cleared at the start of every APU tick.
    length_race_clobber: [bool; 4],
    /// Minimum of the five channel rate-timer deadlines. The hot `tick`
    /// skips all five `tick_timer` compares while `tick_count` runs below
    /// it: deadlines only move on firing ticks (which recompute the min
    /// below) or on restore/reset/new (which recompute there), so
    /// `now < min` proves every compare false. `set_period*` writes need
    /// no hook — they change the period, never the deadline.
    timer_min_deadline: u64,
    /// Absolute APU tick at which the next frame-sequencer event is due:
    /// a divider trigger or one-cycle bookkeeping (pending $4017 landing,
    /// block countdown, latched step, length-race flags). [`Self::tick`]
    /// returns after two compares while the tick count is below it; every
    /// state change that can move an event earlier recomputes it via
    /// [`Self::refresh_next_event`]. Channel timers keep their own
    /// [`Self::timer_min_deadline`] gate, and samples are tracked by the
    /// mixer accumulator, which advances every tick, so neither is skipped.
    next_event: u64,
    /// Runtime-gated channel trace (APU Monitor, spec #272). `None` by
    /// default: one branch per emitted sample when disabled, and the rings
    /// live behind the box. Dropped when the monitor closes; excluded from
    /// save states (like the audio buffer).
    trace: Option<Box<ApuTrace>>,
}

impl Default for Apu {
    fn default() -> Self {
        Self::new()
    }
}

/// Full [`Apu`] execution state for save-states (ticket #184) in core
/// types. The audio buffer is excluded (rewritten each frame); the mixer
/// sample rate is host construction configuration, never saved.
#[derive(Debug, Clone)]
pub(crate) struct ApuState {
    pub(crate) pulse1: PulseState,
    pub(crate) pulse2: PulseState,
    pub(crate) triangle: TriangleState,
    pub(crate) noise: NoiseState,
    pub(crate) dmc: DmcState,
    pub(crate) frame_counter: FrameCounterState,
    pub(crate) mixer: MixerState,
    pub(crate) expansion: ExpansionMix,
    pub(crate) length_race_clobber: [bool; 4],
}

impl Apu {
    /// Capture the full APU state.
    pub(crate) fn capture_apu_state(&self) -> ApuState {
        ApuState {
            pulse1: self.pulse1.capture_pulse_state(self.tick_count),
            pulse2: self.pulse2.capture_pulse_state(self.tick_count),
            triangle: self.triangle.capture_triangle_state(self.tick_count),
            noise: self.noise.capture_noise_state(self.tick_count),
            dmc: self.dmc.capture_dmc_state(self.tick_count),
            frame_counter: self
                .frame_sequencer
                .capture_frame_counter_state(self.tick_count),
            mixer: self.mixer.capture_mixer_state(),
            expansion: self.expansion,
            length_race_clobber: self.length_race_clobber,
        }
    }

    /// Restore a state previously produced by [`Self::capture_apu_state`].
    /// The audio buffer is left untouched (excluded from the save format).
    pub(crate) fn restore_apu_state(&mut self, s: &ApuState) {
        // The persisted countdowns are epoch-relative; zero the epoch
        // before the timer restores re-anchor their deadlines against it.
        self.tick_count = 0;
        self.pulse1.restore_pulse_state(&s.pulse1);
        self.pulse2.restore_pulse_state(&s.pulse2);
        self.triangle.restore_triangle_state(&s.triangle);
        self.noise.restore_noise_state(&s.noise);
        self.dmc.restore_dmc_state(&s.dmc);
        self.frame_sequencer
            .restore_frame_counter_state(&s.frame_counter);
        self.mixer.restore_mixer_state(&s.mixer);
        // Stereo effect state is host presentation state, not part of the
        // snapshot: drop the blockers so both sides restart deterministically.
        // (`restore_noise_state` above already re-seeded the right generator.)
        self.stereo_mixer.reset();
        self.expansion = s.expansion;
        self.length_race_clobber = s.length_race_clobber;
        // Debug history never comes from a snapshot.
        if let Some(trace) = self.trace.as_mut() {
            trace.clear();
        }
        self.refresh_timer_min();
        self.refresh_next_event();
    }

    /// Recompute [`Self::timer_min_deadline`] from the channel timers.
    /// Called wherever deadlines move without a firing tick: construction,
    /// restore, and reset. (Period writes leave deadlines alone; firing
    /// ticks recompute inline in [`Self::tick`].)
    fn refresh_timer_min(&mut self) {
        self.timer_min_deadline = self
            .pulse1
            .timer_deadline()
            .min(self.pulse2.timer_deadline())
            .min(self.triangle.timer_deadline())
            .min(self.noise.timer_deadline())
            .min(self.dmc.timer_deadline());
    }
}

impl Apu {
    /// Default output sample rate (Hz), used by [`Self::new`]. The core
    /// owns the audio buffer; hosts resample if needed. A machine may be
    /// constructed at another rate with [`Self::with_sample_rate`]; this
    /// const remains the default for every existing front end.
    pub const SAMPLE_RATE: u32 = 44_100;

    pub(crate) fn new() -> Self {
        Self::with_sample_rate(Self::SAMPLE_RATE)
    }

    /// Build an APU whose mixer emits `sample_rate` samples per emulated
    /// second. The rate is host configuration: it changes samples per
    /// second only (never pitch, frame timing or CPU work) and is excluded
    /// from save states, so a snapshot restores into a machine at any rate.
    pub(crate) fn with_sample_rate(sample_rate: u32) -> Self {
        assert!(sample_rate > 0, "APU sample rate must be nonzero");
        let mut apu = Self {
            pulse1: Pulse::new(false),
            pulse2: Pulse::new(true),
            triangle: Triangle::default(),
            noise: Noise::default(),
            dmc: Dmc::default(),
            mixer: Mixer::new(sample_rate),
            sample_rate,
            audio_buffer: Vec::new(),
            stereo_enabled: false,
            stereo_mixer: StereoMixer::default(),
            audio_stereo_buffer: Vec::new(),
            expansion: ExpansionMix::default(),
            frame_sequencer: FrameSequencer::default(),
            tick_count: 0,
            length_race_clobber: [false; 4],
            timer_min_deadline: 0,
            next_event: 0,
            trace: None,
        };
        apu.refresh_timer_min();
        apu.refresh_next_event();
        apu
    }

    /// The mixer output rate this APU was constructed with (Hz).
    pub fn sample_rate(&self) -> u32 {
        self.sample_rate
    }

    /// Soft reset (front-panel RESET button): channels fall silent while
    /// the frame-counter mode survives — the behavior blargg's test ROMs
    /// pin. RAM-less channel state (period, envelope) is preserved with it.
    pub(crate) fn reset(&mut self) {
        // https://www.nesdev.org/wiki/CPU_power_up_state
        //
        // At reset, the APU behaves as if:
        // 1. $4015 is written with $00 (silences all channels)
        // 2. $4017 is written again with current mode but IRQ inhibit set
        // 3. Frame IRQ flag is cleared
        // 4. DMC interrupt flag is cleared

        // Clear the frame-sequencer interrupt; the $4015 write below
        // silences all channels and clears the DMC interrupt.
        self.frame_sequencer.clear_interrupt();
        self.set_control_flags(ControlFlags::new());

        // Reset triangle channel state, but preserve the length counter halt
        // flag which should persist across reset.
        self.triangle.reset();

        // Re-apply the last value written to $4017 after the reset delay.
        // The test ROMs rely on reset preserving the previous frame counter mode
        // and IRQ inhibit bit rather than synthesizing a new value here.
        self.frame_sequencer.reset();
        self.refresh_timer_min();
        self.refresh_next_event();
    }

    /// Hard reset (power cycle): every channel returns to its power-up
    /// state — the same contents [`Self::new`] builds — instead of the
    /// soft-reset silence-and-preserve. The buffered samples are dropped.
    pub(super) fn reset_hard(&mut self) {
        // https://www.nesdev.org/wiki/APU_power_up_state
        self.pulse1 = Pulse::new(false);
        self.pulse2 = Pulse::new(true);
        self.triangle = Triangle::default();
        self.noise = Noise::default();
        self.dmc = Dmc::default();
        self.mixer = Mixer::new(self.sample_rate);
        self.audio_buffer.clear();
        self.stereo_mixer.reset();
        self.audio_stereo_buffer.clear();
        self.expansion = ExpansionMix::default();
        self.frame_sequencer = FrameSequencer::default();
        // Fresh power-up channels anchor their timer deadlines at epoch 0.
        self.tick_count = 0;
        self.length_race_clobber = [false; 4];
        // Power cycle clears the debug history but keeps the tap enabled:
        // an open monitor starts over empty instead of going blind.
        if let Some(trace) = self.trace.as_mut() {
            trace.clear();
        }
        self.refresh_timer_min();
        self.refresh_next_event();
    }

    #[inline(always)]
    pub(crate) fn tick(&mut self) {
        self.tick_count = self.tick_count.wrapping_add(1);
        // The sample phase advances every cycle (two compares), so a
        // crossing is caught on its exact cycle; the rest of the APU body
        // only runs when an event is due.
        self.mixer.advance_one();
        if self.mixer.sample_due() || self.tick_count >= self.next_event {
            self.tick_event();
        } else if self.tick_count >= self.timer_min_deadline {
            // Channel timers stay on their own gate: their deadlines are
            // the dense events (high-pitch channels), so running them here
            // keeps the event path out of that common case entirely.
            self.tick_channels();
        }
    }

    /// One APU tick at an event: the full per-cycle body, unchanged from
    /// the always-on version, then the next-event recompute.
    fn tick_event(&mut self) {
        self.length_race_clobber = [false; 4];
        let now = self.tick_count;
        self.frame_sequencer.tick_timer(now);
        self.frame_sequencer.tick(now);
        // Channel rate timers: skip all five compares while the earliest
        // deadline lies ahead (see `timer_min_deadline`). Firing ticks
        // recompute the min inline, so the gate stays exact.
        if now >= self.timer_min_deadline {
            self.tick_channels();
        }

        if let Some(step) = self.frame_sequencer.output_latch {
            self.service_latched_step(step);
        }
        while self.mixer.sample_due() {
            self.mixer.take_sample();
            let (p1, p2, t, n, d, expansion) = (
                self.pulse1.output(),
                self.pulse2.output(),
                self.triangle.output(),
                self.noise.output(),
                self.dmc.output(),
                self.expansion,
            );
            // One entry per emitted sample, at the point the mixer consumes
            // the channel outputs: the disabled tap is a single branch.
            if let Some(trace) = self.trace.as_mut() {
                trace.record(ApuTraceChannel::Pulse1, p1);
                trace.record(ApuTraceChannel::Pulse2, p2);
                trace.record(ApuTraceChannel::Triangle, t);
                trace.record(ApuTraceChannel::Noise, n);
                trace.record(ApuTraceChannel::Dmc, d);
            }
            let sample = self.mixer.mix_sample(
                p1 as u16 + p2 as u16 + expansion.pulse1 as u16 + expansion.pulse2 as u16,
                t,
                n,
                d,
                expansion.pcm,
            );
            self.audio_buffer.push(sample);
            // Stereo work is skipped entirely while the option is off.
            if self.stereo_enabled {
                let levels = ChannelLevels {
                    pulse1: p1,
                    pulse2: p2,
                    triangle: t,
                    noise: n,
                    noise_right: self.noise.output_right(),
                    dmc: d,
                    expansion_pulse1: expansion.pulse1,
                    expansion_pulse2: expansion.pulse2,
                    expansion_pcm: expansion.pcm,
                };
                let (left, right) = self.stereo_mixer.mix_sample(levels, &CHANNEL_PANS);
                self.audio_stereo_buffer.push(left);
                self.audio_stereo_buffer.push(right);
            }
        }
        self.refresh_next_event();
    }

    /// The five channel rate timers plus the min recompute.
    #[inline(always)]
    fn tick_channels(&mut self) {
        let now = self.tick_count;
        self.triangle.tick_timer(now);
        self.pulse1.tick_timer(now);
        self.pulse2.tick_timer(now);
        self.noise.tick_timer(now);
        self.dmc.tick_timer(now);
        self.refresh_timer_min();
    }

    /// Recompute [`Self::next_event`] from the frame-sequencer trigger (and
    /// any live one-cycle bookkeeping).
    fn refresh_next_event(&mut self) {
        let mut next = self.frame_sequencer.next_trigger_at();
        // These are short countdowns (or one-cycle flags) consumed one tick
        // at a time: force a full tick per cycle while any is live so their
        // per-cycle decrements stay exact.
        if self.frame_sequencer.has_urgent_work() || self.length_race_clobber != [false; 4] {
            next = next.min(self.tick_count.wrapping_add(1));
        }
        self.next_event = next;
    }

    pub(crate) fn request_irq(&self) -> bool {
        self.frame_sequencer.request_irq() || self.dmc.interrupt_flag()
    }

    /// Total $4011 DAC-register writes (the Zapper ROMs' click counter).
    pub fn dmc_dac_writes(&self) -> u64 {
        self.dmc.dac_writes()
    }

    /// Take the pending DMC DMA request, if any.
    pub(crate) fn take_dmc_dma_request(&mut self) -> Option<(DmcDmaType, u16)> {
        self.dmc.take_dma_request()
    }

    /// Peek without taking: true while a DMC sample-fetch request is queued.
    pub(crate) fn has_dmc_dma_request(&self) -> bool {
        self.dmc.has_dma_request()
    }

    /// Supply a byte fetched by DMC DMA. May set the DMC interrupt flag.
    pub(super) fn supply_dmc_byte(&mut self, byte: u8) {
        self.dmc.supply_dma_byte(byte);
    }

    /// Mixed samples for the current frame (`f32` mono, 44.1 kHz).
    pub(crate) fn audio_samples(&self) -> &[f32] {
        &self.audio_buffer
    }

    /// Byte view of [`Self::audio_samples`] (little-endian `f32` bytes).
    #[allow(dead_code)]
    pub(super) fn audio_bytes(&self) -> &[u8] {
        bytemuck::cast_slice(&self.audio_buffer)
    }

    /// Drop buffered samples at the start of the next frame, mono and
    /// stereo together so both buffers keep the one-frame drain contract.
    pub(super) fn clear_audio_buffer(&mut self) {
        self.audio_buffer.clear();
        self.audio_stereo_buffer.clear();
    }

    /// Enable or disable the Stereo APU Mix. Host presentation state: not
    /// persisted and not part of save states. Toggling resets the stereo
    /// output stage and restarts the in-flight frame: both audio buffers are
    /// cleared together, so the stereo pair always stays matched to the mono
    /// buffer (the frame contract holds even when toggled between ticks).
    pub fn set_stereo_mix(&mut self, enabled: bool) {
        if self.stereo_enabled != enabled {
            self.stereo_enabled = enabled;
            self.stereo_mixer.reset();
            self.noise.reset_stereo();
            self.audio_buffer.clear();
            self.audio_stereo_buffer.clear();
        }
    }

    /// Whether the Stereo APU Mix is enabled.
    pub fn stereo_mix_enabled(&self) -> bool {
        self.stereo_enabled
    }

    /// Interleaved left/right samples for the current frame, or `None`
    /// while the Stereo APU Mix is disabled.
    pub(crate) fn audio_stereo_samples(&self) -> Option<&[f32]> {
        if self.stereo_enabled {
            Some(&self.audio_stereo_buffer)
        } else {
            None
        }
    }

    /// Start recording raw channel levels (APU Monitor). Idempotent: an
    /// enabled tap keeps its history. The rings are dropped by
    /// [`Self::disable_trace`].
    pub fn enable_trace(&mut self) {
        if self.trace.is_none() {
            self.trace = Some(Box::new(ApuTrace::new()));
        }
    }

    /// Stop recording and drop the history, so reopening starts fresh.
    pub fn disable_trace(&mut self) {
        self.trace = None;
    }

    /// The active trace, or `None` while the tap is disabled.
    pub fn trace(&self) -> Option<&ApuTrace> {
        self.trace.as_deref()
    }

    /// Pause or resume the active trace (APU Monitor Freeze). A no-op while
    /// the tap is disabled; unfreezing resumes into the same rings.
    pub fn set_trace_frozen(&mut self, frozen: bool) {
        if let Some(trace) = self.trace.as_mut() {
            trace.set_frozen(frozen);
        }
    }

    pub(super) fn read(&mut self, address: u16) -> u8 {
        let value = self.peek(address);
        if address == 0x4015 {
            self.frame_sequencer.clear_interrupt();
        }
        value
    }

    pub(crate) fn peek(&self, address: u16) -> u8 {
        match address {
            0x4015 => self.status_byte(),
            _ => 0,
        }
    }

    /// Register write at machine time `clock`: the $4017 frame-counter
    /// reset delay keys off the CPU-cycle parity of the write.
    pub(super) fn write(&mut self, address: u16, value: u8, clock: SystemClock) {
        match address {
            0x4000 => self
                .pulse1
                .write_control(PulseControlBits::from_bytes([value])),
            0x4001 => self.pulse1.write_sweep(SweepBits::from_bytes([value])),
            0x4002 => self.pulse1.write_timer_low(value),
            0x4003 => {
                let suppress = self.length_race_clobber[0];
                self.pulse1
                    .write_timer_high(LengthTimerHigh3Bits::from_bytes([value]), suppress);
            }
            0x4004 => self
                .pulse2
                .write_control(PulseControlBits::from_bytes([value])),
            0x4005 => self.pulse2.write_sweep(SweepBits::from_bytes([value])),
            0x4006 => self.pulse2.write_timer_low(value),
            0x4007 => {
                let suppress = self.length_race_clobber[1];
                self.pulse2
                    .write_timer_high(LengthTimerHigh3Bits::from_bytes([value]), suppress);
            }
            0x4008 => self
                .triangle
                .write_control(TriangleControlBits::from_bytes([value])),
            0x400A => self.triangle.write_timer_low(value),
            0x400B => {
                let suppress = self.length_race_clobber[2];
                self.triangle
                    .write_timer_high(LengthTimerHigh3Bits::from_bytes([value]), suppress);
            }
            0x400C => self
                .noise
                .write_envelope(NoiseControlBits::from_bytes([value])),
            0x400E => self.noise.write_period(NoisePeriod::from_bytes([value])),
            0x400F => {
                let suppress = self.length_race_clobber[3];
                self.noise
                    .write_length(NoiseLength::from_bytes([value]), suppress);
            }
            0x4010 => self
                .dmc
                .write_dmc_irq_loop_freq(DmcIRQLoopFreq::from_bytes([value])),
            0x4011 => self.dmc.write_dac(DmcDacBits::from_bytes([value])),
            0x4012 => self.dmc.write_sample_address(value),
            0x4013 => self.dmc.write_sample_length(value),
            0x4015 => self.set_control_flags(ControlFlags::from_bytes([value])),
            0x4017 => {
                let cpu_odd = (clock.cycles() / 3) % 2 == 1;
                self.frame_sequencer
                    .write_control_bits(FrameSequencerBits::from_bytes([value]), cpu_odd)
            }
            _ => {}
        }
        // A write can move a deadline earlier (pending $4017 landing, length
        // race flags, channel periods), so reschedule before the next tick.
        self.refresh_next_event();
    }

    fn status_byte(&self) -> u8 {
        let mut status = APUStatus::new();
        status.set_pulse1_enabled(self.pulse1.status_bit());
        status.set_pulse2_enabled(self.pulse2.status_bit());
        status.set_triangle_enabled(self.triangle.status_bit());
        status.set_noise_enabled(self.noise.status_bit());
        status.set_dmc_enabled(self.dmc.status_bit());
        status.set_frame_interrupt(self.frame_sequencer.interrupt_flag());
        status.set_dmc_interrupt(self.dmc.interrupt_flag());
        status.into_bytes()[0]
    }

    fn set_control_flags(&mut self, flags: ControlFlags) {
        self.pulse1.set_enabled(flags.pulse1_enabled());
        self.pulse2.set_enabled(flags.pulse2_enabled());
        self.triangle.set_enabled(flags.triangle_enabled());
        self.noise.set_enabled(flags.noise_enabled());
        self.dmc.set_enabled(flags.dmc_enabled());
    }

    /// Latched frame-sequencer step service (fires ~4x per frame): outlined
    /// and `#[cold]` so the per-CPU-cycle `tick()` hot path stays lean.
    #[cold]
    fn service_latched_step(&mut self, step: FrameSequenceState) {
        self.frame_sequencer.output_latch = None;
        if step.irq {
            self.frame_sequencer.set_interrupt();
        }
        if step.envelop_and_linear {
            self.tick_envelop_and_linear();
        }
        if step.length_and_sweep {
            self.tick_length_and_sweep();
        }
    }

    #[cold]
    fn tick_envelop_and_linear(&mut self) {
        self.pulse1.tick_envelope();
        self.pulse2.tick_envelope();
        self.triangle.tick_linear();
        self.noise.tick_envelope();
    }

    #[cold]
    fn tick_length_and_sweep(&mut self) {
        self.length_race_clobber = [
            self.pulse1.tick_length_and_sweep(),
            self.pulse2.tick_length_and_sweep(),
            self.triangle.tick_length(),
            self.noise.tick_length(),
        ];
    }

    /// Latch expansion-audio levels for the next `tick`. Called once per
    /// CPU cycle by the MCU ahead of `tick`; defaults to silence.
    pub(super) fn set_expansion_mix(&mut self, mix: ExpansionMix) {
        self.expansion = mix;
    }
}

#[cfg(test)]
mod tests;
