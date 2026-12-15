use super::{FrameSequencerBits, FrameSequencerMode};

// Step events per https://www.nesdev.org/wiki/APU_Frame_Counter (NTSC), in
// CPU cycles after the timer reset. The divider advances once per APU clock
// (one CPU cycle). "e" clocks envelopes and the triangle
// linear counter (quarter frame), "l" clocks length counters and sweep units
// (half frame), "f" sets the frame interrupt flag:
//
// mode 0:  7457 e | 14913 el | 22371 e | 29828 f | 29829 elf | 29830 f | reset
// mode 1:  7457 e | 14913 el | 22371 e | 29829 - | 37281 el  | reset (never f)
//
// The frame IRQ flag is raised on three consecutive CPU cycles
// (29828-29830) at the end of every mode-0 period; it stays visible in
// `$4015` bit 6 even while the interrupt inhibit bit is set (steps 3-4), and
// step 5 clears it again under inhibit. A $4017 write takes effect 3 or 4 CPU
// cycles later (Mesen2 `ApuFrameCounter`): even-cycle writes 3 cycles, odd
// ones 4, so effects always land on an odd CPU cycle. A write with bit 7 set
// then resets the divider and clocks a half frame (length counters included)
// together with the reset, unless a unit-clocking scheduled step fired on
// that CPU cycle: that step already clocked the units. A second unit clock is
// also suppressed on the cycle after any clock (`block`). $00/$40 writes
// reset and clock nothing, and a write that raises inhibit clears the flag
// immediately. Follows blargg's forum APU tests (test-roms/apu/test_*.nes,
// test-roms/test_apu_2/*.nes).

const fn step(irq: bool, length_and_sweep: bool, envelop_and_linear: bool) -> FrameSequenceState {
    FrameSequenceState {
        irq,
        length_and_sweep,
        envelop_and_linear,
    }
}

/// The half-frame clock generated immediately by a $4017 write with bit 7
/// set (length counters, sweep, envelopes, linear counter). It does not
/// consume a scheduled slot: the timer reset restarts the table from step 1
/// regardless.
const HALF_FRAME: FrameSequenceState = step(false, true, true);

const FOUR_STEP_TRIGGERS: [FrameSequenceState; 4] = [
    /*  7457 */ step(false, false, true),
    /* 14913 */ step(false, true, true),
    /* 22371 */ step(false, false, true),
    /* 29829 */ step(true, true, true),
];

const FIVE_STEP_TRIGGERS: [FrameSequenceState; 5] = [
    /*  7457 */ step(false, false, true),
    /* 14913 */ step(false, true, true),
    /* 22371 */ step(false, false, true),
    /* 29829 */ step(false, false, false),
    /* 37281 */ step(false, true, true),
];

/// Divider values that fire a scheduled step, in order. The five-step
/// 29829 slot applies `step(false, false, false)` (a no-op: no IRQ, no unit
/// clock), so it is omitted here and the divider jumps straight past it.
const FOUR_SCHEDULE: [u32; 6] = [7457, 14913, 22371, 29828, 29829, 29830];
const FIVE_SCHEDULE: [u32; 5] = [7457, 14913, 22371, 37281, 37282];

#[derive(Debug)]
pub(super) struct FrameSequencer {
    pub(crate) output_latch: Option<FrameSequenceState>,

    /// Raw frame-IRQ flag as visible in `$4015` bit 6. Unlike the CPU IRQ
    /// line it stays set while `frame_interrupt_inhibit` is raised, for the
    /// two cycles between steps 3 and 5 (Mesen `GetIrqFlag`).
    frame_interrupt: bool,
    /// CPU cycles for which a unit-clocking step (quarter or half frame)
    /// must not fire again. Set to 2 whenever a scheduled step or a mode-set
    /// landing clocks a unit, decremented once per CPU cycle; a scheduled
    /// step inside the window is dropped, a mode-set landing does not clock
    /// its extra half frame. Mesen's `_blockFrameCounterTick`.
    block: u8,
    /// Frame-counter divider epoch: the [`Apu`](super::Apu) tick count at
    /// which the divider was last zeroed. The divider value is
    /// `now.wrapping_sub(epoch) as u32`, advanced once per APU clock by
    /// [`Self::tick_timer`] without a per-cycle store; the `as u32`
    /// truncation keeps the old counter's 2^32 wrap bit-for-bit.
    divider_epoch: u64,
    /// Next divider value that fires a scheduled step, and its index into
    /// the mode's schedule table. Lets [`Self::tick_timer`] pay one compare
    /// per cycle instead of two nested matches; derived from `(mode,
    /// cpu_cycles)`, never serialized (recomputed on restore/mode change).
    next_idx: u8,
    /// `divider_epoch + next schedule entry`: the absolute APU tick count at
    /// which the next scheduled step fires. Derived from the divider, epoch,
    /// mode and index (kept in sync by every write to them); the per-cycle
    /// compare is one load and one compare instead of a subtract plus compare.
    next_trigger_at: u64,
    frame_interrupt_inhibit: bool,
    /// A buffered `$4017` write and the CPU cycles left before it lands.
    pending_mode: Option<(FrameSequencerBits, u8)>,
    mode: FrameSequencerMode,
    /// Mode restored after reset (the inhibit bit is always cleared then).
    saved_mode: FrameSequencerMode,
}

/// Save-state mirror of [`FrameSequencerMode`].
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum FrameCounterModeTag {
    FourStep,
    FiveStep,
}

/// Save-state mirror of the in-flight `$4017` write: the raw control byte
/// plus the CPU cycles left before it lands.
#[derive(Debug, Clone, Copy)]
pub(crate) struct PendingFrameModeState {
    pub(crate) control_byte: u8,
    pub(crate) cycles_left: u8,
}

/// Save-state mirror of a latched [`FrameSequenceState`] step.
#[derive(Debug, Clone, Copy)]
pub(crate) struct LatchedFrameStepState {
    pub(crate) irq: bool,
    pub(crate) length_and_sweep: bool,
    pub(crate) envelop_and_linear: bool,
}

/// Full [`FrameSequencer`] state for save-states (ticket #184).
#[derive(Debug, Clone, Copy)]
pub(crate) struct FrameCounterState {
    pub(crate) output_latch: Option<LatchedFrameStepState>,
    pub(crate) frame_interrupt: bool,
    pub(crate) block: u8,
    pub(crate) cpu_cycles: u32,
    pub(crate) frame_interrupt_inhibit: bool,
    pub(crate) pending_mode: Option<PendingFrameModeState>,
    pub(crate) mode: FrameCounterModeTag,
    pub(crate) saved_mode: FrameCounterModeTag,
}

fn mode_tag(mode: FrameSequencerMode) -> FrameCounterModeTag {
    match mode {
        FrameSequencerMode::FourStep => FrameCounterModeTag::FourStep,
        FrameSequencerMode::FiveStep => FrameCounterModeTag::FiveStep,
    }
}

fn mode_from_tag(tag: FrameCounterModeTag) -> FrameSequencerMode {
    match tag {
        FrameCounterModeTag::FourStep => FrameSequencerMode::FourStep,
        FrameCounterModeTag::FiveStep => FrameSequencerMode::FiveStep,
    }
}

impl FrameSequencer {
    /// Capture the full frame-counter state. `now` is the current [`Apu`](super::Apu)
    /// tick count; the serialized divider is `now - epoch` (the snapshot
    /// format is unchanged).
    pub(crate) fn capture_frame_counter_state(&self, now: u64) -> FrameCounterState {
        FrameCounterState {
            output_latch: self.output_latch.map(|step| LatchedFrameStepState {
                irq: step.irq,
                length_and_sweep: step.length_and_sweep,
                envelop_and_linear: step.envelop_and_linear,
            }),
            frame_interrupt: self.frame_interrupt,
            block: self.block,
            cpu_cycles: now.wrapping_sub(self.divider_epoch) as u32,
            frame_interrupt_inhibit: self.frame_interrupt_inhibit,
            pending_mode: self
                .pending_mode
                .map(|(bits, cycles_left)| PendingFrameModeState {
                    control_byte: bits.into_bytes()[0],
                    cycles_left,
                }),
            mode: mode_tag(self.mode),
            saved_mode: mode_tag(self.saved_mode),
        }
    }

    /// Restore a state previously produced by
    /// [`Self::capture_frame_counter_state`].
    pub(crate) fn restore_frame_counter_state(&mut self, s: &FrameCounterState) {
        self.output_latch = s.output_latch.map(|step| FrameSequenceState {
            irq: step.irq,
            length_and_sweep: step.length_and_sweep,
            envelop_and_linear: step.envelop_and_linear,
        });
        self.frame_interrupt = s.frame_interrupt;
        self.block = s.block;
        // The APU zeroes its tick count before restoring, so the divider
        // `now - epoch` must equal `s.cpu_cycles` at `now == 0`: anchor
        // the epoch below zero. Later ticks advance the divider exactly as
        // the old incrementing counter did (mod 2^32).
        self.divider_epoch = 0u64.wrapping_sub(s.cpu_cycles as u64);
        self.resync_after(s.cpu_cycles);
        self.frame_interrupt_inhibit = s.frame_interrupt_inhibit;
        self.pending_mode = s.pending_mode.map(|p| {
            (
                FrameSequencerBits::from_bytes([p.control_byte]),
                p.cycles_left,
            )
        });
        self.mode = mode_from_tag(s.mode);
        self.saved_mode = mode_from_tag(s.saved_mode);
    }
}

impl Default for FrameSequencer {
    fn default() -> Self {
        Self {
            frame_interrupt: false,
            block: 0,
            divider_epoch: 0,
            next_idx: 0,
            next_trigger_at: FOUR_SCHEDULE[0] as u64,
            output_latch: Default::default(),
            frame_interrupt_inhibit: false,
            pending_mode: None,
            mode: FrameSequencerMode::FourStep,
            saved_mode: FrameSequencerMode::default(),
        }
    }
}

#[derive(Default, Debug, Clone, Copy, PartialEq, Eq)]
pub(super) struct FrameSequenceState {
    pub(crate) irq: bool,
    pub(crate) length_and_sweep: bool,
    pub(crate) envelop_and_linear: bool,
}

impl FrameSequencer {
    pub(crate) fn reset(&mut self) {
        self.frame_interrupt = false;
        self.block = 0;
        self.output_latch = Default::default();
        // After reset the APU acts as if the last mode were written again
        // with the IRQ inhibit bit clear (Mesen2
        // `ApuFrameCounter::Reset`).
        self.pending_mode = Some((FrameSequencerBits::default().with_mode(self.saved_mode), 0));
        self.frame_interrupt_inhibit = false;
    }

    /// Next scheduled divider value for `mode` after `cpu_cycles` (first
    /// table entry above it, else `u32::MAX` so a past-the-end divider —
    /// unreachable via the wraps, possible only in a hand-built state —
    /// matches the old fall-through arm and never fires).
    #[cold]
    fn schedule_after(mode: FrameSequencerMode, cpu_cycles: u32) -> (u32, u8) {
        let table: &[u32] = match mode {
            FrameSequencerMode::FourStep => &FOUR_SCHEDULE,
            FrameSequencerMode::FiveStep => &FIVE_SCHEDULE,
        };
        for (i, &at) in table.iter().enumerate() {
            if at > cpu_cycles {
                return (at, i as u8);
            }
        }
        (u32::MAX, table.len() as u8)
    }

    /// Recompute the cached next-trigger from `(mode, divider)` after
    /// any epoch move outside [`Self::tick_timer`] (landing, wrap, restore).
    #[cold]
    fn resync_after(&mut self, divider: u32) {
        let (at, idx) = Self::schedule_after(self.mode, divider);
        self.next_idx = idx;
        self.next_trigger_at = self.divider_epoch.wrapping_add(at as u64);
    }

    /// [`Self::resync_after`] at the current divider value.
    #[cold]
    fn resync_schedule(&mut self, now: u64) {
        self.resync_after(now.wrapping_sub(self.divider_epoch) as u32);
    }

    /// Fire the scheduled step the divider just reached. `now` is the current
    /// [`Apu`](super::Apu) tick count, re-anchoring the epoch on wraps.
    /// Table order matches
    /// the old nested matches arm-for-arm: four-step steps 3 and 5 only
    /// raise the IRQ flag (step 5 clears it again under inhibit), the
    /// period wrap resets the divider, and the five-step 29829 no-op slot
    /// is skipped by the table.
    #[cold]
    fn fire_scheduled(&mut self, now: u64) {
        match self.mode {
            FrameSequencerMode::FourStep => match self.next_idx {
                0..=2 => self.apply_step(FOUR_STEP_TRIGGERS[self.next_idx as usize]),
                3 => self.set_interrupt(),
                4 => self.apply_step(FOUR_STEP_TRIGGERS[3]),
                _ => {
                    self.set_interrupt();
                    if self.frame_interrupt_inhibit {
                        self.frame_interrupt = false;
                    }
                    self.divider_epoch = now;
                    self.resync_schedule(now);
                    return;
                }
            },
            FrameSequencerMode::FiveStep => match self.next_idx {
                0..=2 => self.apply_step(FIVE_STEP_TRIGGERS[self.next_idx as usize]),
                3 => self.apply_step(FIVE_STEP_TRIGGERS[4]),
                _ => {
                    self.divider_epoch = now;
                    self.resync_schedule(now);
                    return;
                }
            },
        }
        self.next_idx += 1;
        let table: &[u32] = match self.mode {
            FrameSequencerMode::FourStep => &FOUR_SCHEDULE,
            FrameSequencerMode::FiveStep => &FIVE_SCHEDULE,
        };
        self.next_trigger_at = self
            .divider_epoch
            .wrapping_add(table[self.next_idx as usize] as u64);
    }

    /// Advance the frame-counter divider by one CPU cycle. Called once per
    /// APU clock ([`crate::SystemClock::is_apu_clock`]); the thresholds are
    /// CPU-cycle counts (see [`FOUR_SCHEDULE`]/[`FIVE_SCHEDULE`]). `now` is
    /// the [`Apu`](super::Apu) tick count after this cycle's increment: the
    /// divider is `now - epoch`, so the per-cycle counter store is gone and
    /// only the trigger compare remains on the hot path.
    #[inline(always)]
    pub(super) fn tick_timer(&mut self, now: u64) {
        if now == self.next_trigger_at {
            self.fire_scheduled(now);
        }
    }

    /// Absolute APU tick of the next scheduled frame-counter step.
    #[inline(always)]
    pub(super) fn next_trigger_at(&self) -> u64 {
        self.next_trigger_at
    }

    /// True while a short per-cycle countdown or a latched step is live;
    /// the APU then runs its full body every tick so the decrements and the
    /// latch service keep their one-per-cycle timing.
    #[inline(always)]
    pub(super) fn has_urgent_work(&self) -> bool {
        self.block > 0 || self.pending_mode.is_some() || self.output_latch.is_some()
    }

    /// Applies a scheduled step: raises the IRQ flag, then clocks the units
    /// unless a blocking tick (scheduled or mode-set landing) covers this
    /// CPU cycle. A blocked step is dropped, never deferred.
    #[cold]
    fn apply_step(&mut self, state: FrameSequenceState) {
        if state.irq {
            self.set_interrupt();
        }
        if (state.length_and_sweep || state.envelop_and_linear) && self.block == 0 {
            self.output_latch = Some(state);
            self.block = 2;
        }
    }

    /// Applies a buffered $4017 write once its 3-4 CPU cycle delay elapses.
    /// The divider reset and sequence restart land here. A mode-set
    /// ($80/$C0) landing also clocks a half frame together with the reset,
    /// unless a unit-clocking step was latched on this CPU cycle or the
    /// previous one (that step already clocked the units).
    #[inline(always)]
    pub(crate) fn tick(&mut self, now: u64) {
        if let Some((counter, delay)) = self.pending_mode {
            if delay > 0 {
                self.pending_mode = Some((counter, delay - 1));
            } else {
                self.pending_mode = None;
                self.divider_epoch = now;
                self.mode = counter.mode();
                self.resync_schedule(now);
                if counter.mode() == FrameSequencerMode::FiveStep && self.block == 0 {
                    // OR-merged: a same-dot IRQ pulse keeps its flag.
                    let mut latch = self.output_latch.unwrap_or_default();
                    latch.length_and_sweep |= HALF_FRAME.length_and_sweep;
                    latch.envelop_and_linear |= HALF_FRAME.envelop_and_linear;
                    self.output_latch = Some(latch);
                    self.block = 2;
                }

                if self.frame_interrupt_inhibit {
                    self.frame_interrupt = false;
                }
            }
        }

        if self.block > 0 {
            self.block -= 1;
        }
    }

    pub(super) fn request_irq(&self) -> bool {
        self.frame_interrupt && !self.frame_interrupt_inhibit
    }

    /// Raw IRQ flag as `$4015` bit 6 sees it (unmasked by inhibit).
    pub(super) fn interrupt_flag(&self) -> bool {
        self.frame_interrupt
    }

    pub(super) fn set_interrupt(&mut self) {
        self.frame_interrupt = true;
    }

    pub(super) fn clear_interrupt(&mut self) {
        self.frame_interrupt = false;
    }

    /// Applies a $4017 write issued on CPU cycle parity `cpu_odd_cycle`.
    /// Nothing happens at the write itself: the divider reset, the mode
    /// switch and (for $80/$C0) the half-frame clock all land together after
    /// the buffered delay plus one CPU cycle. An even-cycle write lands
    /// 3 CPU cycles later, an odd-cycle write 4 (Mesen2 `ApuFrameCounter`).
    /// A write that raises inhibit clears the IRQ flag immediately.
    pub(super) fn write_control_bits(&mut self, bits: FrameSequencerBits, cpu_odd_cycle: bool) {
        debug_assert!(self.pending_mode.is_none());
        self.frame_interrupt_inhibit = bits.disable_interrupt();
        if self.frame_interrupt_inhibit {
            self.frame_interrupt = false;
        }
        self.pending_mode = Some((bits, if cpu_odd_cycle { 3 } else { 2 }));
        self.saved_mode = bits.mode();
    }
}
