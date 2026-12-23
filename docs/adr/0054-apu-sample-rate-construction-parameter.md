# APU Sample Rate as a construction parameter

## Status

accepted; supersedes the fixed-rate, no-setter contract stated in the core documentation

## Context

The APU mixer emitted samples at one fixed rate, `Apu::SAMPLE_RATE` (44 100 Hz),
with no setter. Every front end received that rate, and live audio preferred a
matching device configuration, resampling only when the device did not offer it.

The GUI wants the player to choose the **APU Sample Rate** (#343) so the mix can
be produced at the rate a playback setup favors. That needs the formerly fixed
core rate to become configuration, while every existing front end keeps today's
behavior. The rate also interacts with save states: the GUI swaps machines while
a game runs and keeps a Rewind Buffer of opaque snapshots, so a rate change must
not invalidate stored states.

## Decision

- **Construction parameter, not a global setter.** `NesMachine::new_with_sample_rate`
  builds a machine whose mixer emits the given rate. `NesMachine::new` and every
  existing caller keep `Apu::SAMPLE_RATE` (44 100 Hz), so `nescli`, `nes_web`,
  `nes_cpu_test` and the existing tests are unchanged.
- **The rate belongs to the APU instance.** The APU keeps its configured rate
  across a hard reset (the mixer is rebuilt at the same rate). The rate changes
  only samples per second: pitch, frame pacing, CPU work and the PPU:CPU timing
  relationship are untouched, because the mixer's phase accumulator alone reads
  the rate.
- **The rate is not save-state.** The snapshot records the mixer's phase
  accumulator and DC-filter memory, never the rate. A snapshot from one rate
  loads into a machine at another and the restored machine continues at its own
  rate. The restored phase may be off by less than one sample period; that
  discrepancy is accepted. This is also what lets the GUI keep its Rewind
  Buffer across a rate change.
- **The core offers a rate, not a menu.** The core accepts a `u32`; the fixed
  set of offered rates, the 48 000 Hz GUI default and its persistence are
  presentation policy owned by `nes_gui`.

## Considered Options

- **Device-rate-only setting.** Rejected: the sink would still resample from
  44 100 Hz, the mixer would keep doing the same work, and a player could not
  deliberately choose a lower or higher mix rate. The chosen rate is the mixer's
  rate, and the sink merely prefers it as the device rate.
- **A mutable global or APU setter.** Rejected: it would change machines that
  did not ask for it, make concurrent machines share hidden state, and leave the
  mixer rate mutable mid-stream while the save format cannot record it.
- **Recording the rate in the snapshot and rejecting cross-rate loads.**
  Rejected: it would break loading a saved game after changing a playback
  preference and would force the GUI to clear its Rewind Buffer on every rate
  change.
- **A free-form numeric rate.** Rejected at the core boundary: zero and absurd
  values are not useful, and the GUI's fixed list is the policy layer. The
  constructor asserts a nonzero rate.

## Consequences

- `Apu::SAMPLE_RATE` remains the default constant; it is no longer described as
  the only rate.
- Hard reset and snapshot restore preserve the machine's configured rate.
- Tests that pinned the fixed-rate claim are re-parameterized over the offered
  rates, plus a default-construction test that pins 44 100 Hz for existing
  front ends.
- The GUI owns the offered-rate list (a fixed array of common rates), the
  48 000 Hz default, persistence as `[audio] sample_rate`, and the live
  machine/stream swap.
