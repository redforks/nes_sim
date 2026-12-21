# APU trace tap and monitor window

## Context

`nes_gui` plays the APU mix but shows nothing about it, so a silent or
distorted channel is invisible: the five channels are combined before the
mixed samples leave the core. A waveform view needs the raw per-channel
levels, and those only exist inside the APU. The mixer's shared nonlinear
nodes mean an exact per-channel share of the final mix does not exist, so the
monitor must show what each channel outputs before the mixer, not an estimate.

## Decision

- The APU owns `Option<Box<ApuTrace>>`, disabled by default. `enable_trace`,
  `disable_trace` and `trace()` are the public API. The tap records one raw
  level per channel at the point the mixer consumes the channel outputs, once
  per emitted APU sample. Disabled, the cost is one predictable branch per
  sample.
- Each channel ring holds 4096 `u8` samples (~93 ms at the fixed 44.1 kHz
  rate) and reads back as two chronological slices. Drawing never copies or
  allocates. `ApuTraceChannel` names the five APU channels (pulse 1, pulse 2,
  triangle, noise, DMC) so the GUI loops instead of hard-coding call sites;
  pulse/triangle/noise carry 4-bit levels (0-15) and DMC the 7-bit DAC level
  (0-127). Expansion audio has no channel.
- `FrameOutput` carries `trace: Option<&ApuTrace>` alongside the frame and
  mixed audio; web and CLI consumers ignore the field.
- The GUI owns the window state and a separate 4096-sample `f32` mixed ring,
  fed from the existing per-frame audio and read as the same two
  chronological slices. The tap and this ring are enabled, fed and cleared
  together at frame boundaries, so while the monitor is active both hold the
  same frames and expose the same sample count. Opening or closing the
  monitor clears both sides and starts unfrozen, so the graphs stay
  time-aligned and reopening never inherits a held picture. The Freeze
  checkbox pauses acquisition on both sides (`ApuTrace::set_frozen` and the
  monitor's own flag); unfreezing resumes into the same rings without
  clearing them. The open state and the freeze state are runtime-only and
  are not written to `input.json`.
- The window is non-modal and does not pause emulation, unlike Config >
  Input...; it works while muted and when the cpal stream failed to open,
  because the mixed ring taps the per-frame audio before the sink.
- Graphs share one horizontal time window and keep independent vertical
  scales, labelled with their raw ranges. Channel traces are sample-and-hold
  steps, the mixed trace is a polyline fixed to the mixer's +/-1.0 range, and
  all are painted with egui's painter: no plotting dependency is added. The
  Min/Max readout formats a short `String` per frame, while the rings and
  decimation still allocate nothing. Each graph is decimated to one min/max
  pair per pixel column by a pure, egui-independent helper, so drawing cost
  follows the graph width rather than the 4096-sample history; taking the
  extremes of every column keeps an isolated single-sample spike visible.
- The trace is excluded from save states, like the audio buffer. Hard reset
  and save-state restore clear it (keeping the tap enabled); soft reset keeps
  it. Closing the monitor drops it.

## Considered Options

- **Expose channel outputs through `NesMcu`/`MachineView` instead of a tap.**
  Rejected: reading at frame end gives one instantaneous level, not a
  per-sample history, and the view is built per dot for plugins.
- **Reconstruct per-channel contributions from the mixed output.** Rejected:
  the pulse pair and the triangle/noise/DMC group feed shared nonlinear
  curves, so a per-channel split is ill-defined.
- **Record per CPU tick or per channel timer event.** Rejected: the mixer
  consumes channel outputs once per emitted sample; recording there matches
  the audio the user hears and keeps the ring one sample per output.
- **Persist the trace or monitor state in save states.** Rejected: debug
  history would grow the snapshot format and could be mistaken for emulation
  state.
- **Add a plotting crate.** Rejected: six simple graphs do not justify a
  dependency or its allocation profile.

## Consequences

- `FrameOutput` grows one field; its single construction site changed and the
  other front ends compile unchanged.
- The trace is a boxed pointer in `Apu`, so the disabled struct stays small.
- v1 is a read-only scope: no zoom, trigger or channel toggles, and expansion
  audio is out of scope. All five APU channels and the mixed output are
  graphed; decimation bounds the painted primitives, and the Freeze checkbox
  pauses acquisition without pausing emulation.
- The core channel ring and the GUI mixed ring stay separate implementations
  (different element types and crates); they share only the capacity constant,
  and both seams have their own tests because the spec asks for both.
- Min/max decimation still reads every sample once: the width bound is on
  painted primitives, not on the scan, because a spike-preserving extreme
  cannot skip a sample.
- Under that decimation each column paints its min/max span plus hold
  connectors rather than a literal per-sample polyline; a per-sample polyline
  would defeat the cost bound.
- `FrameOutput.trace` is the per-frame public contract tested in core. The GUI
  draws after the borrow ends from the APU trace, so it cannot hold
  `FrameOutput`.
