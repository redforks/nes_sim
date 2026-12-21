# GUI mute toggle as runtime state

## Context

ADR 0034 deferred mute and volume controls because mute would force
settings-persistence decisions. `nes_gui`'s Control menu now offers Mute.
The cpal sink buffers up to half a second of audio, so simply not feeding new
samples would leave queued sound playing after the toggle and would resume
unmuting into a drained queue.

## Decision

- Control > Mute is a checkbox over runtime-only state on the GUI audio slot.
  It is not written to `input.json` and starts unmuted on every run: it is a
  playback control, not a saved preference.
- Mute lives at the sink. `LiveAudio` gains a default no-op `set_muted`,
  `AudioOutput` delegates it, and `CpalAudioSink` stores an `AtomicBool` that
  its callback reads.
- While muted the callback emits silence but still drains the sample queue.
  Queued audio is discarded, so mute takes effect within one device callback
  and unmute resumes with fresh samples instead of a stale burst.
- The GUI applies its current mute state when a stream opens, so muting before
  the first successful ROM load still holds.

## Considered Options

- **Persist mute in `input.json`.** Rejected: it is transient playback state,
  and mixing it into the input-mapping schema would version that file for a
  checkbox.
- **Stop pushing samples while muted.** Rejected: already-queued audio keeps
  playing for up to half a second, and unmuting resumes into an empty queue.
- **Drop and reopen the stream on mute.** Rejected: stream churn can click and
  loses the open stream ADR 0034 keeps across reloads.
- **Add volume at the same time.** Rejected: one control, one change; volume
  still needs a UI and a persistence decision.

## Consequences

- Mute is immediate and independent of the emulation loop; the emulator keeps
  producing frames and samples while muted.
- Mute state is not shown in the status bar and does not survive a restart.
- The sink trait has one more method; sinks that do not buffer keep the
  default no-op.
