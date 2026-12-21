# GUI Output Gain

## Context

ADR 0038 added the Control > Mute toggle and deferred volume: "volume still
needs a UI and a persistence decision". `nes_gui` had no way to make quiet
recordings or mixes audible, and the APU Monitor made the gap visible: its
graphs show raw levels, so a user cannot tell a quiet mix from a quiet
setting. Mute alone is on/off and runtime-only, so any level control also
needed a place to persist beyond the session.

## Decision

- Output Gain is one linear GUI playback multiplier, `0.0..=4.0`, default
  `1.0`. It is applied to the mixed mono samples on the sink path only, after
  the APU Monitor tap, and the scaled sample is then clamped to
  `-1.0..=1.0` so a boost never sends an over-range value to the device.
- Mute still wins over any gain: the sink silences its output while muted,
  whatever the multiplier is.
- The gain persists in a new versioned `audio.json` (schema 1, a single
  `gain` field beside `version`). A value outside the slider range is
  clamped on load; a missing, corrupt or unsupported-version file loads
  `1.0` with a logged warning. Persisting it means the setting applies with
  the monitor closed and survives a restart.
- The gain never touches the APU Trace Tap, the GUI mixed ring, the graphs
  or the Min/Max readout: those stay at the ROM's raw levels, which is what
  makes the monitor a measurement rather than a view of the playback setting.
- There is no dB scale, no per-channel gain and no separate monitor-graph
  gain. `nescli` and `nes_web` are unchanged; this is a GUI playback
  preference.

## Considered Options

- **Persist gain in `input.json` or `font.json`.** Rejected: each file
  versions its own schema, and mixing a playback level into input mapping or
  font settings would make unrelated changes version each other. `audio.json`
  is the single-purpose home.
- **Keep gain runtime-only like Mute.** Rejected: a level is a preference a
  user expects to keep, and ADR 0038's deferral asked for a persistence
  decision, not another transient control.
- **Apply gain before the monitor tap.** Rejected: the graphs and readout
  would then show the scaled signal and hide the ROM's actual output.
- **Use a dB scale.** Rejected: one linear multiplier is simpler to persist
  and to reason about, and the slider range is narrow enough that decibels
  add vocabulary without adding control.
- **Per-channel or per-graph gain.** Rejected: the monitor is read-only in
  v1, and channel balancing is a different feature from playback level.

## Consequences

- Playback level is one more GUI-only setting; the sink receives samples that
  are already scaled and clamped.
- The monitor stays honest: muting or changing gain does not change what it
  records or draws.
- `audio.json` joins `input.json`, `font.json` and `hotkeys.json` in the app
  config dir, and each file migrates independently.
- The slider is a manual smoke test; the pure clamp and gain functions are
  unit-tested.
