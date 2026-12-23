# Stereo APU Mix

> Amended: the stereo controls moved from the APU Monitor window to the
> Config > Audio... window. The mix contract itself is unchanged.

## Context

The NES APU mixes every channel into one mono stream, and every front end,
recording and audio dump receives that same stream. On stereo hardware Pulse 1
and Pulse 2 therefore occupy the same point in the image, even though they are
independent channels. The Stereo Widener (ADR 0046) can spread that mono mix,
but it cannot place individual channels: it derives a side signal from the
already-mixed output, so Pulse 1 and Pulse 2 move together. Per-channel panning
and true stereo output from `nes_core` were explicitly out of scope in #303.

Listeners want a more interesting image built from the channels themselves:
Pulse 1 slightly left, Pulse 2 slightly right, Triangle and DMC centered, Noise
genuinely wide, and no change at all when the option is off. That needs an output
contract (where the stereo samples live), a pan law (how placement maps to
gains), a noise strategy (one generator would only duplicate the mono noise), a
save-state policy for the new effect state, and a scope decision for the front
ends that have no stereo UI.

## Decision

- **Opt-in, off by default, core-side mix.** `NesMachine::set_stereo_mix` is an
  explicit host presentation setting. When it is off, the APU does no stereo
  work and output is bit-identical to today. It is not persisted by the core,
  not a movie field and not part of save states; the GUI owns persistence.

- **Output contract.** `FrameOutput` gains `audio_stereo: Option<&[f32]>`:
  interleaved left/right at 44.1 kHz, present only while the mix is enabled.
  `audio` remains the mono mix, unchanged and bit-identical whether the option
  is on or off, and `audio_bytes()` remains its mono byte view. Both buffers
  drain per frame; the stereo buffer is cleared at `process_frame` start with
  the mono one. Web, CLI, movie, recording and dump consumers keep reading the
  mono field.

- **Mix point.** Pan weights scale each channel's raw level before the
  nonlinear pulse/TND curves. Each curve then runs once for the left sum and
  once for the right sum. With every weight at unity the two sides are
  bit-identical to the mono mix.

- **Attenuation-only pan law.** For position `p` in `-1..=1`, left gain is
  `1 - max(0, p)` and right gain is `1 + min(0, p)`. Center is `1/1`, `p = +0.25`
  gives `0.75/1.0`, and the extremes silence one side. No channel is ever
  boosted, so the existing mixer table ranges stay legal.

- **Fixed placement.** Pulse 1 is `-0.25`, Pulse 2 `+0.25`, Triangle `0`, DMC
  `0`; MMC5 Pulse 1 mirrors Pulse 1, MMC5 Pulse 2 mirrors Pulse 2, and MMC5 PCM
  is centered. The positions are named constants: they are taste calls and
  tuning changes one place.

- **Decorrelated Noise.** One noise channel controls two 15-bit generators.
  They share the timer, envelope, length and short-mode setting, and clock
  together, but the right generator uses a different primitive feedback
  polynomial and a deterministic nonzero seed. Each side receives its own
  generator at unity, so stereo noise is as loud as today's duplicated noise
  rather than 3 dB louder. Restore re-seeds the right generator from the saved
  left state, so no second generator enters the save format.

- **Stereo output stage.** One DC blocker per side with the mono path's
  coefficient, then a clamp to `-1.0..=1.0` on each side.

- **State lifecycle.** Hard reset and save restore reset the DC blockers and
  re-seed the right generator; soft reset preserves them like the rest of the
  mono APU state; toggling the mix resets them. Muted frames still advance both
  sides, so unmuting never replays a stale burst.

- **Save format.** `SAVE_FORMAT_VERSION` stays `3`. No stereo-effect state is
  serialized; mono state remains exact.

- **GUI ownership.** `[audio.stereo_mix] enabled` defaults to `false` and is
  read independently from `[audio]` and `[audio.stereo_widener]`, so a
  malformed section falls back alone. The Config > Audio... window holds the
  checkbox. While the mix is on, the Stereo Widener checkbox and slider are
  disabled, and enabling the mix turns the widener off first. The mixed graph
  stays the mono mix and the per-channel trace is unchanged.

- **Live sink.** `LiveAudio` and `AudioOutput` gain an interleaved-stereo push
  path: whole left/right frames, the same resample step per side, Output Gain
  per sample, a clamp, Mute honored, and the Stereo Widener bypassed. It fills
  the first device pair and silences the rest; a one-channel device receives
  `(L+R)/2` per frame. Enabling the mix reuses the widener's reopen lifecycle:
  try the stereo config first, and on failure keep the old stream, revert the
  toggle and show the device error.

- **Scope.** GUI-only exposure. Web/WASM, CLI playback, movies, recording and
  `--dump-audio` stay mono. No hotkey and no per-channel pan UI; the placement
  constants are fixed for this spec.

## Considered Options

- **Combine with the Stereo Widener.** Rejected: they are two strategies for
  the same problem. The widener derives its side signal from the mono mix, so
  layering it over the channel placement would double-process the image and
  blur the placement it was meant to create. They are mutually exclusive, and
  the mix wins when both are somehow set.

- **Boost the pan gains** (for example constant-power or a `+3 dB` center
  compensation). Rejected: a boosted sum can exceed the mixer table's legal
  ranges and clip before the output clamp. Attenuation-only keeps headroom, and
  keeping center at unity means the default image is unchanged.

- **Save the second Noise generator and bump the save format.** Rejected: an
  optional audio effect must not invalidate existing save states or create
  migration work. Mono state is exact, and the right generator is re-derived
  deterministically from the left one on restore, so a version bump would buy
  reproducibility that the re-seed already provides.

- **Change web, CLI or recording output too.** Rejected: those consumers
  expect one mono stream, have no stereo UI, and would otherwise change
  behavior for users who never opted in. GUI-only exposure keeps the WASM
  build, CLI playback, movies, recording and dumps stable.

- **Per-channel pan controls.** Deferred: the placement is a taste call and a
  UI would multiply the settings surface; fixed constants keep this cut small.

## Consequences

- The default path pays no meaningful cost: with the mix off the stereo buffer
  and its filters are not touched.
- Mono fold-down of the stereo Noise is 3 dB lower than the mono generator
  alone, an accepted mono-compatibility cost of giving each side unity.
- Save states stay compatible in both directions, and the save format version
  does not change.
- The GUI's live stream can now be opened in a stereo-input mode; a failed
  reopen reverts the toggle rather than losing audio.
- The APU Monitor keeps graphing the mono mix, so it continues to show ROM
  output rather than the playback placement.
- Pan positions and the decorrelation polynomial are audio taste calls: they
  are centralized so they can be retuned without touching the contract.
- The stereo path needs a manual smoke test on stereo hardware, including a
  restart for persistence and a one-channel device if one is available.
