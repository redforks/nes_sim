# Stereo Widener and stream reopen

> Amended: the [Stereo APU Mix](0048-stereo-apu-mix.md) is mutually exclusive
> with the widener (enabling either turns the other off), and its live sink
> path reuses the reopen lifecycle below while bypassing the widener. The
> widener contract itself is unchanged.
>
> Amended: the playback controls moved from the APU Monitor window to the
> Config > Audio... window.

## Context

ADR 0034 gave the desktop front ends one shared live audio sink, and ADR 0038
and ADR 0043 added Mute and Output Gain. The sink still fed every device
channel the same mono sample, so even a stereo device played a single point in
the image. The APU Monitor made the gap visible: it shows the ROM's raw mono
mix, and there was no playback-side control that could spread it.

Widening needs some state the mono path never had: a delay line, a high-pass
and a width parameter. It also needs a device config with two channels, which
the existing opener deliberately does not choose (it prefers mono to avoid
needless channel duplication). Finally, the GUI's stream was opened once and
kept for the app's lifetime, so changing that config means replacing a live
stream without losing audio on a failed attempt.

## Decision

- The **Stereo Widener** runs only in the cpal callback, after resampling, so
  its 4 ms delay and 400 Hz one-pole high-pass follow the device rate. For mono
  input `x`, `s = high_pass(delay(x))`, `L = clamp(x + width * s)` and
  `R = clamp(x - width * s)`: the mono sum stays `2x` and only the
  high-passed part is spread, keeping bass centered. `width == 0` is
  bit-identical to the old mono duplication for in-range input on a
  two-channel device.
- Channel mapping is explicit: one channel bypasses the widener, two or more
  fill the first pair and leave the rest silent. Every written channel is
  clamped to `-1.0..=1.0`. Muted frames still drain the feeder and advance the
  widener state but write zero, so unmuting never replays a stale burst.
- **Stereo Width** is `0.0..=1.0`, default `0.5`, clamped on load. The bounds
  and the clamp live once in `nes_audio` (`MIN_STEREO_WIDTH`,
  `MAX_STEREO_WIDTH`, `clamp_stereo_width`); a non-finite value (`NaN` or an
  infinity) collapses to zero, so a corrupt setting never widens. It persists
  as `[audio.stereo_widener] width` beside `enabled`, which defaults to
  `false`. A missing table means both defaults.
- Gain and the widener are read and written as independent tables:
  `[audio]` for gain and `[audio.stereo_widener]` for the widener. A malformed
  widener therefore falls back alone instead of resetting gain. Writes merge
  leaf by leaf, so comments, other sections and unknown keys survive.
- The checkbox and width slider sit beside Output Gain in the Config >
  Audio... window; the slider is disabled while the checkbox is off. Both
  apply live, and persist when the interaction ends, matching Output Gain.
  There is no hotkey.
- The device request is explicit: `ChannelRequest::MonoPreferred` keeps the
  existing fewest-channels choice, while `ChannelRequest::Stereo` accepts only
  two-channel ranges. A stereo open prefers two channels at 44.1 kHz, falls
  back to the device default only when that default is two-channel, and fails
  otherwise. It never silently opens a mono stream.
- Enabling or disabling reopens the stream, trying the new one first. On
  success the new stream is swapped in, Mute and the effective width are
  reapplied, and the old stream is dropped (its queued audio is lost; the
  short gap is accepted). On failure the old stream stays, the toggle reverts
  and the device error appears in the status line. Disabling also sets width
  zero, so a device whose default config is stereo does not keep widening.
- The APU Trace Tap, monitor graphs, trace, recording and core output are
  unchanged: the widener is a sink-side playback effect.

## Considered Options

- **Read the widener as a nested field of one `[audio]` struct.** Rejected: a
  typo in `stereo_widener` would fail deserialization of the whole table and
  reset gain too. Independent reads keep the blast radius to one section.
- **Persist the widener in its own file.** Rejected: ADR 0045 puts every GUI
  preference in one `settings.toml`, and the widener is a GUI preference.
- **Keep the toggle without reopening the stream.** Rejected: a mono stream
  cannot carry a left/right pair, so the effect would be inaudible on exactly
  the devices it targets.
- **Drop the old stream before opening the new one.** Rejected: a failed open
  would leave no audio at all. Trying the new stream first bounds the failure
  to "nothing changed".
- **Require 44.1 kHz stereo or fail.** Rejected as too strict: a device that
  only offers stereo at another rate can still play it (the sink resamples),
  and the spec only asks for 44.1 kHz "when one exists". A mono default is
  still refused.
- **Accept any channel count for the stereo request.** Rejected: a six-channel
  config chosen by the mono preference would still be a single widened pair,
  and a one-channel config would silently drop the effect.

## Consequences

- The sink trait already had `set_stereo_width` from #304; the GUI now owns the
  setting and forwards it, and opening a stream applies the remembered width
  beside Mute.
- The opener gained a second entry point (`open_stereo`) and a channel request
  parameter; `nescli` keeps calling `open()` and is unchanged.
- A reopen can fail on backends that refuse a second stream while the first is
  open (exclusive-mode WASAPI, some ALSA `hw:` devices); the toggle then
  reverts, which is the honest outcome. This is a manual smoke-test concern.
- The widener settings are one more GUI-only setting; the monitor stays
  honest because it taps before gain, mute and widening.
