# Gamepad input through gilrs

## Context

`nescli`'s windowed front ends only accepted keyboard input (`nescli/src/input.rs`), and the windowless loop had none at all. The NES has two controller ports, but the keyboard only drove controller A. `gilrs` is a cross-platform game input library with hotplug, SDL-compatible mappings and cached pad state; it is polled through `Gilrs::next_event()` and brings no event loop of its own. On Linux it needs `libudev` and a `pkg-config` file at build time.

## Decision

- Add `gilrs` behind a default-on `gamepad` Cargo feature, so headless and Pi `--no-default-features` builds keep the dependency-free path.
- `nescli/src/gamepad.rs` owns `Gilrs` and two port slots. The winit front end polls it in `about_to_wait`, the windowless loop once per iteration, and both push the same `Action`s keyboard input uses.
- The first connected pad drives controller A, the second controller B: connection order, not player identity. Disconnect releases every held button and frees the slot for the next pad.
- Mapping: `South`→A, `East`→B, `Select`→Select, `Start`→Start, D-Pad→directions, left stick→D-Pad past a 0.5 deadzone. No triggers, right stick or gamepad hotkeys in v1.
- `Action` carries a `PadPort` so one press/release vocabulary addresses either NES controller. Movie playback filters gamepad actions through the existing `action_allowed`, and `--gamepad-overlay` stays record-only movie input.
- When `Gilrs::new()` fails, warn on stderr and continue keyboard-only.

## Considered Options

- **Drive gilrs from its own thread.** Rejected: `next_event()` is non-blocking and the front ends already tick at 60 FPS; a thread would only add a channel and shutdown handling.
- **Put `Gilrs` inside `FrameDriver`.** Rejected: the driver is front-end-free and hardware-free, and its unit tests should not need an input device.
- **Unconditional dependency.** Rejected: libudev is a C dependency that would break the headless cross-compile path `--no-default-features` exists for.
- **Use winit device events.** Rejected: winit has no gamepad API; raw device events differ per platform and would re-implement gilrs's mappings and hotplug.
- **Let a gamepad override movie input.** Rejected: recorded playback must stay deterministic.

## Consequences

- A default build now links libudev on Linux; a machine without it must drop the `gamepad` feature.
- Input is sampled once per frame (60 Hz), enough for NES buttons but not for sub-frame timing.
- The left stick uses gilrs's normalized Y (positive is up); the sign was corrected after testing with an Xbox One pad on Linux.
- Only two pads are used; a third is ignored until a port frees.
