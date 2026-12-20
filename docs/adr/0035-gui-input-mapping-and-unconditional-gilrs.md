# GUI input mapping and unconditional gilrs

## Context

The Eframe Front End (`nes_gui`) accepted only a hardcoded keyboard layout and forwarded every controller edge to NES controller port A. A gamepad could not be used, a second player could not use port B, and a user could not change a key or pad button. ADR 0033 added gamepad input to `nescli` behind a default-on `gamepad` Cargo feature so the headless `--no-default-features` cross-compile path stayed dependency-free. `nes_gui` is a different front end: it is desktop-only, has no headless path, and needs a settings surface for the configurable input the spec (#258) asks for.

`gilrs` on Linux pulls in `gilrs-core` → `libudev-sys`, which needs the `libudev` development files and `pkg-config` at build time. `nes_gui` already needs ALSA development headers for `cpal` (ADR 0034).

## Decision

- `gilrs` is unconditional in `nes_gui`: no `gamepad` Cargo feature. The feature-gated pattern of ADR 0033 exists there to protect a headless cross-compile path that `nes_gui` does not have, while the Config > Input... window is part of the GUI's baseline.
- A pure, serializable input-config module (`nes_gui/src/input.rs`) owns the mapping model, defaults, persistence, validation, conflict checks and edge translation. A thin adapter (`nes_gui/src/gamepad.rs`) owns `Gilrs`, the two port slots, hotplug and held state.
- Bindings are per **Pad Port**: each port profile holds eight keyboard slots and eight gamepad slots indexed by NES button in canonical order (A, B, Select, Start, Up, Down, Left, Right). Port 1 keyboard defaults to `Z`, `X`, `Space`, `Enter` and the arrow keys; port 2 keyboard is unbound; both ports default gamepad to South, East, Select, Start and the D-Pad.
- The mapping persists as versioned JSON in `input.json` under the same app config directory as the Recent ROMs list. Every mutation writes it; a write failure is logged and the in-memory mapping still applies. A missing, corrupt or unsupported-version file yields defaults with a warning, and an unknown binding name degrades to unbound.
- After parsing, the config is sanitized: reserved bindings (`Escape`) are cleared, keyboard duplicates are cleared globally with the first binding in port order winning, and gamepad duplicates are cleared per port with the first row winning. The same gamepad button may drive different ports.
- Pads are assigned to ports automatically by connection order: the first connected pad drives controller A, the second controller B. Hotplug fills the first free slot, a third pad is ignored, and a disconnect releases every NES button that pad held before freeing the slot.
- Both ports accept keyboard and gamepad edges. The left stick stays a fixed D-Pad extra at a 0.5 deadzone; only digital buttons are bindable. While the input window is open, emulation pauses and all controller input is suppressed.
- On Linux, building `nes_gui` now needs `libudev` development files and `pkg-config` (for `gilrs`), in addition to the ALSA headers `cpal` already required.

## Considered Options

- **Copy `nescli`'s feature gate into `nes_gui`.** Rejected: `nes_gui` has no headless or cross-compile path to protect, and the input window is a baseline feature, so an optional gamepad would only add an untested feature combination.
- **Extract a shared input crate now.** Rejected: the two front ends keep their own native key vocabulary (winit vs egui) and the GUI's model is serde-backed and per-port, so the shared surface would be thin; the spec keeps the change scoped to `nes_gui`.
- **Pin a pad to a port by name or UUID.** Rejected: connection order is predictable enough for two pads and needs no identity persistence. Superseded by ADR 0036, which adds Pad Pins keyed on the pad's UUID.
- **Persist only on Apply or window close.** Rejected: a crash or a force-closed window would lose the configuration; immediate writes make the file the source of truth.
- **Fail startup on a corrupt config.** Rejected: settings must never block the emulator from running; defaults plus a warning is always recoverable.
- **Bind analog axes and triggers.** Rejected: the NES pad is digital, and axis binding would demand calibration and a deadzone UI.

## Consequences

- `nes_gui` links `libudev` on Linux; a machine without the development files cannot build it, and the requirement is documented in `AGENTS.md` beside the existing build commands.
- Keyboard and gamepad can drive both controller ports, and either can be reconfigured without a restart.
- The pure model is unit-tested without a window or hardware; the `gilrs` adapter stays manually smoke-tested.
- The input window pauses the game while it is open, so a binding press is never also played.
- Only two pads are used; a third waits until a port frees.
