# NES GUI

The eframe GUI front end: menus, settings, input mapping, audio output and the
wgpu frame renderer. Source lives in `nes_gui/src/`; the frame shader is
`nes_gui/src/frame.wgsl`.

## Input and Turbo Mode

Each Pad Port has its own Turbo Mode: Latch (the default) toggles autofire
on a Turbo press, Hold runs autofire only while a Turbo binding is held.
Keyboard and gamepad sources feed one resolver per port in
`nes_gui/src/input.rs` (`TurboState`); device-side hold tracking lives in
`nes_gui/src/routing.rs` (keyboard) and `nes_gui/src/gamepad.rs` (gamepad).
See `docs/adr/0055-hold-turbo-mode.md` for the contract.

## Pause and Resume

The Control menu's Pause/Resume toggle (also the `PauseResume` hotkey, F5 by
default) freezes the machine and suspends controller input much like Rewind
Mode, but independently of it: it is runtime-only (no persisted setting),
preserves Turbo state, and is refused with nothing loaded, while halted, or
while rewinding. Buttons first pressed during the Pause queue nothing for
resume; holds from before the Pause re-press exactly once if still held.

## Licensing and shader provenance

`nes_gui` is GPL-3.0-or-later (`nes_gui/Cargo.toml`); the full license text is
`nes_gui/LICENSE`.

Before adapting any shader or weight table for a Video Filter:

- Use only GPL-3-compatible references. GPL-2.0-only sources are excluded; a
  source with no explicit license is not adapted.
- Record the source URL, commit and license in a comment near the adapted
  algorithm.
- Check the Video Filter contract in `docs/adr/0053-video-filter.md` first; it
  is the single home for filter behaviour and provenance policy.
