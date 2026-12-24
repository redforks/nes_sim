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

## Save State and Load State

File > Save State / Load State (also the `SaveState`/`LoadState` hotkeys,
Ctrl-S/Ctrl-L by default, rebindable, persisted bindings winning) share one
handler pair. Save is enabled only with a running machine (halted or paused
included); Load also acts with no ROM loaded; both are inert in Rewind Mode.
A GUI save file is an envelope (`rom_path` canonicalized at save time plus
the unchanged Snapshot DTO nested as `snapshot`), written transactionally
(temp sibling, sync, rename). Load peeks at the snapshot header, restores in
place on a ROM-hash match without consulting the stored path, and otherwise
builds and verifies a temporary machine from the stored ROM path — a
missing ROM is a hard failure — swapping in only on success. A plain DTO
file (as `nescli` writes) loads only on a hash match. A successful load
clears the Rewind Buffer, halt and Pause (like a ROM load/reset), resets
Turbo/held input, discards queued audio and clears the APU Monitor history;
a switching load also behaves like a ROM load (Recent ROMs, palette, APU
Sample Rate, stereo). Every failure leaves the machine — Pause included —
untouched. ADR 0056 owns the full contract.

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
