# NES GUI

The eframe GUI front end: menus, settings, input mapping, audio output and the
wgpu frame renderer. Source lives in `nes_gui/src/`; the frame shader is
`nes_gui/src/frame.wgsl`.

## Input and Turbo Mode

Each Pad Port has its own Turbo Mode: Latch (the default) toggles autofire
on a Turbo press, Hold runs autofire only while a Turbo binding is held.
Keyboard and gamepad sources feed one Turbo module
(`nes_gui/src/turbo.rs`, `TurboState`) that solely owns source identity,
the held-source set per port/slot, Latch/Hold transitions, the
three-on/three-off phase, and the suspend/resume/clear lifecycle;
`nes_gui/src/input.rs` keeps only the persisted bindings and mode.
The device adapters are transport only: `nes_gui/src/routing.rs`
(keyboard) and `nes_gui/src/gamepad.rs` (gamepad) report raw
press/release edges tagged with the resolved port, slot, and physical
source, and held snapshots at a resume, and classify nothing.
See `docs/adr/0055-hold-turbo-mode.md` for the contract.

## Port 2 Device and the Mouse Zapper

ADR 0063 (`docs/adr/0063-port2-zapper-host-state.md`) is the single
canonical contract for this feature: persisted `[input.port2] device`
selection, Port 2 suppression/Turbo suspension, mouse aim/trigger
gates, the off-screen sentinel, snapshot exclusion, and the one
`apply_port2_device` reapply seam with its enumerated call sites.
Do not restate that contract here; update the ADR instead. ADR 0064
(`docs/adr/0064-larger-zapper-cursor.md`) owns the Zapper cursor on top
of it: the larger 32x32 logical-point OS cursor bitmap (light arms,
dark outline, center gap, centered hotspot, scaled by
`pixels_per_point` and regenerated on a scale change, with the stock
crosshair as the unsupported-backend fallback), shown under the
existing Zapper-cursor visibility predicate, cleared everywhere
else except over in-picture painted overlays (rewind/status), which
keep it over the uncovered picture, with no size setting.

Agent hazards and recipes not in the ADR:

- Code map: `ZapperAim` / `ZapperLiveGate` / `FrameGeometryStamp`,
  the Zapper cursor bitmap builder `zapper_cursor_image` and its
  per-scale cache `ZapperCursorCache`, and the aim/trigger/cursor
  logic live in `nes_gui/src/lib.rs`
  (`show_frame` caches `displayed_frame_rect` + its stamp; `ui`
  refreshes the stamp and the pointer-over-GUI flag once per pass).
  `Port2Device` is in `nes_gui/src/input.rs`; Port B Turbo suspension
  is the Turbo module's `suspend_port` / `resume_port` /
  `step_frame_excluding` in `nes_gui/src/turbo.rs`, with the keyboard
  adapter's `HeldKeys::suspend_port_turbo` / `resume_port_turbo` in
  `routing.rs` and the gamepad adapter's `Gamepads::turbo_snapshot`
  in `gamepad.rs`.
- E2E recipes (`nes_gui/src/e2e_tests.rs`): freeze the pacer, settle
  with `run_steps(2)` so the rect is cached before hovering/clicking,
  and step a press with `run_steps(1)`. Read that module's doc
  comment before adding coverage.
- Harness traps: `port2_bits` (`peek(0x4017)`) exposes only the
  current serial bit, never the pad B button — use
  `port2_button_b_held` (serial reads with a separating bus cycle).
  `W` is Port 2's normal Right binding; use an unbound key (F8) for
  Turbo-key e2e. `layer_id_at` is area-rect based (menu/status panel
  areas count as GUI surfaces), so pick "uncovered picture" points
  clear of the panels and any open window.

## Playback Speed

Holding a Player 1 (Pad Port A) speed binding runs the machine at 4x
(fast) or 1/4x (slow); both held, or neither, is 1x, and release returns
to 1x. The pure resolver is `SpeedState` in `nes_gui/src/input.rs`;
remapped bindings live beside the Port A bindings in the shared
settings file (gamepad LeftTrigger2/RightTrigger2 by default, keyboard
unbound). Only Port A pad/keyboard sources count — Port B and Pad Pins
permutations never engage it. Unlike Turbo, speed is never preserved
across a suspension: entering Pause or Rewind Mode
(`suspend_input_for_freeze` in `lib.rs`), opening a config window,
losing the pad or window focus, halting, or loading a ROM/save state
clears the held modifier and forgets the device engagements, so a
still-held binding stays dead until released and pressed again.
Non-1x speeds feed the live sink silence instead of resampled audio;
see ADR 0057 (`docs/adr/0057-playback-speed-drops-audio-to-silence.md`).

## Pause and Resume

The Control menu's Pause/Resume toggle (also the `PauseResume` hotkey, F5 by
default) freezes the machine and suspends controller input much like Rewind
Mode, but independently of it: it is runtime-only (no persisted setting),
preserves Turbo state, and is refused with nothing loaded, while halted, or
while rewinding. Buttons first pressed during the Pause queue nothing for
resume; holds from before the Pause re-press exactly once if still held.

## Open ROM (File > Open, and the `OpenRom` hotkey)

File > Open (also the rebindable `OpenRom` hotkey, Ctrl+O by default, appended last in `HotkeyCommand::ALL` (#439)) and the `OpenRom` hotkey share one handler, `request_open_rom`: it opens the native ROM picker and hands the pick to the same load seam the File menu always used, while a cancelled picker goes through the cancelled-load seam and changes nothing. There is no new dispatch gate: like the always-enabled menu item, the hotkey fires with no ROM loaded, while running/paused/halted, and during Rewind, and it shows its shortcut hint in the menu like Save/Load State.

## Save State and Load State

File > Save State / Load State (also the rebindable `SaveState`/`LoadState`
hotkeys, Ctrl-S/Ctrl-L by default) share one handler pair. Gating: Save
only with a running machine (halted or paused included), Load also with
no ROM loaded, both inert in Rewind Mode. Key decisions: the GUI file is an
envelope around the Snapshot DTO, written transactionally; a load peeks
first, restores in place on a ROM-hash match, and otherwise switches to
the stored ROM path (hard failure if missing), swapping in only on
success; every failure leaves the machine untouched. ADR 0056 is the
canonical contract — see it for the full decision.

## Home View

File > Home (also the startup view when nothing is loaded) replaces
the frame area with the single Recent Games tile grid (the Recent
Save States tab and registry were deleted in #412; a pre-existing
`recent_saves.txt` in the config dir is orphaned and ignored — never
read, never deleted):
`home.rs` owns the view state and tiles (drawing, pointer and
the remove-confirmation modal only), `home_library.rs` is the
one Home View data owner (#437): it composes `recent.rs`'s
persisted MRU list, `thumbnails.rs`'s shared PNG store under
`<config_dir>/thumbs/` and `autosave.rs`'s per-entry Auto Save
slots under `<config_dir>/autosaves/` behind one config root
derived once, exposes ready tile descriptors (stamp: Auto Save
capture time when readable else last-loaded; primary action and
Continue/Replay buttons from slot existence, even corrupt), and
owns every deletion cascade (removal, clear-all, MRU-cap
eviction) returning the changed entry identities so the app
evicts its texture cache — it never holds textures and never
deletes a ROM file. `leaving.rs` owns leaving-game
captures (#434): the one owner every leave trigger funnels
through, deciding entry eligibility by file identity, pairing
the live machine's Snapshot DTO with its presented (or live,
mid-Rewind) frame, holding the app-exit exactly-once latch, and
writing immediate captures at once while conditional ones
(a fresh load of another ROM, a switching Save State load)
prepare before the attempt and commit only when the replacement
lands (discarded otherwise); ADR 0061 records the file formats and
settlements. Opening Home pauses a running machine with user-pause
semantics and Back resumes only a Home-caused pause. Back is shown
only while a ROM is loaded; with nothing loaded it is absent. Leaving a
loaded game captures that entry's Auto Save and refreshes its
thumbnail from the same presented frame, logging-only on write
failure; the triggers are entering Home (running, paused, or
halted), app exit (File > Exit, the Exit hotkey, or window close,
over any open surface — a mid-Rewind exit captures the live
machine and refreshes the thumbnail from its live frame, never
the preview), and
immediately before a successful load replaces it (another ROM
fresh-loaded, or a switching Save State load — prepared before
the attempt, committed only when the replacement lands).
Pause, resets, a same-ROM reload or
Save/Load, and any failed load capture nothing, and thumbnails
have no periodic capture. A Recent Games
tile whose entry has an Auto Save slot Continues it (in place, or
by switching to the stored ROM) instead of fresh-loading the ROM;
Continue validates the slot and the ROM file's current contents
before restoring and refuses on the status line otherwise. Below
its datetime such a tile also carries explicit Continue and Replay
buttons — Replay fresh-loads the ROM from power-on — while a tile
with no Auto Save shows Replay only. A
tile's datetime is its Auto Save capture time when readable, else
its last-loaded time. Clicking a tile's thumbnail otherwise loads
through the normal seams (a failed Home load keeps the tile, unlike
File > Recent ROMs which drops the entry); the ROM name below the
thumbnail is plain wrapping text, not a control. Tile images render at exactly
256x240 points (the native frame size, placeholder included) at
every window size and zoom. Each tile carries an always-visible
corner ✕ over its thumbnail (localized tooltip, click isolated
from the primary action) that opens a modal confirmation naming
the game; confirming deletes only the entry, its thumbnail, and
its Auto Save slot, never the ROM or save file, and Escape or
Cancel leaves everything untouched.

## Adapter Selection

The persisted GPU Adapter Selection lives in `[gpu.adapter]` in the
shared settings file: one field per Adapter identity component
(`backend`, `vendor`, `device`, `device_type`, `pci_bus_id`, `name`;
driver name/info are excluded by design). `AdapterSelectionConfig`
in `nes_gui/src/adapter.rs` reads it at startup; absent means
Automatic (no native adapter selector installed, so egui-wgpu keeps
its environment/high-performance choice), and malformed, partial,
missing, or surface-incompatible selections fall back to Automatic
for that launch with a warning, leaving the saved text untouched.
An explicit selection installs egui-wgpu's native adapter selector
before device creation and overrides the environment power
preference. A changed selection applies on the next launch. See
`docs/adr/0059-gpu-adapter-selection.md`.

`Config > GPU...` changes the selection: Automatic first, then every
enumerated Adapter from the wgpu render state at construction
(`name — backend — device type`, plus PCI bus ID when reported;
headless construction has no render state and shows only
Automatic). Clicking a row saves immediately (Automatic clears),
shows the Adapter in use now, and shows a restart-required note
exactly when the selection resolves to a different Adapter than
the one in use. Like the Audio window it is non-modal: opening it
never pauses emulation or suppresses controller input.

## Interface Theme

The persisted Interface Theme — the GUI chrome appearance choice
(System, Dark, or Light), never the NES picture, which the Video
Palette (`ColorTheme`) owns — lives in `[theme] preference` in the
shared settings file, spelled `"system"` / `"dark"` / `"light"`
(never `"auto"`, and exact: a variant such as `"LIGHT"` or
`" Dark "` is unrecognised). `InterfaceThemeConfig` in `nes_gui/src/interface_theme.rs` reads it at
startup; absent or unusable (unrecognised, wrongly typed, or
malformed) means System for that launch with a once-per-path warning, leaving the
saved text untouched and writing nothing at startup — the resolved OS
appearance is never frozen into a saved Dark/Light choice, unlike
language detection. Under System the OS appearance is followed live,
with Dark as the fallback when it cannot be detected; an explicit
pick persists, including System — except on an unparseable settings
file, which is left untouched by design: the pick then applies
session-only and `set` reports that it did not persist (see ADR 0062).
A pick applies immediately to
the running app (no restart note, no pause) and native window
decoration stays in sync; stock framework visuals only. See
`docs/adr/0062-gui-interface-theme.md`.

`Config > Theme` (directly after Language) changes it: System / Dark /
Light radio rows in that order; clicking a row applies, persists
(session-only when the settings file is unparseable), and
closes the menu. The System row's label stays plain and stable — the
currently resolved OS appearance (dark, light, or unknown) appears
only in its hover text, translated like the rows themselves. There is
no theme hotkey.

## Windows crossbuild

From a Linux host, `just build-nes_gui-windows` cross-compiles `nes_gui`
for `x86_64-pc-windows-gnu`; the artifact lands at
`target/x86_64-pc-windows-gnu/<profile>/nes_gui.exe`. Prerequisites are
probed fail-fast by the recipe — see the recipe comments in `justfile`
for install hints and the full build/audit contract, and
`docs/adr/0060-windows-gnu-crossbuild.md` for the decision (ABI choice,
profile fallback, DLL/subsystem gates, podman/MSVC fallback trigger).
A successful run proves the artifact's shape only — runtime smoke
testing is manual on a real Windows machine (#400, human-only), not
automated.

## GUI e2e tests

Headless widget-driving tests live in `nes_gui/src/e2e_tests.rs`:
`egui_kittest` over `NesGuiApp::with_loaded` with in-memory configs,
so no display, audio device, gamepad, GPU, `rfd` dialog, or real
`settings.toml` is touched. That module's doc comment is canonical
for the fixture shape and its hazards (settling with `run()` vs
`run_steps` under modal windows, hint-suffixed menu labels, glyph
and accessibility-check policies) — read it before adding coverage
there, and keep new hazards recorded there rather than restating
them here.

## Licensing and shader provenance

`nes_gui` is GPL-3.0-or-later (`nes_gui/Cargo.toml`); the full license text is
`nes_gui/LICENSE`.

Before adapting any shader or weight table for a Video Filter:

- Use only GPL-3-compatible references. GPL-2.0-only sources are excluded; a
  source with no explicit license is not adapted.
- Record the source URL, commit and license in a comment near the adapted
  algorithm.
- Check the Video Filter contract in `docs/adr/0053-video-filter.md` first
  (as amended/superseded in part by `docs/adr/0058-video-filter-native-scales.md`
  for per-filter native scales and multi-pass chains); together they are the
  home for filter behaviour and provenance policy.
