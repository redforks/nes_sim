# Port 2 Zapper Is Host-Owned State in nes_gui

## Status

accepted (spec #425; Port 2 device selection #426, mouse aim #427,
mouse trigger #428, snapshot/reapply contract #429, documentation
close-out #430).

Amended by [ADR 0064](0064-larger-zapper-cursor.md): the Zapper
cursor is a larger app-supplied OS cursor bitmap; the host-state,
input, snapshot and reapply contracts below stand.

## Context

Port 2 could only ever be a standard gamepad: `nes_gui` mapped
keyboard and gamepad bindings (plus Pad Pins and Turbo) onto both Pad
Ports, with no way to present the NES Zapper that Zapper games
read through `$4017`, even though `nes_core` already modelled a
connectable Zapper with an aim point and a trigger countdown. A game
expecting the Zapper therefore saw a disconnected port.

Three properties of the Zapper make a naive "aim at the pointer,
serialize everything" implementation wrong:

- **Pointer geometry is host presentation, not emulation state.**
  The displayed picture's pixel rectangle depends on window size,
  zoom, letterboxing and GUI layout. A pointer outside that rectangle
  (or on its far edge) has no NES coordinate; mapping it to an edge
  pixel (or to `(256, 240)`, whose 7x7 light-sense aperture bleeds
  into the edge rows) would make the game sense light where the user
  is not aiming. The off-screen aim also cannot be `u16::MAX`: the
  core adds the aperture radius to the aim in `u16`.
- **A Zapper aim that survives a freeze is a stuck gun.** Pause,
  Rewind Mode, config windows, the Home view, a halt, an unload, or an
  unfocused window must not leave a stale light reading, and a click
  made during such a state must not fire when the state ends.
  Likewise, clicks consumed by GUI menus/windows belong to the GUI,
  and holding or dragging the primary button must never autofire.
- **The core ORs pad B bits with the Zapper bits at `$4017`.**
  Switching Port 2 to the Zapper while a Port 2 button or Turbo
  engagement is held would leave that press reading forever unless
  the host releases it first.

Save states (including the GUI envelope, rewind history and Home
autosaves, which are built from the same snapshots) must therefore
not capture the Zapper connection or aim: those are re-derivable host
state (the persisted device selection plus the live pointer), and a
snapshot restored on a fresh machine would otherwise silently revive
(or lose) a connection the user did not choose in that session. The
one piece of Zapper state that *is* emulation state is the core's
in-flight trigger countdown (~100 ms hold), which games can observe
across a save boundary.

## Decision

- **Device selection lives beside Port 2's bindings, default
  Gamepad.** `Port2Device` (`Gamepad` / `Zapper`) in
  `nes_gui/src/input.rs` is persisted as `[input.port2] device` in the
  shared settings file, following the Turbo pattern: only the
  non-default `"zapper"` word is written, an absent or unknown word
  loads as Gamepad and leaves the file untouched on load. Selecting a
  device applies live with no restart and no pause. Port 1 is never
  affected, and there is no quick-toggle hotkey (a deliberate first-cut
  omission: the selector is fully discoverable in `Config > Input...`).
- **Selecting the Zapper suppresses, never deletes, Port 2 pad
  input.** Stored Port 2 keyboard/gamepad bindings, Pad Pin and Turbo
  settings are preserved verbatim. While the Zapper owns Port 2,
  Port B presses from either device and Port B Turbo
  presses/engagements are dropped at the resolver seam (releases
  still pass and clear state), and the Input window's Port 2 pad rows
  stay visible but disabled under a hint. Switching back to Gamepad
  restores the stored behaviour exactly. Turbo is *suspended*, not
  cleared: the resolver, keyboard and gamepad Port B engagements
  (latch, hold sources and autofire phase included) are preserved
  frozen exactly as a Pause/Rewind freeze preserves them, Port B
  steps are skipped while suspended, and switching back to Gamepad
  resumes them (a still-held key/trigger re-engages silently, one
  let go meanwhile disengages). Only genuine clear events (config
  open, focus loss, pad loss, halt, load) destroy Port B Turbo, as
  they do for Port 1.
- **Selecting the Zapper first releases Port 2.** `apply_port2_device`
  blanket-releases every held Port B button on the machine before
  connecting the Zapper (and suspends Port B Turbo as above),
  because the core ORs the two sources at `$4017` and a stranded
  press would keep reading.
- **Mouse aim over the displayed picture, off-screen everywhere
  else.** The pointer maps through the last presented frame rect
  cached by `show_frame` (input runs before drawing in a pass, so the
  mapping carries a one-pass lag): inside is `[min, max)` on both
  axes, floored and clamped to 0..=255 / 0..=239. Outside the
  picture (letterbox included), an absent pointer, or any non-live
  state resolves to the explicit off-screen sentinel `(1000, 1000)` —
  never `(256, 240)` and never an edge-clamped coordinate. The aim is
  live only while the Zapper is selected, the window is focused, a
  machine is running, the pointer is not over a GUI surface (a
  menu, popup, window or overlay above the picture — the pointer
  geometrically inside the picture but over GUI senses no light
  behind it), and no Pause, Rewind Mode, config window, Home view
  or halt applies; entering any such state pushes the aim
  off-screen so no stale light survives. The live gate is the one
  `ZapperLiveGate` derivation (`nes_gui/src/lib.rs`): aim, trigger
  and reapply all read it, and the aim itself is the named
  `ZapperAim` (`OnScreen{x,y}` vs `Offscreen`). The cached rect is
  trusted only while its presentation stamp (viewport rect,
  pixels-per-point, zoom, fullscreen) still matches the current
  geometry; a resize/zoom/fullscreen change invalidates it until
  the next `show_frame` presents the new rect, so no pass can aim
  or fire through last pass's geometry.
- **Only a fresh primary press inside the picture fires.** The
  trigger decision runs once per pass near the top of `ui`, before
  freeze handling can skip the normal path, and the primary-button
  down state is tracked on every pass, frozen or not. A fresh press
  (button was up) starting inside the picture while live fires once;
  holding never autofires, dragging a held pointer into the picture
  never fires, GUI-surface presses (a layer above the root, or a menu
  popup open at pass start, or the attribution modal) never fire, and
  a press made while frozen merely marks the button down — it is
  dropped, never queued across the freeze. The pointer is never
  locked or captured and no reticle is drawn into the picture; the
  Zapper cursor (a larger app-supplied OS cursor bitmap, ADR 0064)
  shows whenever the Zapper is selected and the pointer is over the
  presented picture (paused/frozen included, and including over an
  uncovered part of the picture while a config window is open — the
  gate still keeps the aim off-screen there), and the normal OS
  cursor shows over GUI surfaces/windows/menus and whenever the
  Gamepad is selected.
- **Connection and aim are excluded from snapshots; the trigger
  countdown is not.** `ControllerState` serializes only
  `zapper_trigger_cycles` (the core's in-flight hold); connection,
  aim and radius stay host-side. The GUI drives the core through the
  `session.rs` seam (`set_zapper_connected` / `aim_zapper` /
  `trigger_zapper`, no-ops unless a machine is running). A restored
  countdown alone reads no Zapper bits until the host reconnects —
  that is the contract, not a bug.
- **One reapply helper after every machine replacement.**
  `apply_port2_device()` is the single seam: it pushes the
  persisted selection plus the current live aim (live gate over the
  cached rect, else the sentinel) and is idempotent. This ADR is
  the only place enumerating the call sites; code comments point
  here instead of restating the list. Every path that creates,
  swaps, restores or resets the machine must call it afterwards:
  fresh and
  switching ROM loads, in-place save-state loads (including Home
  Continue), a successful live APU sample-rate swap (which rebuilds
  the machine from a snapshot), hard/soft resets, freeze resume
  (Pause/Rewind exit, which may have restored a rewound machine), and
  Input Reset Defaults (which also resets the persisted device to
  Gamepad, like every other setting it resets; selecting the
  Zapper likewise drops an armed Port B binding capture in the
  Input window, since that capture can no longer apply). A future
  machine-replacement path that skips the helper silently loses
  the Zapper; the e2e coverage in `nes_gui/src/e2e_tests.rs` names
  the paths above.
- **First cut, deliberately narrow.** No remappable Zapper bindings,
  no keyboard/gamepad Zapper controls, no extra mouse buttons or
  wheel, no autofire, no pointer lock/capture or drawn reticle (the
  cursor is a fixed app-supplied OS cursor bitmap, ADR 0064), no
  quick-toggle hotkey, and no sensitivity/calibration settings. The
  mapping is exactly the displayed picture rect; widening any of these
  is a new decision, not an oversight to patch silently.

## Consequences

- A user who picks Zapper in `device = "zapper"` gets a connected,
  mouse-aimed Zapper on every launch and after every load/reset/
  restore/swap, with the live pointer aim restored as soon as passes
  resume; a user who never picks it gets exactly today's Gamepad
  behaviour, and an unknown or malformed device word can never break
  startup.
- Save files, rewind history and autosaves stay free of host
  presentation state (window geometry, pointer position); re-saving a
  loaded state is byte-identical whether or not the Zapper was
  connected when it was taken. The only Zapper visible difference
  across a load is the carried trigger countdown, which expires
  naturally (~100 ms) on the freshly connected Zapper.
- Clicks are never stolen from the GUI and never replayed: a press
  during any freeze needs a release and a new press after the freeze
  ends, which is the same "held through a freeze stays dead" rule the
  rest of GUI input already follows.
- The Input window must keep showing Port 2's disabled rows (not
  hiding them): visibility is how the user learns their bindings are
  preserved rather than deleted, and the hint says so.

## Alternatives

- **Serializing connection and aim in the snapshot.** Rejected: they
  are host presentation state (persisted selection + live pointer),
  and a snapshot would revive a connection after the user switched
  back to Gamepad, or aim a restored game at a stale pointer position
  from another window geometry. Reapplying the persisted selection and
  the current aim after the load gives the same result without
  freezing host state into the format.
- **Modelling the Zapper as just another remappable binding.**
  Rejected: a Zapper aim is a continuous 2D pointer position mapped
  through the displayed rect, not a button edge; forcing it into the
  binding resolver would lose the geometry, the freeze gates and the
  fresh-press rule, and would invite keyboard/gamepad "aim" controls
  this first cut deliberately excludes.
- **Clamping outside pointers to the nearest edge pixel.**
  Rejected: the game would sense light along the border whenever the
  pointer is in a letterbox bar or off the picture. The explicit
  off-screen sentinel reads no-light, which matches "not aiming at
  the picture".
- **Pointer lock/capture with a custom reticle.** Rejected for this
  cut: it would fight the egui window system (menus, config windows,
  focus loss) and hide the GUI cursor behaviour the freeze gates rely
  on. The plain unlocked pointer plus the Zapper cursor over the
  picture (ADR 0064) is enough to aim, and every click remains
  visible to the GUI's own hit-testing.
- **Queueing a frozen click to fire on resume.** Rejected: input
  pressed during a freeze is dropped everywhere else in the GUI
  (Turbo, Playback Speed, pad edges); queueing the Zapper trigger
  would fire a shot the user aimed at a menu or a paused screen.
