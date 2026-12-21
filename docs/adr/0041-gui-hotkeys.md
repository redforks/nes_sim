# GUI hotkeys

## Context

`nes_gui` had no keyboard shortcuts: Mute, Hard Reset, Soft Reset, opening the
Input window and Exit were menu-only. Controller **Bindings** can use almost
any key, so adding shortcuts needed an explicit ownership rule instead of one
feature silently stealing a key from the other. The spec (#267) also asks for
exact modifier matching, persistence, conflict refusal in both directions and
menu hints, while keeping controller input working unchanged for plain keys.

## Decision

- A **Hotkey** is a GUI command shortcut, distinct from a controller
  **Binding**: one `HotkeyCommand` (Mute, Hard Reset, Soft Reset, Input,
  Hotkeys, Exit) assigned to an egui `Key` plus the raw Ctrl, Alt, Shift and Mac
  Cmd flags. It drives the front end, never a NES button on a **Pad Port**.
  The model lives in the pure `nes_gui/src/hotkeys.rs` module, in the style of
  the Input Mapping module.
- Matching is exact on the stored raw flags: Ctrl+S does not fire for
  Ctrl+Shift+S. egui's derived `command` flag is a platform convenience, so it
  is neither persisted nor matched; a Mac Cmd binding persists as Cmd and shows
  as Cmd on every platform rather than being remapped or displayed as Ctrl.
- Modified keys are reserved for hotkeys. A press carrying any modifier never
  starts a controller hold and is never sent to the controller; it fires an
  exactly matching hotkey if one exists and otherwise does nothing. A release
  reaches the controller only when that key began a controller hold, tracked
  in a per-key held set. This prevents both stuck buttons and spurious
  releases that could clear a Turbo latch or a gamepad hold.
- For unmodified keys a controller **Binding** wins: if the key owns a
  controller cell (normal or Turbo, either port) the controller receives it
  and an unmodified hotkey on the same key does not fire. Otherwise an exactly
  matching hotkey fires and the controller still receives its normal edge.
- Capture refuses conflicts in both directions: an unmodified hotkey cannot be
  captured on a controller-owned key, and a controller cell cannot be captured
  on a key owned by an unmodified hotkey. Modified hotkeys may share the base
  key with a controller binding. Exact duplicate hotkey combinations are always
  refused and the owning command is named.
- Defaults are Mute `M`, Hard Reset `Ctrl+H`, Soft Reset `F2`, Input `Ctrl+I`,
  Hotkeys `Ctrl+K`, Exit `Ctrl+Q`. F5 and F7 stay free for future save/load
  state commands. `Escape` is reserved (capture cancel, then window close) and
  sanitizing clears it from every row.
- Bindings persist to `hotkeys.json` beside `input.json` in the app config
  directory as versioned JSON. A missing, corrupt or unsupported-version file
  loads defaults with a warning; an unknown command name is ignored and an
  unknown key name degrades that row to unbound. Duplicate exact combinations
  are cleared on load with the first command winning.
- The Input and Hotkeys windows are mutually exclusive. While either is open
  (or a capture is armed) emulation pauses, controller edges are suppressed and
  hotkeys do not fire, so a key pressed in a dialog can never also play.
- Mute is a checkable Control menu item: a check mark shows the state and the
  formatted shortcut hint stays visible, including on a disabled item. The menu
  and the Mute hotkey share the same toggle path.
- Hotkey evaluation happens on key press only, never on OS repeat: one press is
  one action. This repeat gating is intentionally GUI-local. The spec keeps
  `nes_gui` on its own direct machine loop and does not reuse `nescli`'s
  `Action` vocabulary or `frame_driver` policy, so the GUI owns its own
  suppression, repeat and precedence rules instead of routing them through the
  shared driver.
- "Menu order" in the hotkey model means the Hotkeys window row order (the
  order the spec lists the commands), not the top-level menu-bar layout. It is
  load-bearing because sanitizing keeps the first command's duplicate.

## Considered Options

- **Reuse `nescli`'s `Action` vocabulary and frame driver.** Rejected by the
  spec: the two front ends have different available commands and no shared
  crate, and the GUI drives the machine directly rather than through the
  per-frame policy in `nescli/src/frame_driver.rs`.
- **Let a hotkey always win its key.** Rejected: a controller button would
  silently stop working for a player who never configured hotkeys. Plain keys
  therefore stay with the controller, and only modified keys are reserved.
- **Match on egui's derived `command` flag.** Rejected: it aliases Ctrl on
  Linux/Windows and Cmd on macOS, which would make Ctrl and Cmd indistinguishable
  and lose a persisted Mac Cmd binding's meaning on another platform.
- **Forward a modified press to the controller as well.** Rejected: Ctrl+S would
  still press controller S and could stick a button whose release is also
  modified. The held set makes the routing one-way and release-safe.
- **Persist hotkeys inside `input.json`.** Rejected: the spec keeps hotkey
  configuration separate from controller bindings, and a shared schema would
  make either change version the other file.
- **Use a plain checkbox for Mute.** Rejected: the spec wants one checkable menu
  item that can also carry shortcut text; `Button::selected` only tints, so the
  check mark supplies the visible state.

## Consequences

- A modified key no longer reaches the controller; this is an intentional
  behavior change from the old "every key is a controller key" rule.
- The routing truth table and the hotkey model are unit-tested without a
  window; the actual windows, capture interaction and menu hints are a manual
  smoke test.
- Hotkey config loading never blocks startup: bad settings degrade to defaults
  or unbound rows with a logged warning.
- A Mac Cmd binding loaded on another platform stays inert rather than being
  silently reinterpreted.

_Persistence update: ADR 0045 (one GUI settings file) supersedes the hotkey
persistence decision above; the rest of this record stands._
