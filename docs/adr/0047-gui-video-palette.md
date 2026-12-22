# GUI Video Palette

## Context

NES video rendered through one embedded RGB rendition: `ColorTheme` in
`nes_core`, with the core default compiled in. Players normally compare the
common NTSC renditions, load a `.pal` file from another emulator, and expect
the choice to survive a restart. The GUI already owns config menus and one
shared `settings.toml` (ADR 0045), and `nes_core` already exposes
`NesMachine::set_color_theme`, so this is a GUI-owned presentation choice, not
an emulation concern. The CLI's `--palette <path>` stays path-only.

## Decision

- **The GUI owns the catalog; core keeps `ColorTheme`.** `nes_gui` ships five
  Builtin Palettes with stable kebab-case IDs (`default`, `digital-prime`,
  `magnum`, `smooth-v2`, `nes-classic`), each a compile-time embedded 192-byte
  payload of 64 RGB triples. Labels are localized presentation and are never
  persisted; the ID is. Adding a builtin is one variant, one payload and one
  catalog row.
- **Default is NES Default.** First run and every unresolvable selection render
  the existing core default; Digital Prime never silently becomes the default.
  The GUI's `default.pal` is a byte copy of the core default, and a unit test
  ties the two so a core default change cannot drift unnoticed.
- **One selection string.** `[palette] selection` in the shared
  `settings.toml` is `builtin:<id>` or `file:<path>`. One key means a builtin
  and a custom path can never both be saved. Custom files are referenced, not
  copied into the config directory.
- **Live application.** A successful change calls
  `NesMachine::set_color_theme` on the running machine immediately, and a newly
  loaded machine receives the active palette after construction, so selection
  order does not matter. The palette is presentation only and stays out of save
  states: restoring a state never recolors the game.
- **Custom-file failure policy.** A missing, unreadable or wrongly sized file,
  a malformed saved string or an unknown builtin ID never destroys the saved
  selection: the app renders the default, keeps the selection on disk and
  appends a localized reason to the status bar. An explicit pick that fails
  keeps the previous palette and selection. A later success clears the reason.
- **No filesystem watcher.** A custom file is read at startup and on each
  explicit pick. Editing it on disk changes nothing until it is picked again or
  the app restarts.

## Considered Options

- **Put the catalog in `nes_core`.** Rejected: the palettes are a GUI
  presentation choice, the core API stays unchanged, and the CLI does not need
  named builtins.
- **Persist an index or a label.** Rejected: reordering or translating the
  catalog would change what a saved value means. Stable IDs survive both.
- **Two keys, a builtin and a custom path.** Rejected: it admits invalid
  combinations that every reader would have to resolve. One string has one
  meaning.
- **Watch the custom file for changes.** Rejected: an external edit could
  recolor a game mid-play and would add a watcher thread and dependency for
  little gain; re-picking is explicit and predictable.
- **Copy the picked file into the app config directory.** Rejected: the file
  stays under the user's control, with no import step or stale duplicate.
- **Reset the saved selection when it fails to load.** Rejected: a hand-edit
  mistake or an unmounted drive must not lose the choice; reconnecting the file
  should restore it.
- **Swatches or a dedicated Palette window.** Deferred: this cut is text plus
  radio state, and the menu is enough to choose and see the active entry.

## Consequences

- A palette change appears on the next rendered frame; a paused or halted
  machine does not repaint on its own.
- The APU monitor and GUI chrome keep their own colors: only NES video changes.
- A saved custom path can go stale. The app keeps running on the default and
  the status bar explains why until the file returns or another palette is
  picked.
- Editing a custom `.pal` file requires picking it again; there is no
  background reload.
- The core default and the GUI copy are kept in sync by a test, not by
  construction, so a core change must update the GUI asset.

## Amendment: the About box is an in-app modal

The About Builtin Palettes box is drawn with egui (`AttributionDialog`)
instead of `rfd::MessageDialog`. On Linux, `rfd`'s xdg-desktop-portal backend
implements a message box by spawning `zenity`; when `zenity` is absent the call
logs an error and returns, so the menu item did nothing. The file dialogs keep
using `rfd`, because the portal serves those directly. The attribution is plain
text, the app already owns an egui context, and the modal works on every
platform without an external helper. The title is localized; the body stays
English.
