# GUI font size as derived text styles

## Context

Spec #264 lets `nes_gui` users enlarge the UI text for high-density displays
or viewing distance. egui offers two levers: `pixels_per_point`, which scales
everything including the 256x240 emulator image and the layout, and the text
styles (`TextStyle::{Small, Body, Button, Monospace, Heading}`), which change
only text. The menu bar, each window and the status bar are separate `Ui`s
with separately cloned styles, and egui keeps a dark and a light style.

## Decision

- One global base size controls the whole GUI. `Body`, `Button` and
  `Monospace` use it directly, `Small` is 9/13 of it and `Heading` 18/13:
  exactly egui's default proportions (9px small and 18px heading against a
  13px body). The default base size is 13.0, egui's own body size, so a first
  run looks unchanged.
- Only text styles change; `pixels_per_point` is never touched, so the
  emulator image and the layout keep their size.
- The derived styles are installed with `Context::all_styles_mut`, so both
  themes and every surface (menu bar, windows, status bar) share one size.
- The base size is applied at the start of every pass: the Font window's
  draft while it is open, otherwise the accepted size. No per-widget styling.
- The setting persists as `font.json` in the app config dir, versioned like
  `input.json`. The schema already carries an optional `family` field with a
  serde default, so the later family picker (#266) needs no version bump.
  A missing, corrupt or unsupported-version file falls back to the default
  size (13.0) with a logged warning, and the store is kept so the next change
  repairs the file.
- Config > Font... previews live; Cancel restores the size in effect when the
  window opened and persists nothing, Accept persists the draft.

## Considered Options

- **Default to 14.0 (`FontId::default`).** Rejected: egui's text styles
  default to 13px body, 9px small and 18px heading, so 14.0 would enlarge
  every label on first launch. The user story is that nothing changes until
  the setting is touched.
- **Scale `pixels_per_point`.** Rejected: it enlarges the emulator image and
  the layout along with the text, which the spec explicitly rules out.
- **Style each surface separately.** Rejected: three places to keep in sync,
  and a dialog opened later would miss the setting.
- **Store a size per `TextStyle` in the config file.** Rejected: one base size
  is the user-facing concept; the ratios are presentation detail.
- **Add the family field with a version bump.** Rejected: an optional field
  with a serde default is backward and forward compatible, so version 1 can
  already carry it.

## Consequences

- Text grows but padding and window sizes do not: at large sizes layouts
  reflow and some rows clip, which is accepted over scaling the image.
- The size is clamped to the slider range (8..=32) on load and on choose, so a
  hand-edited file cannot produce unusable text.
- `font.json` is shared by size and family; #266 only fills the existing
  `family` field and extends the same module.
