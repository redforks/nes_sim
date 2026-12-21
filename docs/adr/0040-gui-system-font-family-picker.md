# GUI system font family picker

## Context

Spec #264 also lets `nes_gui` users pick any installed font family, not just a
size. egui has no notion of a named family beyond the two built-in lists
(`Proportional`, `Monospace`): a font is a key in `FontDefinitions::font_data`,
and each family is an ordered fallback list of those keys. A family entry that
names a missing key panics at layout time. font enumeration is platform
specific and must not leak into the GUI.

## Decision

- System font enumeration uses `fontdb` 0.24, wrapped in one `SystemFonts`
  type. fontdb types stay inside the wrapper; the rest of the GUI sees family
  names and a `LoadedFace` (bytes plus TTC face index).
- Families are deduplicated: one entry per family, preferring the face with
  normal weight and normal style, else the first face seen, sorted by name.
  egui text styles carry no weight, so a bold-only pick would not render bold
  anyway.
- The chosen face is inserted at index 0 of **both** `Proportional` and
  `Monospace`, and egui's built-in fonts stay after it. Fallback is list order,
  so a glyph the chosen font lacks still renders.
- A face in a TrueType collection is loaded with `FontData::index` set from
  fontdb's face index, so a TTC member renders the right face.
- The family persists in `font.json` beside the size (schema version 1 already
  carried the optional field). A saved family that is no longer installed
  silently installs the built-in font and **keeps** the saved name, so
  reinstalling the font restores the choice.
- Font discovery is lazy and cached: `SystemFonts` is scanned the first time it
  is needed and kept on the app. With no saved family, that is the first
  opening of the Font window. With a saved family it happens at startup,
  because whether that family is still installed can only be known by
  scanning; users who never opened the picker and have no saved family pay
  nothing.
- The filter is a case-insensitive substring match over family names.
- Definitions are reinstalled only when the previewed family changes, not
  every pass: comparing font bytes each frame would be wasteful.

## Considered Options

- **`fontique` for enumeration (already in the tree through eframe's
  `egui_system_font_provider`).** Rejected: it is an eframe transitive
  dependency, not one this crate declares, so depending on it directly would
  pin us to eframe's internal font version and API. Its public surface is
  built for shaping and script fallback; the picker needs a family's raw face
  bytes and TTC index for `FontDefinitions`, which `fontdb` exposes directly.
- **`font-kit` for enumeration.** Rejected: it pulls fontconfig/freetype on
  Linux as native dependencies.
- **List every face and let the user pick a weight.** Rejected: egui text
  styles cannot express weight, so the pick would silently render at the
  default weight.
- **Clear the saved family when it is missing.** Rejected: reinstalling the
  font would not bring the choice back, and a temporary mount would lose it.
- **Discover fonts at startup always.** Rejected: it delays launch for users
  who never change the font.
- **Replace the built-in families instead of prefixing them.** Rejected: the
  chosen font may lack glyphs (CJK, emoji, box drawing) that the built-ins and
  the system fallback cover.

## Consequences

- `font.json` is shared by size and family; Accept persists both at once.
- The family is applied to both egui families, so dialogs and the status bar's
  monospace text use the same typeface.
- The family list is a snapshot taken when the window opens; installing a font
  while the window is open shows up after reopening it.
