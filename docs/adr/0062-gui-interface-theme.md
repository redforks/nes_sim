# Interface Theme Preference for nes_gui

## Status

accepted (spec #415; persisted preference applied at startup in #416,
Config > Theme menu selection in #417, this record completed for #418).

## Context

`nes_gui` always rendered its chrome in whatever appearance the GUI
framework defaulted to, and the user had no way to choose. A user whose
OS is set to light mode, or who simply prefers a light interface, could
not get one; a user who prefers dark on a light OS could not force that
either; and there was no way to say "follow my OS" as an explicit,
durable choice — any implicit behaviour was neither exposed in the UI
nor persisted, so it could not survive a restart or be discovered.

This must not be confused with the NES picture. The per-session **Video
Palette** (`ColorTheme`) changes how NES colours are rendered; that is
presentation of the emulated picture, not interface chrome, and it must
remain completely separate from the interface appearance setting. The
glossary therefore gives the chrome concept its own canonical term,
**Interface Theme**, and reserves `ColorTheme` vocabulary to the Video
Palette; bare "theme" on its own is ambiguous between the two and is
to be avoided. Internal identifiers, file names, locale keys, tests,
and documentation therefore use Interface Theme / `interface_theme`
naming. The explicit carve-out is the set of spellings this feature
does not own: the `Config > Theme` menu label text, the `[theme]`
`settings.toml` section, and the GUI framework's own `ThemePreference`
API names remain exactly as mandated.

## Decision

- **Scope: chrome only.** The Interface Theme is the `nes_gui`
  appearance choice — System, Dark, or Light — governing menus,
  windows, the status bar, and native window decoration only. It never
  changes the NES picture: the Video Palette (`ColorTheme`), the video
  filter, and frame rendering are untouched, and a custom palette or
  filter selection survives every theme pick unchanged.
- **Choices and the System default.** The choices are System, Dark,
  and Light, matching the framework's own `ThemePreference`
  vocabulary. No saved choice means System, so a first-run user gets
  an interface that follows the OS with no setup and no file written
  at startup. System is an explicit, visible choice the user can pick
  again after forcing Dark or Light.
- **Dark fallback for an undetectable OS.** Under System, an OS
  appearance that cannot be detected falls back to Dark (egui's
  `fallback_theme` default), so the interface is never blank,
  unreadable, or undecided. While the preference is System, OS
  appearance changes are tracked live with no user action; a forced
  Dark or Light choice is left alone by OS changes.
- **Never save the resolved value.** Absent or unusable saved state
  resolves to System for that launch only: the resolved OS appearance
  is never frozen into a saved Dark or Light choice. This deliberately
  differs from language detection (ADR 0044), which writes the
  detected choice once so a later OS change cannot flip the interface
  language — for the Interface Theme, following future OS changes is
  exactly the point of System, so freezing the first detected value
  would silently convert a System user into a forced Dark or Light
  user.
- **Failure behaviour: System for that launch, text untouched.** An
  absent section or key, an unrecognised value, a wrongly-typed value,
  or a malformed file all resolve to System for that launch, with the
  existing one-time config warning; the saved text is left untouched
  and nothing is written at startup. Only an explicit user pick writes
  the section. A bad value can therefore never break startup or
  silently destroy the user's file. The one exception to "a pick
  persists" belongs here too: on an unparseable `settings.toml`
  persistence is refused (the same file-preservation invariant as
  every other config module), the file is left untouched by design,
  and the pick applies for that session only. The config's `set`
  reports whether the pick persisted, so callers can tell the two
  outcomes apart.
- **Persisted spelling: `"system"`, not `"auto"`.** The choice is
  stored in the shared `settings.toml` as `[theme] preference = "..."`
  with the value exactly `"system"`, `"dark"`, or `"light"` — the
  framework's own `ThemePreference::name()` spellings, never a display
  name, a catalog label, or an enum debug name, so a label rename
  cannot invalidate a saved choice. Reading is exact: only the
  three canonical lowercase spellings count as saved, and a variant
  such as `"LIGHT"` or `" Dark "` is unrecognised (System for that
  launch, one-time warning, text untouched); saving always writes
  the canonical lowercase spelling. A pick persists the clicked
  value — including an explicit System pick when nothing was
  previously saved, so the recorded choice is distinguishable from
  "never chosen" — except on an unparseable file, where persistence
  is refused as described above and the pick applies session-only;
  `set` reports whether it persisted.
- **Live application, no restart.** The saved preference is applied at
  startup, and a pick from the menu applies immediately to the
  running app with no restart-required note: `Config > Theme` is a
  radio submenu placed directly after Language, with System / Dark /
  Light rows in that order; clicking a row applies, persists, and
  closes the menu. Picking from the menu does not pause emulation or
  suspend controller input (it is a menu action, not a modal window),
  and native window decoration stays in sync through the framework's
  `sync_window_theme`, left enabled. The System row keeps a plain
  stable label; the currently resolved OS appearance (dark, light, or
  unknown) is shown only in its hover text, fully translated for
  English and Simplified Chinese. There is no hotkey for the theme:
  the feature is menu-only.
- **Stock visuals only.** Dark and Light use the framework's stock
  visuals — no custom colours, spacing, or accent styling in this
  change. Font-size styling already installs into both Dark and Light
  appearances and keeps working under either; a theme pick restyles no
  hand-drawn colours elsewhere and audits none.

## Consequences

- A first-run or corrupted-config user launches following the OS (or
  Dark where the OS appearance is undetectable), and `settings.toml`
  gains a `[theme]` section only after an explicit pick.
- A System user who flips their OS between light and dark sees the
  interface follow live, while a forced Dark or Light pick is never
  overridden behind their back.
- An explicit System pick is recorded as `preference = "system"`,
  unlike selections where the default representation is an absent
  table (for example Adapter Selection's Automatic): returning to
  System from Dark or Light is a deliberate, persisted choice.
- Hand-editing `settings.toml` is the documented way to set the theme
  without the menu, and the three lowercase spellings are the only
  values that count as saved.
- The Video Palette, video filter, and every other persisted setting
  are unaffected by theme picks, and vice versa: picture presentation
  and interface appearance stay independent.

## Alternatives

- **Hard-coded Dark default.** Rejected: nothing saved would launch
  Dark on a light OS (and on every OS that could have reported its
  appearance), forcing a pick before the interface could match the
  desktop. Absent or unusable saved state means System instead, with
  Dark kept only as the undetectable-OS fallback.
- **`"auto"` spelling.** Rejected: the framework's own name for the
  follow-the-OS choice is `"system"`, and the persisted values mirror
  `ThemePreference::name()` exactly (`"system"` / `"dark"` /
  `"light"`), so the file, the code, and the framework vocabulary
  agree. `"auto"` would be a second spelling for the same choice that
  nothing else recognises.
- **Tolerant parsing (trim + case-folding).** Rejected: unlike
  language tags, there are exactly three saved values, all lowercase
  framework spellings the app itself writes. Accepting `"LIGHT"` or
  `" Dark "` would give hand edits a second, undocumented spelling
  family to reason about; exact matching keeps "what counts as
  saved" a three-word list, and anything else falls back to System
  with a one-time warning and its text untouched.
- **Restart-required application.** Rejected: unlike Adapter
  Selection (ADR 0059), where the wgpu device is created once at
  startup and a changed selection can only apply on the next launch,
  an Interface Theme pick is just a context preference the framework
  swaps live, native decoration included. Making the user restart —
  or showing a restart-required note — would add friction for no
  technical reason and would interrupt a running game.
- **Freezing the detected OS value at first run (like language).**
  Rejected, deliberately unlike ADR 0044's language detection: saving
  the resolved Dark or Light once would stop the app following future
  OS changes, which is the entire purpose of the System choice.
  Absent/invalid means System every launch until the user picks.
- **Treating System as the absence of a choice.** Rejected: an
  explicit System pick when nothing was saved persists `"system"`,
  just like a Dark or Light pick, so the user's deliberate choice is
  recorded rather than indistinguishable from never having chosen.
- **A hotkey to cycle the theme.** Rejected for this change: the
  Config menu is fully operable and discoverable, and no new hotkey
  command or hotkey-settings entry is added.
- **Custom theme colours or a bespoke light appearance.** Rejected:
  the stock Dark and Light visuals are enough to expose the choice;
  custom colours would be a separate visual-design change.
- **Folding the choice into the Video Palette / `ColorTheme`.**
  Rejected: `ColorTheme` is the NES picture's rendition, owned by the
  Video Palette entry in the glossary. The Interface Theme governs
  chrome only and leaves the picture, the palette, and the filter
  untouched; bare "theme" is ambiguous between the two concepts and
  is avoided in docs and code, apart from the mandated spellings
  carved out in the Context above (`Config > Theme` label text,
  `[theme]` section, framework `ThemePreference` API).
