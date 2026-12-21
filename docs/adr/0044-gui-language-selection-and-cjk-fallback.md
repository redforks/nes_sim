# GUI language selection and CJK font fallback

## Context

The desktop GUI has always rendered hardcoded English, and its fonts are
egui's built-ins, which carry no CJK glyphs. Spec #283 gives users a
`Config > Language` choice between English and Simplified Chinese, applied
immediately and persisted, with first-run OS locale detection and a system
font fallback so Chinese does not render as tofu. Two forces shape the design:
the catalogs are data that can drift from the code that looks keys up, and a
user's chosen font family must stay primary for Latin text.

## Decision

- **i18n runtime: `rust-i18n` 4.2.4.** One YAML catalog per locale under
  `nes_gui/locales` (`en.yml`, `zh-CN.yml`), each with `_version: 1`, flat
  dotted keys namespaced by UI area (`menu.config.language`). The runtime is
  configured with English as fallback and the `log-miss-tr` feature, so a
  missing translation shows English and warns instead of showing a raw key.
- **Canonical tags are `en` and `zh-CN`.** Any detected `zh*` locale maps to
  `zh-CN`, the only Chinese shipped, and everything else maps to `en`. The
  canonical tag is `zh-CN`, not `zh-Hans`, because rust-i18n's automatic
  territory fallback strips the region (`zh-CN` to `zh`) before it tries an
  explicit fallback. Display labels are the native names, `English` and
  `简体中文`; the menu entries are never translated.
- **The persisted value is the BCP 47 tag**, in `language.json`, versioned
  through the existing `config::Store`/`config::Versioned` scaffolding. It is
  never a display name or an enum debug name, so renaming a catalog cannot
  invalidate a saved choice. A missing, corrupt, unsupported-version or
  unsupported-tag file is treated as no saved choice.
- **Detection runs only when nothing usable is saved.** `sys-locale` 0.3.2
  reports the OS locale as BCP 47 on every platform. The resolved choice is
  written back immediately, so the file makes it explicit and a later OS locale
  change cannot flip the interface. There is no permanent "Follow System"
  option.
- **Font fallback extends the pure `definitions` seam** with an optional CJK
  face: the user's chosen family is inserted first, the fallback second, and
  egui's built-ins stay after both in `Proportional` and `Monospace`. The
  fallback is discovered through the existing fontdb-backed `SystemFonts` only
  while Chinese is active, by a family-name heuristic (fontdb exposes no glyph
  coverage query), and cached on the app. No font is bundled.

## Considered Options

- **Fluent or ICU message machinery.** Rejected: two languages, no plural or
  gender forms, and Chinese has no plural forms at all; YAML catalogs plus
  `t!` are enough.
- **A `serde_yaml` dev-dependency for the parity test.** Rejected: the
  catalogs are flat `key: "value"` lines, so a tiny test-only parser keeps the
  dependency list to the two new runtime crates.
- **Saving `zh-Hans` or the rust-i18n-resolved locale.** Rejected: the runtime
  strips the region, so `zh-CN` is the tag that actually resolves; a display
  name or debug name would couple the file to code identifiers.
- **Re-detecting on every run.** Rejected: the interface would flip when the
  OS locale changes, against the user's explicit choice. Writing the detected
  choice once makes the first run the only detection.
- **Bundling a CJK font.** Rejected: a full Han font is several megabytes; a
  system fallback is enough when one is installed, and a warning covers the
  rest.
- **Coverage detection with a second font parser.** Rejected for now: it adds
  a dependency to answer a question a name heuristic answers well enough, and
  real system-font discovery stays untested either way.

## Consequences

- `t!` is a runtime lookup, so a typo compiles: catalog parity (identical
  flattened key sets, no empty values) and missing-translation logging are the
  safety net.
- Missing-translation warnings need a logger to be visible; like the rest of
  the GUI's `log::warn!` calls they go nowhere until a logger is installed.
- The CJK face is cached for the app's lifetime: installing a CJK font while
  the app runs requires a restart.
- Only the `Config` menu is translated in #284; the remaining menus and
  windows keep English literals until their own tickets land.
