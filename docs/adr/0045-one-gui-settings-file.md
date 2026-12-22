# One GUI settings file in TOML

> Amended: `[audio]` later gained the nested `[audio.stereo_widener]` table
> (see [ADR 0046](0046-stereo-widener-and-stream-reopen.md)) and then the
> nested `[audio.stereo_mix]` table (see
> [ADR 0048](0048-stereo-apu-mix.md)), and `[palette]` became a sixth
> top-level table (see [ADR 0047](0047-gui-video-palette.md)). The one-file
> decision is unchanged; the table count below is the historical record.

## Context

`nes_gui` persisted its preferences in five separate versioned JSON files:
the **Input Mapping**, the **Font Setting**, the **Output Gain**, the
**Hotkey** bindings and the **Language setting**. JSON cannot carry comments,
and the five-file split makes hand editing awkward: the user has to find and
open the right file for each preference. The split was deliberate. ADR 0041
and ADR 0043 kept hotkeys and the output gain out of `input.json` and
`font.json` because a shared schema would version unrelated settings
together. The user has now decided that the cost is no longer worth paying
(spec #296), and the app is not published yet, so there is no installed base
to carry over.

## Decision

- **One file, five sections.** Every persisted GUI settings body lives in
  `settings.toml` in the platform app config dir, as top-level tables:
  `[input]`, `[font]`, `[audio]`, `[hotkeys]` and `[language]`. The
  **Recent ROMs** list stays in its existing `recent_roms.txt`; it is an MRU
  list, not a setting.
- **TOML through `toml_edit` 0.25.22.** The workspace already locks
  `toml_edit`; the GUI adds it as a direct dependency. One crate parses and
  writes, so the document's comments and formatting are preserved by
  construction rather than by a second, custom serializer.
- **Format-preserving writes.** A save reads the current document, merges only
  the changed section leaf by leaf, and writes the document back. Comments
  and unknown keys in untouched sections survive, as do comments attached to
  keys that keep existing. Removing a key removes its comment; that is
  accepted.
- **Deep `Store` API.** `Store` stays a path handle. It owns
  `read_section`, `update_section` and `update_section_removing` instead of a
  generic whole-file serde write, so TOML parsing, merging and pruning are
  tested once. Each settings module keeps its own load/save seam and its own
  tests pointed at a temp `settings.toml`.
- **No version field.** Compatibility rests on optional fields, serde
  defaults and lenient parsing. A top-level `version` is added only when a
  change genuinely cannot stay compatible.
- **The older-build hazard is recorded, not solved.** An older build ignores
  an unknown `version` key (unknown keys are preserved, never rejected), so it
  may load a newer file with the wrong semantics. A version key alone
  therefore does not protect old builds: a future incompatible change must
  also be something an old build fails to parse or refuses to honour.
- **Missing means default.** An absent section, table or key falls back to the
  type's default. The file is written lazily, only when a value changes, so it
  records explicit choices rather than a wall of defaults.
- **Unknown keys are ignored and preserved.** No `deny_unknown_fields`: a typo
  is silently ignored, which is accepted for now.
- **Load failure policy.** A whole-file syntax error logs one warning and
  yields defaults for every section. If the document parses but one section
  is semantically invalid, only that section falls back.
- **Save failure policy.** If the existing file cannot be parsed, the save is
  refused and logged rather than overwriting a broken hand edit; the
  in-memory value still applies. Write failures are logged, never surfaced as
  a dialog.
- **Last writer wins.** External edits are not detected: no watcher, no
  reload, no backup file, no reload prompt.
- **No migration.** The old JSON files are ignored, without a log line, and
  left in place so the user can still inspect them.
- **No type renames.** Persisted types keep their `Config` names; only the
  file they read and write changed.

This deliberately reverses the separate-file rationale of ADR 0041 and ADR
0043. Those ADRs remain the record of why the split was chosen at the time;
their persistence clauses are superseded here, while their behavioural
decisions (hotkey matching and ownership, gain semantics) still stand. The
per-file persistence mechanics described in ADR 0035, 0039, 0040 and 0044 are
likewise historical; the behaviour they specify is unchanged.

## Considered Options

- **Keep the five JSON files.** Rejected: JSON has no comments, and the user
  has to find the right file for each preference.
- **Keep five separate TOML files.** Rejected: it fixes comments but not the
  split, which is the main complaint.
- **YAML, JSON5 or INI.** Rejected: TOML is the workspace's established config
  syntax for Rust, and `toml_edit` already preserves its formatting.
- **Rewrite the whole file from the typed configs on every save.** Rejected:
  it would drop comments and unknown keys from the other sections.
- **Add a version field now.** Rejected: there is no incompatible change to
  version yet, and a version key does not stop an older build from ignoring
  it.
- **Migrate the old JSON files.** Rejected: the app is unpublished and has no
  installed base; ignoring the files is simpler and keeps them inspectable.
- **Fold Recent ROMs into `settings.toml`.** Rejected: it is a
  most-recently-used list with different read/write behaviour, and it already
  works.

## Consequences

- One file to find and edit, and a hand-annotated file stays annotated across
  GUI writes.
- A GUI save re-reads the file first, so it preserves the other sections, but
  an external edit landing between that read and the write is still lost.
  That window is accepted as part of last-writer-wins.
- Unknown keys accumulate unreported; there is no schema validation.
- Without a version, an incompatible future change needs care: the older-build
  hazard above means compatibility cannot be inferred from a version key
  alone.
- The old JSON files linger, unused, until the user deletes them.
- The per-module tests keep working at the `Store` seam, and one cross-config
  round-trip test saves all five sections into one document, reloads them, and
  asserts that comments in untouched sections survive.
