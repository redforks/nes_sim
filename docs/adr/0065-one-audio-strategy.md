# One Audio Strategy for the Stereo Widener and Stereo APU Mix

## Status

accepted (supersedes the host toggle-pair mechanism of
[ADR 0046](0046-stereo-widener-and-stream-reopen.md) and
[ADR 0048](0048-stereo-apu-mix.md); their widener, mix, reopen and
persistence contracts stand).

## Context

The Stereo Widener and the Stereo APU Mix are mutually exclusive, but
the GUI held them as two independent booleans with a setter per effect.
Every consumer — the Audio window checkboxes, the stream reopen
transaction, the failed-reopen revert, the persisted pair of tables,
the machine's mix switch — had to re-derive "which one is on" and
re-impose the exclusion. The revert path restored raw flags supplied by
the caller, the commit wrote the tables in an order chosen by the
caller, and startup sanitization resolved a hand-edited both-enabled
file after the fact. A caller that saved one flag could therefore
restart the game with both effects enabled: the on-disk pair was never
the same object as the in-memory mutual exclusion.

## Decision

- **One choice, structurally exclusive.** `nes_gui::audio` owns a
  single `StereoStrategy`: an effect (`Mono`, `Widener` or `StereoMix`)
  plus the Stereo Width remembered for the widener. There are no
  per-effect toggles left to disagree; consumers ask the derived
  playback mode and effective width. The configured width is kept —
  and persisted in the widener table — while Mono or the Mix is the
  strategy, so switching back restores it (clamped; a non-finite saved
  width still collapses to zero).
- **One commit derives both tables.** The persisted
  `[audio.stereo_widener]` and `[audio.stereo_mix]` tables keep their
  names and meaning, but they are derived from the one choice and
  written in a single merge-write with one `CommitOutcome`. Exactly
  the chosen effect is enabled in the written pair, so a save made by
  this session can never restart with both enabled.
- **Loading resolves once, silently.** The two tables are still read
  independently, so a malformed table falls back alone and takes the
  other table's values with it. A hand-edited file enabling both
  resolves to the Stereo APU Mix (ADR 0048), and the resolved choice
  becomes the settled baseline without touching the file: the file is
  rewritten only when the user actually changes a value.
- **The reopen transaction snapshots the whole choice.** Choosing a
  strategy stages the target, reopens the stream through the injected
  opener, and only then commits — the common settings-commit outcome:
  `Rejected` (previous strategy restored whole, old stream kept,
  nothing written) when the reopen fails, `AppliedOnly` (the runtime
  keeps the new choice) when the reopen succeeds but the save is
  refused. Re-choosing the current strategy is `Unchanged`. Sample
  rate changes recreate machine and stream under the current choice,
  as before.

## Consequences

- The both-enabled state is unrepresentable in memory; the only way to
  reach it is a hand-edited file, which resolves to the Mix at load.
- Rollback cannot reassemble an inconsistent flag pair, and no caller
  orders the two table writes any more.
- Everything outside the choice is untouched: `nes_core` and `nes_audio`
  are unchanged, so the APU Monitor, save states, movies, recordings
  and mono output keep their existing behaviour, and a zero Stereo
  Width remains bit-identical mono duplication.

## Alternatives

- **Keep the two booleans and sanitize harder.** Rejected: the
  exclusion would still be a convention every consumer re-imposes,
  and the raw-flag revert and caller-ordered writes — the actual
  failure modes — would remain available to the next caller.
- **Merge the settings into one new persisted table.** Rejected:
  hand-edited and older `settings.toml` files rely on the existing
  table names and meanings; deriving them from the one choice keeps
  the file format stable while making the in-memory state singular.
