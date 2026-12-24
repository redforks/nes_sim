# GUI Save State Envelope around the Snapshot DTO

## Status

accepted

## Context

`nes_gui` players had no durable checkpoint: the Rewind Buffer (ADR 0049) is
in-memory only, bounded to seconds and scoped to one machine lifetime, and
the GUI exposed neither save nor load even though the core Snapshot DTO and
`nescli` F5/F7 save/load already existed. A player who stops mid-game must
come back at power-on state.

The GUI also needs to start a session directly from a checkpoint: load a
save with no ROM loaded, or with a different ROM loaded, and switch to the
ROM the save belongs to without first hunting the ROM down by hand. That
needs the ROM to be identified from the save file itself, without changing
the core Snapshot DTO that `nescli`, the Rewind Buffer entries and the
frame-bench fixtures share.

## Decision

- **One shared pair of actions, GUI-only envelope.** File > Save State and
  File > Load State (after Recent ROMs, before Exit, each with its shortcut
  hint) and the rebindable `SaveState`/`LoadState` hotkey commands —
  Ctrl-S and Ctrl-L by default, with a persisted binding winning over the
  new default when the key is already owned — call one shared pair of
  app-level handlers. A GUI save file is a JSON envelope with two fields:
  `rom_path`, the canonicalized absolute path of the ROM the machine was
  built from, and `snapshot`, the unchanged core Snapshot DTO as a nested
  JSON value. No DTO field or format version changes, and no migration is
  introduced.

- **Canonicalize at save time, or refuse before writing.** The stored path
  is the session's ROM path canonicalized at save time, stored exactly as
  the platform canonicalization returns it and required to be valid UTF-8
  (never lossily mangled). If canonicalization fails — the ROM file was
  moved or deleted after loading — the save refuses before writing
  anything, even though the game is still running from memory.

- **Transactional save.** The envelope text is written and synced to a
  temporary sibling file, then renamed over the target. Any failure
  removes the temporary file best-effort, preserves a previous file at the
  target, and reports one status-line failure carrying the underlying
  error; the machine runs unchanged. The save dialog is prefilled with the
  loaded ROM's directory and `<rom-stem>.state` and filtered to `state`;
  the native dialog's own overwrite prompt is accepted as part of the
  dialog, with no app confirmation of its own.

- **Peek before any ROM is read.** Loading unwraps the envelope when
  present, then reads the snapshot header through the core
  `peek_snapshot_header` helper (format version and `rom_sha256`, no DTO
  field names hardcoded in the GUI). A peek failure is a corrupt-file load
  failure before any ROM is touched.

- **In-place on a hash match; direct load otherwise, hard failure only.**
  If a ROM is loaded and its hash matches the peeked hash, the core loader
  restores in place and the stored `rom_path` is never consulted, so the
  restore succeeds even when the ROM file has moved. Otherwise the stored
  path is the only ROM source — no picker, no search of siblings or Recent
  ROMs, no relative-path repair: a missing, unreadable or invalid ROM file
  fails the load untouched. The switching branch builds a temporary
  machine from that ROM at the configured APU Sample Rate, verifies the
  full restore on it (version, hash and mapper refusals all happen inside
  the core loader before it mutates), and swaps it in only on success,
  before any visible side-effect. A plain Snapshot DTO file with no
  envelope carries no `rom_path` and loads only on that hash match.

- **Successful-load side-effects; failures touch nothing.** On success in
  either branch the Rewind Buffer is cleared, queued audio is discarded,
  pacing restarts, the APU Monitor history is cleared, Turbo and held-key
  state reset (live input re-presses on the next pass), any halt is
  cleared, and a user Pause is cleared — exactly as a ROM load or a reset
  clears Pause, so the Pause's Turbo preservation does not survive a load
  that ends the Pause. The in-place branch keeps the current machine,
  texture and settings. A switching load additionally behaves like a ROM
  load: the session takes the stored ROM path and file name, the ROM is
  recorded in Recent ROMs, and the active palette, configured APU Sample
  Rate and stereo settings are applied to the new machine (the sample rate
  is presentation state outside the snapshot, per ADR 0054, so the
  replacement is built at the configured rate). No preview frame is stored
  in the file; the frame already on screen (or the blank texture created
  when loading from empty) stays until the next emulated frame replaces
  it. Every failure — missing ROM, corrupt, truncated,
  wrong-version, wrong-mapper or wrong-hash save — leaves the empty state
  or the current machine, its Rewind Buffer, halt and Pause untouched, and
  reports one status-line failure.

- **Gating.** Save State acts only with a running machine (halted or
  paused included) and is disabled with no ROM loaded; Load State acts
  with no ROM loaded or with a running machine (halted included). Both are
  inert during Rewind Mode, so a save can never capture the previewed
  state and a load can never clobber the rewind cursor; the hotkeys
  inherit the existing config-window/capture suppression and
  first-press-only repeat handling. Cancelling either dialog changes
  nothing and leaves the status line alone.

## Considered Options

- **Implicit beside-ROM save path.** Rejected: the player chooses where a
  checkpoint goes, so the save dialog (prefilled with the ROM's directory
  and `<rom-stem>.state`) decides; no beside-ROM path is implied.
- **Store the ROM path inside the Snapshot DTO.** Rejected: the DTO is the
  shared core format behind `nescli`, Rewind Entries and the frame-bench
  fixtures; a GUI-only path field there would change its version and break
  every other consumer for a GUI-only concern. The envelope keeps the DTO
  semantically unchanged — no field or format-version change. (Saving
  parses the DTO text into a JSON value and pretty-prints the envelope,
  and loading re-serializes the nested DTO compactly, so the bytes differ
  even though the document does not.)
- **Re-pick or search for a missing ROM.** Rejected: searching sibling,
  Recent ROMs or picker-provided files for a hash match, or prompting to
  re-pick, hides which file was actually loaded. The stored path is the
  only source on a switching load, and its absence is one clear error.
- **Keep a preview frame in the file.** Rejected: the DTO deliberately
  excludes the framebuffer (ADR 0049 keeps previews beside Rewind Entry
  snapshots instead); a save file needs no picture to restore correctly.

## Consequences

- GUI envelope files are **not loadable by `nescli`**: the CLI loads plain
  Snapshot DTOs, so the envelope's top level has no header fields. In the
  other direction a plain DTO file written by `nescli` still loads in the
  GUI, but only on a hash match with the loaded ROM. This one-way
  interchange is the accepted trade-off for a self-describing GUI file.
- The stored absolute ROM path **leaks host directory structure** into the
  file and will usually not resolve on another machine; a switching load
  there fails on the missing path (an in-place load into the identical
  running ROM still succeeds, because the path is never consulted). That
  non-portability is the accepted cost of direct loading.
- Canonicalization at save time means a ROM moved after loading refuses
  the save, even though play continues from memory; a successful load from
  empty or a different ROM then also fails on that missing path.
- A save taken from a halted machine snapshots the halted CPU state
  through the core loader as-is; the GUI clears its own halt marker only
  on a successful load, after which the restored core state behaves
  exactly as the core dictates.
- The Rewind Buffer never survives a load (ADR 0049 now records this as
  shipped behaviour): there is no redo into the abandoned timeline, and
  no undoing a load.
