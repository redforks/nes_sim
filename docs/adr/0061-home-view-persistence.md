# Home View Persistence: Recent Lists and the Thumbnail Store

## Status

accepted (spec #401; implemented in #402–#407).

## Context

The Home View (GLOSSARY.md) needs three new persisted artifacts in the
`nes_gui` config dir, beside `settings.toml`: last-loaded datetimes on
the existing Recent ROMs list, a new Recent Save States registry, and
thumbnail images for tiles. The formats must survive restarts and
upgrades (including lists written by older builds), must never touch
the user's ROM and save files, and every write/read failure must
degrade to a logged warning and a placeholder — never a failed load
or save. ADR 0056 (the Save State envelope) is unchanged.

## Decision

- **Recent ROMs file, extended in place.** One line per entry, cap
  10, most-recently-loaded first. A stamped line is
  `<unix-seconds>\t<path>`; a legacy bare `<path>` line loads with no
  datetime and keeps its order (no file-mtime is ever substituted).
  The File > Recent ROMs menu and the Recent Games tab share this
  list. Drop-on-failure intentionally diverges: a load attempted
  from the File menu drops the entry, while a Home tile click keeps
  the tile listed until manually removed.
- **Recent Save States registry.** `recent_saves.txt`, one line per
  entry, cap 20: `<save-path>\t<rom-name>`. Order is MRU by record
  moment — every successful GUI Save State and Load State records
  (duplicates move to the front) — never sorted by file mtime; the
  displayed save datetime is the mtime, which is display-only. Save
  files stay at their user-chosen paths and are never moved or
  copied.
- **Thumbnail store.** Full-frame PNGs in `<config_dir>/thumbs/`,
  one file per key: `<fnv1a64(path-string)>.png`, shared by game and
  save entries (keyed by their own path strings). Writes go to a
  temporary sibling and rename, so a failed write keeps the previous
  thumbnail. A game's thumbnail is captured from the presented frame
  after about every 10 seconds of running time — never while paused,
  halted, rewinding, in Home View, or with a config window open —
  and overwritten in place. A save's thumbnail is captured at the
  moment of a successful Save State from the presented frame; Load
  State never captures. Eviction, Clear Recent, and manual removal
  delete the thumbnail file with the entry.
- **Removal affordance.** Each tile carries a plain visible Remove
  button deleting only the entry and its thumbnail. There is no
  per-tab Clear-all: File > Clear Recent already empties the same
  list the Recent Games tab renders.
- **Datetimes.** Displayed as local `YYYY-MM-DD HH:MM`. Conversion is
  a hand-rolled, pure epoch-to-civil function taking an explicit UTC
  offset (unit-tested at calendar boundaries); `jiff` is used only
  to read the host's local offset at an instant.

## Consequences

- Older builds cannot read stamped Recent ROMs lines (the whole line
  becomes a bogus path), so downgrading loses the list's usefulness;
  the files are app-owned state and always were best-effort. Any
  future format change to these files needs the same migration care
  as the legacy bare-path lines got here.
- Thumbnails are bounded presentation artifacts (≤30 PNGs), never
  sidecars beside the user's files; deleting the `thumbs/` directory
  only costs placeholders.
- A thumbnail shows the palette active at capture time; later
  palette changes do not re-render it (accepted in spec #401).
