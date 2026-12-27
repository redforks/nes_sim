# Home View Persistence: Recent Lists, the Thumbnail Store, and Auto Saves

## Status

accepted (spec #401; implemented in #402–#407), as amended by spec #408
(Home View refinements; implemented in #409–#413, closed out in #414).
The #408 amendment replaces three #401 settlements below: the Recent
Save States registry is deleted, the ~10-second periodic thumbnail
clock is deleted, and the unconfirmed text Remove button is replaced
by a confirmed corner icon. Everything else here carries over. ADR
0056 (the Save State envelope) is unchanged throughout.

## Context

The Home View (GLOSSARY.md) needs persisted artifacts in the
`nes_gui` config dir, beside `settings.toml`: last-loaded datetimes
on the existing Recent ROMs list, thumbnail images for tiles, and —
since #408 — one Auto Save per Recent ROMs entry so a tile can
Continue the exact moment the player left that game. The formats
must survive restarts and upgrades (including lists written by older
builds), must never touch the user's ROM and save files, and every
write/read failure must degrade to a logged warning, a refusal on
the status line, or a placeholder — never a failed load or save.

## Decision

- **Recent ROMs file, extended in place.** One line per entry, cap
  10, most-recently-loaded first. A stamped line is
  `<unix-seconds>\t<path>`; a legacy bare `<path>` line loads with no
  datetime and keeps its order (no file-mtime is ever substituted).
  The File > Recent ROMs menu and the single Recent Games tile grid
  share this list. Drop-on-failure intentionally diverges: a load
  attempted from the File menu drops the entry, while a Home tile
  click keeps the tile listed until manually removed.
- **Recent Save States registry: deleted (#412).** The registry
  (`recent_saves.txt`, cap 20), its tab, its recording hooks on GUI
  Save/Load State, and per-save thumbnails are deleted outright.
  Manual File > Save State / Load State work on user files exactly
  as before (ADR 0056). A pre-existing `recent_saves.txt` in the
  config dir is orphaned: never read, never deleted — it is simply
  inert leftover state from an older build.
- **Auto Save store (#409).** One GUI-owned slot per Recent ROMs
  entry under `<config_dir>/autosaves/`, named
  `<fnv1a64(entry-path-string)>.autosave` (the same keying as
  thumbnails). The file is a JSON wrapper
  `{rom_path, rom_sha256, captured_at, snapshot}`: the canonical ROM
  path (falling back to the entry path when it cannot be
  canonicalized), the hex SHA-256 of the in-memory ROM at capture
  time (PRG then CHR bytes, the hash the load paths already compute),
  the capture time in Unix seconds, and the unchanged Snapshot DTO
  (ADR 0056's envelope and DTO format version are unchanged; the
  wrapper is a private extension of the envelope shape). Writes are
  transactional (temp sibling + rename): a failed write keeps the
  previous Auto Save and is logged only. A missing slot reads as
  absent; a corrupt one also reads as unusable but still *exists*,
  so Continue can refuse it instead of silently fresh-loading.
  Manual removal, cap eviction, and Clear Recent delete the slot
  with the entry.
- **Capture triggers replace the periodic clock (#409/#410).** The
  outgoing machine's Auto Save and its Thumbnail (from the same
  presented frame) are captured at exactly three triggers:
  (a) entering Home View — running, paused, or halted;
  (b) app exit — File > Exit, the Exit hotkey, an OS window close,
  or eframe's shutdown hook, funneled through one exactly-once
  capture over any open surface, taking the live machine's state
  and ignoring any Rewind Mode preview cursor (mid-Rewind the
  presented frame is preview pixels, so the thumbnail is refreshed
  from the live machine's framebuffer, never from the preview);
  (c) immediately before a successful load replaces the current
  game — a fresh load of another ROM or a switching Save State
  load (prepared before the attempt, committed only when the
  replacement lands; one leaving-capture owner in `leaving.rs`
  runs every trigger, #434). Pause, resets, a same-ROM reload or Save/Load State, and
  any failed load capture nothing. There is no periodic capture:
  the former ~10-second thumbnail clock is deleted and thumbnails
  ride these same leaving triggers. Write failures at any trigger
  are logged only, keep the previous artifacts, and never block
  entering Home View, a replacement load, or app exit.
- **Continue and Replay (#409/#411).** A tile's image primary
  action is Continue when an Auto Save slot exists (even a corrupt
  one), a fresh ROM load otherwise (the ROM name below the
  thumbnail is plain text, not a target). Below the datetime a
  tile with
  an Auto Save carries explicit Continue and Replay buttons; one
  with none carries Replay only — never a dead Continue. Both reuse
  the existing load seams: Replay is the normal ROM load, Continue
  is the save-state load transaction (in place for the loaded ROM,
  switching build otherwise). Before restoring, Continue validates
  that the wrapper parses, the ROM file it names exists and its
  current contents still hash to the capture-time hash, and the
  DTO header is acceptable; any failure refuses with the load
  failure on the status line, leaves Home View open, keeps the
  tile and Auto Save, records nothing, and never silently falls
  back to Replay. A successful Continue or Replay counts as
  playing the game: the entry moves to the front restamped to the
  click time (the Auto Save's own capture time is never restamped).
- **Thumbnail store.** Full-frame PNGs in `<config_dir>/thumbs/`,
  one file per Recent ROMs entry:
  `<fnv1a64(path-string)>.png`. Writes go to a temporary sibling and
  rename, so a failed write keeps the previous thumbnail. A game's
  thumbnail is captured only at the leaving triggers above, from
  the same presented frame as its Auto Save. Eviction, Clear
  Recent, and manual removal delete the thumbnail file with the
  entry. (Save thumbnails died with the registry.)
- **Tiles and confirmed corner removal (#413).** Home View is the
  single Recent Games tile grid — no tab strip. Tile images render
  at exactly 256x240 points (the native frame size, placeholder
  included) at every window size and zoom. Each tile carries an
  always-visible corner ✕ over its thumbnail's top-right corner
  (28pt hit target, localized "Remove from Recent Games" tooltip,
  click isolated from the primary action). Clicking it opens a
  modal confirmation naming the game and stating that its Continue
  point will be deleted but the ROM file itself will not; Cancel
  or Escape leaves everything untouched (a backdrop click does
  not dismiss the modal), at most
  one confirmation exists at a time, and nothing behind the modal
  acts. Confirming deletes only the entry, its Auto Save, and its
  Thumbnail — never the ROM or any manual save file. There is no
  per-view Clear-all: File > Clear Recent already empties the same
  list the grid renders, Auto Saves and Thumbnails included.
- **Datetimes.** A tile's single date line shows the Auto Save
  capture time when a readable Auto Save exists, else the entry's
  last-loaded time, else no date (a legacy unstamped entry).
  Displayed as local `YYYY-MM-DD HH:MM`. Conversion is a hand-rolled,
  pure epoch-to-civil function taking an explicit UTC offset
  (unit-tested at calendar boundaries); `jiff` is used only to read
  the host's local offset at an instant.

## Consequences

- Older builds cannot read stamped Recent ROMs lines (the whole line
  becomes a bogus path), so downgrading loses the list's usefulness;
  the files are app-owned state and always were best-effort. Any
  future format change to these files needs the same migration care
  as the legacy bare-path lines got here.
- Thumbnails and Auto Saves are bounded presentation/state artifacts
  (≤10 PNGs and ≤10 slots, one per Recent ROMs entry), never
  sidecars beside the user's files; deleting the `thumbs/` or
  `autosaves/` directory only costs placeholders and fresh loads.
- A thumbnail shows the palette active at capture time; later
  palette changes do not re-render it (accepted in spec #401).
- No timer writes an Auto Save: a crash, kill, or power loss leaves
  Continue at the last clean leaving point. The previous Auto Save
  is never destroyed by a crash, only staled by it.
- An exit mid-Rewind updates the Auto Save from the live machine
  and refreshes the thumbnail from the same live frame (read from
  the machine's framebuffer, which previewing never touches), so
  the tile's picture matches the frame its Continue restores.
- The orphaned `recent_saves.txt` from pre-#412 builds stays on
  disk forever, ignored; it is app-owned state in the config dir,
  so the cost is a few dead lines in a directory the app owns.
