# Rewind Buffer and Modal Rewind Input

## Context

A player who dies or makes a mistake in `nes_gui` had no undo: save states are
coarse and break the flow. The parent spec (#307) wants Forza-style rewind: a
rolling in-memory history while a ROM runs, pad Y to enter and step back, a
preview of the stored frame, and A/B to commit or cancel.

The pieces have to agree on a few things that are easy to get subtly wrong.
Capture must land on a state the existing save API accepts (the VBlank save
point). History must be bounded and scoped to one machine lifetime, or rewind
could restore a state from a different game, reset or save-state load. The mode
must own controller input completely while it is open, or the A used to commit
also reaches the game. And leaving the mode must deal with the audio already
queued for the abandoned future and with the frame pacer, or resume plays stale
sound or a catch-up burst.

## Decision

- **Pure module, GUI-owned wiring.** `nes_gui/src/rewind.rs` owns the ring
  buffer and the mode cursor and knows nothing about egui, gilrs or audio.
  `LoadState` owns one `Rewind` per running machine and wires it to the frame
  loop; the app owns the pad commands and the audio/pacer side effects.

- **Entry is the whole restore unit.** A `RewindEntry` holds the Snapshot DTO
  JSON from `snapshot::save_state_json`, the RGBA preview frame
  (`256*240*4`) and the emulated frame number. The DTO deliberately excludes
  the framebuffer, so the preview is captured beside it from the same PPU
  frame. No new core state format and no serde on core types.

- **Frame-boundary capture every 12 frames.** Capture happens right after a
  successful `process_frame`, only when `frame_no` is a multiple of 12, and
  never while Rewind Mode is active. The save point is VBlank entry, so every
  entry is a state `load_state_json` accepts. A capture that fails to save is
  logged and skipped, never fatal.

- **Capacity from depth.** `capacity = floor(depth_seconds * 60 / 12)`,
  minimum 1: 50 entries at the 10-second default. A `VecDeque` drops the
  oldest entry when full. Depth is a constant until the Rewind window (#315)
  makes it a setting.

- **Explicit mode cursor.** `cursor: Option<usize>` is `Some` exactly while
  Rewind Mode is active. Entering requires a non-empty buffer and starts at the
  newest entry. A Y tap subtracts 5 entries (one second) and saturates at the
  oldest index. Capture is refused while the cursor exists, so history cannot
  move under a preview.

- **Preview only, restore on exit.** Stepping updates the cursor and uploads
  the stored RGBA preview into the frame texture; the machine is untouched
  until commit or cancel. This keeps the buffer the single source of truth and
  makes a tap cheap.

- **Commit and cancel.** Commit truncates to the cursor entry (newer entries
  discarded, older history kept) and restores it. Cancel restores the newest
  entry and leaves the buffer unchanged. Both restore through
  `load_state_json`, clear a recorded halt only when the restore succeeds, and
  leave the mode on the same cursor if it fails. No redo: the future is gone
  after a commit.

- **Modal Controller 1 input.** Only the pad on Controller 1 drives the mode;
  defaults are Y = Rewind, A = Commit, B = Cancel (rebindable in #315). While
  the mode is active, every other NES edge is suppressed, the frame loop does
  not step, and repaints continue so pad polling keeps working. Entering clears
  Turbo latches, ends keyboard holds, releases every controller button and
  mutes the sink. Leaving unmutes, discards queued audio, re-arms the pacer and
  releases every button again before forgetting pad held state, so the next
  poll re-presses what is physically down. The pass that enters or leaves is
  suppressed too.

- **Machine-scoped history.** The buffer lives in the `Running` slot, so a ROM
  load starts a new empty one, and hard reset, soft reset (including an
  `ExecuteResult::ShouldReset`) clear it. A GUI save-state load must clear it
  when the GUI gains one (#316).

- **Overlay.** A compact translucent pill near the bottom of the frame shows
  the offset in seconds plus `A Resume` / `B Cancel`, localized through the
  catalog. It is drawn only while the mode is active.

## Considered Options

- **Restore the machine on every step and re-enter from there.** Rejected:
  stepping would mutate state before the player decided, and cancel would need
  a second snapshot of the live state. Previewing the stored RGBA frame keeps
  the decision atomic.

- **Keep the discarded future after a commit.** Rejected: no redo in this
  version, and keeping entries newer than the resumed point would offer
  restores into a timeline that already diverged.

- **Time-based capture with a timer.** Rejected: the save point is a frame
  boundary, and frame counting is already the pacer's unit. A 12-frame cadence
  is exact, testable and independent of wall-clock jitter.

- **Let history survive resets or ROM loads.** Rejected: a snapshot from an
  older machine lifetime can restore memory the new machine never had. Clearing
  is the only safe default.

- **Toggle mute through the user's Control > Mute setting.** Rejected: leaving
  Rewind Mode would then clobber the player's choice. The sink mute is the OR
  of the user setting and a temporary rewind mute.

## Consequences

- Memory is bounded by depth: about 1.7 MB of state plus about 12 MB of
  previews at 10 seconds, about 84 MB with previews at 60 seconds. Preview
  compression is deferred until memory demands it.
- Capture costs one Snapshot DTO save every 12 frames; measured at 356 us on
  NROM in release, negligible against a frame.
- Rewind reuses the existing save/load format, so entries stay valid across
  unrelated format work only while `SAVE_FORMAT_VERSION` matches. A version
  bump silently empties the buffer's usefulness; the restore error path keeps
  the mode from crashing.
- Holding Y to scrub faster (#314), the Rewind settings window (#315) and
  lifecycle hardening such as config-window interaction (#316) build on this
  cursor without changing the buffer contract.
