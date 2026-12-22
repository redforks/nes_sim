//! Rewind Buffer and Rewind Mode: the rolling history of frame-boundary
//! snapshots and the cursor that walks it.
//!
//! This module is pure: it holds the Snapshot DTO JSON, the RGBA preview and
//! the emulated frame number of every Rewind Entry, plus the mode cursor. It
//! knows nothing about egui, gamepads or audio, so the buffer rules (capacity
//! from depth, oldest eviction, stepping, clamping, commit and cancel) are
//! unit-tested without hardware.

use std::collections::VecDeque;
use std::time::{Duration, Instant};

use rust_i18n::t;

/// NES frames per second, the rate the capture cadence is expressed in.
pub(crate) const FRAMES_PER_SECOND: u64 = 60;
/// One Rewind Entry is captured every this many emulated frames.
pub(crate) const CAPTURE_INTERVAL_FRAMES: u64 = 12;
/// The default Rewind depth in seconds.
pub(crate) const DEFAULT_DEPTH_SECONDS: u32 = 10;
/// Bytes one RGBA preview frame costs in a Rewind Entry.
pub(crate) const PREVIEW_BYTES: usize = 256 * 240 * 4;
/// A nominal Snapshot DTO size for the memory estimate before any entry is
/// buffered. Measured on NROM in release; real snapshots vary by mapper.
pub(crate) const NOMINAL_SNAPSHOT_BYTES: usize = 34 * 1024;
/// Entries one Y tap steps back: one second of captured history.
pub(crate) const STEP_ENTRIES: usize = (FRAMES_PER_SECOND / CAPTURE_INTERVAL_FRAMES) as usize;
/// While rewind is held, one more entry is consumed every this long. An
/// entry spans 12 frames (200 ms of emulated time), so 50 ms per entry is
/// four times playback speed.
pub(crate) const HOLD_REPEAT: Duration = Duration::from_millis(50);

/// One Rewind command a Controller 1 pad or a modal keyboard key can drive.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub(crate) enum RewindCommand {
    /// Enter Rewind Mode, or step the cursor back while it is active.
    Rewind,
    /// Commit the previewed entry and resume.
    Commit,
    /// Return to the newest entry and resume.
    Cancel,
}

impl RewindCommand {
    /// Every command in binding-row order. Order is load-bearing: sanitizing
    /// keeps the first command's duplicate binding.
    pub(crate) const ALL: [Self; 3] = [Self::Rewind, Self::Commit, Self::Cancel];

    /// Number of commands, i.e. the binding slot count.
    pub(crate) const COUNT: usize = Self::ALL.len();

    /// Index into [`Self::ALL`] order.
    pub(crate) fn index(self) -> usize {
        Self::ALL
            .iter()
            .position(|known| *known == self)
            .expect("every command is in ALL")
    }

    /// The row label's catalog key and the stable persisted name, in one
    /// match so a new command cannot update one and forget the other. The
    /// name is a file format (`[rewind.pad]` keys): never translate it.
    fn texts(self) -> (&'static str, &'static str) {
        match self {
            Self::Rewind => ("rewind.command.rewind", "Rewind"),
            Self::Commit => ("rewind.command.commit", "Commit"),
            Self::Cancel => ("rewind.command.cancel", "Cancel"),
        }
    }

    /// The row label shown to the user, in the current interface language.
    pub(crate) fn label(self) -> String {
        t!(self.texts().0).to_string()
    }

    /// The stable name persisted under `[rewind.pad]` and `[rewind.keyboard]`.
    pub(crate) fn name(self) -> &'static str {
        self.texts().1
    }
}

/// What one pass of Rewind input resolves to, before the GUI acts on it.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub(crate) struct RewindInput {
    /// The command to act on. Outside Rewind Mode only Rewind survives.
    pub(crate) command: Option<RewindCommand>,
    /// Whether the Rewind command is physically held, for hold-scrub.
    pub(crate) held: bool,
    /// Whether this pass belongs to Rewind Mode: NES input is suppressed and
    /// emulation does not step.
    pub(crate) handling: bool,
    /// Whether this pass enters Rewind Mode from normal play. Entry is what
    /// clears Turbo latches and ends keyboard holds in the GUI.
    pub(crate) enters: bool,
}

impl RewindInput {
    /// Resolve one pass. `active` is Rewind Mode's state at the start of the
    /// pass; `pad` and `key` are this pass's command edges, `held` whether the
    /// Rewind command is physically down. Pad input wins over keyboard when
    /// both arrive.
    pub(crate) fn route(
        active: bool,
        enabled: bool,
        pad: Option<RewindCommand>,
        key: Option<RewindCommand>,
        held: bool,
    ) -> Self {
        let command = pad.or(key);
        if active {
            // Modal: every command acts, and NES input stays suppressed even
            // on a pass that carries no command.
            Self {
                command,
                held,
                handling: true,
                enters: false,
            }
        } else if enabled && command == Some(RewindCommand::Rewind) {
            // Rewind is the enter path from normal play; Commit and Cancel
            // mean nothing outside the mode and are dropped.
            Self {
                command,
                held: false,
                handling: true,
                enters: true,
            }
        } else {
            Self::default()
        }
    }
}

/// One captured frame: everything needed to preview and restore it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct RewindEntry {
    /// The Snapshot DTO JSON from the save API.
    pub(crate) snapshot: String,
    /// The RGBA preview frame (`256*240*4` bytes, row-major).
    pub(crate) preview: Vec<u8>,
    /// The emulated frame number the entry was captured at.
    pub(crate) frame_no: u64,
}

/// Ring-buffer capacity for a depth in seconds: `floor(depth * 60 / 12)`,
/// minimum 1 so a tiny depth still keeps one entry.
pub(crate) fn capacity_for_depth(depth_seconds: u32) -> usize {
    let entries = u64::from(depth_seconds) * FRAMES_PER_SECOND / CAPTURE_INTERVAL_FRAMES;
    entries.max(1) as usize
}

/// Estimated bytes `capacity` entries cost when snapshots average
/// `snapshot_bytes`: every entry holds one snapshot plus one preview frame.
pub(crate) fn estimated_bytes(capacity: usize, snapshot_bytes: usize) -> usize {
    capacity * (snapshot_bytes + PREVIEW_BYTES)
}

/// The rolling Rewind Buffer plus the Rewind Mode cursor.
///
/// `cursor` is `Some` exactly while Rewind Mode is active; index 0 is the
/// oldest entry and `len - 1` the newest.
#[derive(Debug)]
pub(crate) struct RewindBuffer {
    entries: VecDeque<RewindEntry>,
    capacity: usize,
    cursor: Option<usize>,
    /// When the next held step is due; `None` while rewind is not held.
    hold_next: Option<Instant>,
}

impl RewindBuffer {
    /// A buffer for `depth_seconds` of history.
    pub(crate) fn new(depth_seconds: u32) -> Self {
        Self {
            entries: VecDeque::new(),
            capacity: capacity_for_depth(depth_seconds),
            cursor: None,
            hold_next: None,
        }
    }

    /// Whether Rewind Mode is active.
    pub(crate) fn is_active(&self) -> bool {
        self.cursor.is_some()
    }

    /// Entries currently buffered.
    #[cfg(test)]
    pub(crate) fn len(&self) -> usize {
        self.entries.len()
    }

    pub(crate) fn is_empty(&self) -> bool {
        self.entries.is_empty()
    }

    #[cfg(test)]
    pub(crate) fn capacity(&self) -> usize {
        self.capacity
    }

    /// Resize the ring to a new capacity, trimming the oldest entries first.
    /// A cursor in Rewind Mode follows its entry and clamps to the oldest
    /// survivor. Returns how many entries were dropped.
    pub(crate) fn set_capacity(&mut self, capacity: usize) -> usize {
        // Capacity never reaches zero, so a buffer that had an entry still
        // has one: a cursor can never be left pointing past the end.
        let capacity = capacity.max(1);
        if capacity == self.capacity {
            return 0;
        }
        self.capacity = capacity;
        let mut removed = 0;
        while self.entries.len() > self.capacity {
            self.entries.pop_front();
            removed += 1;
        }
        if removed > 0
            && let Some(cursor) = self.cursor
        {
            debug_assert!(!self.entries.is_empty(), "capacity >= 1 keeps an entry");
            self.cursor = Some(cursor.saturating_sub(removed).min(self.entries.len() - 1));
        }
        removed
    }

    /// Mean Snapshot DTO size across buffered entries, or the nominal size
    /// before the first capture: the one input to the memory estimate that is
    /// not fixed by the format.
    pub(crate) fn average_snapshot_bytes(&self) -> usize {
        if self.entries.is_empty() {
            return NOMINAL_SNAPSHOT_BYTES;
        }
        let total: usize = self.entries.iter().map(|entry| entry.snapshot.len()).sum();
        total / self.entries.len()
    }

    /// Estimated bytes the buffer costs when full at its current capacity:
    /// one snapshot plus one preview frame per entry.
    pub(crate) fn estimated_bytes(&self) -> usize {
        estimated_bytes(self.capacity, self.average_snapshot_bytes())
    }

    /// Drop every entry and leave Rewind Mode. ROM loads and resets call
    /// this: history never spans machines.
    pub(crate) fn clear(&mut self) {
        self.entries.clear();
        self.cursor = None;
        self.hold_next = None;
    }

    /// Record one entry, evicting the oldest when full. Refused while
    /// Rewind Mode is active, so the cursor never moves under a capture.
    /// Returns whether the entry was stored.
    pub(crate) fn capture(&mut self, entry: RewindEntry) -> bool {
        if self.is_active() {
            return false;
        }
        if self.entries.len() == self.capacity {
            self.entries.pop_front();
        }
        self.entries.push_back(entry);
        true
    }

    /// Enter Rewind Mode at the newest entry. An empty buffer cannot enter.
    pub(crate) fn enter(&mut self) -> bool {
        if self.is_empty() {
            return false;
        }
        self.cursor = Some(self.entries.len() - 1);
        self.hold_next = None;
        true
    }

    /// The entry the cursor shows, while Rewind Mode is active.
    pub(crate) fn preview(&self) -> Option<&RewindEntry> {
        self.cursor.and_then(|cursor| self.entries.get(cursor))
    }

    /// The newest entry, regardless of the mode cursor.
    pub(crate) fn newest(&self) -> Option<&RewindEntry> {
        self.entries.back()
    }

    /// Step the cursor back one second, clamped at the oldest entry.
    /// Returns the entry now previewed.
    pub(crate) fn step_back(&mut self) -> Option<&RewindEntry> {
        let cursor = self.cursor?;
        self.cursor = Some(cursor.saturating_sub(STEP_ENTRIES));
        self.preview()
    }

    /// Whether the cursor sits on the oldest buffered entry, where rewind
    /// input is a no-op.
    pub(crate) fn is_at_oldest(&self) -> bool {
        self.cursor == Some(0)
    }

    /// Whether the cursor still sits on the newest entry: nothing was stepped
    /// back, so the live machine is already the newest state.
    pub(crate) fn is_at_newest(&self) -> bool {
        self.cursor.is_some() && self.cursor == self.entries.len().checked_sub(1)
    }

    /// Leave Rewind Mode without restoring anything, keeping the buffer. Used
    /// when the cursor never moved: restoring the newest entry would rewind
    /// the live machine to the last captured Frame boundary.
    pub(crate) fn leave(&mut self) -> bool {
        let was_active = self.is_active();
        self.cursor = None;
        self.hold_next = None;
        was_active
    }

    /// Advance a held Rewind press at `now`. The first call arms the repeat
    /// timer without stepping (the press edge already stepped); each later
    /// call at or past [`HOLD_REPEAT`] consumes one entry, catching up if the
    /// clock jumped, and clamps at the oldest entry. Returns the entry now
    /// previewed.
    pub(crate) fn hold_step(&mut self, now: Instant) -> Option<&RewindEntry> {
        let mut cursor = self.cursor?;
        match self.hold_next {
            None => self.hold_next = Some(now + HOLD_REPEAT),
            Some(mut next) => {
                while now >= next && cursor > 0 {
                    cursor -= 1;
                    next += HOLD_REPEAT;
                }
                // At the oldest entry there is nothing left to consume: park
                // the timer so a long hold cannot accumulate a backlog.
                if cursor == 0 {
                    next = now + HOLD_REPEAT;
                }
                self.cursor = Some(cursor);
                self.hold_next = Some(next);
            }
        }
        self.preview()
    }

    /// End a held Rewind press: the next hold starts a fresh repeat timer.
    pub(crate) fn release_hold(&mut self) {
        self.hold_next = None;
    }

    /// Seconds between the newest entry and the cursor, for the overlay.
    /// Fractional on purpose: entries are captured five per emulated second,
    /// so whole seconds would under-report the oldest entry's true span.
    pub(crate) fn offset_seconds(&self) -> Option<f64> {
        let cursor = self.cursor?;
        let newest = self.entries.len().checked_sub(1)?;
        let entries = newest.saturating_sub(cursor);
        Some(entries as f64 / STEP_ENTRIES as f64)
    }

    /// Where the cursor sits on the buffered range, `0.0` at the oldest entry
    /// and `1.0` at the newest, for the overlay's timeline bar.
    pub(crate) fn timeline_position(&self) -> Option<f32> {
        let cursor = self.cursor?;
        match self.entries.len().checked_sub(1) {
            None | Some(0) => Some(1.0),
            Some(newest) => Some(cursor as f32 / newest as f32),
        }
    }

    /// Commit the previewed entry: discard every newer entry, keep the older
    /// history and leave Rewind Mode. Returns the entry to restore.
    pub(crate) fn commit(&mut self) -> Option<RewindEntry> {
        let cursor = self.cursor?;
        self.entries.truncate(cursor + 1);
        self.cursor = None;
        self.hold_next = None;
        self.entries.back().cloned()
    }

    /// Cancel Rewind Mode: keep the buffer unchanged and return the newest
    /// entry to restore.
    pub(crate) fn cancel(&mut self) -> Option<RewindEntry> {
        self.cursor?;
        self.cursor = None;
        self.hold_next = None;
        self.entries.back().cloned()
    }
}

/// The two ways Rewind Mode ends by restoring an entry.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum RewindExit {
    /// Resume from the previewed entry and discard the newer future.
    Commit,
    /// Resume from the newest entry, leaving the buffer unchanged.
    Cancel,
}

impl RewindExit {
    /// The entry this exit restores, if Rewind Mode is active.
    pub(crate) fn target(self, rewind: &RewindBuffer) -> Option<RewindEntry> {
        match self {
            Self::Commit => rewind.preview().cloned(),
            Self::Cancel => {
                if !rewind.is_active() {
                    return None;
                }
                // Entering a non-empty buffer guarantees a newest entry.
                rewind.newest().cloned()
            }
        }
    }

    /// Apply the exit to the buffer after its entry was restored.
    pub(crate) fn apply(self, rewind: &mut RewindBuffer) {
        match self {
            Self::Commit => {
                rewind.commit();
            }
            Self::Cancel => {
                rewind.cancel();
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn entry(frame_no: u64) -> RewindEntry {
        RewindEntry {
            snapshot: format!("snapshot-{frame_no}"),
            preview: vec![frame_no as u8; 4],
            frame_no,
        }
    }

    fn filled(depth_seconds: u32, count: u64) -> RewindBuffer {
        let mut rewind = RewindBuffer::new(depth_seconds);
        for frame in 0..count {
            assert!(rewind.capture(entry(frame)));
        }
        rewind
    }

    #[test]
    fn capacity_comes_from_depth() {
        assert_eq!(capacity_for_depth(10), 50, "the 10-second default");
        assert_eq!(capacity_for_depth(30), 150);
        assert_eq!(capacity_for_depth(60), 300);
        assert_eq!(capacity_for_depth(1), 5);
        assert_eq!(capacity_for_depth(0), 1, "capacity never reaches zero");
        assert_eq!(RewindBuffer::new(10).capacity(), 50);
    }

    #[test]
    fn the_oldest_entry_is_evicted_when_full() {
        let mut rewind = RewindBuffer::new(1); // capacity 5
        for frame in 0..6 {
            assert!(rewind.capture(entry(frame)));
        }

        assert_eq!(rewind.len(), 5);
        assert!(rewind.enter());
        assert_eq!(rewind.preview().map(|e| e.frame_no), Some(5));
        // Stepping to the oldest shows the surviving first entry, not frame 0.
        for _ in 0..3 {
            rewind.step_back();
        }
        assert_eq!(rewind.preview().map(|e| e.frame_no), Some(1));
    }

    #[test]
    fn entering_an_empty_buffer_is_refused() {
        let mut rewind = RewindBuffer::new(10);
        assert!(!rewind.enter());
        assert!(!rewind.is_active());
        assert_eq!(rewind.preview(), None);
        assert_eq!(rewind.step_back(), None);
        assert_eq!(rewind.commit(), None);
        assert_eq!(rewind.cancel(), None);
    }

    #[test]
    fn a_tap_steps_back_one_second_and_clamps_at_the_oldest() {
        let mut rewind = filled(10, 12); // capacity 50, entries 0..=11
        assert!(rewind.enter());
        assert_eq!(rewind.preview().map(|e| e.frame_no), Some(11));

        assert_eq!(rewind.step_back().map(|e| e.frame_no), Some(6));
        assert_eq!(rewind.offset_seconds(), Some(1.0));
        assert_eq!(rewind.step_back().map(|e| e.frame_no), Some(1));
        assert_eq!(rewind.step_back().map(|e| e.frame_no), Some(0), "clamped");
        assert_eq!(
            rewind.offset_seconds(),
            Some(2.2),
            "the oldest entry shows its true fractional span"
        );
        assert_eq!(
            rewind.step_back().map(|e| e.frame_no),
            Some(0),
            "still clamped"
        );
        assert_eq!(rewind.offset_seconds(), Some(2.2));
    }

    #[test]
    fn a_full_second_is_exactly_five_entries() {
        assert_eq!(STEP_ENTRIES, 5);
    }

    #[test]
    fn capture_is_refused_while_rewinding() {
        let mut rewind = filled(10, 3);
        assert!(rewind.enter());
        assert!(!rewind.capture(entry(3)), "no capture during Rewind Mode");
        assert_eq!(rewind.len(), 3);
    }

    #[test]
    fn commit_discards_newer_entries_and_keeps_older_history() {
        let mut rewind = filled(10, 20);
        assert!(rewind.enter());
        rewind.step_back(); // cursor 14
        rewind.step_back(); // cursor 9

        let committed = rewind.commit().expect("committed entry");

        assert_eq!(committed.frame_no, 9);
        assert!(!rewind.is_active());
        assert_eq!(rewind.len(), 10, "newer entries are gone");
        assert!(rewind.enter());
        assert_eq!(
            rewind.preview().map(|e| e.frame_no),
            Some(9),
            "the committed entry is the newest"
        );
        assert_eq!(rewind.step_back().map(|e| e.frame_no), Some(4));
        assert_eq!(
            rewind.step_back().map(|e| e.frame_no),
            Some(0),
            "older history survived"
        );
    }

    #[test]
    fn cancel_restores_the_newest_and_leaves_the_buffer_unchanged() {
        let mut rewind = filled(10, 20);
        assert!(rewind.enter());
        rewind.step_back();
        rewind.step_back();

        let cancelled = rewind.cancel().expect("newest entry");

        assert_eq!(cancelled.frame_no, 19);
        assert!(!rewind.is_active());
        assert_eq!(rewind.len(), 20);
        assert!(rewind.enter());
        assert_eq!(rewind.preview().map(|e| e.frame_no), Some(19));
    }

    #[test]
    fn holding_consumes_one_entry_every_fifty_milliseconds() {
        let mut rewind = filled(10, 20);
        assert!(rewind.enter());
        let start = Instant::now();

        // The first held pass only arms the timer: the press already stepped.
        assert_eq!(
            rewind.hold_step(start).map(|e| e.frame_no),
            Some(19),
            "arming does not step"
        );
        assert_eq!(
            rewind
                .hold_step(start + Duration::from_millis(49))
                .map(|e| e.frame_no),
            Some(19),
            "not due yet"
        );
        assert_eq!(
            rewind
                .hold_step(start + Duration::from_millis(50))
                .map(|e| e.frame_no),
            Some(18),
            "one entry at 50 ms"
        );
        assert_eq!(
            rewind
                .hold_step(start + Duration::from_millis(99))
                .map(|e| e.frame_no),
            Some(18),
            "one step per interval"
        );
        assert_eq!(
            rewind
                .hold_step(start + Duration::from_millis(100))
                .map(|e| e.frame_no),
            Some(17),
            "two intervals, two entries"
        );
        // A clock jump catches up rather than dropping the missed intervals.
        assert_eq!(
            rewind
                .hold_step(start + Duration::from_millis(250))
                .map(|e| e.frame_no),
            Some(14),
            "three more intervals"
        );
    }

    #[test]
    fn releasing_stops_the_hold_immediately() {
        let mut rewind = filled(10, 20);
        assert!(rewind.enter());
        let start = Instant::now();
        rewind.hold_step(start);
        rewind.hold_step(start + Duration::from_millis(50));

        rewind.release_hold();

        // A fresh hold re-arms instead of consuming the old schedule.
        assert_eq!(
            rewind
                .hold_step(start + Duration::from_millis(200))
                .map(|e| e.frame_no),
            Some(18)
        );
        assert_eq!(
            rewind
                .hold_step(start + Duration::from_millis(249))
                .map(|e| e.frame_no),
            Some(18)
        );
        assert_eq!(
            rewind
                .hold_step(start + Duration::from_millis(250))
                .map(|e| e.frame_no),
            Some(17)
        );
    }

    #[test]
    fn the_hold_clamps_at_the_oldest_entry() {
        let mut rewind = filled(10, 3); // entries 0..=2
        assert!(rewind.enter());
        let start = Instant::now();

        let mut cursor = None;
        for millis in (0..=1000).step_by(50) {
            cursor = rewind
                .hold_step(start + Duration::from_millis(millis))
                .map(|e| e.frame_no);
        }

        assert_eq!(cursor, Some(0), "clamped, never wrapped");
        assert!(rewind.is_at_oldest());
        assert_eq!(
            rewind.offset_seconds(),
            Some(0.4),
            "two entries of five per second"
        );
        // Further input stays a no-op.
        assert_eq!(
            rewind
                .hold_step(start + Duration::from_secs(60))
                .map(|e| e.frame_no),
            Some(0)
        );
    }

    #[test]
    fn shrinking_the_capacity_trims_the_oldest_entries() {
        let mut rewind = RewindBuffer::new(10); // capacity 50
        for frame in 0..12 {
            assert!(rewind.capture(entry(frame)));
        }

        assert_eq!(rewind.set_capacity(capacity_for_depth(1)), 7); // capacity 5

        assert_eq!(rewind.len(), 5);
        assert!(rewind.enter());
        assert_eq!(
            rewind.preview().map(|e| e.frame_no),
            Some(11),
            "the newest entry survives"
        );
        for _ in 0..2 {
            rewind.step_back();
        }
        assert_eq!(
            rewind.preview().map(|e| e.frame_no),
            Some(7),
            "the oldest entries are the ones trimmed"
        );
    }

    #[test]
    fn a_cursor_follows_its_entry_when_older_entries_are_trimmed() {
        let mut rewind = filled(10, 12);
        assert!(rewind.enter());
        rewind.step_back(); // cursor 6 (frame 6)

        rewind.set_capacity(10); // frames 0 and 1 trimmed

        assert_eq!(
            rewind.preview().map(|e| e.frame_no),
            Some(6),
            "the cursor entry survives at its shifted index"
        );
    }

    #[test]
    fn a_cursor_inside_the_trimmed_range_clamps_to_the_oldest_survivor() {
        let mut rewind = filled(10, 12);
        assert!(rewind.enter());
        rewind.step_back(); // cursor 6 (frame 6)
        rewind.step_back(); // cursor 1 (frame 1)

        rewind.set_capacity(5); // frames 0..=6 trimmed, cursor entry gone

        assert_eq!(rewind.preview().map(|e| e.frame_no), Some(7));
        assert!(rewind.is_active(), "the mode survives while entries do");
    }

    #[test]
    fn trimming_keeps_the_newest_entry_and_the_mode() {
        let mut rewind = filled(10, 3);
        assert!(rewind.enter());

        assert_eq!(rewind.set_capacity(1), 2);

        // Capacity is clamped to at least one, so a trim never empties the
        // buffer and the mode survives on the newest entry.
        assert!(rewind.is_active());
        assert_eq!(rewind.len(), 1);
        assert_eq!(rewind.preview().map(|e| e.frame_no), Some(2));
        assert!(rewind.is_at_oldest() && rewind.is_at_newest());
    }

    #[test]
    fn the_memory_estimate_counts_snapshots_and_preview_frames() {
        let mut rewind = RewindBuffer::new(1); // capacity 5
        assert_eq!(
            rewind.estimated_bytes(),
            estimated_bytes(5, NOMINAL_SNAPSHOT_BYTES),
            "an empty buffer estimates with the nominal snapshot size"
        );

        rewind.capture(RewindEntry {
            snapshot: "12345".to_owned(), // 5 bytes
            preview: vec![0; 4],
            frame_no: 0,
        });
        assert_eq!(
            rewind.estimated_bytes(),
            5 * (5 + PREVIEW_BYTES),
            "each of the five slots is one snapshot plus one preview"
        );

        rewind.set_capacity(2);
        assert_eq!(rewind.estimated_bytes(), 2 * (5 + PREVIEW_BYTES));
    }

    #[test]
    fn commands_have_stable_unique_names_and_cover_every_slot() {
        assert_eq!(RewindCommand::ALL.len(), RewindCommand::COUNT);
        let names: std::collections::HashSet<_> = RewindCommand::ALL
            .into_iter()
            .map(RewindCommand::name)
            .collect();
        assert_eq!(
            names.len(),
            RewindCommand::COUNT,
            "names are persisted keys"
        );
        assert_eq!(RewindCommand::Rewind.name(), "Rewind");
        assert_eq!(RewindCommand::Rewind.index(), 0);
        assert_eq!(RewindCommand::Cancel.index(), 2);
    }

    #[test]
    fn the_offset_is_fractional_so_the_oldest_shows_the_true_span() {
        let mut rewind = filled(10, 12); // 12 entries, five per second
        assert_eq!(rewind.offset_seconds(), None, "no offset outside the mode");
        assert!(rewind.enter());

        rewind.step_back();
        assert_eq!(rewind.offset_seconds(), Some(1.0));
        while !rewind.is_at_oldest() {
            rewind.step_back();
        }
        assert_eq!(
            rewind.offset_seconds(),
            Some(2.2),
            "11 entries back is 2.2 s, not two whole seconds"
        );
    }

    #[test]
    fn the_timeline_puts_the_oldest_at_zero_and_the_newest_at_one() {
        let mut rewind = filled(10, 12);
        assert_eq!(rewind.timeline_position(), None, "only in the mode");
        assert!(rewind.enter());
        assert_eq!(rewind.timeline_position(), Some(1.0));

        rewind.step_back(); // cursor 6 of 11
        let middle = rewind.timeline_position().expect("active");
        assert!((middle - 6.0 / 11.0).abs() < f32::EPSILON);

        while !rewind.is_at_oldest() {
            rewind.step_back();
        }
        assert_eq!(rewind.timeline_position(), Some(0.0));
    }

    #[test]
    fn a_single_entry_fills_the_timeline_and_reads_zero_offset() {
        let mut rewind = filled(10, 1);
        assert!(rewind.enter());

        assert_eq!(rewind.timeline_position(), Some(1.0));
        assert_eq!(rewind.offset_seconds(), Some(0.0));
        assert!(rewind.is_at_newest());
    }

    #[test]
    fn leaving_at_the_newest_keeps_the_buffer_and_ends_the_mode() {
        let mut rewind = filled(10, 3);
        assert!(rewind.enter());
        assert!(rewind.is_at_newest());

        assert!(rewind.leave());

        assert!(!rewind.is_active());
        assert_eq!(rewind.len(), 3, "the buffer is untouched");
        assert!(!rewind.leave(), "leaving twice is a no-op");
        assert!(rewind.enter(), "the history can be entered again");
    }

    #[test]
    fn stepping_leaves_the_newest_marker() {
        let mut rewind = filled(10, 12);
        assert!(rewind.enter());
        assert!(rewind.is_at_newest());

        rewind.step_back();

        assert!(!rewind.is_at_newest());
    }

    #[test]
    fn exit_targets_the_preview_for_commit_and_the_newest_for_cancel() {
        let mut rewind = filled(10, 12);
        assert_eq!(RewindExit::Commit.target(&rewind), None, "inactive");
        assert!(rewind.enter());
        rewind.step_back(); // frame 6

        assert_eq!(
            RewindExit::Commit.target(&rewind).map(|e| e.frame_no),
            Some(6)
        );
        assert_eq!(
            RewindExit::Cancel.target(&rewind).map(|e| e.frame_no),
            Some(11)
        );

        RewindExit::Commit.apply(&mut rewind);
        assert!(!rewind.is_active());
        assert_eq!(rewind.len(), 7, "the future is discarded");
    }

    #[test]
    fn routing_lets_the_rewind_key_enter_from_normal_play() {
        let entering = RewindInput::route(false, true, None, Some(RewindCommand::Rewind), false);

        assert_eq!(entering.command, Some(RewindCommand::Rewind));
        assert!(entering.enters);
        assert!(
            entering.handling,
            "the entering pass must not reach the NES"
        );
    }

    #[test]
    fn routing_drops_commit_and_cancel_outside_the_mode() {
        for key in [RewindCommand::Commit, RewindCommand::Cancel] {
            let routed = RewindInput::route(false, true, None, Some(key), false);
            assert_eq!(routed, RewindInput::default(), "{key:?} does nothing");
        }
    }

    #[test]
    fn routing_refuses_to_enter_when_rewind_is_disabled() {
        assert_eq!(
            RewindInput::route(false, false, Some(RewindCommand::Rewind), None, true),
            RewindInput::default()
        );
    }

    #[test]
    fn routing_prefers_the_pad_over_the_keyboard() {
        let routed = RewindInput::route(
            true,
            true,
            Some(RewindCommand::Commit),
            Some(RewindCommand::Cancel),
            false,
        );

        assert_eq!(routed.command, Some(RewindCommand::Commit));
    }

    #[test]
    fn routing_keeps_the_mode_modal_even_without_a_command() {
        let routed = RewindInput::route(true, true, None, None, false);

        assert_eq!(routed.command, None);
        assert!(routed.handling, "NES input stays suppressed");
        assert!(!routed.enters);
    }

    #[test]
    fn routing_only_enters_on_the_rewind_command() {
        assert!(
            !RewindInput::route(false, true, Some(RewindCommand::Commit), None, false).enters,
            "pad A outside the mode is not an enter path"
        );
    }

    #[test]
    fn clear_drops_history_and_the_mode() {
        let mut rewind = filled(10, 3);
        assert!(rewind.enter());

        rewind.clear();

        assert!(rewind.is_empty());
        assert!(!rewind.is_active());
        assert!(!rewind.enter(), "nothing is left to rewind into");
    }
}
