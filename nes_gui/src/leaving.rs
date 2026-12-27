//! The single owner of leaving-game captures (#434).
//!
//! Leaving a game, by any route, captures one Auto Save and its
//! Thumbnail from the same moment of the live machine. Those routes
//! used to be coded three times in `lib.rs`: entering Home View,
//! app exit, a fresh load replacing the current ROM, and a switching
//! Save State load each decided their own eligibility, entry
//! matching, snapshot/frame pairing and write. This module replaces
//! that duplication with one owner accepting typed requests:
//!
//! - Immediate reasons ([`LeavingReason::EnteringHome`],
//!   [`LeavingReason::AppExit`]) capture and write in one step.
//! - Conditional reasons ([`LeavingReason::FreshLoadOtherRom`],
//!   [`LeavingReason::SwitchingStateLoad`]) prepare an opaque
//!   [`PreparedLeavingCapture`] before the transition is attempted
//!   (preparing writes nothing); the caller commits it only after
//!   the replacement lands, or discards it when the transition is
//!   in-place, refused or failed.
//!
//! The owner also holds the exit exactly-once latch: File > Exit,
//! the Exit hotkey, an OS window close and eframe's shutdown hook
//! all funnel through [`LeavingCaptureOwner::capture_for_exit`], so
//! the first signal's capture and timestamp stand and later signals
//! change nothing. The caller supplies the capture timestamp once
//! per request; the owner never reads a clock itself.
//!
//! Entry eligibility lives here too: a capture is keyed by the
//! Recent ROMs entry naming the loaded ROM by file identity
//! ([`crate::recent::same_path`]), falling back to the loaded path
//! when no entry matches. The Snapshot DTO always comes straight
//! from the live machine (never a Rewind preview cursor), stamped
//! with the hash of the in-memory ROM contents and the canonical
//! ROM path when one resolves. Mid-Rewind the paired Thumbnail
//! frame is the live machine's framebuffer, not the presented
//! preview pixels.
//!
//! Prepare failures (serialization, an unrepresentable or
//! non-UTF-8 path, missing machine or entry metadata) are log-only
//! and yield `None`: they never block the trigger that asked. The
//! file writes themselves stay with their stores
//! ([`crate::autosave::AutoSaves`], [`crate::thumbnails::Thumbnails`]),
//! whose transactional per-file writes keep the previous artifacts
//! on failure; there is no cross-file journal, and each artifact's
//! fate is independent of the other's.

use std::path::{Path, PathBuf};

use nes_core::snapshot::{rom_sha256, save_state_json};

use crate::autosave::{AutoSave, AutoSaves};
use crate::recent::{self, RecentRoms};
use crate::session::{LoadState, sha256_hex};
use crate::thumbnails::Thumbnails;

/// Why the player is leaving the current game. The variants split
/// by when the capture may be written: immediate reasons act now,
/// conditional reasons prepare first and commit only on success.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum LeavingReason {
    /// Entering Home View (running, paused, or halted).
    EnteringHome,
    /// App exit, by any route.
    AppExit,
    /// A fresh load of another ROM replacing the current game.
    FreshLoadOtherRom,
    /// A switching Save State load (including Continue into another
    /// ROM) replacing the current game.
    SwitchingStateLoad,
}

impl LeavingReason {
    /// Whether this reason captures and writes immediately, as
    /// opposed to preparing now and committing only after the
    /// replacement lands.
    fn is_immediate(self) -> bool {
        matches!(self, LeavingReason::EnteringHome | LeavingReason::AppExit)
    }
}

/// A leaving-game capture taken from the live machine but not yet
/// written: the Auto Save, the frame it was paired with, and the
/// Recent ROMs entry it belongs to. Opaque to callers: the only
/// things to do with it are [`PreparedLeavingCapture::discard`] it
/// or hand it to [`LeavingCaptureOwner::commit`].
pub(crate) struct PreparedLeavingCapture {
    entry_path: PathBuf,
    save: AutoSave,
    frame: Vec<u8>,
}

impl PreparedLeavingCapture {
    /// Drop this capture without writing anything: the previous
    /// Auto Save and Thumbnail stay byte-for-byte.
    pub(crate) fn discard(self) {}
}

/// The leaving-capture owner: the one place that decides whether a
/// leaving trigger captures, prepares the Auto Save + Thumbnail
/// pair from the live machine, and holds the app-exit
/// exactly-once latch. The app's menus, hotkeys and shutdown hooks
/// only send typed requests here.
#[derive(Debug, Default)]
pub(crate) struct LeavingCaptureOwner {
    /// Whether the exit capture already fired: app exit can signal
    /// more than once (menu Exit, then shutdown), and only the
    /// first capture stands.
    exit_captured: bool,
}

impl LeavingCaptureOwner {
    pub(crate) fn new() -> Self {
        Self::default()
    }

    /// Capture and write one leaving-game Auto Save and Thumbnail
    /// for an immediate reason ([`LeavingReason::EnteringHome`] or
    /// [`LeavingReason::AppExit`]), stamped with `captured_at`. With
    /// nothing loaded it captures nothing, and a failed prepare
    /// never blocks the trigger.
    pub(crate) fn capture_immediate(
        &self,
        reason: LeavingReason,
        load: &LoadState,
        recent: &RecentRoms,
        autosaves: &AutoSaves,
        thumbnails: &Thumbnails,
        captured_at: u64,
    ) {
        debug_assert!(
            reason.is_immediate(),
            "conditional reasons prepare and commit on success instead"
        );
        if let Some(prepared) = self.prepare(load, recent, captured_at) {
            self.commit(prepared, autosaves, thumbnails);
        }
    }

    /// Capture the leaving Auto Save for app exit, exactly once:
    /// File > Exit, the Exit hotkey, an OS window close, and
    /// eframe's shutdown hook all funnel here, so the first
    /// signal's capture and timestamp stand and later ones change
    /// nothing. Runs over any open surface and in any machine
    /// state.
    pub(crate) fn capture_for_exit(
        &mut self,
        load: &LoadState,
        recent: &RecentRoms,
        autosaves: &AutoSaves,
        thumbnails: &Thumbnails,
        captured_at: u64,
    ) {
        if self.exit_captured {
            return;
        }
        self.exit_captured = true;
        self.capture_immediate(
            LeavingReason::AppExit,
            load,
            recent,
            autosaves,
            thumbnails,
            captured_at,
        );
    }

    /// Prepare the outgoing capture for a fresh load, before the
    /// attempt: only a load of another ROM (by file identity)
    /// replaces the current game, so a same-ROM reload — under any
    /// path spelling — and an incoming load with no path prepare
    /// nothing. The caller commits the result only after the
    /// replacement lands and discards it otherwise.
    pub(crate) fn prepare_for_fresh_load(
        &self,
        reason: LeavingReason,
        load: &LoadState,
        incoming: Option<&Path>,
        recent: &RecentRoms,
        captured_at: u64,
    ) -> Option<PreparedLeavingCapture> {
        debug_assert_eq!(reason, LeavingReason::FreshLoadOtherRom);
        let replaces_other = match (load, incoming) {
            (
                LoadState::Running {
                    rom_path: Some(current),
                    ..
                },
                Some(incoming),
            ) => !recent::same_path(current, incoming),
            _ => false,
        };
        if !replaces_other {
            return None;
        }
        self.prepare(load, recent, captured_at)
    }

    /// Prepare the outgoing capture for a Save State load, before
    /// the attempt. Whether the load switches machines or restores
    /// in place is only known once it lands, so the caller commits
    /// the result on a switch and discards it on an in-place,
    /// refused or inert outcome. Preparing writes nothing.
    pub(crate) fn prepare_for_switching_load(
        &self,
        reason: LeavingReason,
        load: &LoadState,
        recent: &RecentRoms,
        captured_at: u64,
    ) -> Option<PreparedLeavingCapture> {
        debug_assert_eq!(reason, LeavingReason::SwitchingStateLoad);
        self.prepare(load, recent, captured_at)
    }

    /// Write a prepared capture: the Auto Save overwrites the
    /// previous slot transactionally, and the captured frame
    /// refreshes the entry's Thumbnail. Both writes are
    /// fail-keeps-previous and log only, and each artifact's fate
    /// is independent of the other's.
    pub(crate) fn commit(
        &self,
        prepared: PreparedLeavingCapture,
        autosaves: &AutoSaves,
        thumbnails: &Thumbnails,
    ) {
        autosaves.store(&prepared.entry_path, &prepared.save);
        thumbnails.store(&prepared.entry_path, &prepared.frame);
    }

    /// Take a leaving-game capture of the loaded machine without
    /// writing it: the Auto Save plus its paired frame, for the
    /// machine's Recent ROMs entry. The Snapshot DTO comes straight
    /// from the live machine — bypassing the Save State envelope
    /// path, which would refuse a ROM file that moved since it was
    /// loaded, and ignoring any Rewind preview cursor — stamped
    /// with the in-memory ROM's content hash and the canonical ROM
    /// path when one resolves. `None` with nothing loaded. Capture
    /// failures log only and prepare nothing.
    fn prepare(
        &self,
        load: &LoadState,
        recent: &RecentRoms,
        captured_at: u64,
    ) -> Option<PreparedLeavingCapture> {
        let LoadState::Running {
            machine,
            rom,
            rom_path: Some(rom_path),
            frame_rgba,
            ..
        } = load
        else {
            return None;
        };
        let dto_text = match save_state_json(machine.as_ref()) {
            Ok(text) => text,
            Err(error) => {
                log::warn!(
                    "cannot capture auto save for {}: {error}",
                    rom_path.display()
                );
                return None;
            }
        };
        let snapshot: serde_json::Value = match serde_json::from_str(&dto_text) {
            Ok(value) => value,
            Err(error) => {
                log::warn!(
                    "cannot capture auto save for {}: {error}",
                    rom_path.display()
                );
                return None;
            }
        };
        let canonical = std::fs::canonicalize(rom_path).unwrap_or_else(|_| rom_path.clone());
        let Some(wrapper_path) = canonical
            .to_str()
            .map(str::to_owned)
            .or_else(|| rom_path.to_str().map(str::to_owned))
        else {
            log::warn!(
                "cannot capture auto save for {}: path is not UTF-8",
                rom_path.display()
            );
            return None;
        };
        // Key the capture by the Recent ROMs entry naming this ROM
        // (by file identity, not spelling), falling back to the
        // loaded path when no entry matches: after a switching load
        // the machine knows the envelope's stored spelling, while
        // the entry -- and its slot -- keep the clicked spelling.
        let entry_path = recent
            .entries()
            .iter()
            .find(|entry| recent::same_path(&entry.path, rom_path))
            .map(|entry| entry.path.clone())
            .unwrap_or_else(|| rom_path.clone());
        // Mid-Rewind the presented frame is the preview, so the
        // thumbnail comes from the live machine's framebuffer
        // instead -- the machine itself is untouched by previewing.
        let frame = if load.rewind_active() {
            machine
                .mcu()
                .ppu()
                .frame_pixels()
                .iter()
                .flatten()
                .copied()
                .collect()
        } else {
            frame_rgba.clone()
        };
        Some(PreparedLeavingCapture {
            entry_path,
            save: AutoSave {
                rom_path: wrapper_path,
                rom_sha256: sha256_hex(&rom_sha256(rom.as_ref())),
                captured_at,
                snapshot,
            },
            frame,
        })
    }
}
