//! The one Home View data owner (#437): the Recent ROMs list, the
//! Thumbnail store, and the Auto Save store behind one interface,
//! rooted at one app config directory it derives once.
//!
//! The app assembles Home tiles, records and removes entries, and
//! checks Continuability through this owner instead of probing the
//! three stores separately; the renderer (`home.rs`) only draws
//! the ready tile descriptors ([`HomeTile`]) and reports clicks.
//! Deletion cascades live here: removing, clearing, or evicting an
//! entry deletes its Thumbnail and Auto Save slot with it, and the
//! changed entry identities come back to the caller so it can
//! evict its own texture cache — the library itself never holds
//! textures. On-disk formats and layout are unchanged (ADR 0061):
//! `recent_roms.txt`, `thumbs/`, and `autosaves/` under one config
//! root; a missing sidecar is not an error, and every failure is
//! logged by the owning store (best-effort cleanup).

use std::path::{Path, PathBuf};

use crate::autosave::{AutoSave, AutoSaves};
use crate::config::config_dir;
use crate::recent::{RecentRomEntry, RecentRoms};
use crate::thumbnails::Thumbnails;

/// Which explicit Continue/Replay buttons a tile shows below its
/// datetime. A tile with an Auto Save offers both
/// (`ContinueAndReplay`); one with none offers Replay only — never a
/// disabled Continue.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum ContinueReplayButtons {
    ReplayOnly,
    ContinueAndReplay,
}

/// The primary action a Home tile performs when clicked: Continue
/// its Auto Save when a slot exists (even a corrupt one — Continue
/// then refuses it rather than silently fresh-loading), a fresh
/// ROM load otherwise.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum TilePrimaryAction {
    ContinueAutoSave,
    LoadRomFresh,
}

/// One ready Home tile descriptor: the snapshot the renderer draws.
/// `stamp` is the datetime the tile shows — the Auto Save capture
/// time when readable, else the entry's last-loaded time — already
/// resolved, so listing tiles reads files but never mutates,
/// captures, or prunes a missing ROM. `entry_path` is both the
/// tile's identity and the removal key. `thumbnail` is the stored
/// RGBA snapshot (never a live texture handle): the app turns it
/// into a texture and owns evicting that texture when the library
/// reports the entry changed.
#[derive(Clone, Debug, PartialEq)]
pub(crate) struct HomeTile {
    pub(crate) entry_path: PathBuf,
    pub(crate) stamp: Option<u64>,
    pub(crate) primary: TilePrimaryAction,
    pub(crate) buttons: ContinueReplayButtons,
    pub(crate) thumbnail: Option<Vec<u8>>,
}

/// The Home View library: Recent ROMs, Thumbnails, and Auto Saves
/// under one config root. `None` root = in-memory mode: every
/// operation works for the session and nothing touches disk.
#[derive(Default)]
pub(crate) struct HomeLibrary {
    recent: RecentRoms,
    thumbnails: Thumbnails,
    autosaves: AutoSaves,
}

impl HomeLibrary {
    /// The production library: the app config dir derived once,
    /// with `recent_roms.txt`, `thumbs/`, and `autosaves/` under it.
    pub(crate) fn load() -> Self {
        Self::at_config_root(config_dir())
    }

    /// The library rooted at `config_root`; `None` is in-memory.
    /// The seam behind [`Self::load`], and how tests root a
    /// library at a temp dir.
    pub(crate) fn at_config_root(config_root: Option<PathBuf>) -> Self {
        let recent_store = config_root
            .as_ref()
            .map(|root| root.join(crate::recent::RECENT_ROMS_FILE));
        Self {
            recent: RecentRoms::load_from(recent_store),
            thumbnails: Thumbnails::at(config_root.as_ref().map(|root| root.join("thumbs"))),
            autosaves: AutoSaves::at(config_root.as_ref().map(|root| root.join("autosaves"))),
        }
    }

    /// The entries to list, newest first.
    pub(crate) fn entries(&self) -> &[RecentRomEntry] {
        self.recent.entries()
    }

    /// Whether there is anything to list.
    pub(crate) fn is_empty(&self) -> bool {
        self.recent.is_empty()
    }

    /// Record a successful load of `path`, newest first. Returns
    /// the entry identities evicted past the cap (their sidecars
    /// already deleted), so the caller can evict its textures for
    /// exactly those entries.
    pub(crate) fn record(&mut self, path: &Path) -> Vec<PathBuf> {
        let evicted = self.recent.record(path);
        self.delete_sidecars(&evicted);
        evicted
    }

    /// [`Self::record`] with an explicit stamp: the test seam
    /// behind it, and the only way to place an unstamped entry.
    #[cfg(test)]
    pub(crate) fn record_at(&mut self, path: &Path, loaded_at: Option<u64>) -> Vec<PathBuf> {
        let evicted = self.recent.record_at(path, loaded_at);
        self.delete_sidecars(&evicted);
        evicted
    }

    /// Remove `path`'s entry, deleting its Thumbnail and Auto Save
    /// with it. Returns the affected entry identities — even when
    /// a sidecar was already absent (a miss is not an error) — so
    /// the caller can evict its textures. Removing an unlisted
    /// path changes nothing.
    pub(crate) fn remove(&mut self, path: &Path) -> Vec<PathBuf> {
        let removed = self.recent.remove(path);
        self.delete_sidecars(&removed);
        removed
    }

    /// Remove every entry, deleting every entry's Thumbnail and
    /// Auto Save with it. Returns every affected identity.
    pub(crate) fn clear(&mut self) -> Vec<PathBuf> {
        let removed = self.recent.clear();
        self.delete_sidecars(&removed);
        removed
    }

    /// Delete the Thumbnail and Auto Save of each identity, in
    /// either store's own logged, best-effort way. Never the ROM
    /// files themselves.
    fn delete_sidecars(&self, entries: &[PathBuf]) {
        for entry in entries {
            self.thumbnails.remove(entry);
            self.autosaves.remove(entry);
        }
    }

    /// Ready tile descriptors for every entry, newest first.
    /// Listing reads the stores but never mutates, captures, or
    /// prunes an entry whose ROM file is missing.
    pub(crate) fn tiles(&self) -> Vec<HomeTile> {
        self.recent
            .entries()
            .iter()
            .map(|entry| {
                let primary = self.primary_action_for(&entry.path);
                HomeTile {
                    stamp: self.autosaves.captured_at(&entry.path).or(entry.loaded_at),
                    buttons: match primary {
                        TilePrimaryAction::ContinueAutoSave => {
                            ContinueReplayButtons::ContinueAndReplay
                        }
                        TilePrimaryAction::LoadRomFresh => ContinueReplayButtons::ReplayOnly,
                    },
                    primary,
                    thumbnail: self.thumbnail_rgba(&entry.path),
                    entry_path: entry.path.clone(),
                }
            })
            .collect()
    }

    /// The primary action for `entry_path`: Continue when an Auto
    /// Save slot exists (even corrupt — Continue then refuses it
    /// on invoke), a fresh ROM load otherwise. The one check both
    /// tile descriptors and Continue invocation share.
    pub(crate) fn primary_action_for(&self, entry_path: &Path) -> TilePrimaryAction {
        if self.has_autosave(entry_path) {
            TilePrimaryAction::ContinueAutoSave
        } else {
            TilePrimaryAction::LoadRomFresh
        }
    }

    /// The entry naming `rom_path` by file identity, or `rom_path`
    /// itself when no entry matches: leaving captures key by the
    /// entry (and its sidecar spellings), falling back to the
    /// loaded path.
    pub(crate) fn entry_path_for(&self, rom_path: &Path) -> PathBuf {
        self.recent
            .entries()
            .iter()
            .find(|entry| crate::recent::same_path(&entry.path, rom_path))
            .map(|entry| entry.path.clone())
            .unwrap_or_else(|| rom_path.to_path_buf())
    }

    /// The Auto Save stored for `entry_path`, when one exists and
    /// parses (Continue checks it from here).
    pub(crate) fn read_autosave(&self, entry_path: &Path) -> Option<AutoSave> {
        self.autosaves.read(entry_path)
    }

    /// Whether an Auto Save slot exists for `entry_path`, even a
    /// corrupt one.
    pub(crate) fn has_autosave(&self, entry_path: &Path) -> bool {
        self.autosaves.exists(entry_path)
    }

    /// The slot file for `entry_path`, when a config root is set.
    pub(crate) fn autosave_path(&self, entry_path: &Path) -> Option<PathBuf> {
        self.autosaves.path_for(entry_path)
    }

    /// Write `save` as `entry_path`'s Auto Save. False — with the
    /// previous slot untouched — on any failure.
    pub(crate) fn store_autosave(&self, entry_path: &Path, save: &AutoSave) -> bool {
        self.autosaves.store(entry_path, save)
    }

    /// The stored Thumbnail's RGBA bytes for `entry_path`, when one
    /// exists and decodes as a full frame. A snapshot of bytes,
    /// never a texture: the app owns texture creation/eviction.
    pub(crate) fn thumbnail_rgba(&self, entry_path: &Path) -> Option<Vec<u8>> {
        self.thumbnails.load_rgba(entry_path)
    }

    /// Encode `rgba` as `entry_path`'s Thumbnail, overwriting the
    /// previous one. False on any failure.
    pub(crate) fn store_thumbnail(&self, entry_path: &Path, rgba: &[u8]) -> bool {
        self.thumbnails.store(entry_path, rgba)
    }

    /// Write one leaving capture: the Auto Save and its paired
    /// Thumbnail frame for `entry_path`. Each artifact's fate is
    /// independent of the other's (their stores keep the previous
    /// file on failure); used by the leaving-capture owner.
    pub(crate) fn store_capture(&self, entry_path: &Path, save: &AutoSave, frame: &[u8]) {
        self.store_autosave(entry_path, save);
        self.store_thumbnail(entry_path, frame);
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::FRAME_HEIGHT;
    use crate::FRAME_WIDTH;

    fn temp_root(tag: &str) -> PathBuf {
        std::env::temp_dir().join(format!("nes_gui_home_library_{}_{tag}", std::process::id()))
    }

    fn rom(name: &str) -> PathBuf {
        PathBuf::from(format!("/roms/{name}.nes"))
    }

    fn frame(value: u8) -> Vec<u8> {
        vec![value; FRAME_WIDTH * FRAME_HEIGHT * 4]
    }

    fn sample_autosave(captured_at: u64) -> AutoSave {
        AutoSave {
            rom_path: "/roms/game.nes".to_owned(),
            rom_sha256: "hash".to_owned(),
            captured_at,
            snapshot: serde_json::json!({"format_version": 1}),
        }
    }

    fn cleanup(root: &Path) {
        std::fs::remove_dir_all(root).ok();
    }

    fn thumb_file(root: &Path, entry: &Path) -> PathBuf {
        root.join("thumbs")
            .join(crate::thumbnails::thumb_file_name(entry))
    }

    #[test]
    fn tiles_report_each_entry_with_identity_stamp_and_thumbnail_snapshot() {
        let root = temp_root("tiles");
        let mut library = HomeLibrary::at_config_root(Some(root.clone()));
        library.record_at(&rom("a"), Some(100));
        library.record_at(&rom("b"), Some(200));
        assert!(library.store_thumbnail(&rom("a"), &frame(7)));

        let tiles = library.tiles();

        assert_eq!(tiles.len(), 2);
        // Newest first, carrying the removal identity.
        assert_eq!(tiles[0].entry_path, rom("b"));
        assert_eq!(tiles[0].stamp, Some(200));
        assert_eq!(tiles[0].primary, TilePrimaryAction::LoadRomFresh);
        assert_eq!(tiles[0].buttons, ContinueReplayButtons::ReplayOnly);
        assert_eq!(tiles[0].thumbnail, None);
        assert_eq!(tiles[1].entry_path, rom("a"));
        assert_eq!(tiles[1].thumbnail, Some(frame(7)));
        cleanup(&root);
    }

    #[test]
    fn a_tile_with_a_readable_auto_save_shows_its_capture_time_and_continues() {
        let root = temp_root("saved_tile");
        let mut library = HomeLibrary::at_config_root(Some(root.clone()));
        library.record_at(&rom("a"), Some(100));
        assert!(library.store_autosave(&rom("a"), &sample_autosave(200)));

        let tiles = library.tiles();

        assert_eq!(tiles[0].stamp, Some(200));
        assert_eq!(tiles[0].primary, TilePrimaryAction::ContinueAutoSave);
        assert_eq!(tiles[0].buttons, ContinueReplayButtons::ContinueAndReplay);
        cleanup(&root);
    }

    #[test]
    fn a_corrupt_auto_save_still_makes_continue_primary_but_falls_back_to_the_loaded_stamp() {
        let root = temp_root("corrupt_tile");
        let mut library = HomeLibrary::at_config_root(Some(root.clone()));
        library.record_at(&rom("a"), Some(100));
        assert!(library.store_autosave(&rom("a"), &sample_autosave(200)));
        std::fs::write(library.autosave_path(&rom("a")).unwrap(), b"not json").unwrap();

        let tiles = library.tiles();

        assert_eq!(tiles[0].primary, TilePrimaryAction::ContinueAutoSave);
        assert_eq!(tiles[0].buttons, ContinueReplayButtons::ContinueAndReplay);
        assert_eq!(tiles[0].stamp, Some(100));
        assert_eq!(
            library.primary_action_for(&rom("a")),
            TilePrimaryAction::ContinueAutoSave
        );
        cleanup(&root);
    }

    #[test]
    fn a_legacy_tile_without_either_time_shows_no_date_and_replays_only() {
        let root = temp_root("legacy_tile");
        let mut library = HomeLibrary::at_config_root(Some(root.clone()));
        library.record_at(&rom("a"), None);

        let tiles = library.tiles();

        assert_eq!(tiles[0].stamp, None);
        assert_eq!(tiles[0].primary, TilePrimaryAction::LoadRomFresh);
        assert_eq!(tiles[0].buttons, ContinueReplayButtons::ReplayOnly);
        assert_eq!(
            library.primary_action_for(&rom("a")),
            TilePrimaryAction::LoadRomFresh
        );
        cleanup(&root);
    }

    #[test]
    fn a_zero_or_future_capture_time_is_still_the_tile_stamp() {
        let root = temp_root("edge_stamp");
        let mut library = HomeLibrary::at_config_root(Some(root.clone()));
        library.record_at(&rom("zero"), Some(100));
        library.record_at(&rom("future"), Some(100));
        assert!(library.store_autosave(&rom("zero"), &sample_autosave(0)));
        assert!(library.store_autosave(&rom("future"), &sample_autosave(4_102_444_800)));

        let tiles = library.tiles();

        assert_eq!(tiles[0].entry_path, rom("future"));
        assert_eq!(tiles[0].stamp, Some(4_102_444_800));
        assert_eq!(tiles[1].stamp, Some(0));
        cleanup(&root);
    }

    #[test]
    fn recording_past_the_cap_evicts_and_deletes_the_oldest_sidecars() {
        let root = temp_root("evict");
        let mut library = HomeLibrary::at_config_root(Some(root.clone()));
        let mut returned = Vec::new();
        for index in 0..11 {
            let entry = rom(&format!("game{index}"));
            returned = library.record_at(&entry, Some(1));
            assert!(library.store_thumbnail(&entry, &frame(3)));
            assert!(library.store_autosave(&entry, &sample_autosave(9)));
        }

        assert_eq!(library.entries().len(), 10);
        assert_eq!(returned, [rom("game0")], "the evicted identity comes back");
        assert!(!thumb_file(&root, &rom("game0")).exists());
        assert!(thumb_file(&root, &rom("game10")).exists());
        let evicted_slot = library.autosave_path(&rom("game0")).unwrap();
        assert!(!evicted_slot.exists(), "the evicted Auto Save is gone");
        assert!(
            library.autosave_path(&rom("game10")).unwrap().exists(),
            "the survivor keeps its Auto Save"
        );
        cleanup(&root);
    }

    #[test]
    fn recording_below_the_cap_returns_no_eviction() {
        let mut library = HomeLibrary::at_config_root(None);
        assert!(library.record_at(&rom("a"), Some(1)).is_empty());
        assert!(library.record(&rom("b")).is_empty());
    }

    #[test]
    fn removing_an_entry_returns_it_and_deletes_its_sidecars() {
        let root = temp_root("remove");
        let mut library = HomeLibrary::at_config_root(Some(root.clone()));
        library.record_at(&rom("a"), Some(1));
        library.record_at(&rom("b"), Some(2));
        // `a` has an Auto Save but no Thumbnail: the missing sidecar
        // is not an error, and the identity still comes back.
        assert!(library.store_autosave(&rom("a"), &sample_autosave(9)));
        assert!(library.store_thumbnail(&rom("b"), &frame(4)));
        assert!(library.store_autosave(&rom("b"), &sample_autosave(9)));
        let removed_slot = library.autosave_path(&rom("a")).unwrap();

        let removed = library.remove(&rom("a"));

        assert_eq!(removed, [rom("a")]);
        assert!(!removed_slot.exists());
        assert!(thumb_file(&root, &rom("b")).exists());
        assert!(library.autosave_path(&rom("b")).unwrap().exists());
        assert_eq!(library.entries().len(), 1);
        cleanup(&root);
    }

    #[test]
    fn clearing_returns_every_identity_and_deletes_every_sidecar() {
        let root = temp_root("clear");
        let mut library = HomeLibrary::at_config_root(Some(root.clone()));
        library.record_at(&rom("a"), Some(1));
        library.record_at(&rom("b"), Some(2));
        assert!(library.store_thumbnail(&rom("a"), &frame(4)));
        assert!(library.store_autosave(&rom("b"), &sample_autosave(9)));

        let removed = library.clear();

        assert_eq!(removed, [rom("b"), rom("a")]);
        assert!(library.is_empty());
        assert!(!thumb_file(&root, &rom("a")).exists());
        assert!(!library.autosave_path(&rom("b")).unwrap().exists());
        cleanup(&root);
    }

    #[test]
    fn removing_an_unlisted_path_changes_nothing() {
        let root = temp_root("remove_missing");
        let mut library = HomeLibrary::at_config_root(Some(root.clone()));
        library.record_at(&rom("a"), Some(1));
        assert!(library.store_thumbnail(&rom("a"), &frame(4)));

        let removed = library.remove(&rom("missing"));

        assert!(removed.is_empty());
        assert_eq!(library.entries().len(), 1);
        assert!(thumb_file(&root, &rom("a")).exists());
        cleanup(&root);
    }

    #[test]
    fn listing_tiles_never_mutates_prunes_or_captures_a_missing_rom() {
        let root = temp_root("listing_missing");
        let mut library = HomeLibrary::at_config_root(Some(root.clone()));
        let missing = root.join("does-not-exist").join("game.nes");
        library.record_at(&missing, Some(100));

        let first = library.tiles();
        let second = library.tiles();

        assert_eq!(first, second);
        assert_eq!(library.entries().len(), 1, "the tile is kept");
        assert_eq!(library.entries()[0].path, missing);
        assert!(!library.has_autosave(&missing), "listing captures nothing");
        assert_eq!(first[0].thumbnail, None);
        cleanup(&root);
    }

    #[test]
    fn one_config_root_owns_the_recent_list_thumbnails_and_auto_saves() {
        let root = temp_root("rooted");
        let mut library = HomeLibrary::at_config_root(Some(root.clone()));
        library.record_at(&rom("a"), Some(100));
        assert!(library.store_thumbnail(&rom("a"), &frame(5)));
        assert!(library.store_autosave(&rom("a"), &sample_autosave(300)));

        assert!(root.join("recent_roms.txt").exists());
        assert!(thumb_file(&root, &rom("a")).exists());
        assert!(root.join("autosaves").exists());

        let reloaded = HomeLibrary::at_config_root(Some(root.clone()));
        assert_eq!(reloaded.entries(), library.entries());
        let tiles = reloaded.tiles();
        assert_eq!(tiles[0].stamp, Some(300));
        assert_eq!(tiles[0].thumbnail, Some(frame(5)));
        cleanup(&root);
    }

    #[test]
    fn a_malformed_recent_list_is_best_effort_and_sidecar_writes_fail_softly() {
        let root = temp_root("malformed");
        std::fs::create_dir_all(&root).unwrap();
        std::fs::write(root.join("recent_roms.txt"), "\u{1}garbage\n\n").unwrap();
        let mut library = HomeLibrary::at_config_root(Some(root.clone()));

        // The garbage line is a (pathological) unstamped entry, never
        // an error; recording still works and persists a clean list.
        library.record_at(&rom("a"), Some(1));
        assert_eq!(library.entries()[0].path, rom("a"));
        let reloaded = HomeLibrary::at_config_root(Some(root.clone()));
        assert_eq!(reloaded.entries()[0].path, rom("a"));
        cleanup(&root);
    }

    #[test]
    fn in_memory_mode_works_without_disk() {
        let mut library = HomeLibrary::at_config_root(None);
        library.record_at(&rom("a"), Some(100));

        assert!(!library.store_thumbnail(&rom("a"), &frame(5)));
        assert!(!library.store_autosave(&rom("a"), &sample_autosave(300)));
        assert_eq!(library.thumbnail_rgba(&rom("a")), None);
        assert_eq!(library.read_autosave(&rom("a")), None);
        assert!(!library.has_autosave(&rom("a")));

        let tiles = library.tiles();
        assert_eq!(tiles.len(), 1);
        assert_eq!(tiles[0].stamp, Some(100));
        assert_eq!(tiles[0].thumbnail, None);
    }

    #[test]
    fn store_capture_writes_the_auto_save_and_thumbnail_pair() {
        let root = temp_root("capture");
        let mut library = HomeLibrary::at_config_root(Some(root.clone()));
        library.record_at(&rom("a"), Some(1));

        library.store_capture(&rom("a"), &sample_autosave(42), &frame(11));

        assert_eq!(
            library
                .read_autosave(&rom("a"))
                .map(|save| save.captured_at),
            Some(42)
        );
        assert_eq!(library.thumbnail_rgba(&rom("a")), Some(frame(11)));
        cleanup(&root);
    }

    #[test]
    fn entry_path_for_matches_by_file_identity_and_falls_back_to_the_given_path() {
        let root = temp_root("identity");
        let mut library = HomeLibrary::at_config_root(Some(root.clone()));
        let real_dir = root.join("real");
        std::fs::create_dir_all(&real_dir).unwrap();
        let real = real_dir.join("game.nes");
        std::fs::write(&real, b"rom").unwrap();
        library.record_at(&real, Some(1));
        let dotted = real_dir.join(".").join("game.nes");

        assert_eq!(library.entry_path_for(&dotted), real);
        assert_eq!(library.entry_path_for(&rom("other")), rom("other"));
        cleanup(&root);
    }
}
