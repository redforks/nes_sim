//! The File > Recent ROMs list: most-recently-used ROM paths, persisted in
//! the platform app config dir.

use std::path::{Path, PathBuf};
use std::time::{SystemTime, UNIX_EPOCH};

use crate::autosave::AutoSaves;
use crate::config::config_dir;
use crate::thumbnails::Thumbnails;

/// How many recent ROM paths the list keeps.
const MAX_RECENT_ROMS: usize = 10;

/// File name under the app config dir.
const RECENT_ROMS_FILE: &str = "recent_roms.txt";

/// One Recent ROMs entry: the ROM path and the Unix-seconds time it
/// was last successfully loaded, when known. Legacy path-only entries
/// have no datetime until their ROM is played again.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct RecentRomEntry {
    pub(crate) path: PathBuf,
    pub(crate) loaded_at: Option<u64>,
}

/// Most-recently-used ROM entries, newest first, mirrored to a text file.
pub(crate) struct RecentRoms {
    entries: Vec<RecentRomEntry>,
    /// Where the list persists; `None` keeps it in memory only.
    store: Option<PathBuf>,
    /// Where entry thumbnails live (`<store dir>/thumbs` in
    /// production) so eviction, removal, and clearing can delete
    /// them; `None` keeps thumbnails unmanaged (in-memory lists).
    thumbs_dir: Option<PathBuf>,
    /// Where entry Auto Save slots live (`<store dir>/autosaves`),
    /// deleted alongside thumbnails; `None` keeps them unmanaged.
    autosaves_dir: Option<PathBuf>,
}

impl Default for RecentRoms {
    /// An empty, in-memory-only list: the default behind [`Self::load`]
    /// when no list was saved.
    fn default() -> Self {
        Self {
            entries: Vec::new(),
            store: None,
            thumbs_dir: None,
            autosaves_dir: None,
        }
    }
}

impl RecentRoms {
    /// Load the persisted list from the app config dir.
    ///
    /// An unreadable or absent file is an empty list: the recent list is a
    /// convenience, never a reason to refuse startup.
    pub(crate) fn load() -> Self {
        let store = config_dir().map(|dir| dir.join(RECENT_ROMS_FILE));
        Self::load_from(store)
    }

    /// The test seam behind [`Self::load`].
    pub(crate) fn load_from(store: Option<PathBuf>) -> Self {
        let mut entries = store.as_deref().map(read_entries).unwrap_or_default();
        entries.truncate(MAX_RECENT_ROMS);
        let thumbs_dir = store
            .as_deref()
            .and_then(Path::parent)
            .map(|dir| dir.join("thumbs"));
        let autosaves_dir = store
            .as_deref()
            .and_then(Path::parent)
            .map(|dir| dir.join("autosaves"));
        Self {
            entries,
            store,
            thumbs_dir,
            autosaves_dir,
        }
    }

    /// Delete one ROM's stored thumbnail, when this list manages
    /// thumbnails. Failures log inside the store; cleanup is never
    /// allowed to disturb the list operation itself.
    fn delete_thumb(&self, rom_path: &Path) {
        if let Some(dir) = &self.thumbs_dir {
            Thumbnails::remove_in(dir, rom_path);
        }
    }

    /// Delete one ROM's stored Auto Save slot, when this list
    /// manages them. Failures log inside the store.
    fn delete_autosave(&self, rom_path: &Path) {
        if let Some(dir) = &self.autosaves_dir {
            AutoSaves::remove_in(dir, rom_path);
        }
    }

    /// The entries to list, newest first.
    pub(crate) fn entries(&self) -> &[RecentRomEntry] {
        &self.entries
    }

    /// Whether there is anything to list.
    pub(crate) fn is_empty(&self) -> bool {
        self.entries.is_empty()
    }

    /// Move `path` to the front stamped with now, cap the list, and
    /// persist it. Callers record only successful loads, so the stamp
    /// is always the last successful load time.
    pub(crate) fn record(&mut self, path: &Path) {
        self.record_at(path, now_unix_seconds());
    }

    /// [`Self::record`] with an explicit stamp: the test seam behind
    /// it, and the only way to place an unstamped entry in tests.
    pub(crate) fn record_at(&mut self, path: &Path, loaded_at: Option<u64>) {
        // Identity is by ROM file, not spelling: an entry naming the
        // same file through another spelling (symlinked dir, `.`/`..`
        // components) is this entry. Keep the existing spelling when
        // one matches, because its Auto Save slot/thumbnail are keyed
        // by that path string and re-spelling would orphan them.
        let existing = self
            .entries
            .iter()
            .find(|known| same_path(&known.path, path))
            .map(|known| known.path.clone());
        self.entries.retain(|known| !same_path(&known.path, path));
        self.entries.insert(
            0,
            RecentRomEntry {
                path: existing.unwrap_or_else(|| path.to_path_buf()),
                loaded_at,
            },
        );
        // Entries pushed past the cap are evicted; their stored
        // thumbnails go with them.
        let evicted: Vec<PathBuf> = self
            .entries
            .iter()
            .skip(MAX_RECENT_ROMS)
            .map(|entry| entry.path.clone())
            .collect();
        self.entries.truncate(MAX_RECENT_ROMS);
        for evicted_path in &evicted {
            self.delete_thumb(evicted_path);
            self.delete_autosave(evicted_path);
        }
        self.save();
    }

    /// Drop `path` if present and persist the change; its stored
    /// thumbnail goes with it.
    pub(crate) fn remove(&mut self, path: &Path) {
        let removed: Vec<PathBuf> = self
            .entries
            .iter()
            .filter(|known| same_path(&known.path, path))
            .map(|known| known.path.clone())
            .collect();
        if removed.is_empty() {
            return;
        }
        self.entries.retain(|known| !same_path(&known.path, path));
        for removed_path in &removed {
            self.delete_thumb(removed_path);
            self.delete_autosave(removed_path);
        }
        self.save();
    }

    /// Drop every entry and persist the empty list; every stored
    /// thumbnail goes with them.
    pub(crate) fn clear(&mut self) {
        if self.entries.is_empty() {
            return;
        }
        let removed: Vec<PathBuf> = self
            .entries
            .iter()
            .map(|entry| entry.path.clone())
            .collect();
        self.entries.clear();
        for removed_path in &removed {
            self.delete_thumb(removed_path);
            self.delete_autosave(removed_path);
        }
        self.save();
    }

    /// Write the list back, one entry per line: `<unix-seconds>\t<path>`
    /// when a load stamp is known, the bare path for legacy unstamped
    /// entries. Failures are logged, not surfaced: losing the recent
    /// list on exit is minor.
    fn save(&self) {
        let Some(store) = &self.store else {
            return;
        };
        if let Some(parent) = store.parent()
            && let Err(error) = std::fs::create_dir_all(parent)
        {
            log::warn!(
                "cannot create recent ROMs dir {}: {error}",
                parent.display()
            );
            return;
        }
        let body: String = self
            .entries
            .iter()
            .map(|entry| match entry.loaded_at {
                Some(secs) => format!("{secs}\t{}\n", entry.path.display()),
                None => format!("{}\n", entry.path.display()),
            })
            .collect();
        if let Err(error) = std::fs::write(store, body) {
            log::warn!("cannot write recent ROMs {}: {error}", store.display());
        }
    }
}

/// Read one entry per line, ignoring blank lines. A line is either
/// the extended `<unix-seconds>\t<path>` form or a legacy bare path
/// (no stamp). A path that literally begins with `<digits>\t` would
/// parse as stamped; that shape cannot arise from our own writes of
/// unstamped entries beyond such a pathological ROM path.
fn read_entries(store: &Path) -> Vec<RecentRomEntry> {
    let Ok(body) = std::fs::read_to_string(store) else {
        return Vec::new();
    };
    body.lines().filter_map(parse_entry).collect()
}

fn parse_entry(line: &str) -> Option<RecentRomEntry> {
    let line = line.trim();
    if line.is_empty() {
        return None;
    }
    if let Some((stamp, path)) = line.split_once('\t')
        && let Ok(secs) = stamp.trim().parse::<u64>()
        && !path.trim().is_empty()
    {
        return Some(RecentRomEntry {
            path: PathBuf::from(path.trim()),
            loaded_at: Some(secs),
        });
    }
    Some(RecentRomEntry {
        path: PathBuf::from(line),
        loaded_at: None,
    })
}

/// Whether two paths name the same file, by spelling or by
/// canonical identity. Canonicalization additionally equates
/// spellings differing through symlinks or `.`/`..` components
/// (only when both resolve). This is the identity Recent ROMs
/// entries, Auto Save slots, and replacement-load detection use.
pub(crate) fn same_path(first: &Path, second: &Path) -> bool {
    first == second
        || matches!(
            (std::fs::canonicalize(first), std::fs::canonicalize(second)),
            (Ok(first), Ok(second)) if first == second
        )
}

/// The current Unix time in seconds; `None` only before the epoch.
pub(crate) fn now_unix_seconds() -> Option<u64> {
    SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .ok()
        .map(|elapsed| elapsed.as_secs())
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A unique store path under the temp dir, cleaned by the caller.
    fn temp_store(tag: &str) -> PathBuf {
        std::env::temp_dir()
            .join(format!("nes_gui_recent_{}_{tag}", std::process::id()))
            .join(RECENT_ROMS_FILE)
    }

    fn path(name: &str) -> PathBuf {
        PathBuf::from(format!("/roms/{name}.nes"))
    }

    fn entry_paths(recent: &RecentRoms) -> Vec<PathBuf> {
        recent
            .entries()
            .iter()
            .map(|entry| entry.path.clone())
            .collect()
    }

    #[test]
    fn record_keeps_newest_first_without_duplicates() {
        let mut recent = RecentRoms::load_from(None);

        recent.record(&path("a"));
        recent.record(&path("b"));
        recent.record(&path("a"));

        assert_eq!(entry_paths(&recent), [path("a"), path("b")]);
        assert!(
            recent
                .entries()
                .iter()
                .all(|entry| entry.loaded_at.is_some())
        );
    }

    #[test]
    fn record_caps_the_list() {
        let mut recent = RecentRoms::load_from(None);
        for index in 0..12 {
            recent.record(&path(&format!("game{index}")));
        }

        assert_eq!(recent.entries().len(), MAX_RECENT_ROMS);
        assert_eq!(recent.entries()[0].path, path("game11"));
    }

    #[test]
    fn remove_drops_only_that_path_and_clear_empties() {
        let mut recent = RecentRoms::load_from(None);
        recent.record(&path("a"));
        recent.record(&path("b"));

        recent.remove(&path("a"));
        assert_eq!(entry_paths(&recent), [path("b")]);

        recent.clear();
        assert!(recent.is_empty());
    }

    #[test]
    fn persists_and_reloads_in_order() {
        let store = temp_store("roundtrip");
        let mut recent = RecentRoms::load_from(Some(store.clone()));
        recent.record(&path("a"));
        recent.record(&path("b"));

        let reloaded = RecentRoms::load_from(Some(store.clone()));

        assert_eq!(entry_paths(&reloaded), [path("b"), path("a")]);
        std::fs::remove_dir_all(store.parent().unwrap()).unwrap();
    }

    #[test]
    fn blank_lines_are_ignored() {
        let store = temp_store("blank_lines");
        std::fs::create_dir_all(store.parent().unwrap()).unwrap();
        std::fs::write(&store, " /roms/a.nes \n\n/roms/b.nes\n").unwrap();

        let recent = RecentRoms::load_from(Some(store.clone()));

        assert_eq!(entry_paths(&recent), [path("a"), path("b")]);
        std::fs::remove_dir_all(store.parent().unwrap()).unwrap();
    }

    #[test]
    fn legacy_path_only_entries_migrate_in_order_without_datetimes() {
        let store = temp_store("legacy");
        std::fs::create_dir_all(store.parent().unwrap()).unwrap();
        std::fs::write(&store, "/roms/a.nes\n/roms/b.nes\n").unwrap();

        let recent = RecentRoms::load_from(Some(store.clone()));

        assert_eq!(entry_paths(&recent), [path("a"), path("b")]);
        assert!(
            recent
                .entries()
                .iter()
                .all(|entry| entry.loaded_at.is_none()),
            "legacy entries carry no datetime until replayed"
        );
        std::fs::remove_dir_all(store.parent().unwrap()).unwrap();
    }

    #[test]
    fn stamped_and_legacy_lines_round_trip() {
        let store = temp_store("stamped");
        let mut recent = RecentRoms::load_from(Some(store.clone()));
        recent.record_at(&path("a"), Some(1_700_000_000));
        recent.record_at(&path("b"), None);

        let reloaded = RecentRoms::load_from(Some(store.clone()));

        assert_eq!(reloaded.entries()[0].path, path("b"));
        assert_eq!(reloaded.entries()[0].loaded_at, None);
        assert_eq!(reloaded.entries()[1].path, path("a"));
        assert_eq!(reloaded.entries()[1].loaded_at, Some(1_700_000_000));
        std::fs::remove_dir_all(store.parent().unwrap()).unwrap();
    }

    #[test]
    fn recording_again_restamps_the_entry() {
        let mut recent = RecentRoms::load_from(None);
        recent.record_at(&path("a"), Some(10));
        recent.record_at(&path("b"), Some(20));
        recent.record_at(&path("a"), Some(30));

        assert_eq!(recent.entries().len(), 2);
        assert_eq!(recent.entries()[0].path, path("a"));
        assert_eq!(recent.entries()[0].loaded_at, Some(30));
    }

    fn write_thumb(store: &Path, rom: &Path) {
        let dir = store.parent().unwrap().join("thumbs");
        let thumbs = Thumbnails::at(Some(dir));
        assert!(thumbs.store(rom, &vec![7u8; 256 * 240 * 4]));
    }

    fn thumb_path(store: &Path, rom: &Path) -> PathBuf {
        Thumbnails::at(Some(store.parent().unwrap().join("thumbs")))
            .path_for(rom)
            .unwrap()
    }

    fn write_autosave(store: &Path, rom: &Path) {
        let dir = store.parent().unwrap().join("autosaves");
        let saves = crate::autosave::AutoSaves::at(Some(dir));
        let save = crate::autosave::AutoSave {
            rom_path: rom.to_string_lossy().into_owned(),
            rom_sha256: "hash".to_owned(),
            captured_at: 99,
            snapshot: serde_json::json!({"format_version": 1}),
        };
        assert!(saves.store(rom, &save));
    }

    fn autosave_path(store: &Path, rom: &Path) -> PathBuf {
        crate::autosave::AutoSaves::at(Some(store.parent().unwrap().join("autosaves")))
            .path_for(rom)
            .unwrap()
    }

    #[test]
    fn eviction_deletes_the_evicted_thumbnail() {
        let store = temp_store("evictthumb");
        let mut recent = RecentRoms::load_from(Some(store.clone()));
        for index in 0..11 {
            let rom = path(&format!("game{index}"));
            recent.record_at(&rom, Some(1));
            write_thumb(&store, &rom);
            write_autosave(&store, &rom);
        }

        assert_eq!(recent.entries().len(), MAX_RECENT_ROMS);
        assert!(
            !thumb_path(&store, &path("game0")).exists(),
            "the evicted game's thumbnail is gone"
        );
        assert!(
            thumb_path(&store, &path("game10")).exists(),
            "the survivor keeps its thumbnail"
        );
        assert!(
            !autosave_path(&store, &path("game0")).exists(),
            "the evicted game's auto save is gone"
        );
        assert!(
            autosave_path(&store, &path("game10")).exists(),
            "the survivor keeps its auto save"
        );
        std::fs::remove_dir_all(store.parent().unwrap()).unwrap();
    }

    #[test]
    fn remove_and_clear_delete_thumbnails() {
        let store = temp_store("removethumb");
        let mut recent = RecentRoms::load_from(Some(store.clone()));
        recent.record_at(&path("a"), Some(1));
        recent.record_at(&path("b"), Some(2));
        write_thumb(&store, &path("a"));
        write_thumb(&store, &path("b"));
        write_autosave(&store, &path("a"));
        write_autosave(&store, &path("b"));

        recent.remove(&path("a"));
        assert!(!thumb_path(&store, &path("a")).exists());
        assert!(thumb_path(&store, &path("b")).exists());
        assert!(!autosave_path(&store, &path("a")).exists());
        assert!(autosave_path(&store, &path("b")).exists());

        recent.clear();
        assert!(!thumb_path(&store, &path("b")).exists());
        assert!(!autosave_path(&store, &path("b")).exists());
        std::fs::remove_dir_all(store.parent().unwrap()).unwrap();
    }
}
