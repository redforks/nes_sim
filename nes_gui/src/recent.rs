//! The File > Recent ROMs list: most-recently-used ROM paths, persisted in
//! the platform app config dir.

use std::path::{Path, PathBuf};
use std::time::{SystemTime, UNIX_EPOCH};

/// How many recent ROM paths the list keeps.
const MAX_RECENT_ROMS: usize = 10;

/// File name under the app config dir.
pub(crate) const RECENT_ROMS_FILE: &str = "recent_roms.txt";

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
}

impl Default for RecentRoms {
    /// An empty, in-memory-only list.
    fn default() -> Self {
        Self {
            entries: Vec::new(),
            store: None,
        }
    }
}

impl RecentRoms {
    /// Load the persisted list from `store`, the Home Library's
    /// `recent_roms.txt` under its one config root. An unreadable
    /// or absent file is an empty list: the recent list is a
    /// convenience, never a reason to refuse startup. `None`
    /// keeps the list in memory only. Sidecar deletion is not
    /// this store's job: the Home Library cascades removals to
    /// the Thumbnail and Auto Save stores.
    pub(crate) fn load_from(store: Option<PathBuf>) -> Self {
        let mut entries = store.as_deref().map(read_entries).unwrap_or_default();
        entries.truncate(MAX_RECENT_ROMS);
        Self { entries, store }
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
    /// is always the last successful load time. Returns the entry
    /// identities evicted past the cap (empty below it) so the Home
    /// Library can cascade their sidecars away.
    pub(crate) fn record(&mut self, path: &Path) -> Vec<PathBuf> {
        self.record_at(path, now_unix_seconds())
    }

    /// [`Self::record`] with an explicit stamp: the test seam behind
    /// it, and the only way to place an unstamped entry in tests.
    pub(crate) fn record_at(&mut self, path: &Path, loaded_at: Option<u64>) -> Vec<PathBuf> {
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
        // Entries pushed past the cap are evicted; the caller (the
        // Home Library) deletes their sidecars and reports them.
        let evicted: Vec<PathBuf> = self
            .entries
            .iter()
            .skip(MAX_RECENT_ROMS)
            .map(|entry| entry.path.clone())
            .collect();
        self.entries.truncate(MAX_RECENT_ROMS);
        self.save();
        evicted
    }

    /// Drop `path` if present and persist the change. Returns the
    /// removed entry identities (empty when nothing matched) so
    /// the Home Library can cascade their sidecars away.
    pub(crate) fn remove(&mut self, path: &Path) -> Vec<PathBuf> {
        let removed: Vec<PathBuf> = self
            .entries
            .iter()
            .filter(|known| same_path(&known.path, path))
            .map(|known| known.path.clone())
            .collect();
        if removed.is_empty() {
            return removed;
        }
        self.entries.retain(|known| !same_path(&known.path, path));
        self.save();
        removed
    }

    /// Drop every entry and persist the empty list. Returns every
    /// removed entry identity so the Home Library can cascade
    /// their sidecars away.
    pub(crate) fn clear(&mut self) -> Vec<PathBuf> {
        if self.entries.is_empty() {
            return Vec::new();
        }
        let removed: Vec<PathBuf> = self
            .entries
            .iter()
            .map(|entry| entry.path.clone())
            .collect();
        self.entries.clear();
        self.save();
        removed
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
}
