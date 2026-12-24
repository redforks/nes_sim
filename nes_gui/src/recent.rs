//! The File > Recent ROMs list: most-recently-used ROM paths, persisted in
//! the platform app config dir.

use std::path::{Path, PathBuf};

use crate::config::config_dir;

/// How many recent ROM paths the list keeps.
const MAX_RECENT_ROMS: usize = 10;

/// File name under the app config dir.
const RECENT_ROMS_FILE: &str = "recent_roms.txt";

/// Most-recently-used ROM paths, newest first, mirrored to a text file.
pub(crate) struct RecentRoms {
    paths: Vec<PathBuf>,
    /// Where the list persists; `None` keeps it in memory only.
    store: Option<PathBuf>,
}

impl Default for RecentRoms {
    /// An empty, in-memory-only list: the default behind [`Self::load`]
    /// when no list was saved.
    fn default() -> Self {
        Self {
            paths: Vec::new(),
            store: None,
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
    fn load_from(store: Option<PathBuf>) -> Self {
        let mut paths = store.as_deref().map(read_paths).unwrap_or_default();
        paths.truncate(MAX_RECENT_ROMS);
        Self { paths, store }
    }

    /// The paths to list, newest first.
    pub(crate) fn paths(&self) -> &[PathBuf] {
        &self.paths
    }

    /// Whether there is anything to list.
    pub(crate) fn is_empty(&self) -> bool {
        self.paths.is_empty()
    }

    /// Move `path` to the front, cap the list, and persist it.
    pub(crate) fn record(&mut self, path: &Path) {
        self.paths.retain(|known| known != path);
        self.paths.insert(0, path.to_path_buf());
        self.paths.truncate(MAX_RECENT_ROMS);
        self.save();
    }

    /// Drop `path` if present and persist the change.
    pub(crate) fn remove(&mut self, path: &Path) {
        let before = self.paths.len();
        self.paths.retain(|known| known != path);
        if self.paths.len() != before {
            self.save();
        }
    }

    /// Drop every entry and persist the empty list.
    pub(crate) fn clear(&mut self) {
        if self.paths.is_empty() {
            return;
        }
        self.paths.clear();
        self.save();
    }

    /// Write the list back, one path per line. Failures are logged, not
    /// surfaced: losing the recent list on exit is minor.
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
            .paths
            .iter()
            .map(|path| format!("{}\n", path.display()))
            .collect();
        if let Err(error) = std::fs::write(store, body) {
            log::warn!("cannot write recent ROMs {}: {error}", store.display());
        }
    }
}

/// Read one path per line, ignoring blank lines.
fn read_paths(store: &Path) -> Vec<PathBuf> {
    let Ok(body) = std::fs::read_to_string(store) else {
        return Vec::new();
    };
    body.lines()
        .map(str::trim)
        .filter(|line| !line.is_empty())
        .map(PathBuf::from)
        .collect()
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

    #[test]
    fn record_keeps_newest_first_without_duplicates() {
        let mut recent = RecentRoms::load_from(None);

        recent.record(&path("a"));
        recent.record(&path("b"));
        recent.record(&path("a"));

        assert_eq!(recent.paths(), [path("a"), path("b")]);
    }

    #[test]
    fn record_caps_the_list() {
        let mut recent = RecentRoms::load_from(None);
        for index in 0..12 {
            recent.record(&path(&format!("game{index}")));
        }

        assert_eq!(recent.paths().len(), MAX_RECENT_ROMS);
        assert_eq!(recent.paths()[0], path("game11"));
    }

    #[test]
    fn remove_drops_only_that_path_and_clear_empties() {
        let mut recent = RecentRoms::load_from(None);
        recent.record(&path("a"));
        recent.record(&path("b"));

        recent.remove(&path("a"));
        assert_eq!(recent.paths(), [path("b")]);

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

        assert_eq!(reloaded.paths(), [path("b"), path("a")]);
        std::fs::remove_dir_all(store.parent().unwrap()).unwrap();
    }

    #[test]
    fn blank_lines_are_ignored() {
        let store = temp_store("blank_lines");
        std::fs::create_dir_all(store.parent().unwrap()).unwrap();
        std::fs::write(&store, " /roms/a.nes \n\n/roms/b.nes\n").unwrap();

        let recent = RecentRoms::load_from(Some(store.clone()));

        assert_eq!(recent.paths(), [path("a"), path("b")]);
        std::fs::remove_dir_all(store.parent().unwrap()).unwrap();
    }
}
