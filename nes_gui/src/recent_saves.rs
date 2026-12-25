//! The Home View Recent Save States list: most-recently-used save
//! state paths with the ROM name each belongs to, persisted in the
//! platform app config dir beside the Recent ROMs list.
//!
//! The registry only remembers where saves live; the save files
//! themselves are never moved, copied, or written by this module.

use std::path::{Path, PathBuf};

use crate::config::config_dir;
use crate::thumbnails::Thumbnails;

/// How many recent save states the list keeps.
const MAX_RECENT_SAVES: usize = 20;

/// File name under the app config dir.
const RECENT_SAVES_FILE: &str = "recent_saves.txt";

/// One Recent Save States entry: the save file path and the display
/// name of the ROM it belongs to (the loaded ROM at save time, or the
/// envelope's stored ROM at load time).
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct RecentSaveEntry {
    pub(crate) path: PathBuf,
    pub(crate) rom_name: String,
}

/// Most-recently-used save entries, newest first, mirrored to a text
/// file: one `<save_path>\t<rom_name>` line per entry.
pub(crate) struct RecentSaves {
    entries: Vec<RecentSaveEntry>,
    /// Where the list persists; `None` keeps it in memory only.
    store: Option<PathBuf>,
    /// Where entry thumbnails live (`<store dir>/thumbs` in
    /// production) so eviction can delete them; `None` keeps
    /// thumbnails unmanaged (in-memory lists).
    thumbs_dir: Option<PathBuf>,
}

impl Default for RecentSaves {
    /// An empty, in-memory-only list: the default behind [`Self::load`]
    /// when no list was saved.
    fn default() -> Self {
        Self {
            entries: Vec::new(),
            store: None,
            thumbs_dir: None,
        }
    }
}

impl RecentSaves {
    /// Load the persisted list from the app config dir.
    ///
    /// An unreadable or absent file is an empty list: the recent list
    /// is a convenience, never a reason to refuse startup.
    pub(crate) fn load() -> Self {
        let store = config_dir().map(|dir| dir.join(RECENT_SAVES_FILE));
        Self::load_from(store)
    }

    /// The test seam behind [`Self::load`].
    pub(crate) fn load_from(store: Option<PathBuf>) -> Self {
        let mut entries = store.as_deref().map(read_entries).unwrap_or_default();
        entries.truncate(MAX_RECENT_SAVES);
        let thumbs_dir = store
            .as_deref()
            .and_then(Path::parent)
            .map(|dir| dir.join("thumbs"));
        Self {
            entries,
            store,
            thumbs_dir,
        }
    }

    /// Delete one save's stored thumbnail, when this list manages
    /// thumbnails. Failures log inside the store; cleanup never
    /// disturbs the list operation itself.
    fn delete_thumb(&self, save_path: &Path) {
        if let Some(dir) = &self.thumbs_dir {
            Thumbnails::remove_in(dir, save_path);
        }
    }

    /// The entries to list, newest first.
    pub(crate) fn entries(&self) -> &[RecentSaveEntry] {
        &self.entries
    }

    /// Whether there is anything to list.
    pub(crate) fn is_empty(&self) -> bool {
        self.entries.is_empty()
    }

    /// Move `path` to the front under `rom_name`, cap the list, and
    /// persist it. Callers record only successful GUI saves and loads
    /// (dialog-loaded included); a refused or inert attempt records
    /// nothing. Re-recording a path replaces its ROM name.
    pub(crate) fn record(&mut self, path: &Path, rom_name: &str) {
        self.entries.retain(|known| known.path != path);
        self.entries.insert(
            0,
            RecentSaveEntry {
                path: path.to_path_buf(),
                rom_name: sanitize_rom_name(rom_name),
            },
        );
        // Entries pushed past the cap are evicted; their stored
        // thumbnails go with them. The save files themselves are
        // never touched.
        let evicted: Vec<PathBuf> = self
            .entries
            .iter()
            .skip(MAX_RECENT_SAVES)
            .map(|entry| entry.path.clone())
            .collect();
        self.entries.truncate(MAX_RECENT_SAVES);
        for evicted_path in &evicted {
            self.delete_thumb(evicted_path);
        }
        self.save();
    }

    /// Remove one entry (a Home tile's Remove button) and its stored
    /// thumbnail. The save file itself is never touched.
    pub(crate) fn remove(&mut self, save_path: &Path) {
        self.entries.retain(|entry| entry.path != save_path);
        self.delete_thumb(save_path);
        self.save();
    }

    /// Write the list back, one entry per line. Failures are logged,
    /// not surfaced: losing the recent list on exit is minor.
    fn save(&self) {
        let Some(store) = &self.store else {
            return;
        };
        if let Some(parent) = store.parent()
            && let Err(error) = std::fs::create_dir_all(parent)
        {
            log::warn!(
                "cannot create recent saves dir {}: {error}",
                parent.display()
            );
            return;
        }
        let body: String = self
            .entries
            .iter()
            .map(|entry| format!("{}\t{}\n", entry.path.display(), entry.rom_name))
            .collect();
        if let Err(error) = std::fs::write(store, body) {
            log::warn!("cannot write recent saves {}: {error}", store.display());
        }
    }
}

/// Read one `<path>\t<rom_name>` entry per line, ignoring blank and
/// malformed (tab-less or half-empty) lines.
fn read_entries(store: &Path) -> Vec<RecentSaveEntry> {
    let Ok(body) = std::fs::read_to_string(store) else {
        return Vec::new();
    };
    body.lines().filter_map(parse_entry).collect()
}

fn parse_entry(line: &str) -> Option<RecentSaveEntry> {
    let (path, rom_name) = line.split_once('\t')?;
    let path = path.trim();
    let rom_name = rom_name.trim();
    if path.is_empty() || rom_name.is_empty() {
        return None;
    }
    Some(RecentSaveEntry {
        path: PathBuf::from(path),
        rom_name: rom_name.to_string(),
    })
}

/// A ROM name can never break the one-line-per-entry store format:
/// separator and line-break characters become spaces.
fn sanitize_rom_name(rom_name: &str) -> String {
    rom_name
        .chars()
        .map(|ch| {
            if matches!(ch, '\t' | '\n' | '\r') {
                ' '
            } else {
                ch
            }
        })
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    fn temp_store(name: &str) -> PathBuf {
        std::env::temp_dir()
            .join(format!(
                "nes_gui_recent_saves_{name}_{}",
                std::process::id()
            ))
            .join(RECENT_SAVES_FILE)
    }

    fn path(name: &str) -> PathBuf {
        PathBuf::from(format!("/saves/{name}.state"))
    }

    fn entry_paths(recent: &RecentSaves) -> Vec<PathBuf> {
        recent
            .entries()
            .iter()
            .map(|entry| entry.path.clone())
            .collect()
    }

    #[test]
    fn record_keeps_newest_first_and_dedups_by_path() {
        let mut recent = RecentSaves::load_from(None);
        recent.record(&path("a"), "a.nes");
        recent.record(&path("b"), "b.nes");
        recent.record(&path("a"), "a-renamed.nes");

        assert_eq!(entry_paths(&recent), [path("a"), path("b")]);
        assert_eq!(
            recent.entries()[0].rom_name,
            "a-renamed.nes",
            "re-recording replaces the ROM name"
        );
    }

    #[test]
    fn record_caps_the_list_at_twenty() {
        let mut recent = RecentSaves::load_from(None);
        for index in 0..25 {
            recent.record(&path(&format!("s{index}")), "game.nes");
        }

        assert_eq!(recent.entries().len(), MAX_RECENT_SAVES);
        assert_eq!(recent.entries()[0].path, path("s24"));
    }

    #[test]
    fn persists_and_reloads_in_order() {
        let store = temp_store("roundtrip");
        let mut recent = RecentSaves::load_from(Some(store.clone()));
        recent.record(&path("a"), "a.nes");
        recent.record(&path("b"), "b.nes");

        let reloaded = RecentSaves::load_from(Some(store.clone()));

        assert_eq!(entry_paths(&reloaded), [path("b"), path("a")]);
        assert_eq!(reloaded.entries()[1].rom_name, "a.nes");
        std::fs::remove_dir_all(store.parent().unwrap()).unwrap();
    }

    #[test]
    fn malformed_lines_are_ignored() {
        let store = temp_store("malformed");
        std::fs::create_dir_all(store.parent().unwrap()).unwrap();
        std::fs::write(
            &store,
            "\n/saves/a.state\ta.nes\nno-tab-here\n\tmissing-path\n/saves/b.state\t\n/saves/c.state\tc.nes\n",
        )
        .unwrap();

        let recent = RecentSaves::load_from(Some(store.clone()));

        assert_eq!(entry_paths(&recent), [path("a"), path("c")]);
        std::fs::remove_dir_all(store.parent().unwrap()).unwrap();
    }

    #[test]
    fn rom_names_cannot_break_the_line_format() {
        let mut recent = RecentSaves::load_from(None);
        recent.record(&path("a"), "bad\tname\n.nes");

        assert_eq!(recent.entries()[0].rom_name, "bad name .nes");
    }

    #[test]
    fn eviction_deletes_the_evicted_thumbnail() {
        let store = temp_store("evictthumb");
        let thumbs = Thumbnails::at(Some(store.parent().unwrap().join("thumbs")));
        let mut recent = RecentSaves::load_from(Some(store.clone()));
        for index in 0..21 {
            let save = path(&format!("s{index}"));
            recent.record(&save, "game.nes");
            assert!(thumbs.store(&save, &vec![7u8; 256 * 240 * 4]));
        }

        assert_eq!(recent.entries().len(), MAX_RECENT_SAVES);
        assert_eq!(
            thumbs.load_rgba(&path("s0")),
            None,
            "the evicted save's thumbnail is gone"
        );
        assert!(
            thumbs.load_rgba(&path("s20")).is_some(),
            "the survivor keeps its thumbnail"
        );
        std::fs::remove_dir_all(store.parent().unwrap()).unwrap();
    }

    #[test]
    fn removal_deletes_the_entry_and_thumbnail_and_persists() {
        let store = temp_store("remove");
        let thumbs = Thumbnails::at(Some(store.parent().unwrap().join("thumbs")));
        let mut recent = RecentSaves::load_from(Some(store.clone()));
        recent.record(&path("keep"), "keep.nes");
        recent.record(&path("gone"), "gone.nes");
        assert!(thumbs.store(&path("gone"), &vec![9u8; 256 * 240 * 4]));
        assert!(thumbs.store(&path("keep"), &vec![9u8; 256 * 240 * 4]));

        recent.remove(&path("gone"));

        let reloaded = RecentSaves::load_from(Some(store.clone()));
        assert_eq!(
            reloaded
                .entries()
                .iter()
                .map(|e| e.path.as_path())
                .collect::<Vec<_>>(),
            vec![path("keep").as_path()],
            "the entry is gone and the removal persisted"
        );
        assert_eq!(thumbs.load_rgba(&path("gone")), None, "thumbnail deleted");
        assert!(
            thumbs.load_rgba(&path("keep")).is_some(),
            "survivor untouched"
        );
        std::fs::remove_dir_all(store.parent().unwrap()).unwrap();
    }
}
