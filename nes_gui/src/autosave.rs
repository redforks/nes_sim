//! Per-entry Auto Save slots: one private wrapper file per Recent
//! ROMs entry, under `<config_dir>/autosaves/` (never beside the
//! user's ROM files). The wrapper is the ADR 0056 save-state
//! envelope — `{rom_path, snapshot}` — plus the ROM content hash at
//! capture and the capture time in Unix seconds, so the existing
//! envelope reader restores the nested Snapshot DTO unchanged and
//! Continue can refuse a ROM file whose contents changed since the
//! capture (issue #408; tracer in #409).
//!
//! Writes are transactional (temp sibling + rename, via the save
//! state's writer): a failed write keeps the previous Auto Save.
//! Every failure here is logged and swallowed; a missing or corrupt
//! slot reads as absent/unusable, never as an error for the caller.

use std::path::{Path, PathBuf};

use crate::config::config_dir;
use crate::session::write_state_transaction;

/// One captured Auto Save: canonical ROM path, the ROM's content
/// hash at capture, the capture time (Unix seconds), and the
/// unchanged Snapshot DTO.
#[derive(Clone, Debug, PartialEq)]
pub(crate) struct AutoSave {
    pub(crate) rom_path: String,
    pub(crate) rom_sha256: String,
    pub(crate) captured_at: u64,
    pub(crate) snapshot: serde_json::Value,
}

impl AutoSave {
    /// The Snapshot DTO as compact JSON text.
    pub(crate) fn snapshot_text(&self) -> String {
        self.snapshot.to_string()
    }

    fn to_json_text(&self) -> String {
        serde_json::json!({
            "rom_path": self.rom_path,
            "rom_sha256": self.rom_sha256,
            "captured_at": self.captured_at,
            "snapshot": self.snapshot,
        })
        .to_string()
    }

    /// Parse a wrapper file's text. `None` for anything that is not
    /// a well-formed wrapper (missing/wrong-typed fields included).
    fn parse(text: &str) -> Option<Self> {
        let value: serde_json::Value = serde_json::from_str(text).ok()?;
        Some(Self {
            rom_path: value.get("rom_path")?.as_str()?.to_owned(),
            rom_sha256: value.get("rom_sha256")?.as_str()?.to_owned(),
            captured_at: value.get("captured_at")?.as_u64()?,
            snapshot: value.get("snapshot")?.clone(),
        })
    }
}

/// The shared per-entry store file name: a stable FNV-1a hash of
/// the path string the Recent ROMs entry carries, plus `extension`.
/// Auto Save slots and thumbnails key their files alike, so the
/// hash loop lives here once for both stores.
pub(crate) fn hashed_file_name(path: &Path, extension: &str) -> String {
    let mut hash: u64 = 0xcbf2_9ce4_8422_2325;
    for byte in path.to_string_lossy().bytes() {
        hash ^= u64::from(byte);
        hash = hash.wrapping_mul(0x0000_0100_0000_01b3);
    }
    format!("{hash:016x}.{extension}")
}

/// The stored Auto Save file name for an entry path.
pub(crate) fn autosave_file_name(entry_path: &Path) -> String {
    hashed_file_name(entry_path, "autosave")
}

/// Where Auto Save slots live, and their store/read/remove
/// operations. `None` directory = in-memory mode: stores refuse
/// quietly and reads always miss.
#[derive(Clone, Debug, Default)]
pub(crate) struct AutoSaves {
    dir: Option<PathBuf>,
}

impl AutoSaves {
    /// The production store: `<config_dir>/autosaves`.
    pub(crate) fn load() -> Self {
        Self {
            dir: config_dir().map(|dir| dir.join("autosaves")),
        }
    }

    /// The test seam behind [`Self::load`]: `dir` is the autosave
    /// directory itself (not a file beneath it).
    #[cfg(test)]
    pub(crate) fn at(dir: Option<PathBuf>) -> Self {
        Self { dir }
    }

    /// The slot file for `entry_path`, when a directory is set.
    pub(crate) fn path_for(&self, entry_path: &Path) -> Option<PathBuf> {
        self.dir
            .as_ref()
            .map(|dir| dir.join(autosave_file_name(entry_path)))
    }

    /// Write `save` as `entry_path`'s Auto Save, overwriting the
    /// previous one transactionally. False — with the previous
    /// slot untouched — on any failure.
    pub(crate) fn store(&self, entry_path: &Path, save: &AutoSave) -> bool {
        let Some(path) = self.path_for(entry_path) else {
            return false;
        };
        let Some(parent) = path.parent() else {
            return false;
        };
        if let Err(error) = std::fs::create_dir_all(parent) {
            log::warn!("cannot create autosaves dir {}: {error}", parent.display());
            return false;
        }
        match write_state_transaction(&path, &save.to_json_text()) {
            Ok(()) => true,
            Err(error) => {
                log::warn!("cannot write auto save {}: {error}", path.display());
                false
            }
        }
    }

    /// The Auto Save stored for `entry_path`, when one exists and
    /// parses as a wrapper. A missing file is the normal
    /// no-Auto-Save-yet case and stays silent; a corrupt one logs.
    pub(crate) fn read(&self, entry_path: &Path) -> Option<AutoSave> {
        let path = self.path_for(entry_path)?;
        let text = std::fs::read_to_string(&path).ok()?;
        match AutoSave::parse(&text) {
            Some(save) => Some(save),
            None => {
                log::warn!("cannot read auto save {}: not an auto save", path.display());
                None
            }
        }
    }

    /// Whether a slot file exists for `entry_path`, even a corrupt
    /// one (a corrupt slot must still refuse on Continue rather
    /// than silently fall back to a fresh load).
    pub(crate) fn exists(&self, entry_path: &Path) -> bool {
        self.path_for(entry_path).is_some_and(|path| path.exists())
    }

    /// The capture time stored for `entry_path`; `None` when there
    /// is no slot or it does not parse (callers fall back to the
    /// entry's last-loaded time).
    pub(crate) fn captured_at(&self, entry_path: &Path) -> Option<u64> {
        self.read(entry_path).map(|save| save.captured_at)
    }

    /// Delete `entry_path`'s Auto Save, if any. Failures log only.
    #[cfg(test)]
    pub(crate) fn remove(&self, entry_path: &Path) {
        if let Some(dir) = &self.dir {
            Self::remove_in(dir, entry_path);
        }
    }

    /// [`Self::remove`] against an explicit directory: the Recent
    /// ROMs store deletes Auto Saves on eviction/removal/clear from
    /// its own configured directory.
    pub(crate) fn remove_in(dir: &Path, entry_path: &Path) {
        let path = dir.join(autosave_file_name(entry_path));
        match std::fs::remove_file(&path) {
            Ok(()) => {}
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => {}
            Err(error) => {
                log::warn!("cannot remove auto save {}: {error}", path.display());
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn temp_dir(tag: &str) -> PathBuf {
        std::env::temp_dir().join(format!("nes_gui_autosaves_{tag}_{}", std::process::id()))
    }

    fn sample(captured_at: u64) -> AutoSave {
        AutoSave {
            rom_path: "/roms/game.nes".to_owned(),
            rom_sha256: "abc123".to_owned(),
            captured_at,
            snapshot: serde_json::json!({"format_version": 1, "rom_sha256": "abc123"}),
        }
    }

    #[test]
    fn store_round_trips_the_wrapper() {
        let dir = temp_dir("roundtrip");
        let saves = AutoSaves::at(Some(dir.clone()));
        let rom = Path::new("/roms/game.nes");

        assert!(saves.store(rom, &sample(1_700_000_000)));
        assert_eq!(saves.read(rom), Some(sample(1_700_000_000)));
        assert_eq!(saves.captured_at(rom), Some(1_700_000_000));
        assert!(saves.exists(rom));
        assert!(saves.path_for(rom).unwrap().exists());
        std::fs::remove_dir_all(&dir).unwrap();
    }

    #[test]
    fn a_missing_slot_reads_as_absent() {
        let dir = temp_dir("missing");
        let saves = AutoSaves::at(Some(dir));
        let rom = Path::new("/roms/game.nes");
        assert_eq!(saves.read(rom), None);
        assert_eq!(saves.captured_at(rom), None);
        assert!(!saves.exists(rom));
    }

    #[test]
    fn a_corrupt_slot_reads_as_unusable_but_present() {
        let dir = temp_dir("corrupt");
        let saves = AutoSaves::at(Some(dir.clone()));
        let rom = Path::new("/roms/game.nes");
        assert!(saves.store(rom, &sample(42)));
        std::fs::write(saves.path_for(rom).unwrap(), b"not json").unwrap();

        assert_eq!(saves.read(rom), None);
        assert_eq!(saves.captured_at(rom), None);
        assert!(saves.exists(rom), "the slot is still there to refuse on");
        std::fs::remove_dir_all(&dir).unwrap();
    }

    #[cfg(unix)]
    #[test]
    fn a_failed_write_keeps_the_previous_auto_save() {
        use std::os::unix::fs::PermissionsExt;

        let dir = temp_dir("readonly");
        let saves = AutoSaves::at(Some(dir.clone()));
        let rom = Path::new("/roms/game.nes");
        assert!(saves.store(rom, &sample(10)));

        std::fs::set_permissions(&dir, std::fs::Permissions::from_mode(0o555)).unwrap();
        assert!(!saves.store(rom, &sample(20)));
        std::fs::set_permissions(&dir, std::fs::Permissions::from_mode(0o755)).unwrap();

        assert_eq!(saves.read(rom).map(|s| s.captured_at), Some(10));
        std::fs::remove_dir_all(&dir).unwrap();
    }

    #[test]
    fn remove_deletes_the_slot_and_ignores_missing_ones() {
        let dir = temp_dir("remove");
        let saves = AutoSaves::at(Some(dir.clone()));
        let rom = Path::new("/roms/game.nes");
        assert!(saves.store(rom, &sample(7)));
        let stored = saves.path_for(rom).unwrap();

        saves.remove(rom);
        assert!(!stored.exists());
        saves.remove(rom);
        AutoSaves::remove_in(&dir, rom);
        std::fs::remove_dir_all(&dir).ok();
    }

    #[test]
    fn in_memory_mode_never_stores_or_reads() {
        let saves = AutoSaves::at(None);
        let rom = Path::new("/roms/game.nes");
        assert!(!saves.store(rom, &sample(1)));
        assert_eq!(saves.read(rom), None);
        assert!(!saves.exists(rom));
    }
}
