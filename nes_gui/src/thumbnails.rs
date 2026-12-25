//! Recent Games thumbnails: the presented palette-applied frame,
//! stored per ROM in the app config dir (never beside the user's
//! ROM files). A thumbnail refreshes only when its game is left —
//! Home View opening, app exit, or a load replacing it — from the
//! same presented frame as that leaving capture's Auto Save; there
//! is no periodic capture.
//!
//! Storage format: PNG. A raw RGBA frame is 246 KB; PNG brings a
//! gameplay frame to roughly 10-30 KB, and the workspace `image`
//! dependency is already pinned PNG-only. Writes go to a temporary
//! sibling and rename into place, so a failed or interrupted write
//! keeps the previous thumbnail. Every failure here is logged and
//! swallowed: a missing thumbnail is a placeholder tile, never an
//! interruption of play.

use std::path::{Path, PathBuf};

use crate::config::config_dir;
use crate::{FRAME_HEIGHT, FRAME_WIDTH};

/// The stored thumbnail file name for a ROM path: a stable FNV-1a
/// hash of the path string the Recent ROMs entry carries. Two paths
/// that stringify alike are the same Recent ROMs entry anyway, and
/// a 64-bit hash collision across at most ten live entries is not a
/// practical concern.
pub(crate) fn thumb_file_name(rom_path: &Path) -> String {
    let mut hash: u64 = 0xcbf2_9ce4_8422_2325;
    for byte in rom_path.to_string_lossy().bytes() {
        hash ^= u64::from(byte);
        hash = hash.wrapping_mul(0x0000_0100_0000_01b3);
    }
    format!("{hash:016x}.png")
}

/// Where thumbnails live, and the store/load/remove operations on
/// them. `None` directory = in-memory mode: stores refuse quietly
/// and loads always miss.
#[derive(Clone, Debug, Default)]
pub(crate) struct Thumbnails {
    dir: Option<PathBuf>,
}

impl Thumbnails {
    /// The production store: `<config_dir>/thumbs`.
    pub(crate) fn load() -> Self {
        Self {
            dir: config_dir().map(|dir| dir.join("thumbs")),
        }
    }

    /// The test seam behind [`Self::load`]: `dir` is the thumbnail
    /// directory itself (not a file beneath it).
    #[cfg(test)]
    pub(crate) fn at(dir: Option<PathBuf>) -> Self {
        Self { dir }
    }

    /// The thumbnail file for `rom_path`, when a directory is set.
    pub(crate) fn path_for(&self, rom_path: &Path) -> Option<PathBuf> {
        self.dir
            .as_ref()
            .map(|dir| dir.join(thumb_file_name(rom_path)))
    }

    /// Encode `rgba` (a full presented frame) as this ROM's
    /// thumbnail, overwriting the previous one. False — with the
    /// previous thumbnail untouched — on any failure.
    pub(crate) fn store(&self, rom_path: &Path, rgba: &[u8]) -> bool {
        let Some(path) = self.path_for(rom_path) else {
            return false;
        };
        let Some(bytes) = encode_png(rgba) else {
            log::warn!(
                "cannot encode thumbnail for {}: bad frame size",
                rom_path.display()
            );
            return false;
        };
        let Some(parent) = path.parent() else {
            return false;
        };
        if let Err(error) = std::fs::create_dir_all(parent) {
            log::warn!("cannot create thumbnails dir {}: {error}", parent.display());
            return false;
        }
        let temp = parent.join(format!(".{}", thumb_file_name(rom_path)));
        match std::fs::write(&temp, &bytes).and_then(|()| std::fs::rename(&temp, &path)) {
            Ok(()) => true,
            Err(error) => {
                log::warn!("cannot write thumbnail {}: {error}", path.display());
                let _ = std::fs::remove_file(&temp);
                false
            }
        }
    }

    /// The stored thumbnail's RGBA bytes, when one exists and
    /// decodes as a full frame. A missing file is the normal
    /// no-thumbnail-yet case and stays silent; a corrupt one logs.
    pub(crate) fn load_rgba(&self, rom_path: &Path) -> Option<Vec<u8>> {
        let path = self.path_for(rom_path)?;
        let bytes = std::fs::read(&path).ok()?;
        match image::load_from_memory(&bytes) {
            Ok(decoded)
                if decoded.width() as usize == FRAME_WIDTH
                    && decoded.height() as usize == FRAME_HEIGHT =>
            {
                Some(decoded.into_rgba8().into_raw())
            }
            Ok(decoded) => {
                log::warn!(
                    "thumbnail {} is {}x{}, expected {FRAME_WIDTH}x{FRAME_HEIGHT}; ignoring",
                    path.display(),
                    decoded.width(),
                    decoded.height()
                );
                None
            }
            Err(error) => {
                log::warn!("cannot read thumbnail {}: {error}", path.display());
                None
            }
        }
    }

    /// Delete `rom_path`'s thumbnail, if any. Failures log only.
    #[cfg(test)]
    pub(crate) fn remove(&self, rom_path: &Path) {
        if let Some(dir) = &self.dir {
            Self::remove_in(dir, rom_path);
        }
    }

    /// [`Self::remove`] against an explicit directory: the Recent
    /// ROMs store deletes thumbnails on eviction/removal/clear from
    /// its own configured directory.
    pub(crate) fn remove_in(dir: &Path, rom_path: &Path) {
        let path = dir.join(thumb_file_name(rom_path));
        match std::fs::remove_file(&path) {
            Ok(()) => {}
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => {}
            Err(error) => {
                log::warn!("cannot remove thumbnail {}: {error}", path.display());
            }
        }
    }
}

/// Encode a presented frame as PNG bytes; `None` when the slice is
/// not exactly one frame.
fn encode_png(rgba: &[u8]) -> Option<Vec<u8>> {
    use image::ImageEncoder;

    if rgba.len() != FRAME_WIDTH * FRAME_HEIGHT * 4 {
        return None;
    }
    let mut bytes = Vec::new();
    let encoder = image::codecs::png::PngEncoder::new(&mut bytes);
    encoder
        .write_image(
            rgba,
            u32::try_from(FRAME_WIDTH).ok()?,
            u32::try_from(FRAME_HEIGHT).ok()?,
            image::ExtendedColorType::Rgba8,
        )
        .ok()?;
    Some(bytes)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn temp_dir(tag: &str) -> PathBuf {
        std::env::temp_dir().join(format!("nes_gui_thumbs_{tag}_{}", std::process::id()))
    }

    fn frame(value: u8) -> Vec<u8> {
        vec![value; FRAME_WIDTH * FRAME_HEIGHT * 4]
    }

    #[test]
    fn store_round_trips_and_overwrites_in_place() {
        let dir = temp_dir("overwrite");
        let thumbs = Thumbnails::at(Some(dir.clone()));
        let rom = Path::new("/roms/game.nes");

        assert!(thumbs.store(rom, &frame(10)));
        assert_eq!(thumbs.load_rgba(rom), Some(frame(10)));
        let stored = thumbs.path_for(rom).unwrap();
        assert!(stored.exists());

        assert!(thumbs.store(rom, &frame(20)));
        assert_eq!(thumbs.load_rgba(rom), Some(frame(20)));
        assert_eq!(
            thumbs.path_for(rom).unwrap(),
            stored,
            "the same ROM overwrites the same file"
        );
        std::fs::remove_dir_all(&dir).unwrap();
    }

    #[test]
    fn a_short_frame_is_refused_without_a_file() {
        let dir = temp_dir("short");
        let thumbs = Thumbnails::at(Some(dir.clone()));
        let rom = Path::new("/roms/game.nes");

        assert!(!thumbs.store(rom, &[0u8; 16]));
        assert_eq!(thumbs.load_rgba(rom), None);
    }

    #[cfg(unix)]
    #[test]
    fn a_failed_write_keeps_the_previous_thumbnail() {
        use std::os::unix::fs::PermissionsExt;

        let dir = temp_dir("readonly");
        let thumbs = Thumbnails::at(Some(dir.clone()));
        let rom = Path::new("/roms/game.nes");
        assert!(thumbs.store(rom, &frame(10)));

        // A read-only directory refuses the temp write, so the store
        // fails and the first thumbnail survives untouched.
        std::fs::set_permissions(&dir, std::fs::Permissions::from_mode(0o555)).unwrap();
        assert!(!thumbs.store(rom, &frame(20)));
        std::fs::set_permissions(&dir, std::fs::Permissions::from_mode(0o755)).unwrap();

        assert_eq!(thumbs.load_rgba(rom), Some(frame(10)));
        std::fs::remove_dir_all(&dir).unwrap();
    }

    #[test]
    fn remove_deletes_the_file_and_ignores_missing_ones() {
        let dir = temp_dir("remove");
        let thumbs = Thumbnails::at(Some(dir.clone()));
        let rom = Path::new("/roms/game.nes");
        assert!(thumbs.store(rom, &frame(10)));
        let stored = thumbs.path_for(rom).unwrap();

        thumbs.remove(rom);
        assert!(!stored.exists());
        thumbs.remove(rom);
        assert_eq!(thumbs.load_rgba(rom), None);
        std::fs::remove_dir_all(&dir).ok();
    }

    #[test]
    fn file_names_are_stable_and_path_sensitive() {
        let a = thumb_file_name(Path::new("/roms/a.nes"));
        assert_eq!(a, thumb_file_name(Path::new("/roms/a.nes")));
        assert_ne!(a, thumb_file_name(Path::new("/roms/b.nes")));
        assert!(a.ends_with(".png"));
    }

    #[test]
    fn in_memory_mode_never_stores_or_loads() {
        let thumbs = Thumbnails::at(None);
        let rom = Path::new("/roms/game.nes");
        assert!(!thumbs.store(rom, &frame(10)));
        assert_eq!(thumbs.load_rgba(rom), None);
        thumbs.remove(rom);
    }
}
