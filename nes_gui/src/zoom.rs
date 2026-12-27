//! Window Zoom for the GUI: Fit to window or a fixed integer scale,
//! persisted as `[video]` in the shared `settings.toml`.
//!
//! A fixed level is a physical-pixel scale (one NES pixel is N device
//! pixels); the frame code converts it to egui points. Fit is the default and
//! keeps the old fractional fill. ADR 0051 owns the contract.

use std::path::PathBuf;

use serde::{Deserialize, Serialize};

use crate::config::{self, CommitOutcome, Store};

/// The smallest fixed Window Zoom.
pub(crate) const MIN_ZOOM: u8 = 1;
/// The largest fixed Window Zoom.
pub(crate) const MAX_ZOOM: u8 = 9;

/// The GUI's Window Zoom choice.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub(crate) enum Zoom {
    /// Fill the window at the largest aspect-preserving fractional scale.
    #[default]
    Fit,
    /// One NES pixel is `N` physical device pixels.
    Fixed(u8),
}

impl Zoom {
    /// Every menu choice, in display order: Fit, then 1x through 9x.
    pub(crate) fn all() -> impl Iterator<Item = Self> {
        std::iter::once(Self::Fit).chain((MIN_ZOOM..=MAX_ZOOM).map(Self::Fixed))
    }

    /// The fixed scale, when this is not Fit.
    pub(crate) fn fixed(self) -> Option<u8> {
        match self {
            Self::Fit => None,
            Self::Fixed(n) => Some(n),
        }
    }

    /// Clamp a saved or hand-edited number into the offered range.
    fn sanitized(n: u8) -> Self {
        Self::Fixed(n.clamp(MIN_ZOOM, MAX_ZOOM))
    }

    /// The value persisted in `[video] zoom`.
    fn saved(self) -> SavedZoom {
        match self {
            Self::Fit => SavedZoom::Fit("fit".to_owned()),
            Self::Fixed(n) => SavedZoom::Fixed(n),
        }
    }
}

/// The persisted Window Zoom. `store` is where mutations write; it is not
/// part of the value.
#[derive(Debug, Clone, Default)]
pub(crate) struct ZoomConfig {
    zoom: Zoom,
    store: Store,
}

impl ZoomConfig {
    /// Load `[video]` from the shared settings file, falling back to Fit.
    pub(crate) fn load() -> Self {
        Self::load_from(config::settings_path())
    }

    /// The test seam behind [`Self::load`].
    ///
    /// A missing file, section or value means Fit. An unknown word is no
    /// saved choice; an integer outside 1..=9 is clamped. The store is kept
    /// so the next change writes the file.
    pub(crate) fn load_from(store: Option<PathBuf>) -> Self {
        let store = Store::at(store);
        let zoom = store
            .read_section::<PersistedZoom>(&["video"], "video config")
            .and_then(|persisted| persisted.zoom)
            .map(SavedZoom::zoom)
            .unwrap_or_default();
        Self { zoom, store }
    }

    /// The current choice.
    pub(crate) fn zoom(&self) -> Zoom {
        self.zoom
    }

    /// Commit a zoom level: apply it in memory and persist it as one
    /// action, reporting the outcome. Re-choosing the current level is
    /// `Unchanged` and writes nothing.
    pub(crate) fn set(&mut self, zoom: Zoom) -> CommitOutcome {
        if zoom == self.zoom {
            return CommitOutcome::Unchanged;
        }
        self.zoom = zoom;
        let persisted = PersistedZoom {
            zoom: Some(zoom.saved()),
        };
        self.store
            .commit_section(&["video"], &persisted, "video config")
    }
}

/// Two configs are equal when their settings are: the store path is where
/// they live, not what they mean.
impl PartialEq for ZoomConfig {
    fn eq(&self, other: &Self) -> bool {
        self.zoom == other.zoom
    }
}

impl Eq for ZoomConfig {}

/// The `[video]` document. The field is optional so a hand-edited file can
/// leave it out and keep the default.
#[derive(Debug, Default, Serialize, Deserialize)]
struct PersistedZoom {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    zoom: Option<SavedZoom>,
}

/// The two shapes `[video] zoom` accepts: the word `fit`, or an integer.
#[derive(Debug, Serialize, Deserialize)]
#[serde(untagged)]
enum SavedZoom {
    Fit(String),
    Fixed(u8),
}

impl SavedZoom {
    fn zoom(self) -> Zoom {
        match self {
            Self::Fit(word) if word.eq_ignore_ascii_case("fit") => Zoom::Fit,
            // An unknown word is no saved choice.
            Self::Fit(_) => Zoom::default(),
            Self::Fixed(n) => Zoom::sanitized(n),
        }
    }
}

#[cfg(test)]
mod tests {
    use std::path::Path;

    use super::*;

    /// A unique store path under the temp dir, cleaned by the caller.
    fn temp_store(tag: &str) -> PathBuf {
        std::env::temp_dir()
            .join(format!("nes_gui_zoom_{}_{tag}", std::process::id()))
            .join("settings.toml")
    }

    fn write_store(tag: &str, body: &str) -> PathBuf {
        let store = temp_store(tag);
        std::fs::create_dir_all(store.parent().unwrap()).unwrap();
        std::fs::write(&store, body).unwrap();
        store
    }

    fn cleanup(store: &Path) {
        let _ = std::fs::remove_dir_all(store.parent().unwrap());
    }

    #[test]
    fn a_missing_section_means_fit() {
        let store = temp_store("missing");
        assert_eq!(ZoomConfig::load_from(Some(store.clone())).zoom(), Zoom::Fit);
        cleanup(&store);
    }

    #[test]
    fn a_fixed_choice_round_trips_as_an_integer() {
        let store = temp_store("fixed");
        let mut config = ZoomConfig::load_from(Some(store.clone()));
        config.set(Zoom::Fixed(5));

        let body = std::fs::read_to_string(&store).unwrap();
        assert!(body.contains("[video]"), "{body}");
        assert!(body.contains("zoom = 5"), "{body}");
        assert_eq!(
            ZoomConfig::load_from(Some(store.clone())).zoom(),
            Zoom::Fixed(5)
        );
        cleanup(&store);
    }

    #[test]
    fn fit_round_trips_as_a_word() {
        let store = temp_store("fit");
        let mut config = ZoomConfig::load_from(Some(store.clone()));
        // Move away from the loaded default first: re-choosing it is
        // `Unchanged` and writes nothing, so the file would not exist.
        config.set(Zoom::Fixed(5));
        config.set(Zoom::Fit);

        let body = std::fs::read_to_string(&store).unwrap();
        assert!(body.contains("zoom = \"fit\""), "{body}");
        assert_eq!(ZoomConfig::load_from(Some(store.clone())).zoom(), Zoom::Fit);
        cleanup(&store);
    }

    #[test]
    fn an_out_of_range_saved_scale_is_clamped() {
        for (tag, saved, expected) in [
            ("high", "zoom = 12", Zoom::Fixed(9)),
            ("zero", "zoom = 0", Zoom::Fixed(1)),
        ] {
            let store = write_store(tag, &format!("[video]\n{saved}\n"));
            assert_eq!(ZoomConfig::load_from(Some(store.clone())).zoom(), expected);
            cleanup(&store);
        }
    }

    #[test]
    fn an_unknown_word_means_fit() {
        let store = write_store("unknown", "[video]\nzoom = \"huge\"\n");
        assert_eq!(ZoomConfig::load_from(Some(store.clone())).zoom(), Zoom::Fit);
        cleanup(&store);
    }

    #[test]
    fn every_offered_level_is_unique_and_in_range() {
        let levels: Vec<Zoom> = Zoom::all().collect();
        assert_eq!(levels.len(), (MAX_ZOOM - MIN_ZOOM + 2) as usize);
        for (index, level) in levels.iter().enumerate() {
            assert!(!levels[index + 1..].contains(level), "duplicate {level:?}");
        }
        assert!(levels.iter().all(|level| {
            level
                .fixed()
                .is_none_or(|n| (MIN_ZOOM..=MAX_ZOOM).contains(&n))
        }));
    }
}
