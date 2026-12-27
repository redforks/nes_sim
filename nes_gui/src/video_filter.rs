//! Video Filter selection for the GUI, persisted as `[video] filter` in the
//! shared `settings.toml`.
//!
//! One named filter at a time (a multi-pass chain filter is still one
//! named filter; see ADR 0058). An unknown saved id falls back
//! to `off` without rewriting the file, so a hand edit survives.

use std::path::PathBuf;

use serde::{Deserialize, Serialize};

use crate::config::{self, CommitOutcome, Store};

/// A named Video Filter: the effect applied over the palette-applied frame.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub(crate) enum VideoFilter {
    /// No filter: the plain frame.
    #[default]
    Off,
    /// Scanlines plus an RGB aperture triad.
    CrtLite,
    /// Scanlines only.
    Scanlines,
    /// Barrel curvature, scanlines, aperture triad and vignette.
    CrtArcade,
    /// LCD pixel grid with an RGB subpixel tint.
    LcdGrid,
    /// Scale2x/EPX: edge-directed 2x pixel-art smoothing.
    Scale2x,
    /// Scale3x: edge-directed 3x pixel-art smoothing.
    Scale3x,
    /// Scale4x: edge-directed 4x smoothing (EPX applied twice).
    Scale4x,
    /// ScaleFX: five-pass edge interpolation (Sp00kyFox), native 3x.
    ScaleFx,
    /// Super Eagle: edge-directed 2x pixel-art smoothing with diagonal
    /// interpolation.
    SuperEagle,
    /// HQ2x: pattern-classified 2x pixel-art smoothing.
    Hq2x,
    /// HQ3x: pattern-classified 3x pixel-art smoothing.
    Hq3x,
    /// HQ4x: pattern-classified 4x pixel-art smoothing.
    Hq4x,
    /// xBR-lv3: edge-directed 2x pixel-art smoothing with corner detection.
    /// Persisted id `xbr` (unchanged); display label is "xBR-lv3".
    Xbr,
    /// Super xBR: Hyllian's multi-pass edge-directed 2x smoothing.
    SuperXbr,
    /// xBR-Hybrid: multi-pass xBR smoothing combined with Reverse-AA.
    XbrHybrid,
    /// 2xSaI: edge-directed 2x pixel-art smoothing with blended edges.
    TwoXSai,
    /// Super 2xSaI: edge-directed 2x pixel-art smoothing with blended
    /// diagonals.
    SuperTwoXSai,
}

impl VideoFilter {
    /// Every filter, in menu order: Off first.
    pub(crate) const ALL: [Self; 18] = [
        Self::Off,
        Self::Scanlines,
        Self::CrtLite,
        Self::CrtArcade,
        Self::LcdGrid,
        Self::Scale2x,
        Self::Scale3x,
        Self::Scale4x,
        Self::ScaleFx,
        Self::Hq2x,
        Self::Hq3x,
        Self::Hq4x,
        Self::Xbr,
        Self::SuperXbr,
        Self::XbrHybrid,
        Self::TwoXSai,
        Self::SuperTwoXSai,
        Self::SuperEagle,
    ];

    /// The stable kebab-case id persisted in `[video] filter`.
    pub(crate) fn id(self) -> &'static str {
        match self {
            Self::Off => "off",
            Self::CrtLite => "crt-lite",
            Self::Scanlines => "scanlines",
            Self::CrtArcade => "crt-arcade",
            Self::LcdGrid => "lcd-grid",
            Self::Scale2x => "scale2x",
            Self::Scale3x => "scale3x",
            Self::Scale4x => "scale4x",
            Self::ScaleFx => "scalefx",
            Self::SuperEagle => "super-eagle",
            Self::Hq2x => "hq2x",
            Self::Hq3x => "hq3x",
            Self::Hq4x => "hq4x",
            Self::Xbr => "xbr",
            Self::SuperXbr => "super-xbr",
            Self::XbrHybrid => "xbr-hybrid",
            Self::TwoXSai => "2xsai",
            Self::SuperTwoXSai => "super-2xsai",
        }
    }

    /// The translation key for this filter's menu label.
    pub(crate) fn label_key(self) -> &'static str {
        match self {
            Self::Off => "menu.config.video_filter.off",
            Self::CrtLite => "menu.config.video_filter.crt-lite",
            Self::Scanlines => "menu.config.video_filter.scanlines",
            Self::CrtArcade => "menu.config.video_filter.crt-arcade",
            Self::LcdGrid => "menu.config.video_filter.lcd-grid",
            Self::Scale2x => "menu.config.video_filter.scale2x",
            Self::Scale3x => "menu.config.video_filter.scale3x",
            Self::Scale4x => "menu.config.video_filter.scale4x",
            Self::ScaleFx => "menu.config.video_filter.scalefx",
            Self::SuperEagle => "menu.config.video_filter.super-eagle",
            Self::Hq2x => "menu.config.video_filter.hq2x",
            Self::Hq3x => "menu.config.video_filter.hq3x",
            Self::Hq4x => "menu.config.video_filter.hq4x",
            Self::Xbr => "menu.config.video_filter.xbr",
            Self::SuperXbr => "menu.config.video_filter.super-xbr",
            Self::XbrHybrid => "menu.config.video_filter.xbr-hybrid",
            Self::TwoXSai => "menu.config.video_filter.2xsai",
            Self::SuperTwoXSai => "menu.config.video_filter.super-2xsai",
        }
    }

    /// Parse a saved id. An unknown id is `off`, with one debug log: the saved
    /// text is not rewritten.
    fn from_id(id: &str) -> Self {
        match id {
            "off" => Self::Off,
            "crt-lite" => Self::CrtLite,
            "scanlines" => Self::Scanlines,
            "crt-arcade" => Self::CrtArcade,
            "lcd-grid" => Self::LcdGrid,
            "scale2x" => Self::Scale2x,
            "scale3x" => Self::Scale3x,
            "scale4x" => Self::Scale4x,
            "scalefx" => Self::ScaleFx,
            "super-eagle" => Self::SuperEagle,
            "hq2x" => Self::Hq2x,
            "hq3x" => Self::Hq3x,
            "hq4x" => Self::Hq4x,
            "xbr" => Self::Xbr,
            "super-xbr" => Self::SuperXbr,
            "xbr-hybrid" => Self::XbrHybrid,
            "2xsai" => Self::TwoXSai,
            "super-2xsai" => Self::SuperTwoXSai,
            other => {
                log::debug!("unknown [video] filter {other:?}; using off");
                Self::Off
            }
        }
    }

    /// Declared native scale N: the Nx virtual grid (or chain output) a
    /// filter is full-strength at. Upscalers declare 2, 3 or 4; screen
    /// effects and `off` declare 1 (no Nx grid, so they never use the Nx
    /// fade formula).
    ///
    /// Test-only: production entry points hardcode the same N in WGSL
    /// (`virtual_grid_n(uv, N)` for single-pass filters and the
    /// `2.0`/`3.0` final-stage fades for chain filters), so no production
    /// code calls this. The golden/fade tests render at `max(3, N)` /
    /// the declared N, pinning the declaration to the hardcoded values.
    #[cfg(test)]
    pub(crate) fn native_scale(self) -> u32 {
        match self {
            Self::Scale2x
            | Self::Hq2x
            | Self::Xbr
            | Self::SuperXbr
            | Self::XbrHybrid
            | Self::TwoXSai
            | Self::SuperTwoXSai
            | Self::SuperEagle => 2,
            Self::Scale3x | Self::Hq3x | Self::ScaleFx => 3,
            Self::Scale4x | Self::Hq4x => 4,
            Self::Off | Self::CrtLite | Self::Scanlines | Self::CrtArcade | Self::LcdGrid => 1,
        }
    }
}

/// The persisted Filter Selection. `store` is where mutations write; it is
/// not part of the value.
#[derive(Debug, Clone, Default)]
pub(crate) struct VideoFilterConfig {
    filter: VideoFilter,
    store: Store,
}

impl VideoFilterConfig {
    /// Load `[video] filter` from the shared settings file, falling back to
    /// `off`.
    pub(crate) fn load() -> Self {
        Self::load_from(config::settings_path())
    }

    /// The test seam behind [`Self::load`].
    ///
    /// A missing file, section or value means `off`. An unknown id is no saved
    /// choice; a malformed section logs the shared Store warning. The store is
    /// kept so the next change writes the file.
    pub(crate) fn load_from(store: Option<PathBuf>) -> Self {
        let store = Store::at(store);
        let filter = store
            .read_section::<PersistedVideo>(&["video"], "video config")
            .and_then(|persisted| persisted.filter)
            .map(|id| VideoFilter::from_id(&id))
            .unwrap_or_default();
        Self { filter, store }
    }

    /// The current selection.
    pub(crate) fn filter(&self) -> VideoFilter {
        self.filter
    }

    /// Commit a filter: apply it in memory and persist it as one
    /// action, reporting the outcome. Re-choosing the current filter
    /// is `Unchanged` and writes nothing.
    pub(crate) fn set(&mut self, filter: VideoFilter) -> CommitOutcome {
        if filter == self.filter {
            return CommitOutcome::Unchanged;
        }
        self.filter = filter;
        let persisted = PersistedVideo {
            filter: Some(filter.id().to_owned()),
        };
        self.store
            .commit_section(&["video"], &persisted, "video config")
    }
}

/// Two configs are equal when their settings are: the store path is where
/// they live, not what they mean.
impl PartialEq for VideoFilterConfig {
    fn eq(&self, other: &Self) -> bool {
        self.filter == other.filter
    }
}

impl Eq for VideoFilterConfig {}

/// The `[video]` document. The field is optional so a hand-edited file can
/// leave it out and keep the default.
#[derive(Debug, Default, Serialize, Deserialize)]
struct PersistedVideo {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    filter: Option<String>,
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::config::test_support::{cleanup, temp_store, write_store};

    #[test]
    fn a_missing_section_means_off() {
        let store = temp_store("filter_missing");
        assert_eq!(
            VideoFilterConfig::load_from(Some(store.clone())).filter(),
            VideoFilter::Off
        );
        // Nothing was written, so there is no store directory to clean.
        let _ = std::fs::remove_dir_all(store.parent().unwrap());
    }

    #[test]
    fn every_chosen_filter_round_trips() {
        for filter in VideoFilter::ALL {
            let store = temp_store(&format!("filter_round_trip_{}", filter.id()));
            let mut config = VideoFilterConfig::load_from(Some(store.clone()));
            // Move away from the loaded default first: re-choosing it is
            // `Unchanged` and writes nothing, so the file would not exist.
            if filter == VideoFilter::Off {
                config.set(VideoFilter::Scanlines);
            }
            config.set(filter);

            let body = std::fs::read_to_string(&store).unwrap();
            assert!(body.contains("[video]"), "{body}");
            assert!(
                body.contains(&format!("filter = \"{}\"", filter.id())),
                "{body}"
            );
            assert_eq!(
                VideoFilterConfig::load_from(Some(store.clone())).filter(),
                filter,
                "{} did not survive save/load",
                filter.id()
            );
            cleanup(&store);
        }
    }

    #[test]
    fn off_round_trips_as_a_word() {
        let store = temp_store("filter_off");
        let mut config = VideoFilterConfig::load_from(Some(store.clone()));
        // Move away from the loaded default first: re-choosing it is
        // `Unchanged` and writes nothing, so the file would not exist.
        config.set(VideoFilter::Scanlines);
        config.set(VideoFilter::Off);

        let body = std::fs::read_to_string(&store).unwrap();
        assert!(body.contains("filter = \"off\""), "{body}");
        assert_eq!(
            VideoFilterConfig::load_from(Some(store.clone())).filter(),
            VideoFilter::Off
        );
        cleanup(&store);
    }

    #[test]
    fn an_unknown_saved_id_means_off_and_is_kept_on_disk() {
        let store = write_store("filter_unknown", "[video]\nfilter = \"sharpen\"\n");
        assert_eq!(
            VideoFilterConfig::load_from(Some(store.clone())).filter(),
            VideoFilter::Off
        );
        let body = std::fs::read_to_string(&store).unwrap();
        assert!(body.contains("filter = \"sharpen\""), "{body}");
        cleanup(&store);
    }

    #[test]
    fn a_malformed_saved_value_means_off() {
        let store = write_store("filter_malformed", "[video]\nfilter = 42\n");
        assert_eq!(
            VideoFilterConfig::load_from(Some(store.clone())).filter(),
            VideoFilter::Off
        );
        cleanup(&store);
    }

    #[test]
    fn saving_keeps_the_other_video_settings() {
        let store = write_store("filter_keeps_zoom", "[video]\nzoom = 5\n");
        let mut config = VideoFilterConfig::load_from(Some(store.clone()));
        config.set(VideoFilter::CrtLite);

        let body = std::fs::read_to_string(&store).unwrap();
        assert!(body.contains("zoom = 5"), "{body}");
        assert!(body.contains("filter = \"crt-lite\""), "{body}");
        cleanup(&store);
    }

    #[test]
    fn catalog_order_is_the_menu_order() {
        let ids: Vec<&str> = VideoFilter::ALL.iter().map(|filter| filter.id()).collect();
        assert_eq!(
            ids,
            [
                "off",
                "scanlines",
                "crt-lite",
                "crt-arcade",
                "lcd-grid",
                "scale2x",
                "scale3x",
                "scale4x",
                "scalefx",
                "hq2x",
                "hq3x",
                "hq4x",
                "xbr",
                "super-xbr",
                "xbr-hybrid",
                "2xsai",
                "super-2xsai",
                "super-eagle",
            ]
        );
    }

    #[test]
    fn upscalers_declare_their_native_scale() {
        // Native scale N: the grid/fade scale at which the filter is full.
        // Non-upscalers declare 1 (no Nx grid); the golden scale is max(3, N).
        assert_eq!(VideoFilter::Scale2x.native_scale(), 2);
        assert_eq!(VideoFilter::Scale3x.native_scale(), 3);
        assert_eq!(VideoFilter::Scale4x.native_scale(), 4);
        assert_eq!(VideoFilter::Hq3x.native_scale(), 3);
        assert_eq!(VideoFilter::Hq4x.native_scale(), 4);
        assert_eq!(VideoFilter::ScaleFx.native_scale(), 3);
        assert_eq!(VideoFilter::SuperXbr.native_scale(), 2);
        assert_eq!(VideoFilter::XbrHybrid.native_scale(), 2);
        assert_eq!(VideoFilter::SuperTwoXSai.native_scale(), 2);
        assert_eq!(VideoFilter::Off.native_scale(), 1);
        assert_eq!(VideoFilter::Scanlines.native_scale(), 1);
    }

    #[test]
    fn every_filter_id_is_unique_and_parses_back() {
        for (index, filter) in VideoFilter::ALL.iter().enumerate() {
            assert_eq!(VideoFilter::from_id(filter.id()), *filter);
            assert!(
                !VideoFilter::ALL[index + 1..]
                    .iter()
                    .any(|other| other.id() == filter.id()),
                "duplicate id {}",
                filter.id()
            );
        }
    }
}
