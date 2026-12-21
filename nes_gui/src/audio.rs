//! The GUI's playback setting: one linear Output Gain, persisted as
//! `[audio] gain` in the shared `settings.toml`, plus the pure gain-and-clamp
//! applied to the samples on their way to the live audio sink.
//!
//! Gain is an output preference, not monitor state: it scales playback even
//! while the APU Monitor is closed, and never touches the trace tap, the
//! mixed ring or the graphs, which stay at the ROM's raw levels.

use std::path::PathBuf;

use serde::{Deserialize, Serialize};

use crate::config::{self, Store};

/// Unity gain: playback is unchanged until the slider is touched.
pub(crate) const DEFAULT_GAIN: f32 = 1.0;

/// Slider bounds; a persisted gain outside them is clamped on load.
pub(crate) const MIN_GAIN: f32 = 0.0;
pub(crate) const MAX_GAIN: f32 = 4.0;

fn default_gain() -> f32 {
    DEFAULT_GAIN
}

/// The audio setting as persisted in `[audio]`. `store` is where mutations
/// write; it is not part of the file.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub(crate) struct AudioConfig {
    #[serde(default = "default_gain")]
    pub(crate) gain: f32,
    #[serde(skip)]
    store: Store,
}

impl Default for AudioConfig {
    fn default() -> Self {
        Self {
            gain: DEFAULT_GAIN,
            store: Store::default(),
        }
    }
}

impl AudioConfig {
    /// Load `[audio]` from the shared settings file, falling back to defaults.
    pub(crate) fn load() -> Self {
        Self::load_from(config::settings_path())
    }

    /// The test seam behind [`Self::load`].
    ///
    /// A missing file, section or key means the default; a stored gain outside
    /// the slider range is clamped. The store is kept so the next change writes
    /// the file.
    pub(crate) fn load_from(store: Option<PathBuf>) -> Self {
        let store = Store::at(store);
        let mut config = store
            .read_section::<Self>(&["audio"], "audio config")
            .unwrap_or_default();
        config.store = store;
        config.sanitize();
        config
    }

    /// The playback multiplier currently in effect.
    pub(crate) fn gain(&self) -> f32 {
        self.gain
    }

    /// Change the in-memory gain (clamped) without touching the file, so a
    /// slider drag applies immediately but persists only when it ends.
    pub(crate) fn set_gain(&mut self, gain: f32) {
        self.gain = clamp_gain(gain);
    }

    /// Write the current gain back. Failures are logged, not surfaced: the
    /// in-memory value still applies for this session.
    pub(crate) fn save(&self) {
        self.store.update_section(&["audio"], self, "audio config");
    }

    /// Repair a value the UI cannot honour: outside the slider range or
    /// non-finite.
    fn sanitize(&mut self) {
        self.gain = clamp_gain(self.gain);
    }
}

/// Clamp to the slider range and repair a non-finite value.
///
/// Infinities are outside the range like any other value, so they clamp to
/// the nearest bound; only `NaN`, which has no bound to clamp to, falls back
/// to unity.
pub(crate) fn clamp_gain(gain: f32) -> f32 {
    if gain.is_nan() {
        DEFAULT_GAIN
    } else {
        gain.clamp(MIN_GAIN, MAX_GAIN)
    }
}

/// One playback sample after gain: the linear multiplier, clamped to the
/// mixer's `-1.0..=1.0` range so a boost never sends an over-range value to
/// the audio device. Zero gain produces silence.
pub(crate) fn apply_gain(sample: f32, gain: f32) -> f32 {
    (sample * gain).clamp(-1.0, 1.0)
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::path::Path;

    /// A unique settings path under the temp dir, cleaned by the caller.
    fn temp_store(tag: &str) -> PathBuf {
        std::env::temp_dir()
            .join(format!("nes_gui_audio_{}_{tag}", std::process::id()))
            .join("settings.toml")
    }

    fn write_store(tag: &str, body: &str) -> PathBuf {
        let store = temp_store(tag);
        std::fs::create_dir_all(store.parent().unwrap()).unwrap();
        std::fs::write(&store, body).unwrap();
        store
    }

    fn cleanup(store: &Path) {
        std::fs::remove_dir_all(store.parent().unwrap()).unwrap();
    }

    #[test]
    fn unity_gain_leaves_samples_unchanged() {
        assert_eq!(apply_gain(0.5, 1.0), 0.5);
        assert_eq!(apply_gain(-0.25, 1.0), -0.25);
    }

    #[test]
    fn boost_scales_samples() {
        assert_eq!(apply_gain(0.25, 2.0), 0.5);
        assert_eq!(apply_gain(-0.1, 4.0), -0.4);
    }

    #[test]
    fn positive_boost_clamps_at_the_top() {
        assert_eq!(apply_gain(0.6, 4.0), 1.0);
    }

    #[test]
    fn negative_boost_clamps_at_the_bottom() {
        assert_eq!(apply_gain(-0.6, 4.0), -1.0);
    }

    #[test]
    fn zero_gain_is_silence() {
        assert_eq!(apply_gain(0.8, 0.0), 0.0);
        assert_eq!(apply_gain(-0.8, 0.0), 0.0);
    }

    #[test]
    fn defaults_are_unity_gain() {
        assert_eq!(AudioConfig::default().gain(), DEFAULT_GAIN);
    }

    #[test]
    fn a_missing_file_yields_defaults_and_keeps_the_store() {
        let store = temp_store("missing");

        let mut config = AudioConfig::load_from(Some(store.clone()));
        assert_eq!(config.gain(), DEFAULT_GAIN);

        // The next change repairs the file, which only works if the store
        // survived the failed load.
        config.set_gain(2.5);
        config.save();
        assert_eq!(AudioConfig::load_from(Some(store.clone())).gain(), 2.5);
        cleanup(&store);
    }

    #[test]
    fn an_unreadable_file_yields_defaults() {
        // A directory at the store path cannot be read as a file, which is a
        // portable stand-in for any unreadable path.
        let store = temp_store("unreadable");
        std::fs::create_dir_all(&store).unwrap();

        assert_eq!(
            AudioConfig::load_from(Some(store.clone())).gain(),
            DEFAULT_GAIN
        );
        std::fs::remove_dir_all(&store).unwrap();
    }

    #[test]
    fn a_corrupt_file_yields_defaults() {
        let store = write_store("corrupt", "[audio\ngain = 1.0\n");

        assert_eq!(
            AudioConfig::load_from(Some(store.clone())).gain(),
            DEFAULT_GAIN
        );
        cleanup(&store);
    }

    #[test]
    fn the_saved_document_has_gain_and_no_version() {
        let store = temp_store("schema");
        let mut config = AudioConfig::load_from(Some(store.clone()));
        config.set_gain(2.0);
        config.save();

        let body = std::fs::read_to_string(&store).unwrap();
        assert!(body.contains("[audio]"), "{body}");
        assert!(body.contains("gain = 2.0"), "{body}");
        assert!(
            !body.contains("version"),
            "settings.toml carries no version field: {body}"
        );
        cleanup(&store);
    }

    #[test]
    fn round_trip_keeps_gain() {
        let store = temp_store("roundtrip");
        let mut config = AudioConfig::load_from(Some(store.clone()));
        config.set_gain(3.0);
        config.save();

        let body = std::fs::read_to_string(&store).unwrap();
        assert!(body.contains("[audio]"), "saved as TOML: {body}");
        assert_eq!(AudioConfig::load_from(Some(store.clone())).gain(), 3.0);
        cleanup(&store);
    }

    #[test]
    fn persisted_gain_outside_the_range_is_clamped() {
        let store = write_store("clamp_high", "[audio]\ngain = 99.0\n");
        assert_eq!(AudioConfig::load_from(Some(store.clone())).gain(), MAX_GAIN);
        cleanup(&store);

        let store = write_store("clamp_low", "[audio]\ngain = -2.0\n");
        assert_eq!(AudioConfig::load_from(Some(store.clone())).gain(), MIN_GAIN);
        cleanup(&store);
    }

    #[test]
    fn persisted_infinite_gain_clamps_to_the_slider_bounds() {
        // `1e39` overflows f32 to infinity; a hand-edited file must still be
        // clamped to the bounds rather than silently reset to unity.
        let store = write_store("clamp_inf_high", "[audio]\ngain = 1e39\n");
        assert_eq!(AudioConfig::load_from(Some(store.clone())).gain(), MAX_GAIN);
        cleanup(&store);

        let store = write_store("clamp_inf_low", "[audio]\ngain = -1e39\n");
        assert_eq!(AudioConfig::load_from(Some(store.clone())).gain(), MIN_GAIN);
        cleanup(&store);
    }

    #[test]
    fn set_gain_clamps_and_repairs_non_finite_values() {
        let mut config = AudioConfig::default();
        config.set_gain(9.0);
        assert_eq!(config.gain(), MAX_GAIN);
        config.set_gain(f32::NAN);
        assert_eq!(config.gain(), DEFAULT_GAIN);
    }

    #[test]
    fn audio_json_is_not_read() {
        let store = temp_store("legacy");
        std::fs::create_dir_all(store.parent().unwrap()).unwrap();
        std::fs::write(
            store.parent().unwrap().join("audio.json"),
            r#"{"version":1,"gain":3.0}"#,
        )
        .unwrap();

        assert_eq!(
            AudioConfig::load_from(Some(store.clone())).gain(),
            DEFAULT_GAIN
        );
        cleanup(&store);
    }

    #[test]
    fn a_save_keeps_comments_unknown_keys_and_other_sections() {
        let store = write_store(
            "preserve",
            "# my settings\n\n[font]\nsize = 12.0 # big\n\n[audio]\ngain = 0.5 # chosen\nfuture = \"keep\" # newer build\n\n[language]\ntag = \"en\"\n",
        );
        let mut config = AudioConfig::load_from(Some(store.clone()));

        config.set_gain(2.0);
        config.save();

        let body = std::fs::read_to_string(&store).unwrap();
        for kept in [
            "# my settings",
            "size = 12.0 # big",
            "[language]",
            "tag = \"en\"",
            "gain = 2.0 # chosen",
            "future = \"keep\" # newer build",
        ] {
            assert!(body.contains(kept), "{kept:?} lost from:\n{body}");
        }
        cleanup(&store);
    }

    #[test]
    fn another_section_write_does_not_disturb_audio() {
        #[derive(serde::Serialize)]
        struct Other<'a> {
            tag: &'a str,
        }

        let store = temp_store("isolation");
        let mut config = AudioConfig::load_from(Some(store.clone()));
        config.set_gain(2.5);
        config.save();

        Store::at(Some(store.clone())).update_section(
            &["language"],
            &Other { tag: "zh-CN" },
            "language config",
        );

        assert_eq!(AudioConfig::load_from(Some(store.clone())).gain(), 2.5);
        let body = std::fs::read_to_string(&store).unwrap();
        assert!(body.contains("[language]"), "{body}");
        assert!(body.contains("tag = \"zh-CN\""), "{body}");
        cleanup(&store);
    }

    #[test]
    fn a_nan_gain_falls_back_to_unity() {
        let store = write_store("nan", "[audio]\ngain = nan\n");

        assert_eq!(
            AudioConfig::load_from(Some(store.clone())).gain(),
            DEFAULT_GAIN
        );
        cleanup(&store);
    }

    #[test]
    fn a_refused_save_still_applies_in_memory() {
        let broken = "# keep my notes\n[audio\ngain = 1.0\n";
        let store = write_store("refused", broken);
        let mut config = AudioConfig::load_from(Some(store.clone()));

        config.set_gain(2.0);
        config.save();

        assert_eq!(config.gain(), 2.0);
        assert_eq!(
            std::fs::read_to_string(&store).unwrap(),
            broken,
            "an unparseable file is never overwritten"
        );
        assert_eq!(
            AudioConfig::load_from(Some(store.clone())).gain(),
            DEFAULT_GAIN
        );
        cleanup(&store);
    }
}
