//! The GUI's playback setting: one linear Output Gain, persisted as
//! `audio.json`, plus the pure gain-and-clamp applied to the samples on their
//! way to the live audio sink.
//!
//! Gain is an output preference, not monitor state: it scales playback even
//! while the APU Monitor is closed, and never touches the trace tap, the
//! mixed ring or the graphs, which stay at the ROM's raw levels.

use std::path::PathBuf;

use serde::{Deserialize, Serialize};

use crate::config::{self, Store, Versioned};

/// Schema version written by this build.
pub(crate) const AUDIO_CONFIG_VERSION: u32 = 1;

/// File name under the app config dir, beside `input.json`.
const AUDIO_CONFIG_FILE: &str = "audio.json";

/// Unity gain: playback is unchanged until the slider is touched.
pub(crate) const DEFAULT_GAIN: f32 = 1.0;

/// Slider bounds; a persisted gain outside them is clamped on load.
pub(crate) const MIN_GAIN: f32 = 0.0;
pub(crate) const MAX_GAIN: f32 = 4.0;

fn default_gain() -> f32 {
    DEFAULT_GAIN
}

/// The versioned audio setting as persisted. `store` is where mutations
/// write; it is not part of the file.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub(crate) struct AudioConfig {
    pub(crate) version: u32,
    #[serde(default = "default_gain")]
    pub(crate) gain: f32,
    #[serde(skip)]
    store: Store,
}

impl Default for AudioConfig {
    fn default() -> Self {
        Self {
            version: AUDIO_CONFIG_VERSION,
            gain: DEFAULT_GAIN,
            store: Store::default(),
        }
    }
}

impl AudioConfig {
    /// Load `audio.json` from the app config dir, falling back to defaults.
    pub(crate) fn load() -> Self {
        Self::load_from(config::config_dir().map(|dir| dir.join(AUDIO_CONFIG_FILE)))
    }

    /// The test seam behind [`Self::load`].
    ///
    /// A missing, unreadable, corrupt or unsupported-version file yields
    /// defaults with a logged warning. The store is kept so the next change
    /// repairs the file.
    fn load_from(store: Option<PathBuf>) -> Self {
        let store = Store::at(store);
        let Some(body) = store.read("audio config") else {
            return Self {
                store,
                ..Self::default()
            };
        };
        Self::from_json(&body, store)
    }

    /// Parse a persisted config, degrading to defaults on any failure.
    fn from_json(body: &str, store: Store) -> Self {
        match store.parse_versioned::<Self>(body, "audio config", AUDIO_CONFIG_VERSION) {
            Versioned::Current(mut config) => {
                config.store = store;
                config.sanitize();
                config
            }
            Versioned::Older | Versioned::Unusable => Self {
                store,
                ..Self::default()
            },
        }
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
        self.store.write(self, "audio config");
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

    /// A unique store path under the temp dir, cleaned by the caller.
    fn temp_store(tag: &str) -> PathBuf {
        std::env::temp_dir()
            .join(format!("nes_gui_audio_{}_{tag}", std::process::id()))
            .join(AUDIO_CONFIG_FILE)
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
    fn defaults_are_version_one_at_unity_gain() {
        let config = AudioConfig::default();
        assert_eq!(config.version, AUDIO_CONFIG_VERSION);
        assert_eq!(config.gain(), 1.0);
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
        let store = write_store("corrupt", "{ not json");

        assert_eq!(
            AudioConfig::load_from(Some(store.clone())).gain(),
            DEFAULT_GAIN
        );
        cleanup(&store);
    }

    #[test]
    fn an_unsupported_version_yields_defaults() {
        let store = write_store("version", r#"{"version":99,"gain":2.0}"#);

        assert_eq!(
            AudioConfig::load_from(Some(store.clone())).gain(),
            DEFAULT_GAIN
        );
        cleanup(&store);
    }

    #[test]
    fn the_saved_file_is_version_one_with_only_gain() {
        let store = temp_store("schema");
        let mut config = AudioConfig::load_from(Some(store.clone()));
        config.set_gain(2.0);
        config.save();

        let body = std::fs::read_to_string(&store).unwrap();
        let value: serde_json::Value = serde_json::from_str(&body).unwrap();
        let object = value.as_object().unwrap();
        assert_eq!(object.get("version"), Some(&serde_json::json!(1)));
        assert_eq!(object.get("gain"), Some(&serde_json::json!(2.0)));
        assert_eq!(object.len(), 2, "gain is the only persisted setting");
        cleanup(&store);
    }

    #[test]
    fn round_trip_keeps_gain() {
        let store = temp_store("roundtrip");
        let mut config = AudioConfig::load_from(Some(store.clone()));
        config.set_gain(3.0);
        config.save();

        assert_eq!(AudioConfig::load_from(Some(store.clone())).gain(), 3.0);
        cleanup(&store);
    }

    #[test]
    fn persisted_gain_outside_the_range_is_clamped() {
        let store = write_store("clamp_high", r#"{"version":1,"gain":99.0}"#);
        assert_eq!(AudioConfig::load_from(Some(store.clone())).gain(), MAX_GAIN);
        cleanup(&store);

        let store = write_store("clamp_low", r#"{"version":1,"gain":-2.0}"#);
        assert_eq!(AudioConfig::load_from(Some(store.clone())).gain(), MIN_GAIN);
        cleanup(&store);
    }

    #[test]
    fn persisted_infinite_gain_clamps_to_the_slider_bounds() {
        // `1e39` overflows f32 to infinity; a hand-edited file must still be
        // clamped to the bounds rather than silently reset to unity.
        let store = write_store("clamp_inf_high", r#"{"version":1,"gain":1e39}"#);
        assert_eq!(AudioConfig::load_from(Some(store.clone())).gain(), MAX_GAIN);
        cleanup(&store);

        let store = write_store("clamp_inf_low", r#"{"version":1,"gain":-1e39}"#);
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
}
