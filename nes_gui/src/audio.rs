//! The GUI's playback settings: one linear Output Gain, the optional Stereo
//! Widener and the optional Stereo APU Mix, persisted as `[audio] gain`,
//! `[audio.stereo_widener]` and `[audio.stereo_mix]` in the shared
//! `settings.toml`, plus the pure gain-and-clamp applied to the samples on
//! their way to the live audio sink.
//!
//! All three are output preferences, not monitor state: they shape playback
//! even while the APU Monitor is closed, and never touch the trace tap, the
//! mixed ring or the graphs, which stay at the ROM's raw levels. The Stereo
//! Widener and the Stereo APU Mix are not two toggles: they are the
//! alternatives of the one [`StereoStrategy`] choice this module owns,
//! derived into the two persisted tables only at the commit boundary.

use std::path::PathBuf;

use serde::{Deserialize, Serialize};

use crate::config::{self, CommitOutcome, Store};
use nes_audio::{DEFAULT_STEREO_WIDTH, clamp_stereo_width};

/// Unity gain: playback is unchanged until the slider is touched.
pub(crate) const DEFAULT_GAIN: f32 = 1.0;

/// Slider bounds; a persisted gain outside them is clamped on load.
pub(crate) const MIN_GAIN: f32 = 0.0;
pub(crate) const MAX_GAIN: f32 = 4.0;

/// The APU Sample Rates the GUI offers, in Hz. The list is closed: a
/// persisted value outside it is treated as corrupt and falls back to the
/// default.
pub(crate) const OFFERED_SAMPLE_RATES: [u32; 6] = [11_025, 22_050, 32_000, 44_100, 48_000, 96_000];

/// The GUI's default APU Sample Rate, and the fallback for a missing or
/// unrecognised persisted value.
pub(crate) const DEFAULT_SAMPLE_RATE: u32 = 48_000;

fn default_gain() -> f32 {
    DEFAULT_GAIN
}

fn default_sample_rate() -> u32 {
    DEFAULT_SAMPLE_RATE
}

/// Repair a rate the GUI cannot offer: anything outside the closed list is
/// corrupt, not a value to round.
pub(crate) fn sanitize_sample_rate(rate: u32) -> u32 {
    if OFFERED_SAMPLE_RATES.contains(&rate) {
        rate
    } else {
        DEFAULT_SAMPLE_RATE
    }
}

fn default_width() -> f32 {
    DEFAULT_STEREO_WIDTH
}

/// The `[audio.stereo_widener]` table: whether the effect is on, and how far
/// the high-passed side signal is spread.
#[derive(Debug, Clone, Copy, PartialEq, Serialize, Deserialize)]
pub(crate) struct StereoWidenerConfig {
    #[serde(default)]
    pub(crate) enabled: bool,
    #[serde(default = "default_width")]
    pub(crate) width: f32,
}

impl Default for StereoWidenerConfig {
    fn default() -> Self {
        Self {
            enabled: false,
            width: DEFAULT_STEREO_WIDTH,
        }
    }
}

/// The `[audio.stereo_mix]` table: whether the core's per-channel Stereo APU
/// Mix feeds the live sink. Off by default and independent of gain and the
/// Stereo Widener, so a malformed table falls back alone.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Serialize, Deserialize)]
pub(crate) struct StereoMixConfig {
    #[serde(default)]
    pub(crate) enabled: bool,
}

/// The `[audio]` table as this module writes it. Reading it ignores the
/// nested `stereo_widener` table, which is loaded separately so a malformed
/// one cannot reset gain.
#[derive(Debug, Serialize, Deserialize)]
struct GainSection {
    #[serde(default = "default_gain")]
    gain: f32,
}

impl Default for GainSection {
    fn default() -> Self {
        Self { gain: DEFAULT_GAIN }
    }
}

/// The `[audio] sample_rate` key, read and written on its own so a malformed
/// rate cannot reset gain (and vice versa).
#[derive(Debug, Serialize, Deserialize)]
struct SampleRateSection {
    #[serde(default = "default_sample_rate")]
    sample_rate: u32,
}

impl Default for SampleRateSection {
    fn default() -> Self {
        Self {
            sample_rate: DEFAULT_SAMPLE_RATE,
        }
    }
}

/// Which live-audio shape the current settings need. The mutual exclusion
/// between the Stereo Widener and the Stereo APU Mix means at most one of the
/// two effects is on at a time (ADR 0048).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum PlaybackMode {
    /// Plain mono into a mono-preferring device config.
    Mono,
    /// The Stereo Widener: mono input, two-channel device config.
    Widener,
    /// The Stereo APU Mix: interleaved stereo input, widener bypassed.
    StereoMix,
}

/// Which single stereo strategy the audio output uses. There is no
/// combination: plain Mono, the Stereo Widener, or the Stereo APU Mix.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub(crate) enum StereoEffect {
    #[default]
    Mono,
    /// The Stereo Widener (see [`PlaybackMode::Widener`]).
    Widener,
    /// The Stereo APU Mix (see [`PlaybackMode::StereoMix`]).
    StereoMix,
}

/// The one stereo choice plus the Stereo Width remembered for the Stereo
/// Widener. Holding the choice as a single value is what makes the mutual
/// exclusion structural: a snapshot taken before a stream reopen restores
/// whole, the two persisted tables are derived from it in one write, and
/// no caller can save one effect while leaving the other enabled on disk.
#[derive(Debug, Clone, Copy, PartialEq)]
pub(crate) struct StereoStrategy {
    effect: StereoEffect,
    /// The configured Stereo Width, kept (and persisted in the widener
    /// table) while another strategy is in effect, so switching back
    /// restores it. Always within the widener's range.
    width: f32,
}

impl StereoStrategy {
    /// Resolve the two persisted tables into the one choice. A hand-edited
    /// file may enable both effects; the Stereo APU Mix wins (ADR 0048)
    /// and the widener's width is still remembered. The tables were read
    /// independently, so a malformed one has already fallen back alone and
    /// contributes only its default.
    fn from_tables(widener: StereoWidenerConfig, mix: StereoMixConfig) -> Self {
        let effect = if mix.enabled {
            StereoEffect::StereoMix
        } else if widener.enabled {
            StereoEffect::Widener
        } else {
            StereoEffect::Mono
        };
        Self {
            effect,
            width: clamp_stereo_width(widener.width),
        }
    }

    /// The two persisted tables this choice derives: exactly the chosen
    /// effect enabled, and the widener table always carrying the width.
    fn tables(self) -> (StereoWidenerConfig, StereoMixConfig) {
        (
            StereoWidenerConfig {
                enabled: self.effect == StereoEffect::Widener,
                width: self.width,
            },
            StereoMixConfig {
                enabled: self.effect == StereoEffect::StereoMix,
            },
        )
    }

    /// Which stereo effect (if any) is in effect.
    pub(crate) fn effect(self) -> StereoEffect {
        self.effect
    }

    /// The configured Stereo Width, independent of the effect in effect.
    pub(crate) fn width(self) -> f32 {
        self.width
    }

    /// The live-audio shape this strategy needs.
    pub(crate) fn playback_mode(self) -> PlaybackMode {
        match self.effect {
            StereoEffect::Mono => PlaybackMode::Mono,
            StereoEffect::Widener => PlaybackMode::Widener,
            StereoEffect::StereoMix => PlaybackMode::StereoMix,
        }
    }

    /// The width the sink should apply: the configured width only while
    /// the Stereo Widener is the strategy, otherwise zero (no widening;
    /// a zero widener width duplicates mono bit-identically).
    pub(crate) fn effective_width(self) -> f32 {
        if self.effect == StereoEffect::Widener {
            self.width
        } else {
            0.0
        }
    }
}

impl Default for StereoStrategy {
    fn default() -> Self {
        Self {
            effect: StereoEffect::Mono,
            width: DEFAULT_STEREO_WIDTH,
        }
    }
}

/// The audio settings in memory. `store` is where mutations write; it is not
/// part of the file.
#[derive(Debug, Clone, PartialEq)]
pub(crate) struct AudioConfig {
    gain: f32,
    /// The gain last settled by a commit (persisted, or applied-only for
    /// this session); a cancelled preview returns the slider to it.
    committed_gain: f32,
    /// A gain previewed by a slider drag but not yet committed.
    staged_gain: Option<f32>,
    /// The APU Sample Rate the mixer and the sink's preferred Device Sample
    /// Rate follow, persisted as `[audio] sample_rate`.
    sample_rate: u32,
    /// The sample rate last settled by a commit, for `Unchanged` checks.
    committed_sample_rate: u32,
    /// The one stereo strategy in effect.
    strategy: StereoStrategy,
    /// The strategy last settled by a commit (persisted, or applied-only
    /// for this session); a cancelled width preview returns to its width,
    /// and re-choosing it is `Unchanged`.
    committed_strategy: StereoStrategy,
    /// A width previewed by a slider drag but not yet committed.
    staged_stereo_width: Option<f32>,
    store: Store,
}

impl Default for AudioConfig {
    fn default() -> Self {
        Self {
            gain: DEFAULT_GAIN,
            committed_gain: DEFAULT_GAIN,
            staged_gain: None,
            sample_rate: DEFAULT_SAMPLE_RATE,
            committed_sample_rate: DEFAULT_SAMPLE_RATE,
            strategy: StereoStrategy::default(),
            committed_strategy: StereoStrategy::default(),
            staged_stereo_width: None,
            store: Store::default(),
        }
    }
}

impl AudioConfig {
    /// Load `[audio]`, `[audio.stereo_widener]` and `[audio.stereo_mix]`
    /// from the shared settings file, falling back to defaults independently.
    pub(crate) fn load() -> Self {
        Self::load_from(config::settings_path())
    }

    /// The test seam behind [`Self::load`].
    ///
    /// A missing file, section or key means the default; a stored value
    /// outside the slider range is clamped. Each table is read on its own, so
    /// a malformed `stereo_widener` or `stereo_mix` costs only that section,
    /// not gain. The store is kept so the next change writes the file.
    pub(crate) fn load_from(store: Option<PathBuf>) -> Self {
        let store = Store::at(store);
        let gain = store
            .read_section::<GainSection>(&["audio"], "audio config")
            .unwrap_or_default()
            .gain;
        let sample_rate = store
            .read_section::<SampleRateSection>(&["audio"], "audio config")
            .unwrap_or_default()
            .sample_rate;
        let stereo_widener = store
            .read_section::<StereoWidenerConfig>(&["audio", "stereo_widener"], "stereo widener")
            .unwrap_or_default();
        let stereo_mix = store
            .read_section::<StereoMixConfig>(&["audio", "stereo_mix"], "stereo mix")
            .unwrap_or_default();
        // The two tables resolve into the one strategy (the Stereo APU
        // Mix wins a hand-edited both-enabled file); startup load is not
        // a commit, so the file is left untouched until a real change.
        let strategy = StereoStrategy::from_tables(stereo_widener, stereo_mix);
        let mut config = Self {
            gain,
            committed_gain: gain,
            staged_gain: None,
            sample_rate,
            committed_sample_rate: sample_rate,
            strategy,
            committed_strategy: strategy,
            staged_stereo_width: None,
            store,
        };
        config.sanitize();
        // The settled baselines are the sanitized loaded values.
        config.committed_gain = config.gain;
        config.committed_sample_rate = config.sample_rate;
        config.committed_strategy = config.strategy;
        config
    }

    /// The playback multiplier currently in effect.
    pub(crate) fn gain(&self) -> f32 {
        self.gain
    }

    /// Preview a gain (clamped) without touching the file, so a slider
    /// drag applies immediately but persists only when it settles via
    /// [`Self::commit_gain`]; [`Self::cancel_gain_preview`] restores the
    /// settled gain. Staging is owned here, not by the window.
    pub(crate) fn preview_gain(&mut self, gain: f32) {
        self.gain = clamp_gain(gain);
        self.staged_gain = Some(self.gain);
    }

    /// Commit the staged gain as one action: persist the latest preview
    /// once and report the outcome. Nothing staged, or a preview back at
    /// the settled gain, is `Unchanged` and writes nothing.
    pub(crate) fn commit_gain(&mut self) -> CommitOutcome {
        let Some(target) = self.staged_gain.take() else {
            return CommitOutcome::Unchanged;
        };
        self.gain = target;
        if target == self.committed_gain {
            return CommitOutcome::Unchanged;
        }
        let outcome =
            self.store
                .commit_section(&["audio"], &GainSection { gain: target }, "audio config");
        // The settled gain is the committed one even when only applied:
        // it stays in effect for the session, and a cancelled later
        // preview returns to it rather than to a stale persisted value.
        self.committed_gain = target;
        outcome
    }

    /// Abandon a staged gain preview, restoring the settled gain without
    /// writing anything.
    pub(crate) fn cancel_gain_preview(&mut self) {
        if self.staged_gain.take().is_some() {
            self.gain = self.committed_gain;
        }
    }

    /// Commit a gain in one action (preview, then settle). Used where
    /// there is no drag to stage through.
    #[cfg(test)]
    pub(crate) fn set_gain(&mut self, gain: f32) -> CommitOutcome {
        self.preview_gain(gain);
        self.commit_gain()
    }

    /// The APU Sample Rate currently chosen, in Hz. Always one of
    /// [`OFFERED_SAMPLE_RATES`].
    pub(crate) fn sample_rate(&self) -> u32 {
        self.sample_rate
    }

    /// Change the APU Sample Rate in memory, repairing an unoffered value,
    /// without touching the file. The live-switch transaction stages the
    /// new rate here first and persists only after the swap succeeds
    /// (see `session::apply_sample_rate_setting`).
    pub(crate) fn set_sample_rate_in_memory(&mut self, sample_rate: u32) {
        self.sample_rate = sanitize_sample_rate(sample_rate);
    }

    /// Persist the in-memory sample rate, reporting the outcome.
    /// [`Self::committed_sample_rate`] tracks the settled rate, so
    /// re-committing it is `Unchanged`.
    pub(crate) fn commit_sample_rate(&mut self) -> CommitOutcome {
        if self.sample_rate == self.committed_sample_rate {
            return CommitOutcome::Unchanged;
        }
        let outcome = self.store.commit_section(
            &["audio"],
            &SampleRateSection {
                sample_rate: self.sample_rate,
            },
            "audio config",
        );
        self.committed_sample_rate = self.sample_rate;
        outcome
    }

    /// Commit a sample rate in one action, repairing an unoffered value
    /// first. Used where there is no live stream to swap.
    #[cfg(test)]
    pub(crate) fn set_sample_rate(&mut self, sample_rate: u32) -> CommitOutcome {
        let target = sanitize_sample_rate(sample_rate);
        if target == self.sample_rate {
            return CommitOutcome::Unchanged;
        }
        self.set_sample_rate_in_memory(target);
        self.commit_sample_rate()
    }

    /// The one audio strategy currently in effect: which stereo effect
    /// (if any) is on, plus the Stereo Width remembered for the widener.
    /// A snapshot of this value is what a failed reopen restores.
    pub(crate) fn strategy(&self) -> StereoStrategy {
        self.strategy
    }

    /// Whether the Stereo Widener is the strategy in effect.
    pub(crate) fn stereo_enabled(&self) -> bool {
        self.strategy.effect() == StereoEffect::Widener
    }

    /// Whether the Stereo APU Mix is the strategy in effect.
    pub(crate) fn stereo_mix_enabled(&self) -> bool {
        self.strategy.effect() == StereoEffect::StereoMix
    }

    /// The configured Stereo Width, independent of whether the effect is on.
    pub(crate) fn stereo_width(&self) -> f32 {
        self.strategy.width()
    }

    /// Change the in-memory strategy without touching the file. This is
    /// the one entry every strategy change goes through: the live
    /// transaction stages the target here, reopens the stream, and only
    /// then persists via [`Self::commit_strategy`]. There is no
    /// per-effect toggle to save half of.
    pub(crate) fn set_strategy_in_memory(&mut self, effect: StereoEffect) {
        self.strategy.effect = effect;
    }

    /// Restore a whole strategy snapshot taken before a failed reopen
    /// (see [`Self::strategy`]), so the revert cannot reassemble a pair
    /// of flags the file never contained.
    pub(crate) fn restore_strategy(&mut self, snapshot: StereoStrategy) {
        self.strategy = snapshot;
    }

    /// Commit a strategy in one action (stage, then settle). Used where
    /// there is no live stream to reopen first.
    #[cfg(test)]
    pub(crate) fn set_strategy(&mut self, effect: StereoEffect) -> CommitOutcome {
        self.set_strategy_in_memory(effect);
        self.commit_strategy()
    }

    /// Preview a width (clamped) without touching the file, so a slider
    /// drag applies immediately but persists only when it settles via
    /// [`Self::commit_stereo_width`]. The preview rides on the strategy's
    /// remembered width; cancelling returns to the settled width.
    pub(crate) fn preview_stereo_width(&mut self, width: f32) {
        self.strategy.width = clamp_stereo_width(width);
        self.staged_stereo_width = Some(self.strategy.width);
    }

    /// Commit the staged width once and report the outcome. The settle
    /// goes through [`Self::commit_strategy`], so the width and the
    /// effect always persist as one consistent choice.
    pub(crate) fn commit_stereo_width(&mut self) -> CommitOutcome {
        let Some(target) = self.staged_stereo_width.take() else {
            return CommitOutcome::Unchanged;
        };
        self.strategy.width = target;
        self.commit_strategy()
    }

    /// Abandon a staged width preview, restoring the settled width
    /// without writing anything.
    pub(crate) fn cancel_stereo_width_preview(&mut self) {
        if self.staged_stereo_width.take().is_some() {
            self.strategy.width = self.committed_strategy.width;
        }
    }

    /// Commit a width in one action (preview, then settle).
    #[cfg(test)]
    pub(crate) fn set_stereo_width(&mut self, width: f32) -> CommitOutcome {
        self.preview_stereo_width(width);
        self.commit_stereo_width()
    }

    /// Persist the current strategy as one logical commit: a single
    /// merge-write of both stereo tables derived from the one choice,
    /// with one outcome, so the pair is never half-persisted and a
    /// restart never sees both effects enabled from a save made here.
    /// A strategy already at the settled one is `Unchanged` and writes
    /// nothing, leaving a hand-edited both-enabled file untouched until
    /// a real change.
    pub(crate) fn commit_strategy(&mut self) -> CommitOutcome {
        if self.strategy == self.committed_strategy {
            self.staged_stereo_width = None;
            return CommitOutcome::Unchanged;
        }
        #[derive(Serialize)]
        struct StereoSection {
            stereo_widener: StereoWidenerConfig,
            stereo_mix: StereoMixConfig,
        }
        let (stereo_widener, stereo_mix) = self.strategy.tables();
        let outcome = self.store.commit_section(
            &["audio"],
            &StereoSection {
                stereo_widener,
                stereo_mix,
            },
            "audio config",
        );
        // The settled strategy is the committed one even when only
        // applied: it stays in effect for the session.
        self.committed_strategy = self.strategy;
        self.staged_stereo_width = None;
        outcome
    }

    /// The mode the current strategy asks for.
    pub(crate) fn playback_mode(&self) -> PlaybackMode {
        self.strategy.playback_mode()
    }

    /// The width the sink should apply: the configured width only while
    /// the Stereo Widener is the strategy, otherwise zero.
    pub(crate) fn effective_width(&self) -> f32 {
        self.strategy.effective_width()
    }

    /// Repair values the UI cannot honour: outside the slider range or
    /// non-finite. (The both-enabled resolution is structural, in
    /// [`StereoStrategy::from_tables`], not a repair pass.)
    fn sanitize(&mut self) {
        self.gain = clamp_gain(self.gain);
        self.sample_rate = sanitize_sample_rate(self.sample_rate);
        self.strategy.width = clamp_stereo_width(self.strategy.width);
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
    use crate::test_support::{cleanup, temp_store, write_store};
    use nes_audio::{MAX_STEREO_WIDTH, MIN_STEREO_WIDTH};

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
    fn stereo_widener_defaults_are_off_and_half_width() {
        let config = AudioConfig::default();
        assert!(!config.stereo_enabled());
        assert_eq!(config.stereo_width(), DEFAULT_STEREO_WIDTH);
        assert_eq!(
            config.effective_width(),
            0.0,
            "width has no effect while off"
        );
    }

    #[test]
    fn a_missing_stereo_widener_section_yields_defaults() {
        let store = write_store("widener_missing", "[audio]\ngain = 2.0\n");

        let config = AudioConfig::load_from(Some(store.clone()));
        assert_eq!(config.gain(), 2.0);
        assert!(!config.stereo_enabled());
        assert_eq!(config.stereo_width(), DEFAULT_STEREO_WIDTH);
        cleanup(&store);
    }

    #[test]
    fn stereo_widener_round_trips() {
        let store = temp_store("widener_roundtrip");
        let mut config = AudioConfig::load_from(Some(store.clone()));
        config.set_strategy(StereoEffect::Widener);
        config.set_stereo_width(0.8);

        let body = std::fs::read_to_string(&store).unwrap();
        assert!(body.contains("[audio.stereo_widener]"), "{body}");
        assert!(body.contains("enabled = true"), "{body}");
        assert!(body.contains("width = 0.8"), "{body}");

        let reloaded = AudioConfig::load_from(Some(store.clone()));
        assert!(reloaded.stereo_enabled());
        assert_eq!(reloaded.stereo_width(), 0.8);
        cleanup(&store);
    }

    #[test]
    fn persisted_width_outside_the_range_is_clamped() {
        for (tag, body, expected) in [
            (
                "widener_clamp_high",
                "[audio.stereo_widener]\nwidth = 9.0\n",
                MAX_STEREO_WIDTH,
            ),
            (
                "widener_clamp_low",
                "[audio.stereo_widener]\nwidth = -1.0\n",
                MIN_STEREO_WIDTH,
            ),
            // Non-finite values never widen: an infinity is not a huge
            // width to clamp, it is a corrupt value, so it collapses to zero
            // like NaN (the one policy, shared with the sink).
            (
                "widener_clamp_inf",
                "[audio.stereo_widener]\nwidth = 1e39\n",
                MIN_STEREO_WIDTH,
            ),
            (
                "widener_nan",
                "[audio.stereo_widener]\nwidth = nan\n",
                MIN_STEREO_WIDTH,
            ),
        ] {
            let store = write_store(tag, body);
            assert_eq!(
                AudioConfig::load_from(Some(store.clone())).stereo_width(),
                expected,
                "{tag}"
            );
            cleanup(&store);
        }
    }

    #[test]
    fn set_stereo_width_clamps_and_repairs_non_finite_values() {
        let mut config = AudioConfig::default();
        config.set_stereo_width(9.0);
        assert_eq!(config.stereo_width(), MAX_STEREO_WIDTH);
        config.set_stereo_width(-1.0);
        assert_eq!(config.stereo_width(), MIN_STEREO_WIDTH);
        config.set_stereo_width(f32::NAN);
        assert_eq!(config.stereo_width(), MIN_STEREO_WIDTH);
        config.set_stereo_width(f32::INFINITY);
        assert_eq!(config.stereo_width(), MIN_STEREO_WIDTH);
    }

    #[test]
    fn stereo_mix_defaults_are_off() {
        assert!(!AudioConfig::default().stereo_mix_enabled());
    }

    #[test]
    fn a_missing_stereo_mix_section_yields_the_default() {
        let store = write_store(
            "mix_missing",
            "[audio]\ngain = 2.0\n\n[audio.stereo_widener]\nenabled = true\nwidth = 0.75\n",
        );

        let config = AudioConfig::load_from(Some(store.clone()));
        assert_eq!(config.gain(), 2.0);
        assert!(config.stereo_enabled());
        assert_eq!(config.stereo_width(), 0.75);
        assert!(!config.stereo_mix_enabled());
        cleanup(&store);
    }

    #[test]
    fn stereo_mix_round_trips() {
        let store = temp_store("mix_roundtrip");
        let mut config = AudioConfig::load_from(Some(store.clone()));
        config.set_strategy(StereoEffect::StereoMix);

        let body = std::fs::read_to_string(&store).unwrap();
        assert!(body.contains("[audio.stereo_mix]"), "{body}");
        assert!(body.contains("enabled = true"), "{body}");
        assert!(AudioConfig::load_from(Some(store.clone())).stereo_mix_enabled());

        config.set_strategy(StereoEffect::Mono);
        assert!(!AudioConfig::load_from(Some(store.clone())).stereo_mix_enabled());
        cleanup(&store);
    }

    #[test]
    fn a_malformed_stereo_mix_section_falls_back_alone() {
        let store = write_store(
            "mix_malformed",
            "[audio]\ngain = 2.5\n\n[audio.stereo_widener]\nenabled = true\nwidth = 0.6\n\n[audio.stereo_mix]\nenabled = \"yes\"\n",
        );

        let config = AudioConfig::load_from(Some(store.clone()));
        assert_eq!(config.gain(), 2.5, "gain is untouched");
        assert!(config.stereo_enabled(), "the widener is untouched");
        assert_eq!(config.stereo_width(), 0.6);
        assert!(!config.stereo_mix_enabled());
        cleanup(&store);
    }

    #[test]
    fn a_non_table_stereo_mix_section_falls_back_alone() {
        let store = write_store("mix_not_a_table", "[audio]\ngain = 3.0\nstereo_mix = 5\n");

        let config = AudioConfig::load_from(Some(store.clone()));
        assert_eq!(config.gain(), 3.0);
        assert!(!config.stereo_mix_enabled());
        cleanup(&store);
    }

    #[test]
    fn saving_stereo_mix_keeps_comments_unknown_keys_and_other_sections() {
        let store = write_store(
            "mix_preserve",
            "# my settings\n\n[audio]\ngain = 0.5 # chosen\n\n[audio.stereo_widener]\nenabled = true\nwidth = 0.4\n\n[audio.stereo_mix]\nenabled = false # default\nfuture = 1 # newer build\n\n[language]\ntag = \"en\"\n",
        );
        let mut config = AudioConfig::load_from(Some(store.clone()));

        config.set_strategy(StereoEffect::StereoMix);

        let body = std::fs::read_to_string(&store).unwrap();
        for kept in [
            "# my settings",
            "gain = 0.5 # chosen",
            "[audio.stereo_widener]",
            "width = 0.4",
            "enabled = true # default",
            "future = 1 # newer build",
            "[language]",
            "tag = \"en\"",
        ] {
            assert!(body.contains(kept), "{kept:?} lost from:\n{body}");
        }
        cleanup(&store);
    }

    #[test]
    fn saving_gain_or_widener_keeps_one_stereo_choice() {
        let store = temp_store("mix_isolation");
        let mut config = AudioConfig::load_from(Some(store.clone()));
        config.set_strategy(StereoEffect::StereoMix);

        config.set_gain(1.5);
        // Enabling the widener turns the mix off, and the composite stereo
        // commit writes both tables together, so the choice on disk is the
        // same single choice held in memory.
        config.set_strategy(StereoEffect::Widener);

        let reloaded = AudioConfig::load_from(Some(store.clone()));
        assert_eq!(reloaded.gain(), 1.5);
        assert!(
            !reloaded.stereo_mix_enabled(),
            "the mix is off in the same write"
        );
        assert!(reloaded.stereo_enabled(), "the widener choice persisted");
        cleanup(&store);
    }

    #[test]
    fn loading_both_enabled_keeps_the_stereo_mix_and_turns_the_widener_off() {
        let store = write_store(
            "both_enabled",
            "[audio.stereo_widener]\nenabled = true\nwidth = 0.7\n\n[audio.stereo_mix]\nenabled = true\n",
        );

        let config = AudioConfig::load_from(Some(store.clone()));
        assert!(config.stereo_mix_enabled());
        assert!(!config.stereo_enabled(), "one deterministic winner");
        assert_eq!(config.playback_mode(), PlaybackMode::StereoMix);
        cleanup(&store);
    }

    #[test]
    fn loading_both_enabled_leaves_the_file_untouched_until_a_change() {
        let body = "[audio.stereo_widener]\nenabled = true\nwidth = 0.7\n\n[audio.stereo_mix]\nenabled = true\n";
        let store = write_store("both_enabled_untouched", body);
        let mut config = AudioConfig::load_from(Some(store.clone()));
        assert_eq!(
            config.strategy().effect(),
            StereoEffect::StereoMix,
            "the mix wins a hand-edited both-enabled file"
        );
        assert!(
            matches!(
                config.set_strategy(StereoEffect::StereoMix),
                CommitOutcome::Unchanged
            ),
            "re-choosing the resolved strategy writes nothing"
        );
        assert_eq!(
            std::fs::read_to_string(&store).unwrap(),
            body,
            "startup resolution leaves the hand-edited file alone"
        );

        config.set_strategy(StereoEffect::Mono);

        let saved = std::fs::read_to_string(&store).unwrap();
        assert_eq!(
            AudioConfig::load_from(Some(store.clone()))
                .strategy()
                .effect(),
            StereoEffect::Mono,
            "the first real change persists one consistent choice: {saved}"
        );
        cleanup(&store);
    }

    #[test]
    fn switching_strategies_preserves_the_configured_width() {
        let store = temp_store("strategy_width");
        let mut config = AudioConfig::load_from(Some(store.clone()));
        config.set_strategy(StereoEffect::Widener);
        config.set_stereo_width(0.8);
        config.set_strategy(StereoEffect::StereoMix);
        assert_eq!(config.stereo_width(), 0.8);
        assert_eq!(config.effective_width(), 0.0);
        let reloaded = AudioConfig::load_from(Some(store.clone()));
        assert_eq!(reloaded.strategy().effect(), StereoEffect::StereoMix);
        assert_eq!(
            reloaded.stereo_width(),
            0.8,
            "the widener table still carries the width while the mix is on"
        );

        config.set_strategy(StereoEffect::Widener);
        assert_eq!(config.effective_width(), 0.8);
        config.set_strategy(StereoEffect::Mono);
        assert_eq!(config.stereo_width(), 0.8, "the width is remembered");
        assert_eq!(config.effective_width(), 0.0);
        cleanup(&store);
    }

    #[test]
    fn enabling_either_stereo_effect_turns_the_other_off() {
        let mut config = AudioConfig::default();

        config.set_strategy(StereoEffect::Widener);
        assert_eq!(config.playback_mode(), PlaybackMode::Widener);
        config.set_strategy(StereoEffect::StereoMix);
        assert!(config.stereo_mix_enabled());
        assert!(!config.stereo_enabled(), "the mix displaces the widener");
        assert_eq!(config.playback_mode(), PlaybackMode::StereoMix);

        config.set_strategy(StereoEffect::Widener);
        assert!(config.stereo_enabled());
        assert!(
            !config.stereo_mix_enabled(),
            "the widener displaces the mix"
        );
        assert_eq!(config.playback_mode(), PlaybackMode::Widener);

        config.set_strategy(StereoEffect::Mono);
        assert_eq!(config.playback_mode(), PlaybackMode::Mono);
    }

    #[test]
    fn a_malformed_stereo_widener_section_falls_back_alone() {
        let store = write_store(
            "widener_malformed",
            "[audio]\ngain = 2.5\nfuture = \"keep\"\n\n[audio.stereo_widener]\nwidth = \"wide\"\n",
        );

        let config = AudioConfig::load_from(Some(store.clone()));
        assert_eq!(
            config.gain(),
            2.5,
            "the malformed table must not reset gain"
        );
        assert!(!config.stereo_enabled());
        assert_eq!(config.stereo_width(), DEFAULT_STEREO_WIDTH);
        cleanup(&store);
    }

    #[test]
    fn a_non_table_stereo_widener_section_falls_back_alone() {
        let store = write_store(
            "widener_not_a_table",
            "[audio]\ngain = 3.0\nstereo_widener = 5\n",
        );

        let config = AudioConfig::load_from(Some(store.clone()));
        assert_eq!(config.gain(), 3.0);
        assert_eq!(config.stereo_width(), DEFAULT_STEREO_WIDTH);
        cleanup(&store);
    }

    #[test]
    fn saving_gain_keeps_the_stereo_widener_section() {
        let store = temp_store("widener_isolation");
        let mut config = AudioConfig::load_from(Some(store.clone()));
        config.set_strategy(StereoEffect::Widener);
        config.set_stereo_width(0.7);

        config.set_gain(1.5);

        let reloaded = AudioConfig::load_from(Some(store.clone()));
        assert_eq!(reloaded.gain(), 1.5);
        assert!(reloaded.stereo_enabled());
        assert_eq!(reloaded.stereo_width(), 0.7);
        cleanup(&store);
    }

    #[test]
    fn saving_the_stereo_widener_keeps_comments_unknown_keys_and_other_sections() {
        let store = write_store(
            "widener_preserve",
            "# my settings\n\n[font]\nsize = 12.0 # big\n\n[audio]\ngain = 0.5 # chosen\nfuture = \"keep\"\n\n[audio.stereo_widener]\nenabled = false # default\nfuture_width = 0.25 # newer build\n\n[language]\ntag = \"en\"\n",
        );
        let mut config = AudioConfig::load_from(Some(store.clone()));

        config.set_strategy(StereoEffect::Widener);
        config.set_stereo_width(0.75);

        let body = std::fs::read_to_string(&store).unwrap();
        for kept in [
            "# my settings",
            "size = 12.0 # big",
            "[language]",
            "tag = \"en\"",
            "gain = 0.5 # chosen",
            "future = \"keep\"",
            "enabled = true # default",
            "future_width = 0.25 # newer build",
            "width = 0.75",
        ] {
            assert!(body.contains(kept), "{kept:?} lost from:\n{body}");
        }
        cleanup(&store);
    }

    #[test]
    fn the_effective_width_is_zero_while_disabled() {
        let mut config = AudioConfig::default();
        config.set_stereo_width(0.8);
        assert_eq!(config.effective_width(), 0.0);
        config.set_strategy(StereoEffect::Widener);
        assert_eq!(config.effective_width(), 0.8);
    }

    #[test]
    fn the_offered_sample_rates_are_exactly_the_six_common_ones() {
        assert_eq!(
            OFFERED_SAMPLE_RATES,
            [11_025, 22_050, 32_000, 44_100, 48_000, 96_000]
        );
    }

    #[test]
    fn the_sample_rate_defaults_to_48k() {
        assert_eq!(DEFAULT_SAMPLE_RATE, 48_000);
        assert_eq!(AudioConfig::default().sample_rate(), DEFAULT_SAMPLE_RATE);
    }

    #[test]
    fn a_missing_sample_rate_yields_the_default() {
        let store = write_store("rate_missing", "[audio]\ngain = 2.0\n");

        let config = AudioConfig::load_from(Some(store.clone()));
        assert_eq!(config.gain(), 2.0);
        assert_eq!(config.sample_rate(), DEFAULT_SAMPLE_RATE);
        cleanup(&store);
    }

    #[test]
    fn an_unrecognised_persisted_sample_rate_falls_back() {
        for (tag, value) in [("rate_odd", "12345"), ("rate_zero", "0")] {
            let store = write_store(tag, &format!("[audio]\nsample_rate = {value}\n"));
            assert_eq!(
                AudioConfig::load_from(Some(store.clone())).sample_rate(),
                DEFAULT_SAMPLE_RATE,
                "{tag}"
            );
            cleanup(&store);
        }
    }

    #[test]
    fn every_offered_sample_rate_round_trips() {
        for rate in OFFERED_SAMPLE_RATES {
            let store = temp_store(&format!("rate_{rate}"));
            let mut config = AudioConfig::load_from(Some(store.clone()));
            // Move away from the loaded default first: re-choosing it is
            // `Unchanged` and writes nothing, so the file would not exist.
            config.set_sample_rate(if rate == DEFAULT_SAMPLE_RATE {
                11_025
            } else {
                DEFAULT_SAMPLE_RATE
            });
            config.set_sample_rate(rate);

            let body = std::fs::read_to_string(&store).unwrap();
            assert!(body.contains(&format!("sample_rate = {rate}")), "{body}");
            assert_eq!(
                AudioConfig::load_from(Some(store.clone())).sample_rate(),
                rate
            );
            cleanup(&store);
        }
    }

    #[test]
    fn set_sample_rate_rejects_unoffered_values() {
        let mut config = AudioConfig::default();
        config.set_sample_rate(12_345);
        assert_eq!(config.sample_rate(), DEFAULT_SAMPLE_RATE);
        config.set_sample_rate(96_000);
        assert_eq!(config.sample_rate(), 96_000);
    }

    #[test]
    fn a_malformed_sample_rate_falls_back_alone() {
        let store = write_store(
            "rate_malformed",
            "[audio]\ngain = 2.5\nsample_rate = \"fast\"\n",
        );

        let config = AudioConfig::load_from(Some(store.clone()));
        assert_eq!(config.gain(), 2.5, "the malformed rate must not reset gain");
        assert_eq!(config.sample_rate(), DEFAULT_SAMPLE_RATE);
        cleanup(&store);
    }

    #[test]
    fn saving_the_sample_rate_keeps_gain_comments_and_other_sections() {
        let store = write_store(
            "rate_preserve",
            "# my settings\n\n[audio]\ngain = 0.5 # chosen\nfuture = \"keep\" # newer build\n\n[language]\ntag = \"en\"\n",
        );
        let mut config = AudioConfig::load_from(Some(store.clone()));

        config.set_sample_rate(96_000);

        let body = std::fs::read_to_string(&store).unwrap();
        for kept in [
            "# my settings",
            "gain = 0.5 # chosen",
            "future = \"keep\" # newer build",
            "[language]",
            "tag = \"en\"",
            "sample_rate = 96000",
        ] {
            assert!(body.contains(kept), "{kept:?} lost from:\n{body}");
        }
        let reloaded = AudioConfig::load_from(Some(store.clone()));
        assert_eq!(reloaded.gain(), 0.5);
        assert_eq!(reloaded.sample_rate(), 96_000);
        cleanup(&store);
    }

    #[test]
    fn a_refused_save_still_applies_in_memory() {
        let broken = "# keep my notes\n[audio\ngain = 1.0\n";
        let store = write_store("refused", broken);
        let mut config = AudioConfig::load_from(Some(store.clone()));

        config.set_gain(2.0);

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
