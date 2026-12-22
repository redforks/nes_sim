//! The Rewind settings: Controller 1 pad and modal keyboard bindings, depth,
//! overlay and enablement, persisted as `[rewind]` in the shared
//! `settings.toml`.
//!
//! The model is free of window state so the rules (defaults, duplicate
//! refusal, depth clamping, persistence) are unit-tested without an egui
//! context or a gamepad. A binding persists by its stable name; an empty
//! string is an explicit unbind, while a missing row keeps the default.

use std::collections::BTreeMap;
use std::path::PathBuf;

use eframe::egui::Key;
use serde::{Deserialize, Serialize};

use crate::config::{self, Store};
use crate::input::{gamepad_button_from_name, gamepad_button_name};
use crate::rewind::{DEFAULT_DEPTH_SECONDS, RewindCommand, capacity_for_depth};

/// The shortest rewind depth the settings window offers, in seconds.
pub(crate) const MIN_DEPTH_SECONDS: u32 = 5;
/// The longest rewind depth the settings window offers, in seconds.
pub(crate) const MAX_DEPTH_SECONDS: u32 = 60;

/// What one captured pad button or keyboard key did to a Rewind binding.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum RewindCaptureResult {
    /// The binding is now set (it already was, or was just assigned).
    Assigned,
    /// Another Rewind command already owns the button or key; nothing
    /// changed.
    Conflict(RewindCommand),
}

/// The Rewind settings. `store` is where mutations write; it is not part of
/// the value.
#[derive(Debug, Clone)]
pub(crate) struct RewindConfig {
    pad: [Option<gilrs::Button>; RewindCommand::COUNT],
    keyboard: [Option<Key>; RewindCommand::COUNT],
    depth_seconds: u32,
    overlay: bool,
    enabled: bool,
    store: Store,
}

impl Default for RewindConfig {
    fn default() -> Self {
        Self {
            // Xbox-style Y / A / B, in RewindCommand::ALL order.
            pad: [
                Some(gilrs::Button::North),
                Some(gilrs::Button::South),
                Some(gilrs::Button::East),
            ],
            keyboard: [Some(Key::Backspace), Some(Key::Enter), Some(Key::Escape)],
            depth_seconds: DEFAULT_DEPTH_SECONDS,
            overlay: true,
            enabled: true,
            store: Store::default(),
        }
    }
}

impl RewindConfig {
    /// Load `[rewind]` from the shared settings file, falling back to
    /// defaults.
    pub(crate) fn load() -> Self {
        Self::load_from(config::settings_path())
    }

    /// The test seam behind [`Self::load`].
    ///
    /// A missing file or section yields the documented defaults. Unknown
    /// binding names only unbind their own row, and an empty string is an
    /// explicit unbind. The store is kept so the next mutation repairs the
    /// file.
    pub(crate) fn load_from(store: Option<PathBuf>) -> Self {
        let store = Store::at(store);
        let Some(saved) = store.read_section::<PersistedRewind>(&["rewind"], "rewind config")
        else {
            return Self {
                store,
                ..Self::default()
            };
        };
        let mut config = Self {
            store,
            ..Self::default()
        };
        if let Some(depth) = saved.depth_seconds {
            config.depth_seconds = depth;
        }
        if let Some(overlay) = saved.overlay {
            config.overlay = overlay;
        }
        if let Some(enabled) = saved.enabled {
            config.enabled = enabled;
        }
        if let Some(pad) = saved.pad {
            for command in RewindCommand::ALL {
                if let Some(name) = pad.get(command.name()) {
                    config.pad[command.index()] = gamepad_button_from_name(name);
                }
            }
        }
        if let Some(keyboard) = saved.keyboard {
            for command in RewindCommand::ALL {
                if let Some(name) = keyboard.get(command.name()) {
                    config.keyboard[command.index()] = Key::from_name(name);
                }
            }
        }
        config.sanitize();
        config
    }

    /// Clear what the rest of the app cannot honour: depth outside the
    /// window's range, and duplicate bindings (the first command in
    /// [`RewindCommand::ALL`] order wins, matching the row order).
    pub(crate) fn sanitize(&mut self) {
        self.depth_seconds = self
            .depth_seconds
            .clamp(MIN_DEPTH_SECONDS, MAX_DEPTH_SECONDS);
        let mut seen_pad = std::collections::HashSet::new();
        let mut seen_keyboard = std::collections::HashSet::new();
        for command in RewindCommand::ALL {
            let pad = &mut self.pad[command.index()];
            if let Some(button) = *pad
                && !seen_pad.insert(button)
            {
                *pad = None;
            }
            let keyboard = &mut self.keyboard[command.index()];
            if let Some(key) = *keyboard
                && !seen_keyboard.insert(key)
            {
                *keyboard = None;
            }
        }
    }

    /// Rewind depth in seconds.
    pub(crate) fn depth_seconds(&self) -> u32 {
        self.depth_seconds
    }

    /// Rewind Buffer capacity the depth implies.
    pub(crate) fn capacity(&self) -> usize {
        capacity_for_depth(self.depth_seconds)
    }

    /// Set the depth, clamped to the window's range. The caller applies the
    /// new capacity and persists when the interaction ends.
    pub(crate) fn set_depth(&mut self, seconds: u32) {
        self.depth_seconds = seconds.clamp(MIN_DEPTH_SECONDS, MAX_DEPTH_SECONDS);
    }

    /// Whether the Rewind Mode overlay is drawn.
    pub(crate) fn overlay(&self) -> bool {
        self.overlay
    }

    /// Toggle the overlay and persist.
    pub(crate) fn set_overlay(&mut self, overlay: bool) {
        self.overlay = overlay;
        self.save();
    }

    /// Whether rewind history is recorded and Rewind Mode can be entered.
    pub(crate) fn enabled(&self) -> bool {
        self.enabled
    }

    /// Toggle rewind and persist. The caller clears the buffer when this
    /// turns it off.
    pub(crate) fn set_enabled(&mut self, enabled: bool) {
        self.enabled = enabled;
        self.save();
    }

    /// The pad button bound to `command`, if any.
    pub(crate) fn pad_binding(&self, command: RewindCommand) -> Option<gilrs::Button> {
        self.pad[command.index()]
    }

    /// The keyboard key bound to `command`, if any.
    pub(crate) fn key_binding(&self, command: RewindCommand) -> Option<Key> {
        self.keyboard[command.index()]
    }

    /// The command already bound to `button`, if any.
    pub(crate) fn pad_owner(&self, button: gilrs::Button) -> Option<RewindCommand> {
        RewindCommand::ALL
            .into_iter()
            .find(|command| self.pad_binding(*command) == Some(button))
    }

    /// The command already bound to `key`, if any.
    pub(crate) fn key_owner(&self, key: Key) -> Option<RewindCommand> {
        RewindCommand::ALL
            .into_iter()
            .find(|command| self.key_binding(*command) == Some(key))
    }

    /// Resolve one captured pad button: a button owned by another command is
    /// refused, anything else binds and persists.
    pub(crate) fn capture_pad(
        &mut self,
        command: RewindCommand,
        button: gilrs::Button,
    ) -> RewindCaptureResult {
        if let Some(owner) = self.pad_owner(button) {
            if owner != command {
                return RewindCaptureResult::Conflict(owner);
            }
            return RewindCaptureResult::Assigned;
        }
        self.set_pad(command, Some(button));
        RewindCaptureResult::Assigned
    }

    /// Resolve one captured keyboard key, under the same duplicate rule as
    /// [`Self::capture_pad`]. `Escape` is a normal key here: it is the Cancel
    /// default, so the window cancels a capture by clicking the armed cell.
    pub(crate) fn capture_key(&mut self, command: RewindCommand, key: Key) -> RewindCaptureResult {
        if let Some(owner) = self.key_owner(key) {
            if owner != command {
                return RewindCaptureResult::Conflict(owner);
            }
            return RewindCaptureResult::Assigned;
        }
        self.set_key(command, Some(key));
        RewindCaptureResult::Assigned
    }

    fn set_pad(&mut self, command: RewindCommand, button: Option<gilrs::Button>) {
        self.pad[command.index()] = button;
        self.save();
    }

    fn set_key(&mut self, command: RewindCommand, key: Option<Key>) {
        self.keyboard[command.index()] = key;
        self.save();
    }

    /// Unbind one pad command and persist.
    pub(crate) fn clear_pad(&mut self, command: RewindCommand) {
        self.set_pad(command, None);
    }

    /// Unbind one keyboard command and persist.
    pub(crate) fn clear_key(&mut self, command: RewindCommand) {
        self.set_key(command, None);
    }

    /// Restore the documented defaults and persist them.
    pub(crate) fn reset_defaults(&mut self) {
        let defaults = Self::default();
        self.pad = defaults.pad;
        self.keyboard = defaults.keyboard;
        self.depth_seconds = defaults.depth_seconds;
        self.overlay = defaults.overlay;
        self.enabled = defaults.enabled;
        self.save();
    }

    /// Write the whole configuration back to `[rewind]`. Every binding is
    /// written (an unbound one as an empty string), so a reload can tell an
    /// explicit unbind from a row that was never saved. Failures are logged,
    /// not surfaced: the in-memory configuration still applies.
    pub(crate) fn save(&self) {
        let mut pad = BTreeMap::new();
        let mut keyboard = BTreeMap::new();
        for command in RewindCommand::ALL {
            pad.insert(
                command.name().to_owned(),
                self.pad_binding(command)
                    .and_then(gamepad_button_name)
                    .unwrap_or("")
                    .to_owned(),
            );
            keyboard.insert(
                command.name().to_owned(),
                self.key_binding(command)
                    .map(|key| key.name().to_owned())
                    .unwrap_or_default(),
            );
        }
        let persisted = PersistedRewind {
            depth_seconds: Some(self.depth_seconds),
            overlay: Some(self.overlay),
            enabled: Some(self.enabled),
            pad: Some(pad),
            keyboard: Some(keyboard),
        };
        self.store
            .update_section(&["rewind"], &persisted, "rewind config");
    }
}

/// Two configs are equal when their settings are: the store path is where
/// they live, not what they mean.
impl PartialEq for RewindConfig {
    fn eq(&self, other: &Self) -> bool {
        self.pad == other.pad
            && self.keyboard == other.keyboard
            && self.depth_seconds == other.depth_seconds
            && self.overlay == other.overlay
            && self.enabled == other.enabled
    }
}

impl Eq for RewindConfig {}

/// The `[rewind]` document. Every field is optional so a hand-edited file can
/// set one setting and keep the defaults for the rest.
#[derive(Debug, Default, Serialize, Deserialize)]
struct PersistedRewind {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    depth_seconds: Option<u32>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    overlay: Option<bool>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    enabled: Option<bool>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pad: Option<BTreeMap<String, String>>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    keyboard: Option<BTreeMap<String, String>>,
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::path::{Path, PathBuf};

    /// A unique settings file under the temp dir, cleaned by the caller.
    fn temp_store(tag: &str) -> PathBuf {
        std::env::temp_dir()
            .join(format!(
                "nes_gui_rewind_settings_{}_{tag}",
                std::process::id()
            ))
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
    fn defaults_match_the_spec() {
        let config = RewindConfig::default();

        assert_eq!(
            config.pad_binding(RewindCommand::Rewind),
            Some(gilrs::Button::North)
        );
        assert_eq!(
            config.pad_binding(RewindCommand::Commit),
            Some(gilrs::Button::South)
        );
        assert_eq!(
            config.pad_binding(RewindCommand::Cancel),
            Some(gilrs::Button::East)
        );
        assert_eq!(
            config.key_binding(RewindCommand::Rewind),
            Some(Key::Backspace)
        );
        assert_eq!(config.key_binding(RewindCommand::Commit), Some(Key::Enter));
        assert_eq!(config.key_binding(RewindCommand::Cancel), Some(Key::Escape));
        assert_eq!(config.depth_seconds(), 10);
        assert!(config.overlay());
        assert!(config.enabled());
    }

    #[test]
    fn a_pad_button_bound_to_one_command_is_refused_for_another() {
        let mut config = RewindConfig::default();

        assert_eq!(
            config.capture_pad(RewindCommand::Commit, gilrs::Button::North),
            RewindCaptureResult::Conflict(RewindCommand::Rewind)
        );
        assert_eq!(
            config.pad_binding(RewindCommand::Commit),
            Some(gilrs::Button::South),
            "a refused capture changes nothing"
        );
        assert_eq!(
            config.capture_pad(RewindCommand::Rewind, gilrs::Button::North),
            RewindCaptureResult::Assigned,
            "re-capturing the same button on its owner is a no-op success"
        );
    }

    #[test]
    fn a_key_bound_to_one_command_is_refused_for_another() {
        let mut config = RewindConfig::default();

        assert_eq!(
            config.capture_key(RewindCommand::Cancel, Key::Backspace),
            RewindCaptureResult::Conflict(RewindCommand::Rewind)
        );
        assert_eq!(
            config.key_binding(RewindCommand::Cancel),
            Some(Key::Escape),
            "a refused capture changes nothing"
        );
    }

    #[test]
    fn a_free_button_or_key_binds_its_command() {
        let mut config = RewindConfig::default();

        assert_eq!(
            config.capture_pad(RewindCommand::Rewind, gilrs::Button::West),
            RewindCaptureResult::Assigned
        );
        assert_eq!(
            config.capture_key(RewindCommand::Cancel, Key::X),
            RewindCaptureResult::Assigned
        );

        assert_eq!(
            config.pad_binding(RewindCommand::Rewind),
            Some(gilrs::Button::West)
        );
        assert_eq!(config.key_binding(RewindCommand::Cancel), Some(Key::X));
    }

    #[test]
    fn depth_is_clamped_and_maps_to_capacity() {
        let mut config = RewindConfig::default();
        assert_eq!(config.capacity(), 50, "the 10-second default");

        config.set_depth(1);
        assert_eq!(config.depth_seconds(), MIN_DEPTH_SECONDS);
        assert_eq!(config.capacity(), 25, "5 seconds");

        config.set_depth(30);
        assert_eq!(config.capacity(), 150);

        config.set_depth(600);
        assert_eq!(config.depth_seconds(), MAX_DEPTH_SECONDS);
        assert_eq!(config.capacity(), 300, "60 seconds");
    }

    #[test]
    fn settings_round_trip_through_the_shared_store() {
        let store = temp_store("round-trip");
        let mut config = RewindConfig::load_from(Some(store.clone()));
        config.set_depth(30);
        config.set_overlay(false);
        config.set_enabled(false);
        config.capture_pad(RewindCommand::Rewind, gilrs::Button::West);
        config.capture_key(RewindCommand::Commit, Key::Space);
        config.save();

        let reloaded = RewindConfig::load_from(Some(store.clone()));

        assert_eq!(reloaded.depth_seconds(), 30);
        assert!(!reloaded.overlay());
        assert!(!reloaded.enabled());
        assert_eq!(
            reloaded.pad_binding(RewindCommand::Rewind),
            Some(gilrs::Button::West)
        );
        assert_eq!(
            reloaded.key_binding(RewindCommand::Commit),
            Some(Key::Space)
        );
        assert_eq!(
            reloaded.pad_binding(RewindCommand::Cancel),
            Some(gilrs::Button::East),
            "untouched rows keep their values"
        );
        cleanup(&store);
    }

    #[test]
    fn an_explicit_unbind_reloads_as_unbound_not_as_the_default() {
        let store = temp_store("unbind");
        let mut config = RewindConfig::load_from(Some(store.clone()));
        config.clear_pad(RewindCommand::Rewind);
        config.clear_key(RewindCommand::Cancel);

        let reloaded = RewindConfig::load_from(Some(store.clone()));

        assert_eq!(reloaded.pad_binding(RewindCommand::Rewind), None);
        assert_eq!(reloaded.key_binding(RewindCommand::Cancel), None);
        cleanup(&store);
    }

    #[test]
    fn duplicate_rows_in_the_file_keep_the_first_command() {
        let store = write_store(
            "duplicates",
            "[rewind.pad]\nRewind = \"North\"\nCommit = \"North\"\nCancel = \"East\"\n\n[rewind.keyboard]\nRewind = \"Enter\"\nCommit = \"Enter\"\nCancel = \"Escape\"\n",
        );

        let config = RewindConfig::load_from(Some(store.clone()));

        assert_eq!(
            config.pad_binding(RewindCommand::Rewind),
            Some(gilrs::Button::North)
        );
        assert_eq!(config.pad_binding(RewindCommand::Commit), None);
        assert_eq!(config.key_binding(RewindCommand::Rewind), Some(Key::Enter));
        assert_eq!(config.key_binding(RewindCommand::Commit), None);
        cleanup(&store);
    }

    #[test]
    fn an_out_of_range_depth_and_unknown_names_degrade() {
        let store = write_store(
            "degrade",
            "[rewind]\ndepth_seconds = 500\n\n[rewind.pad]\nRewind = \"NotAButton\"\n\n[rewind.keyboard]\nCommit = \"NotAKey\"\n",
        );

        let config = RewindConfig::load_from(Some(store.clone()));

        assert_eq!(config.depth_seconds(), MAX_DEPTH_SECONDS);
        assert_eq!(config.pad_binding(RewindCommand::Rewind), None);
        assert_eq!(config.key_binding(RewindCommand::Commit), None);
        assert_eq!(
            config.pad_binding(RewindCommand::Commit),
            Some(gilrs::Button::South),
            "a missing row keeps the default"
        );
        cleanup(&store);
    }

    #[test]
    fn reset_restores_the_defaults_and_persists_them() {
        let store = temp_store("reset");
        let mut config = RewindConfig::load_from(Some(store.clone()));
        config.set_depth(60);
        config.set_overlay(false);
        config.set_enabled(false);
        config.capture_pad(RewindCommand::Rewind, gilrs::Button::West);

        config.reset_defaults();

        assert_eq!(config, RewindConfig::default());
        assert_eq!(
            RewindConfig::load_from(Some(store.clone())),
            RewindConfig::default()
        );
        cleanup(&store);
    }
}
