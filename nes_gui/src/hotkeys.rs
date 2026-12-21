//! The front end's hotkeys: one keyboard shortcut per GUI command, their
//! defaults, JSON persistence, sanitizing and capture.
//!
//! The model is deliberately free of window state so the shortcut rules
//! (defaults, exact matching, conflicts) are unit-tested without an egui
//! context. A hotkey is an egui [`Key`] plus the raw Ctrl/Alt/Shift/Mac Cmd
//! flags; the derived `command` flag egui also reports is never persisted or
//! matched.

use std::path::PathBuf;

use eframe::egui::Key;
use rust_i18n::t;
use serde::{Deserialize, Serialize};

use crate::config::config_dir;

/// Schema version written by this build. Any other version is treated as
/// unreadable and replaced by defaults.
pub(crate) const HOTKEYS_CONFIG_VERSION: u32 = 1;

/// File name under the app config dir, beside `input.json`.
const HOTKEYS_CONFIG_FILE: &str = "hotkeys.json";

/// One GUI command a hotkey can run, in menu order.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub(crate) enum HotkeyCommand {
    Mute,
    HardReset,
    SoftReset,
    OpenInput,
    OpenHotkeys,
    Exit,
}

impl HotkeyCommand {
    /// Every command in Hotkeys window row order (the order the spec lists
    /// them), not the top-level menu-bar layout. Order is load-bearing:
    /// sanitizing keeps the first command's duplicate shortcut.
    pub(crate) const ALL: [Self; 6] = [
        Self::Mute,
        Self::HardReset,
        Self::SoftReset,
        Self::OpenInput,
        Self::OpenHotkeys,
        Self::Exit,
    ];

    /// Number of commands, i.e. the binding slot count.
    pub(crate) const COUNT: usize = Self::ALL.len();

    /// Index into [`Self::ALL`] order.
    pub(crate) fn index(self) -> usize {
        Self::ALL
            .iter()
            .position(|known| *known == self)
            .expect("every command is in ALL")
    }

    /// The row label's catalog key and the stable persisted name, in one
    /// match so a new command cannot update one and forget the other. The
    /// name is a file format (`hotkeys.json`): never translate it.
    fn texts(self) -> (&'static str, &'static str) {
        match self {
            Self::Mute => ("hotkeys.command.mute", "Mute"),
            Self::HardReset => ("hotkeys.command.hard_reset", "HardReset"),
            Self::SoftReset => ("hotkeys.command.soft_reset", "SoftReset"),
            Self::OpenInput => ("hotkeys.command.open_input", "OpenInput"),
            Self::OpenHotkeys => ("hotkeys.command.open_hotkeys", "OpenHotkeys"),
            Self::Exit => ("hotkeys.command.exit", "Exit"),
        }
    }

    /// The row label shown to the user, in the current interface language.
    pub(crate) fn label(self) -> String {
        t!(self.texts().0).to_string()
    }

    /// The stable name persisted in `hotkeys.json`.
    pub(crate) fn name(self) -> &'static str {
        self.texts().1
    }

    /// Parse a persisted command name; unknown names are ignored.
    pub(crate) fn from_name(name: &str) -> Option<Self> {
        Self::ALL.into_iter().find(|command| command.name() == name)
    }
}

/// The raw modifier flags a hotkey stores: Ctrl, Alt, Shift and Mac Cmd.
/// egui's derived `command` flag is not part of the model.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Hash)]
pub(crate) struct HotkeyModifiers {
    pub(crate) ctrl: bool,
    pub(crate) alt: bool,
    pub(crate) shift: bool,
    pub(crate) mac_cmd: bool,
}

impl HotkeyModifiers {
    /// No modifiers.
    pub(crate) const NONE: Self = Self {
        ctrl: false,
        alt: false,
        shift: false,
        mac_cmd: false,
    };

    pub(crate) const CTRL: Self = Self {
        ctrl: true,
        ..Self::NONE
    };

    /// Whether any raw modifier is held. A modified key is reserved for
    /// hotkeys and never reaches the controller.
    pub(crate) fn is_modified(self) -> bool {
        self != Self::NONE
    }

    /// Keep only egui's raw Ctrl/Alt/Shift/Mac Cmd flags. The derived
    /// `command` flag is deliberately dropped: it is a platform convenience,
    /// not part of a binding.
    pub(crate) fn from_egui(modifiers: eframe::egui::Modifiers) -> Self {
        Self {
            ctrl: modifiers.ctrl,
            alt: modifiers.alt,
            shift: modifiers.shift,
            mac_cmd: modifiers.mac_cmd,
        }
    }

    /// egui's modifier set for formatting. `command` stays false so each raw
    /// flag is shown under its own name on every platform.
    fn to_egui(self) -> eframe::egui::Modifiers {
        eframe::egui::Modifiers {
            ctrl: self.ctrl,
            alt: self.alt,
            shift: self.shift,
            mac_cmd: self.mac_cmd,
            command: false,
        }
    }
}

/// One shortcut: the key plus its exact raw modifier set.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub(crate) struct Hotkey {
    pub(crate) key: Key,
    pub(crate) modifiers: HotkeyModifiers,
}

impl Hotkey {
    pub(crate) fn new(key: Key, modifiers: HotkeyModifiers) -> Self {
        Self { key, modifiers }
    }

    /// Whether `pressed` is exactly this shortcut: same key, same modifier
    /// set. Ctrl+S does not match Ctrl+Shift+S.
    pub(crate) fn matches(self, pressed: Hotkey) -> bool {
        self.key == pressed.key && self.modifiers == pressed.modifiers
    }

    /// egui's shortcut value, for platform-aware display through
    /// `Context::format_shortcut`.
    pub(crate) fn shortcut(self) -> eframe::egui::KeyboardShortcut {
        eframe::egui::KeyboardShortcut::new(self.modifiers.to_egui(), self.key)
    }

    /// The shortcut as text, using egui's modifier names. A Mac Cmd binding is
    /// shown as Cmd on every platform so an inert binding never looks like a
    /// plain key.
    pub(crate) fn format(self, is_mac: bool) -> String {
        self.shortcut().format(
            &eframe::egui::ModifierNames::NAMES,
            is_mac || self.modifiers.mac_cmd,
        )
    }
}

/// What one captured key did to the hotkey configuration.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum HotkeyCaptureResult {
    /// The shortcut is now bound to the command (already was, or was just set).
    Assigned,
    /// `Escape`: nothing changed.
    Cancelled,
    /// Another command already owns the exact combination; nothing changed.
    Conflict(HotkeyCommand),
}

/// The first non-repeat key press in `events` with the modifiers held at that
/// moment. Physical modifier keys (Ctrl, Shift, Alt, Cmd) are skipped: egui
/// reports them as ordinary key presses, but they only set the modifier flags
/// and a shortcut needs a non-modifier key.
pub(crate) fn captured_hotkey(events: &[eframe::egui::Event]) -> Option<Hotkey> {
    events.iter().find_map(|event| match event {
        eframe::egui::Event::Key {
            key,
            pressed: true,
            repeat: false,
            modifiers,
            ..
        } if !is_modifier_key(*key) => {
            Some(Hotkey::new(*key, HotkeyModifiers::from_egui(*modifiers)))
        }
        _ => None,
    })
}

/// Whether `key` is a physical modifier key. egui exposes them as left/right
/// key variants, so a bare modifier press is an `Event::Key`, not just
/// `ModifiersChanged`.
fn is_modifier_key(key: Key) -> bool {
    matches!(
        key,
        Key::ShiftLeft
            | Key::ShiftRight
            | Key::ControlLeft
            | Key::ControlRight
            | Key::AltLeft
            | Key::AltRight
            | Key::SuperLeft
            | Key::SuperRight
    )
}

/// Resolve this pass's key events to the one GUI command to run.
///
/// A suppressed pass (either config window is open, or a capture is armed)
/// does nothing. OS key repeats never fire, so one press is one action. The
/// first non-repeat press bound to a command decides. A reset with no running
/// machine is unavailable, exactly like its disabled menu item; every other
/// command works with or without a ROM.
pub(crate) fn dispatch(
    config: &HotkeysConfig,
    events: &[eframe::egui::Event],
    suppressed: bool,
    running: bool,
    controller_owns: impl Fn(Key) -> bool,
) -> Option<HotkeyCommand> {
    if suppressed {
        return None;
    }
    events.iter().find_map(|event| {
        let eframe::egui::Event::Key {
            key,
            pressed: true,
            repeat: false,
            modifiers,
            ..
        } = event
        else {
            return None;
        };
        let pressed = Hotkey::new(*key, HotkeyModifiers::from_egui(*modifiers));
        // An unmodified key a controller Binding owns belongs to the
        // controller; a modified key is reserved for hotkeys.
        if !pressed.modifiers.is_modified() && controller_owns(*key) {
            return None;
        }
        match config.command(pressed)? {
            HotkeyCommand::HardReset | HotkeyCommand::SoftReset if !running => None,
            command => Some(command),
        }
    })
}

/// The persisted hotkey configuration: a version and one slot per
/// [`HotkeyCommand`]. `store` is where mutations write; it is not part of the
/// file.
#[derive(Debug, Clone)]
pub(crate) struct HotkeysConfig {
    pub(crate) version: u32,
    bindings: [Option<Hotkey>; HotkeyCommand::COUNT],
    /// Where mutations persist; `None` keeps the configuration in memory only.
    store: Option<PathBuf>,
}

impl Default for HotkeysConfig {
    fn default() -> Self {
        let mut bindings = [None; HotkeyCommand::COUNT];
        bindings[HotkeyCommand::Mute.index()] = Some(Hotkey::new(Key::M, HotkeyModifiers::NONE));
        bindings[HotkeyCommand::HardReset.index()] =
            Some(Hotkey::new(Key::H, HotkeyModifiers::CTRL));
        bindings[HotkeyCommand::SoftReset.index()] =
            Some(Hotkey::new(Key::F2, HotkeyModifiers::NONE));
        bindings[HotkeyCommand::OpenInput.index()] =
            Some(Hotkey::new(Key::I, HotkeyModifiers::CTRL));
        bindings[HotkeyCommand::OpenHotkeys.index()] =
            Some(Hotkey::new(Key::K, HotkeyModifiers::CTRL));
        bindings[HotkeyCommand::Exit.index()] = Some(Hotkey::new(Key::Q, HotkeyModifiers::CTRL));
        Self {
            version: HOTKEYS_CONFIG_VERSION,
            bindings,
            store: None,
        }
    }
}

impl HotkeysConfig {
    /// The shortcut bound to `command`, if any.
    pub(crate) fn binding(&self, command: HotkeyCommand) -> Option<Hotkey> {
        self.bindings[command.index()]
    }

    /// Load `hotkeys.json` from the app config dir, falling back to defaults.
    pub(crate) fn load() -> Self {
        Self::load_from(config_dir().map(|dir| dir.join(HOTKEYS_CONFIG_FILE)))
    }

    /// The test seam behind [`Self::load`].
    ///
    /// A missing, unreadable, corrupt or unsupported-version file yields
    /// defaults with a logged warning; a single bad entry only unbinds its
    /// row. The store is kept so the next mutation repairs the file.
    fn load_from(store: Option<PathBuf>) -> Self {
        let Some(path) = store else {
            return Self::default();
        };
        let body = match std::fs::read_to_string(&path) {
            Ok(body) => body,
            Err(error) => {
                log::warn!(
                    "cannot read hotkeys config {} ({error}); using defaults",
                    path.display()
                );
                return Self::defaults_at(path);
            }
        };
        Self::from_json(&body, path)
    }

    /// Parse a persisted config, degrading to defaults on any failure.
    fn from_json(body: &str, store: PathBuf) -> Self {
        match serde_json::from_str::<VersionProbe>(body) {
            Ok(probe) if probe.version == HOTKEYS_CONFIG_VERSION => {
                match serde_json::from_str::<Self>(body) {
                    Ok(mut config) => {
                        config.store = Some(store);
                        config.sanitize();
                        config
                    }
                    Err(error) => {
                        log::warn!(
                            "cannot parse hotkeys config {} ({error}); using defaults",
                            store.display()
                        );
                        Self::defaults_at(store)
                    }
                }
            }
            Ok(probe) => {
                log::warn!(
                    "unsupported hotkeys config version {} in {}; using defaults",
                    probe.version,
                    store.display()
                );
                Self::defaults_at(store)
            }
            Err(error) => {
                log::warn!(
                    "cannot parse hotkeys config {} ({error}); using defaults",
                    store.display()
                );
                Self::defaults_at(store)
            }
        }
    }

    /// Defaults that still know where to persist the next mutation.
    fn defaults_at(store: PathBuf) -> Self {
        Self {
            store: Some(store),
            ..Self::default()
        }
    }

    /// Clear bindings the rest of the app cannot honour: `Escape` is reserved
    /// for capture cancel and window close, and a duplicate exact combination
    /// keeps only the first command in menu order.
    pub(crate) fn sanitize(&mut self) {
        let mut seen = std::collections::HashSet::new();
        for command in HotkeyCommand::ALL {
            let slot = &mut self.bindings[command.index()];
            if slot.is_some_and(|hotkey| hotkey.key == Key::Escape) {
                *slot = None;
            }
            if let Some(hotkey) = *slot
                && !seen.insert(hotkey)
            {
                *slot = None;
            }
        }
    }

    /// Bind (or unbind with `None`) one command and persist.
    pub(crate) fn set(&mut self, command: HotkeyCommand, hotkey: Option<Hotkey>) {
        self.bindings[command.index()] = hotkey;
        self.save();
    }

    /// The command bound to exactly `pressed`, if any.
    pub(crate) fn command(&self, pressed: Hotkey) -> Option<HotkeyCommand> {
        HotkeyCommand::ALL.into_iter().find(|command| {
            self.binding(*command)
                .is_some_and(|hotkey| hotkey.matches(pressed))
        })
    }

    /// The command already bound to exactly `hotkey`, if any.
    pub(crate) fn owner(&self, hotkey: Hotkey) -> Option<HotkeyCommand> {
        self.command(hotkey)
    }

    /// The command bound to `key` with no modifiers, if any. Such a hotkey
    /// shares its key with controller capture: the controller wins routing,
    /// so a capture must refuse to create the collision in either direction.
    pub(crate) fn unmodified_owner(&self, key: Key) -> Option<HotkeyCommand> {
        self.command(Hotkey::new(key, HotkeyModifiers::NONE))
    }

    /// Resolve one captured shortcut: `Escape` cancels, a combination owned
    /// by another command is refused, and anything else binds and persists.
    pub(crate) fn capture(
        &mut self,
        command: HotkeyCommand,
        hotkey: Hotkey,
    ) -> HotkeyCaptureResult {
        if hotkey.key == Key::Escape {
            return HotkeyCaptureResult::Cancelled;
        }
        if let Some(owner) = self.owner(hotkey) {
            if owner != command {
                return HotkeyCaptureResult::Conflict(owner);
            }
            return HotkeyCaptureResult::Assigned;
        }
        self.set(command, Some(hotkey));
        HotkeyCaptureResult::Assigned
    }

    /// Unbind one command and persist.
    pub(crate) fn clear(&mut self, command: HotkeyCommand) {
        self.set(command, None);
    }

    /// Restore the documented defaults and persist them.
    pub(crate) fn reset_defaults(&mut self) {
        self.bindings = Self::default().bindings;
        self.save();
    }

    /// Write the configuration back. Failures are logged, not surfaced: the
    /// in-memory configuration still applies for this session.
    pub(crate) fn save(&self) {
        let Some(store) = &self.store else {
            return;
        };
        if let Some(parent) = store.parent()
            && let Err(error) = std::fs::create_dir_all(parent)
        {
            log::warn!(
                "cannot create hotkeys config dir {}: {error}",
                parent.display()
            );
            return;
        }
        let body = match serde_json::to_string_pretty(self) {
            Ok(body) => body,
            Err(error) => {
                log::warn!("cannot serialize hotkeys config: {error}");
                return;
            }
        };
        if let Err(error) = std::fs::write(store, body) {
            log::warn!("cannot write hotkeys config {}: {error}", store.display());
        }
    }
}

/// Two configs are equal when their persisted contents are: the store path
/// is where they live, not what they mean.
impl PartialEq for HotkeysConfig {
    fn eq(&self, other: &Self) -> bool {
        self.version == other.version && self.bindings == other.bindings
    }
}

impl Eq for HotkeysConfig {}

/// The on-disk shape: a version plus the bound rows. Unbound commands are
/// omitted, and `store` never reaches the file.
#[derive(Serialize, Deserialize)]
struct PersistedHotkeys {
    version: u32,
    #[serde(default, with = "entries")]
    hotkeys: [Option<Hotkey>; HotkeyCommand::COUNT],
}

impl Serialize for HotkeysConfig {
    fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        PersistedHotkeys {
            version: self.version,
            hotkeys: self.bindings,
        }
        .serialize(serializer)
    }
}

impl<'de> Deserialize<'de> for HotkeysConfig {
    fn deserialize<D: serde::Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        let persisted = PersistedHotkeys::deserialize(deserializer)?;
        Ok(Self {
            version: persisted.version,
            bindings: persisted.hotkeys,
            store: None,
        })
    }
}

/// Smallest shape needed to decide whether the schema is one we understand.
#[derive(Deserialize)]
struct VersionProbe {
    version: u32,
}

/// Lenient row encoding: an array of `{ command, key, ctrl, alt, shift,
/// mac_cmd }` objects. Reading degrades a bad row instead of failing the whole
/// file: a non-array container, a non-object row, an unknown command name or
/// an unknown key name only affects that row. Only the raw modifier flags are
/// read; egui's derived `command` flag is never persisted.
mod entries {
    use serde::{Deserialize, Deserializer, Serialize, Serializer};

    use super::{Hotkey, HotkeyCommand, HotkeyModifiers, Key};

    #[derive(Serialize)]
    struct Entry<'a> {
        command: &'a str,
        key: &'a str,
        ctrl: bool,
        alt: bool,
        shift: bool,
        mac_cmd: bool,
    }

    pub(super) fn serialize<S: Serializer>(
        bindings: &[Option<Hotkey>; HotkeyCommand::COUNT],
        serializer: S,
    ) -> Result<S::Ok, S::Error> {
        let entries: Vec<Entry<'_>> = HotkeyCommand::ALL
            .into_iter()
            .zip(bindings)
            .filter_map(|(command, binding)| {
                binding.map(|hotkey| Entry {
                    command: command.name(),
                    key: hotkey.key.name(),
                    ctrl: hotkey.modifiers.ctrl,
                    alt: hotkey.modifiers.alt,
                    shift: hotkey.modifiers.shift,
                    mac_cmd: hotkey.modifiers.mac_cmd,
                })
            })
            .collect();
        entries.serialize(serializer)
    }

    pub(super) fn deserialize<'de, D: Deserializer<'de>>(
        deserializer: D,
    ) -> Result<[Option<Hotkey>; HotkeyCommand::COUNT], D::Error> {
        let value = serde_json::Value::deserialize(deserializer)?;
        let mut bindings = [None; HotkeyCommand::COUNT];
        let Some(entries) = value.as_array() else {
            return Ok(bindings);
        };
        for entry in entries {
            let Some(object) = entry.as_object() else {
                continue;
            };
            let Some(command) = object
                .get("command")
                .and_then(|value| value.as_str())
                .and_then(HotkeyCommand::from_name)
            else {
                continue;
            };
            let key = object
                .get("key")
                .and_then(|value| value.as_str())
                .and_then(Key::from_name);
            bindings[command.index()] = key.map(|key| {
                Hotkey::new(
                    key,
                    HotkeyModifiers {
                        ctrl: flag(object, "ctrl"),
                        alt: flag(object, "alt"),
                        shift: flag(object, "shift"),
                        mac_cmd: flag(object, "mac_cmd"),
                    },
                )
            });
        }
        Ok(bindings)
    }

    fn flag(object: &serde_json::Map<String, serde_json::Value>, name: &str) -> bool {
        object
            .get(name)
            .and_then(|value| value.as_bool())
            .unwrap_or(false)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::path::Path;

    /// A unique store path under the temp dir, cleaned by the caller.
    fn temp_store(tag: &str) -> PathBuf {
        std::env::temp_dir()
            .join(format!("nes_gui_hotkeys_{}_{tag}", std::process::id()))
            .join(HOTKEYS_CONFIG_FILE)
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

    fn key_event(key: Key, modifiers: HotkeyModifiers, repeat: bool) -> eframe::egui::Event {
        eframe::egui::Event::Key {
            key,
            physical_key: None,
            pressed: true,
            repeat,
            modifiers: eframe::egui::Modifiers {
                ctrl: modifiers.ctrl,
                alt: modifiers.alt,
                shift: modifiers.shift,
                mac_cmd: modifiers.mac_cmd,
                command: false,
            },
        }
    }

    #[test]
    fn json_round_trips_through_the_store() {
        let store = temp_store("roundtrip");
        let mut config = HotkeysConfig::load_from(Some(store.clone()));
        config.set(
            HotkeyCommand::Exit,
            Some(Hotkey::new(Key::F7, HotkeyModifiers::CTRL)),
        );
        config.clear(HotkeyCommand::Mute);

        let reloaded = HotkeysConfig::load_from(Some(store.clone()));

        assert_eq!(reloaded, config);
        assert_eq!(
            reloaded.binding(HotkeyCommand::Exit),
            Some(Hotkey::new(Key::F7, HotkeyModifiers::CTRL))
        );
        assert_eq!(reloaded.binding(HotkeyCommand::Mute), None);
        cleanup(&store);
    }

    #[test]
    fn a_missing_file_loads_defaults() {
        let store = temp_store("missing");

        let config = HotkeysConfig::load_from(Some(store));

        assert_eq!(config, HotkeysConfig::default());
    }

    #[test]
    fn a_corrupt_file_loads_defaults() {
        let store = write_store("corrupt", "{ not json");

        let config = HotkeysConfig::load_from(Some(store.clone()));

        assert_eq!(config, HotkeysConfig::default());
        cleanup(&store);
    }

    #[test]
    fn an_unsupported_version_loads_defaults() {
        let store = write_store("version", r#"{"version": 99, "hotkeys": []}"#);

        let config = HotkeysConfig::load_from(Some(store.clone()));

        assert_eq!(config, HotkeysConfig::default());
        cleanup(&store);
    }

    #[test]
    fn an_unknown_command_name_is_ignored_and_other_rows_still_load() {
        let store = write_store(
            "unknown_command",
            r#"{"version": 1, "hotkeys": [
                {"command": "Mute", "key": "M"},
                {"command": "NotACommand", "key": "X"},
                {"command": "Exit", "key": "Q", "ctrl": true}
            ]}"#,
        );

        let config = HotkeysConfig::load_from(Some(store.clone()));

        assert_eq!(
            config.binding(HotkeyCommand::Mute),
            Some(Hotkey::new(Key::M, HotkeyModifiers::NONE))
        );
        assert_eq!(
            config.binding(HotkeyCommand::Exit),
            Some(Hotkey::new(Key::Q, HotkeyModifiers::CTRL))
        );
        assert_eq!(config.version, HOTKEYS_CONFIG_VERSION);
        cleanup(&store);
    }

    #[test]
    fn an_unknown_key_name_degrades_that_row_to_unbound() {
        let store = write_store(
            "unknown_key",
            r#"{"version": 1, "hotkeys": [
                {"command": "Mute", "key": "NotAKey", "ctrl": true},
                {"command": "SoftReset", "key": "F2", "shift": "yes"}
            ]}"#,
        );

        let config = HotkeysConfig::load_from(Some(store.clone()));

        assert_eq!(config.binding(HotkeyCommand::Mute), None);
        assert_eq!(
            config.binding(HotkeyCommand::SoftReset),
            Some(Hotkey::new(Key::F2, HotkeyModifiers::NONE)),
            "a non-boolean flag degrades to false, not a failed file"
        );
        cleanup(&store);
    }

    #[test]
    fn sanitize_clears_escape_and_keeps_the_first_duplicate_in_menu_order() {
        let store = write_store(
            "sanitize",
            r#"{"version": 1, "hotkeys": [
                {"command": "Mute", "key": "Escape"},
                {"command": "HardReset", "key": "H", "ctrl": true},
                {"command": "SoftReset", "key": "H", "ctrl": true},
                {"command": "OpenInput", "key": "H", "ctrl": true, "shift": true},
                {"command": "OpenHotkeys", "key": "H", "ctrl": true, "shift": true},
                {"command": "Exit", "key": "Q", "ctrl": true}
            ]}"#,
        );

        let config = HotkeysConfig::load_from(Some(store.clone()));

        assert_eq!(
            config.binding(HotkeyCommand::Mute),
            None,
            "Escape is reserved"
        );
        assert_eq!(
            config.binding(HotkeyCommand::HardReset),
            Some(Hotkey::new(Key::H, HotkeyModifiers::CTRL)),
            "the earlier command keeps a duplicate"
        );
        assert_eq!(config.binding(HotkeyCommand::SoftReset), None);
        assert_eq!(
            config.binding(HotkeyCommand::OpenInput),
            Some(Hotkey::new(
                Key::H,
                HotkeyModifiers {
                    shift: true,
                    ..HotkeyModifiers::CTRL
                }
            )),
            "a different modifier set is not a duplicate"
        );
        assert_eq!(config.binding(HotkeyCommand::OpenHotkeys), None);
        assert_eq!(
            config.binding(HotkeyCommand::Exit),
            Some(Hotkey::new(Key::Q, HotkeyModifiers::CTRL))
        );
        cleanup(&store);
    }

    #[test]
    fn mac_cmd_persists_and_displays_as_cmd() {
        let store = temp_store("mac_cmd");
        let mut config = HotkeysConfig::load_from(Some(store.clone()));
        config.set(
            HotkeyCommand::Mute,
            Some(Hotkey::new(
                Key::S,
                HotkeyModifiers {
                    mac_cmd: true,
                    ..HotkeyModifiers::NONE
                },
            )),
        );

        let reloaded = HotkeysConfig::load_from(Some(store.clone()));

        let muted = reloaded.binding(HotkeyCommand::Mute).unwrap();
        assert!(muted.modifiers.mac_cmd);
        assert!(
            !muted.modifiers.ctrl,
            "command must not be persisted as ctrl"
        );
        assert_eq!(muted.format(true), "Cmd+S");
        assert_eq!(
            muted.format(false),
            "Cmd+S",
            "an inert Mac binding still shows its real modifier"
        );
        cleanup(&store);
    }

    #[test]
    fn shortcuts_format_in_platform_order() {
        let ctrl_alt_f = Hotkey::new(
            Key::F,
            HotkeyModifiers {
                ctrl: true,
                alt: true,
                ..HotkeyModifiers::NONE
            },
        );

        assert_eq!(ctrl_alt_f.format(false), "Ctrl+Alt+F");
        assert_eq!(
            ctrl_alt_f.format(true),
            "Ctrl+Option+F",
            "macOS names the Alt key Option"
        );
        assert_eq!(
            Hotkey::new(Key::F2, HotkeyModifiers::NONE).format(false),
            "F2"
        );
    }

    #[test]
    fn capture_assigns_and_persists() {
        let store = temp_store("capture");
        let mut config = HotkeysConfig::load_from(Some(store.clone()));

        assert_eq!(
            config.capture(
                HotkeyCommand::Mute,
                Hotkey::new(
                    Key::J,
                    HotkeyModifiers {
                        alt: true,
                        ..HotkeyModifiers::NONE
                    }
                )
            ),
            HotkeyCaptureResult::Assigned
        );

        let reloaded = HotkeysConfig::load_from(Some(store.clone()));
        assert_eq!(
            reloaded.binding(HotkeyCommand::Mute),
            Some(Hotkey::new(
                Key::J,
                HotkeyModifiers {
                    alt: true,
                    ..HotkeyModifiers::NONE
                }
            ))
        );
        cleanup(&store);
    }

    #[test]
    fn capture_escape_cancels_without_changing() {
        let mut config = HotkeysConfig::default();

        assert_eq!(
            config.capture(
                HotkeyCommand::Mute,
                Hotkey::new(Key::Escape, HotkeyModifiers::CTRL)
            ),
            HotkeyCaptureResult::Cancelled
        );
        assert_eq!(
            config.binding(HotkeyCommand::Mute),
            Some(Hotkey::new(Key::M, HotkeyModifiers::NONE))
        );
    }

    #[test]
    fn capture_refuses_a_duplicate_and_names_its_owner() {
        let mut config = HotkeysConfig::default();

        assert_eq!(
            config.capture(
                HotkeyCommand::Mute,
                Hotkey::new(Key::Q, HotkeyModifiers::CTRL)
            ),
            HotkeyCaptureResult::Conflict(HotkeyCommand::Exit)
        );
        assert_eq!(
            config.binding(HotkeyCommand::Mute),
            Some(Hotkey::new(Key::M, HotkeyModifiers::NONE)),
            "a refused capture changes nothing"
        );
    }

    #[test]
    fn capture_ignores_os_repeats_and_bare_modifiers() {
        let modifiers = eframe::egui::Modifiers::CTRL;
        let events = [
            eframe::egui::Event::ModifiersChanged(modifiers),
            eframe::egui::Event::Key {
                key: Key::H,
                physical_key: None,
                pressed: true,
                repeat: true,
                modifiers,
            },
            eframe::egui::Event::Key {
                key: Key::H,
                physical_key: None,
                pressed: true,
                repeat: false,
                modifiers,
            },
        ];

        assert_eq!(
            captured_hotkey(&events),
            Some(Hotkey::new(Key::H, HotkeyModifiers::CTRL)),
            "only the first real press binds; the held modifier rides along"
        );
        assert_eq!(
            captured_hotkey(&[eframe::egui::Event::ModifiersChanged(modifiers)]),
            None,
            "a bare modifier cannot bind"
        );
    }

    #[test]
    fn capture_ignores_modifier_key_presses() {
        let ctrl = eframe::egui::Modifiers::CTRL;
        let events = [
            eframe::egui::Event::ModifiersChanged(ctrl),
            // egui-winit reports the physical modifier key itself as a key press.
            key_event(Key::ControlLeft, HotkeyModifiers::CTRL, false),
            key_event(Key::S, HotkeyModifiers::CTRL, false),
        ];

        assert_eq!(
            captured_hotkey(&events),
            Some(Hotkey::new(Key::S, HotkeyModifiers::CTRL)),
            "a modifier press must not bind; the next key carries it"
        );
    }

    #[test]
    fn matching_is_exact_on_key_and_modifiers() {
        let ctrl_s = Hotkey::new(Key::S, HotkeyModifiers::CTRL);

        assert!(ctrl_s.matches(Hotkey::new(Key::S, HotkeyModifiers::CTRL)));
        assert!(
            !ctrl_s.matches(Hotkey::new(
                Key::S,
                HotkeyModifiers {
                    shift: true,
                    ..HotkeyModifiers::CTRL
                }
            )),
            "Ctrl+S must not fire for Ctrl+Shift+S"
        );
        assert!(!ctrl_s.matches(Hotkey::new(Key::S, HotkeyModifiers::NONE)));
        assert!(!ctrl_s.matches(Hotkey::new(Key::A, HotkeyModifiers::CTRL)));
    }

    #[test]
    fn defaults_are_the_documented_layout() {
        let config = HotkeysConfig::default();

        assert_eq!(
            config.binding(HotkeyCommand::Mute),
            Some(Hotkey::new(Key::M, HotkeyModifiers::NONE))
        );
        assert_eq!(
            config.binding(HotkeyCommand::HardReset),
            Some(Hotkey::new(Key::H, HotkeyModifiers::CTRL))
        );
        assert_eq!(
            config.binding(HotkeyCommand::SoftReset),
            Some(Hotkey::new(Key::F2, HotkeyModifiers::NONE))
        );
        assert_eq!(
            config.binding(HotkeyCommand::OpenInput),
            Some(Hotkey::new(Key::I, HotkeyModifiers::CTRL))
        );
        assert_eq!(
            config.binding(HotkeyCommand::OpenHotkeys),
            Some(Hotkey::new(Key::K, HotkeyModifiers::CTRL))
        );
        assert_eq!(
            config.binding(HotkeyCommand::Exit),
            Some(Hotkey::new(Key::Q, HotkeyModifiers::CTRL))
        );
    }

    #[test]
    fn persisted_command_names_are_stable_and_labels_are_translated() {
        let names: Vec<&str> = HotkeyCommand::ALL
            .iter()
            .map(|command| command.name())
            .collect();
        assert_eq!(
            names,
            [
                "Mute",
                "HardReset",
                "SoftReset",
                "OpenInput",
                "OpenHotkeys",
                "Exit"
            ],
            "hotkeys.json names are a file format"
        );
        for command in HotkeyCommand::ALL {
            assert_eq!(HotkeyCommand::from_name(command.name()), Some(command));
            // A missing catalog entry falls back to the key itself, so this
            // guards against a typo in the label key.
            assert!(
                !command.label().starts_with("hotkeys."),
                "no catalog entry for {}",
                command.name()
            );
        }
    }

    #[test]
    fn non_reset_commands_work_without_a_running_machine() {
        let config = HotkeysConfig::default();
        let ctrl_i = key_event(Key::I, HotkeyModifiers::CTRL, false);
        let ctrl_k = key_event(Key::K, HotkeyModifiers::CTRL, false);
        let ctrl_q = key_event(Key::Q, HotkeyModifiers::CTRL, false);

        assert_eq!(
            dispatch(&config, &[ctrl_i], false, false, |_| false),
            Some(HotkeyCommand::OpenInput)
        );
        assert_eq!(
            dispatch(&config, &[ctrl_k], false, false, |_| false),
            Some(HotkeyCommand::OpenHotkeys)
        );
        assert_eq!(
            dispatch(&config, &[ctrl_q], false, false, |_| false),
            Some(HotkeyCommand::Exit)
        );
    }

    #[test]
    fn dispatch_fires_a_bound_hotkey_once_on_a_real_press() {
        let config = HotkeysConfig::default();
        let press = key_event(Key::M, HotkeyModifiers::NONE, false);

        assert_eq!(
            dispatch(&config, &[press], false, false, |_| false),
            Some(HotkeyCommand::Mute)
        );
    }

    #[test]
    fn dispatch_ignores_os_key_repeats() {
        let config = HotkeysConfig::default();
        let repeat = key_event(Key::M, HotkeyModifiers::NONE, true);

        assert_eq!(dispatch(&config, &[repeat], false, false, |_| false), None);
    }

    #[test]
    fn dispatch_is_suppressed_while_a_config_window_or_capture_is_open() {
        let config = HotkeysConfig::default();
        let press = key_event(Key::M, HotkeyModifiers::NONE, false);

        assert_eq!(dispatch(&config, &[press], true, false, |_| false), None);
    }

    #[test]
    fn dispatch_matches_modifiers_exactly() {
        let config = HotkeysConfig::default();
        let ctrl_shift_h = key_event(
            Key::H,
            HotkeyModifiers {
                shift: true,
                ..HotkeyModifiers::CTRL
            },
            false,
        );

        assert_eq!(
            dispatch(&config, &[ctrl_shift_h], false, true, |_| false),
            None,
            "Ctrl+Shift+H must not fire the Ctrl+H hard reset"
        );
    }

    #[test]
    fn dispatch_skips_repeats_before_the_real_press() {
        let config = HotkeysConfig::default();
        let repeat = key_event(Key::M, HotkeyModifiers::NONE, true);
        let press = key_event(Key::M, HotkeyModifiers::NONE, false);

        assert_eq!(
            dispatch(&config, &[repeat, press], false, false, |_| false),
            Some(HotkeyCommand::Mute),
            "only the non-repeat press counts"
        );
    }

    #[test]
    fn dispatch_modified_press_fires_only_an_exact_hotkey() {
        let config = HotkeysConfig::default();
        let ctrl_m = key_event(Key::M, HotkeyModifiers::CTRL, false);
        let ctrl_q = key_event(Key::Q, HotkeyModifiers::CTRL, false);

        assert_eq!(
            dispatch(&config, &[ctrl_m], false, false, |_| false),
            None,
            "Ctrl+M matches no default hotkey"
        );
        assert_eq!(
            dispatch(&config, &[ctrl_q], false, false, |_| false),
            Some(HotkeyCommand::Exit)
        );
    }

    #[test]
    fn shift_counts_as_a_modifier_for_exact_matching() {
        let config = HotkeysConfig::default();
        let shift_m = key_event(
            Key::M,
            HotkeyModifiers {
                shift: true,
                ..HotkeyModifiers::NONE
            },
            false,
        );

        assert_eq!(
            dispatch(&config, &[shift_m], false, false, |_| false),
            None,
            "Shift+M must not fire the unmodified Mute"
        );
    }

    #[test]
    fn an_unmodified_hotkey_fires_when_no_controller_owns_the_key() {
        let config = HotkeysConfig::default();
        let press = key_event(Key::M, HotkeyModifiers::NONE, false);

        assert_eq!(
            dispatch(&config, &[press], false, false, |_| false),
            Some(HotkeyCommand::Mute)
        );
    }

    #[test]
    fn controller_ownership_blocks_only_unmodified_hotkeys() {
        let mut config = HotkeysConfig::default();
        config.set(
            HotkeyCommand::Mute,
            Some(Hotkey::new(Key::S, HotkeyModifiers::NONE)),
        );
        config.set(
            HotkeyCommand::Exit,
            Some(Hotkey::new(Key::S, HotkeyModifiers::CTRL)),
        );
        let plain_s = key_event(Key::S, HotkeyModifiers::NONE, false);
        let ctrl_s = key_event(Key::S, HotkeyModifiers::CTRL, false);
        let owns_s = |key: Key| key == Key::S;

        assert_eq!(
            dispatch(&config, &[plain_s], false, false, owns_s),
            None,
            "the controller wins an unmodified key"
        );
        assert_eq!(
            dispatch(&config, &[ctrl_s], false, false, owns_s),
            Some(HotkeyCommand::Exit),
            "a modified key bypasses the controller"
        );
    }

    #[test]
    fn reset_hotkeys_respect_running_state() {
        let config = HotkeysConfig::default();
        let ctrl_h = key_event(Key::H, HotkeyModifiers::CTRL, false);

        assert_eq!(
            dispatch(&config, std::slice::from_ref(&ctrl_h), false, false, |_| {
                false
            }),
            None,
            "no running machine, no reset"
        );
        assert_eq!(
            dispatch(&config, &[ctrl_h], false, true, |_| false),
            Some(HotkeyCommand::HardReset)
        );
    }

    #[test]
    fn an_unmodified_hotkey_owner_is_found_for_capture_conflicts() {
        let config = HotkeysConfig::default();

        assert_eq!(config.unmodified_owner(Key::M), Some(HotkeyCommand::Mute));
        assert_eq!(config.unmodified_owner(Key::Q), None, "Ctrl+Q is modified");
        assert_eq!(config.unmodified_owner(Key::S), None);
    }
}
