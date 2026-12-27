//! The front end's hotkeys: one keyboard shortcut per GUI command, their
//! defaults, persistence in the shared `settings.toml`, sanitizing and capture.
//!
//! The model is deliberately free of window state so the shortcut rules
//! (defaults, exact matching, conflicts) are unit-tested without an egui
//! context. A hotkey is an egui [`Key`] plus the raw Ctrl/Alt/Shift/Mac Cmd
//! flags; the derived `command` flag egui also reports is never persisted or
//! matched.

use std::collections::BTreeMap;
use std::path::PathBuf;

use eframe::egui::Key;
use rust_i18n::t;
use serde::Serialize;

use crate::config::{self, CommitOutcome, Store};

/// One GUI command a hotkey can run, in menu order.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub(crate) enum HotkeyCommand {
    Mute,
    PauseResume,
    HardReset,
    SoftReset,
    OpenInput,
    OpenHotkeys,
    Exit,
    Fullscreen,
    SaveState,
    LoadState,
    OpenRom,
}

impl HotkeyCommand {
    /// Every command in Hotkeys window row order (the order the spec lists
    /// them), not the top-level menu-bar layout. Order is load-bearing:
    /// sanitizing keeps the first command's duplicate shortcut.
    pub(crate) const ALL: [Self; 11] = [
        Self::Mute,
        Self::PauseResume,
        Self::HardReset,
        Self::SoftReset,
        Self::OpenInput,
        Self::OpenHotkeys,
        Self::Exit,
        Self::Fullscreen,
        // SaveState/LoadState joined last (#367) so duplicate sanitizing
        // keeps an older persisted binding over a new default on same key.
        Self::SaveState,
        Self::LoadState,
        // OpenRom joined last (#439) for the same reason.
        Self::OpenRom,
    ];

    /// Whether this command joined after existing settings files were
    /// written, so an absent row in a legacy file gains its default (and
    /// an explicit unbind persists as a keyless row). SaveState/LoadState
    /// (#367) and OpenRom (#439) are the only ones.
    const fn gains_default_when_absent(self) -> bool {
        matches!(self, Self::SaveState | Self::LoadState | Self::OpenRom)
    }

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
    /// name is a file format (`[hotkeys.<Name>]`): never translate it.
    fn texts(self) -> (&'static str, &'static str) {
        match self {
            Self::Mute => ("hotkeys.command.mute", "Mute"),
            Self::PauseResume => ("hotkeys.command.pause_resume", "PauseResume"),
            Self::HardReset => ("hotkeys.command.hard_reset", "HardReset"),
            Self::SoftReset => ("hotkeys.command.soft_reset", "SoftReset"),
            Self::OpenInput => ("hotkeys.command.open_input", "OpenInput"),
            Self::OpenHotkeys => ("hotkeys.command.open_hotkeys", "OpenHotkeys"),
            Self::Exit => ("hotkeys.command.exit", "Exit"),
            Self::Fullscreen => ("hotkeys.command.fullscreen", "Fullscreen"),
            Self::SaveState => ("hotkeys.command.save_state", "SaveState"),
            Self::LoadState => ("hotkeys.command.load_state", "LoadState"),
            Self::OpenRom => ("hotkeys.command.open_rom", "OpenRom"),
        }
    }

    /// The row label shown to the user, in the current interface language.
    pub(crate) fn label(self) -> String {
        t!(self.texts().0).to_string()
    }

    /// The stable name persisted as a `[hotkeys.<Name>]` table.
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
/// machine is unavailable, exactly like its disabled menu item; PauseResume
/// is unavailable exactly like its menu item (`can_toggle_pause`); SaveState
/// and LoadState consult the caller's session-derived `can_save_state` /
/// `can_load_state` (the `LoadState` policy, also behind the File items)
/// and never re-derive running/Rewind-Mode combinations here; every other
/// command works with or without a ROM.
/// The availability gates one hotkey pass consults, computed by the
/// caller from the session (which owns the save/load policy) so
/// dispatch never re-derives them.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct DispatchGates {
    /// A config window is open or a capture is armed: nothing fires.
    pub(crate) suppressed: bool,
    /// A machine is running (gates the resets, like their menu items).
    pub(crate) running: bool,
    /// PauseResume may act (`LoadState::can_toggle_pause`).
    pub(crate) can_toggle_pause: bool,
    /// SaveState may act (`LoadState::can_save_state`).
    pub(crate) can_save_state: bool,
    /// LoadState may act (`LoadState::can_load_state`).
    pub(crate) can_load_state: bool,
}

pub(crate) fn dispatch(
    config: &HotkeysConfig,
    events: &[eframe::egui::Event],
    gates: DispatchGates,
    controller_owns: impl Fn(Key) -> bool,
) -> Option<HotkeyCommand> {
    if gates.suppressed {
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
            HotkeyCommand::HardReset | HotkeyCommand::SoftReset if !gates.running => None,
            HotkeyCommand::PauseResume if !gates.can_toggle_pause => None,
            HotkeyCommand::SaveState if !gates.can_save_state => None,
            HotkeyCommand::LoadState if !gates.can_load_state => None,
            command => Some(command),
        }
    })
}

/// The persisted hotkey configuration: one binding slot per
/// [`HotkeyCommand`]. `store` is where mutations write; it is not part of the
/// file.
#[derive(Debug, Clone)]
pub(crate) struct HotkeysConfig {
    bindings: [Option<Hotkey>; HotkeyCommand::COUNT],
    /// The outcome of the last commit, for the capture path whose result
    /// type stays [`HotkeyCaptureResult`].
    last_commit: CommitOutcome,
    /// Where mutations persist; an empty store keeps the configuration in
    /// memory only.
    store: Store,
}

impl Default for HotkeysConfig {
    fn default() -> Self {
        let mut bindings = [None; HotkeyCommand::COUNT];
        bindings[HotkeyCommand::Mute.index()] = Some(Hotkey::new(Key::M, HotkeyModifiers::NONE));
        bindings[HotkeyCommand::PauseResume.index()] =
            Some(Hotkey::new(Key::F5, HotkeyModifiers::NONE));
        bindings[HotkeyCommand::HardReset.index()] =
            Some(Hotkey::new(Key::H, HotkeyModifiers::CTRL));
        bindings[HotkeyCommand::SoftReset.index()] =
            Some(Hotkey::new(Key::F2, HotkeyModifiers::NONE));
        bindings[HotkeyCommand::OpenInput.index()] =
            Some(Hotkey::new(Key::I, HotkeyModifiers::CTRL));
        bindings[HotkeyCommand::OpenHotkeys.index()] =
            Some(Hotkey::new(Key::K, HotkeyModifiers::CTRL));
        bindings[HotkeyCommand::Exit.index()] = Some(Hotkey::new(Key::Q, HotkeyModifiers::CTRL));
        bindings[HotkeyCommand::Fullscreen.index()] =
            Some(Hotkey::new(Key::F11, HotkeyModifiers::NONE));
        bindings[HotkeyCommand::SaveState.index()] =
            Some(Hotkey::new(Key::S, HotkeyModifiers::CTRL));
        bindings[HotkeyCommand::LoadState.index()] =
            Some(Hotkey::new(Key::L, HotkeyModifiers::CTRL));
        bindings[HotkeyCommand::OpenRom.index()] = Some(Hotkey::new(Key::O, HotkeyModifiers::CTRL));
        Self {
            bindings,
            last_commit: CommitOutcome::Persisted,
            store: Store::default(),
        }
    }
}

impl HotkeysConfig {
    /// The shortcut bound to `command`, if any.
    pub(crate) fn binding(&self, command: HotkeyCommand) -> Option<Hotkey> {
        self.bindings[command.index()]
    }

    /// Load `[hotkeys]` from the shared settings file, falling back to
    /// defaults.
    pub(crate) fn load() -> Self {
        Self::load_from(config::settings_path())
    }

    /// The test seam behind [`Self::load`].
    ///
    /// A missing file or section yields the documented defaults. Once the
    /// section exists it is the whole truth for the commands it predates:
    /// a command without a table is unbound (that is how an unbind persists),
    /// and an unknown command name or malformed row only unbinds its own
    /// row. SaveState/LoadState (#367) and OpenRom (#439) are the exception:
    /// they joined after existing files were written, so an absent row there
    /// gains its Ctrl-S / Ctrl-L / Ctrl-O default unless a persisted binding
    /// already owns that key — a persisted binding always wins over the new
    /// default. An explicit
    /// unbind of either persists as a present-but-keyless row (see `save`),
    /// so migration never resurrects it; a wholly empty section stays the
    /// explicit all-unbound statement it was before. The store is kept so
    /// the next mutation repairs the file.
    pub(crate) fn load_from(store: Option<PathBuf>) -> Self {
        let store = Store::at(store);
        let Some(saved) = store
            .read_section::<BTreeMap<String, serde_json::Value>>(&["hotkeys"], "hotkeys config")
        else {
            return Self {
                store,
                ..Self::default()
            };
        };
        let mut config = Self {
            bindings: [None; HotkeyCommand::COUNT],
            last_commit: CommitOutcome::Persisted,
            store,
        };
        let section_had_rows = !saved.is_empty();
        let mut present: Vec<HotkeyCommand> = Vec::new();
        for (name, row) in saved {
            let Some(command) = HotkeyCommand::from_name(&name) else {
                continue;
            };
            present.push(command);
            config.bindings[command.index()] = hotkey_from_row(&row);
        }
        config.sanitize();
        for command in HotkeyCommand::ALL {
            if !command.gains_default_when_absent() {
                continue;
            }
            if !section_had_rows || present.contains(&command) {
                continue;
            }
            let default = HotkeysConfig::default().binding(command);
            if default.is_some_and(|shortcut| config.owner(shortcut).is_none()) {
                config.bindings[command.index()] = default;
            }
        }
        config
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

    /// Bind (or unbind with `None`) one command as one commit and
    /// report the outcome. Binding the current shortcut is `Unchanged`.
    pub(crate) fn set(&mut self, command: HotkeyCommand, hotkey: Option<Hotkey>) -> CommitOutcome {
        if self.bindings[command.index()] == hotkey {
            self.last_commit = CommitOutcome::Unchanged;
            return CommitOutcome::Unchanged;
        }
        self.bindings[command.index()] = hotkey;
        self.commit()
    }

    /// The outcome of the most recent commit through the capture path.
    pub(crate) fn last_commit(&self) -> &CommitOutcome {
        &self.last_commit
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

    /// Unbind one command as one commit.
    pub(crate) fn clear(&mut self, command: HotkeyCommand) -> CommitOutcome {
        self.set(command, None)
    }

    /// Restore the documented defaults as one commit.
    pub(crate) fn reset_defaults(&mut self) -> CommitOutcome {
        let defaults = Self::default().bindings;
        if self.bindings == defaults {
            self.last_commit = CommitOutcome::Unchanged;
            return CommitOutcome::Unchanged;
        }
        self.bindings = defaults;
        self.commit()
    }

    /// Write the configuration back to `[hotkeys]`. Every bound command is
    /// written, and every flag (or whole row) that is no longer set is
    /// removed, so only true flags remain and an unbound command leaves no
    /// row — except unbound SaveState/LoadState/OpenRom, which keep a
    /// present row with an empty `key=` so a later load does not mistake the
    /// explicit unbind for a legacy file predating those commands and
    /// resurrect the Ctrl-S/Ctrl-L/Ctrl-O default (see `load_from`).
    fn commit(&mut self) -> CommitOutcome {
        let mut bound = BTreeMap::new();
        let mut remove = Vec::new();
        for command in HotkeyCommand::ALL {
            let name = command.name();
            match self.bindings[command.index()] {
                Some(hotkey) => {
                    bound.insert(name, HotkeyRow::from(hotkey));
                    for (flag, set) in [
                        ("ctrl", hotkey.modifiers.ctrl),
                        ("alt", hotkey.modifiers.alt),
                        ("shift", hotkey.modifiers.shift),
                        ("mac_cmd", hotkey.modifiers.mac_cmd),
                    ] {
                        if !set {
                            remove.push([name, flag]);
                        }
                    }
                }
                None if command.gains_default_when_absent() => {
                    bound.insert(
                        name,
                        HotkeyRow {
                            key: "",
                            ctrl: false,
                            alt: false,
                            shift: false,
                            mac_cmd: false,
                        },
                    );
                    remove.extend(["ctrl", "alt", "shift", "mac_cmd"].map(|leaf| [name, leaf]));
                }
                None => {
                    remove.extend(
                        ["key", "ctrl", "alt", "shift", "mac_cmd"].map(|leaf| [name, leaf]),
                    );
                }
            }
        }
        let remove: Vec<&[&str]> = remove.iter().map(|path| path.as_slice()).collect();
        let outcome =
            self.store
                .commit_section_removing(&["hotkeys"], &bound, &remove, "hotkeys config");
        self.last_commit = outcome.clone();
        outcome
    }
}

/// Two configs are equal when their persisted contents are: the store path
/// is where they live, not what they mean.
impl PartialEq for HotkeysConfig {
    fn eq(&self, other: &Self) -> bool {
        self.bindings == other.bindings
    }
}

impl Eq for HotkeysConfig {}

/// One persisted `[hotkeys.<Command>]` row: the key name plus only the
/// modifier flags that are set.
#[derive(Serialize)]
struct HotkeyRow {
    key: &'static str,
    #[serde(skip_serializing_if = "is_false")]
    ctrl: bool,
    #[serde(skip_serializing_if = "is_false")]
    alt: bool,
    #[serde(skip_serializing_if = "is_false")]
    shift: bool,
    #[serde(skip_serializing_if = "is_false")]
    mac_cmd: bool,
}

impl From<Hotkey> for HotkeyRow {
    fn from(hotkey: Hotkey) -> Self {
        Self {
            key: hotkey.key.name(),
            ctrl: hotkey.modifiers.ctrl,
            alt: hotkey.modifiers.alt,
            shift: hotkey.modifiers.shift,
            mac_cmd: hotkey.modifiers.mac_cmd,
        }
    }
}

fn is_false(flag: &bool) -> bool {
    !*flag
}

/// One row back to a binding, degrading instead of failing: a non-table row,
/// a missing or unknown key name unbinds the row, and a non-boolean flag counts
/// as false. Only the raw modifier flags are read; egui's derived `command`
/// flag is never persisted.
fn hotkey_from_row(row: &serde_json::Value) -> Option<Hotkey> {
    let object = row.as_object()?;
    let key = object.get("key")?.as_str().and_then(Key::from_name)?;
    Some(Hotkey::new(
        key,
        HotkeyModifiers {
            ctrl: flag(object, "ctrl"),
            alt: flag(object, "alt"),
            shift: flag(object, "shift"),
            mac_cmd: flag(object, "mac_cmd"),
        },
    ))
}

fn flag(object: &serde_json::Map<String, serde_json::Value>, name: &str) -> bool {
    object
        .get(name)
        .and_then(|value| value.as_bool())
        .unwrap_or(false)
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::path::Path;

    /// A unique settings file under the temp dir, cleaned by the caller.
    fn temp_store(tag: &str) -> PathBuf {
        std::env::temp_dir()
            .join(format!("nes_gui_hotkeys_{}_{tag}", std::process::id()))
            .join(config::SETTINGS_FILE)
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
    fn settings_round_trips_through_the_store() {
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
        let store = write_store("corrupt", "[hotkeys\nkey = \"M\"\n");

        let config = HotkeysConfig::load_from(Some(store.clone()));

        assert_eq!(config, HotkeysConfig::default());
        cleanup(&store);
    }

    #[test]
    fn an_unknown_command_name_is_ignored_and_other_rows_still_load() {
        let store = write_store(
            "unknown_command",
            r#"[hotkeys.Mute]
key = "M"

[hotkeys.NotACommand]
key = "X"

[hotkeys.Exit]
key = "Q"
ctrl = true
"#,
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
        assert_eq!(config.binding(HotkeyCommand::SoftReset), None);
        cleanup(&store);
    }

    #[test]
    fn a_malformed_row_does_not_fail_the_whole_section() {
        let store = write_store(
            "malformed_row",
            r#"[hotkeys]
Mute = "not a table"

[hotkeys.Exit]
key = "Q"
"#,
        );

        let config = HotkeysConfig::load_from(Some(store.clone()));

        assert_eq!(config.binding(HotkeyCommand::Mute), None);
        assert_eq!(
            config.binding(HotkeyCommand::Exit),
            Some(Hotkey::new(Key::Q, HotkeyModifiers::NONE))
        );
        cleanup(&store);
    }

    #[test]
    fn an_unknown_key_name_degrades_that_row_to_unbound() {
        let store = write_store(
            "unknown_key",
            r#"[hotkeys.Mute]
key = "NotAKey"
ctrl = true

[hotkeys.SoftReset]
key = "F2"
shift = "yes"
"#,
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
    fn an_empty_section_means_every_command_is_unbound() {
        let store = write_store("empty_section", "[hotkeys]\n");

        let config = HotkeysConfig::load_from(Some(store.clone()));

        for command in HotkeyCommand::ALL {
            assert_eq!(config.binding(command), None, "{command:?}");
        }
        cleanup(&store);
    }

    #[test]
    fn sanitize_clears_escape_and_keeps_the_first_duplicate_in_menu_order() {
        let store = write_store(
            "sanitize",
            r#"[hotkeys.Mute]
key = "Escape"

[hotkeys.HardReset]
key = "H"
ctrl = true

[hotkeys.SoftReset]
key = "H"
ctrl = true

[hotkeys.OpenInput]
key = "H"
ctrl = true
shift = true

[hotkeys.OpenHotkeys]
key = "H"
ctrl = true
shift = true

[hotkeys.Exit]
key = "Q"
ctrl = true
"#,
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
    fn only_true_modifier_flags_are_persisted() {
        let store = temp_store("flags");
        let mut config = HotkeysConfig::load_from(Some(store.clone()));
        config.set(
            HotkeyCommand::Mute,
            Some(Hotkey::new(
                Key::J,
                HotkeyModifiers {
                    alt: true,
                    ..HotkeyModifiers::NONE
                },
            )),
        );

        let body = std::fs::read_to_string(&store).unwrap();
        let document: toml_edit::DocumentMut = body.parse().unwrap();
        let mute = document["hotkeys"]["Mute"].as_table().unwrap();
        assert_eq!(mute["key"].as_str(), Some("J"), "{body}");
        assert_eq!(mute["alt"].as_bool(), Some(true), "{body}");
        for flag in ["ctrl", "shift", "mac_cmd"] {
            assert!(mute.get(flag).is_none(), "{flag} written as false: {body}");
        }
        cleanup(&store);
    }

    #[test]
    fn unbound_commands_are_omitted() {
        let store = temp_store("unbound");
        let mut config = HotkeysConfig::load_from(Some(store.clone()));
        config.clear(HotkeyCommand::Mute);

        let body = std::fs::read_to_string(&store).unwrap();
        let document: toml_edit::DocumentMut = body.parse().unwrap();
        assert!(document["hotkeys"].get("Mute").is_none(), "{body}");
        assert!(document["hotkeys"].get("Exit").is_some(), "{body}");
        cleanup(&store);
    }

    #[test]
    fn unbinding_every_command_persists_as_an_empty_section() {
        let store = temp_store("all_unbound");
        let mut config = HotkeysConfig::load_from(Some(store.clone()));
        for command in HotkeyCommand::ALL {
            config.clear(command);
        }

        let body = std::fs::read_to_string(&store).unwrap();
        let document: toml_edit::DocumentMut = body.parse().unwrap();
        assert!(document.get("hotkeys").is_some(), "{body}");

        let reloaded = HotkeysConfig::load_from(Some(store.clone()));
        for command in HotkeyCommand::ALL {
            assert_eq!(reloaded.binding(command), None, "{command:?}");
        }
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
    fn hotkeys_json_is_not_read() {
        let store = temp_store("legacy");
        std::fs::create_dir_all(store.parent().unwrap()).unwrap();
        std::fs::write(
            store.parent().unwrap().join("hotkeys.json"),
            r#"{"version":1,"hotkeys":[{"command":"Mute","key":"M"}]}"#,
        )
        .unwrap();

        let config = HotkeysConfig::load_from(Some(store.clone()));

        assert_eq!(config, HotkeysConfig::default());
        cleanup(&store);
    }

    #[test]
    fn a_hotkey_save_keeps_other_sections_comments_and_unknown_keys() {
        let store = write_store(
            "preserve",
            r#"# my settings

[font]
size = 12.0 # big

[language]
tag = "en"

[hotkeys.FutureCommand]
key = "X"
note = "keep"

[hotkeys.Mute]
key = "M" # mute key
future = "keep"

[audio]
gain = 0.5
"#,
        );
        let mut config = HotkeysConfig::load_from(Some(store.clone()));

        config.set(
            HotkeyCommand::Mute,
            Some(Hotkey::new(Key::J, HotkeyModifiers::NONE)),
        );

        let body = std::fs::read_to_string(&store).unwrap();
        for kept in [
            "# my settings",
            "size = 12.0 # big",
            "[language]",
            "tag = \"en\"",
            "[hotkeys.FutureCommand]",
            "note = \"keep\"",
            "[hotkeys.Mute]",
            "future = \"keep\"",
            "[audio]",
            "gain = 0.5",
        ] {
            assert!(body.contains(kept), "{kept:?} lost from:\n{body}");
        }
        assert!(body.contains("key = \"J\""), "{body}");
        cleanup(&store);
    }

    #[test]
    fn a_language_save_does_not_disturb_hotkeys() {
        let store = write_store("isolation", "[hotkeys.Mute]\nkey = \"M\"\n");
        let tag = std::collections::BTreeMap::from([("tag", "zh-CN")]);

        Store::at(Some(store.clone())).update_section(&["language"], &tag, "language config");

        let config = HotkeysConfig::load_from(Some(store.clone()));
        assert_eq!(
            config.binding(HotkeyCommand::Mute),
            Some(Hotkey::new(Key::M, HotkeyModifiers::NONE))
        );
        let body = std::fs::read_to_string(&store).unwrap();
        assert!(body.contains("[language]"), "{body}");
        cleanup(&store);
    }

    #[test]
    fn a_refused_save_still_applies_in_memory() {
        let broken = "# keep my notes\n[hotkeys\nkey = \"M\"\n";
        let store = write_store("refused", broken);
        let mut config = HotkeysConfig::load_from(Some(store.clone()));

        config.set(
            HotkeyCommand::Mute,
            Some(Hotkey::new(Key::J, HotkeyModifiers::NONE)),
        );

        assert_eq!(
            config.binding(HotkeyCommand::Mute),
            Some(Hotkey::new(Key::J, HotkeyModifiers::NONE))
        );
        assert_eq!(
            std::fs::read_to_string(&store).unwrap(),
            broken,
            "an unparseable file is never overwritten"
        );
        assert_eq!(
            HotkeysConfig::load_from(Some(store.clone())),
            HotkeysConfig::default()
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
            config.binding(HotkeyCommand::PauseResume),
            Some(Hotkey::new(Key::F5, HotkeyModifiers::NONE)),
            "F5 with no modifiers is the documented Pause/Resume default"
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
        assert_eq!(
            config.binding(HotkeyCommand::Fullscreen),
            Some(Hotkey::new(Key::F11, HotkeyModifiers::NONE)),
            "F11 is the documented Fullscreen default"
        );
        assert_eq!(
            config.binding(HotkeyCommand::SaveState),
            Some(Hotkey::new(Key::S, HotkeyModifiers::CTRL)),
            "Ctrl+S is the documented Save State default"
        );
        assert_eq!(
            config.binding(HotkeyCommand::LoadState),
            Some(Hotkey::new(Key::L, HotkeyModifiers::CTRL)),
            "Ctrl+L is the documented Load State default"
        );
        assert_eq!(
            config.binding(HotkeyCommand::OpenRom),
            Some(Hotkey::new(Key::O, HotkeyModifiers::CTRL)),
            "Ctrl+O is the documented Open default"
        );
    }

    #[test]
    fn fullscreen_binding_round_trips_through_the_store() {
        let store = temp_store("fullscreen_roundtrip");
        let mut config = HotkeysConfig::load_from(Some(store.clone()));
        config.set(
            HotkeyCommand::Fullscreen,
            Some(Hotkey::new(
                Key::F10,
                HotkeyModifiers {
                    alt: true,
                    ..HotkeyModifiers::NONE
                },
            )),
        );

        let reloaded = HotkeysConfig::load_from(Some(store.clone()));

        assert_eq!(
            reloaded.binding(HotkeyCommand::Fullscreen),
            Some(Hotkey::new(
                Key::F10,
                HotkeyModifiers {
                    alt: true,
                    ..HotkeyModifiers::NONE
                }
            ))
        );
        cleanup(&store);
    }

    #[test]
    fn pause_resume_binding_round_trips_through_the_store() {
        let store = temp_store("pause_resume_roundtrip");
        let mut config = HotkeysConfig::load_from(Some(store.clone()));
        config.set(
            HotkeyCommand::PauseResume,
            Some(Hotkey::new(
                Key::F9,
                HotkeyModifiers {
                    alt: true,
                    ..HotkeyModifiers::NONE
                },
            )),
        );

        let reloaded = HotkeysConfig::load_from(Some(store.clone()));

        assert_eq!(
            reloaded.binding(HotkeyCommand::PauseResume),
            Some(Hotkey::new(
                Key::F9,
                HotkeyModifiers {
                    alt: true,
                    ..HotkeyModifiers::NONE
                }
            ))
        );
        cleanup(&store);
    }

    #[test]
    fn pause_resume_defaults_on_a_fresh_or_legacy_file_without_a_hotkeys_section() {
        // No file at all.
        let fresh = HotkeysConfig::load_from(Some(temp_store("pause_resume_fresh")));
        assert_eq!(
            fresh.binding(HotkeyCommand::PauseResume),
            Some(Hotkey::new(Key::F5, HotkeyModifiers::NONE))
        );

        // A legacy file that predates the hotkeys section: defaults apply.
        let store = write_store("pause_resume_legacy", "[font]\nsize = 12.0\n");
        let legacy = HotkeysConfig::load_from(Some(store.clone()));
        assert_eq!(
            legacy.binding(HotkeyCommand::PauseResume),
            Some(Hotkey::new(Key::F5, HotkeyModifiers::NONE))
        );
        cleanup(&store);
    }

    #[test]
    fn pause_resume_explicit_unbind_persists_once_a_hotkeys_section_exists() {
        let store = temp_store("pause_resume_unbind");
        let mut config = HotkeysConfig::load_from(Some(store.clone()));
        config.clear(HotkeyCommand::PauseResume);

        let body = std::fs::read_to_string(&store).unwrap();
        let document: toml_edit::DocumentMut = body.parse().unwrap();
        assert!(
            document["hotkeys"].get("PauseResume").is_none(),
            "an unbound command leaves no row: {body}"
        );

        let reloaded = HotkeysConfig::load_from(Some(store.clone()));
        assert_eq!(
            reloaded.binding(HotkeyCommand::PauseResume),
            None,
            "the section exists, so a missing row means explicitly unbound"
        );
        cleanup(&store);
    }

    #[test]
    fn a_hotkeys_section_without_a_pause_resume_row_loads_it_unbound() {
        let store = write_store("pause_resume_missing_row", "[hotkeys.Mute]\nkey = \"M\"\n");

        let config = HotkeysConfig::load_from(Some(store.clone()));

        assert_eq!(config.binding(HotkeyCommand::PauseResume), None);
        cleanup(&store);
    }

    #[test]
    fn save_and_load_state_gain_defaults_in_a_legacy_hotkeys_section_when_the_keys_are_free() {
        // A file written before SaveState/LoadState existed: the section is
        // present but the new rows are absent and Ctrl-S/Ctrl-L are free, so
        // the new defaults apply. Older commands keep missing-row meaning.
        let store = write_store("save_load_legacy_free", "[hotkeys.Mute]\nkey = \"M\"\n");
        let config = HotkeysConfig::load_from(Some(store.clone()));
        assert_eq!(
            config.binding(HotkeyCommand::SaveState),
            Some(Hotkey::new(Key::S, HotkeyModifiers::CTRL))
        );
        assert_eq!(
            config.binding(HotkeyCommand::LoadState),
            Some(Hotkey::new(Key::L, HotkeyModifiers::CTRL))
        );
        assert_eq!(
            config.binding(HotkeyCommand::PauseResume),
            None,
            "migration is scoped to the new save-state commands"
        );
        cleanup(&store);
    }

    #[test]
    fn a_persisted_ctrl_s_binding_wins_over_the_save_state_default() {
        // Exit already owns Ctrl-S in a pre-SaveState file: the new default
        // must not steal it, while the still-free Load State default applies.
        let store = write_store(
            "save_load_legacy_owned",
            "[hotkeys.Exit]\nkey = \"S\"\nctrl = true\n",
        );
        let config = HotkeysConfig::load_from(Some(store.clone()));
        assert_eq!(
            config.binding(HotkeyCommand::Exit),
            Some(Hotkey::new(Key::S, HotkeyModifiers::CTRL))
        );
        assert_eq!(
            config.binding(HotkeyCommand::SaveState),
            None,
            "the persisted binding wins over the new default"
        );
        assert_eq!(
            config.binding(HotkeyCommand::LoadState),
            Some(Hotkey::new(Key::L, HotkeyModifiers::CTRL))
        );
        cleanup(&store);
    }

    #[test]
    fn a_persisted_ctrl_l_binding_wins_over_the_load_state_default() {
        let store = write_store(
            "load_state_legacy_owned",
            "[hotkeys.Mute]\nkey = \"L\"\nctrl = true\n",
        );
        let config = HotkeysConfig::load_from(Some(store.clone()));
        assert_eq!(
            config.binding(HotkeyCommand::Mute),
            Some(Hotkey::new(Key::L, HotkeyModifiers::CTRL))
        );
        assert_eq!(config.binding(HotkeyCommand::LoadState), None);
        assert_eq!(
            config.binding(HotkeyCommand::SaveState),
            Some(Hotkey::new(Key::S, HotkeyModifiers::CTRL))
        );
        cleanup(&store);
    }

    #[test]
    fn duplicate_ctrl_s_rows_keep_the_older_persisted_command() {
        // A hand-edited file binding both Exit and SaveState to Ctrl-S:
        // SaveState is last in ALL order, so sanitizing clears the new row.
        let store = write_store(
            "save_state_duplicate_ctrl_s",
            "[hotkeys.Exit]\nkey = \"S\"\nctrl = true\n\n[hotkeys.SaveState]\nkey = \"S\"\nctrl = true\n",
        );
        let config = HotkeysConfig::load_from(Some(store.clone()));
        assert_eq!(
            config.binding(HotkeyCommand::Exit),
            Some(Hotkey::new(Key::S, HotkeyModifiers::CTRL))
        );
        assert_eq!(config.binding(HotkeyCommand::SaveState), None);
        cleanup(&store);
    }

    #[test]
    fn save_and_load_state_explicit_unbinds_persist_without_resurrecting_defaults() {
        let store = temp_store("save_load_unbind");
        let mut config = HotkeysConfig::load_from(Some(store.clone()));
        config.clear(HotkeyCommand::SaveState);
        config.clear(HotkeyCommand::LoadState);

        let reloaded = HotkeysConfig::load_from(Some(store.clone()));
        assert_eq!(
            reloaded.binding(HotkeyCommand::SaveState),
            None,
            "an explicit unbind must not be migrated back to Ctrl-S"
        );
        assert_eq!(
            reloaded.binding(HotkeyCommand::LoadState),
            None,
            "an explicit unbind must not be migrated back to Ctrl-L"
        );
        cleanup(&store);
    }

    #[test]
    fn save_and_load_state_bindings_round_trip_through_the_store() {
        let store = temp_store("save_load_roundtrip");
        let mut config = HotkeysConfig::load_from(Some(store.clone()));
        config.set(
            HotkeyCommand::SaveState,
            Some(Hotkey::new(
                Key::S,
                HotkeyModifiers {
                    alt: true,
                    ..HotkeyModifiers::NONE
                },
            )),
        );
        config.set(
            HotkeyCommand::LoadState,
            Some(Hotkey::new(Key::F7, HotkeyModifiers::NONE)),
        );

        let reloaded = HotkeysConfig::load_from(Some(store.clone()));
        assert_eq!(
            reloaded.binding(HotkeyCommand::SaveState),
            Some(Hotkey::new(
                Key::S,
                HotkeyModifiers {
                    alt: true,
                    ..HotkeyModifiers::NONE
                }
            ))
        );
        assert_eq!(
            reloaded.binding(HotkeyCommand::LoadState),
            Some(Hotkey::new(Key::F7, HotkeyModifiers::NONE))
        );
        cleanup(&store);
    }

    #[test]
    fn open_rom_gains_ctrl_o_default_in_a_legacy_hotkeys_section_when_the_key_is_free() {
        let store = write_store("open_rom_legacy_free", "[hotkeys.Mute]\nkey = \"M\"\n");
        let config = HotkeysConfig::load_from(Some(store.clone()));
        assert_eq!(
            config.binding(HotkeyCommand::OpenRom),
            Some(Hotkey::new(Key::O, HotkeyModifiers::CTRL))
        );
        cleanup(&store);
    }

    #[test]
    fn a_persisted_ctrl_o_binding_wins_over_the_open_rom_default() {
        let store = write_store(
            "open_rom_legacy_owned",
            "[hotkeys.Exit]\nkey = \"O\"\nctrl = true\n",
        );
        let config = HotkeysConfig::load_from(Some(store.clone()));
        assert_eq!(
            config.binding(HotkeyCommand::Exit),
            Some(Hotkey::new(Key::O, HotkeyModifiers::CTRL))
        );
        assert_eq!(
            config.binding(HotkeyCommand::OpenRom),
            None,
            "the persisted binding wins over the new default"
        );
        cleanup(&store);
    }

    #[test]
    fn duplicate_ctrl_o_rows_keep_the_older_persisted_command() {
        let store = write_store(
            "open_rom_duplicate_ctrl_o",
            "[hotkeys.Exit]\nkey = \"O\"\nctrl = true\n\n[hotkeys.OpenRom]\nkey = \"O\"\nctrl = true\n",
        );
        let config = HotkeysConfig::load_from(Some(store.clone()));
        assert_eq!(
            config.binding(HotkeyCommand::Exit),
            Some(Hotkey::new(Key::O, HotkeyModifiers::CTRL))
        );
        assert_eq!(config.binding(HotkeyCommand::OpenRom), None);
        cleanup(&store);
    }

    #[test]
    fn open_rom_explicit_unbind_persists_without_resurrecting_the_default() {
        let store = temp_store("open_rom_unbind");
        let mut config = HotkeysConfig::load_from(Some(store.clone()));
        config.clear(HotkeyCommand::OpenRom);

        let body = std::fs::read_to_string(&store).unwrap();
        assert!(
            body.contains("[hotkeys.OpenRom]") && body.contains("key = \"\""),
            "explicit unbind keeps a present keyless row: {body}"
        );
        let reloaded = HotkeysConfig::load_from(Some(store.clone()));
        assert_eq!(
            reloaded.binding(HotkeyCommand::OpenRom),
            None,
            "an explicit unbind must not be migrated back to Ctrl+O"
        );
        cleanup(&store);
    }

    #[test]
    fn open_rom_binding_round_trips_through_the_store() {
        let store = temp_store("open_rom_roundtrip");
        let mut config = HotkeysConfig::load_from(Some(store.clone()));
        config.set(
            HotkeyCommand::OpenRom,
            Some(Hotkey::new(
                Key::O,
                HotkeyModifiers {
                    alt: true,
                    ..HotkeyModifiers::NONE
                },
            )),
        );

        let reloaded = HotkeysConfig::load_from(Some(store.clone()));
        assert_eq!(
            reloaded.binding(HotkeyCommand::OpenRom),
            Some(Hotkey::new(
                Key::O,
                HotkeyModifiers {
                    alt: true,
                    ..HotkeyModifiers::NONE
                }
            ))
        );
        cleanup(&store);
    }

    #[test]
    fn open_rom_hotkey_fires_without_any_session_gate() {
        // No new dispatch gate: OpenRom fires with no ROM (every session
        // gate closed), and with a machine running, exactly like File >
        // Open; repeats, suppression and inexact modifiers still refuse.
        let config = HotkeysConfig::default();
        let press = key_event(Key::O, HotkeyModifiers::CTRL, false);
        let repeat = key_event(Key::O, HotkeyModifiers::CTRL, true);
        let ctrl_shift_o = key_event(
            Key::O,
            HotkeyModifiers {
                shift: true,
                ..HotkeyModifiers::CTRL
            },
            false,
        );
        let no_gates = DispatchGates {
            suppressed: false,
            running: false,
            can_toggle_pause: false,
            can_save_state: false,
            can_load_state: false,
        };

        assert_eq!(
            dispatch(&config, std::slice::from_ref(&press), no_gates, |_| false),
            Some(HotkeyCommand::OpenRom),
            "Ctrl+O fires with no ROM loaded"
        );
        assert_eq!(
            dispatch(
                &config,
                std::slice::from_ref(&press),
                DispatchGates {
                    running: true,
                    ..no_gates
                },
                |_| false
            ),
            Some(HotkeyCommand::OpenRom),
            "and with a running machine"
        );
        assert_eq!(
            dispatch(&config, &[repeat], no_gates, |_| false),
            None,
            "OS key repeats never fire"
        );
        assert_eq!(
            dispatch(
                &config,
                std::slice::from_ref(&press),
                DispatchGates {
                    suppressed: true,
                    ..no_gates
                },
                |_| false
            ),
            None,
            "suppressed while a config window is open or a capture is armed"
        );
        assert_eq!(
            dispatch(&config, &[ctrl_shift_o], no_gates, |_| false),
            None,
            "Ctrl+Shift+O must not fire the Ctrl+O default"
        );
    }

    #[test]
    fn sanitize_keeps_pause_resume_in_control_group_order() {
        // Mute precedes PauseResume: a shared F5 stays with Mute and the
        // later PauseResume row is cleared.
        let store = write_store(
            "pause_resume_sanitize_earlier",
            "[hotkeys.Mute]\nkey = \"F5\"\n\n[hotkeys.PauseResume]\nkey = \"F5\"\n",
        );
        let config = HotkeysConfig::load_from(Some(store.clone()));
        assert_eq!(
            config.binding(HotkeyCommand::Mute),
            Some(Hotkey::new(Key::F5, HotkeyModifiers::NONE))
        );
        assert_eq!(config.binding(HotkeyCommand::PauseResume), None);
        cleanup(&store);

        // PauseResume precedes HardReset: a shared F5 stays with
        // PauseResume and the later HardReset row is cleared.
        let store = write_store(
            "pause_resume_sanitize_later",
            "[hotkeys.PauseResume]\nkey = \"F5\"\n\n[hotkeys.HardReset]\nkey = \"F5\"\n",
        );
        let config = HotkeysConfig::load_from(Some(store.clone()));
        assert_eq!(
            config.binding(HotkeyCommand::PauseResume),
            Some(Hotkey::new(Key::F5, HotkeyModifiers::NONE))
        );
        assert_eq!(config.binding(HotkeyCommand::HardReset), None);
        cleanup(&store);
    }

    #[test]
    fn sanitize_strips_escape_from_fullscreen() {
        let store = write_store(
            "fullscreen_escape",
            "[hotkeys.Fullscreen]\nkey = \"Escape\"\n",
        );

        let config = HotkeysConfig::load_from(Some(store.clone()));

        assert_eq!(config.binding(HotkeyCommand::Fullscreen), None);
        cleanup(&store);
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
                "PauseResume",
                "HardReset",
                "SoftReset",
                "OpenInput",
                "OpenHotkeys",
                "Exit",
                "Fullscreen",
                "SaveState",
                "LoadState",
                "OpenRom"
            ],
            "the [hotkeys.<Name>] names are a file format"
        );
        assert_eq!(HotkeyCommand::OpenRom.label(), "Open");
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
            dispatch(
                &config,
                &[ctrl_i],
                DispatchGates {
                    suppressed: false,
                    running: false,
                    can_toggle_pause: false,
                    can_save_state: false,
                    can_load_state: true
                },
                |_| { false }
            ),
            Some(HotkeyCommand::OpenInput)
        );
        assert_eq!(
            dispatch(
                &config,
                &[ctrl_k],
                DispatchGates {
                    suppressed: false,
                    running: false,
                    can_toggle_pause: false,
                    can_save_state: false,
                    can_load_state: true
                },
                |_| { false }
            ),
            Some(HotkeyCommand::OpenHotkeys)
        );
        assert_eq!(
            dispatch(
                &config,
                &[ctrl_q],
                DispatchGates {
                    suppressed: false,
                    running: false,
                    can_toggle_pause: false,
                    can_save_state: false,
                    can_load_state: true
                },
                |_| { false }
            ),
            Some(HotkeyCommand::Exit)
        );
    }

    #[test]
    fn dispatch_fires_a_bound_hotkey_once_on_a_real_press() {
        let config = HotkeysConfig::default();
        let press = key_event(Key::M, HotkeyModifiers::NONE, false);

        assert_eq!(
            dispatch(
                &config,
                std::slice::from_ref(&press),
                DispatchGates {
                    suppressed: false,
                    running: false,
                    can_toggle_pause: false,
                    can_save_state: false,
                    can_load_state: true
                },
                |_| false
            ),
            Some(HotkeyCommand::Mute)
        );
    }

    #[test]
    fn dispatch_ignores_os_key_repeats() {
        let config = HotkeysConfig::default();
        let repeat = key_event(Key::M, HotkeyModifiers::NONE, true);

        assert_eq!(
            dispatch(
                &config,
                &[repeat],
                DispatchGates {
                    suppressed: false,
                    running: false,
                    can_toggle_pause: false,
                    can_save_state: false,
                    can_load_state: true
                },
                |_| { false }
            ),
            None
        );
    }

    #[test]
    fn dispatch_is_suppressed_while_a_config_window_or_capture_is_open() {
        let config = HotkeysConfig::default();
        let press = key_event(Key::M, HotkeyModifiers::NONE, false);

        assert_eq!(
            dispatch(
                &config,
                std::slice::from_ref(&press),
                DispatchGates {
                    suppressed: true,
                    running: false,
                    can_toggle_pause: false,
                    can_save_state: false,
                    can_load_state: true
                },
                |_| false
            ),
            None
        );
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
            dispatch(
                &config,
                &[ctrl_shift_h],
                DispatchGates {
                    suppressed: false,
                    running: true,
                    can_toggle_pause: false,
                    can_save_state: true,
                    can_load_state: true
                },
                |_| { false }
            ),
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
            dispatch(
                &config,
                &[repeat, press],
                DispatchGates {
                    suppressed: false,
                    running: false,
                    can_toggle_pause: false,
                    can_save_state: false,
                    can_load_state: true
                },
                |_| false
            ),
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
            dispatch(
                &config,
                &[ctrl_m],
                DispatchGates {
                    suppressed: false,
                    running: false,
                    can_toggle_pause: false,
                    can_save_state: false,
                    can_load_state: true
                },
                |_| { false }
            ),
            None,
            "Ctrl+M matches no default hotkey"
        );
        assert_eq!(
            dispatch(
                &config,
                &[ctrl_q],
                DispatchGates {
                    suppressed: false,
                    running: false,
                    can_toggle_pause: false,
                    can_save_state: false,
                    can_load_state: true
                },
                |_| { false }
            ),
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
            dispatch(
                &config,
                &[shift_m],
                DispatchGates {
                    suppressed: false,
                    running: false,
                    can_toggle_pause: false,
                    can_save_state: false,
                    can_load_state: true
                },
                |_| false
            ),
            None,
            "Shift+M must not fire the unmodified Mute"
        );
    }

    #[test]
    fn an_unmodified_hotkey_fires_when_no_controller_owns_the_key() {
        let config = HotkeysConfig::default();
        let press = key_event(Key::M, HotkeyModifiers::NONE, false);

        assert_eq!(
            dispatch(
                &config,
                std::slice::from_ref(&press),
                DispatchGates {
                    suppressed: false,
                    running: false,
                    can_toggle_pause: false,
                    can_save_state: false,
                    can_load_state: true
                },
                |_| false
            ),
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
            dispatch(
                &config,
                &[plain_s],
                DispatchGates {
                    suppressed: false,
                    running: false,
                    can_toggle_pause: false,
                    can_save_state: false,
                    can_load_state: true
                },
                owns_s
            ),
            None,
            "the controller wins an unmodified key"
        );
        assert_eq!(
            dispatch(
                &config,
                &[ctrl_s],
                DispatchGates {
                    suppressed: false,
                    running: false,
                    can_toggle_pause: false,
                    can_save_state: false,
                    can_load_state: true
                },
                owns_s
            ),
            Some(HotkeyCommand::Exit),
            "a modified key bypasses the controller"
        );
    }

    #[test]
    fn reset_hotkeys_respect_running_state() {
        let config = HotkeysConfig::default();
        let ctrl_h = key_event(Key::H, HotkeyModifiers::CTRL, false);

        assert_eq!(
            dispatch(
                &config,
                std::slice::from_ref(&ctrl_h),
                DispatchGates {
                    suppressed: false,
                    running: false,
                    can_toggle_pause: false,
                    can_save_state: false,
                    can_load_state: true
                },
                |_| { false }
            ),
            None,
            "no running machine, no reset"
        );
        assert_eq!(
            dispatch(
                &config,
                &[ctrl_h],
                DispatchGates {
                    suppressed: false,
                    running: true,
                    can_toggle_pause: false,
                    can_save_state: true,
                    can_load_state: true
                },
                |_| { false }
            ),
            Some(HotkeyCommand::HardReset)
        );
    }

    #[test]
    fn capture_rebinds_and_clears_pause_resume_like_other_commands() {
        let mut config = HotkeysConfig::default();

        assert_eq!(
            config.capture(
                HotkeyCommand::PauseResume,
                Hotkey::new(Key::M, HotkeyModifiers::NONE)
            ),
            HotkeyCaptureResult::Conflict(HotkeyCommand::Mute),
            "capturing a combination another command owns is refused"
        );
        assert_eq!(
            config.capture(
                HotkeyCommand::PauseResume,
                Hotkey::new(Key::Escape, HotkeyModifiers::NONE)
            ),
            HotkeyCaptureResult::Cancelled
        );
        assert_eq!(
            config.binding(HotkeyCommand::PauseResume),
            Some(Hotkey::new(Key::F5, HotkeyModifiers::NONE)),
            "refused captures change nothing"
        );

        assert_eq!(
            config.capture(
                HotkeyCommand::PauseResume,
                Hotkey::new(Key::F9, HotkeyModifiers::NONE)
            ),
            HotkeyCaptureResult::Assigned,
            "rebinding Pause/Resume in Config > Hotkeys works as for others"
        );
        assert_eq!(
            config.binding(HotkeyCommand::PauseResume),
            Some(Hotkey::new(Key::F9, HotkeyModifiers::NONE))
        );

        config.clear(HotkeyCommand::PauseResume);
        assert_eq!(config.binding(HotkeyCommand::PauseResume), None);
    }

    #[test]
    fn pause_resume_hotkey_uses_the_menu_gating_and_suppression() {
        let config = HotkeysConfig::default();
        let press = key_event(Key::F5, HotkeyModifiers::NONE, false);
        let repeat = key_event(Key::F5, HotkeyModifiers::NONE, true);

        assert_eq!(
            dispatch(
                &config,
                std::slice::from_ref(&press),
                DispatchGates {
                    suppressed: false,
                    running: true,
                    can_toggle_pause: true,
                    can_save_state: true,
                    can_load_state: true
                },
                |_| false
            ),
            Some(HotkeyCommand::PauseResume),
            "fires while running (and again to resume while paused, where the caller also reports can_toggle_pause)"
        );
        assert_eq!(
            dispatch(
                &config,
                std::slice::from_ref(&press),
                DispatchGates {
                    suppressed: false,
                    running: true,
                    can_toggle_pause: false,
                    can_save_state: true,
                    can_load_state: true
                },
                |_| false
            ),
            None,
            "refused when the menu item is refused: nothing loaded, halted, or rewinding"
        );
        assert_eq!(
            dispatch(
                &config,
                std::slice::from_ref(&press),
                DispatchGates {
                    suppressed: false,
                    running: false,
                    can_toggle_pause: false,
                    can_save_state: false,
                    can_load_state: true
                },
                |_| false
            ),
            None,
            "no ROM loaded"
        );
        assert_eq!(
            dispatch(
                &config,
                std::slice::from_ref(&press),
                DispatchGates {
                    suppressed: true,
                    running: true,
                    can_toggle_pause: true,
                    can_save_state: true,
                    can_load_state: true
                },
                |_| false
            ),
            None,
            "suppressed while a config window is open or a capture is armed"
        );
        assert_eq!(
            dispatch(
                &config,
                &[repeat],
                DispatchGates {
                    suppressed: false,
                    running: true,
                    can_toggle_pause: true,
                    can_save_state: true,
                    can_load_state: true
                },
                |_| false
            ),
            None,
            "key repeats never fire"
        );
    }

    #[test]
    fn save_state_hotkey_consults_the_session_can_save_gate() {
        // `LoadState::can_save_state` is the single source (running and
        // not rewinding, as the File item computes it); dispatch must not
        // re-derive it from `running`, so it fires exactly when the
        // caller reports the gate open and never otherwise.
        let config = HotkeysConfig::default();
        let press = key_event(Key::S, HotkeyModifiers::CTRL, false);
        let repeat = key_event(Key::S, HotkeyModifiers::CTRL, true);

        assert_eq!(
            dispatch(
                &config,
                std::slice::from_ref(&press),
                DispatchGates {
                    suppressed: false,
                    running: true,
                    can_toggle_pause: false,
                    can_save_state: true,
                    can_load_state: true
                },
                |_| false
            ),
            Some(HotkeyCommand::SaveState),
            "Ctrl-S fires when the session reports save available"
        );
        assert_eq!(
            dispatch(
                &config,
                std::slice::from_ref(&press),
                DispatchGates {
                    suppressed: false,
                    running: true,
                    can_toggle_pause: false,
                    can_save_state: false,
                    can_load_state: true
                },
                |_| false
            ),
            None,
            "running but gate closed (e.g. Rewind Mode): no save, like the disabled File item"
        );
        assert_eq!(
            dispatch(
                &config,
                std::slice::from_ref(&press),
                DispatchGates {
                    suppressed: false,
                    running: false,
                    can_toggle_pause: false,
                    can_save_state: false,
                    can_load_state: true
                },
                |_| false
            ),
            None,
            "no running machine: the session reports the gate closed"
        );
        assert_eq!(
            dispatch(
                &config,
                &[repeat],
                DispatchGates {
                    suppressed: false,
                    running: true,
                    can_toggle_pause: false,
                    can_save_state: true,
                    can_load_state: true
                },
                |_| { false }
            ),
            None,
            "OS key repeats never fire"
        );
        assert_eq!(
            dispatch(
                &config,
                &[press],
                DispatchGates {
                    suppressed: true,
                    running: true,
                    can_toggle_pause: false,
                    can_save_state: true,
                    can_load_state: true
                },
                |_| false
            ),
            None,
            "suppressed while a config window is open or a capture is armed"
        );
    }

    #[test]
    fn load_state_hotkey_consults_the_session_can_load_gate() {
        // `LoadState::can_load_state` includes the no-ROM case; dispatch
        // fires exactly when the caller reports it open.
        let config = HotkeysConfig::default();
        let press = key_event(Key::L, HotkeyModifiers::CTRL, false);
        let repeat = key_event(Key::L, HotkeyModifiers::CTRL, true);

        assert_eq!(
            dispatch(
                &config,
                std::slice::from_ref(&press),
                DispatchGates {
                    suppressed: false,
                    running: false,
                    can_toggle_pause: false,
                    can_save_state: false,
                    can_load_state: true
                },
                |_| false
            ),
            Some(HotkeyCommand::LoadState),
            "Load State fires with no ROM loaded (session gate open)"
        );
        assert_eq!(
            dispatch(
                &config,
                std::slice::from_ref(&press),
                DispatchGates {
                    suppressed: false,
                    running: true,
                    can_toggle_pause: false,
                    can_save_state: true,
                    can_load_state: true
                },
                |_| false
            ),
            Some(HotkeyCommand::LoadState),
            "and with a running machine"
        );
        assert_eq!(
            dispatch(
                &config,
                std::slice::from_ref(&press),
                DispatchGates {
                    suppressed: false,
                    running: true,
                    can_toggle_pause: false,
                    can_save_state: true,
                    can_load_state: false
                },
                |_| false
            ),
            None,
            "gate closed (e.g. Rewind Mode): inert even with a machine running"
        );
        assert_eq!(
            dispatch(
                &config,
                std::slice::from_ref(&press),
                DispatchGates {
                    suppressed: false,
                    running: false,
                    can_toggle_pause: false,
                    can_save_state: false,
                    can_load_state: false
                },
                |_| false
            ),
            None,
            "gate closed with no machine reported running"
        );
        assert_eq!(
            dispatch(
                &config,
                &[repeat],
                DispatchGates {
                    suppressed: false,
                    running: false,
                    can_toggle_pause: false,
                    can_save_state: false,
                    can_load_state: true
                },
                |_| { false }
            ),
            None,
            "OS key repeats never fire"
        );
        assert_eq!(
            dispatch(
                &config,
                &[press],
                DispatchGates {
                    suppressed: true,
                    running: false,
                    can_toggle_pause: false,
                    can_save_state: false,
                    can_load_state: true
                },
                |_| { false }
            ),
            None,
            "suppressed while a config window is open or a capture is armed"
        );
    }

    #[test]
    fn controller_binding_wins_unmodified_f5_over_pause_resume() {
        let mut config = HotkeysConfig::default();
        let press = key_event(Key::F5, HotkeyModifiers::NONE, false);
        let owns_f5 = |key: Key| key == Key::F5;

        assert_eq!(
            dispatch(
                &config,
                std::slice::from_ref(&press),
                DispatchGates {
                    suppressed: false,
                    running: true,
                    can_toggle_pause: true,
                    can_save_state: true,
                    can_load_state: true
                },
                owns_f5
            ),
            None,
            "an unmodified F5 bound to a controller button routes to the controller, not the hotkey"
        );
        assert_eq!(
            dispatch(
                &config,
                std::slice::from_ref(&press),
                DispatchGates {
                    suppressed: false,
                    running: true,
                    can_toggle_pause: true,
                    can_save_state: true,
                    can_load_state: true
                },
                |_| false
            ),
            Some(HotkeyCommand::PauseResume)
        );

        // A modified binding is reserved for hotkeys and bypasses the
        // controller even on a key the controller owns.
        config.set(
            HotkeyCommand::PauseResume,
            Some(Hotkey::new(Key::F5, HotkeyModifiers::CTRL)),
        );
        let ctrl_press = key_event(Key::F5, HotkeyModifiers::CTRL, false);
        assert_eq!(
            dispatch(
                &config,
                &[ctrl_press],
                DispatchGates {
                    suppressed: false,
                    running: true,
                    can_toggle_pause: true,
                    can_save_state: true,
                    can_load_state: true
                },
                owns_f5
            ),
            Some(HotkeyCommand::PauseResume)
        );
    }

    #[test]
    fn an_unmodified_hotkey_owner_is_found_for_capture_conflicts() {
        let config = HotkeysConfig::default();

        assert_eq!(config.unmodified_owner(Key::M), Some(HotkeyCommand::Mute));
        assert_eq!(
            config.unmodified_owner(Key::F5),
            Some(HotkeyCommand::PauseResume)
        );
        assert_eq!(config.unmodified_owner(Key::Q), None, "Ctrl+Q is modified");
        assert_eq!(config.unmodified_owner(Key::S), None);
    }
}
