//! The front end's input mapping: per-[`PadPort`] keyboard bindings, their
//! defaults, JSON persistence and pure key-edge translation.
//!
//! The model is deliberately free of window and device state so the mapping
//! rules (defaults, sanitizing, lookup, repeat suppression) are unit-tested
//! without an egui context or a real gamepad. Bindings persist by egui's
//! stable [`Key::name`]; an unknown name loads as unbound.

use std::path::PathBuf;

use eframe::egui;
use eframe::egui::Key;
use nes_core::nes::controller::Button;
use serde::{Deserialize, Serialize};

/// Schema version written by this build. A file with any other version is
/// treated as unreadable and replaced by defaults.
pub(crate) const INPUT_CONFIG_VERSION: u32 = 1;

/// File name under the app config dir, beside the Recent ROMs list.
const INPUT_CONFIG_FILE: &str = "input.json";

/// Canonical NES button order shared by every per-port slot array: the same
/// order the controller shift register reads.
pub(crate) const BUTTONS: [Button; 8] = [
    Button::A,
    Button::B,
    Button::Select,
    Button::Start,
    Button::Up,
    Button::Down,
    Button::Left,
    Button::Right,
];

/// One NES controller port. Keyboard and gamepad bindings are configured
/// per port, and a pad edge names the port it drives.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum PadPort {
    /// Controller 1 (`$4016`).
    A,
    /// Controller 2 (`$4017`).
    B,
}

impl PadPort {
    /// Both ports in forwarding order.
    pub(crate) const ALL: [Self; 2] = [Self::A, Self::B];

    /// Index into the two-element port profile array.
    pub(crate) fn index(self) -> usize {
        match self {
            Self::A => 0,
            Self::B => 1,
        }
    }

    /// The controller number shown to the user (1 or 2).
    pub(crate) fn number(self) -> usize {
        self.index() + 1
    }
}

/// The user-facing name of an NES button, in canonical order.
pub(crate) fn button_name(button: Button) -> &'static str {
    match button {
        Button::A => "A",
        Button::B => "B",
        Button::Select => "Select",
        Button::Start => "Start",
        Button::Up => "Up",
        Button::Down => "Down",
        Button::Left => "Left",
        Button::Right => "Right",
    }
}

/// One cell a capture can bind: a NES button on a port.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct BindingTarget {
    pub(crate) port: PadPort,
    pub(crate) button: Button,
}

impl BindingTarget {
    pub(crate) fn new(port: PadPort, button: Button) -> Self {
        Self { port, button }
    }
}

/// What one captured key did to the mapping.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum CaptureResult {
    /// The key now drives the target (already did, or was just bound).
    Assigned,
    /// `Escape`: nothing changed.
    Cancelled,
    /// Another cell already owns the key; nothing changed.
    Conflict(BindingTarget),
}

/// The first non-repeat key press in `events`: the one a capture consumes.
/// Releases and OS key repeats are ignored, so holding a key does not
/// retrigger a capture.
pub(crate) fn captured_key(events: &[egui::Event]) -> Option<Key> {
    events.iter().find_map(|event| match event {
        egui::Event::Key {
            key,
            pressed: true,
            repeat: false,
            ..
        } => Some(*key),
        _ => None,
    })
}

/// The slot index of `button` in [`BUTTONS`] order.
pub(crate) fn button_index(button: Button) -> usize {
    match button {
        Button::A => 0,
        Button::B => 1,
        Button::Select => 2,
        Button::Start => 3,
        Button::Up => 4,
        Button::Down => 5,
        Button::Left => 6,
        Button::Right => 7,
    }
}

/// One controller edge, tagged with the port it drives.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum PadEdge {
    Press(PadPort, Button),
    Release(PadPort, Button),
}

/// One port's bindings: eight keyboard slots indexed by [`BUTTONS`] order.
///
/// #260 adds the gamepad slots beside `keyboard`; keeping the profile a
/// struct (rather than parallel arrays on the root) makes that an additive
/// serde field with a default.
#[derive(Debug, Clone, Default, PartialEq, Eq, Serialize, Deserialize)]
pub(crate) struct PortProfile {
    #[serde(default, with = "keyboard_slots")]
    pub(crate) keyboard: [Option<Key>; 8],
}

impl PortProfile {
    /// The documented Player 1 layout: Z/X/Space/Enter and the arrow keys.
    fn player_one() -> Self {
        let mut profile = Self::default();
        let layout = [
            Key::Z,
            Key::X,
            Key::Space,
            Key::Enter,
            Key::ArrowUp,
            Key::ArrowDown,
            Key::ArrowLeft,
            Key::ArrowRight,
        ];
        for (slot, key) in profile.keyboard.iter_mut().zip(layout) {
            *slot = Some(key);
        }
        profile
    }
}

/// The versioned input mapping as persisted: a version and two port
/// profiles. `store` is where mutations write; it is not part of the file.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub(crate) struct InputConfig {
    pub(crate) version: u32,
    pub(crate) ports: [PortProfile; 2],
    #[serde(skip)]
    store: Option<PathBuf>,
}

impl Default for InputConfig {
    fn default() -> Self {
        Self {
            version: INPUT_CONFIG_VERSION,
            ports: [PortProfile::player_one(), PortProfile::default()],
            store: None,
        }
    }
}

/// Two configs are equal when their persisted contents are: the store path
/// is where they live, not what they mean.
impl PartialEq for InputConfig {
    fn eq(&self, other: &Self) -> bool {
        self.version == other.version && self.ports == other.ports
    }
}

impl Eq for InputConfig {}

impl InputConfig {
    /// Load `input.json` from the app config dir, falling back to defaults.
    pub(crate) fn load() -> Self {
        Self::load_from(config_dir().map(|dir| dir.join(INPUT_CONFIG_FILE)))
    }

    /// The test seam behind [`Self::load`].
    ///
    /// A missing, unreadable, corrupt or unsupported-version file yields
    /// defaults with a logged warning; a single bad binding only unbinds
    /// that slot. The store is kept so the next mutation repairs the file.
    fn load_from(store: Option<PathBuf>) -> Self {
        let Some(path) = store else {
            return Self::default();
        };
        let body = match std::fs::read_to_string(&path) {
            Ok(body) => body,
            Err(error) => {
                log::warn!(
                    "cannot read input config {} ({error}); using defaults",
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
            Ok(probe) if probe.version == INPUT_CONFIG_VERSION => {
                match serde_json::from_str::<Self>(body) {
                    Ok(mut config) => {
                        config.store = Some(store);
                        config.sanitize();
                        config
                    }
                    Err(error) => {
                        log::warn!(
                            "cannot parse input config {} ({error}); using defaults",
                            store.display()
                        );
                        Self::defaults_at(store)
                    }
                }
            }
            Ok(probe) => {
                log::warn!(
                    "unsupported input config version {} in {}; using defaults",
                    probe.version,
                    store.display()
                );
                Self::defaults_at(store)
            }
            Err(error) => {
                log::warn!(
                    "cannot parse input config {} ({error}); using defaults",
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
    /// for capture cancel, and a keyboard key may drive only one port/button
    /// (the first binding in port then canonical order wins). Duplicates must
    /// never make one key press two controllers.
    pub(crate) fn sanitize(&mut self) {
        let mut seen = std::collections::HashSet::new();
        for profile in &mut self.ports {
            for slot in &mut profile.keyboard {
                if *slot == Some(Key::Escape) {
                    *slot = None;
                }
                if let Some(key) = *slot
                    && !seen.insert(key)
                {
                    *slot = None;
                }
            }
        }
    }

    /// The NES button `key` drives on `port`, if any.
    pub(crate) fn keyboard_button(&self, port: PadPort, key: Key) -> Option<Button> {
        self.ports[port.index()]
            .keyboard
            .iter()
            .position(|bound| *bound == Some(key))
            .map(|index| BUTTONS[index])
    }

    /// Every controller edge one key event produces.
    ///
    /// Lookup is per port, so a key bound in either port reaches its
    /// controller. A press acts only on the first event (OS key repeats are
    /// suppressed); a release always releases.
    pub(crate) fn keyboard_edges(&self, key: Key, pressed: bool, repeat: bool) -> Vec<PadEdge> {
        let mut edges = Vec::new();
        for port in PadPort::ALL {
            let Some(button) = self.keyboard_button(port, key) else {
                continue;
            };
            match (pressed, repeat) {
                (true, false) => edges.push(PadEdge::Press(port, button)),
                (true, true) => {}
                (false, _) => edges.push(PadEdge::Release(port, button)),
            }
        }
        edges
    }

    /// The key bound to one button, if any.
    pub(crate) fn keyboard_binding(&self, port: PadPort, button: Button) -> Option<Key> {
        self.ports[port.index()].keyboard[button_index(button)]
    }

    /// The port and NES button that already own `key`, across both ports: a
    /// keyboard key may drive only one controller.
    pub(crate) fn keyboard_owner(&self, key: Key) -> Option<BindingTarget> {
        PadPort::ALL.into_iter().find_map(|port| {
            self.keyboard_button(port, key)
                .map(|button| BindingTarget::new(port, button))
        })
    }

    /// Bind `key` (or unbind with `None`) to one button and persist.
    pub(crate) fn set_keyboard(&mut self, port: PadPort, button: Button, key: Option<Key>) {
        self.ports[port.index()].keyboard[button_index(button)] = key;
        self.save();
    }

    /// Unbind one button and persist.
    pub(crate) fn clear_keyboard(&mut self, port: PadPort, button: Button) {
        self.set_keyboard(port, button, None);
    }

    /// Resolve one captured key: `Escape` cancels, a key owned by another
    /// cell is refused, and anything else binds and persists.
    pub(crate) fn capture_key(&mut self, target: BindingTarget, key: Key) -> CaptureResult {
        if key == Key::Escape {
            return CaptureResult::Cancelled;
        }
        if let Some(owner) = self.keyboard_owner(key) {
            if owner != target {
                return CaptureResult::Conflict(owner);
            }
            return CaptureResult::Assigned;
        }
        self.set_keyboard(target.port, target.button, Some(key));
        CaptureResult::Assigned
    }

    /// Restore the documented defaults for both ports and persist them.
    pub(crate) fn reset_defaults(&mut self) {
        self.ports = Self::default().ports;
        self.save();
    }

    /// Write the mapping back. Failures are logged, not surfaced: the
    /// in-memory mapping still applies for this session.
    pub(crate) fn save(&self) {
        let Some(store) = &self.store else {
            return;
        };
        if let Some(parent) = store.parent()
            && let Err(error) = std::fs::create_dir_all(parent)
        {
            log::warn!(
                "cannot create input config dir {}: {error}",
                parent.display()
            );
            return;
        }
        let body = match serde_json::to_string_pretty(self) {
            Ok(body) => body,
            Err(error) => {
                log::warn!("cannot serialize input config: {error}");
                return;
            }
        };
        if let Err(error) = std::fs::write(store, body) {
            log::warn!("cannot write input config {}: {error}", store.display());
        }
    }
}

/// The platform app config dir, when the platform has one. Shared by
/// `input.json` and the Recent ROMs list.
pub(crate) fn config_dir() -> Option<PathBuf> {
    directories::ProjectDirs::from("", "", "nes_gui").map(|dirs| dirs.config_dir().to_path_buf())
}

/// Smallest shape needed to decide whether the schema is one we understand,
/// so a future version's changed fields still report "unsupported version"
/// instead of a parse error.
#[derive(Deserialize)]
struct VersionProbe {
    version: u32,
}

/// Serde adapter for the keyboard slots: persist egui's stable key names and
/// read them back leniently. Unknown names, non-string entries and a short or
/// long array all degrade to unbound slots instead of failing the whole file.
mod keyboard_slots {
    use eframe::egui::Key;
    use serde::{Deserialize, Deserializer, Serialize, Serializer};

    pub(super) fn serialize<S: Serializer>(
        slots: &[Option<Key>; 8],
        serializer: S,
    ) -> Result<S::Ok, S::Error> {
        let names: Vec<Option<&str>> = slots.iter().map(|slot| slot.map(Key::name)).collect();
        names.serialize(serializer)
    }

    pub(super) fn deserialize<'de, D: Deserializer<'de>>(
        deserializer: D,
    ) -> Result<[Option<Key>; 8], D::Error> {
        let values = Vec::<serde_json::Value>::deserialize(deserializer)?;
        let mut slots = [None; 8];
        for (slot, value) in slots.iter_mut().zip(values) {
            *slot = value.as_str().and_then(Key::from_name);
        }
        Ok(slots)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::path::Path;

    /// A unique store path under the temp dir, cleaned by the caller.
    fn temp_store(tag: &str) -> PathBuf {
        std::env::temp_dir()
            .join(format!("nes_gui_input_{}_{tag}", std::process::id()))
            .join(INPUT_CONFIG_FILE)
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

    fn port(config: &InputConfig, port: PadPort) -> &PortProfile {
        &config.ports[port.index()]
    }

    #[test]
    fn defaults_are_port_one_z_x_space_enter_arrows_and_port_two_unbound() {
        let config = InputConfig::default();

        assert_eq!(
            port(&config, PadPort::A).keyboard,
            [
                Some(Key::Z),
                Some(Key::X),
                Some(Key::Space),
                Some(Key::Enter),
                Some(Key::ArrowUp),
                Some(Key::ArrowDown),
                Some(Key::ArrowLeft),
                Some(Key::ArrowRight),
            ]
        );
        assert_eq!(port(&config, PadPort::B).keyboard, [None; 8]);
        assert_eq!(config.version, INPUT_CONFIG_VERSION);
    }

    #[test]
    fn json_round_trips_through_the_store() {
        let store = temp_store("roundtrip");
        let mut config = InputConfig::load_from(Some(store.clone()));
        config.set_keyboard(PadPort::B, Button::Start, Some(Key::K));
        config.clear_keyboard(PadPort::A, Button::A);

        let reloaded = InputConfig::load_from(Some(store.clone()));

        assert_eq!(reloaded, config);
        assert_eq!(
            reloaded.keyboard_button(PadPort::B, Key::K),
            Some(Button::Start)
        );
        assert_eq!(reloaded.keyboard_button(PadPort::A, Key::Z), None);
        cleanup(&store);
    }

    #[test]
    fn a_missing_file_loads_defaults_and_still_persists_the_next_mutation() {
        let store = temp_store("missing");

        let mut config = InputConfig::load_from(Some(store.clone()));

        assert_eq!(config, InputConfig::default());
        config.set_keyboard(PadPort::B, Button::A, Some(Key::K));
        assert_eq!(
            InputConfig::load_from(Some(store.clone())).keyboard_button(PadPort::B, Key::K),
            Some(Button::A)
        );
        cleanup(&store);
    }

    #[test]
    fn a_corrupt_file_loads_defaults() {
        let store = write_store("corrupt", "{ not json");

        assert_eq!(
            InputConfig::load_from(Some(store.clone())),
            InputConfig::default()
        );
        cleanup(&store);
    }

    #[test]
    fn an_unsupported_version_loads_defaults() {
        let store = write_store("version", r#"{"version": 99, "ports": []}"#);

        assert_eq!(
            InputConfig::load_from(Some(store.clone())),
            InputConfig::default()
        );
        cleanup(&store);
    }

    #[test]
    fn unknown_key_names_and_invalid_entries_load_as_unbound() {
        let store = write_store(
            "unknown",
            r#"{"version": 1, "ports": [
                {"keyboard": ["Z", "NotAKey", "Space", 42, null, null, null, null]},
                {"keyboard": []}
            ]}"#,
        );

        let config = InputConfig::load_from(Some(store.clone()));

        assert_eq!(config.keyboard_button(PadPort::A, Key::Z), Some(Button::A));
        assert_eq!(
            config.keyboard_button(PadPort::A, Key::Space),
            Some(Button::Select)
        );
        assert_eq!(port(&config, PadPort::A).keyboard[1], None, "unknown name");
        assert_eq!(
            port(&config, PadPort::A).keyboard[3],
            None,
            "non-string entry"
        );
        assert_eq!(
            port(&config, PadPort::B).keyboard,
            [None; 8],
            "short array pads"
        );
        cleanup(&store);
    }

    #[test]
    fn escape_is_reserved_and_cleared() {
        let store = write_store(
            "reserved",
            r#"{"version": 1, "ports": [
                {"keyboard": ["Escape", null, null, null, null, null, null, null]},
                {"keyboard": [null, "Escape", null, null, null, null, null, null]}
            ]}"#,
        );

        let config = InputConfig::load_from(Some(store.clone()));

        assert_eq!(port(&config, PadPort::A).keyboard[0], None);
        assert_eq!(port(&config, PadPort::B).keyboard[1], None);
        cleanup(&store);
    }

    #[test]
    fn keyboard_duplicates_are_cleared_globally_with_the_first_binding_winning() {
        let store = write_store(
            "duplicates",
            r#"{"version": 1, "ports": [
                {"keyboard": ["Z", "Z", "X", null, null, null, null, null]},
                {"keyboard": ["Z", "X", "Space", null, null, null, null, null]}
            ]}"#,
        );

        let config = InputConfig::load_from(Some(store.clone()));

        assert_eq!(port(&config, PadPort::A).keyboard[0], Some(Key::Z));
        assert_eq!(
            port(&config, PadPort::A).keyboard[1],
            None,
            "same-port duplicate"
        );
        assert_eq!(port(&config, PadPort::A).keyboard[2], Some(Key::X));
        assert_eq!(
            port(&config, PadPort::B).keyboard[0],
            None,
            "port two loses Z"
        );
        assert_eq!(
            port(&config, PadPort::B).keyboard[1],
            None,
            "port two loses X"
        );
        assert_eq!(port(&config, PadPort::B).keyboard[2], Some(Key::Space));
        cleanup(&store);
    }

    #[test]
    fn keyboard_lookup_is_per_port() {
        let mut config = InputConfig::default();
        config.ports[PadPort::B.index()].keyboard[button_index(Button::A)] = Some(Key::K);

        assert_eq!(config.keyboard_button(PadPort::B, Key::K), Some(Button::A));
        assert_eq!(config.keyboard_button(PadPort::A, Key::K), None);
        assert_eq!(config.keyboard_button(PadPort::B, Key::Z), None);
        assert_eq!(config.keyboard_button(PadPort::A, Key::Z), Some(Button::A));
    }

    #[test]
    fn repeats_do_not_press_but_release_always_releases() {
        let config = InputConfig::default();

        assert_eq!(
            config.keyboard_edges(Key::Z, true, false),
            vec![PadEdge::Press(PadPort::A, Button::A)]
        );
        assert!(config.keyboard_edges(Key::Z, true, true).is_empty());
        assert_eq!(
            config.keyboard_edges(Key::Z, false, false),
            vec![PadEdge::Release(PadPort::A, Button::A)]
        );
        assert_eq!(
            config.keyboard_edges(Key::Z, false, true),
            vec![PadEdge::Release(PadPort::A, Button::A)],
            "a release is delivered even when egui marks it repeated"
        );
        assert!(config.keyboard_edges(Key::F2, true, false).is_empty());
    }

    #[test]
    fn a_press_and_its_release_diff_to_matching_edges() {
        let mut config = InputConfig::default();
        config.ports[PadPort::B.index()].keyboard[button_index(Button::Down)] = Some(Key::K);

        let press = config.keyboard_edges(Key::K, true, false);
        let release = config.keyboard_edges(Key::K, false, false);

        assert_eq!(press, vec![PadEdge::Press(PadPort::B, Button::Down)]);
        assert_eq!(release, vec![PadEdge::Release(PadPort::B, Button::Down)]);
    }

    #[test]
    fn a_write_failure_keeps_the_in_memory_mapping() {
        // The store's parent is a regular file, so the directory cannot be
        // created and the write fails.
        let blocker = std::env::temp_dir().join(format!(
            "nes_gui_input_blocker_{}_{}",
            std::process::id(),
            line!()
        ));
        std::fs::write(&blocker, b"not a directory").unwrap();
        let store = blocker.join(INPUT_CONFIG_FILE);

        let mut config = InputConfig::load_from(Some(store));
        config.set_keyboard(PadPort::A, Button::Start, Some(Key::K));

        assert_eq!(
            config.keyboard_button(PadPort::A, Key::K),
            Some(Button::Start)
        );
        std::fs::remove_file(&blocker).unwrap();
    }

    #[test]
    fn key_names_round_trip_for_every_bindable_default() {
        for key in [
            Key::Z,
            Key::X,
            Key::Space,
            Key::Enter,
            Key::ArrowUp,
            Key::ArrowDown,
            Key::ArrowLeft,
            Key::ArrowRight,
        ] {
            assert_eq!(Key::from_name(key.name()), Some(key), "key {key:?}");
        }
    }

    fn key_event(key: Key, pressed: bool, repeat: bool) -> egui::Event {
        egui::Event::Key {
            key,
            physical_key: None,
            pressed,
            repeat,
            modifiers: egui::Modifiers::default(),
        }
    }

    #[test]
    fn capture_consumes_the_first_non_repeat_press_only() {
        let events = [
            key_event(Key::A, false, false),
            key_event(Key::B, true, true),
            key_event(Key::C, true, false),
            key_event(Key::D, true, false),
        ];

        assert_eq!(captured_key(&events), Some(Key::C));
        assert_eq!(captured_key(&[]), None);
        assert_eq!(
            captured_key(&[key_event(Key::B, true, true)]),
            None,
            "a repeat is not a new capture"
        );
    }

    #[test]
    fn capture_escape_cancels_without_changing_the_mapping() {
        let mut config = InputConfig::default();
        let target = BindingTarget::new(PadPort::B, Button::B);

        assert_eq!(
            config.capture_key(target, Key::Escape),
            CaptureResult::Cancelled
        );
        assert_eq!(config.keyboard_binding(PadPort::B, Button::B), None);
        assert_eq!(config.keyboard_binding(PadPort::A, Button::A), Some(Key::Z));
    }

    #[test]
    fn capture_assigns_and_persists_a_free_key() {
        let store = temp_store("capture");
        let mut config = InputConfig::load_from(Some(store.clone()));
        let target = BindingTarget::new(PadPort::B, Button::Start);

        assert_eq!(config.capture_key(target, Key::K), CaptureResult::Assigned);
        assert_eq!(
            config.keyboard_binding(PadPort::B, Button::Start),
            Some(Key::K)
        );
        assert_eq!(
            InputConfig::load_from(Some(store.clone())).keyboard_binding(PadPort::B, Button::Start),
            Some(Key::K)
        );
        cleanup(&store);
    }

    #[test]
    fn capture_refuses_a_key_owned_by_another_button_in_the_same_port() {
        let mut config = InputConfig::default();
        let target = BindingTarget::new(PadPort::A, Button::B);

        assert_eq!(
            config.capture_key(target, Key::Z),
            CaptureResult::Conflict(BindingTarget::new(PadPort::A, Button::A))
        );
        assert_eq!(
            config.keyboard_binding(PadPort::A, Button::B),
            Some(Key::X),
            "the target keeps its old binding"
        );
    }

    #[test]
    fn capture_refuses_a_key_owned_by_the_other_port() {
        let mut config = InputConfig::default();
        config.ports[PadPort::B.index()].keyboard[button_index(Button::Down)] = Some(Key::K);
        let target = BindingTarget::new(PadPort::A, Button::Up);

        assert_eq!(
            config.capture_key(target, Key::K),
            CaptureResult::Conflict(BindingTarget::new(PadPort::B, Button::Down))
        );
        assert_eq!(
            config.keyboard_binding(PadPort::A, Button::Up),
            Some(Key::ArrowUp),
            "the target keeps its old binding"
        );
        assert_eq!(
            config.keyboard_binding(PadPort::B, Button::Down),
            Some(Key::K),
            "the owner keeps its binding"
        );
    }

    #[test]
    fn capture_of_the_key_already_on_the_target_is_a_no_op_success() {
        let mut config = InputConfig::default();
        let target = BindingTarget::new(PadPort::A, Button::A);

        assert_eq!(config.capture_key(target, Key::Z), CaptureResult::Assigned);
        assert_eq!(config.keyboard_binding(PadPort::A, Button::A), Some(Key::Z));
    }

    #[test]
    fn clear_unbinds_only_the_named_cell_and_persists() {
        let store = temp_store("clear");
        let mut config = InputConfig::load_from(Some(store.clone()));

        config.clear_keyboard(PadPort::A, Button::A);

        assert_eq!(config.keyboard_binding(PadPort::A, Button::A), None);
        assert_eq!(config.keyboard_binding(PadPort::A, Button::B), Some(Key::X));
        let reloaded = InputConfig::load_from(Some(store.clone()));
        assert_eq!(reloaded.keyboard_binding(PadPort::A, Button::A), None);
        assert_eq!(
            reloaded.keyboard_binding(PadPort::A, Button::B),
            Some(Key::X)
        );
        cleanup(&store);
    }

    #[test]
    fn reset_defaults_restores_both_ports_and_persists() {
        let store = temp_store("reset");
        let mut config = InputConfig::load_from(Some(store.clone()));
        config.clear_keyboard(PadPort::A, Button::A);
        config.set_keyboard(PadPort::B, Button::Start, Some(Key::K));

        config.reset_defaults();

        assert_eq!(config, InputConfig::default());
        assert_eq!(config.keyboard_binding(PadPort::A, Button::A), Some(Key::Z));
        assert_eq!(config.keyboard_binding(PadPort::B, Button::Start), None);
        assert_eq!(
            InputConfig::load_from(Some(store.clone())),
            InputConfig::default()
        );
        cleanup(&store);
    }
}
