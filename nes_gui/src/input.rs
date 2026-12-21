//! The front end's input mapping: per-[`PadPort`] keyboard and gamepad
//! bindings, Pad Pins, their defaults, JSON persistence and pure edge
//! translation.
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

/// Schema version written by this build. Older files (versions 1 and 2) are
/// migrated on load; any other version is treated as unreadable and replaced
/// by defaults.
pub(crate) const INPUT_CONFIG_VERSION: u32 = 3;

/// File name under the app config dir, beside the Recent ROMs list.
const INPUT_CONFIG_FILE: &str = "input.json";

/// Left-stick deflection that counts as a D-Pad press. gilrs normalizes axes
/// and Y is positive-up.
const STICK_DEADZONE: f32 = 0.5;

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

/// Every bindable gamepad button with its stable persisted name, in a fixed
/// order so a name never depends on gilrs' `Debug` output. `Unknown` is
/// deliberately absent: it cannot be pressed or bound.
const GAMEPAD_BUTTON_NAMES: [(&str, gilrs::Button); 19] = [
    ("South", gilrs::Button::South),
    ("East", gilrs::Button::East),
    ("North", gilrs::Button::North),
    ("West", gilrs::Button::West),
    ("C", gilrs::Button::C),
    ("Z", gilrs::Button::Z),
    ("LeftTrigger", gilrs::Button::LeftTrigger),
    ("LeftTrigger2", gilrs::Button::LeftTrigger2),
    ("RightTrigger", gilrs::Button::RightTrigger),
    ("RightTrigger2", gilrs::Button::RightTrigger2),
    ("Select", gilrs::Button::Select),
    ("Start", gilrs::Button::Start),
    ("Mode", gilrs::Button::Mode),
    ("LeftThumb", gilrs::Button::LeftThumb),
    ("RightThumb", gilrs::Button::RightThumb),
    ("DPadUp", gilrs::Button::DPadUp),
    ("DPadDown", gilrs::Button::DPadDown),
    ("DPadLeft", gilrs::Button::DPadLeft),
    ("DPadRight", gilrs::Button::DPadRight),
];

/// The persisted name of a bindable gamepad button.
pub(crate) fn gamepad_button_name(button: gilrs::Button) -> Option<&'static str> {
    GAMEPAD_BUTTON_NAMES
        .iter()
        .find(|(_, known)| *known == button)
        .map(|(name, _)| *name)
}

/// Parse a persisted gamepad button name; unknown names are unbound.
pub(crate) fn gamepad_button_from_name(name: &str) -> Option<gilrs::Button> {
    GAMEPAD_BUTTON_NAMES
        .iter()
        .find(|(known, _)| *known == name)
        .map(|(_, button)| *button)
}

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

/// One cell a capture can bind: a NES button on a port, normal or Turbo.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct BindingTarget {
    pub(crate) port: PadPort,
    pub(crate) button: Button,
    /// The Turbo cell rather than the normal one.
    pub(crate) turbo: bool,
}

impl BindingTarget {
    pub(crate) fn new(port: PadPort, button: Button) -> Self {
        Self {
            port,
            button,
            turbo: false,
        }
    }

    pub(crate) fn turbo(port: PadPort, button: Button) -> Self {
        Self {
            port,
            button,
            turbo: true,
        }
    }

    /// The cell name shown to the user: `A` or `Turbo A`.
    pub(crate) fn label(self) -> String {
        if self.turbo {
            format!("Turbo {}", button_name(self.button))
        } else {
            button_name(self.button).to_owned()
        }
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
    BUTTONS
        .iter()
        .position(|known| *known == button)
        .expect("every NES button is in BUTTONS")
}

/// The NES buttons Turbo can drive, in latch order.
pub(crate) const TURBO_BUTTONS: [Button; 2] = [Button::A, Button::B];

/// The Turbo slot index of `button`, if it has one.
pub(crate) fn turbo_index(button: Button) -> Option<usize> {
    TURBO_BUTTONS.iter().position(|known| *known == button)
}

/// A pad button press this pass, tagged with the port of the pad that sent
/// it. A pad drives only its own controller, so capture compares ports.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct PadPress {
    pub(crate) port: PadPort,
    pub(crate) button: gilrs::Button,
}

/// The first digital button pressed this pass on each port, indexed by
/// [`PadPort::index`].
pub(crate) type PadPresses = [Option<PadPress>; PadPort::ALL.len()];

/// The button an armed capture on `target` consumes: only a press from the
/// pad on the target's own port counts. A press from the other port is
/// ignored, so one pad never binds the other controller.
pub(crate) fn captured_pad_button(
    target: BindingTarget,
    presses: PadPresses,
) -> Option<gilrs::Button> {
    presses[target.port.index()].map(|press| press.button)
}

/// How one controller port's pad slot is described in the input window.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum PadStatus<'a> {
    /// gilrs could not initialize; the message is the failure reason.
    Unavailable(&'a str),
    /// A pad is connected on this port.
    Connected(&'a str),
    /// The port is pinned to a pad that is not connected.
    WaitingFor(&'a str),
    /// The subsystem works but this port has no pad.
    Waiting,
}

/// Describe one port's pad slot: an initialization failure outranks a
/// missing pad, a connected pad's name is shown as-is, and an absent pinned
/// pad is named so the wait is explicit.
pub(crate) fn pad_status<'a>(
    name: Option<&'a str>,
    error: Option<&'a str>,
    pinned: Option<&'a str>,
) -> PadStatus<'a> {
    match (error, name, pinned) {
        (Some(error), _, _) => PadStatus::Unavailable(error),
        (None, Some(name), _) => PadStatus::Connected(name),
        (None, None, Some(name)) => PadStatus::WaitingFor(name),
        (None, None, None) => PadStatus::Waiting,
    }
}

/// One controller edge, tagged with the port it drives.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum PadEdge {
    Press(PadPort, Button),
    Release(PadPort, Button),
}

/// A Turbo trigger edge from a gamepad, or a port losing its pad.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum TurboEdge {
    /// A fresh Turbo A/B trigger press.
    Press(PadPort, Button),
    /// The pad left this port: clear its Turbo latches.
    Cancel(PadPort),
}

/// Whether the left stick deflects far enough to press `button`. Only the
/// four directions react; the stick is a fixed D-Pad extra, not a binding.
pub(crate) fn stick_pressed(button: Button, x: f32, y: f32) -> bool {
    match button {
        Button::Up => y >= STICK_DEADZONE,
        Button::Down => y <= -STICK_DEADZONE,
        Button::Left => x <= -STICK_DEADZONE,
        Button::Right => x >= STICK_DEADZONE,
        _ => false,
    }
}

/// One press or release edge per NES button whose state differs from `held`,
/// updating `held` in place. Holding a button emits nothing after its press.
pub(crate) fn changed_edges(
    port: PadPort,
    held: &mut [bool; 8],
    pressed: [bool; 8],
) -> Vec<PadEdge> {
    let mut edges = Vec::new();
    for (index, is_pressed) in pressed.into_iter().enumerate() {
        if is_pressed == held[index] {
            continue;
        }
        held[index] = is_pressed;
        let button = BUTTONS[index];
        edges.push(if is_pressed {
            PadEdge::Press(port, button)
        } else {
            PadEdge::Release(port, button)
        });
    }
    edges
}

/// A gamepad's stable identity: the 16-byte UUID `gilrs` reports. Pins key on
/// this, never on the display name, so reconnecting a pad returns it to its
/// port even when two pads share a name.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub(crate) struct PadUuid([u8; 16]);

impl PadUuid {
    pub(crate) fn new(bytes: [u8; 16]) -> Self {
        Self(bytes)
    }

    /// Lowercase hex, the persisted form.
    pub(crate) fn to_hex(self) -> String {
        self.0.iter().map(|byte| format!("{byte:02x}")).collect()
    }

    fn from_hex(text: &str) -> Option<Self> {
        if text.len() != 32 {
            return None;
        }
        let mut bytes = [0u8; 16];
        for (index, byte) in bytes.iter_mut().enumerate() {
            *byte = u8::from_str_radix(text.get(index * 2..index * 2 + 2)?, 16).ok()?;
        }
        Some(Self(bytes))
    }
}

/// A persisted reservation of one **Pad Port** for one gamepad. The UUID is
/// the identity; the name is only the label shown while the pad is absent.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct PadPin {
    pub(crate) uuid: PadUuid,
    pub(crate) name: String,
}

/// One Turbo cell's host bindings: an optional keyboard key and gamepad
/// button that latch the same NES button.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub(crate) struct TurboBinding {
    pub(crate) keyboard: Option<Key>,
    pub(crate) gamepad: Option<gilrs::Button>,
}

/// One port's bindings: eight keyboard slots indexed by [`BUTTONS`] order.
///
/// #260 adds the gamepad slots beside `keyboard`; keeping the profile a
/// struct (rather than parallel arrays on the root) makes that an additive
/// serde field with a default. Turbo adds two more slots, one per
/// [`TURBO_BUTTONS`] entry.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub(crate) struct PortProfile {
    #[serde(default, with = "keyboard_slots")]
    pub(crate) keyboard: [Option<Key>; 8],
    #[serde(default = "default_gamepad_slots", with = "gamepad_slots")]
    pub(crate) gamepad: [Option<gilrs::Button>; 8],
    /// Turbo A/B triggers: optional keyboard key and gamepad button each.
    #[serde(default = "default_turbo_slots", with = "turbo_slots")]
    pub(crate) turbo: [TurboBinding; 2],
    /// Pad Pin: the gamepad reserved for this port, if any.
    #[serde(default, with = "pin_slot")]
    pub(crate) pin: Option<PadPin>,
}

impl Default for PortProfile {
    fn default() -> Self {
        Self {
            keyboard: [None; 8],
            gamepad: default_gamepad_slots(),
            turbo: default_turbo_slots(),
            pin: None,
        }
    }
}

/// The conventional gamepad layout shared by both ports: South/East are the
/// face buttons, Select/Start the menu buttons, and the D-Pad the directions.
fn default_gamepad_slots() -> [Option<gilrs::Button>; 8] {
    let mut slots = [None; 8];
    let layout = [
        (Button::A, gilrs::Button::South),
        (Button::B, gilrs::Button::East),
        (Button::Select, gilrs::Button::Select),
        (Button::Start, gilrs::Button::Start),
        (Button::Up, gilrs::Button::DPadUp),
        (Button::Down, gilrs::Button::DPadDown),
        (Button::Left, gilrs::Button::DPadLeft),
        (Button::Right, gilrs::Button::DPadRight),
    ];
    for (button, pad_button) in layout {
        slots[button_index(button)] = Some(pad_button);
    }
    slots
}

/// Turbo defaults shared by both ports: left trigger fires A, right trigger
/// fires B, and no keyboard turbo key is bound.
fn default_turbo_slots() -> [TurboBinding; 2] {
    [
        TurboBinding {
            keyboard: None,
            gamepad: Some(gilrs::Button::LeftTrigger),
        },
        TurboBinding {
            keyboard: None,
            gamepad: Some(gilrs::Button::RightTrigger),
        },
    ]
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
            Ok(probe) if probe.version >= 1 && probe.version < INPUT_CONFIG_VERSION => {
                // Older files keep every field they share with the current
                // shape; missing fields (Pad Pins in version 1, Turbo in
                // version 2) take their serde defaults.
                match serde_json::from_str::<Self>(body) {
                    Ok(mut config) => {
                        config.version = INPUT_CONFIG_VERSION;
                        config.store = Some(store);
                        config.sanitize();
                        config
                    }
                    Err(error) => {
                        log::warn!(
                            "cannot migrate input config {} ({error}); using defaults",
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
        self.sanitize_keyboard();
        self.sanitize_gamepads_and_pins();
    }

    /// Keyboard conflicts are global: normal cells across both ports win
    /// before any Turbo cell, and `Escape` is reserved for capture cancel.
    fn sanitize_keyboard(&mut self) {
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
        for profile in &mut self.ports {
            for slot in &mut profile.turbo {
                if slot.keyboard == Some(Key::Escape) {
                    slot.keyboard = None;
                }
                if let Some(key) = slot.keyboard
                    && !seen.insert(key)
                {
                    slot.keyboard = None;
                }
            }
        }
    }

    /// Gamepad conflicts are per port (normal cells win before Turbo), and a
    /// pad is pinned to at most one port.
    fn sanitize_gamepads_and_pins(&mut self) {
        let mut seen_pins = std::collections::HashSet::new();
        for profile in &mut self.ports {
            let mut seen_gamepad = std::collections::HashSet::new();
            for slot in &mut profile.gamepad {
                if let Some(button) = *slot
                    && !seen_gamepad.insert(button)
                {
                    *slot = None;
                }
            }
            for slot in &mut profile.turbo {
                if let Some(button) = slot.gamepad
                    && !seen_gamepad.insert(button)
                {
                    slot.gamepad = None;
                }
            }
            if let Some(pin) = &profile.pin {
                if seen_pins.contains(&pin.uuid) {
                    profile.pin = None;
                } else {
                    seen_pins.insert(pin.uuid);
                }
            }
        }
    }

    /// The pad pinned to `port`, if any.
    pub(crate) fn pin(&self, port: PadPort) -> Option<&PadPin> {
        self.ports[port.index()].pin.as_ref()
    }

    /// The port that already pins `uuid`, if any.
    pub(crate) fn pin_owner(&self, uuid: PadUuid) -> Option<PadPort> {
        PadPort::ALL
            .into_iter()
            .find(|port| self.pin(*port).is_some_and(|pin| pin.uuid == uuid))
    }

    /// Pin a pad to one port (or clear it with `None`) and persist. A pad may
    /// be pinned to only one port: the owning port is returned and nothing
    /// changes when another port already has it.
    pub(crate) fn set_pin(&mut self, port: PadPort, pin: Option<PadPin>) -> Result<(), PadPort> {
        if let Some(pin) = &pin
            && let Some(owner) = self.pin_owner(pin.uuid)
            && owner != port
        {
            return Err(owner);
        }
        self.ports[port.index()].pin = pin;
        self.save();
        Ok(())
    }

    /// Assign connected pads to ports: a pinned pad takes its port even when it
    /// is not first in connection order, a pinned port with no matching pad
    /// stays reserved, and the remaining pads fill the remaining ports in
    /// connection order. The result indexes into `connected`.
    pub(crate) fn pad_assignment(
        &self,
        connected: &[PadUuid],
    ) -> [Option<usize>; PadPort::ALL.len()] {
        let mut assignment = [None; PadPort::ALL.len()];
        let mut reserved = [false; PadPort::ALL.len()];
        let mut used = vec![false; connected.len()];
        let mut pinned = std::collections::HashSet::new();
        for port in PadPort::ALL {
            let Some(pin) = self.pin(port) else {
                continue;
            };
            if !pinned.insert(pin.uuid) {
                continue;
            }
            reserved[port.index()] = true;
            if let Some(index) = connected.iter().position(|uuid| *uuid == pin.uuid) {
                assignment[port.index()] = Some(index);
                used[index] = true;
            }
        }
        for port in PadPort::ALL {
            if reserved[port.index()] {
                continue;
            }
            if let Some(index) = used.iter().position(|used| !*used) {
                assignment[port.index()] = Some(index);
                used[index] = true;
            }
        }
        assignment
    }

    /// The NES button `button` drives on `port`, if any.
    pub(crate) fn gamepad_button(&self, port: PadPort, button: gilrs::Button) -> Option<Button> {
        self.ports[port.index()]
            .gamepad
            .iter()
            .position(|bound| *bound == Some(button))
            .map(|index| BUTTONS[index])
    }

    /// The gamepad button bound to one NES button, if any.
    pub(crate) fn gamepad_binding(&self, port: PadPort, button: Button) -> Option<gilrs::Button> {
        self.ports[port.index()].gamepad[button_index(button)]
    }

    /// The port and NES button that already own `button` on `port`. Gamepad
    /// conflicts are per port and span normal and Turbo cells: the same
    /// physical button may drive another controller.
    pub(crate) fn gamepad_owner(
        &self,
        port: PadPort,
        button: gilrs::Button,
    ) -> Option<BindingTarget> {
        self.gamepad_button(port, button)
            .map(|owned| BindingTarget::new(port, owned))
            .or_else(|| {
                self.turbo_gamepad_button(port, button)
                    .map(|owned| BindingTarget::turbo(port, owned))
            })
    }

    /// Bind `button` (or unbind with `None`) to one NES button and persist.
    pub(crate) fn set_gamepad(
        &mut self,
        port: PadPort,
        button: Button,
        pad_button: Option<gilrs::Button>,
    ) {
        self.ports[port.index()].gamepad[button_index(button)] = pad_button;
        self.save();
    }

    /// Unbind one gamepad cell and persist.
    pub(crate) fn clear_gamepad(&mut self, port: PadPort, button: Button) {
        self.set_gamepad(port, button, None);
    }

    /// Resolve one captured gamepad button: a button already owned by another
    /// cell in this port is refused; anything else binds and persists.
    pub(crate) fn capture_gamepad(
        &mut self,
        target: BindingTarget,
        pad_button: gilrs::Button,
    ) -> CaptureResult {
        if let Some(owner) = self.gamepad_owner(target.port, pad_button) {
            if owner != target {
                return CaptureResult::Conflict(owner);
            }
            return CaptureResult::Assigned;
        }
        if target.turbo {
            self.set_turbo_gamepad(target.port, target.button, Some(pad_button));
        } else {
            self.set_gamepad(target.port, target.button, Some(pad_button));
        }
        CaptureResult::Assigned
    }

    /// The NES pad state `port` should see this pass: each bound digital
    /// button that is pressed, plus the left stick as a D-Pad extra.
    pub(crate) fn gamepad_pressed(
        &self,
        port: PadPort,
        pressed: impl Fn(gilrs::Button) -> bool,
        stick: (f32, f32),
    ) -> [bool; 8] {
        let profile = &self.ports[port.index()];
        let mut state = [false; 8];
        for (index, slot) in profile.gamepad.iter().enumerate() {
            state[index] =
                slot.is_some_and(&pressed) || stick_pressed(BUTTONS[index], stick.0, stick.1);
        }
        state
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

    /// The port and NES button that already own `key`, across both ports and
    /// normal/Turbo cells: a keyboard key may drive only one cell.
    pub(crate) fn keyboard_owner(&self, key: Key) -> Option<BindingTarget> {
        PadPort::ALL
            .into_iter()
            .find_map(|port| {
                self.keyboard_button(port, key)
                    .map(|button| BindingTarget::new(port, button))
            })
            .or_else(|| self.turbo_keyboard_owner(key))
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
    /// cell (normal or Turbo) is refused, and anything else binds and
    /// persists.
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
        if target.turbo {
            self.set_turbo_keyboard(target.port, target.button, Some(key));
        } else {
            self.set_keyboard(target.port, target.button, Some(key));
        }
        CaptureResult::Assigned
    }

    /// The NES button `key` turbo-latches on `port`, if any.
    pub(crate) fn turbo_keyboard_button(&self, port: PadPort, key: Key) -> Option<Button> {
        self.ports[port.index()]
            .turbo
            .iter()
            .position(|slot| slot.keyboard == Some(key))
            .map(|index| TURBO_BUTTONS[index])
    }

    /// The keyboard key bound to one Turbo cell, if any.
    pub(crate) fn turbo_keyboard_binding(&self, port: PadPort, button: Button) -> Option<Key> {
        turbo_index(button).and_then(|index| self.ports[port.index()].turbo[index].keyboard)
    }

    /// The port and Turbo cell that already own `key`, across both ports.
    pub(crate) fn turbo_keyboard_owner(&self, key: Key) -> Option<BindingTarget> {
        PadPort::ALL.into_iter().find_map(|port| {
            self.turbo_keyboard_button(port, key)
                .map(|button| BindingTarget::turbo(port, button))
        })
    }

    /// Bind `key` (or unbind with `None`) to one Turbo cell and persist.
    pub(crate) fn set_turbo_keyboard(&mut self, port: PadPort, button: Button, key: Option<Key>) {
        if let Some(index) = turbo_index(button) {
            self.ports[port.index()].turbo[index].keyboard = key;
            self.save();
        }
    }

    /// Unbind one Turbo keyboard cell and persist.
    pub(crate) fn clear_turbo_keyboard(&mut self, port: PadPort, button: Button) {
        self.set_turbo_keyboard(port, button, None);
    }

    /// The NES button `pad_button` turbo-latches on `port`, if any.
    pub(crate) fn turbo_gamepad_button(
        &self,
        port: PadPort,
        pad_button: gilrs::Button,
    ) -> Option<Button> {
        self.ports[port.index()]
            .turbo
            .iter()
            .position(|slot| slot.gamepad == Some(pad_button))
            .map(|index| TURBO_BUTTONS[index])
    }

    /// The gamepad button bound to one Turbo cell, if any.
    pub(crate) fn turbo_gamepad_binding(
        &self,
        port: PadPort,
        button: Button,
    ) -> Option<gilrs::Button> {
        turbo_index(button).and_then(|index| self.ports[port.index()].turbo[index].gamepad)
    }

    /// Bind `pad_button` (or unbind with `None`) to one Turbo cell and persist.
    pub(crate) fn set_turbo_gamepad(
        &mut self,
        port: PadPort,
        button: Button,
        pad_button: Option<gilrs::Button>,
    ) {
        if let Some(index) = turbo_index(button) {
            self.ports[port.index()].turbo[index].gamepad = pad_button;
            self.save();
        }
    }

    /// Unbind one Turbo gamepad cell and persist.
    pub(crate) fn clear_turbo_gamepad(&mut self, port: PadPort, button: Button) {
        self.set_turbo_gamepad(port, button, None);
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
/// `input.json`, `hotkeys.json` and the Recent ROMs list.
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

/// Shared lenient slot encoding behind [`keyboard_slots`] and
/// [`gamepad_slots`].
///
/// A slot array persists as an array of names. Reading is deliberately
/// forgiving: a non-array container, non-string entries, unknown names and a
/// short or long array all degrade to unbound slots instead of failing the
/// whole config file.
mod slots {
    use serde::{Deserialize, Deserializer, Serialize, Serializer};

    pub(super) fn serialize<S, T, const N: usize>(
        slots: &[Option<T>; N],
        serializer: S,
        name: impl Fn(T) -> Option<&'static str>,
    ) -> Result<S::Ok, S::Error>
    where
        S: Serializer,
        T: Copy,
    {
        let names: Vec<Option<&str>> = slots.iter().map(|slot| slot.and_then(&name)).collect();
        names.serialize(serializer)
    }

    pub(super) fn deserialize<'de, D, T, const N: usize>(
        deserializer: D,
        parse: impl Fn(&str) -> Option<T>,
    ) -> Result<[Option<T>; N], D::Error>
    where
        D: Deserializer<'de>,
        T: Copy,
    {
        let value = serde_json::Value::deserialize(deserializer)?;
        let mut slots = [None; N];
        if let Some(values) = value.as_array() {
            for (slot, value) in slots.iter_mut().zip(values) {
                *slot = value.as_str().and_then(&parse);
            }
        }
        Ok(slots)
    }
}

/// Serde adapter for the keyboard slots: persist egui's stable key names.
mod keyboard_slots {
    use eframe::egui::Key;
    use serde::{Deserializer, Serializer};

    pub(super) fn serialize<S: Serializer>(
        slots: &[Option<Key>; 8],
        serializer: S,
    ) -> Result<S::Ok, S::Error> {
        super::slots::serialize(slots, serializer, |key| Some(Key::name(key)))
    }

    pub(super) fn deserialize<'de, D: Deserializer<'de>>(
        deserializer: D,
    ) -> Result<[Option<Key>; 8], D::Error> {
        super::slots::deserialize(deserializer, Key::from_name)
    }
}

/// Serde adapter for the gamepad slots: persist stable button names.
mod gamepad_slots {
    use gilrs::Button;
    use serde::{Deserializer, Serializer};

    use super::{gamepad_button_from_name, gamepad_button_name};

    pub(super) fn serialize<S: Serializer>(
        slots: &[Option<Button>; 8],
        serializer: S,
    ) -> Result<S::Ok, S::Error> {
        super::slots::serialize(slots, serializer, gamepad_button_name)
    }

    pub(super) fn deserialize<'de, D: Deserializer<'de>>(
        deserializer: D,
    ) -> Result<[Option<Button>; 8], D::Error> {
        super::slots::deserialize(deserializer, gamepad_button_from_name)
    }
}

/// Serde adapter for the Turbo slots: one object per A/B cell with an
/// optional keyboard key name and gamepad button name. Like the other slots,
/// a malformed entry degrades to unbound instead of failing the file.
mod turbo_slots {
    use eframe::egui::Key;
    use serde::{Deserialize, Deserializer, Serialize, Serializer};

    use super::{TurboBinding, gamepad_button_from_name, gamepad_button_name};

    #[derive(Serialize, Default)]
    struct PersistedTurbo {
        #[serde(default, skip_serializing_if = "Option::is_none")]
        keyboard: Option<String>,
        #[serde(default, skip_serializing_if = "Option::is_none")]
        gamepad: Option<String>,
    }

    pub(super) fn serialize<S: Serializer>(
        slots: &[TurboBinding; 2],
        serializer: S,
    ) -> Result<S::Ok, S::Error> {
        let persisted: Vec<PersistedTurbo> = slots
            .iter()
            .map(|slot| PersistedTurbo {
                keyboard: slot.keyboard.map(Key::name).map(str::to_owned),
                gamepad: slot
                    .gamepad
                    .and_then(gamepad_button_name)
                    .map(str::to_owned),
            })
            .collect();
        persisted.serialize(serializer)
    }

    pub(super) fn deserialize<'de, D: Deserializer<'de>>(
        deserializer: D,
    ) -> Result<[TurboBinding; 2], D::Error> {
        let value = serde_json::Value::deserialize(deserializer)?;
        let mut slots = [TurboBinding::default(); 2];
        if let Some(values) = value.as_array() {
            for (slot, value) in slots.iter_mut().zip(values) {
                let Some(object) = value.as_object() else {
                    continue;
                };
                slot.keyboard = object
                    .get("keyboard")
                    .and_then(|keyboard| keyboard.as_str())
                    .and_then(Key::from_name);
                slot.gamepad = object
                    .get("gamepad")
                    .and_then(|gamepad| gamepad.as_str())
                    .and_then(gamepad_button_from_name);
            }
        }
        Ok(slots)
    }
}

/// Lenient Pad Pin encoding: an object with a hex `uuid` and a display
/// `name`. A malformed entry degrades to Automatic instead of failing the
/// whole config file.
mod pin_slot {
    use serde::{Deserialize, Deserializer, Serialize, Serializer};

    use super::{PadPin, PadUuid};

    #[derive(Serialize, Deserialize)]
    struct PersistedPin {
        uuid: String,
        #[serde(default)]
        name: String,
    }

    pub(super) fn serialize<S: Serializer>(
        pin: &Option<PadPin>,
        serializer: S,
    ) -> Result<S::Ok, S::Error> {
        pin.as_ref()
            .map(|pin| PersistedPin {
                uuid: pin.uuid.to_hex(),
                name: pin.name.clone(),
            })
            .serialize(serializer)
    }

    pub(super) fn deserialize<'de, D: Deserializer<'de>>(
        deserializer: D,
    ) -> Result<Option<PadPin>, D::Error> {
        let value = serde_json::Value::deserialize(deserializer)?;
        let Some(object) = value.as_object() else {
            return Ok(None);
        };
        let Some(uuid) = object
            .get("uuid")
            .and_then(|uuid| uuid.as_str())
            .and_then(PadUuid::from_hex)
        else {
            return Ok(None);
        };
        let name = object
            .get("name")
            .and_then(|name| name.as_str())
            .unwrap_or_default()
            .to_owned();
        Ok(Some(PadPin { uuid, name }))
    }
}

/// One Turbo latch's runtime state: whether it is latched and where it is
/// in the six-frame on/off phase.
#[derive(Debug, Clone, Copy, Default)]
struct TurboLatch {
    active: bool,
    phase: u8,
}

/// The runtime Turbo latches and the combined A/B state resolved each frame.
///
/// Normal presses are counted rather than stored as one flag: a keyboard and
/// a gamepad can hold the same NES button, and the shared controller bit must
/// stay set until every source lets go. Turbo contributes one more source,
/// so `resolved = normal > 0 OR turbo phase ON`.
#[derive(Debug)]
pub(crate) struct TurboState {
    latches: [[TurboLatch; 2]; PadPort::ALL.len()],
    normal: [[u8; 2]; PadPort::ALL.len()],
    resolved: [[bool; 2]; PadPort::ALL.len()],
}

impl Default for TurboState {
    fn default() -> Self {
        Self {
            latches: [[TurboLatch::default(); 2]; PadPort::ALL.len()],
            normal: [[0; 2]; PadPort::ALL.len()],
            resolved: [[false; 2]; PadPort::ALL.len()],
        }
    }
}

impl TurboState {
    /// Frames the ON phase lasts: six-frame period, 50% duty, ten state
    /// changes per second at the NES frame rate.
    const ON_FRAMES: u8 = 3;
    const PERIOD_FRAMES: u8 = 6;

    /// A normal A/B press: counts the source and clears that Turbo latch.
    pub(crate) fn press(&mut self, port: PadPort, button: Button) {
        let Some(button_slot) = turbo_index(button) else {
            return;
        };
        let port_slot = port.index();
        self.normal[port_slot][button_slot] = self.normal[port_slot][button_slot].saturating_add(1);
        self.latches[port_slot][button_slot] = TurboLatch::default();
    }

    /// A normal A/B release: one source lets go.
    pub(crate) fn release(&mut self, port: PadPort, button: Button) {
        let Some(button_slot) = turbo_index(button) else {
            return;
        };
        let port_slot = port.index();
        self.normal[port_slot][button_slot] = self.normal[port_slot][button_slot].saturating_sub(1);
    }

    /// A fresh Turbo trigger press: toggles the latch unless the normal
    /// button is held. A new latch starts in the ON phase.
    pub(crate) fn toggle(&mut self, port: PadPort, button: Button) {
        let Some(button_slot) = turbo_index(button) else {
            return;
        };
        let port_slot = port.index();
        if self.normal[port_slot][button_slot] > 0 {
            return;
        }
        let latch = &mut self.latches[port_slot][button_slot];
        latch.active = !latch.active;
        latch.phase = 0;
    }

    /// Advance one emulated frame and return the A/B edges the combined
    /// state changed by.
    pub(crate) fn step_frame(&mut self) -> Vec<PadEdge> {
        let mut edges = Vec::new();
        for port in PadPort::ALL {
            for (button_slot, button) in TURBO_BUTTONS.into_iter().enumerate() {
                let port_slot = port.index();
                let latch = &mut self.latches[port_slot][button_slot];
                let turbo_on = latch.active && latch.phase < Self::ON_FRAMES;
                let resolved = self.normal[port_slot][button_slot] > 0 || turbo_on;
                if resolved != self.resolved[port_slot][button_slot] {
                    self.resolved[port_slot][button_slot] = resolved;
                    edges.push(if resolved {
                        PadEdge::Press(port, button)
                    } else {
                        PadEdge::Release(port, button)
                    });
                }
                if latch.active {
                    latch.phase = (latch.phase + 1) % Self::PERIOD_FRAMES;
                }
            }
        }
        edges
    }

    /// Clear every latch, keeping a button held by normal input held, and
    /// return the releases the clear itself needs.
    pub(crate) fn clear_all(&mut self) -> Vec<PadEdge> {
        self.clear(PadPort::ALL)
    }

    /// Clear one port's latches (its pad left) and return needed releases.
    pub(crate) fn clear_port(&mut self, port: PadPort) -> Vec<PadEdge> {
        self.clear([port])
    }

    fn clear(&mut self, ports: impl IntoIterator<Item = PadPort>) -> Vec<PadEdge> {
        let mut edges = Vec::new();
        for port in ports {
            for (button_slot, button) in TURBO_BUTTONS.into_iter().enumerate() {
                let port_slot = port.index();
                self.latches[port_slot][button_slot] = TurboLatch::default();
                if self.resolved[port_slot][button_slot] && self.normal[port_slot][button_slot] == 0
                {
                    self.resolved[port_slot][button_slot] = false;
                    edges.push(PadEdge::Release(port, button));
                }
            }
        }
        edges
    }

    /// Whether any latch is active.
    pub(crate) fn any_active(&self) -> bool {
        self.latches.iter().flatten().any(|latch| latch.active)
    }

    /// The status-bar suffix while any latch is active, in port then A/B
    /// order: ` | Turbo: P1 A, P2 B`.
    pub(crate) fn status_suffix(&self) -> Option<String> {
        let mut parts = Vec::new();
        for port in PadPort::ALL {
            for (button_slot, button) in TURBO_BUTTONS.into_iter().enumerate() {
                if self.latches[port.index()][button_slot].active {
                    parts.push(format!("P{} {}", port.number(), button_name(button)));
                }
            }
        }
        if parts.is_empty() {
            None
        } else {
            Some(format!(" | Turbo: {}", parts.join(", ")))
        }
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
    fn both_ports_default_to_the_same_gamepad_layout() {
        let config = InputConfig::default();
        let layout = [
            (gilrs::Button::South, Button::A),
            (gilrs::Button::East, Button::B),
            (gilrs::Button::Select, Button::Select),
            (gilrs::Button::Start, Button::Start),
            (gilrs::Button::DPadUp, Button::Up),
            (gilrs::Button::DPadDown, Button::Down),
            (gilrs::Button::DPadLeft, Button::Left),
            (gilrs::Button::DPadRight, Button::Right),
        ];
        for port in PadPort::ALL {
            for (pad_button, button) in layout {
                assert_eq!(
                    config.gamepad_button(port, pad_button),
                    Some(button),
                    "{port:?} {pad_button:?}"
                );
            }
            assert_eq!(config.gamepad_button(port, gilrs::Button::North), None);
        }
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
    fn gamepad_bindings_round_trip_through_the_store() {
        let store = temp_store("gamepad_roundtrip");
        let mut config = InputConfig::load_from(Some(store.clone()));
        config.ports[PadPort::B.index()].gamepad[button_index(Button::A)] =
            Some(gilrs::Button::West);
        config.save();

        let reloaded = InputConfig::load_from(Some(store.clone()));

        assert_eq!(reloaded, config);
        assert_eq!(
            reloaded.gamepad_button(PadPort::B, gilrs::Button::West),
            Some(Button::A)
        );
        cleanup(&store);
    }

    #[test]
    fn pad_pins_round_trip_through_the_store() {
        let store = temp_store("pin_roundtrip");
        let mut config = InputConfig::load_from(Some(store.clone()));
        let uuid = PadUuid::new([0xab; 16]);

        assert_eq!(config.pin(PadPort::A), None, "automatic by default");
        assert_eq!(
            config.set_pin(
                PadPort::A,
                Some(PadPin {
                    uuid,
                    name: "Pad A".to_owned(),
                })
            ),
            Ok(())
        );

        let reloaded = InputConfig::load_from(Some(store.clone()));

        assert_eq!(reloaded.pin(PadPort::A).map(|pin| pin.uuid), Some(uuid));
        assert_eq!(
            reloaded.pin(PadPort::A).map(|pin| pin.name.as_str()),
            Some("Pad A")
        );
        assert_eq!(reloaded.pin(PadPort::B), None);
        cleanup(&store);
    }

    #[test]
    fn a_version_one_file_migrates_its_bindings_and_defaults_pins_to_automatic() {
        let store = write_store(
            "migrate_pins",
            r#"{"version": 1, "ports": [
                {"keyboard": ["Z", null, null, null, null, null, null, null],
                 "gamepad": ["South", null, null, null, null, null, null, null]},
                {"keyboard": [], "gamepad": []}
            ]}"#,
        );

        let config = InputConfig::load_from(Some(store.clone()));

        assert_eq!(config.version, INPUT_CONFIG_VERSION);
        assert_eq!(config.pin(PadPort::A), None);
        assert_eq!(config.pin(PadPort::B), None);
        assert_eq!(config.keyboard_button(PadPort::A, Key::Z), Some(Button::A));
        assert_eq!(
            config.gamepad_button(PadPort::A, gilrs::Button::South),
            Some(Button::A)
        );
        cleanup(&store);
    }

    #[test]
    fn the_same_pad_pinned_to_both_ports_is_cleared_from_the_second() {
        let uuid = PadUuid::new([0xab; 16]).to_hex();
        let store = write_store(
            "pin_duplicate",
            &format!(
                r#"{{"version": 2, "ports": [
                    {{"pin": {{"uuid": "{uuid}", "name": "Pad"}}}},
                    {{"pin": {{"uuid": "{uuid}", "name": "Pad"}}}}
                ]}}"#
            ),
        );

        let config = InputConfig::load_from(Some(store.clone()));

        assert_eq!(
            config.pin(PadPort::A).map(|pin| pin.uuid),
            Some(PadUuid::new([0xab; 16]))
        );
        assert_eq!(config.pin(PadPort::B), None, "first port keeps the pin");
        cleanup(&store);
    }

    #[test]
    fn pinning_a_pad_owned_by_another_port_is_refused() {
        let store = temp_store("pin_conflict");
        let mut config = InputConfig::load_from(Some(store.clone()));
        let pin = PadPin {
            uuid: PadUuid::new([0xcd; 16]),
            name: "Pad".to_owned(),
        };

        assert_eq!(config.set_pin(PadPort::A, Some(pin.clone())), Ok(()));
        assert_eq!(config.set_pin(PadPort::B, Some(pin)), Err(PadPort::A));

        assert_eq!(config.pin(PadPort::B), None);
        cleanup(&store);
    }

    #[test]
    fn an_invalid_pin_entry_loads_as_automatic() {
        let store = write_store(
            "invalid_pin",
            r#"{"version": 2, "ports": [
                {"pin": {"uuid": "not-hex", "name": "Bad"}},
                {"pin": 42}
            ]}"#,
        );

        let config = InputConfig::load_from(Some(store.clone()));

        assert_eq!(config.pin(PadPort::A), None);
        assert_eq!(config.pin(PadPort::B), None);
        cleanup(&store);
    }

    #[test]
    fn unknown_gamepad_button_names_and_invalid_entries_load_as_unbound() {
        let store = write_store(
            "unknown_gamepad",
            r#"{"version": 1, "ports": [
                {"gamepad": ["South", "NotAPadButton", null, null, "DPadUp", 42, null, null]},
                {"gamepad": []}
            ]}"#,
        );

        let config = InputConfig::load_from(Some(store.clone()));

        assert_eq!(
            config.gamepad_button(PadPort::A, gilrs::Button::South),
            Some(Button::A)
        );
        assert_eq!(
            config.gamepad_button(PadPort::A, gilrs::Button::DPadUp),
            Some(Button::Up)
        );
        assert_eq!(port(&config, PadPort::A).gamepad[1], None, "unknown name");
        assert_eq!(
            port(&config, PadPort::A).gamepad[5],
            None,
            "non-string entry"
        );
        cleanup(&store);
    }

    #[test]
    fn gamepad_duplicates_are_cleared_per_port_with_the_first_row_winning() {
        let store = write_store(
            "gamepad_duplicates",
            r#"{"version": 1, "ports": [
                {"gamepad": ["South", "South", "East", null, null, null, null, null]},
                {"gamepad": ["South", "East", "East", null, null, null, null, null]}
            ]}"#,
        );

        let config = InputConfig::load_from(Some(store.clone()));

        assert_eq!(
            port(&config, PadPort::A).gamepad[0],
            Some(gilrs::Button::South)
        );
        assert_eq!(
            port(&config, PadPort::A).gamepad[1],
            None,
            "same-port duplicate"
        );
        assert_eq!(
            port(&config, PadPort::A).gamepad[2],
            Some(gilrs::Button::East)
        );
        assert_eq!(
            port(&config, PadPort::B).gamepad[0],
            Some(gilrs::Button::South),
            "the same button is allowed on another port"
        );
        assert_eq!(
            port(&config, PadPort::B).gamepad[1],
            Some(gilrs::Button::East)
        );
        assert_eq!(
            port(&config, PadPort::B).gamepad[2],
            None,
            "port two's own duplicate"
        );
        cleanup(&store);
    }

    #[test]
    fn gamepad_button_names_round_trip_for_every_bindable_button() {
        for button in [
            gilrs::Button::South,
            gilrs::Button::East,
            gilrs::Button::North,
            gilrs::Button::West,
            gilrs::Button::C,
            gilrs::Button::Z,
            gilrs::Button::LeftTrigger,
            gilrs::Button::LeftTrigger2,
            gilrs::Button::RightTrigger,
            gilrs::Button::RightTrigger2,
            gilrs::Button::Select,
            gilrs::Button::Start,
            gilrs::Button::Mode,
            gilrs::Button::LeftThumb,
            gilrs::Button::RightThumb,
            gilrs::Button::DPadUp,
            gilrs::Button::DPadDown,
            gilrs::Button::DPadLeft,
            gilrs::Button::DPadRight,
        ] {
            let name = gamepad_button_name(button).expect("bindable");
            assert_eq!(gamepad_button_from_name(name), Some(button), "{name}");
        }
        assert_eq!(gamepad_button_name(gilrs::Button::Unknown), None);
        assert_eq!(gamepad_button_from_name("Unknown"), None);
        assert_eq!(gamepad_button_from_name("NotAPadButton"), None);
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
    fn capture_only_consumes_a_press_from_the_target_ports_pad() {
        let from_a = PadPress {
            port: PadPort::A,
            button: gilrs::Button::South,
        };
        let from_b = PadPress {
            port: PadPort::B,
            button: gilrs::Button::East,
        };
        let target_b = BindingTarget::new(PadPort::B, Button::A);

        assert_eq!(
            captured_pad_button(target_b, [Some(from_a), None]),
            None,
            "a press on port A never binds port B's cell"
        );
        assert_eq!(
            captured_pad_button(target_b, [Some(from_a), Some(from_b)]),
            Some(gilrs::Button::East),
            "the target port's own press wins"
        );
        assert_eq!(
            captured_pad_button(
                BindingTarget::new(PadPort::A, Button::B),
                [Some(from_a), Some(from_b)]
            ),
            Some(gilrs::Button::South)
        );
    }

    #[test]
    fn pad_status_prefers_the_initialization_error_over_a_missing_pad() {
        assert_eq!(pad_status(None, None, None), PadStatus::Waiting);
        assert_eq!(
            pad_status(Some("Pad"), None, None),
            PadStatus::Connected("Pad")
        );
        assert_eq!(
            pad_status(None, Some("no device"), None),
            PadStatus::Unavailable("no device")
        );
        assert_eq!(
            pad_status(Some("Pad"), Some("no device"), None),
            PadStatus::Unavailable("no device"),
            "the failure reason is distinct from a padless system"
        );
    }

    #[test]
    fn pad_status_names_the_pinned_pad_while_it_is_absent() {
        assert_eq!(
            pad_status(None, None, Some("Pinned Pad")),
            PadStatus::WaitingFor("Pinned Pad")
        );
        assert_eq!(
            pad_status(Some("Live Pad"), None, Some("Pinned Pad")),
            PadStatus::Connected("Live Pad"),
            "a connected pad wins over the pin label"
        );
        assert_eq!(
            pad_status(None, Some("no device"), Some("Pinned Pad")),
            PadStatus::Unavailable("no device"),
        );
    }

    #[test]
    fn pad_assignment_follows_pins_then_connection_order() {
        let a = PadUuid::new([0x0a; 16]);
        let b = PadUuid::new([0x0b; 16]);
        let absent = PadUuid::new([0xff; 16]);
        let mut config = InputConfig::default();

        assert_eq!(config.pad_assignment(&[a, b]), [Some(0), Some(1)]);
        assert_eq!(config.pad_assignment(&[a]), [Some(0), None]);

        config
            .set_pin(
                PadPort::A,
                Some(PadPin {
                    uuid: b,
                    name: "B".to_owned(),
                }),
            )
            .unwrap();
        assert_eq!(
            config.pad_assignment(&[a, b]),
            [Some(1), Some(0)],
            "the pinned pad takes A even when it connected second"
        );

        config
            .set_pin(
                PadPort::A,
                Some(PadPin {
                    uuid: absent,
                    name: "Gone".to_owned(),
                }),
            )
            .unwrap();
        assert_eq!(
            config.pad_assignment(&[a, b]),
            [None, Some(0)],
            "A stays reserved for the absent pin; B takes the first pad"
        );
    }

    #[test]
    fn a_duplicate_pin_does_not_reserve_the_second_port() {
        let a = PadUuid::new([0x0a; 16]);
        let b = PadUuid::new([0x0b; 16]);
        let mut config = InputConfig::default();
        config.ports[PadPort::A.index()].pin = Some(PadPin {
            uuid: a,
            name: "A".to_owned(),
        });
        config.ports[PadPort::B.index()].pin = Some(PadPin {
            uuid: a,
            name: "A again".to_owned(),
        });

        assert_eq!(
            config.pad_assignment(&[a, b]),
            [Some(0), Some(1)],
            "the second port falls back to connection order"
        );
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
    fn a_malformed_slot_container_unbinds_only_its_field() {
        let store = write_store(
            "malformed_container",
            r#"{"version": 1, "ports": [
                {"keyboard": null, "gamepad": ["South", 7, "East", null, null, null, null, null]},
                {"keyboard": ["K", null, null, null, null, null, null, null], "gamepad": 42}
            ]}"#,
        );

        let config = InputConfig::load_from(Some(store.clone()));

        assert_eq!(
            port(&config, PadPort::A).keyboard,
            [None; 8],
            "a null keyboard container degrades to unbound"
        );
        assert_eq!(
            port(&config, PadPort::A).gamepad[0],
            Some(gilrs::Button::South),
            "the rest of the file survives"
        );
        assert_eq!(
            port(&config, PadPort::A).gamepad[1],
            None,
            "a non-string entry unbinds only its slot"
        );
        assert_eq!(
            port(&config, PadPort::A).gamepad[2],
            Some(gilrs::Button::East)
        );
        assert_eq!(
            port(&config, PadPort::B).keyboard[0],
            Some(Key::K),
            "the other port's bindings survive"
        );
        assert_eq!(
            port(&config, PadPort::B).gamepad,
            [None; 8],
            "a non-array gamepad container degrades to unbound, not defaults"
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
    fn the_left_stick_presses_directions_only_at_the_deadzone() {
        let cases = [
            (Button::Up, 0.0, 0.5),
            (Button::Down, 0.0, -0.5),
            (Button::Left, -0.5, 0.0),
            (Button::Right, 0.5, 0.0),
        ];
        for (button, x, y) in cases {
            assert!(stick_pressed(button, x, y), "{button:?} at 0.5");
            assert!(
                !stick_pressed(button, x * 0.98, y * 0.98),
                "{button:?} at 0.49"
            );
        }
        assert!(!stick_pressed(Button::A, 1.0, 1.0), "only directions");
    }

    #[test]
    fn gamepad_state_translates_per_port_bindings_and_the_stick() {
        let config = InputConfig::default();
        let pressed = [gilrs::Button::South, gilrs::Button::DPadLeft];

        let state =
            config.gamepad_pressed(PadPort::A, |button| pressed.contains(&button), (0.0, 0.5));

        assert!(state[button_index(Button::A)]);
        assert!(state[button_index(Button::Left)]);
        assert!(state[button_index(Button::Up)], "the stick presses Up");
        assert!(!state[button_index(Button::B)]);

        let mut config = InputConfig::default();
        config.ports[PadPort::B.index()].gamepad[button_index(Button::A)] =
            Some(gilrs::Button::West);
        let west_pressed = |button| button == gilrs::Button::West;
        let port_b = config.gamepad_pressed(PadPort::B, west_pressed, (0.0, 0.0));
        let port_a = config.gamepad_pressed(PadPort::A, west_pressed, (0.0, 0.0));
        assert!(port_b[button_index(Button::A)]);
        assert_eq!(port_a, [false; 8], "port A does not see port B's binding");
    }

    #[test]
    fn the_stick_presses_directions_even_with_no_gamepad_bindings() {
        let mut config = InputConfig::default();
        config.ports[PadPort::A.index()].gamepad = [None; 8];

        let state = config.gamepad_pressed(PadPort::A, |_| false, (0.5, 0.0));

        assert!(state[button_index(Button::Right)]);
        assert_eq!(state.iter().filter(|pressed| **pressed).count(), 1);
    }

    #[test]
    fn held_state_diffing_emits_one_edge_per_change_without_repeats() {
        let mut held = [false; 8];
        let mut pressed = [false; 8];
        pressed[button_index(Button::A)] = true;
        pressed[button_index(Button::Up)] = true;

        assert_eq!(
            changed_edges(PadPort::A, &mut held, pressed),
            vec![
                PadEdge::Press(PadPort::A, Button::A),
                PadEdge::Press(PadPort::A, Button::Up),
            ]
        );
        assert!(
            changed_edges(PadPort::A, &mut held, pressed).is_empty(),
            "holding emits no repeats"
        );

        pressed[button_index(Button::A)] = false;
        assert_eq!(
            changed_edges(PadPort::B, &mut held, pressed),
            vec![PadEdge::Release(PadPort::B, Button::A)],
            "the edge carries the port"
        );
        assert!(
            held[button_index(Button::Up)],
            "unchanged buttons stay held"
        );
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

    #[test]
    fn gamepad_capture_assigns_a_free_button_and_persists() {
        let store = temp_store("gamepad_capture");
        let mut config = InputConfig::load_from(Some(store.clone()));
        let target = BindingTarget::new(PadPort::B, Button::Start);

        assert_eq!(
            config.capture_gamepad(target, gilrs::Button::West),
            CaptureResult::Assigned
        );
        assert_eq!(
            config.gamepad_binding(PadPort::B, Button::Start),
            Some(gilrs::Button::West)
        );
        assert_eq!(
            InputConfig::load_from(Some(store.clone())).gamepad_binding(PadPort::B, Button::Start),
            Some(gilrs::Button::West)
        );
        cleanup(&store);
    }

    #[test]
    fn gamepad_capture_refuses_a_button_owned_in_the_same_port() {
        let mut config = InputConfig::default();
        let target = BindingTarget::new(PadPort::A, Button::B);

        assert_eq!(
            config.capture_gamepad(target, gilrs::Button::South),
            CaptureResult::Conflict(BindingTarget::new(PadPort::A, Button::A))
        );
        assert_eq!(
            config.gamepad_binding(PadPort::A, Button::B),
            Some(gilrs::Button::East),
            "the target keeps its old binding"
        );
    }

    #[test]
    fn the_same_gamepad_button_may_bind_on_another_port() {
        let mut config = InputConfig::default();
        config.set_gamepad(PadPort::A, Button::A, Some(gilrs::Button::West));

        assert_eq!(
            config.capture_gamepad(
                BindingTarget::new(PadPort::B, Button::A),
                gilrs::Button::West
            ),
            CaptureResult::Assigned
        );
        assert_eq!(
            config.gamepad_binding(PadPort::A, Button::A),
            Some(gilrs::Button::West)
        );
        assert_eq!(
            config.gamepad_binding(PadPort::B, Button::A),
            Some(gilrs::Button::West)
        );
    }

    #[test]
    fn gamepad_owner_is_scoped_to_one_port() {
        let mut config = InputConfig::default();
        config.set_gamepad(PadPort::B, Button::Down, Some(gilrs::Button::West));

        assert_eq!(
            config.gamepad_owner(PadPort::B, gilrs::Button::West),
            Some(BindingTarget::new(PadPort::B, Button::Down))
        );
        assert_eq!(config.gamepad_owner(PadPort::A, gilrs::Button::West), None);
    }

    #[test]
    fn capture_of_the_gamepad_button_already_on_the_target_is_a_no_op_success() {
        let mut config = InputConfig::default();
        let target = BindingTarget::new(PadPort::A, Button::A);

        assert_eq!(
            config.capture_gamepad(target, gilrs::Button::South),
            CaptureResult::Assigned
        );
        assert_eq!(
            config.gamepad_binding(PadPort::A, Button::A),
            Some(gilrs::Button::South)
        );
    }

    #[test]
    fn clear_gamepad_unbinds_only_the_named_cell_and_persists() {
        let store = temp_store("clear_gamepad");
        let mut config = InputConfig::load_from(Some(store.clone()));

        config.clear_gamepad(PadPort::A, Button::A);

        assert_eq!(config.gamepad_binding(PadPort::A, Button::A), None);
        assert_eq!(
            config.gamepad_binding(PadPort::A, Button::B),
            Some(gilrs::Button::East)
        );
        let reloaded = InputConfig::load_from(Some(store.clone()));
        assert_eq!(reloaded.gamepad_binding(PadPort::A, Button::A), None);
        assert_eq!(
            reloaded.gamepad_binding(PadPort::A, Button::B),
            Some(gilrs::Button::East)
        );
        cleanup(&store);
    }

    #[test]
    fn turbo_defaults_are_triggers_and_unbound_keyboard() {
        let config = InputConfig::default();

        for port in PadPort::ALL {
            assert_eq!(
                config.turbo_gamepad_binding(port, Button::A),
                Some(gilrs::Button::LeftTrigger)
            );
            assert_eq!(
                config.turbo_gamepad_binding(port, Button::B),
                Some(gilrs::Button::RightTrigger)
            );
            assert_eq!(config.turbo_keyboard_binding(port, Button::A), None);
            assert_eq!(config.turbo_keyboard_binding(port, Button::B), None);
        }
        assert_eq!(
            config.turbo_gamepad_binding(PadPort::A, Button::Start),
            None,
            "Turbo has slots only for A and B"
        );
    }

    #[test]
    fn a_version_two_file_migrates_with_turbo_defaults() {
        let store = write_store(
            "migrate_turbo",
            r#"{"version": 2, "ports": [
                {"keyboard": ["Z", null, null, null, null, null, null, null],
                 "gamepad": ["South", null, null, null, null, null, null, null]},
                {"keyboard": [], "gamepad": []}
            ]}"#,
        );

        let config = InputConfig::load_from(Some(store.clone()));

        assert_eq!(config.version, INPUT_CONFIG_VERSION);
        assert_eq!(config.keyboard_button(PadPort::A, Key::Z), Some(Button::A));
        assert_eq!(
            config.turbo_gamepad_binding(PadPort::A, Button::A),
            Some(gilrs::Button::LeftTrigger),
            "the missing Turbo field takes its default"
        );
        assert_eq!(
            config.turbo_gamepad_binding(PadPort::B, Button::B),
            Some(gilrs::Button::RightTrigger)
        );
        cleanup(&store);
    }

    #[test]
    fn turbo_bindings_round_trip_through_the_store() {
        let store = temp_store("turbo_roundtrip");
        let mut config = InputConfig::load_from(Some(store.clone()));
        config.set_turbo_keyboard(PadPort::A, Button::A, Some(Key::Q));
        config.set_turbo_gamepad(PadPort::B, Button::B, Some(gilrs::Button::RightTrigger2));

        let reloaded = InputConfig::load_from(Some(store.clone()));

        assert_eq!(reloaded, config);
        assert_eq!(
            reloaded.turbo_keyboard_binding(PadPort::A, Button::A),
            Some(Key::Q)
        );
        assert_eq!(
            reloaded.turbo_gamepad_binding(PadPort::B, Button::B),
            Some(gilrs::Button::RightTrigger2)
        );
        cleanup(&store);
    }

    #[test]
    fn turbo_bindings_share_the_normal_conflict_namespace() {
        let mut config = InputConfig::default();
        let normal_a = BindingTarget::new(PadPort::A, Button::A);
        let turbo_a = BindingTarget::turbo(PadPort::A, Button::A);
        let turbo_b = BindingTarget::turbo(PadPort::A, Button::B);

        assert_eq!(
            config.capture_key(normal_a, Key::Q),
            CaptureResult::Assigned
        );
        assert_eq!(
            config.capture_key(turbo_b, Key::Q),
            CaptureResult::Conflict(normal_a),
            "a turbo cell cannot steal a normal key"
        );
        assert_eq!(
            config.capture_key(turbo_a, Key::Q),
            CaptureResult::Conflict(normal_a),
            "the same key on the same NES button is still a different cell"
        );
        assert_eq!(config.capture_key(turbo_a, Key::K), CaptureResult::Assigned);
        assert_eq!(
            config.keyboard_owner(Key::K),
            Some(turbo_a),
            "the owner carries the Turbo flag"
        );

        assert_eq!(
            config.capture_gamepad(normal_a, gilrs::Button::South),
            CaptureResult::Assigned
        );
        assert_eq!(
            config.capture_gamepad(turbo_b, gilrs::Button::South),
            CaptureResult::Conflict(normal_a)
        );
        assert_eq!(
            config.capture_gamepad(
                BindingTarget::turbo(PadPort::B, Button::A),
                gilrs::Button::North
            ),
            CaptureResult::Assigned,
            "gamepad conflicts stay per port"
        );
    }

    #[test]
    fn sanitize_keeps_normal_bindings_over_turbo_duplicates() {
        let store = write_store(
            "turbo_duplicates",
            r#"{"version": 3, "ports": [
                {"keyboard": ["Z", null, null, null, null, null, null, null],
                 "gamepad": ["South", null, null, null, null, null, null, null],
                 "turbo": [{"keyboard": "Z", "gamepad": "South"},
                           {"keyboard": "X", "gamepad": "East"}]},
                {"keyboard": [], "gamepad": [],
                 "turbo": [{"keyboard": "Escape", "gamepad": null}, {}]}
            ]}"#,
        );

        let config = InputConfig::load_from(Some(store.clone()));

        assert_eq!(config.turbo_keyboard_binding(PadPort::A, Button::A), None);
        assert_eq!(config.turbo_gamepad_binding(PadPort::A, Button::A), None);
        assert_eq!(
            config.turbo_keyboard_binding(PadPort::A, Button::B),
            Some(Key::X)
        );
        assert_eq!(
            config.turbo_gamepad_binding(PadPort::A, Button::B),
            Some(gilrs::Button::East)
        );
        assert_eq!(
            config.turbo_keyboard_binding(PadPort::B, Button::A),
            None,
            "Escape stays reserved"
        );
        cleanup(&store);
    }

    #[test]
    fn a_turbo_latch_fires_three_frames_on_and_three_off() {
        let mut turbo = TurboState::default();
        turbo.toggle(PadPort::A, Button::A);

        assert_eq!(turbo.status_suffix().as_deref(), Some(" | Turbo: P1 A"));
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Press(PadPort::A, Button::A)]
        );
        assert!(turbo.step_frame().is_empty(), "second ON frame");
        assert!(turbo.step_frame().is_empty(), "third ON frame");
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Release(PadPort::A, Button::A)]
        );
        assert!(turbo.step_frame().is_empty(), "second OFF frame");
        assert!(turbo.step_frame().is_empty(), "third OFF frame");
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Press(PadPort::A, Button::A)],
            "the six-frame period repeats"
        );

        turbo.toggle(PadPort::A, Button::A);
        assert_eq!(turbo.status_suffix(), None);
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Release(PadPort::A, Button::A)]
        );
    }

    #[test]
    fn a_normal_press_clears_the_latch_without_dropping_the_button() {
        let mut turbo = TurboState::default();
        turbo.toggle(PadPort::A, Button::A);
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Press(PadPort::A, Button::A)]
        );

        turbo.press(PadPort::A, Button::A);

        assert_eq!(turbo.status_suffix(), None, "the latch is released");
        assert!(
            turbo.step_frame().is_empty(),
            "the normal press keeps the button held"
        );

        turbo.release(PadPort::A, Button::A);
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Release(PadPort::A, Button::A)]
        );
    }

    #[test]
    fn a_turbo_press_is_ignored_while_the_normal_button_is_held() {
        let mut turbo = TurboState::default();
        turbo.press(PadPort::A, Button::A);
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Press(PadPort::A, Button::A)]
        );

        turbo.toggle(PadPort::A, Button::A);

        assert_eq!(turbo.status_suffix(), None);
        turbo.release(PadPort::A, Button::A);
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Release(PadPort::A, Button::A)]
        );
    }

    #[test]
    fn normal_holds_from_two_sources_are_counted() {
        let mut turbo = TurboState::default();
        turbo.press(PadPort::A, Button::B);
        turbo.press(PadPort::A, Button::B);
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Press(PadPort::A, Button::B)]
        );

        turbo.release(PadPort::A, Button::B);
        assert!(turbo.step_frame().is_empty(), "one source still holds");

        turbo.release(PadPort::A, Button::B);
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Release(PadPort::A, Button::B)]
        );
    }

    #[test]
    fn clear_all_releases_latched_buttons() {
        let mut turbo = TurboState::default();
        turbo.toggle(PadPort::B, Button::B);
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Press(PadPort::B, Button::B)]
        );

        assert_eq!(
            turbo.clear_all(),
            vec![PadEdge::Release(PadPort::B, Button::B)]
        );
        assert!(!turbo.any_active());
        assert!(turbo.step_frame().is_empty());
    }

    #[test]
    fn a_cleared_latch_does_not_reemit_its_release() {
        let mut turbo = TurboState::default();
        turbo.toggle(PadPort::A, Button::A);
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Press(PadPort::A, Button::A)]
        );

        assert_eq!(
            turbo.clear_all(),
            vec![PadEdge::Release(PadPort::A, Button::A)]
        );
        assert!(
            turbo.step_frame().is_empty(),
            "the clear's release must be forwarded, not replayed through the resolver"
        );
    }

    #[test]
    fn status_suffix_lists_latches_in_port_then_button_order() {
        let mut turbo = TurboState::default();
        turbo.toggle(PadPort::B, Button::B);
        turbo.toggle(PadPort::A, Button::B);
        turbo.toggle(PadPort::A, Button::A);

        assert_eq!(
            turbo.status_suffix().as_deref(),
            Some(" | Turbo: P1 A, P1 B, P2 B")
        );
    }

    #[test]
    fn turbo_ignores_buttons_other_than_a_and_b() {
        let mut turbo = TurboState::default();

        turbo.toggle(PadPort::A, Button::Up);
        turbo.press(PadPort::A, Button::Up);

        assert_eq!(turbo.status_suffix(), None);
        assert!(turbo.step_frame().is_empty());
    }
}
