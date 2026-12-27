//! The front end's input mapping: per-[`PadPort`] keyboard and gamepad
//! bindings, Pad Pins, their defaults, named-table TOML persistence and pure
//! edge translation.
//!
//! The model is deliberately free of window and device state so the mapping
//! rules (defaults, sanitizing, lookup, repeat suppression) are unit-tested
//! without an egui context or a real gamepad. Bindings persist by egui's
//! stable [`Key::name`]; an unknown name loads as unbound.

use std::path::PathBuf;

use eframe::egui;
use eframe::egui::Key;
use nes_core::nes::controller::Button;
use rust_i18n::t;
use serde::{Deserialize, Serialize};

use crate::config::{self, CommitOutcome, Store};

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

/// The user-facing name and the stable TOML key of an NES button, in one
/// match so a new button cannot update one and forget the other.
fn button_texts(button: Button) -> (&'static str, &'static str) {
    match button {
        Button::A => ("A", "a"),
        Button::B => ("B", "b"),
        Button::Select => ("Select", "select"),
        Button::Start => ("Start", "start"),
        Button::Up => ("Up", "up"),
        Button::Down => ("Down", "down"),
        Button::Left => ("Left", "left"),
        Button::Right => ("Right", "right"),
    }
}

/// The user-facing name of an NES button, in canonical order.
pub(crate) fn button_name(button: Button) -> &'static str {
    button_texts(button).0
}

/// The stable TOML key for an NES button: its name lowercased (`a`, `b`,
/// `select`, ...). The keyboard, gamepad and Turbo tables all use it.
fn button_key(button: Button) -> &'static str {
    button_texts(button).1
}

/// One cell a capture can bind: a NES button on a port (normal or Turbo),
/// or one of Player 1's Playback Speed bindings.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum BindingTarget {
    Normal { port: PadPort, button: Button },
    Turbo { port: PadPort, button: Button },
    Speed(SpeedKind),
}

impl BindingTarget {
    pub(crate) fn new(port: PadPort, button: Button) -> Self {
        Self::Normal { port, button }
    }

    pub(crate) fn turbo(port: PadPort, button: Button) -> Self {
        Self::Turbo { port, button }
    }

    /// A Playback Speed cell always belongs to Pad Port A (Player 1).
    pub(crate) fn speed(kind: SpeedKind) -> Self {
        Self::Speed(kind)
    }

    pub(crate) fn port(self) -> PadPort {
        match self {
            Self::Normal { port, .. } | Self::Turbo { port, .. } => port,
            Self::Speed(_) => PadPort::A,
        }
    }

    /// The cell name shown to the user: `A` or `Turbo A`. The button name is a
    /// NES button name and stays untranslated; the `Turbo` prefix is a catalog
    /// entry so a translation can put it in its own word order.
    pub(crate) fn label(self) -> String {
        match self {
            Self::Turbo { button, .. } => {
                t!("input.turbo_button", button = button_name(button)).into_owned()
            }
            Self::Normal { button, .. } => button_name(button).to_owned(),
            Self::Speed(kind) => match kind {
                SpeedKind::Fast => t!("input.speed.fast").into_owned(),
                SpeedKind::Slow => t!("input.speed.slow").into_owned(),
            },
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
    presses[target.port().index()].map(|press| press.button)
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

/// A Turbo trigger edge from a gamepad or the keyboard, or a port losing
/// its pad.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum TurboEdge {
    /// A fresh Turbo A/B trigger press (Latch mode).
    Press(PadPort, Button),
    /// A Hold binding went down (Hold mode).
    Engage(PadPort, Button),
    /// A Hold binding let go (Hold mode).
    Disengage(PadPort, Button),
    /// The pad left this port: clear its Turbo latches and Holds.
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

/// One Pad Port's Turbo Mode: how its Turbo A/B bindings drive autofire.
/// Latch (the default) toggles on a fresh press; Hold runs only while a
/// Turbo binding is physically held.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub(crate) enum TurboMode {
    /// A fresh Turbo press toggles autofire until pressed again or the
    /// corresponding normal A/B input clears it.
    #[default]
    Latch,
    /// Autofire runs only while a Turbo binding is held.
    Hold,
}

impl TurboMode {
    pub(crate) const ALL: [Self; 2] = [Self::Latch, Self::Hold];

    /// The persisted word for this mode.
    pub(crate) fn name(self) -> &'static str {
        match self {
            Self::Latch => "latch",
            Self::Hold => "hold",
        }
    }

    /// Parse a persisted mode word; unknown words load as Latch.
    fn from_name(name: &str) -> Option<Self> {
        Self::ALL.into_iter().find(|mode| mode.name() == name)
    }

    /// The Turbo edge a binding going down reports in this mode: a Latch
    /// press toggles, a Hold press engages. Both device front ends (the
    /// keyboard router and the gamepad poll) translate through here, so a
    /// Turbo binding means the same thing from either device.
    pub(crate) fn down_edge(self, port: PadPort, button: Button) -> TurboEdge {
        match self {
            Self::Latch => TurboEdge::Press(port, button),
            Self::Hold => TurboEdge::Engage(port, button),
        }
    }

    /// The Input window label for this mode.
    pub(crate) fn label(self) -> String {
        match self {
            Self::Latch => t!("input.turbo_mode.latch").into_owned(),
            Self::Hold => t!("input.turbo_mode.hold").into_owned(),
        }
    }
}

/// What device Pad Port 2 presents: a standard gamepad (the default) or
/// the NES Zapper. Selecting the Zapper suppresses every
/// standard Port 2 source (keyboard, gamepad, Pad Pin and Turbo) while
/// their stored bindings are preserved, so switching back restores them.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub(crate) enum Port2Device {
    /// A standard gamepad on Port 2, driven by the stored bindings.
    #[default]
    Gamepad,
    /// The Zapper on Port 2; Port 2's pad inputs are suppressed.
    Zapper,
}

impl Port2Device {
    pub(crate) const ALL: [Self; 2] = [Self::Gamepad, Self::Zapper];

    /// The persisted word for this device.
    pub(crate) fn name(self) -> &'static str {
        match self {
            Self::Gamepad => "gamepad",
            Self::Zapper => "zapper",
        }
    }

    /// Parse a persisted device word; unknown words load as Gamepad.
    fn from_name(name: &str) -> Option<Self> {
        Self::ALL.into_iter().find(|device| device.name() == name)
    }

    /// The Input window label for this device.
    pub(crate) fn label(self) -> String {
        match self {
            Self::Gamepad => t!("input.device.gamepad").into_owned(),
            Self::Zapper => t!("input.device.zapper").into_owned(),
        }
    }
}

/// One Turbo cell's host bindings: an optional keyboard key and gamepad
/// button that latch the same NES button.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub(crate) struct TurboBinding {
    pub(crate) keyboard: Option<Key>,
    pub(crate) gamepad: Option<gilrs::Button>,
}

/// One Playback Speed cell's host bindings (Player 1 only): an optional
/// keyboard key and gamepad button that momentarily hold the speed.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub(crate) struct SpeedBinding {
    pub(crate) keyboard: Option<Key>,
    pub(crate) gamepad: Option<gilrs::Button>,
}

/// One port's bindings: eight keyboard slots indexed by [`BUTTONS`] order.
///
/// The profile is the runtime model; the named-table shape it persists as
/// lives beside it in [`PersistedPort`]. Turbo holds two more slots, one per
/// [`TURBO_BUTTONS`] entry.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct PortProfile {
    pub(crate) keyboard: [Option<Key>; 8],
    pub(crate) gamepad: [Option<gilrs::Button>; 8],
    /// Turbo A/B triggers: optional keyboard key and gamepad button each.
    pub(crate) turbo: [TurboBinding; 2],
    /// How this port's Turbo bindings drive autofire.
    pub(crate) turbo_mode: TurboMode,
    /// Pad Pin: the gamepad reserved for this port, if any.
    pub(crate) pin: Option<PadPin>,
}

impl Default for PortProfile {
    fn default() -> Self {
        Self {
            keyboard: [None; 8],
            gamepad: default_gamepad_slots(),
            turbo: default_turbo_slots(),
            turbo_mode: TurboMode::default(),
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

/// Playback Speed defaults (Player 1 only): gamepad triggers, no keyboard.
fn default_speed_slots() -> [SpeedBinding; 2] {
    [
        SpeedBinding {
            keyboard: None,
            gamepad: default_speed_gamepad(SpeedKind::Fast),
        },
        SpeedBinding {
            keyboard: None,
            gamepad: default_speed_gamepad(SpeedKind::Slow),
        },
    ]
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

/// The input mapping: two port profiles. `store` is where mutations write;
/// it is not part of the file.
#[derive(Debug, Clone)]
pub(crate) struct InputConfig {
    pub(crate) ports: [PortProfile; 2],
    /// Player 1's Playback Speed bindings, indexed by [`SpeedKind::index`].
    /// Kept out of the port profiles: Playback Speed exists only on Port A.
    pub(crate) speed: [SpeedBinding; 2],
    /// The device Pad Port 2 presents. Kept out of the port profiles for
    /// the same reason as `speed`: it exists only on Port B, and the
    /// profiles keep holding the (preserved) gamepad bindings either way.
    pub(crate) port2_device: Port2Device,
    /// The outcome of the last commit, for the capture paths whose
    /// result type stays [`CaptureResult`].
    last_commit: CommitOutcome,
    store: Store,
}

/// Two configs are equal when their persisted contents are: the store
/// path and the last commit's outcome are where they live and what
/// happened there, not what the mapping means.
impl PartialEq for InputConfig {
    fn eq(&self, other: &Self) -> bool {
        self.ports == other.ports
            && self.speed == other.speed
            && self.port2_device == other.port2_device
    }
}

impl Eq for InputConfig {}

impl Default for InputConfig {
    fn default() -> Self {
        Self {
            ports: [PortProfile::player_one(), PortProfile::default()],
            speed: default_speed_slots(),
            port2_device: Port2Device::default(),
            last_commit: CommitOutcome::Persisted,
            store: Store::default(),
        }
    }
}

impl InputConfig {
    /// Load the `[input]` section from the shared settings file, falling back
    /// to defaults.
    pub(crate) fn load() -> Self {
        Self::load_from(config::settings_path())
    }

    /// The test seam behind [`Self::load`].
    ///
    /// A missing file or section yields defaults. An `[input]` section that
    /// cannot be deserialized logs one warning and yields defaults too;
    /// unknown binding names only unbind their own cell. The store is kept so
    /// the next mutation repairs the file.
    pub(crate) fn load_from(store: Option<PathBuf>) -> Self {
        let store = Store::at(store);
        let mut config = match store.read_section::<PersistedInput>(&["input"], "input config") {
            Some(persisted) => {
                let (ports, speed, port2_device) = persisted.into_ports();
                Self {
                    ports,
                    speed,
                    port2_device,
                    last_commit: CommitOutcome::Persisted,
                    store,
                }
            }
            None => Self {
                store,
                ..Self::default()
            },
        };
        config.sanitize();
        config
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
    /// before Turbo and Playback Speed cells, and `Escape` is reserved for
    /// capture cancel.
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
        for slot in &mut self.speed {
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

    /// Gamepad conflicts are per port (normal cells win before Turbo and,
    /// on Port A, Playback Speed), and a pad is pinned to at most one port.
    fn sanitize_gamepads_and_pins(&mut self) {
        let mut seen_pins = std::collections::HashSet::new();
        for (index, profile) in self.ports.iter_mut().enumerate() {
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
            if index == PadPort::A.index() {
                for slot in &mut self.speed {
                    if let Some(button) = slot.gamepad
                        && !seen_gamepad.insert(button)
                    {
                        slot.gamepad = None;
                    }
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
        if self.ports[port.index()].pin == pin {
            self.last_commit = CommitOutcome::Unchanged;
            return Ok(());
        }
        self.ports[port.index()].pin = pin;
        self.commit();
        Ok(())
    }

    /// The outcome of the most recent commit (setters return it too;
    /// the capture paths report it here).
    pub(crate) fn last_commit(&self) -> &CommitOutcome {
        &self.last_commit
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
    /// conflicts are per port and span normal, Turbo, and (on Port A)
    /// Playback Speed cells: the same physical button may drive another
    /// controller on the other port.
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
            .or_else(|| {
                if port == PadPort::A {
                    self.speed_gamepad_kind(button).map(BindingTarget::speed)
                } else {
                    None
                }
            })
    }

    /// Bind `button` (or unbind with `None`) to one NES button and persist.
    pub(crate) fn set_gamepad(
        &mut self,
        port: PadPort,
        button: Button,
        pad_button: Option<gilrs::Button>,
    ) -> CommitOutcome {
        let slot = &mut self.ports[port.index()].gamepad[button_index(button)];
        if *slot == pad_button {
            self.last_commit = CommitOutcome::Unchanged;
            return CommitOutcome::Unchanged;
        }
        *slot = pad_button;
        self.commit()
    }

    /// Unbind one gamepad cell as one commit.
    pub(crate) fn clear_gamepad(&mut self, port: PadPort, button: Button) -> CommitOutcome {
        self.set_gamepad(port, button, None)
    }

    /// Resolve one captured gamepad button: a button already owned by another
    /// cell in this port is refused; anything else binds and persists.
    pub(crate) fn capture_gamepad(
        &mut self,
        target: BindingTarget,
        pad_button: gilrs::Button,
    ) -> CaptureResult {
        if let Some(owner) = self.gamepad_owner(target.port(), pad_button) {
            if owner != target {
                return CaptureResult::Conflict(owner);
            }
            return CaptureResult::Assigned;
        }
        let _ = match target {
            BindingTarget::Turbo { port, button } => {
                self.set_turbo_gamepad(port, button, Some(pad_button))
            }
            BindingTarget::Normal { port, button } => {
                self.set_gamepad(port, button, Some(pad_button))
            }
            BindingTarget::Speed(kind) => self.set_speed_gamepad(kind, Some(pad_button)),
        };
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
    /// normal/Turbo/Playback Speed cells: a keyboard key may drive only
    /// one cell.
    pub(crate) fn keyboard_owner(&self, key: Key) -> Option<BindingTarget> {
        PadPort::ALL
            .into_iter()
            .find_map(|port| {
                self.keyboard_button(port, key)
                    .map(|button| BindingTarget::new(port, button))
            })
            .or_else(|| self.turbo_keyboard_owner(key))
            .or_else(|| self.speed_keyboard_kind(key).map(BindingTarget::speed))
    }

    /// Bind `key` (or unbind with `None`) to one button and persist.
    pub(crate) fn set_keyboard(
        &mut self,
        port: PadPort,
        button: Button,
        key: Option<Key>,
    ) -> CommitOutcome {
        let slot = &mut self.ports[port.index()].keyboard[button_index(button)];
        if *slot == key {
            self.last_commit = CommitOutcome::Unchanged;
            return CommitOutcome::Unchanged;
        }
        *slot = key;
        self.commit()
    }

    /// Unbind one button as one commit.
    pub(crate) fn clear_keyboard(&mut self, port: PadPort, button: Button) -> CommitOutcome {
        self.set_keyboard(port, button, None)
    }

    /// Resolve one captured key: `Escape` cancels, a key owned by another
    /// cell (normal, Turbo, or Playback Speed) is refused, and anything
    /// else binds and persists.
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
        let _ = match target {
            BindingTarget::Turbo { port, button } => {
                self.set_turbo_keyboard(port, button, Some(key))
            }
            BindingTarget::Normal { port, button } => self.set_keyboard(port, button, Some(key)),
            BindingTarget::Speed(kind) => self.set_speed_keyboard(kind, Some(key)),
        };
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
    pub(crate) fn set_turbo_keyboard(
        &mut self,
        port: PadPort,
        button: Button,
        key: Option<Key>,
    ) -> CommitOutcome {
        let Some(index) = turbo_index(button) else {
            return CommitOutcome::Unchanged;
        };
        let slot = &mut self.ports[port.index()].turbo[index].keyboard;
        if *slot == key {
            self.last_commit = CommitOutcome::Unchanged;
            return CommitOutcome::Unchanged;
        }
        *slot = key;
        self.commit()
    }

    /// Unbind one Turbo keyboard cell as one commit.
    pub(crate) fn clear_turbo_keyboard(&mut self, port: PadPort, button: Button) -> CommitOutcome {
        self.set_turbo_keyboard(port, button, None)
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
    ) -> CommitOutcome {
        let Some(index) = turbo_index(button) else {
            return CommitOutcome::Unchanged;
        };
        let slot = &mut self.ports[port.index()].turbo[index].gamepad;
        if *slot == pad_button {
            self.last_commit = CommitOutcome::Unchanged;
            return CommitOutcome::Unchanged;
        }
        *slot = pad_button;
        self.commit()
    }

    /// Unbind one Turbo gamepad cell as one commit.
    pub(crate) fn clear_turbo_gamepad(&mut self, port: PadPort, button: Button) -> CommitOutcome {
        self.set_turbo_gamepad(port, button, None)
    }

    /// The keyboard key bound to one Playback Speed cell, if any.
    pub(crate) fn speed_keyboard_binding(&self, kind: SpeedKind) -> Option<Key> {
        self.speed[kind.index()].keyboard
    }

    /// The Playback Speed a keyboard key drives, if any (Player 1 only).
    pub(crate) fn speed_keyboard_kind(&self, key: Key) -> Option<SpeedKind> {
        SpeedKind::ALL
            .into_iter()
            .find(|kind| self.speed[kind.index()].keyboard == Some(key))
    }

    /// Bind `key` (or unbind with `None`) to one Playback Speed cell.
    pub(crate) fn set_speed_keyboard(
        &mut self,
        kind: SpeedKind,
        key: Option<Key>,
    ) -> CommitOutcome {
        let slot = &mut self.speed[kind.index()].keyboard;
        if *slot == key {
            self.last_commit = CommitOutcome::Unchanged;
            return CommitOutcome::Unchanged;
        }
        *slot = key;
        self.commit()
    }

    /// Unbind one Playback Speed keyboard cell as one commit.
    pub(crate) fn clear_speed_keyboard(&mut self, kind: SpeedKind) -> CommitOutcome {
        self.set_speed_keyboard(kind, None)
    }

    /// The gamepad button bound to one Playback Speed cell, if any.
    pub(crate) fn speed_gamepad_binding(&self, kind: SpeedKind) -> Option<gilrs::Button> {
        self.speed[kind.index()].gamepad
    }

    /// The Playback Speed a gamepad button drives on Port A, if any.
    pub(crate) fn speed_gamepad_kind(&self, pad_button: gilrs::Button) -> Option<SpeedKind> {
        SpeedKind::ALL
            .into_iter()
            .find(|kind| self.speed[kind.index()].gamepad == Some(pad_button))
    }

    /// Bind `pad_button` (or unbind with `None`) to one Playback Speed cell.
    pub(crate) fn set_speed_gamepad(
        &mut self,
        kind: SpeedKind,
        pad_button: Option<gilrs::Button>,
    ) -> CommitOutcome {
        let slot = &mut self.speed[kind.index()].gamepad;
        if *slot == pad_button {
            self.last_commit = CommitOutcome::Unchanged;
            return CommitOutcome::Unchanged;
        }
        *slot = pad_button;
        self.commit()
    }

    /// Unbind one Playback Speed gamepad cell as one commit.
    pub(crate) fn clear_speed_gamepad(&mut self, kind: SpeedKind) -> CommitOutcome {
        self.set_speed_gamepad(kind, None)
    }

    /// This port's Turbo Mode.
    pub(crate) fn turbo_mode(&self, port: PadPort) -> TurboMode {
        self.ports[port.index()].turbo_mode
    }

    /// Choose one port's Turbo Mode and persist it. The other port keeps
    /// its own mode.
    pub(crate) fn set_turbo_mode(&mut self, port: PadPort, mode: TurboMode) -> CommitOutcome {
        if self.ports[port.index()].turbo_mode == mode {
            self.last_commit = CommitOutcome::Unchanged;
            return CommitOutcome::Unchanged;
        }
        self.ports[port.index()].turbo_mode = mode;
        self.commit()
    }

    /// The device Pad Port 2 presents.
    pub(crate) fn port2_device(&self) -> Port2Device {
        self.port2_device
    }

    /// Choose the device Pad Port 2 presents and persist it. Port 2's
    /// stored bindings, Pad Pin and Turbo settings are kept untouched.
    pub(crate) fn set_port2_device(&mut self, device: Port2Device) -> CommitOutcome {
        if self.port2_device == device {
            self.last_commit = CommitOutcome::Unchanged;
            return CommitOutcome::Unchanged;
        }
        self.port2_device = device;
        self.commit()
    }

    /// Restore the documented defaults for both ports as one commit.
    pub(crate) fn reset_defaults(&mut self) -> CommitOutcome {
        let defaults = Self::default();
        if self.ports == defaults.ports
            && self.speed == defaults.speed
            && self.port2_device == defaults.port2_device
        {
            self.last_commit = CommitOutcome::Unchanged;
            return CommitOutcome::Unchanged;
        }
        self.ports = defaults.ports;
        self.speed = defaults.speed;
        self.port2_device = defaults.port2_device;
        self.commit()
    }

    /// Persist the whole mapping as one commit and report the outcome.
    fn commit(&mut self) -> CommitOutcome {
        let (persisted, removals) = self.persisted();
        let removals: Vec<&[&str]> = removals.iter().map(|path| path.as_slice()).collect();
        let outcome =
            self.store
                .commit_section_removing(&["input"], &persisted, &removals, "input config");
        self.last_commit = outcome.clone();
        outcome
    }

    /// The named-table snapshot of the mapping plus every known leaf it no
    /// longer holds. `update_section` can only merge, so the stale leaves are
    /// deleted explicitly; empty tables are pruned by the store.
    fn persisted(&self) -> (PersistedInput, Vec<Vec<&'static str>>) {
        let mut removals = Vec::new();
        let ports = ["port1", "port2"];
        let defaults = [PortProfile::player_one(), PortProfile::default()];
        let default_speed = default_speed_slots();
        let port1 = persisted_port(
            &self.ports[0],
            &defaults[0],
            ports[0],
            &mut removals,
            Some((&self.speed, &default_speed)),
            None,
        );
        let port2 = persisted_port(
            &self.ports[1],
            &defaults[1],
            ports[1],
            &mut removals,
            None,
            Some(self.port2_device),
        );
        (PersistedInput { port1, port2 }, removals)
    }
}

/// One port's keyboard or gamepad bindings as named TOML keys.
///
/// The fields are [`BUTTONS`] spelled as stable lowercase keys (`a`, `b`,
/// `select`, ...). Unbound cells are skipped, so the table holds only real
/// bindings and an absent field reads as unbound.
#[derive(Debug, Default, Serialize, Deserialize)]
struct PersistedButtons {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    a: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    b: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    select: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    start: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    up: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    down: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    left: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    right: Option<String>,
}

impl PersistedButtons {
    fn is_empty(&self) -> bool {
        BUTTONS.iter().all(|button| self.slot(*button).is_none())
    }

    fn slot(&self, button: Button) -> &Option<String> {
        match button {
            Button::A => &self.a,
            Button::B => &self.b,
            Button::Select => &self.select,
            Button::Start => &self.start,
            Button::Up => &self.up,
            Button::Down => &self.down,
            Button::Left => &self.left,
            Button::Right => &self.right,
        }
    }

    fn slot_mut(&mut self, button: Button) -> &mut Option<String> {
        match button {
            Button::A => &mut self.a,
            Button::B => &mut self.b,
            Button::Select => &mut self.select,
            Button::Start => &mut self.start,
            Button::Up => &mut self.up,
            Button::Down => &mut self.down,
            Button::Left => &mut self.left,
            Button::Right => &mut self.right,
        }
    }

    fn set(&mut self, button: Button, name: String) {
        *self.slot_mut(button) = Some(name);
    }

    /// The slot array this table names; unknown names stay unbound.
    fn into_slots<T: Copy>(self, parse: impl Fn(&str) -> Option<T>) -> [Option<T>; 8] {
        let mut slots = [None; 8];
        for button in BUTTONS {
            slots[button_index(button)] = self.slot(button).as_deref().and_then(&parse);
        }
        slots
    }
}

/// One persisted controller-binding cell's optional trigger names,
/// shared by the Turbo A/B cells and the Playback Speed fast/slow
/// cells: the stored shape is identical, only the owning tables'
/// keys differ.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
struct PersistedBindingCell {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    keyboard: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    gamepad: Option<String>,
}

/// One Playback Speed cell's optional trigger names (Player 1 only).
type PersistedSpeedCell = PersistedBindingCell;

/// Player 1's Playback Speed fast/slow cells. An empty cell is omitted.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
struct PersistedSpeed {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    fast: Option<PersistedSpeedCell>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    slow: Option<PersistedSpeedCell>,
}

impl PersistedSpeed {
    fn is_empty(&self) -> bool {
        self.fast.is_none() && self.slow.is_none()
    }

    fn cell_mut(&mut self, kind: SpeedKind) -> &mut Option<PersistedSpeedCell> {
        match kind {
            SpeedKind::Fast => &mut self.fast,
            SpeedKind::Slow => &mut self.slow,
        }
    }

    fn into_slots(self) -> [SpeedBinding; 2] {
        let cell = |cell: Option<PersistedSpeedCell>| {
            let cell = cell.unwrap_or_default();
            SpeedBinding {
                keyboard: cell.keyboard.as_deref().and_then(Key::from_name),
                gamepad: cell.gamepad.as_deref().and_then(gamepad_button_from_name),
            }
        };
        [cell(self.fast), cell(self.slow)]
    }
}

/// One Turbo cell's optional keyboard and gamepad trigger names.
type PersistedTurboCell = PersistedBindingCell;

/// The Turbo A/B cells of one port. An empty cell is omitted.
#[derive(Debug, Default, Serialize, Deserialize)]
struct PersistedTurbo {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    a: Option<PersistedTurboCell>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    b: Option<PersistedTurboCell>,
}

impl PersistedTurbo {
    fn is_empty(&self) -> bool {
        self.a.is_none() && self.b.is_none()
    }

    fn cell_mut(&mut self, button: Button) -> &mut Option<PersistedTurboCell> {
        match button {
            Button::A => &mut self.a,
            _ => &mut self.b,
        }
    }

    fn into_slots(self) -> [TurboBinding; 2] {
        let cell = |cell: Option<PersistedTurboCell>| {
            let cell = cell.unwrap_or_default();
            TurboBinding {
                keyboard: cell.keyboard.as_deref().and_then(Key::from_name),
                gamepad: cell.gamepad.as_deref().and_then(gamepad_button_from_name),
            }
        };
        [cell(self.a), cell(self.b)]
    }
}

/// The Pad Pin table: a hex UUID and the display name stored with it.
#[derive(Debug, Default, Serialize, Deserialize)]
struct PersistedPin {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    uuid: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    name: Option<String>,
}

impl PersistedPin {
    fn from_pin(pin: &PadPin) -> Self {
        Self {
            uuid: Some(pin.uuid.to_hex()),
            name: Some(pin.name.clone()),
        }
    }

    fn into_pin(self) -> Option<PadPin> {
        Some(PadPin {
            uuid: self.uuid.as_deref().and_then(PadUuid::from_hex)?,
            name: self.name.unwrap_or_default(),
        })
    }
}

/// One port's whole persisted profile.
#[derive(Debug, Default, Serialize, Deserialize)]
struct PersistedPort {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    keyboard: Option<PersistedButtons>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    gamepad: Option<PersistedButtons>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    turbo: Option<PersistedTurbo>,
    /// Player 1 only; a port2 table is parsed but never read.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    speed: Option<PersistedSpeed>,
    /// Absent loads as Latch, the default.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    turbo_mode: Option<String>,
    /// Port 2 only; a port1 table is parsed but never read. Absent loads
    /// as Gamepad, the default.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    device: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pin: Option<PersistedPin>,
}

impl PersistedPort {
    fn is_empty(&self) -> bool {
        self.keyboard.is_none()
            && self.gamepad.is_none()
            && self.turbo.is_none()
            && self.speed.is_none()
            && self.turbo_mode.is_none()
            && self.device.is_none()
            && self.pin.is_none()
    }

    /// The runtime profile. A present table replaces that whole field (an
    /// omitted cell is unbound); an absent table keeps the field's default.
    fn into_profile(self, default: PortProfile) -> PortProfile {
        PortProfile {
            keyboard: self
                .keyboard
                .map(|table| table.into_slots(Key::from_name))
                .unwrap_or(default.keyboard),
            gamepad: self
                .gamepad
                .map(|table| table.into_slots(gamepad_button_from_name))
                .unwrap_or(default.gamepad),
            turbo: self
                .turbo
                .map(PersistedTurbo::into_slots)
                .unwrap_or(default.turbo),
            turbo_mode: self
                .turbo_mode
                .as_deref()
                .and_then(TurboMode::from_name)
                .unwrap_or_default(),
            pin: self.pin.and_then(PersistedPin::into_pin),
        }
    }
}

/// The whole `[input]` section: both Pad Ports, each optional so an empty port
/// is omitted.
#[derive(Debug, Default, Serialize, Deserialize)]
struct PersistedInput {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    port1: Option<PersistedPort>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    port2: Option<PersistedPort>,
}

impl PersistedInput {
    fn into_ports(self) -> ([PortProfile; 2], [SpeedBinding; 2], Port2Device) {
        let defaults = [PortProfile::player_one(), PortProfile::default()];
        let speed = match &self.port1 {
            Some(port) => port
                .speed
                .clone()
                .map(PersistedSpeed::into_slots)
                .unwrap_or_else(default_speed_slots),
            None => default_speed_slots(),
        };
        // The Port 2 device lives in the port2 table, like Playback Speed
        // lives in port1: read it before `into_profile` consumes the table.
        let port2_device = match &self.port2 {
            Some(port) => port
                .device
                .as_deref()
                .and_then(Port2Device::from_name)
                .unwrap_or_default(),
            None => Port2Device::default(),
        };
        let ports = [
            self.port1
                .map(|port| port.into_profile(defaults[0].clone()))
                .unwrap_or_else(|| defaults[0].clone()),
            self.port2
                .map(|port| port.into_profile(defaults[1].clone()))
                .unwrap_or_else(|| defaults[1].clone()),
        ];
        (ports, speed, port2_device)
    }
}

/// Snapshot one port into its named-table shape, recording every known leaf
/// it no longer holds so the save can delete it.
///
/// A group table is written when it holds a binding or differs from the
/// port's default. A present table is authoritative on load, so an omitted
/// cell inside it is unbound and an empty table records "all unbound"; an
/// absent table means the default. That is how clearing the last binding
/// survives a reload.
fn persisted_port(
    profile: &PortProfile,
    default: &PortProfile,
    port: &'static str,
    removals: &mut Vec<Vec<&'static str>>,
    speed: Option<(&[SpeedBinding; 2], &[SpeedBinding; 2])>,
    device: Option<Port2Device>,
) -> Option<PersistedPort> {
    let mut persisted = PersistedPort::default();
    let mut keyboard = PersistedButtons::default();
    let mut gamepad = PersistedButtons::default();
    for button in BUTTONS {
        let index = button_index(button);
        let key = button_key(button);

        match profile.keyboard[index] {
            Some(binding) => keyboard.set(button, binding.name().to_owned()),
            None => removals.push(vec![port, "keyboard", key]),
        }
        match profile.gamepad[index].and_then(gamepad_button_name) {
            Some(binding) => gamepad.set(button, binding.to_owned()),
            None => removals.push(vec![port, "gamepad", key]),
        }
    }
    if !keyboard.is_empty() || profile.keyboard != default.keyboard {
        persisted.keyboard = Some(keyboard);
    }
    if !gamepad.is_empty() || profile.gamepad != default.gamepad {
        persisted.gamepad = Some(gamepad);
    }

    let mut turbo = PersistedTurbo::default();
    for (slot, button) in TURBO_BUTTONS.into_iter().enumerate() {
        let binding = profile.turbo[slot];
        let key = button_key(button);
        let keyboard = binding.keyboard.map(|key| key.name().to_owned());
        let gamepad = binding
            .gamepad
            .and_then(gamepad_button_name)
            .map(str::to_owned);
        let has_keyboard = keyboard.is_some();
        let has_gamepad = gamepad.is_some();
        if has_keyboard || has_gamepad {
            turbo
                .cell_mut(button)
                .replace(PersistedTurboCell { keyboard, gamepad });
        }
        if !has_keyboard {
            removals.push(vec![port, "turbo", key, "keyboard"]);
        }
        if !has_gamepad {
            removals.push(vec![port, "turbo", key, "gamepad"]);
        }
    }
    if !turbo.is_empty() || profile.turbo != default.turbo {
        persisted.turbo = Some(turbo);
    }

    // Playback Speed persists only in the port1 section, following the
    // Turbo pattern: a present table is authoritative, absent is default.
    if let Some((speed_bindings, default_speed)) = speed {
        let mut persisted_speed = PersistedSpeed::default();
        for kind in SpeedKind::ALL {
            let binding = speed_bindings[kind.index()];
            let key = kind.key();
            let keyboard = binding.keyboard.map(|key| key.name().to_owned());
            let gamepad = binding
                .gamepad
                .and_then(gamepad_button_name)
                .map(str::to_owned);
            let has_keyboard = keyboard.is_some();
            let has_gamepad = gamepad.is_some();
            if has_keyboard || has_gamepad {
                persisted_speed
                    .cell_mut(kind)
                    .replace(PersistedSpeedCell { keyboard, gamepad });
            }
            if !has_keyboard {
                removals.push(vec![port, "speed", key, "keyboard"]);
            }
            if !has_gamepad {
                removals.push(vec![port, "speed", key, "gamepad"]);
            }
        }
        if !persisted_speed.is_empty() || *speed_bindings != *default_speed {
            persisted.speed = Some(persisted_speed);
        }
    }

    // Only a non-default mode is written; an absent mode loads as Latch,
    // and switching back records a removal so no stale word survives.
    if profile.turbo_mode == TurboMode::Hold {
        persisted.turbo_mode = Some(profile.turbo_mode.name().to_owned());
    } else {
        removals.push(vec![port, "turbo_mode"]);
    }

    // The Port 2 device persists only in the port2 section, following the
    // Turbo pattern: only a non-default device is written; an absent word
    // loads as Gamepad, and switching back records a removal.
    if let Some(device) = device {
        if device == Port2Device::Zapper {
            persisted.device = Some(device.name().to_owned());
        } else {
            removals.push(vec![port, "device"]);
        }
    }

    match &profile.pin {
        Some(pin) => persisted.pin = Some(PersistedPin::from_pin(pin)),
        None => {
            removals.push(vec![port, "pin", "uuid"]);
            removals.push(vec![port, "pin", "name"]);
        }
    }

    (!persisted.is_empty()).then_some(persisted)
}

/// One Turbo slot's runtime state: whether its Latch is toggled on, how
/// many Hold sources currently engage it, and where it is in the six-frame
/// phase. Latch and Hold are independent drivers of the same autofire: the
/// slot is active while either one is, and `is_active` is that combined
/// question — callers that need only the latch (the status suffix) read
/// `latch` directly.
#[derive(Debug, Clone, Copy, Default)]
struct TurboSlot {
    latch: bool,
    hold_sources: u8,
    phase: u8,
}

impl TurboSlot {
    fn is_active(&self) -> bool {
        self.latch || self.hold_sources > 0
    }
}

/// The runtime Turbo state and the combined A/B state resolved each frame.
///
/// Normal presses are counted rather than stored as one flag: a keyboard and
/// a gamepad can hold the same NES button, and the shared controller bit must
/// stay set until every source lets go. Turbo contributes more sources (a
/// latch and any engaged Hold sources), so
/// `resolved = normal > 0 OR turbo phase ON` while either driver is active.
#[derive(Debug)]
pub(crate) struct TurboState {
    slots: [[TurboSlot; 2]; PadPort::ALL.len()],
    normal: [[u8; 2]; PadPort::ALL.len()],
    resolved: [[bool; 2]; PadPort::ALL.len()],
}

impl Default for TurboState {
    fn default() -> Self {
        Self {
            slots: [[TurboSlot::default(); 2]; PadPort::ALL.len()],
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

    /// A normal A/B press: counts the source and clears that slot's latch.
    /// An engaged Hold is not cancelled: the normal hold simply ORs into
    /// the resolver, masking the autofire phase while it lasts.
    pub(crate) fn press(&mut self, port: PadPort, button: Button) {
        let Some(button_slot) = turbo_index(button) else {
            return;
        };
        let port_slot = port.index();
        self.normal[port_slot][button_slot] = self.normal[port_slot][button_slot].saturating_add(1);
        let slot = &mut self.slots[port_slot][button_slot];
        slot.latch = false;
        if !slot.is_active() {
            slot.phase = 0;
        }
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
    /// button is held or a Hold is engaged. A new latch starts in the ON
    /// phase.
    pub(crate) fn toggle(&mut self, port: PadPort, button: Button) {
        let Some(button_slot) = turbo_index(button) else {
            return;
        };
        let port_slot = port.index();
        if self.normal[port_slot][button_slot] > 0 {
            return;
        }
        let slot = &mut self.slots[port_slot][button_slot];
        if slot.hold_sources > 0 {
            return;
        }
        slot.latch = !slot.latch;
        slot.phase = 0;
    }

    /// One Hold source engages: the first engagement of an inactive slot
    /// starts the autofire in its ON phase; a source joining an active
    /// slot does not restart the phase. Unlike a latch toggle, engaging
    /// while the normal button is held is allowed (the phase is masked
    /// until the normal press lets go).
    pub(crate) fn engage(&mut self, port: PadPort, button: Button) {
        let Some(button_slot) = turbo_index(button) else {
            return;
        };
        let slot = &mut self.slots[port.index()][button_slot];
        if !slot.is_active() {
            slot.phase = 0;
        }
        slot.hold_sources = slot.hold_sources.saturating_add(1);
    }

    /// One Hold source lets go. The slot's autofire ends only when every
    /// Hold source has released and no latch is active.
    pub(crate) fn disengage(&mut self, port: PadPort, button: Button) {
        let Some(button_slot) = turbo_index(button) else {
            return;
        };
        let slot = &mut self.slots[port.index()][button_slot];
        slot.hold_sources = slot.hold_sources.saturating_sub(1);
    }

    /// Advance one emulated frame and return the A/B edges the combined
    /// state changed by. (Test shorthand for `step_frame_excluding(None)`.)
    #[cfg(test)]
    pub(crate) fn step_frame(&mut self) -> Vec<PadEdge> {
        self.step_frame_excluding(None)
    }

    /// [`Self::step_frame`] with one port not stepped at all: its slots
    /// keep their phase and produce no edges. The Zapper suspends Port
    /// B this way (see [`Self::suspend_port`]), exactly as a freeze
    /// leaves the resolver untouched.
    pub(crate) fn step_frame_excluding(&mut self, excluded: Option<PadPort>) -> Vec<PadEdge> {
        let mut edges = Vec::new();
        for port in PadPort::ALL {
            if Some(port) == excluded {
                continue;
            }
            for (button_slot, button) in TURBO_BUTTONS.into_iter().enumerate() {
                let port_slot = port.index();
                let slot = &mut self.slots[port_slot][button_slot];
                let turbo_on = slot.is_active() && slot.phase < Self::ON_FRAMES;
                let resolved = self.normal[port_slot][button_slot] > 0 || turbo_on;
                if resolved != self.resolved[port_slot][button_slot] {
                    self.resolved[port_slot][button_slot] = resolved;
                    edges.push(if resolved {
                        PadEdge::Press(port, button)
                    } else {
                        PadEdge::Release(port, button)
                    });
                }
                if slot.is_active() {
                    slot.phase = (slot.phase + 1) % Self::PERIOD_FRAMES;
                }
            }
        }
        edges
    }

    /// Clear every latch and Hold, keeping a button held by normal input
    /// held, and
    /// return the releases the clear itself needs.
    pub(crate) fn clear_all(&mut self) -> Vec<PadEdge> {
        self.clear(PadPort::ALL)
    }

    /// Clear one port's latches and Holds (its pad left, or its Turbo Mode
    /// changed) and return needed releases.
    pub(crate) fn clear_port(&mut self, port: PadPort) -> Vec<PadEdge> {
        self.clear([port])
    }

    fn clear(&mut self, ports: impl IntoIterator<Item = PadPort>) -> Vec<PadEdge> {
        let mut edges = Vec::new();
        for port in ports {
            for (button_slot, button) in TURBO_BUTTONS.into_iter().enumerate() {
                let port_slot = port.index();
                self.slots[port_slot][button_slot] = TurboSlot::default();
                if self.resolved[port_slot][button_slot] && self.normal[port_slot][button_slot] == 0
                {
                    self.resolved[port_slot][button_slot] = false;
                    edges.push(PadEdge::Release(port, button));
                }
            }
        }
        edges
    }

    /// Suspend for a preserving freeze (Rewind Mode or a user Pause)
    /// without dropping any Turbo driver: the freeze is a pause, not an
    /// input reset. Normal hold counts are forgotten because every source
    /// is released for the freeze and re-derived from the devices on exit,
    /// and the resolved state restarts so the resumed machine receives its
    /// press edges again. Latches and Holds (and their phase) are preserved
    /// exactly.
    pub(crate) fn suspend(&mut self) {
        self.normal = [[0; TURBO_BUTTONS.len()]; PadPort::ALL.len()];
        self.resolved = [[false; TURBO_BUTTONS.len()]; PadPort::ALL.len()];
    }

    /// Suspend one port the way [`Self::suspend`] suspends every port:
    /// normal hold counts and resolved state are forgotten for that
    /// port alone, while its latches, Holds, and phase are preserved
    /// exactly. The Zapper owns Port 2 without destroying a Port B
    /// Turbo engagement; switching back resumes the preserved slots.
    pub(crate) fn suspend_port(&mut self, port: PadPort) {
        let port_slot = port.index();
        self.normal[port_slot] = [0; TURBO_BUTTONS.len()];
        self.resolved[port_slot] = [false; TURBO_BUTTONS.len()];
    }

    /// Whether any latch or Hold is active.
    pub(crate) fn any_active(&self) -> bool {
        self.slots.iter().flatten().any(TurboSlot::is_active)
    }

    /// The status-bar suffix while any Latch-mode latch is active, in port
    /// then A/B order: ` | Turbo: P1 A, P2 B`. A Hold-mode port never
    /// appears here, whatever its slots hold: Hold engagement is state the
    /// player is physically holding right now, so the bar stays uncluttered.
    pub(crate) fn status_suffix(
        &self,
        turbo_mode: impl Fn(PadPort) -> TurboMode,
    ) -> Option<String> {
        let mut parts = Vec::new();
        for port in PadPort::ALL {
            if turbo_mode(port) != TurboMode::Latch {
                continue;
            }
            for (button_slot, button) in TURBO_BUTTONS.into_iter().enumerate() {
                if self.slots[port.index()][button_slot].latch {
                    parts.push(t!(
                        "turbo.button",
                        port = port.number(),
                        button = button_name(button)
                    ));
                }
            }
        }
        if parts.is_empty() {
            None
        } else {
            let separator = t!("turbo.separator");
            Some(t!("turbo.suffix", buttons = parts.join(&separator)).to_string())
        }
    }
}

/// Which Playback Speed a held binding asks for: fast (4x) or slow (1/4x).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum SpeedKind {
    Fast,
    Slow,
}

impl SpeedKind {
    pub(crate) const ALL: [Self; 2] = [Self::Fast, Self::Slow];

    pub(crate) fn index(self) -> usize {
        match self {
            Self::Fast => 0,
            Self::Slow => 1,
        }
    }

    /// The stable TOML key of this Playback Speed cell (`fast` / `slow`).
    pub(crate) fn key(self) -> &'static str {
        match self {
            Self::Fast => "fast",
            Self::Slow => "slow",
        }
    }
}

/// The effective Playback Speed multiplier for a pass: the momentary hold
/// of Player 1's speed bindings, never latched and never persisted.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub(crate) enum PlaybackSpeed {
    /// No speed binding held (or both held): nominal rate.
    #[default]
    Normal,
    /// Only the fast binding held: 4x.
    Fast,
    /// Only the slow binding held: 1/4x.
    Slow,
}

impl PlaybackSpeed {
    pub(crate) fn is_modified(self) -> bool {
        !matches!(self, Self::Normal)
    }

    /// `(numerator, denominator)` scaling the nominal frame interval:
    /// 4x quarters the interval, 1/4x quadruples it.
    pub(crate) fn interval_ratio(self) -> (u32, u32) {
        match self {
            Self::Normal => (1, 1),
            Self::Fast => (1, 4),
            Self::Slow => (4, 1),
        }
    }
}

/// A Playback Speed edge from a device, or the Pad Port A pad leaving.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum SpeedEdge {
    Engage(SpeedKind),
    Disengage(SpeedKind),
    /// The pad driving Pad Port A left: clear every held speed source.
    Cancel,
}

/// The default speed gamepad triggers: Port A triggers, no keyboard key.
/// Remapped bindings live in [`InputConfig`]; this only seeds defaults.
pub(crate) fn default_speed_gamepad(kind: SpeedKind) -> Option<gilrs::Button> {
    Some(match kind {
        SpeedKind::Fast => gilrs::Button::LeftTrigger2,
        SpeedKind::Slow => gilrs::Button::RightTrigger2,
    })
}

/// Pure Playback Speed resolver, mirroring [`TurboState`]'s Hold shape:
/// per-kind source counts, fast-only = 4x, slow-only = 1/4x, both or
/// neither = 1x. Only Player 1 (Pad Port A) sources ever engage it;
/// callers scope first.
#[derive(Debug, Default)]
pub(crate) struct SpeedState {
    sources: [u8; SpeedKind::ALL.len()],
}

impl SpeedState {
    pub(crate) fn engage(&mut self, kind: SpeedKind) {
        let slot = &mut self.sources[kind.index()];
        *slot = slot.saturating_add(1);
    }

    pub(crate) fn disengage(&mut self, kind: SpeedKind) {
        let slot = &mut self.sources[kind.index()];
        *slot = slot.saturating_sub(1);
    }

    /// Forget every held source (Pause, Rewind Mode, config windows, pad
    /// or focus loss, halt, ROM load). A trigger still physically down
    /// does not re-engage until released and pressed again: the device
    /// front ends forget their engagement too, so no new edge arrives.
    pub(crate) fn clear(&mut self) {
        self.sources = [0; SpeedKind::ALL.len()];
    }

    pub(crate) fn apply(&mut self, edge: SpeedEdge) {
        match edge {
            SpeedEdge::Engage(kind) => self.engage(kind),
            SpeedEdge::Disengage(kind) => self.disengage(kind),
            SpeedEdge::Cancel => self.clear(),
        }
    }

    /// Whether any speed source is still counted, even when both kinds
    /// are held and the multiplier cancels to 1x. Suspension clears key
    /// off this, not the multiplier: a both-held gamepad stopped by
    /// focus loss would otherwise keep its counts and engage as soon as
    /// one trigger lets go.
    pub(crate) fn any_held(&self) -> bool {
        self.sources.iter().any(|count| *count > 0)
    }

    pub(crate) fn multiplier(&self) -> PlaybackSpeed {
        match (
            self.sources[SpeedKind::Fast.index()] > 0,
            self.sources[SpeedKind::Slow.index()] > 0,
        ) {
            (true, false) => PlaybackSpeed::Fast,
            (false, true) => PlaybackSpeed::Slow,
            _ => PlaybackSpeed::Normal,
        }
    }

    /// The status-bar suffix while a multiplier is in effect, mirroring
    /// the Turbo suffix: ` | 4x` or ` | 1/4x`, else nothing.
    pub(crate) fn status_suffix(&self) -> Option<String> {
        match self.multiplier() {
            PlaybackSpeed::Normal => None,
            PlaybackSpeed::Fast => Some(t!("speed.fast_suffix").to_string()),
            PlaybackSpeed::Slow => Some(t!("speed.slow_suffix").to_string()),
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
    fn toml_round_trips_through_the_store() {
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
    fn both_ports_round_trip_through_named_tables() {
        let store = temp_store("both_ports");
        let mut config = InputConfig::load_from(Some(store.clone()));
        let uuid = PadUuid::new([0xab; 16]);
        config.set_keyboard(PadPort::B, Button::Start, Some(Key::K));
        config.set_gamepad(PadPort::B, Button::A, Some(gilrs::Button::West));
        config.set_turbo_keyboard(PadPort::A, Button::B, Some(Key::Q));
        config.set_turbo_gamepad(PadPort::B, Button::A, Some(gilrs::Button::LeftTrigger2));
        config
            .set_pin(
                PadPort::B,
                Some(PadPin {
                    uuid,
                    name: "Pad B".to_owned(),
                }),
            )
            .unwrap();

        let body = std::fs::read_to_string(&store).unwrap();
        for table in [
            "[input.port1.keyboard]",
            "[input.port1.gamepad]",
            "[input.port1.turbo.b]",
            "[input.port2.keyboard]",
            "[input.port2.gamepad]",
            "[input.port2.turbo.a]",
            "[input.port2.pin]",
        ] {
            assert!(body.contains(table), "{table} missing from:\n{body}");
        }
        assert!(body.contains("start = \"K\""), "{body}");
        assert!(
            body.contains("uuid = \"abababababababababababababababab\""),
            "{body}"
        );

        let reloaded = InputConfig::load_from(Some(store.clone()));
        assert_eq!(reloaded, config);
        assert_eq!(reloaded.pin(PadPort::B).map(|pin| pin.uuid), Some(uuid));
        cleanup(&store);
    }

    #[test]
    fn an_input_save_keeps_comments_unknown_keys_and_other_sections() {
        let store = write_store(
            "preserve",
            "# my settings\n\n[input.port1.keyboard]\na = \"Z\"\nb = \"X\" # bind comment\nfuture = \"keep\"\n\n[font]\nsize = 12.0 # big\n",
        );
        let mut config = InputConfig::load_from(Some(store.clone()));

        config.clear_keyboard(PadPort::A, Button::A);
        config.set_keyboard(PadPort::A, Button::B, Some(Key::K));

        let body = std::fs::read_to_string(&store).unwrap();
        assert!(
            !body.contains("a = \"Z\""),
            "the cleared cell is gone: {body}"
        );
        assert!(body.contains("b = \"K\" # bind comment"), "{body}");
        assert!(body.contains("future = \"keep\""), "{body}");
        assert!(body.contains("# my settings"), "{body}");
        assert!(body.contains("size = 12.0 # big"), "{body}");
        cleanup(&store);
    }

    #[test]
    fn another_section_write_does_not_disturb_input() {
        let store = write_store(
            "isolation",
            "[input.port1.keyboard]\na = \"Z\" # mine\n\n[input.port1.gamepad]\na = \"South\"\n\n[font]\nsize = 12.0\n",
        );
        let config = InputConfig::load_from(Some(store.clone()));

        Store::at(Some(store.clone())).update_section(
            &["font"],
            &std::collections::BTreeMap::from([("family", "Noto Sans")]),
            "font config",
        );

        let body = std::fs::read_to_string(&store).unwrap();
        assert!(body.contains("a = \"Z\" # mine"), "{body}");
        assert!(body.contains("[input.port1.gamepad]"), "{body}");
        assert!(body.contains("family = \"Noto Sans\""), "{body}");
        assert_eq!(InputConfig::load_from(Some(store.clone())), config);
        cleanup(&store);
    }

    #[test]
    fn clearing_a_keyboard_table_round_trips_on_both_ports() {
        let store = temp_store("clear_keyboard");
        let mut config = InputConfig::load_from(Some(store.clone()));
        for pad_port in PadPort::ALL {
            for button in BUTTONS {
                config.clear_keyboard(pad_port, button);
            }
        }

        let reloaded = InputConfig::load_from(Some(store.clone()));

        assert_eq!(reloaded, config);
        for pad_port in PadPort::ALL {
            assert_eq!(
                port(&reloaded, pad_port).keyboard,
                [None; 8],
                "{pad_port:?}"
            );
        }
        cleanup(&store);
    }

    #[test]
    fn clearing_a_gamepad_table_round_trips_on_both_ports() {
        let store = temp_store("clear_gamepad_table");
        let mut config = InputConfig::load_from(Some(store.clone()));
        for pad_port in PadPort::ALL {
            for button in BUTTONS {
                config.clear_gamepad(pad_port, button);
            }
        }

        let reloaded = InputConfig::load_from(Some(store.clone()));

        assert_eq!(reloaded, config);
        for pad_port in PadPort::ALL {
            assert_eq!(port(&reloaded, pad_port).gamepad, [None; 8], "{pad_port:?}");
        }
        cleanup(&store);
    }

    #[test]
    fn clearing_a_turbo_table_round_trips_on_both_ports() {
        let store = temp_store("clear_turbo_table");
        let mut config = InputConfig::load_from(Some(store.clone()));
        for pad_port in PadPort::ALL {
            for button in TURBO_BUTTONS {
                config.clear_turbo_keyboard(pad_port, button);
                config.clear_turbo_gamepad(pad_port, button);
            }
        }

        let reloaded = InputConfig::load_from(Some(store.clone()));

        assert_eq!(reloaded, config);
        for pad_port in PadPort::ALL {
            assert_eq!(
                port(&reloaded, pad_port).turbo,
                [TurboBinding::default(); 2],
                "{pad_port:?}"
            );
        }
        cleanup(&store);
    }

    #[test]
    fn named_tables_load_keyboard_gamepad_turbo_and_pins() {
        let uuid = PadUuid::new([0xab; 16]).to_hex();
        let store = write_store(
            "named_load",
            &format!(
                r#"
[input.port1.keyboard]
a = "Z"

[input.port1.gamepad]
a = "South"

[input.port1.turbo.a]
keyboard = "Q"

[input.port1.pin]
uuid = "{uuid}"
name = "Pad A"
"#
            ),
        );

        let config = InputConfig::load_from(Some(store.clone()));

        assert_eq!(config.keyboard_button(PadPort::A, Key::Z), Some(Button::A));
        assert_eq!(
            config.gamepad_button(PadPort::A, gilrs::Button::South),
            Some(Button::A)
        );
        assert_eq!(
            config.turbo_keyboard_binding(PadPort::A, Button::A),
            Some(Key::Q)
        );
        assert_eq!(
            config.pin(PadPort::A).map(|pin| pin.uuid),
            Some(PadUuid::new([0xab; 16]))
        );
        assert_eq!(
            config.pin(PadPort::A).map(|pin| pin.name.as_str()),
            Some("Pad A")
        );
        cleanup(&store);
    }

    #[test]
    fn unbound_cells_empty_turbo_cells_and_automatic_pins_are_omitted() {
        let store = temp_store("omitted");
        let mut config = InputConfig::load_from(Some(store.clone()));
        for port in PadPort::ALL {
            for button in BUTTONS {
                config.clear_keyboard(port, button);
                config.clear_gamepad(port, button);
            }
            for button in TURBO_BUTTONS {
                config.clear_turbo_keyboard(port, button);
                config.clear_turbo_gamepad(port, button);
            }
            config.set_pin(port, None).unwrap();
        }
        for kind in SpeedKind::ALL {
            config.clear_speed_keyboard(kind);
            config.clear_speed_gamepad(kind);
        }

        let body = std::fs::read_to_string(&store).unwrap();
        assert!(
            !body.contains(" = "),
            "no cell, Turbo field or pin is written: {body}"
        );
        assert!(!body.contains("pin"), "{body}");
        // A group that differs from its default stays as an empty table: a
        // present table means "explicitly unbound", which is how a clear
        // survives a reload.
        assert_eq!(InputConfig::load_from(Some(store.clone())), config);
        cleanup(&store);
    }

    #[test]
    fn a_missing_table_falls_back_to_its_default() {
        let store = write_store(
            "partial",
            "[input.port1.keyboard]\na = \"K\"\n\n[input.port2.pin]\nname = \"No uuid\"\n",
        );

        let config = InputConfig::load_from(Some(store.clone()));

        assert_eq!(config.keyboard_button(PadPort::A, Key::K), Some(Button::A));
        assert_eq!(config.keyboard_button(PadPort::A, Key::Z), None);
        assert_eq!(
            config.gamepad_button(PadPort::A, gilrs::Button::South),
            Some(Button::A),
            "an absent gamepad table keeps its default"
        );
        assert_eq!(
            config.turbo_gamepad_binding(PadPort::A, Button::A),
            Some(gilrs::Button::LeftTrigger),
            "an absent Turbo table keeps its default"
        );
        assert_eq!(
            config.keyboard_button(PadPort::B, Key::Z),
            None,
            "port two's keyboard default is unbound"
        );
        assert_eq!(config.pin(PadPort::B), None);
        cleanup(&store);
    }

    #[test]
    fn the_same_pad_pinned_to_both_ports_is_cleared_from_the_second() {
        let uuid = PadUuid::new([0xab; 16]).to_hex();
        let store = write_store(
            "pin_duplicate",
            &format!(
                "[input.port1.pin]\nuuid = \"{uuid}\"\n\n[input.port2.pin]\nuuid = \"{uuid}\"\n"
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
            "[input.port1.pin]\nuuid = \"not-hex\"\nname = \"Bad\"\n\n[input.port2.pin]\nname = \"No uuid\"\n",
        );

        let config = InputConfig::load_from(Some(store.clone()));

        assert_eq!(config.pin(PadPort::A), None);
        assert_eq!(config.pin(PadPort::B), None);
        cleanup(&store);
    }

    #[test]
    fn unknown_gamepad_button_names_load_as_unbound() {
        let store = write_store(
            "unknown_gamepad",
            "[input.port1.gamepad]\na = \"South\"\nb = \"NotAPadButton\"\nup = \"DPadUp\"\n",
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
        cleanup(&store);
    }

    #[test]
    fn gamepad_duplicates_are_cleared_per_port_with_the_first_row_winning() {
        let store = write_store(
            "gamepad_duplicates",
            "[input.port1.gamepad]\na = \"South\"\nb = \"South\"\nselect = \"East\"\n\n[input.port2.gamepad]\na = \"South\"\nb = \"East\"\nselect = \"East\"\n",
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
        let store = write_store("corrupt", "[input\n");

        assert_eq!(
            InputConfig::load_from(Some(store.clone())),
            InputConfig::default()
        );
        cleanup(&store);
    }

    #[test]
    fn a_semantically_invalid_input_section_loads_defaults() {
        let store = write_store(
            "invalid_section",
            "[input.port1.keyboard]\na = 42\n\n[input.port2.keyboard]\na = \"K\"\n",
        );

        assert_eq!(
            InputConfig::load_from(Some(store.clone())),
            InputConfig::default(),
            "one malformed input section defaults the whole section"
        );
        cleanup(&store);
    }

    #[test]
    fn input_json_is_not_read() {
        let store = temp_store("legacy");
        std::fs::create_dir_all(store.parent().unwrap()).unwrap();
        std::fs::write(
            store.parent().unwrap().join("input.json"),
            r#"{"version":3,"ports":[]}"#,
        )
        .unwrap();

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
    fn unknown_key_names_load_as_unbound() {
        let store = write_store(
            "unknown",
            "[input.port1.keyboard]\na = \"Z\"\nb = \"NotAKey\"\nselect = \"Space\"\n\n[input.port2.keyboard]\n",
        );

        let config = InputConfig::load_from(Some(store.clone()));

        assert_eq!(config.keyboard_button(PadPort::A, Key::Z), Some(Button::A));
        assert_eq!(
            config.keyboard_button(PadPort::A, Key::Space),
            Some(Button::Select)
        );
        assert_eq!(port(&config, PadPort::A).keyboard[1], None, "unknown name");
        assert_eq!(
            port(&config, PadPort::B).keyboard,
            [None; 8],
            "an empty table is all unbound"
        );
        cleanup(&store);
    }

    #[test]
    fn escape_is_reserved_and_cleared() {
        let store = write_store(
            "reserved",
            "[input.port1.keyboard]\na = \"Escape\"\n\n[input.port2.keyboard]\nb = \"Escape\"\n",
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
            "[input.port1.keyboard]\na = \"Z\"\nb = \"Z\"\nselect = \"X\"\n\n[input.port2.keyboard]\na = \"Z\"\nb = \"X\"\nselect = \"Space\"\n",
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
        let store = blocker.join("settings.toml");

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
    fn a_turbo_table_with_one_cell_leaves_the_other_cell_unbound() {
        let store = write_store(
            "turbo_partial",
            "[input.port1.keyboard]\na = \"Z\"\n\n[input.port1.turbo.a]\nkeyboard = \"Q\"\n",
        );

        let config = InputConfig::load_from(Some(store.clone()));

        assert_eq!(config.keyboard_button(PadPort::A, Key::Z), Some(Button::A));
        assert_eq!(
            config.turbo_keyboard_binding(PadPort::A, Button::A),
            Some(Key::Q)
        );
        assert_eq!(
            config.turbo_gamepad_binding(PadPort::A, Button::A),
            None,
            "an omitted Turbo field is unbound once its table exists"
        );
        assert_eq!(
            config.turbo_gamepad_binding(PadPort::A, Button::B),
            None,
            "an omitted Turbo cell is unbound too"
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
    fn turbo_mode_defaults_to_latch_and_an_absent_mode_loads_as_latch() {
        let store = write_store("turbo_mode_absent", "[input.port1.keyboard]\na = \"Z\"\n");

        let config = InputConfig::load_from(Some(store.clone()));

        assert_eq!(config.turbo_mode(PadPort::A), TurboMode::Latch);
        assert_eq!(config.turbo_mode(PadPort::B), TurboMode::Latch);
        assert_eq!(
            InputConfig::default().turbo_mode(PadPort::A),
            TurboMode::Latch
        );
        cleanup(&store);
    }

    #[test]
    fn turbo_modes_round_trip_per_port_through_the_store() {
        let store = temp_store("turbo_mode_roundtrip");
        let mut config = InputConfig::load_from(Some(store.clone()));
        config.set_turbo_mode(PadPort::A, TurboMode::Hold);

        let reloaded = InputConfig::load_from(Some(store.clone()));

        assert_eq!(reloaded, config);
        assert_eq!(reloaded.turbo_mode(PadPort::A), TurboMode::Hold);
        assert_eq!(
            reloaded.turbo_mode(PadPort::B),
            TurboMode::Latch,
            "each Pad Port's mode is independent"
        );
        cleanup(&store);
    }

    #[test]
    fn switching_a_turbo_mode_back_to_latch_round_trips() {
        let store = temp_store("turbo_mode_back_to_latch");
        let mut config = InputConfig::load_from(Some(store.clone()));
        config.set_turbo_mode(PadPort::B, TurboMode::Hold);
        config.set_turbo_mode(PadPort::B, TurboMode::Latch);

        let reloaded = InputConfig::load_from(Some(store.clone()));

        assert_eq!(reloaded.turbo_mode(PadPort::B), TurboMode::Latch);
        assert_eq!(reloaded, config);
        cleanup(&store);
    }

    #[test]
    fn an_unknown_turbo_mode_loads_as_latch() {
        let store = write_store(
            "turbo_mode_unknown",
            "[input.port1]\nturbo_mode = \"bogus\"\n",
        );

        let config = InputConfig::load_from(Some(store.clone()));

        assert_eq!(config.turbo_mode(PadPort::A), TurboMode::Latch);
        cleanup(&store);
    }

    #[test]
    fn port2_device_defaults_to_gamepad_and_an_absent_device_loads_as_gamepad() {
        let store = write_store("port2_device_absent", "[input.port1.keyboard]\na = \"Z\"\n");

        let config = InputConfig::load_from(Some(store.clone()));

        assert_eq!(config.port2_device(), Port2Device::Gamepad);
        assert_eq!(InputConfig::default().port2_device(), Port2Device::Gamepad);
        cleanup(&store);
    }

    #[test]
    fn zapper_port2_device_round_trips_and_preserves_port2_bindings() {
        let store = temp_store("port2_device_zapper");
        let mut config = InputConfig::load_from(Some(store.clone()));
        config.set_keyboard(PadPort::B, Button::A, Some(Key::Q));
        config.set_turbo_keyboard(PadPort::B, Button::B, Some(Key::W));
        config.set_turbo_mode(PadPort::B, TurboMode::Hold);
        config
            .set_pin(
                PadPort::B,
                Some(PadPin {
                    uuid: PadUuid::from_hex("00112233445566778899aabbccddeeff")
                        .expect("valid uuid hex"),
                    name: "Pad 2".to_owned(),
                }),
            )
            .expect("pin is free");
        config.set_port2_device(Port2Device::Zapper);

        let reloaded = InputConfig::load_from(Some(store.clone()));

        assert_eq!(reloaded.port2_device(), Port2Device::Zapper);
        assert_eq!(
            reloaded.keyboard_binding(PadPort::B, Button::A),
            Some(Key::Q),
            "Port 2 bindings survive selecting the Zapper"
        );
        assert_eq!(
            reloaded.turbo_keyboard_binding(PadPort::B, Button::B),
            Some(Key::W)
        );
        assert_eq!(reloaded.turbo_mode(PadPort::B), TurboMode::Hold);
        assert_eq!(
            reloaded.pin(PadPort::B).map(|pin| pin.name.as_str()),
            Some("Pad 2")
        );
        assert_eq!(reloaded, config);
        cleanup(&store);
    }

    #[test]
    fn switching_port2_device_back_to_gamepad_round_trips_without_a_stale_leaf() {
        let store = temp_store("port2_device_back_to_gamepad");
        let mut config = InputConfig::load_from(Some(store.clone()));
        config.set_port2_device(Port2Device::Zapper);
        config.set_port2_device(Port2Device::Gamepad);

        let reloaded = InputConfig::load_from(Some(store.clone()));

        assert_eq!(reloaded.port2_device(), Port2Device::Gamepad);
        assert_eq!(reloaded, config);
        let text = std::fs::read_to_string(&store).expect("store written");
        assert!(
            !text.contains("zapper"),
            "returning to the default Gamepad must remove the device leaf: {text}"
        );
        cleanup(&store);
    }

    #[test]
    fn an_unknown_port2_device_loads_as_gamepad() {
        let store = write_store(
            "port2_device_unknown",
            "[input.port2]\ndevice = \"laser\"\n",
        );

        let config = InputConfig::load_from(Some(store.clone()));

        assert_eq!(config.port2_device(), Port2Device::Gamepad);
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
            "[input.port1.keyboard]\na = \"Z\"\n\n[input.port1.gamepad]\na = \"South\"\n\n[input.port1.turbo.a]\nkeyboard = \"Z\"\ngamepad = \"South\"\n\n[input.port1.turbo.b]\nkeyboard = \"X\"\ngamepad = \"East\"\n\n[input.port2.keyboard]\n\n[input.port2.gamepad]\n\n[input.port2.turbo.a]\nkeyboard = \"Escape\"\n\n[input.port2.turbo.b]\n",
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

        assert_eq!(
            turbo.status_suffix(|_| TurboMode::Latch).as_deref(),
            Some(" | Turbo: P1 A")
        );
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
        assert_eq!(turbo.status_suffix(|_| TurboMode::Latch), None);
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

        assert_eq!(
            turbo.status_suffix(|_| TurboMode::Latch),
            None,
            "the latch is released"
        );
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

        assert_eq!(turbo.status_suffix(|_| TurboMode::Latch), None);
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
    fn rewind_pause_keeps_a_latched_turbo_active() {
        let mut turbo = TurboState::default();
        turbo.toggle(PadPort::A, Button::A);
        turbo.step_frame();

        turbo.suspend();

        assert!(turbo.any_active(), "the latch survives the rewind pause");
        assert_eq!(
            turbo.status_suffix(|_| TurboMode::Latch).as_deref(),
            Some(" | Turbo: P1 A")
        );
    }

    #[test]
    fn rewind_pause_reemits_the_press_on_the_next_frame() {
        let mut turbo = TurboState::default();
        turbo.toggle(PadPort::A, Button::A);
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Press(PadPort::A, Button::A)]
        );

        turbo.suspend();

        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Press(PadPort::A, Button::A)],
            "the resumed machine needs the press edge again"
        );
    }

    #[test]
    fn suspending_one_port_preserves_its_latch_and_phase_and_freezes_its_steps() {
        // The Zapper suspends Port B exactly like a freeze suspends a
        // port: the latch and phase survive untouched, the other port
        // keeps stepping, and the suspended port emits nothing until
        // it is stepped again.
        let mut turbo = TurboState::default();
        turbo.toggle(PadPort::B, Button::B);
        turbo.toggle(PadPort::A, Button::A);
        assert_eq!(
            turbo.step_frame(),
            vec![
                PadEdge::Press(PadPort::A, Button::A),
                PadEdge::Press(PadPort::B, Button::B)
            ]
        );

        turbo.suspend_port(PadPort::B);

        assert!(turbo.any_active(), "both latches survive the suspension");
        // Port B is not stepped: no edges and its phase does not move,
        // while Port A keeps its own phase going (releases at phase 3).
        assert!(turbo.step_frame_excluding(Some(PadPort::B)).is_empty());
        assert!(turbo.step_frame_excluding(Some(PadPort::B)).is_empty());
        assert_eq!(
            turbo.step_frame_excluding(Some(PadPort::B)),
            vec![PadEdge::Release(PadPort::A, Button::A)],
            "Port A still steps on its own phase"
        );
        // Stepping Port B again re-emits its press (the machine was
        // blanket-released), then follows the preserved phase: B was
        // stepped once before suspension (phase 1), so this press is
        // phase 1->2 and the release lands two steps later, not three.
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Press(PadPort::B, Button::B)]
        );
        assert!(turbo.step_frame().is_empty(), "phase 2 is still ON");
        assert_eq!(
            turbo.step_frame(),
            vec![
                PadEdge::Press(PadPort::A, Button::A),
                PadEdge::Release(PadPort::B, Button::B)
            ],
            "the preserved phase ends the ON window on schedule (Port A's own phase wraps to a press on the same step)"
        );
    }

    #[test]
    fn suspending_one_port_forgets_only_its_normal_holds() {
        let mut turbo = TurboState::default();
        turbo.press(PadPort::B, Button::A);
        turbo.press(PadPort::A, Button::A);
        assert_eq!(turbo.step_frame().len(), 2);

        turbo.suspend_port(PadPort::B);

        assert!(
            turbo.step_frame_excluding(Some(PadPort::B)).is_empty(),
            "Port A's normal hold still resolves held, untouched"
        );
        assert!(
            turbo.step_frame().is_empty(),
            "Port B's normal hold was forgotten, so it never re-presses"
        );
    }

    #[test]
    fn rewind_pause_keeps_the_latch_phase() {
        let mut turbo = TurboState::default();
        turbo.toggle(PadPort::A, Button::A);
        turbo.step_frame(); // phase 0 -> 1
        turbo.suspend();

        turbo.step_frame(); // re-press at phase 1, phase -> 2
        assert!(turbo.step_frame().is_empty(), "phase 2 is still ON");
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Release(PadPort::A, Button::A)],
            "phase 3 ends the ON window; a reset phase would stay ON longer"
        );
    }

    #[test]
    fn rewind_pause_forgets_normal_holds_so_resume_does_not_double_count() {
        let mut turbo = TurboState::default();
        turbo.press(PadPort::A, Button::A);
        turbo.suspend();

        turbo.press(PadPort::A, Button::A); // the still-held pad re-presses
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Press(PadPort::A, Button::A)]
        );

        turbo.release(PadPort::A, Button::A);
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Release(PadPort::A, Button::A)],
            "one physical hold counts once after the rewind"
        );
    }

    #[test]
    fn clearing_after_a_rewind_pause_still_drops_the_latches() {
        let mut turbo = TurboState::default();
        turbo.toggle(PadPort::A, Button::A);
        turbo.step_frame();
        turbo.suspend();

        turbo.clear_all();

        assert!(
            !turbo.any_active(),
            "a config pause still clears a preserved Turbo latch"
        );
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
            turbo.status_suffix(|_| TurboMode::Latch).as_deref(),
            Some(" | Turbo: P1 A, P1 B, P2 B")
        );
    }

    #[test]
    fn status_suffix_shows_only_latch_mode_ports() {
        let mut turbo = TurboState::default();
        turbo.toggle(PadPort::A, Button::A);
        turbo.toggle(PadPort::B, Button::B);

        assert_eq!(
            turbo.status_suffix(|_| TurboMode::Latch).as_deref(),
            Some(" | Turbo: P1 A, P2 B")
        );
        assert_eq!(
            turbo
                .status_suffix(|port| {
                    if port == PadPort::A {
                        TurboMode::Hold
                    } else {
                        TurboMode::Latch
                    }
                })
                .as_deref(),
            Some(" | Turbo: P2 B"),
            "a Hold-mode port never shows the suffix, even with a latch-shaped state"
        );
        assert_eq!(turbo.status_suffix(|_| TurboMode::Hold), None);
    }

    #[test]
    fn speed_resolver_is_normal_until_a_binding_is_held_then_follows_the_hold() {
        let mut speed = SpeedState::default();
        assert_eq!(speed.multiplier(), PlaybackSpeed::Normal);
        assert_eq!(speed.status_suffix(), None);

        speed.engage(SpeedKind::Fast);
        assert_eq!(speed.multiplier(), PlaybackSpeed::Fast);
        assert_eq!(speed.status_suffix().as_deref(), Some(" | 4x"));

        speed.disengage(SpeedKind::Fast);
        assert_eq!(speed.multiplier(), PlaybackSpeed::Normal);
        assert_eq!(speed.status_suffix(), None);

        speed.engage(SpeedKind::Slow);
        assert_eq!(speed.multiplier(), PlaybackSpeed::Slow);
        assert_eq!(speed.status_suffix().as_deref(), Some(" | 1/4x"));

        speed.disengage(SpeedKind::Slow);
        assert_eq!(speed.multiplier(), PlaybackSpeed::Normal);
    }

    #[test]
    fn speed_resolver_both_held_cancels_and_releasing_one_applies_the_other() {
        let mut speed = SpeedState::default();
        speed.engage(SpeedKind::Fast);
        speed.engage(SpeedKind::Slow);
        assert_eq!(
            speed.multiplier(),
            PlaybackSpeed::Normal,
            "both held cancels"
        );
        assert_eq!(speed.status_suffix(), None);

        speed.disengage(SpeedKind::Fast);
        assert_eq!(speed.multiplier(), PlaybackSpeed::Slow);

        speed.engage(SpeedKind::Fast);
        assert_eq!(speed.multiplier(), PlaybackSpeed::Normal);
        speed.disengage(SpeedKind::Slow);
        assert_eq!(speed.multiplier(), PlaybackSpeed::Fast);
    }

    #[test]
    fn speed_resolver_counts_sources_and_clear_forgets_every_hold() {
        let mut speed = SpeedState::default();
        // Two sources (e.g. gamepad + keyboard in a later slice) engage fast;
        // one letting go must not drop the other.
        speed.engage(SpeedKind::Fast);
        speed.engage(SpeedKind::Fast);
        speed.disengage(SpeedKind::Fast);
        assert_eq!(speed.multiplier(), PlaybackSpeed::Fast);

        speed.clear();
        assert_eq!(speed.multiplier(), PlaybackSpeed::Normal);
        speed.disengage(SpeedKind::Fast);
        assert_eq!(
            speed.multiplier(),
            PlaybackSpeed::Normal,
            "a stale release after clear must not underflow or re-engage"
        );
        speed.engage(SpeedKind::Slow);
        assert_eq!(speed.multiplier(), PlaybackSpeed::Slow);
    }

    #[test]
    fn speed_resolver_any_held_sees_both_held_even_when_cancelled_to_1x() {
        let mut speed = SpeedState::default();
        assert!(!speed.any_held());

        speed.engage(SpeedKind::Fast);
        speed.engage(SpeedKind::Slow);
        assert_eq!(speed.multiplier(), PlaybackSpeed::Normal);
        assert!(
            speed.any_held(),
            "both held cancels the multiplier but the holds still count"
        );

        speed.disengage(SpeedKind::Fast);
        assert!(speed.any_held());
        speed.clear();
        assert!(!speed.any_held());
    }

    #[test]
    fn speed_defaults_are_port_a_gamepad_triggers() {
        assert_eq!(
            default_speed_gamepad(SpeedKind::Fast),
            Some(gilrs::Button::LeftTrigger2)
        );
        assert_eq!(
            default_speed_gamepad(SpeedKind::Slow),
            Some(gilrs::Button::RightTrigger2)
        );
        // Keyboard speed bindings are unbound by default.
        let config = InputConfig::default();
        assert_eq!(
            config.speed_gamepad_binding(SpeedKind::Fast),
            Some(gilrs::Button::LeftTrigger2)
        );
        assert_eq!(
            config.speed_gamepad_binding(SpeedKind::Slow),
            Some(gilrs::Button::RightTrigger2)
        );
        assert_eq!(config.speed_keyboard_binding(SpeedKind::Fast), None);
        assert_eq!(config.speed_keyboard_binding(SpeedKind::Slow), None);
    }

    #[test]
    fn speed_bindings_round_trip_through_the_store() {
        let store = temp_store("speed_roundtrip");
        let mut config = InputConfig::load_from(Some(store.clone()));
        config.set_speed_keyboard(SpeedKind::Fast, Some(Key::Q));
        config.set_speed_gamepad(SpeedKind::Fast, Some(gilrs::Button::West));
        config.set_speed_keyboard(SpeedKind::Slow, Some(Key::W));
        config.set_speed_gamepad(SpeedKind::Slow, Some(gilrs::Button::North));

        let reloaded = InputConfig::load_from(Some(store.clone()));

        assert_eq!(reloaded, config);
        assert_eq!(
            reloaded.speed_keyboard_binding(SpeedKind::Fast),
            Some(Key::Q)
        );
        assert_eq!(
            reloaded.speed_gamepad_binding(SpeedKind::Fast),
            Some(gilrs::Button::West)
        );
        assert_eq!(
            reloaded.speed_keyboard_binding(SpeedKind::Slow),
            Some(Key::W)
        );
        assert_eq!(
            reloaded.speed_gamepad_binding(SpeedKind::Slow),
            Some(gilrs::Button::North)
        );
        cleanup(&store);
    }

    #[test]
    fn clearing_a_speed_table_round_trips() {
        let store = temp_store("clear_speed_table");
        let mut config = InputConfig::load_from(Some(store.clone()));
        for kind in SpeedKind::ALL {
            config.clear_speed_keyboard(kind);
            config.clear_speed_gamepad(kind);
        }

        let reloaded = InputConfig::load_from(Some(store.clone()));

        assert_eq!(reloaded, config);
        assert_eq!(reloaded.speed, [SpeedBinding::default(); 2]);
        cleanup(&store);
    }

    #[test]
    fn an_absent_speed_table_loads_the_defaults() {
        let store = write_store("speed_absent", "[input.port1.keyboard]\na = \"K\"\n");

        let config = InputConfig::load_from(Some(store.clone()));

        assert_eq!(
            config.speed_gamepad_binding(SpeedKind::Fast),
            Some(gilrs::Button::LeftTrigger2)
        );
        assert_eq!(
            config.speed_gamepad_binding(SpeedKind::Slow),
            Some(gilrs::Button::RightTrigger2)
        );
        assert_eq!(config.speed_keyboard_binding(SpeedKind::Fast), None);
        cleanup(&store);
    }

    #[test]
    fn a_present_speed_table_is_authoritative_and_unknown_names_unbind() {
        let store = write_store(
            "speed_present",
            "[input.port1.speed.fast]\nkeyboard = \"Q\"\ngamepad = \"BogusButton\"\n\n[input.port1.speed.slow]\nkeyboard = \"BogusKey\"\n",
        );

        let config = InputConfig::load_from(Some(store.clone()));

        assert_eq!(config.speed_keyboard_binding(SpeedKind::Fast), Some(Key::Q));
        assert_eq!(
            config.speed_gamepad_binding(SpeedKind::Fast),
            None,
            "an unknown gamepad name unbinds its cell"
        );
        assert_eq!(
            config.speed_keyboard_binding(SpeedKind::Slow),
            None,
            "an unknown key name unbinds its cell"
        );
        assert_eq!(
            config.speed_gamepad_binding(SpeedKind::Slow),
            None,
            "an omitted cell in a present table is unbound, not the default trigger"
        );
        cleanup(&store);
    }

    #[test]
    fn speed_bindings_share_the_global_keyboard_conflict_namespace() {
        let mut config = InputConfig::default();
        let fast = BindingTarget::speed(SpeedKind::Fast);
        let slow = BindingTarget::speed(SpeedKind::Slow);

        assert_eq!(
            config.capture_key(fast, Key::Z),
            CaptureResult::Conflict(BindingTarget::new(PadPort::A, Button::A)),
            "a speed cell cannot steal a Port A normal key"
        );
        assert_eq!(config.capture_key(fast, Key::Q), CaptureResult::Assigned);
        assert_eq!(config.keyboard_owner(Key::Q), Some(fast));
        assert_eq!(
            config.capture_key(BindingTarget::turbo(PadPort::A, Button::A), Key::Q),
            CaptureResult::Conflict(fast),
            "a Turbo cell cannot steal a speed key"
        );
        assert_eq!(
            config.capture_key(slow, Key::Q),
            CaptureResult::Conflict(fast),
            "the other speed cell cannot steal it either"
        );
        assert_eq!(
            config.capture_key(BindingTarget::new(PadPort::B, Button::A), Key::W),
            CaptureResult::Assigned
        );
        assert_eq!(
            config.capture_key(slow, Key::W),
            CaptureResult::Conflict(BindingTarget::new(PadPort::B, Button::A)),
            "keyboard conflicts span both ports"
        );
    }

    #[test]
    fn speed_gamepad_conflicts_are_scoped_to_port_a() {
        let mut config = InputConfig::default();
        let fast = BindingTarget::speed(SpeedKind::Fast);
        let slow = BindingTarget::speed(SpeedKind::Slow);

        assert_eq!(
            config.capture_gamepad(fast, gilrs::Button::South),
            CaptureResult::Conflict(BindingTarget::new(PadPort::A, Button::A)),
            "a speed cell cannot steal a Port A normal button"
        );
        assert_eq!(
            config.capture_gamepad(fast, gilrs::Button::LeftTrigger),
            CaptureResult::Conflict(BindingTarget::turbo(PadPort::A, Button::A)),
            "nor a Port A Turbo button"
        );
        assert_eq!(
            config.capture_gamepad(fast, gilrs::Button::RightTrigger2),
            CaptureResult::Conflict(slow),
            "nor the other speed cell on Port A"
        );
        assert_eq!(
            config.capture_gamepad(
                BindingTarget::turbo(PadPort::A, Button::B),
                gilrs::Button::LeftTrigger2
            ),
            CaptureResult::Conflict(fast),
            "Port A Turbo cannot steal a speed button"
        );
        assert_eq!(
            config.capture_gamepad(
                BindingTarget::new(PadPort::B, Button::A),
                gilrs::Button::LeftTrigger2
            ),
            CaptureResult::Assigned,
            "Port B is unaffected by Port A speed bindings"
        );
        assert_eq!(
            config.capture_gamepad(slow, gilrs::Button::West),
            CaptureResult::Assigned
        );
        assert_eq!(
            config.capture_gamepad(
                BindingTarget::turbo(PadPort::B, Button::B),
                gilrs::Button::West
            ),
            CaptureResult::Assigned,
            "Port B may reuse a button Port A speed holds"
        );
    }

    #[test]
    fn sanitize_keeps_normal_and_turbo_bindings_over_speed_duplicates() {
        let store = write_store(
            "speed_duplicates",
            "[input.port1.keyboard]\na = \"Z\"\n\n[input.port1.gamepad]\na = \"South\"\n\n[input.port1.turbo.a]\nkeyboard = \"Q\"\ngamepad = \"LeftTrigger\"\n\n[input.port1.speed.fast]\nkeyboard = \"Escape\"\ngamepad = \"South\"\n\n[input.port1.speed.slow]\nkeyboard = \"Q\"\ngamepad = \"LeftTrigger\"\n",
        );

        let config = InputConfig::load_from(Some(store.clone()));

        assert_eq!(
            config.speed_keyboard_binding(SpeedKind::Fast),
            None,
            "Escape stays reserved"
        );
        assert_eq!(
            config.speed_gamepad_binding(SpeedKind::Fast),
            None,
            "normal wins over speed"
        );
        assert_eq!(
            config.speed_keyboard_binding(SpeedKind::Slow),
            None,
            "Turbo wins over speed"
        );
        assert_eq!(config.speed_gamepad_binding(SpeedKind::Slow), None);
        assert_eq!(
            config.turbo_keyboard_binding(PadPort::A, Button::A),
            Some(Key::Q)
        );
        cleanup(&store);
    }

    #[test]
    fn a_hold_engagement_autofires_without_a_normal_press_until_released() {
        let mut turbo = TurboState::default();
        turbo.engage(PadPort::A, Button::A);

        assert_eq!(
            turbo.status_suffix(|_| TurboMode::Hold),
            None,
            "Hold shows no status suffix"
        );
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Press(PadPort::A, Button::A)],
            "a fresh engagement starts in the ON phase"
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
            "the six-frame period repeats while held"
        );

        turbo.disengage(PadPort::A, Button::A);
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Release(PadPort::A, Button::A)],
            "releasing the binding exits turbo"
        );
        assert!(!turbo.any_active());
        assert!(turbo.step_frame().is_empty());
    }

    #[test]
    fn a_normal_press_does_not_cancel_a_hold_and_ors_with_it() {
        let mut turbo = TurboState::default();
        turbo.engage(PadPort::A, Button::A);
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Press(PadPort::A, Button::A)]
        );

        turbo.press(PadPort::A, Button::A);

        assert!(turbo.step_frame().is_empty(), "second ON frame");
        assert!(turbo.step_frame().is_empty(), "third ON frame");
        assert!(
            turbo.step_frame().is_empty(),
            "the OFF phase cannot release a physically held normal button"
        );
        turbo.release(PadPort::A, Button::A);
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Release(PadPort::A, Button::A)],
            "releasing normal input in the OFF phase drops the button"
        );
        assert!(turbo.step_frame().is_empty(), "last OFF frame");
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Press(PadPort::A, Button::A)],
            "the hold persisted through the normal press and autofires again"
        );
    }

    #[test]
    fn a_hold_engaged_while_normal_is_held_masks_the_phase_until_release() {
        let mut turbo = TurboState::default();
        turbo.press(PadPort::A, Button::B);
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Press(PadPort::A, Button::B)]
        );

        turbo.engage(PadPort::A, Button::B);

        assert!(turbo.step_frame().is_empty(), "first ON frame, masked");
        assert!(turbo.step_frame().is_empty(), "second ON frame, masked");
        assert!(turbo.step_frame().is_empty(), "third ON frame, masked");
        assert!(
            turbo.step_frame().is_empty(),
            "the OFF phase stays masked by the normal hold"
        );
        turbo.release(PadPort::A, Button::B);
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Release(PadPort::A, Button::B)],
            "releasing normal input in the OFF phase drops the button"
        );
        assert!(turbo.step_frame().is_empty(), "last OFF frame");
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Press(PadPort::A, Button::B)],
            "the next ON phase shows once the period wraps"
        );
    }

    #[test]
    fn re_engaging_a_hold_restarts_the_on_phase() {
        let mut turbo = TurboState::default();
        turbo.engage(PadPort::A, Button::A);
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Press(PadPort::A, Button::A)]
        );
        assert!(turbo.step_frame().is_empty(), "second ON frame");

        turbo.disengage(PadPort::A, Button::A);
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Release(PadPort::A, Button::A)]
        );
        turbo.engage(PadPort::A, Button::A);

        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Press(PadPort::A, Button::A)],
            "a re-press autofires at once"
        );
        assert!(turbo.step_frame().is_empty(), "second ON frame");
        assert!(turbo.step_frame().is_empty(), "third ON frame");
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Release(PadPort::A, Button::A)],
            "the restarted phase runs a full ON window"
        );
    }

    #[test]
    fn a_second_hold_source_joins_without_restarting_the_phase() {
        let mut turbo = TurboState::default();
        turbo.engage(PadPort::A, Button::A);
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Press(PadPort::A, Button::A)],
            "first ON frame at phase 0"
        );

        turbo.engage(PadPort::A, Button::A);

        assert!(turbo.step_frame().is_empty(), "phase 1");
        assert!(turbo.step_frame().is_empty(), "phase 2");
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Release(PadPort::A, Button::A)],
            "phase 3 ends the ON window; a restart would have stayed ON"
        );

        turbo.disengage(PadPort::A, Button::A);
        assert!(turbo.step_frame().is_empty(), "one source still holds");
        assert!(turbo.step_frame().is_empty(), "last OFF frame");
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Press(PadPort::A, Button::A)],
            "the remaining source keeps autofiring"
        );

        turbo.disengage(PadPort::A, Button::A);
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Release(PadPort::A, Button::A)],
            "releasing every source exits turbo"
        );
        turbo.disengage(PadPort::A, Button::A);
        assert!(
            turbo.step_frame().is_empty(),
            "an extra release is harmless"
        );
    }

    #[test]
    fn hold_a_and_b_are_independent_and_clear_points_end_a_hold() {
        let mut turbo = TurboState::default();
        turbo.engage(PadPort::A, Button::A);
        turbo.engage(PadPort::A, Button::B);
        turbo.engage(PadPort::B, Button::A);
        assert_eq!(
            turbo.step_frame(),
            vec![
                PadEdge::Press(PadPort::A, Button::A),
                PadEdge::Press(PadPort::A, Button::B),
                PadEdge::Press(PadPort::B, Button::A),
            ]
        );

        assert_eq!(
            turbo.clear_port(PadPort::A),
            vec![
                PadEdge::Release(PadPort::A, Button::A),
                PadEdge::Release(PadPort::A, Button::B),
            ],
            "clearing one port ends only its holds"
        );
        assert!(turbo.any_active(), "the other port's hold survives");
        assert_eq!(
            turbo.clear_all(),
            vec![PadEdge::Release(PadPort::B, Button::A)]
        );
        assert!(!turbo.any_active());
        assert!(turbo.step_frame().is_empty());
    }

    #[test]
    fn rewind_pause_preserves_a_hold_and_its_phase() {
        let mut turbo = TurboState::default();
        turbo.engage(PadPort::A, Button::A);
        turbo.step_frame(); // phase 0 -> 1

        turbo.suspend();

        assert!(turbo.any_active(), "the hold survives the rewind pause");
        assert_eq!(
            turbo.status_suffix(|_| TurboMode::Hold),
            None,
            "still no Hold suffix"
        );
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Press(PadPort::A, Button::A)],
            "the resumed machine receives the press edge again"
        );
        assert!(turbo.step_frame().is_empty(), "phase 2 is still ON");
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Release(PadPort::A, Button::A)],
            "phase 3 ends the ON window; the phase was preserved"
        );
    }

    #[test]
    fn clearing_after_a_rewind_pause_still_drops_a_preserved_hold() {
        let mut turbo = TurboState::default();
        turbo.engage(PadPort::A, Button::A);
        turbo.step_frame();
        turbo.suspend();

        turbo.clear_all();

        assert!(!turbo.any_active());
        assert!(turbo.step_frame().is_empty());
    }

    #[test]
    fn a_latch_toggle_while_a_hold_is_active_is_ignored() {
        let mut turbo = TurboState::default();
        turbo.engage(PadPort::A, Button::A);
        turbo.toggle(PadPort::A, Button::A);

        assert_eq!(
            turbo.status_suffix(|_| TurboMode::Hold),
            None,
            "no latch was taken"
        );
        turbo.disengage(PadPort::A, Button::A);
        assert!(
            turbo.step_frame().is_empty(),
            "no latch survives the release"
        );
    }

    #[test]
    fn turbo_ignores_buttons_other_than_a_and_b() {
        let mut turbo = TurboState::default();

        turbo.toggle(PadPort::A, Button::Up);
        turbo.press(PadPort::A, Button::Up);

        assert_eq!(turbo.status_suffix(|_| TurboMode::Latch), None);
        assert!(turbo.step_frame().is_empty());
    }
}
