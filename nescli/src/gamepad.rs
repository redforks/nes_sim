//! Physical gamepad input through `gilrs` (the default-on `gamepad` feature).
//!
//! Front ends own one [`Gamepads`] and call [`Gamepads::poll_into`] once per
//! frame. Translated [`Action`]s then follow the same driver policy as
//! keyboard input: the first connected pad drives NES controller A, the second
//! drives controller B, and movie playback filters them through
//! [`crate::frame_driver::action_allowed`].

use crate::frame_driver::{Action, FrameDriver, PadPort};
use crate::pad_key::PadKey;
use gilrs::{Axis, Button, EventType, Gamepad, GamepadId, Gilrs};

/// Every NES pad key, in the order a [`Slot`] remembers its held state.
const PAD_KEYS: [PadKey; 8] = [
    PadKey::A,
    PadKey::B,
    PadKey::Select,
    PadKey::Start,
    PadKey::Up,
    PadKey::Down,
    PadKey::Left,
    PadKey::Right,
];

/// Left-stick deflection that counts as a D-Pad press.
const STICK_DEADZONE: f32 = 0.5;

/// One NES controller port per connected pad, in connection-slot order.
const PORTS: [PadPort; 2] = [PadPort::A, PadPort::B];

/// A connected pad and the pad keys it held at the last poll.
#[derive(Clone, Copy)]
struct Slot {
    id: GamepadId,
    held: [bool; PAD_KEYS.len()],
}

/// Owns `gilrs` and the two NES controller-port slots.
pub struct Gamepads {
    gilrs: Gilrs,
    slots: [Option<Slot>; PORTS.len()],
}

impl Gamepads {
    /// Open the gamepad subsystem. Returns `None` (after a warning) when
    /// `gilrs` cannot initialize, so a run continues keyboard-only.
    pub fn open() -> Option<Self> {
        match Gilrs::new() {
            Ok(gilrs) => {
                let mut gamepads = Self {
                    gilrs,
                    slots: [None; PORTS.len()],
                };
                gamepads.assign_connected();
                Some(gamepads)
            }
            Err(error) => {
                log::warn!("gamepad input disabled: {error}");
                None
            }
        }
    }

    /// Drain device events and queue press/release actions for pad keys whose
    /// state changed. Hotplug is handled here too: a disconnected pad releases
    /// everything it held, and the next pad takes its port.
    pub fn poll_into(&mut self, driver: &mut FrameDriver) {
        while let Some(event) = self.gilrs.next_event() {
            match event.event {
                EventType::Connected => self.connect(event.id),
                EventType::Disconnected => self.disconnect(event.id, driver),
                _ => {}
            }
        }

        for slot_index in 0..self.slots.len() {
            let Some(mut slot) = self.slots[slot_index] else {
                continue;
            };
            let port = PORTS[slot_index];
            let pressed = pressed_keys(&self.gilrs.gamepad(slot.id));
            for action in changed_actions(port, &mut slot.held, pressed) {
                driver.push_action(action);
            }
            self.slots[slot_index] = Some(slot);
        }
    }

    fn assign_connected(&mut self) {
        let ids: Vec<GamepadId> = self.gilrs.gamepads().map(|(id, _)| id).collect();
        for id in ids {
            self.connect(id);
        }
    }

    fn connect(&mut self, id: GamepadId) {
        if self.slots.iter().flatten().any(|slot| slot.id == id) {
            return;
        }
        let Some(index) = self.slots.iter().position(Option::is_none) else {
            // A third pad has no NES port to drive.
            return;
        };
        let name = self.gilrs.gamepad(id).name().to_owned();
        self.slots[index] = Some(Slot {
            id,
            held: [false; PAD_KEYS.len()],
        });
        log::info!("gamepad: {name} connected as controller {:?}", PORTS[index]);
    }

    fn disconnect(&mut self, id: GamepadId, driver: &mut FrameDriver) {
        let Some(index) = self
            .slots
            .iter()
            .position(|slot| slot.is_some_and(|slot| slot.id == id))
        else {
            return;
        };
        let Some(slot) = self.slots[index].take() else {
            return;
        };
        let port = PORTS[index];
        for (key_index, key) in PAD_KEYS.iter().enumerate() {
            if slot.held[key_index] {
                driver.push_action(Action::ReleaseButton {
                    port,
                    button: key.button(),
                });
            }
        }
        log::info!("gamepad: controller {port:?} disconnected");
    }
}

/// The NES pad state of one pad: digital buttons plus the left stick as a
/// D-Pad (`gilrs` normalizes axes; positive Y is up).
fn pressed_keys(gamepad: &Gamepad<'_>) -> [bool; PAD_KEYS.len()] {
    let stick_x = gamepad.value(Axis::LeftStickX);
    let stick_y = gamepad.value(Axis::LeftStickY);
    PAD_KEYS
        .map(|key| gamepad.is_pressed(button_for_key(key)) || stick_pressed(key, stick_x, stick_y))
}

/// The `gilrs` button for one NES pad key (the D-Pad directions are digital
/// buttons on most pads; the stick is handled separately).
fn button_for_key(key: PadKey) -> Button {
    match key {
        PadKey::A => Button::South,
        PadKey::B => Button::East,
        PadKey::Select => Button::Select,
        PadKey::Start => Button::Start,
        PadKey::Up => Button::DPadUp,
        PadKey::Down => Button::DPadDown,
        PadKey::Left => Button::DPadLeft,
        PadKey::Right => Button::DPadRight,
    }
}

/// Whether the left stick deflects far enough to press `key`.
///
/// `gilrs` normalizes Y so positive is up and negative is down on every
/// platform (verified with an Xbox One pad on Linux).
fn stick_pressed(key: PadKey, x: f32, y: f32) -> bool {
    match key {
        PadKey::Up => y >= STICK_DEADZONE,
        PadKey::Down => y <= -STICK_DEADZONE,
        PadKey::Left => x <= -STICK_DEADZONE,
        PadKey::Right => x >= STICK_DEADZONE,
        _ => false,
    }
}

/// One press or release action per pad key whose state differs from `held`,
/// updating `held` in place.
fn changed_actions(
    port: PadPort,
    held: &mut [bool; PAD_KEYS.len()],
    pressed: [bool; PAD_KEYS.len()],
) -> Vec<Action> {
    let mut actions = Vec::new();
    for (index, key) in PAD_KEYS.iter().enumerate() {
        if pressed[index] == held[index] {
            continue;
        }
        held[index] = pressed[index];
        let button = key.button();
        actions.push(if pressed[index] {
            Action::PressButton { port, button }
        } else {
            Action::ReleaseButton { port, button }
        });
    }
    actions
}

#[cfg(test)]
mod tests {
    use super::*;
    use nes_core::nes::controller::Button as NesButton;

    #[test]
    fn every_pad_key_maps_to_its_gilrs_button() {
        let expected = [
            (PadKey::A, Button::South),
            (PadKey::B, Button::East),
            (PadKey::Select, Button::Select),
            (PadKey::Start, Button::Start),
            (PadKey::Up, Button::DPadUp),
            (PadKey::Down, Button::DPadDown),
            (PadKey::Left, Button::DPadLeft),
            (PadKey::Right, Button::DPadRight),
        ];
        for (key, button) in expected {
            assert_eq!(button_for_key(key), button, "{key:?}");
        }
    }

    #[test]
    fn stick_presses_only_past_the_deadzone() {
        assert!(!stick_pressed(PadKey::Up, 0.0, 0.49));
        assert!(stick_pressed(PadKey::Up, 0.0, 0.5));
        assert!(stick_pressed(PadKey::Down, 0.0, -0.5));
        assert!(stick_pressed(PadKey::Left, -0.5, 0.0));
        assert!(stick_pressed(PadKey::Right, 0.5, 0.0));
        // A diagonal can press both directions at once.
        assert!(stick_pressed(PadKey::Up, 0.9, 0.9));
        assert!(stick_pressed(PadKey::Right, 0.9, 0.9));
        // Face buttons ignore the stick.
        assert!(!stick_pressed(PadKey::A, 1.0, 1.0));
    }

    #[test]
    fn changed_actions_emit_one_edge_per_key_and_port() {
        let mut held = [false; PAD_KEYS.len()];
        let mut pressed = held;
        pressed[0] = true;
        assert_eq!(
            changed_actions(PadPort::B, &mut held, pressed),
            vec![Action::PressButton {
                port: PadPort::B,
                button: NesButton::A,
            }]
        );
        assert!(
            changed_actions(PadPort::B, &mut held, pressed).is_empty(),
            "an unchanged state emits nothing"
        );
        pressed[0] = false;
        assert_eq!(
            changed_actions(PadPort::B, &mut held, pressed),
            vec![Action::ReleaseButton {
                port: PadPort::B,
                button: NesButton::A,
            }]
        );
        assert!(held.iter().all(|held| !held));
    }
}
