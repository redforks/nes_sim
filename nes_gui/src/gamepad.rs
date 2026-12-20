//! Thin `gilrs` adapter: device ownership, the two Pad Port slots, hotplug and
//! held-state diffing.
//!
//! All mapping policy lives in [`crate::input`]; this module only turns live
//! pad state into that module's inputs and forwards the edges it emits. It has
//! no unit tests: gilrs needs hardware, and the translation it calls is tested
//! purely.

use gilrs::{Axis, EventType, GamepadId, Gilrs};

use crate::input::{BUTTONS, InputConfig, PadEdge, PadPort, changed_edges};

/// One NES controller port per pad slot, in connection order.
const PORTS: [PadPort; 2] = [PadPort::A, PadPort::B];

/// A connected pad and the NES buttons it held at the last poll.
#[derive(Clone, Copy)]
struct Slot {
    id: GamepadId,
    held: [bool; 8],
}

/// Owns `gilrs` and the two NES controller-port slots.
pub(crate) struct Gamepads {
    gilrs: Gilrs,
    slots: [Option<Slot>; PORTS.len()],
}

impl Gamepads {
    /// Open the gamepad subsystem. Returns `None` (after a warning) when
    /// `gilrs` cannot initialize, so keyboard input keeps working.
    pub(crate) fn open() -> Option<Self> {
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

    /// The connected pad name for each port, in slot order. A pad is named by
    /// the port it drives, so the window can list Controller 1 then 2.
    pub(crate) fn pad_names(&self) -> [Option<String>; PORTS.len()] {
        self.slots.map(|slot| {
            slot.and_then(|slot| self.gilrs.connected_gamepad(slot.id))
                .map(|gamepad| gamepad.name().to_owned())
        })
    }

    /// Drain device events and return this pass's controller edges, plus the
    /// first digital button press when `capture` is set. Hotplug is handled
    /// first: a disconnected pad releases everything it held, and the next
    /// connected pad takes the freed slot.
    pub(crate) fn poll(
        &mut self,
        input: &InputConfig,
        capture: bool,
    ) -> (Vec<PadEdge>, Option<gilrs::Button>) {
        let mut edges = Vec::new();
        let mut captured = None;
        while let Some(event) = self.gilrs.next_event() {
            match event.event {
                EventType::Connected => self.connect(event.id),
                EventType::Disconnected => self.disconnect(event.id, &mut edges),
                EventType::ButtonPressed(button, _)
                    if capture && captured.is_none() && button != gilrs::Button::Unknown =>
                {
                    captured = Some(button);
                }
                _ => {}
            }
        }

        for (slot, port) in self.slots.iter_mut().zip(PORTS) {
            let Some(slot) = slot else {
                continue;
            };
            let Some(gamepad) = self.gilrs.connected_gamepad(slot.id) else {
                continue;
            };
            let pressed = input.gamepad_pressed(
                port,
                |button| gamepad.is_pressed(button),
                (
                    gamepad.value(Axis::LeftStickX),
                    gamepad.value(Axis::LeftStickY),
                ),
            );
            edges.extend(changed_edges(port, &mut slot.held, pressed));
        }
        (edges, captured)
    }

    /// Assign pads that were already connected when `gilrs` opened.
    fn assign_connected(&mut self) {
        let ids: Vec<GamepadId> = self.gilrs.gamepads().map(|(id, _)| id).collect();
        for id in ids {
            self.connect(id);
        }
    }

    /// Give a newly connected pad the first free port. A third pad has no NES
    /// port to drive and is ignored.
    fn connect(&mut self, id: GamepadId) {
        if self.slots.iter().flatten().any(|slot| slot.id == id) {
            return;
        }
        let Some(index) = self.slots.iter().position(Option::is_none) else {
            log::info!("gamepad: third pad ignored, both controller ports are taken");
            return;
        };
        let name = self
            .gilrs
            .connected_gamepad(id)
            .map(|gamepad| gamepad.name().to_owned())
            .unwrap_or_default();
        self.slots[index] = Some(Slot {
            id,
            held: [false; 8],
        });
        log::info!("gamepad: {name} connected as controller {:?}", PORTS[index]);
    }

    /// Release every NES button the pad held, then free its port.
    fn disconnect(&mut self, id: GamepadId, edges: &mut Vec<PadEdge>) {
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
        for (button_index, held) in slot.held.into_iter().enumerate() {
            if held {
                edges.push(PadEdge::Release(port, BUTTONS[button_index]));
            }
        }
        log::info!("gamepad: controller {port:?} disconnected");
    }
}
