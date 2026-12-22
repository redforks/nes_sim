//! Thin `gilrs` adapter: device ownership, the two Pad Port slots, hotplug,
//! Pad Pins and held-state diffing.
//!
//! All mapping policy lives in [`crate::input`]; this module only turns live
//! pad state into that module's inputs and forwards the edges it emits. It has
//! no unit tests: gilrs needs hardware, and the assignment policy it calls is
//! tested purely.

use gilrs::{Axis, EventType, GamepadId, Gilrs};

use crate::input::{
    BUTTONS, InputConfig, PadEdge, PadPort, PadPress, PadPresses, PadUuid, TURBO_BUTTONS,
    TurboEdge, changed_edges,
};
use crate::rewind::RewindCommand;

/// The default pad buttons for the Rewind commands on Controller 1, in
/// [`RewindCommand`] order: Xbox-style Y, A, B. Ticket #315 makes them
/// configurable; until then they are fixed.
const REWIND_BUTTONS: [(RewindCommand, gilrs::Button); 3] = [
    (RewindCommand::Rewind, gilrs::Button::North),
    (RewindCommand::Commit, gilrs::Button::South),
    (RewindCommand::Cancel, gilrs::Button::East),
];

/// A Rewind command pressed on a pad this pass, tagged with its port.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct PadRewindPress {
    pub(crate) port: PadPort,
    pub(crate) command: RewindCommand,
}

/// A connected pad and the NES buttons it held at the last poll.
#[derive(Clone, Copy)]
struct Slot {
    id: GamepadId,
    held: [bool; 8],
    /// Turbo triggers held at the last poll, indexed like [`TURBO_BUTTONS`].
    turbo_held: [bool; 2],
    /// Rewind command buttons held at the last poll, indexed like
    /// [`REWIND_BUTTONS`].
    rewind_held: [bool; REWIND_BUTTONS.len()],
}

/// One poll's controller edges, Turbo edges, Rewind presses (held and newly
/// pressed) and capture presses.
pub(crate) struct PadPoll {
    pub(crate) edges: Vec<PadEdge>,
    pub(crate) turbo: Vec<TurboEdge>,
    /// Rewind command buttons that went down this poll: the tap edges.
    pub(crate) rewind: Vec<PadRewindPress>,
    /// Rewind command buttons that are down right now, for hold-repeat.
    pub(crate) rewind_held: Vec<PadRewindPress>,
    pub(crate) presses: PadPresses,
}

/// One pad gilrs reports right now, for reconciliation and the pin selector.
struct PadInfo {
    id: GamepadId,
    uuid: PadUuid,
    name: String,
}

/// One pad gilrs reports right now, for the pin selector.
pub(crate) struct ConnectedPad {
    pub(crate) uuid: PadUuid,
    pub(crate) name: String,
    /// The port it currently drives, if it has one.
    pub(crate) port: Option<PadPort>,
}

/// Owns `gilrs` and the two NES controller-port slots.
pub(crate) struct Gamepads {
    gilrs: Gilrs,
    slots: [Option<Slot>; PadPort::ALL.len()],
}

impl Gamepads {
    /// Open the gamepad subsystem. Returns the failure reason (after a
    /// warning) when `gilrs` cannot initialize, so keyboard input keeps
    /// working and the input window can explain why.
    pub(crate) fn open() -> Result<Self, String> {
        match Gilrs::new() {
            Ok(gilrs) => Ok(Self {
                gilrs,
                slots: [None; PadPort::ALL.len()],
            }),
            Err(error) => {
                log::warn!("gamepad input disabled: {error}");
                Err(error.to_string())
            }
        }
    }

    /// The connected pad name for each port, in slot order. A pad is named by
    /// the port it drives, so the window can list Controller 1 then 2.
    pub(crate) fn pad_names(&self) -> [Option<String>; PadPort::ALL.len()] {
        self.slots.map(|slot| {
            slot.and_then(|slot| self.gilrs.connected_gamepad(slot.id))
                .map(|gamepad| gamepad.name().to_owned())
        })
    }

    /// Every pad gilrs reports right now, with the port it drives. Used by the
    /// Pad Pin dropdown, which must also list pads that drive no port.
    pub(crate) fn connected_pads(&self) -> Vec<ConnectedPad> {
        self.pads()
            .into_iter()
            .map(|pad| ConnectedPad {
                uuid: pad.uuid,
                name: pad.name,
                port: self.port_of(pad.id),
            })
            .collect()
    }

    /// Every connected pad in gilrs' stable id order.
    fn pads(&self) -> Vec<PadInfo> {
        self.gilrs
            .gamepads()
            .map(|(id, gamepad)| PadInfo {
                id,
                uuid: PadUuid::new(gamepad.uuid()),
                name: gamepad.name().to_owned(),
            })
            .collect()
    }

    /// Drain device events, reconcile the slots with the current Pad Pins and
    /// return this pass's controller edges, Turbo edges, plus the first
    /// digital button press per port when `capture` is set.
    pub(crate) fn poll(&mut self, input: &InputConfig, capture: bool) -> PadPoll {
        let mut edges = Vec::new();
        let mut turbo = Vec::new();
        let mut rewind = Vec::new();
        let mut rewind_held = Vec::new();
        let mut presses: PadPresses = [None; PadPort::ALL.len()];
        let mut captured: Vec<(GamepadId, gilrs::Button)> = Vec::new();
        while let Some(event) = self.gilrs.next_event() {
            if let EventType::ButtonPressed(button, _) = event.event
                && capture
                && button != gilrs::Button::Unknown
            {
                captured.push((event.id, button));
            }
        }

        // Hotplug, disconnects and pin changes all land here: a pad that left
        // releases what it held, and a pinned pad takes its port even when it
        // connected later.
        self.reconcile(input, &mut edges, &mut turbo);

        for (id, button) in captured {
            if let Some(port) = self.port_of(id)
                && presses[port.index()].is_none()
            {
                presses[port.index()] = Some(PadPress { port, button });
            }
        }

        for (slot, port) in self.slots.iter_mut().zip(PadPort::ALL) {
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
            for (index, button) in TURBO_BUTTONS.into_iter().enumerate() {
                let turbo_pressed = input
                    .turbo_gamepad_binding(port, button)
                    .is_some_and(|pad_button| gamepad.is_pressed(pad_button));
                if turbo_pressed && !slot.turbo_held[index] {
                    turbo.push(TurboEdge::Press(port, button));
                }
                slot.turbo_held[index] = turbo_pressed;
            }
            for (index, (command, button)) in REWIND_BUTTONS.into_iter().enumerate() {
                let pressed = gamepad.is_pressed(button);
                if pressed {
                    if !slot.rewind_held[index] {
                        rewind.push(PadRewindPress { port, command });
                    }
                    rewind_held.push(PadRewindPress { port, command });
                }
                slot.rewind_held[index] = pressed;
            }
        }
        PadPoll {
            edges,
            turbo,
            rewind,
            rewind_held,
            presses,
        }
    }

    /// The port a connected pad drives, if it owns a slot.
    fn port_of(&self, id: GamepadId) -> Option<PadPort> {
        self.slots
            .iter()
            .position(|slot| slot.is_some_and(|slot| slot.id == id))
            .map(|index| PadPort::ALL[index])
    }

    /// Make the slots match the pad assignment the config implies. A pad that
    /// changes port (or leaves) releases every NES button it held first, so no
    /// button sticks, clears that port's Turbo latches, and the new port starts
    /// from a clean held state.
    fn reconcile(
        &mut self,
        input: &InputConfig,
        edges: &mut Vec<PadEdge>,
        turbo: &mut Vec<TurboEdge>,
    ) {
        let connected = self.pads();
        let uuids: Vec<PadUuid> = connected.iter().map(|pad| pad.uuid).collect();
        let assignment = input.pad_assignment(&uuids);

        for port in PadPort::ALL {
            let desired = assignment[port.index()].map(|index| connected[index].id);
            if self.slots[port.index()].map(|slot| slot.id) == desired {
                continue;
            }
            if let Some(slot) = self.slots[port.index()].take() {
                release_held(port, slot, edges);
                turbo.push(TurboEdge::Cancel(port));
                log::info!("gamepad: Controller {} released", port.number());
            }
        }

        for port in PadPort::ALL {
            let Some(index) = assignment[port.index()] else {
                continue;
            };
            if self.slots[port.index()].is_some() {
                continue;
            }
            let (id, name) = (&connected[index].id, &connected[index].name);
            self.slots[port.index()] = Some(Slot {
                id: *id,
                held: [false; 8],
                turbo_held: [false; 2],
                rewind_held: [false; REWIND_BUTTONS.len()],
            });
            log::info!("gamepad: {name} assigned to Controller {}", port.number());
        }
    }

    /// Mark every held button as up without emitting edges. Called after the
    /// suppressed releases are replayed on window close, so the next poll
    /// re-presses whatever is still physically held.
    pub(crate) fn forget_held(&mut self) {
        for slot in self.slots.iter_mut().flatten() {
            slot.held = [false; 8];
            // `turbo_held` is kept: a trigger still down across the pause must
            // not look like a fresh press and re-latch on the next poll.
            // `rewind_held` is kept for the same reason: a still-held Y must
            // not re-enter Rewind Mode right after a commit.
        }
    }
}

/// Emit a release edge for every NES button `slot` held.
fn release_held(port: PadPort, slot: Slot, edges: &mut Vec<PadEdge>) {
    for (button_index, held) in slot.held.into_iter().enumerate() {
        if held {
            edges.push(PadEdge::Release(port, BUTTONS[button_index]));
        }
    }
}
