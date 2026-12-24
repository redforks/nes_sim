//! Thin `gilrs` adapter: device ownership, the two Pad Port slots, hotplug,
//! Pad Pins and held-state diffing.
//!
//! All mapping policy lives in [`crate::input`]; this module only turns live
//! pad state into that module's inputs and forwards the edges it emits. gilrs
//! itself needs hardware, but the pure per-poll edge derivation (`PadRewind`,
//! `PadTurbo`) is unit-tested.

use gilrs::{Axis, EventType, GamepadId, Gilrs};
use nes_core::nes::controller::Button;

use crate::input::{
    BUTTONS, InputConfig, PadEdge, PadPort, PadPress, PadPresses, PadUuid, TURBO_BUTTONS,
    TurboEdge, TurboMode, changed_edges,
};
use crate::rewind::RewindCommand;
use crate::rewind_settings::RewindConfig;

/// Controller 1's Rewind commands for one poll.
///
/// Only the pad on Controller 1 drives Rewind Mode: another port's buttons
/// never become commands. One value replaces the old parallel "pressed" and
/// "held" press lists.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub(crate) struct PadRewind {
    /// The first command that went down this poll, in [`RewindCommand::ALL`]
    /// order.
    pub(crate) pressed: Option<RewindCommand>,
    /// Whether the Rewind command is held right now, for hold-scrub.
    pub(crate) held: bool,
}

impl PadRewind {
    /// Fold one pad's per-command down state into this poll's Rewind input.
    /// `was_down` is that pad's held state from the last poll, updated for
    /// every port; only Controller 1's edges are reported.
    fn observe(
        port: PadPort,
        was_down: &mut [bool; RewindCommand::COUNT],
        is_down: impl Fn(RewindCommand) -> bool,
    ) -> Self {
        let mut rewind = Self::default();
        for command in RewindCommand::ALL {
            let index = command.index();
            let down = is_down(command);
            if port == PadPort::A {
                if down && !was_down[index] {
                    rewind.pressed.get_or_insert(command);
                }
                if command == RewindCommand::Rewind && down {
                    rewind.held = true;
                }
            }
            was_down[index] = down;
        }
        rewind
    }
}

/// One pad's Turbo trigger edges for a poll, derived from the port's Turbo
/// Mode: a Latch reports only the rising edge (a toggle), while a Hold
/// engages on the way down and disengages on the way up.
struct PadTurbo;

impl PadTurbo {
    /// Fold one pad's per-button Turbo trigger state into this poll's
    /// edges. `was_held` is that pad's trigger state from the last poll,
    /// updated in place; a trigger still down across a pause (whose held
    /// state `forget_held` keeps) reports nothing.
    fn observe(
        mode: TurboMode,
        port: PadPort,
        was_held: &mut [bool; 2],
        is_trigger_down: impl Fn(Button) -> bool,
    ) -> Vec<TurboEdge> {
        let mut edges = Vec::new();
        for (index, button) in TURBO_BUTTONS.into_iter().enumerate() {
            let down = is_trigger_down(button);
            let edge = match (mode, was_held[index], down) {
                (_, false, true) => Some(match mode {
                    TurboMode::Latch => TurboEdge::Press(port, button),
                    TurboMode::Hold => TurboEdge::Engage(port, button),
                }),
                (TurboMode::Hold, true, false) => Some(TurboEdge::Disengage(port, button)),
                _ => None,
            };
            if let Some(edge) = edge {
                edges.push(edge);
            }
            was_held[index] = down;
        }
        edges
    }
}

/// A connected pad and the NES buttons it held at the last poll.
#[derive(Clone, Copy)]
struct Slot {
    id: GamepadId,
    held: [bool; 8],
    /// Turbo triggers held at the last poll, indexed like [`TURBO_BUTTONS`].
    turbo_held: [bool; 2],
    /// Rewind command buttons held at the last poll, indexed like
    /// [`RewindCommand::ALL`].
    rewind_held: [bool; RewindCommand::COUNT],
}

/// One poll's controller edges, Turbo edges, Rewind commands and capture
/// presses.
pub(crate) struct PadPoll {
    pub(crate) edges: Vec<PadEdge>,
    pub(crate) turbo: Vec<TurboEdge>,
    /// Controller 1's Rewind command edges and held state.
    pub(crate) rewind: PadRewind,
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
    pub(crate) fn poll(
        &mut self,
        input: &InputConfig,
        rewind_config: &RewindConfig,
        capture: bool,
    ) -> PadPoll {
        let mut edges = Vec::new();
        let mut turbo = Vec::new();
        let mut rewind = PadRewind::default();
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
            let observed_turbo = PadTurbo::observe(
                input.turbo_mode(port),
                port,
                &mut slot.turbo_held,
                |button| {
                    input
                        .turbo_gamepad_binding(port, button)
                        .is_some_and(|pad_button| gamepad.is_pressed(pad_button))
                },
            );
            turbo.extend(observed_turbo);
            let observed = PadRewind::observe(port, &mut slot.rewind_held, |command| {
                rewind_config
                    .pad_binding(command)
                    .is_some_and(|button| gamepad.is_pressed(button))
            });
            if port == PadPort::A {
                rewind = observed;
            }
        }
        PadPoll {
            edges,
            turbo,
            rewind,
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
                rewind_held: [false; RewindCommand::COUNT],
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

#[cfg(test)]
mod tests {
    use super::*;

    fn no_buttons(command: RewindCommand) -> bool {
        let _ = command;
        false
    }

    #[test]
    fn only_controller_one_drives_rewind() {
        let mut was_down = [false; RewindCommand::COUNT];

        let from_controller_two = PadRewind::observe(PadPort::B, &mut was_down, |_| true);

        assert_eq!(from_controller_two, PadRewind::default());
        assert!(
            was_down.iter().all(|down| *down),
            "the other port still tracks its own held state"
        );
    }

    #[test]
    fn controller_one_reports_the_first_command_in_row_order() {
        let mut was_down = [false; RewindCommand::COUNT];

        let rewind = PadRewind::observe(PadPort::A, &mut was_down, |_| true);

        assert_eq!(rewind.pressed, Some(RewindCommand::Rewind));
        assert!(rewind.held, "Rewind is the hold-scrub command");
    }

    #[test]
    fn a_held_command_is_not_a_new_press() {
        let mut was_down = [false; RewindCommand::COUNT];
        PadRewind::observe(PadPort::A, &mut was_down, |command| {
            command == RewindCommand::Rewind
        });

        let again = PadRewind::observe(PadPort::A, &mut was_down, |command| {
            command == RewindCommand::Rewind
        });

        assert_eq!(again.pressed, None, "no edge while it stays down");
        assert!(again.held, "but it is still held");
    }

    #[test]
    fn commit_is_a_press_but_not_a_hold() {
        let mut was_down = [false; RewindCommand::COUNT];

        let commit = PadRewind::observe(PadPort::A, &mut was_down, |command| {
            command == RewindCommand::Commit
        });

        assert_eq!(commit.pressed, Some(RewindCommand::Commit));
        assert!(!commit.held, "only Rewind repeats while held");
    }

    fn turbo_observed(
        mode: TurboMode,
        was_held: &mut [bool; 2],
        a_down: bool,
        b_down: bool,
    ) -> Vec<TurboEdge> {
        PadTurbo::observe(mode, PadPort::A, was_held, |button| match button {
            Button::A => a_down,
            Button::B => b_down,
            _ => false,
        })
    }

    #[test]
    fn latch_mode_reports_only_the_rising_edge() {
        let mut was_held = [false; 2];

        assert_eq!(
            turbo_observed(TurboMode::Latch, &mut was_held, true, false),
            vec![TurboEdge::Press(PadPort::A, Button::A)]
        );
        assert!(
            turbo_observed(TurboMode::Latch, &mut was_held, true, false).is_empty(),
            "still held: no second toggle"
        );
        assert!(
            turbo_observed(TurboMode::Latch, &mut was_held, false, false).is_empty(),
            "releasing a latch trigger emits nothing"
        );
        assert_eq!(
            turbo_observed(TurboMode::Latch, &mut was_held, true, false),
            vec![TurboEdge::Press(PadPort::A, Button::A)],
            "the next press toggles again"
        );
    }

    #[test]
    fn hold_mode_engages_on_press_and_disengages_on_release() {
        let mut was_held = [false; 2];

        assert_eq!(
            turbo_observed(TurboMode::Hold, &mut was_held, true, false),
            vec![TurboEdge::Engage(PadPort::A, Button::A)]
        );
        assert!(
            turbo_observed(TurboMode::Hold, &mut was_held, true, false).is_empty(),
            "still held: no second engagement"
        );
        assert_eq!(
            turbo_observed(TurboMode::Hold, &mut was_held, false, false),
            vec![TurboEdge::Disengage(PadPort::A, Button::A)]
        );
        assert!(
            turbo_observed(TurboMode::Hold, &mut was_held, false, false).is_empty(),
            "already up: no repeated disengagement"
        );
    }

    #[test]
    fn hold_a_and_b_edges_are_independent() {
        let mut was_held = [false; 2];

        assert_eq!(
            turbo_observed(TurboMode::Hold, &mut was_held, true, true),
            vec![
                TurboEdge::Engage(PadPort::A, Button::A),
                TurboEdge::Engage(PadPort::A, Button::B),
            ]
        );
        assert_eq!(
            turbo_observed(TurboMode::Hold, &mut was_held, true, false),
            vec![TurboEdge::Disengage(PadPort::A, Button::B)],
            "letting go of B leaves A's hold running"
        );
    }

    #[test]
    fn a_trigger_held_across_a_pause_emits_nothing_on_the_next_poll() {
        // `forget_held` keeps `turbo_held`, so a trigger still physically
        // down after the pause is "still held", never a fresh edge.
        let mut was_held = [true, true];

        assert!(turbo_observed(TurboMode::Hold, &mut was_held, true, true).is_empty());
        assert!(turbo_observed(TurboMode::Latch, &mut was_held, true, true).is_empty());
    }

    #[test]
    fn releasing_rewind_ends_the_hold() {
        let mut was_down = [false; RewindCommand::COUNT];
        PadRewind::observe(PadPort::A, &mut was_down, |_| true);

        let released = PadRewind::observe(PadPort::A, &mut was_down, no_buttons);

        assert_eq!(released, PadRewind::default());
    }
}
