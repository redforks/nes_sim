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
    BUTTONS, InputConfig, PadEdge, PadPort, PadPress, PadPresses, PadUuid, SpeedEdge, SpeedKind,
    TURBO_BUTTONS, changed_edges,
};
use crate::rewind::RewindCommand;
use crate::rewind_settings::RewindConfig;
use crate::turbo::{TurboHeldSnapshot, TurboSourceEdge, TurboSourceId};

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

/// One pad's raw Turbo trigger state: the physical down/up of each Turbo
/// binding at the last poll. This is transport only — a transition
/// reports a raw [`TurboSourceEdge`] tagged with this pad's identity,
/// in both Turbo Modes and in every app state (live, frozen, or
/// Zapper-suspended); the Turbo module decides what a transition means
/// and whether the port currently accepts it. `down` also feeds
/// [`Gamepads::turbo_snapshot`], the held-source snapshot a resume
/// reconciles against.
#[derive(Clone, Copy, Default)]
struct PadTurbo {
    /// Triggers physically down at the last poll, indexed like
    /// [`TURBO_BUTTONS`].
    down: [bool; 2],
}

impl PadTurbo {
    /// Fold this poll's trigger state into raw source edges: a rising
    /// trigger reports a press, a falling one a release, for the pad
    /// identified by `source` on its resolved `port`.
    fn observe(
        &mut self,
        port: PadPort,
        source: TurboSourceId,
        is_trigger_down: impl Fn(Button) -> bool,
    ) -> Vec<TurboSourceEdge> {
        let mut edges = Vec::new();
        for (index, button) in TURBO_BUTTONS.into_iter().enumerate() {
            let down = is_trigger_down(button);
            match (self.down[index], down) {
                (false, true) => edges.push(TurboSourceEdge::pressed(port, button, source)),
                (true, false) => edges.push(TurboSourceEdge::released(port, button, source)),
                _ => {}
            }
            self.down[index] = down;
        }
        edges
    }
}

/// One pad's Playback Speed trigger state. Only the pad driving Pad Port
/// A ever emits edges; `down` tracks the physical triggers at the last
/// poll for every port, and `engaged` is whether this source currently
/// counts in the resolver. [`Self::clear_engagement`] forgets the
/// engagement while keeping `down`, so a trigger still physically down
/// after a clear (Pause, Rewind entry, config window, focus or pad loss)
/// does not re-engage until it is released and pressed again. The first
/// poll after the pad appears only seeds `down` (mirroring
/// [`PadNormal`]'s pending-seed): a trigger already held when the pad
/// connected or was slotted never engages until released and pressed
/// again, so only a false-to-true transition engages.
#[derive(Clone, Copy, Default)]
struct PadSpeed {
    down: [bool; SpeedKind::ALL.len()],
    engaged: [bool; SpeedKind::ALL.len()],
    seeded: bool,
}

impl PadSpeed {
    fn observe(&mut self, port: PadPort, is_down: impl Fn(SpeedKind) -> bool) -> Vec<SpeedEdge> {
        if !self.seeded {
            self.seeded = true;
            for kind in SpeedKind::ALL {
                self.down[kind.index()] = is_down(kind);
            }
            return Vec::new();
        }
        let mut edges = Vec::new();
        for kind in SpeedKind::ALL {
            let index = kind.index();
            let down = is_down(kind);
            if port == PadPort::A {
                if down && !self.down[index] {
                    self.engaged[index] = true;
                    edges.push(SpeedEdge::Engage(kind));
                } else if !down && self.down[index] && self.engaged[index] {
                    self.engaged[index] = false;
                    edges.push(SpeedEdge::Disengage(kind));
                }
            }
            self.down[index] = down;
        }
        edges
    }

    fn clear_engagement(&mut self) {
        self.engaged = [false; SpeedKind::ALL.len()];
    }

    /// Observe the configured bindings: a kind is down when its bound
    /// pad button (if any) is pressed.
    fn observe_bound(
        &mut self,
        port: PadPort,
        input: &InputConfig,
        is_pressed: impl Fn(gilrs::Button) -> bool,
    ) -> Vec<SpeedEdge> {
        self.observe(port, |kind| {
            input.speed_gamepad_binding(kind).is_some_and(&is_pressed)
        })
    }
}

/// One pad's normal (non-Turbo) button holds across a user Pause.
///
/// `suspend` snapshots the holds at Pause entry. Polls while paused keep
/// tracking `held` against the physical pad (the caller drops their
/// edges), and `queue_resume_after_pause` arms the selective reconcile
/// the first poll after resume applies: a snapshot hold still down
/// re-presses exactly once (its tracked state resets to up before the
/// diff), while a button first pressed during the pause is seeded as
/// held (the diff emits nothing), so mashing buttons while paused
/// queues nothing for resume. A button released during the pause diffs
/// to up either way and stays released. `forget` (the config-window
/// clear point) while a suspension is owed turns the pending reconcile
/// into a plain seed, so cleared holds are not resurrected on resume.
#[derive(Clone, Copy, Default)]
struct PadNormal {
    held: [bool; 8],
    suspended: [bool; 8],
    suspended_active: bool,
    resume_pending: bool,
    seed_pending: bool,
}

impl PadNormal {
    fn suspend(&mut self) {
        if self.suspended_active {
            return;
        }
        self.suspended = self.held;
        self.suspended_active = true;
    }

    fn queue_resume_after_pause(&mut self) {
        if self.suspended_active {
            self.resume_pending = true;
        }
    }

    fn apply_pending(&mut self, pressed: [bool; 8]) {
        if self.seed_pending {
            self.held = pressed;
            self.clear_suspension();
        } else if self.resume_pending {
            for (index, was_suspended) in self.suspended.into_iter().enumerate() {
                self.held[index] = if was_suspended { false } else { pressed[index] };
            }
            self.clear_suspension();
        }
    }

    fn forget(&mut self) {
        self.held = [false; 8];
        if self.suspended_active {
            self.seed_pending = true;
            self.resume_pending = false;
        } else {
            self.clear_suspension();
        }
    }

    fn clear_suspension(&mut self) {
        self.suspended = [false; 8];
        self.suspended_active = false;
        self.resume_pending = false;
        self.seed_pending = false;
    }
}

/// A connected pad and the NES buttons it held at the last poll.
#[derive(Clone, Copy)]
struct Slot {
    id: GamepadId,
    /// The pad's stable identity, reported as its Turbo source identity.
    uuid: PadUuid,
    normal: PadNormal,
    /// Turbo trigger state for this pad's port.
    turbo: PadTurbo,
    /// Playback Speed trigger state for this pad (emits only on Port A).
    speed: PadSpeed,
    /// Rewind command buttons held at the last poll, indexed like
    /// [`RewindCommand::ALL`].
    rewind_held: [bool; RewindCommand::COUNT],
}

/// One poll's controller edges, raw Turbo source edges, Turbo port
/// clears (a pad left its port), Rewind commands and capture presses.
pub(crate) struct PadPoll {
    pub(crate) edges: Vec<PadEdge>,
    pub(crate) turbo: Vec<TurboSourceEdge>,
    /// Ports whose pad left this poll: the caller clears that port's
    /// Turbo state in the Turbo module.
    pub(crate) turbo_clears: Vec<PadPort>,
    /// Playback Speed edges (Pad Port A only).
    pub(crate) speed: Vec<SpeedEdge>,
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
        let mut turbo_clears = Vec::new();
        let mut speed = Vec::new();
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
        self.reconcile(input, &mut edges, &mut turbo_clears, &mut speed);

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
            slot.normal.apply_pending(pressed);
            edges.extend(changed_edges(port, &mut slot.normal.held, pressed));
            let source = TurboSourceId::Gamepad(slot.uuid);
            let observed_turbo = slot.turbo.observe(port, source, |button| {
                input
                    .turbo_gamepad_binding(port, button)
                    .is_some_and(|pad_button| gamepad.is_pressed(pad_button))
            });
            turbo.extend(observed_turbo);
            let observed_speed = slot
                .speed
                .observe_bound(port, input, |button| gamepad.is_pressed(button));
            speed.extend(observed_speed);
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
            turbo_clears,
            speed,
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
        turbo_clears: &mut Vec<PadPort>,
        speed: &mut Vec<SpeedEdge>,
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
                turbo_clears.push(port);
                if port == PadPort::A {
                    speed.push(SpeedEdge::Cancel);
                }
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
                uuid: connected[index].uuid,
                normal: PadNormal::default(),
                turbo: PadTurbo::default(),
                speed: PadSpeed::default(),
                rewind_held: [false; RewindCommand::COUNT],
            });
            log::info!("gamepad: {name} assigned to Controller {}", port.number());
        }
    }

    /// Mark every held button as up without emitting edges, and forget
    /// every Playback Speed engagement. Called on window close after the
    /// Turbo module and Speed resolver were cleared, so the next poll
    /// re-presses whatever is still physically held but no Turbo trigger
    /// engages until it is released and pressed again. The physical
    /// Turbo `down` state is kept, so a trigger still down does not look
    /// like a fresh press.
    pub(crate) fn forget_held(&mut self) {
        self.forget_normal_held();
        for slot in self.slots.iter_mut().flatten() {
            slot.speed.clear_engagement();
        }
    }

    /// Forget every pad's Playback Speed engagement, keeping the physical
    /// trigger state: the resolver was cleared elsewhere (a freeze entry
    /// or exit), so a trigger still down must not engage until it is
    /// released and pressed again.
    pub(crate) fn clear_speed_engagement(&mut self) {
        for slot in self.slots.iter_mut().flatten() {
            slot.speed.clear_engagement();
        }
    }

    /// Mark every held (normal) button as up without emitting edges,
    /// leaving Turbo and Rewind held state untouched. Leaving Rewind Mode
    /// uses this plus a Turbo resume against [`Self::turbo_snapshot`]: the normal buttons re-press
    /// from the next poll, while a reconciled Turbo engagement survives.
    /// A user-Pause resume does not use this (it queues the selective
    /// [`Self::resume_normal_held_after_pause`] instead); the config clear
    /// in [`Self::forget_held`] does, and while a Pause suspension is owed
    /// that turns the resume into a seed so nothing resurrects.
    /// Snapshot every pad's normal holds for a user Pause, beside
    /// a Turbo suspend: resume re-presses only these, so a
    /// button first pressed during the Pause stays dead until it is
    /// released and pressed again.
    pub(crate) fn suspend_normal_held(&mut self) {
        for slot in self.slots.iter_mut().flatten() {
            slot.normal.suspend();
        }
    }

    /// Queue the selective normal-hold reconcile a user Pause resume
    /// applies at its next poll (see `PadNormal`).
    pub(crate) fn resume_normal_held_after_pause(&mut self) {
        for slot in self.slots.iter_mut().flatten() {
            slot.normal.queue_resume_after_pause();
        }
    }

    pub(crate) fn forget_normal_held(&mut self) {
        for slot in self.slots.iter_mut().flatten() {
            slot.normal.forget();
            // Turbo `down` is kept: a trigger still down across the pause
            // must not look like a fresh press and re-latch on the next
            // poll. `rewind_held` is kept for the same reason: a still-held
            // Y must not re-enter Rewind Mode right after a commit.
        }
    }

    /// Snapshot every pad's physically-down Turbo triggers as held
    /// Turbo sources, by the port each pad currently drives. A Turbo
    /// resume reconciles the module's preserved source sets against
    /// this; a pad that left its port is absent (and its port was
    /// cleared by the loss), and a trigger pressed during a suspension
    /// is listed but was never in the preserved set, so it cannot
    /// engage or toggle until released and pressed again.
    pub(crate) fn turbo_snapshot(&self) -> TurboHeldSnapshot {
        let mut snapshot = TurboHeldSnapshot::default();
        for (index, slot) in self.slots.iter().enumerate() {
            let Some(slot) = slot else {
                continue;
            };
            let source = TurboSourceId::Gamepad(slot.uuid);
            for (button_index, button) in TURBO_BUTTONS.into_iter().enumerate() {
                if slot.turbo.down[button_index] {
                    snapshot.insert(PadPort::ALL[index], button, source);
                }
            }
        }
        snapshot
    }
}

/// Emit a release edge for every NES button `slot` held.
fn release_held(port: PadPort, slot: Slot, edges: &mut Vec<PadEdge>) {
    for (button_index, held) in slot.normal.held.into_iter().enumerate() {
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

    fn pad_source() -> TurboSourceId {
        TurboSourceId::Gamepad(PadUuid::new([7; 16]))
    }

    fn turbo_observed(turbo: &mut PadTurbo, a_down: bool, b_down: bool) -> Vec<TurboSourceEdge> {
        turbo.observe(PadPort::A, pad_source(), |button| match button {
            Button::A => a_down,
            Button::B => b_down,
            _ => false,
        })
    }

    #[test]
    fn raw_edges_report_every_transition_tagged_with_the_pad_source() {
        let mut turbo = PadTurbo::default();

        assert_eq!(
            turbo_observed(&mut turbo, true, false),
            vec![TurboSourceEdge::pressed(
                PadPort::A,
                Button::A,
                pad_source()
            )]
        );
        assert!(
            turbo_observed(&mut turbo, true, false).is_empty(),
            "still held: no repeat press"
        );
        assert_eq!(
            turbo_observed(&mut turbo, false, false),
            vec![TurboSourceEdge::released(
                PadPort::A,
                Button::A,
                pad_source()
            )],
            "the falling edge reports a raw release in every mode"
        );
        assert!(
            turbo_observed(&mut turbo, false, false).is_empty(),
            "already up: no repeated release"
        );
        assert_eq!(
            turbo_observed(&mut turbo, true, false),
            vec![TurboSourceEdge::pressed(
                PadPort::A,
                Button::A,
                pad_source()
            )],
            "the next press reports again"
        );
    }

    #[test]
    fn raw_a_and_b_edges_are_independent() {
        let mut turbo = PadTurbo::default();

        assert_eq!(
            turbo_observed(&mut turbo, true, true),
            vec![
                TurboSourceEdge::pressed(PadPort::A, Button::A, pad_source()),
                TurboSourceEdge::pressed(PadPort::A, Button::B, pad_source()),
            ]
        );
        assert_eq!(
            turbo_observed(&mut turbo, true, false),
            vec![TurboSourceEdge::released(
                PadPort::A,
                Button::B,
                pad_source()
            )],
            "letting go of B leaves A's edges alone"
        );
    }

    #[test]
    fn a_trigger_held_across_a_clear_is_not_a_fresh_press() {
        // `down` survives a clear (the Turbo module was reset elsewhere),
        // so a trigger still physically down reports nothing until it
        // releases — the release is a raw edge the module ignores for a
        // source it no longer holds.
        let mut turbo = PadTurbo { down: [true, true] };

        assert!(turbo_observed(&mut turbo, true, true).is_empty());
        assert_eq!(
            turbo_observed(&mut turbo, false, false),
            vec![
                TurboSourceEdge::released(PadPort::A, Button::A, pad_source()),
                TurboSourceEdge::released(PadPort::A, Button::B, pad_source()),
            ]
        );
    }

    #[test]
    fn a_hold_released_and_repressed_while_suspended_keeps_its_phase() {
        use crate::input::TurboMode;
        use crate::turbo::TurboState;

        let mut turbo = PadTurbo::default();
        let mut state = TurboState::new([TurboMode::Hold, TurboMode::Hold]);
        for edge in turbo_observed(&mut turbo, true, false) {
            state.apply_source_edge(edge);
        }
        assert_eq!(
            state.step_frame(),
            vec![PadEdge::Press(PadPort::A, Button::A)]
        );
        // The freeze suspends the module; polls keep reporting raw
        // edges, which the suspended module ignores.
        state.suspend();
        for edge in turbo_observed(&mut turbo, false, false) {
            state.apply_source_edge(edge);
        }
        for edge in turbo_observed(&mut turbo, true, false) {
            state.apply_source_edge(edge);
        }
        // Resume reconciles against the physical snapshot: the trigger
        // is down again, so the preserved source resumes silently.
        let mut snapshot = TurboHeldSnapshot::default();
        assert!(turbo.down[0], "the adapter tracked the re-press");
        snapshot.insert(PadPort::A, Button::A, pad_source());
        state.resume_all(&snapshot, None);
        // The phase survived at 1 (ON): the first stepped frame
        // re-presses from the reset resolved flag, and the autofire
        // then releases at phase 3 exactly as if the freeze never
        // intervened.
        assert_eq!(
            state.step_frame(),
            vec![PadEdge::Press(PadPort::A, Button::A)]
        );
        assert!(state.step_frame().is_empty());
        assert_eq!(
            state.step_frame(),
            vec![PadEdge::Release(PadPort::A, Button::A)]
        );
    }

    fn speed_observed(
        speed: &mut PadSpeed,
        port: PadPort,
        fast: bool,
        slow: bool,
    ) -> Vec<SpeedEdge> {
        speed.observe(port, |kind| match kind {
            SpeedKind::Fast => fast,
            SpeedKind::Slow => slow,
        })
    }

    #[test]
    fn port_a_speed_triggers_engage_and_disengage_on_edges() {
        let mut speed = PadSpeed::default();
        assert!(
            speed_observed(&mut speed, PadPort::A, false, false).is_empty(),
            "first poll seeds"
        );
        assert_eq!(
            speed_observed(&mut speed, PadPort::A, true, false),
            vec![SpeedEdge::Engage(SpeedKind::Fast)]
        );
        assert!(
            speed_observed(&mut speed, PadPort::A, true, false).is_empty(),
            "still held: no repeat engage"
        );
        assert_eq!(
            speed_observed(&mut speed, PadPort::A, true, true),
            vec![SpeedEdge::Engage(SpeedKind::Slow)]
        );
        assert_eq!(
            speed_observed(&mut speed, PadPort::A, false, true),
            vec![SpeedEdge::Disengage(SpeedKind::Fast)]
        );
        assert_eq!(
            speed_observed(&mut speed, PadPort::A, false, false),
            vec![SpeedEdge::Disengage(SpeedKind::Slow)]
        );
    }

    #[test]
    fn port_b_speed_triggers_never_emit_edges() {
        let mut speed = PadSpeed::default();
        assert!(speed_observed(&mut speed, PadPort::B, true, true).is_empty());
        assert!(speed_observed(&mut speed, PadPort::B, false, false).is_empty());
    }

    #[test]
    fn a_newly_appearing_pad_with_a_speed_trigger_held_does_not_engage_until_repressed() {
        let mut speed = PadSpeed::default();
        assert!(
            speed_observed(&mut speed, PadPort::A, true, false).is_empty(),
            "first poll seeds the held trigger without engaging"
        );
        assert!(
            speed_observed(&mut speed, PadPort::A, true, false).is_empty(),
            "still held: no engage"
        );
        assert!(
            speed_observed(&mut speed, PadPort::A, false, false).is_empty(),
            "release disengages nothing it never engaged"
        );
        assert_eq!(
            speed_observed(&mut speed, PadPort::A, true, false),
            vec![SpeedEdge::Engage(SpeedKind::Fast)],
            "released and pressed again, the trigger engages"
        );
    }

    #[test]
    fn a_speed_trigger_held_across_a_clear_does_not_reengage_until_repressed() {
        let mut speed = PadSpeed::default();
        assert!(
            speed_observed(&mut speed, PadPort::A, false, false).is_empty(),
            "first poll seeds"
        );
        assert_eq!(
            speed_observed(&mut speed, PadPort::A, true, false),
            vec![SpeedEdge::Engage(SpeedKind::Fast)]
        );
        speed.clear_engagement();
        assert!(
            speed_observed(&mut speed, PadPort::A, true, false).is_empty(),
            "still physically down after clear: no fresh engage"
        );
        assert!(
            speed_observed(&mut speed, PadPort::A, false, false).is_empty(),
            "its release disengages nothing it no longer holds"
        );
        assert_eq!(
            speed_observed(&mut speed, PadPort::A, true, false),
            vec![SpeedEdge::Engage(SpeedKind::Fast)],
            "a fresh press after release engages again"
        );
    }

    #[test]
    fn a_remapped_gamepad_speed_binding_drives_pad_speed() {
        let mut input = InputConfig::default();
        input.set_speed_gamepad(SpeedKind::Fast, Some(gilrs::Button::West));
        let mut speed = PadSpeed::default();

        // The default trigger no longer engages once remapped away.
        assert!(
            speed
                .observe_bound(PadPort::A, &input, |button| {
                    button == gilrs::Button::LeftTrigger2
                })
                .is_empty()
        );
        assert_eq!(
            speed.observe_bound(PadPort::A, &input, |button| {
                button == gilrs::Button::West
            }),
            vec![SpeedEdge::Engage(SpeedKind::Fast)],
            "the remapped button engages the same resolver edge"
        );
        assert_eq!(
            speed.observe_bound(PadPort::A, &input, |_| false),
            vec![SpeedEdge::Disengage(SpeedKind::Fast)]
        );
    }

    #[test]
    fn port_b_bound_speed_buttons_never_emit_edges() {
        use crate::input::{PlaybackSpeed, SpeedState};

        // Even with the speed bindings remapped to ordinary buttons, the
        // Port B pad's presses of them are not speed sources.
        let mut input = InputConfig::default();
        input.set_speed_gamepad(SpeedKind::Fast, Some(gilrs::Button::West));
        input.set_speed_gamepad(SpeedKind::Slow, Some(gilrs::Button::North));
        let mut speed = PadSpeed::default();
        let mut resolver = SpeedState::default();

        for pressed in [true, true, false, true] {
            for edge in speed.observe_bound(PadPort::B, &input, |_| pressed) {
                resolver.apply(edge);
            }
            assert_eq!(resolver.multiplier(), PlaybackSpeed::Normal);
        }
    }

    #[test]
    fn pad_pin_permutations_route_speed_only_from_the_port_a_pad() {
        use crate::input::{PadPin, PlaybackSpeed, SpeedState};

        let pads = [
            PadUuid::new([1; 16]),
            PadUuid::new([2; 16]),
            PadUuid::new([3; 16]),
        ];
        let pin = |uuid: PadUuid| {
            Some(PadPin {
                uuid,
                name: "Pad".to_owned(),
            })
        };
        // (pins for A and B, the pad assignment they must produce)
        let cases = [
            (None, None, [Some(0), Some(1)]),
            (pin(pads[1]), pin(pads[0]), [Some(1), Some(0)]),
            (None, pin(pads[0]), [Some(1), Some(0)]),
            (pin(pads[2]), pin(pads[0]), [Some(2), Some(0)]),
        ];
        for (pin_a, pin_b, expected) in cases {
            let mut input = InputConfig::default();
            input.set_pin(PadPort::A, pin_a).unwrap();
            input.set_pin(PadPort::B, pin_b).unwrap();
            let assignment = input.pad_assignment(&pads);
            assert_eq!(assignment, expected);

            // Every pad presses the fast trigger at once; only the pad
            // slotted on Port A may engage the resolver. Unslotted pads
            // are never observed by the poll at all.
            let mut per_pad = [PadSpeed::default(); 3];
            for pad in &mut per_pad {
                assert!(
                    pad.observe(PadPort::A, |_| false).is_empty(),
                    "first poll seeds"
                );
            }
            let mut resolver = SpeedState::default();
            for port in PadPort::ALL {
                let Some(index) = assignment[port.index()] else {
                    continue;
                };
                for edge in per_pad[index]
                    .observe_bound(port, &input, |button| button == gilrs::Button::LeftTrigger2)
                {
                    resolver.apply(edge);
                }
            }
            assert_eq!(
                resolver.multiplier(),
                PlaybackSpeed::Fast,
                "only the Port A pad's trigger engaged speed"
            );

            // The Port A pad lets go while the others keep holding: speed
            // returns to 1x, so no Port B or unslotted hold was counted.
            let a_index = assignment[PadPort::A.index()].unwrap();
            for edge in per_pad[a_index].observe_bound(PadPort::A, &input, |_| false) {
                resolver.apply(edge);
            }
            assert_eq!(resolver.multiplier(), PlaybackSpeed::Normal);
            assert!(!resolver.any_held());
        }
    }

    #[test]
    fn latch_press_during_rewind_is_dropped_without_toggling_at_exit() {
        use crate::turbo::TurboState;

        // The adapter keeps reporting raw transitions while frozen; the
        // suspended Turbo module ignores them, so a trigger pressed and
        // released during Rewind never toggles, and only a genuine
        // fresh press after exit does.
        let mut turbo = PadTurbo::default();
        let mut state = TurboState::default();
        state.suspend();
        for edge in turbo_observed(&mut turbo, true, false) {
            state.apply_source_edge(edge);
        }
        for edge in turbo_observed(&mut turbo, false, false) {
            state.apply_source_edge(edge);
        }
        state.resume_all(&TurboHeldSnapshot::default(), None);
        assert_eq!(state.status_suffix(), None, "no latch was toggled");
        for edge in turbo_observed(&mut turbo, true, false) {
            state.apply_source_edge(edge);
        }
        assert_eq!(
            state.status_suffix().as_deref(),
            Some(" | Turbo: P1 A"),
            "a fresh press after exit toggles normally"
        );
    }

    fn normal_pressed(buttons: &[Button]) -> [bool; 8] {
        let mut pressed = [false; 8];
        for button in buttons {
            let index = BUTTONS
                .iter()
                .position(|candidate| candidate == button)
                .unwrap();
            pressed[index] = true;
        }
        pressed
    }

    fn poll_normal(normal: &mut PadNormal, pressed: [bool; 8]) -> Vec<PadEdge> {
        normal.apply_pending(pressed);
        changed_edges(PadPort::A, &mut normal.held, pressed)
    }

    #[test]
    fn a_pad_button_held_before_pause_re_presses_once_on_resume() {
        let mut normal = PadNormal::default();
        assert_eq!(
            poll_normal(&mut normal, normal_pressed(&[Button::Right])),
            vec![PadEdge::Press(PadPort::A, Button::Right)]
        );
        normal.suspend();
        // Still held through the pause; the resume poll re-presses it once.
        let _ = poll_normal(&mut normal, normal_pressed(&[Button::Right]));
        normal.queue_resume_after_pause();
        assert_eq!(
            poll_normal(&mut normal, normal_pressed(&[Button::Right])),
            vec![PadEdge::Press(PadPort::A, Button::Right)],
            "a button held from before the pause re-presses exactly once"
        );
        assert!(
            poll_normal(&mut normal, normal_pressed(&[Button::Right])).is_empty(),
            "and not again while it stays down"
        );
    }

    #[test]
    fn a_pad_button_first_pressed_during_pause_stays_dead_on_resume() {
        let mut normal = PadNormal::default();
        normal.suspend();
        // First pressed while paused and still held at resume: the
        // during-pause polls track it, but resume must not press it.
        let _ = poll_normal(&mut normal, normal_pressed(&[Button::A]));
        normal.queue_resume_after_pause();
        assert!(
            poll_normal(&mut normal, normal_pressed(&[Button::A])).is_empty(),
            "a during-pause first press queues nothing for resume"
        );
        // Its later release is the ordinary diff release, and a fresh
        // press after that works again.
        assert_eq!(
            poll_normal(&mut normal, normal_pressed(&[])),
            vec![PadEdge::Release(PadPort::A, Button::A)]
        );
        assert_eq!(
            poll_normal(&mut normal, normal_pressed(&[Button::A])),
            vec![PadEdge::Press(PadPort::A, Button::A)]
        );
    }

    #[test]
    fn a_pad_press_during_pause_without_an_intervening_poll_stays_dead() {
        let mut normal = PadNormal::default();
        normal.suspend();
        // No poll ran while paused (a Pause requests no repaint), so the
        // tracked held state is stale when resume is queued.
        normal.queue_resume_after_pause();
        assert!(
            poll_normal(&mut normal, normal_pressed(&[Button::B])).is_empty(),
            "the first poll after resume seeds the during-pause press instead of pressing it"
        );
    }

    #[test]
    fn a_pad_button_released_during_pause_stays_released_on_resume() {
        let mut normal = PadNormal::default();
        poll_normal(&mut normal, normal_pressed(&[Button::A]));
        normal.suspend();
        let _ = poll_normal(&mut normal, normal_pressed(&[]));
        normal.queue_resume_after_pause();
        assert!(poll_normal(&mut normal, normal_pressed(&[])).is_empty());
    }

    #[test]
    fn a_config_clear_while_paused_is_not_resurrected_on_resume() {
        let mut normal = PadNormal::default();
        poll_normal(&mut normal, normal_pressed(&[Button::A]));
        normal.suspend();
        let _ = poll_normal(&mut normal, normal_pressed(&[Button::A]));
        // The config window's clear point (`forget_held`) lands while the
        // pause is still suspended.
        normal.forget();
        normal.queue_resume_after_pause();
        assert!(
            poll_normal(&mut normal, normal_pressed(&[Button::A])).is_empty(),
            "a hold cleared while paused does not re-press when the pause later resumes"
        );
    }

    #[test]
    fn releasing_rewind_ends_the_hold() {
        let mut was_down = [false; RewindCommand::COUNT];
        PadRewind::observe(PadPort::A, &mut was_down, |_| true);

        let released = PadRewind::observe(PadPort::A, &mut was_down, no_buttons);

        assert_eq!(released, PadRewind::default());
    }
}
