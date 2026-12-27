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
    TURBO_BUTTONS, TurboEdge, TurboMode, changed_edges,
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

/// One pad's Turbo trigger state, and the edges a poll derives from it:
/// a Latch reports only the rising edge (a toggle), while a Hold engages
/// on the way down and disengages on the way up.
///
/// `down` is the physical trigger state at the last poll; `engaged` is
/// whether this gamepad source currently counts in the resolver. The two
/// differ across a pause whose clear dropped the resolver's count while
/// the trigger stayed down: the next poll reports nothing (no rising
/// edge), and the eventual release disengages only if this source engaged.
/// While Rewind Mode owns input ([`Self::suspend`]), `observe` only tracks
/// `down` and emits nothing — the resolver keeps the suspended engagement
/// and phase, exactly as a still-held keyboard Hold does — and
/// [`Self::resume`] reconciles the suspended snapshot against the
/// trigger's physical state at exit, so a release-and-repress during
/// Rewind resumes engaged and a press made only during Rewind never
/// engages.
#[derive(Clone, Copy, Default)]
struct PadTurbo {
    /// Triggers physically down at the last poll, indexed like
    /// [`TURBO_BUTTONS`].
    down: [bool; 2],
    /// This source currently engages its slot in the resolver (Hold only).
    engaged: [bool; 2],
    /// The engagements suspended for Rewind Mode, as of the start of the
    /// poll that entered it: a press or release arriving in that same poll
    /// is a during-Rewind change, reconciled by `resume`, not an entry
    /// state the resolver already holds.
    suspended: [bool; 2],
    /// Engagements as of the most recent poll's start; `suspend` reads it.
    engaged_at_poll_start: [bool; 2],
    /// Rewind Mode owns input: polls track `down` but emit no edges.
    rewinding: bool,
}

impl PadTurbo {
    /// Fold this poll's trigger state into edge(s) for the resolver.
    fn observe(
        &mut self,
        mode: TurboMode,
        port: PadPort,
        is_trigger_down: impl Fn(Button) -> bool,
    ) -> Vec<TurboEdge> {
        self.engaged_at_poll_start = self.engaged;
        let mut edges = Vec::new();
        for (index, button) in TURBO_BUTTONS.into_iter().enumerate() {
            let down = is_trigger_down(button);
            if !self.rewinding {
                let edge = match (mode, self.down[index], down) {
                    (_, false, true) => {
                        if mode == TurboMode::Hold {
                            self.engaged[index] = true;
                        }
                        Some(mode.down_edge(port, button))
                    }
                    (TurboMode::Hold, true, false) if self.engaged[index] => {
                        self.engaged[index] = false;
                        Some(TurboEdge::Disengage(port, button))
                    }
                    _ => None,
                };
                if let Some(edge) = edge {
                    edges.push(edge);
                }
            }
            self.down[index] = down;
        }
        edges
    }

    /// Enter Rewind Mode: snapshot the engagements the resolver holds
    /// (as of this poll's start; see the `suspended` field) and go quiet.
    /// A second suspend while already rewinding keeps the first snapshot.
    fn suspend(&mut self) {
        if self.rewinding {
            return;
        }
        self.suspended = self.engaged_at_poll_start;
        self.rewinding = true;
    }

    /// Leave Rewind Mode: a suspended engagement whose trigger is down
    /// again resumes silently (the resolver never dropped it, phase
    /// included, however often it was released and re-pressed meanwhile);
    /// one whose trigger is up disengages here. A trigger pressed only
    /// during Rewind was never suspended, so it neither engages now nor
    /// disengages on its later release.
    fn resume(&mut self, port: PadPort) -> Vec<TurboEdge> {
        if !self.rewinding {
            return Vec::new();
        }
        let mut edges = Vec::new();
        for (index, button) in TURBO_BUTTONS.into_iter().enumerate() {
            self.engaged[index] = self.suspended[index] && self.down[index];
            if self.suspended[index] && !self.down[index] {
                edges.push(TurboEdge::Disengage(port, button));
            }
        }
        self.suspended = [false; 2];
        self.rewinding = false;
        edges
    }

    /// Forget every engagement without emitting edges, keeping the
    /// physical `down` state: the resolver was cleared elsewhere (a
    /// config pause), so a trigger still down must not engage until it
    /// is released and pressed again, and its release must not disengage
    /// a count it no longer holds.
    fn clear_engagement(&mut self) {
        self.engaged = [false; 2];
        self.suspended = [false; 2];
        self.engaged_at_poll_start = [false; 2];
        self.rewinding = false;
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
    normal: PadNormal,
    /// Turbo trigger state for this pad's port.
    turbo: PadTurbo,
    /// Playback Speed trigger state for this pad (emits only on Port A).
    speed: PadSpeed,
    /// Rewind command buttons held at the last poll, indexed like
    /// [`RewindCommand::ALL`].
    rewind_held: [bool; RewindCommand::COUNT],
}

/// One poll's controller edges, Turbo edges, Rewind commands and capture
/// presses.
pub(crate) struct PadPoll {
    pub(crate) edges: Vec<PadEdge>,
    pub(crate) turbo: Vec<TurboEdge>,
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
        self.reconcile(input, &mut edges, &mut turbo, &mut speed);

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
            let observed_turbo = slot.turbo.observe(input.turbo_mode(port), port, |button| {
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
        turbo: &mut Vec<TurboEdge>,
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
                turbo.push(TurboEdge::Cancel(port));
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
                normal: PadNormal::default(),
                turbo: PadTurbo::default(),
                speed: PadSpeed::default(),
                rewind_held: [false; RewindCommand::COUNT],
            });
            log::info!("gamepad: {name} assigned to Controller {}", port.number());
        }
    }

    /// Mark every held button as up without emitting edges, and forget
    /// every Turbo engagement. Called on window close after the resolver
    /// was cleared, so the next poll re-presses whatever is still
    /// physically held but no Turbo trigger engages until it is released
    /// and pressed again. The physical Turbo `down` state is kept, so a
    /// trigger still down does not look like a fresh press.
    pub(crate) fn forget_held(&mut self) {
        self.forget_normal_held();
        for slot in self.slots.iter_mut().flatten() {
            slot.turbo.clear_engagement();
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
    /// uses this plus [`Self::resume_turbo`]: the normal buttons re-press
    /// from the next poll, while a reconciled Turbo engagement survives.
    /// A user-Pause resume does not use this (it queues the selective
    /// [`Self::resume_normal_held_after_pause`] instead); the config clear
    /// in [`Self::forget_held`] does, and while a Pause suspension is owed
    /// that turns the resume into a seed so nothing resurrects.
    /// Snapshot every pad's normal holds for a user Pause, beside
    /// [`Self::suspend_turbo`]: resume re-presses only these, so a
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

    /// Snapshot every pad's Turbo engagements for Rewind Mode. Called as
    /// Rewind Mode is entered; polls then track trigger state silently
    /// until [`Self::resume_turbo`].
    pub(crate) fn suspend_turbo(&mut self) {
        for slot in self.slots.iter_mut().flatten() {
            slot.turbo.suspend();
        }
    }

    /// Forget one port's gamepad Turbo engagements (its mode just changed
    /// and the resolver cleared the port), keeping the physical down
    /// state so a still-down trigger is not a fresh press in the new mode.
    pub(crate) fn clear_turbo_engagement(&mut self, port: PadPort) {
        if let Some(slot) = &mut self.slots[port.index()] {
            slot.turbo.clear_engagement();
        }
    }

    /// Snapshot one port's pad Turbo engagements for a device switch
    /// (the Zapper owning Port 2), leaving every other port live:
    /// polls then track that pad's trigger silently until
    /// [`Self::resume_turbo_port`], exactly as a Rewind suspend does.
    pub(crate) fn suspend_turbo_port(&mut self, port: PadPort) {
        if let Some(slot) = &mut self.slots[port.index()] {
            slot.turbo.suspend();
        }
    }

    /// Reconcile one port's suspended Turbo engagements against the
    /// trigger's physical state (the Zapper handing Port 2 back to the
    /// Gamepad), returning the Disengage edges owed; a trigger still
    /// held resumes silently because the resolver kept its count.
    pub(crate) fn resume_turbo_port(&mut self, port: PadPort) -> Vec<TurboEdge> {
        match &mut self.slots[port.index()] {
            Some(slot) => slot.turbo.resume(port),
            None => Vec::new(),
        }
    }

    /// Reconcile every pad's suspended Turbo engagements against the
    /// triggers' physical state at Rewind exit, returning the Disengage
    /// edges owed (a still-held trigger resumes silently).
    pub(crate) fn resume_turbo(&mut self) -> Vec<TurboEdge> {
        let mut edges = Vec::new();
        for (index, slot) in self.slots.iter_mut().enumerate() {
            if let Some(slot) = slot {
                edges.extend(slot.turbo.resume(PadPort::ALL[index]));
            }
        }
        edges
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

    fn turbo_observed(
        mode: TurboMode,
        turbo: &mut PadTurbo,
        a_down: bool,
        b_down: bool,
    ) -> Vec<TurboEdge> {
        turbo.observe(mode, PadPort::A, |button| match button {
            Button::A => a_down,
            Button::B => b_down,
            _ => false,
        })
    }

    #[test]
    fn latch_mode_reports_only_the_rising_edge() {
        let mut turbo = PadTurbo::default();

        assert_eq!(
            turbo_observed(TurboMode::Latch, &mut turbo, true, false),
            vec![TurboEdge::Press(PadPort::A, Button::A)]
        );
        assert!(
            turbo_observed(TurboMode::Latch, &mut turbo, true, false).is_empty(),
            "still held: no second toggle"
        );
        assert!(
            turbo_observed(TurboMode::Latch, &mut turbo, false, false).is_empty(),
            "releasing a latch trigger emits nothing"
        );
        assert_eq!(
            turbo_observed(TurboMode::Latch, &mut turbo, true, false),
            vec![TurboEdge::Press(PadPort::A, Button::A)],
            "the next press toggles again"
        );
    }

    #[test]
    fn hold_mode_engages_on_press_and_disengages_on_release() {
        let mut turbo = PadTurbo::default();

        assert_eq!(
            turbo_observed(TurboMode::Hold, &mut turbo, true, false),
            vec![TurboEdge::Engage(PadPort::A, Button::A)]
        );
        assert!(
            turbo_observed(TurboMode::Hold, &mut turbo, true, false).is_empty(),
            "still held: no second engagement"
        );
        assert_eq!(
            turbo_observed(TurboMode::Hold, &mut turbo, false, false),
            vec![TurboEdge::Disengage(PadPort::A, Button::A)]
        );
        assert!(
            turbo_observed(TurboMode::Hold, &mut turbo, false, false).is_empty(),
            "already up: no repeated disengagement"
        );
    }

    #[test]
    fn hold_a_and_b_edges_are_independent() {
        let mut turbo = PadTurbo::default();

        assert_eq!(
            turbo_observed(TurboMode::Hold, &mut turbo, true, true),
            vec![
                TurboEdge::Engage(PadPort::A, Button::A),
                TurboEdge::Engage(PadPort::A, Button::B),
            ]
        );
        assert_eq!(
            turbo_observed(TurboMode::Hold, &mut turbo, true, false),
            vec![TurboEdge::Disengage(PadPort::A, Button::B)],
            "letting go of B leaves A's hold running"
        );
    }

    #[test]
    fn a_trigger_held_across_a_pause_emits_nothing_on_the_next_poll() {
        // `forget_held` keeps the physical `down` state (and drops the
        // engagement), so a trigger still physically down after the pause
        // is "still held", never a fresh edge — and its later release
        // disengages nothing, because the cleared source never engaged.
        let mut turbo = PadTurbo {
            down: [true, true],
            ..PadTurbo::default()
        };

        assert!(turbo_observed(TurboMode::Latch, &mut turbo, true, true).is_empty());
        assert!(turbo_observed(TurboMode::Hold, &mut turbo, true, true).is_empty());
        assert!(turbo_observed(TurboMode::Hold, &mut turbo, false, false).is_empty());
    }

    #[test]
    fn a_hold_continuously_held_across_rewind_resumes_silently() {
        let mut turbo = PadTurbo::default();
        assert_eq!(
            turbo_observed(TurboMode::Hold, &mut turbo, true, false),
            vec![TurboEdge::Engage(PadPort::A, Button::A)]
        );
        // A further held poll: the entry snapshot reads engaged as of the
        // entry poll's start, by when this hold is already engaged.
        assert!(turbo_observed(TurboMode::Hold, &mut turbo, true, false).is_empty());
        turbo.suspend();
        assert!(turbo_observed(TurboMode::Hold, &mut turbo, true, false).is_empty());
        assert!(
            turbo.resume(PadPort::A).is_empty(),
            "still held: no new edge"
        );
        assert_eq!(
            turbo_observed(TurboMode::Hold, &mut turbo, false, false),
            vec![TurboEdge::Disengage(PadPort::A, Button::A)],
            "the release after Rewind disengages the resumed hold exactly once"
        );
    }

    #[test]
    fn a_hold_released_and_repressed_during_rewind_resumes_engaged() {
        let mut turbo = PadTurbo::default();
        turbo_observed(TurboMode::Hold, &mut turbo, true, false);
        turbo_observed(TurboMode::Hold, &mut turbo, true, false);
        turbo.suspend();
        assert!(turbo_observed(TurboMode::Hold, &mut turbo, false, false).is_empty());
        assert!(turbo_observed(TurboMode::Hold, &mut turbo, true, false).is_empty());
        assert!(
            turbo.resume(PadPort::A).is_empty(),
            "down at exit: silent resume"
        );
        assert_eq!(
            turbo_observed(TurboMode::Hold, &mut turbo, false, false),
            vec![TurboEdge::Disengage(PadPort::A, Button::A)]
        );
    }

    #[test]
    fn a_hold_released_during_rewind_disengages_at_exit() {
        let mut turbo = PadTurbo::default();
        turbo_observed(TurboMode::Hold, &mut turbo, true, false);
        turbo_observed(TurboMode::Hold, &mut turbo, true, false);
        turbo.suspend();
        assert!(turbo_observed(TurboMode::Hold, &mut turbo, false, false).is_empty());
        assert_eq!(
            turbo.resume(PadPort::A),
            vec![TurboEdge::Disengage(PadPort::A, Button::A)]
        );
        assert!(turbo_observed(TurboMode::Hold, &mut turbo, false, false).is_empty());
    }

    #[test]
    fn a_press_during_rewind_only_never_engages() {
        let mut turbo = PadTurbo::default();
        turbo.suspend();
        assert!(turbo_observed(TurboMode::Hold, &mut turbo, true, false).is_empty());
        assert!(
            turbo.resume(PadPort::A).is_empty(),
            "not held at entry: no engage"
        );
        assert!(turbo_observed(TurboMode::Hold, &mut turbo, true, false).is_empty());
        assert!(
            turbo_observed(TurboMode::Hold, &mut turbo, false, false).is_empty(),
            "its release must not disengage a count it never held"
        );
    }

    #[test]
    fn a_press_in_the_entry_poll_is_a_during_rewind_press() {
        // The poll that enters Rewind already folded the press (its edge is
        // dropped by the caller); the snapshot is as of that poll's start,
        // so the trigger must not engage at exit — the keyboard parity.
        let mut turbo = PadTurbo::default();
        assert_eq!(
            turbo_observed(TurboMode::Hold, &mut turbo, true, false),
            vec![TurboEdge::Engage(PadPort::A, Button::A)]
        );
        turbo.suspend();
        assert!(turbo_observed(TurboMode::Hold, &mut turbo, true, false).is_empty());
        assert!(turbo.resume(PadPort::A).is_empty());
        assert!(turbo_observed(TurboMode::Hold, &mut turbo, false, false).is_empty());
    }

    #[test]
    fn a_released_and_repressed_hold_keeps_its_resolver_phase_across_rewind() {
        use crate::input::TurboState;

        let mut turbo = PadTurbo::default();
        let mut state = TurboState::default();
        for edge in turbo_observed(TurboMode::Hold, &mut turbo, true, false) {
            match edge {
                TurboEdge::Engage(port, button) => state.engage(port, button),
                other => panic!("unexpected edge {other:?}"),
            }
        }
        assert_eq!(
            state.step_frame(),
            vec![PadEdge::Press(PadPort::A, Button::A)]
        );
        assert!(turbo_observed(TurboMode::Hold, &mut turbo, true, false).is_empty());
        turbo.suspend();
        state.suspend();
        // Released and re-pressed while rewinding: no edges reach the
        // resolver, so its count and phase are untouched.
        assert!(turbo_observed(TurboMode::Hold, &mut turbo, false, false).is_empty());
        assert!(turbo_observed(TurboMode::Hold, &mut turbo, true, false).is_empty());
        assert!(turbo.resume(PadPort::A).is_empty());
        // The phase survived at 1 (ON): the first stepped frame re-presses
        // from the reset resolved flag, and the autofire then releases at
        // phase 3 exactly as if Rewind had never intervened.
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
        let mut turbo = PadTurbo::default();
        turbo.suspend();
        assert!(turbo_observed(TurboMode::Latch, &mut turbo, true, false).is_empty());
        assert!(turbo.resume(PadPort::A).is_empty());
        assert!(turbo_observed(TurboMode::Latch, &mut turbo, true, false).is_empty());
        assert!(turbo_observed(TurboMode::Latch, &mut turbo, false, false).is_empty());
        assert_eq!(
            turbo_observed(TurboMode::Latch, &mut turbo, true, false),
            vec![TurboEdge::Press(PadPort::A, Button::A)],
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
