//! The one owner of Turbo source identity, engagement, phase and
//! lifecycle.
//!
//! The keyboard router and the gamepad poll are transport only: they
//! report raw press/release edges ([`TurboSourceEdge`]) tagged with the
//! already-resolved Pad Port (Pad Pins applied by the adapter), the Turbo
//! slot (A or B), and a stable source identity (the physical key, or the
//! gamepad's UUID), plus held-source snapshots when a suspension ends.
//! Neither adapter classifies Latch vs Hold, counts sources, or tracks
//! engagement: this module owns the held-source set per port/slot, the
//! Latch flag, the three-frames-ON/three-frames-OFF phase, and the
//! suspend/resume/clear lifecycle the freeze owner and the Zapper
//! device switch drive. Counts are always derived from the set, so a
//! delayed or missed release cannot desync layers, a second source
//! joining a Hold cannot restart its phase, and the same source can
//! never be counted twice.
//!
//! The module does not decide *when* a transition occurs — the input
//! freeze owner ([`crate::input_freeze`]) and the Port 2 device seam
//! do — it only applies the typed operations they call: suspend
//! (preserve), resume (reconcile against a held snapshot), and clear
//! (destroy, per port or everything).

use std::collections::HashSet;

use eframe::egui::Key;
use nes_core::nes::controller::Button;
use rust_i18n::t;

use crate::input::{PadEdge, PadPort, PadUuid, TURBO_BUTTONS, TurboMode, button_name, turbo_index};

/// The stable identity of one physical Turbo source: one keyboard key,
/// or one gamepad (by UUID) — physical source plus slot is the identity,
/// so two distinct sources count separately and one source pressing
/// twice never double-counts.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub(crate) enum TurboSourceId {
    Keyboard(Key),
    Gamepad(PadUuid),
}

/// One raw Turbo source edge: `source` went down (`pressed`) or let go
/// on `port`'s Turbo `button` slot. Carries no mode classification —
/// Latch vs Hold is this module's business.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct TurboSourceEdge {
    pub(crate) port: PadPort,
    pub(crate) button: Button,
    pub(crate) source: TurboSourceId,
    pub(crate) pressed: bool,
}

impl TurboSourceEdge {
    pub(crate) fn pressed(port: PadPort, button: Button, source: TurboSourceId) -> Self {
        Self {
            port,
            button,
            source,
            pressed: true,
        }
    }

    pub(crate) fn released(port: PadPort, button: Button, source: TurboSourceId) -> Self {
        Self {
            port,
            button,
            source,
            pressed: false,
        }
    }
}

/// The physical sources still held at a resume, as adapters snapshot
/// them: `(port, button, source)` triples. A resumed Hold keeps exactly
/// the intersection of its preserved source set with this snapshot.
#[derive(Debug, Default)]
pub(crate) struct TurboHeldSnapshot(HashSet<(usize, usize, TurboSourceId)>);

impl TurboHeldSnapshot {
    pub(crate) fn insert(&mut self, port: PadPort, button: Button, source: TurboSourceId) {
        if let Some(button_slot) = turbo_index(button) {
            self.0.insert((port.index(), button_slot, source));
        }
    }

    pub(crate) fn contains(&self, port: PadPort, button: Button, source: TurboSourceId) -> bool {
        match turbo_index(button) {
            Some(button_slot) => self.0.contains(&(port.index(), button_slot, source)),
            None => false,
        }
    }

    pub(crate) fn extend(&mut self, other: Self) {
        self.0.extend(other.0);
    }

    /// Keep only entries for one port (a per-port resume snapshot built
    /// from an all-ports one).
    pub(crate) fn retain_port(&mut self, port: PadPort) {
        self.0
            .retain(|(port_slot, _, _)| *port_slot == port.index());
    }
}

/// One Turbo slot's runtime state: the held-source set, the Latch flag,
/// and the six-frame phase position. Which of the two drivers is live
/// depends on the port's [`TurboMode`]; the other stays inert (a mode
/// switch clears the port, so they never coexist here).
#[derive(Debug, Default)]
struct TurboSlot {
    sources: HashSet<TurboSourceId>,
    latch: bool,
    phase: u8,
}

impl TurboSlot {
    fn is_active(&self, mode: TurboMode) -> bool {
        match mode {
            TurboMode::Latch => self.latch,
            TurboMode::Hold => !self.sources.is_empty(),
        }
    }
}

/// One Pad Port's Turbo state: its persisted mode (mirrored here so
/// source edges classify in exactly one place), whether a preserving
/// suspension owns it, and its A/B slots.
#[derive(Debug)]
struct TurboPort {
    mode: TurboMode,
    suspended: bool,
    slots: [TurboSlot; TURBO_BUTTONS.len()],
}

impl TurboPort {
    fn new(mode: TurboMode) -> Self {
        Self {
            mode,
            suspended: false,
            slots: [TurboSlot::default(), TurboSlot::default()],
        }
    }
}

/// The runtime Turbo state and the combined A/B state resolved each
/// frame.
///
/// Normal presses are counted rather than stored as one flag: a keyboard
/// and a gamepad can hold the same NES button, and the shared controller
/// bit must stay set until every source lets go. Turbo contributes
/// through each slot's driver above, so
/// `resolved = normal > 0 OR turbo phase ON` while the driver is active.
#[derive(Debug)]
pub(crate) struct TurboState {
    ports: [TurboPort; PadPort::ALL.len()],
    normal: [[u8; TURBO_BUTTONS.len()]; PadPort::ALL.len()],
    resolved: [[bool; TURBO_BUTTONS.len()]; PadPort::ALL.len()],
}

impl Default for TurboState {
    fn default() -> Self {
        Self::new([TurboMode::Latch, TurboMode::Latch])
    }
}

impl TurboState {
    /// Frames the ON phase lasts: six-frame period, 50% duty, ten state
    /// changes per second at the NES frame rate.
    const ON_FRAMES: u8 = 3;
    const PERIOD_FRAMES: u8 = 6;

    /// A fresh state for the given per-port modes (the persisted Turbo
    /// Modes the input config carries).
    pub(crate) fn new(modes: [TurboMode; PadPort::ALL.len()]) -> Self {
        Self {
            ports: [TurboPort::new(modes[0]), TurboPort::new(modes[1])],
            normal: [[0; TURBO_BUTTONS.len()]; PadPort::ALL.len()],
            resolved: [[false; TURBO_BUTTONS.len()]; PadPort::ALL.len()],
        }
    }

    /// A normal A/B press: counts the source and clears that slot's
    /// latch. An engaged Hold is not cancelled: the normal hold simply
    /// ORs into the resolver, masking the autofire phase while it lasts.
    pub(crate) fn press(&mut self, port: PadPort, button: Button) {
        let Some(button_slot) = turbo_index(button) else {
            return;
        };
        let port_slot = port.index();
        self.normal[port_slot][button_slot] = self.normal[port_slot][button_slot].saturating_add(1);
        let port_state = &mut self.ports[port_slot];
        let slot = &mut port_state.slots[button_slot];
        slot.latch = false;
        if !slot.is_active(port_state.mode) {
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

    /// Apply one raw source edge: a press joins the slot's held-source
    /// set, a release leaves it, and the port's Turbo Mode decides what
    /// the transition means.
    ///
    /// Latch: a *fresh* press (a source not already in the set) toggles
    /// the latch, unless the normal button is held; a new latch starts
    /// in the ON phase. Releasing a Latch source never clears the latch.
    ///
    /// Hold: the first source of an inactive slot starts the autofire
    /// in its ON phase; a source joining an active slot does not
    /// restart the phase; the autofire ends only when the last source
    /// leaves. Engaging while the normal button is held is allowed
    /// (the phase is masked until the normal press lets go).
    ///
    /// While the port is suspended (a preserving freeze, or the Zapper
    /// owning Port 2) every edge is ignored: the preserved set, latch
    /// and phase stand until [`Self::resume_all`] /
    /// [`Self::resume_port`] reconcile them against the physical
    /// snapshot, so a press made and released entirely during the
    /// suspension neither toggles nor engages, and one still held at
    /// resume is not added.
    pub(crate) fn apply_source_edge(&mut self, edge: TurboSourceEdge) {
        let Some(button_slot) = turbo_index(edge.button) else {
            return;
        };
        let port_slot = edge.port.index();
        if self.ports[port_slot].suspended {
            return;
        }
        if !edge.pressed {
            self.ports[port_slot].slots[button_slot]
                .sources
                .remove(&edge.source);
            return;
        }
        let mode = self.ports[port_slot].mode;
        let slot = &mut self.ports[port_slot].slots[button_slot];
        let was_active = slot.is_active(mode);
        if !slot.sources.insert(edge.source) {
            return;
        }
        match mode {
            TurboMode::Latch => {
                if self.normal[port_slot][button_slot] > 0 {
                    return;
                }
                slot.latch = !slot.latch;
                slot.phase = 0;
            }
            TurboMode::Hold => {
                if !was_active {
                    slot.phase = 0;
                }
            }
        }
    }

    /// Choose one port's Turbo Mode and clear that port's Turbo state:
    /// a latch or Hold engaged under the old mode must not carry into
    /// the new one. Returns the releases the clear itself needs.
    pub(crate) fn set_mode(&mut self, port: PadPort, mode: TurboMode) -> Vec<PadEdge> {
        let releases = self.clear_port(port);
        self.ports[port.index()].mode = mode;
        releases
    }

    /// Advance one emulated frame and return the A/B edges the combined
    /// state changed by. (Test shorthand for `step_frame_excluding(None)`.)
    #[cfg(test)]
    pub(crate) fn step_frame(&mut self) -> Vec<PadEdge> {
        self.step_frame_excluding(None)
    }

    /// [`Self::step_frame`] with one port not stepped at all: its slots
    /// keep their phase and produce no edges. A suspended port is never
    /// stepped either (a freeze suspends every port; the Zapper
    /// suspends Port B), exactly as if no frame ran for it.
    pub(crate) fn step_frame_excluding(&mut self, excluded: Option<PadPort>) -> Vec<PadEdge> {
        let mut edges = Vec::new();
        for port in PadPort::ALL {
            if Some(port) == excluded || self.ports[port.index()].suspended {
                continue;
            }
            for (button_slot, button) in TURBO_BUTTONS.into_iter().enumerate() {
                let port_slot = port.index();
                let mode = self.ports[port_slot].mode;
                let slot = &mut self.ports[port_slot].slots[button_slot];
                let turbo_on = slot.is_active(mode) && slot.phase < Self::ON_FRAMES;
                let resolved = self.normal[port_slot][button_slot] > 0 || turbo_on;
                if resolved != self.resolved[port_slot][button_slot] {
                    self.resolved[port_slot][button_slot] = resolved;
                    edges.push(if resolved {
                        PadEdge::Press(port, button)
                    } else {
                        PadEdge::Release(port, button)
                    });
                }
                if slot.is_active(mode) {
                    slot.phase = (slot.phase + 1) % Self::PERIOD_FRAMES;
                }
            }
        }
        edges
    }

    /// Clear every latch and Hold source, keeping a button held by normal
    /// input held, and return the releases the clear itself needs.
    pub(crate) fn clear_all(&mut self) -> Vec<PadEdge> {
        self.clear(PadPort::ALL)
    }

    /// Clear one port's latches and Hold sources (its pad left, or its
    /// Turbo Mode changed) and return needed releases.
    pub(crate) fn clear_port(&mut self, port: PadPort) -> Vec<PadEdge> {
        self.clear([port])
    }

    fn clear(&mut self, ports: impl IntoIterator<Item = PadPort>) -> Vec<PadEdge> {
        let mut edges = Vec::new();
        for port in ports {
            self.ports[port.index()].suspended = false;
            for (button_slot, button) in TURBO_BUTTONS.into_iter().enumerate() {
                let port_slot = port.index();
                self.ports[port_slot].slots[button_slot] = TurboSlot::default();
                if self.resolved[port_slot][button_slot] && self.normal[port_slot][button_slot] == 0
                {
                    self.resolved[port_slot][button_slot] = false;
                    edges.push(PadEdge::Release(port, button));
                }
            }
        }
        edges
    }

    /// Suspend every port for a preserving freeze (Rewind Mode or a
    /// user Pause) without dropping any Turbo driver: the freeze is a
    /// pause, not an input reset. Normal hold counts are forgotten
    /// because every source is released for the freeze and re-derived
    /// from the devices on exit, and the resolved state restarts so the
    /// resumed machine receives its press edges again. Source sets,
    /// latches and phases are preserved exactly; source edges and
    /// frame steps are ignored while suspended.
    pub(crate) fn suspend(&mut self) {
        for port in PadPort::ALL {
            self.suspend_port(port);
        }
    }

    /// Suspend one port the way [`Self::suspend`] suspends every port:
    /// normal hold counts and resolved state are forgotten for that
    /// port alone, while its source sets, latches, and phase are
    /// preserved exactly. The Zapper owns Port 2 without destroying a
    /// Port B Turbo engagement; switching back resumes the preserved
    /// slots.
    pub(crate) fn suspend_port(&mut self, port: PadPort) {
        let port_slot = port.index();
        self.ports[port_slot].suspended = true;
        self.normal[port_slot] = [0; TURBO_BUTTONS.len()];
        self.resolved[port_slot] = [false; TURBO_BUTTONS.len()];
    }

    /// End a preserving suspension for every port except `except` (the
    /// port an independent suspension still owns, e.g. Port B while the
    /// Zapper is selected): reconcile each slot's held-source set
    /// against the physical snapshot — a source still held resumes
    /// silently with its phase untouched, one let go during the freeze
    /// leaves the set. A Latch flag is preserved regardless of the
    /// snapshot; only its source set reconciles, so the let-go source's
    /// next fresh press toggles again.
    pub(crate) fn resume_all(&mut self, snapshot: &TurboHeldSnapshot, except: Option<PadPort>) {
        for port in PadPort::ALL {
            if Some(port) != except {
                self.resume_port(port, snapshot);
            }
        }
    }

    /// End one port's preserving suspension (see [`Self::resume_all`]):
    /// the Zapper handing Port 2 back to the Gamepad.
    pub(crate) fn resume_port(&mut self, port: PadPort, snapshot: &TurboHeldSnapshot) {
        let port_state = &mut self.ports[port.index()];
        port_state.suspended = false;
        for (button_slot, button) in TURBO_BUTTONS.into_iter().enumerate() {
            port_state.slots[button_slot]
                .sources
                .retain(|source| snapshot.contains(port, button, *source));
        }
    }

    /// Whether any latch or Hold source engagement is active.
    pub(crate) fn any_active(&self) -> bool {
        self.ports.iter().any(|port_state| {
            port_state
                .slots
                .iter()
                .any(|slot| slot.is_active(port_state.mode))
        })
    }

    /// The status-bar suffix while any Latch-mode latch is active, in
    /// port then A/B order: ` | Turbo: P1 A, P2 B`. A Hold-mode port
    /// never appears here, whatever its slots hold: Hold engagement is
    /// state the player is physically holding right now, so the bar
    /// stays uncluttered.
    pub(crate) fn status_suffix(&self) -> Option<String> {
        let mut parts = Vec::new();
        for port in PadPort::ALL {
            let port_state = &self.ports[port.index()];
            if port_state.mode != TurboMode::Latch {
                continue;
            }
            for (button_slot, button) in TURBO_BUTTONS.into_iter().enumerate() {
                if port_state.slots[button_slot].latch {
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

#[cfg(test)]
mod tests {
    use super::*;

    fn kb(key: Key) -> TurboSourceId {
        TurboSourceId::Keyboard(key)
    }

    fn pad(id: u8) -> TurboSourceId {
        TurboSourceId::Gamepad(PadUuid::new([id; 16]))
    }

    fn down(turbo: &mut TurboState, port: PadPort, button: Button, source: TurboSourceId) {
        turbo.apply_source_edge(TurboSourceEdge::pressed(port, button, source));
    }

    fn up(turbo: &mut TurboState, port: PadPort, button: Button, source: TurboSourceId) {
        turbo.apply_source_edge(TurboSourceEdge::released(port, button, source));
    }

    fn hold_state() -> TurboState {
        TurboState::new([TurboMode::Hold, TurboMode::Hold])
    }

    fn snapshot(entries: &[(PadPort, Button, TurboSourceId)]) -> TurboHeldSnapshot {
        let mut held = TurboHeldSnapshot::default();
        for &(port, button, source) in entries {
            held.insert(port, button, source);
        }
        held
    }

    #[test]
    fn latch_toggles_on_a_fresh_press_and_autofires_three_on_three_off() {
        let mut turbo = TurboState::default();
        down(&mut turbo, PadPort::A, Button::A, kb(Key::Q));
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Press(PadPort::A, Button::A)],
            "first ON frame"
        );
        assert!(turbo.step_frame().is_empty(), "second ON frame");
        assert!(turbo.step_frame().is_empty(), "third ON frame");
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Release(PadPort::A, Button::A)],
            "first OFF frame"
        );
        assert!(turbo.step_frame().is_empty(), "second OFF frame");
        assert!(turbo.step_frame().is_empty(), "third OFF frame");
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Press(PadPort::A, Button::A)],
            "the next ON phase starts from a fresh phase"
        );
    }

    #[test]
    fn latch_releasing_the_trigger_keeps_the_latch_and_a_second_fresh_press_toggles_off() {
        let mut turbo = TurboState::default();
        down(&mut turbo, PadPort::A, Button::A, kb(Key::Q));
        turbo.step_frame();
        up(&mut turbo, PadPort::A, Button::A, kb(Key::Q));
        assert!(turbo.any_active(), "releasing the trigger keeps the latch");
        down(&mut turbo, PadPort::A, Button::A, kb(Key::Q));
        assert_eq!(
            turbo.status_suffix(),
            None,
            "the second fresh press toggled the latch off"
        );
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Release(PadPort::A, Button::A)],
            "the still-resolved button releases on the next frame"
        );
    }

    #[test]
    fn the_same_source_pressing_twice_never_toggles_twice() {
        let mut turbo = TurboState::default();
        down(&mut turbo, PadPort::A, Button::A, kb(Key::Q));
        down(&mut turbo, PadPort::A, Button::A, kb(Key::Q));
        assert_eq!(
            turbo.status_suffix().as_deref(),
            Some(" | Turbo: P1 A"),
            "one source, one toggle, however often its press repeats"
        );
    }

    #[test]
    fn normal_press_clears_the_latch_and_a_turbo_press_while_normal_held_is_ignored() {
        let mut turbo = TurboState::default();
        down(&mut turbo, PadPort::A, Button::A, kb(Key::Q));
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Press(PadPort::A, Button::A)]
        );
        turbo.press(PadPort::A, Button::A);
        assert_eq!(
            turbo.status_suffix(),
            None,
            "the normal press cleared the latch"
        );
        assert!(
            turbo.step_frame().is_empty(),
            "the normal hold keeps the button resolved"
        );
        up(&mut turbo, PadPort::A, Button::A, kb(Key::Q));
        down(&mut turbo, PadPort::A, Button::A, kb(Key::Q));
        assert_eq!(
            turbo.status_suffix(),
            None,
            "a Turbo press while the normal button is held never latches"
        );
        turbo.release(PadPort::A, Button::A);
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Release(PadPort::A, Button::A)],
            "with latch clear and normal gone, the button releases"
        );
    }

    #[test]
    fn normal_counts_every_source_until_all_let_go() {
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
    fn hold_runs_only_while_a_source_is_held() {
        let mut turbo = hold_state();
        down(&mut turbo, PadPort::A, Button::A, kb(Key::Q));
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Press(PadPort::A, Button::A)],
            "first ON frame"
        );
        assert!(turbo.step_frame().is_empty(), "second ON frame");
        assert!(turbo.step_frame().is_empty(), "third ON frame");
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Release(PadPort::A, Button::A)],
            "first OFF frame"
        );
        assert!(turbo.step_frame().is_empty(), "second OFF frame");
        assert!(turbo.step_frame().is_empty(), "third OFF frame");
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Press(PadPort::A, Button::A)]
        );
        up(&mut turbo, PadPort::A, Button::A, kb(Key::Q));
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Release(PadPort::A, Button::A)],
            "the last source leaving ends the autofire"
        );
        assert!(!turbo.any_active());
        assert!(turbo.step_frame().is_empty());
    }

    #[test]
    fn hold_second_source_joins_without_restarting_the_phase_until_all_release() {
        let mut turbo = hold_state();
        down(&mut turbo, PadPort::A, Button::A, kb(Key::Q));
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Press(PadPort::A, Button::A)],
            "first ON frame, phase advances"
        );
        // A gamepad source joins mid-phase: the phase must not restart.
        down(&mut turbo, PadPort::A, Button::A, pad(7));
        assert!(turbo.step_frame().is_empty(), "phase 1 is still ON");
        assert!(turbo.step_frame().is_empty(), "phase 2 is still ON");
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Release(PadPort::A, Button::A)],
            "phase 3 turns OFF on the original schedule"
        );
        up(&mut turbo, PadPort::A, Button::A, kb(Key::Q));
        assert!(
            turbo.any_active(),
            "the gamepad source alone keeps the Hold engaged"
        );
        assert!(turbo.step_frame().is_empty(), "second OFF frame");
        assert!(turbo.step_frame().is_empty(), "third OFF frame");
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Press(PadPort::A, Button::A)],
            "the next ON phase runs on the surviving source"
        );
        up(&mut turbo, PadPort::A, Button::A, pad(7));
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Release(PadPort::A, Button::A)],
            "the autofire ends only when the last source leaves"
        );
        assert!(!turbo.any_active());
    }

    #[test]
    fn hold_same_source_pressing_twice_counts_once() {
        let mut turbo = hold_state();
        down(&mut turbo, PadPort::A, Button::A, pad(7));
        down(&mut turbo, PadPort::A, Button::A, pad(7));
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Press(PadPort::A, Button::A)]
        );
        up(&mut turbo, PadPort::A, Button::A, pad(7));
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Release(PadPort::A, Button::A)],
            "one release ends the engagement: the source was counted once"
        );
        assert!(!turbo.any_active());
    }

    #[test]
    fn hold_a_fresh_engagement_after_full_release_starts_a_fresh_phase() {
        let mut turbo = hold_state();
        down(&mut turbo, PadPort::A, Button::A, kb(Key::Q));
        turbo.step_frame(); // phase 0 -> 1
        up(&mut turbo, PadPort::A, Button::A, kb(Key::Q));
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Release(PadPort::A, Button::A)],
            "the release resolves on the next frame (phase 1 -> 2)"
        );
        down(&mut turbo, PadPort::A, Button::A, kb(Key::Q));
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Press(PadPort::A, Button::A)],
            "fresh ON phase, not a continuation of the old one"
        );
        assert!(turbo.step_frame().is_empty(), "second ON frame");
        assert!(turbo.step_frame().is_empty(), "third ON frame");
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Release(PadPort::A, Button::A)],
            "OFF begins exactly three frames after the fresh engagement"
        );
    }

    #[test]
    fn normal_press_does_not_cancel_a_hold_it_ors_and_masks() {
        let mut turbo = hold_state();
        down(&mut turbo, PadPort::A, Button::B, kb(Key::Q));
        turbo.press(PadPort::A, Button::B);
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Press(PadPort::A, Button::B)],
            "first ON frame, masked by the normal hold"
        );
        assert!(turbo.step_frame().is_empty(), "second ON frame, masked");
        assert!(turbo.step_frame().is_empty(), "third ON frame, masked");
        assert!(
            turbo.step_frame().is_empty(),
            "into the OFF phase the normal hold keeps the button resolved"
        );
        turbo.release(PadPort::A, Button::B);
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Release(PadPort::A, Button::B)],
            "the normal release unmasks the OFF phase"
        );
        assert!(turbo.step_frame().is_empty(), "last OFF frame");
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Press(PadPort::A, Button::B)],
            "the Hold engagement survived the normal press"
        );
    }

    #[test]
    fn ports_are_independent_and_clear_port_leaves_the_other_alone() {
        let mut turbo = hold_state();
        down(&mut turbo, PadPort::A, Button::A, kb(Key::Q));
        down(&mut turbo, PadPort::A, Button::B, kb(Key::W));
        down(&mut turbo, PadPort::B, Button::A, pad(3));
        assert_eq!(turbo.step_frame().len(), 3);
        assert_eq!(
            turbo.clear_port(PadPort::A),
            vec![
                PadEdge::Release(PadPort::A, Button::A),
                PadEdge::Release(PadPort::A, Button::B),
            ],
            "clearing Port A releases its resolved Turbo buttons"
        );
        assert!(turbo.any_active(), "the other port's hold survives");
        assert!(turbo.step_frame().is_empty(), "Port B phase 1 is still ON");
        assert_eq!(
            turbo.clear_all(),
            vec![PadEdge::Release(PadPort::B, Button::A)]
        );
        assert!(!turbo.any_active());
        assert!(turbo.step_frame().is_empty());
    }

    #[test]
    fn suspend_preserves_latch_and_phase_and_resume_of_a_still_held_source_is_silent() {
        let mut turbo = TurboState::default();
        down(&mut turbo, PadPort::A, Button::A, kb(Key::Q));
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Press(PadPort::A, Button::A)],
            "phase 0 -> 1"
        );
        turbo.suspend();
        assert!(turbo.any_active(), "the latch survives the freeze");
        assert_eq!(
            turbo.status_suffix().as_deref(),
            Some(" | Turbo: P1 A"),
            "the suffix still reports the preserved latch"
        );
        assert!(
            turbo.step_frame().is_empty(),
            "a suspended port does not step or emit"
        );
        turbo.resume_all(&snapshot(&[(PadPort::A, Button::A, kb(Key::Q))]), None);
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Press(PadPort::A, Button::A)],
            "the resumed machine receives its press edge again"
        );
        assert!(turbo.step_frame().is_empty(), "phase 2 is still ON");
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Release(PadPort::A, Button::A)],
            "the phase continued where the freeze took it, not restarted"
        );
    }

    #[test]
    fn release_during_suspend_reconciles_on_resume_for_hold_and_latch_sources() {
        // Hold: the only source let go during the freeze, so the resume
        // snapshot excludes it and the engagement ends.
        let mut turbo = hold_state();
        down(&mut turbo, PadPort::A, Button::A, kb(Key::Q));
        turbo.step_frame(); // phase 0 -> 1
        turbo.suspend();
        up(&mut turbo, PadPort::A, Button::A, kb(Key::Q)); // ignored while suspended
        assert!(turbo.any_active(), "the set is preserved until resume");
        turbo.resume_all(&snapshot(&[]), None);
        assert!(!turbo.any_active(), "the snapshot reconciled the release");
        assert!(turbo.step_frame().is_empty());

        // Latch: the latch itself survives the release, but the source
        // leaves the set, so pressing it again after resume is fresh.
        let mut turbo = TurboState::default();
        down(&mut turbo, PadPort::A, Button::A, kb(Key::Q));
        turbo.step_frame();
        turbo.suspend();
        up(&mut turbo, PadPort::A, Button::A, kb(Key::Q));
        turbo.resume_all(&snapshot(&[]), None);
        assert_eq!(
            turbo.status_suffix().as_deref(),
            Some(" | Turbo: P1 A"),
            "the latch survived its trigger's release during the freeze"
        );
        down(&mut turbo, PadPort::A, Button::A, kb(Key::Q));
        assert_eq!(
            turbo.status_suffix(),
            None,
            "the re-press after resume is fresh and toggles the latch off"
        );
    }

    #[test]
    fn a_press_entirely_during_suspend_never_toggles_or_engages() {
        // Latch: pressed and released during the freeze — discarded.
        let mut turbo = TurboState::default();
        turbo.suspend();
        down(&mut turbo, PadPort::A, Button::A, kb(Key::Q));
        up(&mut turbo, PadPort::A, Button::A, kb(Key::Q));
        turbo.resume_all(&snapshot(&[]), None);
        assert_eq!(turbo.status_suffix(), None, "no latch was toggled");
        assert!(turbo.step_frame().is_empty());

        // Hold: pressed during the freeze and still held at resume —
        // the snapshot lists it, but it was never in the preserved set,
        // so it does not engage; only a release and fresh press do.
        let mut turbo = hold_state();
        turbo.suspend();
        down(&mut turbo, PadPort::A, Button::A, pad(7));
        turbo.resume_all(&snapshot(&[(PadPort::A, Button::A, pad(7))]), None);
        assert!(
            !turbo.any_active(),
            "a press that begins during the freeze never engages"
        );
        up(&mut turbo, PadPort::A, Button::A, pad(7));
        down(&mut turbo, PadPort::A, Button::A, pad(7));
        assert!(turbo.any_active(), "the fresh press after resume engages");
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Press(PadPort::A, Button::A)]
        );
    }

    #[test]
    fn suspend_port_preserves_only_that_port_and_resume_reconciles_it() {
        let mut turbo = TurboState::default();
        down(&mut turbo, PadPort::B, Button::B, kb(Key::Q));
        down(&mut turbo, PadPort::A, Button::A, kb(Key::W));
        assert_eq!(turbo.step_frame().len(), 2);
        turbo.suspend_port(PadPort::B);
        assert!(turbo.any_active(), "both latches survive the suspension");
        assert!(turbo.step_frame().is_empty(), "Port A phase 1 is still ON");
        assert!(turbo.step_frame().is_empty(), "Port A phase 2 is still ON");
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Release(PadPort::A, Button::A)],
            "Port A reaches its OFF phase on schedule"
        );
        // Port B's key was released while the Zapper owned the port.
        up(&mut turbo, PadPort::B, Button::B, kb(Key::Q)); // ignored
        turbo.resume_port(PadPort::B, &snapshot(&[]));
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Press(PadPort::B, Button::B)],
            "the preserved latch resumes firing for the Gamepad"
        );
        down(&mut turbo, PadPort::B, Button::B, kb(Key::Q));
        assert_eq!(
            turbo.status_suffix().as_deref(),
            Some(" | Turbo: P1 A"),
            "the fresh press toggled the Port B latch off; Port A's latch stands"
        );
    }

    #[test]
    fn clear_leaves_a_still_held_source_dead_until_a_fresh_press() {
        let mut turbo = hold_state();
        down(&mut turbo, PadPort::A, Button::A, kb(Key::Q));
        turbo.step_frame();
        assert_eq!(
            turbo.clear_all(),
            vec![PadEdge::Release(PadPort::A, Button::A)]
        );
        assert!(!turbo.any_active());
        // The source is still physically down; its later release is a
        // no-op, and only the release-then-press cycle engages again
        // (adapters report edges, never snapshots, outside a resume).
        up(&mut turbo, PadPort::A, Button::A, kb(Key::Q));
        assert!(turbo.step_frame().is_empty());
        down(&mut turbo, PadPort::A, Button::A, kb(Key::Q));
        assert!(turbo.any_active());
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Press(PadPort::A, Button::A)]
        );
    }

    #[test]
    fn set_mode_clears_the_port_and_the_new_mode_governs_the_next_press() {
        let mut turbo = TurboState::default();
        down(&mut turbo, PadPort::A, Button::A, kb(Key::Q));
        turbo.step_frame();
        assert_eq!(
            turbo.set_mode(PadPort::A, TurboMode::Hold),
            vec![PadEdge::Release(PadPort::A, Button::A)],
            "the mode switch cleared the latch and released the button"
        );
        assert_eq!(turbo.status_suffix(), None);
        up(&mut turbo, PadPort::A, Button::A, kb(Key::Q));
        down(&mut turbo, PadPort::A, Button::A, kb(Key::Q));
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Press(PadPort::A, Button::A)],
            "the fresh press engages a Hold"
        );
        up(&mut turbo, PadPort::A, Button::A, kb(Key::Q));
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Release(PadPort::A, Button::A)],
            "and its release ends it, where a latch would have stayed"
        );
    }

    #[test]
    fn status_suffix_lists_latches_port_then_button_and_never_hold_ports() {
        let mut turbo = TurboState::new([TurboMode::Latch, TurboMode::Hold]);
        down(&mut turbo, PadPort::B, Button::B, kb(Key::Q));
        down(&mut turbo, PadPort::A, Button::B, kb(Key::W));
        down(&mut turbo, PadPort::A, Button::A, kb(Key::E));
        assert_eq!(
            turbo.status_suffix().as_deref(),
            Some(" | Turbo: P1 A, P1 B"),
            "Hold-mode Port B never appears, Latch ports list in port then A/B order"
        );
        let mut turbo = TurboState::default();
        down(&mut turbo, PadPort::B, Button::B, kb(Key::Q));
        down(&mut turbo, PadPort::A, Button::A, kb(Key::W));
        assert_eq!(
            turbo.status_suffix().as_deref(),
            Some(" | Turbo: P1 A, P2 B")
        );
    }

    #[test]
    fn clear_all_releases_resolved_buttons_and_keeps_normal_holds() {
        let mut turbo = TurboState::default();
        turbo.press(PadPort::A, Button::A);
        down(&mut turbo, PadPort::B, Button::B, kb(Key::Q));
        assert_eq!(turbo.step_frame().len(), 2);
        assert_eq!(
            turbo.clear_all(),
            vec![PadEdge::Release(PadPort::B, Button::B)],
            "only the Turbo-resolved button releases; the normal hold stands"
        );
        assert!(turbo.step_frame().is_empty());
        turbo.release(PadPort::A, Button::A);
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Release(PadPort::A, Button::A)],
            "the normal release resolves after the clear"
        );
    }
}
