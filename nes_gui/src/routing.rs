//! Keyboard routing: which key events reach the controller and which keys the
//! controller currently holds.
//!
//! A press carrying any modifier (Ctrl, Alt, Shift or Mac Cmd) is reserved for
//! hotkeys and never starts a controller hold. A release reaches the
//! controller only for a key whose press did, so a modified press can neither
//! strand a button nor clear one it did not press.

use eframe::egui::{Event, Key};
use nes_core::nes::controller::Button;

use crate::hotkeys::HotkeyModifiers;
use crate::input::{InputConfig, PadEdge, PadPort, SpeedEdge, SpeedKind};
use crate::turbo::{TurboHeldSnapshot, TurboSourceEdge, TurboSourceId};

/// This pass's keyboard controller edges and raw Turbo source edges. The
/// router is transport only: a Turbo binding going down reports a pressed
/// edge tagged with the physical key, going up a released one, in both
/// Turbo Modes alike — classification (Latch toggle vs Hold engagement)
/// belongs to the Turbo module, so keyboard and gamepad sources are the
/// same kind of edge there.
#[derive(Debug, Default, PartialEq, Eq)]
pub(crate) struct KeyInput {
    pub(crate) edges: Vec<PadEdge>,
    pub(crate) turbo: Vec<TurboSourceEdge>,
    pub(crate) speed: Vec<SpeedEdge>,
}

/// One keyboard Turbo key currently down: the key bound to `button` (a
/// Turbo A/B button) on `port`. One entry per source, so a release
/// reports exactly the source its press reported. Tracking is raw
/// transport state only — whether the source counts, latches or engages
/// is the Turbo module's decision.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct HeldTurboKey {
    key: Key,
    port: PadPort,
    button: Button,
}

impl HeldTurboKey {
    fn pressed_edge(self) -> TurboSourceEdge {
        TurboSourceEdge::pressed(self.port, self.button, TurboSourceId::Keyboard(self.key))
    }

    fn released_edge(self) -> TurboSourceEdge {
        TurboSourceEdge::released(self.port, self.button, TurboSourceId::Keyboard(self.key))
    }

    fn insert_into(self, snapshot: &mut TurboHeldSnapshot) {
        snapshot.insert(self.port, self.button, TurboSourceId::Keyboard(self.key));
    }
}

/// One keyboard Playback Speed engagement (Player 1 only). Unlike Hold
/// Turbo, a speed engagement is never preserved across a freeze: suspend
/// disengages it and forgets it, so a still-held key stays dead until
/// released and pressed again.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct HeldSpeedKey {
    key: Key,
    kind: SpeedKind,
}

impl HeldSpeedKey {
    fn disengage(self) -> SpeedEdge {
        SpeedEdge::Disengage(self.kind)
    }
}

/// Keys whose press reached the controller. Tracking them is what makes a
/// release safe: a modified press never enters the set, so its release is
/// dropped, while a modified release of a key held unmodified still leaves.
#[derive(Debug, Default)]
pub(crate) struct HeldKeys {
    held: std::collections::BTreeSet<Key>,
    /// Turbo keys down from real presses, in both Turbo Modes: the raw
    /// down state a resume snapshot is taken from.
    turbo_held: Vec<HeldTurboKey>,
    /// Playback Speed engagements from real presses. Not suspended: a
    /// freeze forgets them (see [`HeldSpeedKey`]).
    speed_held: Vec<HeldSpeedKey>,
    /// Keys released when a modal Rewind session began. They stay down
    /// physically until the player lets go, so exit re-presses the ones still
    /// down instead of waiting for a press that will never arrive.
    suspended: std::collections::BTreeSet<Key>,
    /// Turbo keys suspended for a preserving freeze, mirroring
    /// [`Self::suspended`]: the Turbo module keeps their source set, so a
    /// still-down key resumes silently and a let-go key is reconciled out
    /// of the set by the resume snapshot.
    suspended_turbo: Vec<HeldTurboKey>,
}

/// Remove and return every entry belonging to `key`. The shared drain
/// behind the Turbo and Playback Speed takes: one entry per source, so
/// a release (or a clear) undoes exactly what its press engaged.
fn take_for_key<T>(entries: &mut Vec<T>, key: Key, entry_key: impl Fn(&T) -> Key) -> Vec<T> {
    let mut taken = Vec::new();
    let mut index = 0;
    while index < entries.len() {
        if entry_key(&entries[index]) == key {
            taken.push(entries.remove(index));
        } else {
            index += 1;
        }
    }
    taken
}

impl HeldKeys {
    /// Route one pass of key events to controller edges and Turbo edges.
    ///
    /// `suppressed` (a config window is open) yields nothing and leaves the
    /// held set untouched, so closing the window can still release it.
    pub(crate) fn route(
        &mut self,
        events: &[Event],
        input: &InputConfig,
        suppressed: bool,
    ) -> KeyInput {
        if suppressed {
            return KeyInput::default();
        }
        let mut routed = KeyInput::default();
        for event in events {
            let Event::Key {
                key,
                pressed,
                repeat,
                modifiers,
                ..
            } = event
            else {
                continue;
            };
            if *pressed {
                if *repeat {
                    continue;
                }
                // Any modifier reserves the key for hotkeys: it never starts
                // a controller hold, so its release has nothing to end.
                if HotkeyModifiers::from_egui(*modifiers).is_modified() {
                    continue;
                }
                let edges = input.keyboard_edges(*key, true, false);
                if !edges.is_empty() {
                    self.held.insert(*key);
                }
                routed.edges.extend(edges);
                for port in PadPort::ALL {
                    let Some(button) = input.turbo_keyboard_button(port, *key) else {
                        continue;
                    };
                    let entry = HeldTurboKey {
                        key: *key,
                        port,
                        button,
                    };
                    if !self.turbo_held.contains(&entry) && !self.suspended_turbo.contains(&entry) {
                        self.turbo_held.push(entry);
                        routed.turbo.push(entry.pressed_edge());
                    }
                }
                if let Some(kind) = input.speed_keyboard_kind(*key) {
                    let entry = HeldSpeedKey { key: *key, kind };
                    if !self.speed_held.contains(&entry) {
                        self.speed_held.push(entry);
                        routed.speed.push(SpeedEdge::Engage(kind));
                    }
                }
            } else {
                // Modifiers at release time do not matter: a hold began
                // unmodified, so its release ends it. A modified press never
                // entered either set, so its release ends nothing.
                if self.held.remove(key) {
                    routed
                        .edges
                        .extend(input.keyboard_edges(*key, false, false));
                }
                for entry in self.take_turbo_for_key(*key) {
                    routed.turbo.push(entry.released_edge());
                }
                for entry in self.take_speed_for_key(*key) {
                    routed.speed.push(entry.disengage());
                }
            }
        }
        routed
    }

    /// Whether any key is currently held by the controller, including a
    /// Turbo key that presses no NES button directly.
    pub(crate) fn any_held(&self) -> bool {
        !self.held.is_empty() || !self.turbo_held.is_empty() || !self.speed_held.is_empty()
    }

    /// Forget every keyboard Playback Speed engagement, returning the
    /// disengages owed to the resolver. Used at a halt, where the
    /// resolver clears but no later event may be trusted to deliver the
    /// releases: the key stays dead until released and pressed again.
    pub(crate) fn forget_speed(&mut self) -> Vec<SpeedEdge> {
        std::mem::take(&mut self.speed_held)
            .into_iter()
            .map(HeldSpeedKey::disengage)
            .collect()
    }

    /// Remove and return every Playback Speed engagement for `key`.
    fn take_speed_for_key(&mut self, key: Key) -> Vec<HeldSpeedKey> {
        take_for_key(&mut self.speed_held, key, |entry| entry.key)
    }

    /// Remove and return every Turbo key entry for `key`, from the active
    /// set and from a suspended one alike.
    fn take_turbo_for_key(&mut self, key: Key) -> Vec<HeldTurboKey> {
        let mut taken = take_for_key(&mut self.turbo_held, key, |entry| entry.key);
        taken.extend(take_for_key(&mut self.suspended_turbo, key, |entry| {
            entry.key
        }));
        taken
    }

    /// Release every held key for a modal pause (Rewind Mode) and remember
    /// them: their physical releases may never be routed while the mode owns
    /// input. Turbo keys are preserved, not released: the Turbo module
    /// keeps their source set and phase across the pause (like a
    /// still-held gamepad trigger), and [`Self::resume`] sorts out which
    /// are still down via the snapshot it returns.
    pub(crate) fn suspend(&mut self, input: &InputConfig) -> KeyInput {
        self.suspended = std::mem::take(&mut self.held);
        self.suspended_turbo = std::mem::take(&mut self.turbo_held);
        // Playback Speed is never preserved across a freeze: disengage and
        // forget, so [`Self::resume`] cannot re-engage a still-held key.
        let speed = std::mem::take(&mut self.speed_held)
            .into_iter()
            .map(HeldSpeedKey::disengage)
            .collect();
        KeyInput {
            edges: self
                .suspended
                .iter()
                .flat_map(|key| input.keyboard_edges(*key, false, false))
                .collect(),
            turbo: Vec::new(),
            speed,
        }
    }

    /// Re-press every suspended key that is still physically down, forgetting
    /// the rest. Called when the modal pause ends, so a key held across it
    /// works again without a new press. Still-down suspended Turbo keys
    /// return silently (the Turbo module never dropped their source, so a
    /// fresh press would double-count it) and are reported in the returned
    /// snapshot; let-go keys are absent from it, which is how the module
    /// reconciles them out.
    pub(crate) fn resume(
        &mut self,
        input: &InputConfig,
        is_down: impl Fn(Key) -> bool,
    ) -> (KeyInput, TurboHeldSnapshot) {
        let suspended = std::mem::take(&mut self.suspended);
        let suspended_turbo = std::mem::take(&mut self.suspended_turbo);
        let mut resumed = KeyInput::default();
        let mut snapshot = TurboHeldSnapshot::default();
        for key in suspended.into_iter().filter(|key| is_down(*key)) {
            self.held.insert(key);
            resumed.edges.extend(input.keyboard_edges(key, true, false));
        }
        for entry in suspended_turbo {
            if is_down(entry.key) {
                self.turbo_held.push(entry);
                entry.insert_into(&mut snapshot);
            }
            // A let-go key simply leaves the snapshot: the Turbo module
            // reconciles its preserved source set against it.
        }
        (resumed, snapshot)
    }

    /// Snapshot the Turbo keys physically still down right now (active
    /// and suspended alike), for a Turbo resume that happens without a
    /// keyboard resume: the Turbo module intersects it with the source
    /// set it preserved, so a key pressed during the suspension is
    /// listed here but never joins the set.
    pub(crate) fn turbo_snapshot(&self, is_down: impl Fn(Key) -> bool) -> TurboHeldSnapshot {
        let mut snapshot = TurboHeldSnapshot::default();
        for entry in self
            .turbo_held
            .iter()
            .chain(self.suspended_turbo.iter())
            .filter(|entry| is_down(entry.key))
        {
            entry.insert_into(&mut snapshot);
        }
        snapshot
    }

    /// Forget every Turbo key entry for one port (its mode just changed
    /// and the Turbo module cleared the port), so a still-held key
    /// reports nothing until it is released and pressed again.
    pub(crate) fn forget_turbo_port(&mut self, port: PadPort) {
        self.turbo_held.retain(|entry| entry.port != port);
        self.suspended_turbo.retain(|entry| entry.port != port);
    }

    /// Suspend one port's Turbo keys for a device switch (the Zapper
    /// owning Port 2): they move to the suspended set, where the Turbo
    /// module keeps their source set and [`Self::route`] will not
    /// re-report them as fresh presses, until
    /// [`Self::resume_port_turbo`] reconciles them. Other ports keep
    /// flowing.
    pub(crate) fn suspend_port_turbo(&mut self, port: PadPort) {
        let mut index = 0;
        while index < self.turbo_held.len() {
            if self.turbo_held[index].port == port {
                let entry = self.turbo_held.remove(index);
                if !self.suspended_turbo.contains(&entry) {
                    self.suspended_turbo.push(entry);
                }
            } else {
                index += 1;
            }
        }
    }

    /// Reconcile one port's suspended Turbo keys (see
    /// [`Self::suspend_port_turbo`]) against the physical keys: still-down
    /// keys resume silently into the held set (the Turbo module never
    /// dropped their source) and are returned in the snapshot; let-go
    /// keys are dropped and absent from it.
    pub(crate) fn resume_port_turbo(
        &mut self,
        port: PadPort,
        is_down: impl Fn(Key) -> bool,
    ) -> TurboHeldSnapshot {
        let mut index = 0;
        while index < self.suspended_turbo.len() {
            let entry = self.suspended_turbo[index];
            if entry.port != port {
                index += 1;
            } else if is_down(entry.key) {
                self.suspended_turbo.remove(index);
                self.turbo_held.push(entry);
            } else {
                // Let go during the suspension: absent from the
                // snapshot, so the Turbo module reconciles it out.
                self.suspended_turbo.remove(index);
            }
        }
        // The snapshot covers every still-down Turbo key for the port,
        // including any pressed while the port was suspended (the
        // module intersects it with its preserved set, so those never
        // join) and any still held in the active set.
        let mut snapshot = TurboHeldSnapshot::default();
        for entry in self
            .turbo_held
            .iter()
            .filter(|entry| entry.port == port && is_down(entry.key))
        {
            entry.insert_into(&mut snapshot);
        }
        snapshot
    }

    /// Every release still owed to the controller, clearing the held sets.
    /// Used when the config window opens or focus is lost, where the real
    /// release may never arrive. A key still physically held across such a
    /// pause engages nothing on close: only a fresh press, after its
    /// release, engages again.
    pub(crate) fn release_all(&mut self, input: &InputConfig) -> KeyInput {
        // A suspended hold is forgotten too: the pause that calls this (a
        // config window) swallows the releases that would end it.
        self.suspended.clear();
        let suspended_turbo = std::mem::take(&mut self.suspended_turbo);
        let keys = std::mem::take(&mut self.held);
        let turbo_held = std::mem::take(&mut self.turbo_held);
        let speed_held = std::mem::take(&mut self.speed_held);
        // Turbo keys are simply forgotten: the caller clears the Turbo
        // module itself, and a still-held key must not re-report until
        // it is released and pressed again.
        let _ = (suspended_turbo, turbo_held);
        KeyInput {
            edges: keys
                .into_iter()
                .flat_map(|key| input.keyboard_edges(key, false, false))
                .collect(),
            turbo: Vec::new(),
            speed: speed_held
                .into_iter()
                .map(HeldSpeedKey::disengage)
                .collect(),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::input::TurboMode;
    use eframe::egui::Modifiers;

    fn key_event(key: Key, pressed: bool, repeat: bool, modifiers: Modifiers) -> Event {
        Event::Key {
            key,
            physical_key: None,
            pressed,
            repeat,
            modifiers,
        }
    }

    fn plain(key: Key, pressed: bool) -> Event {
        key_event(key, pressed, false, Modifiers::NONE)
    }

    fn ctrl(key: Key, pressed: bool) -> Event {
        key_event(key, pressed, false, Modifiers::CTRL)
    }

    #[test]
    fn an_unmodified_press_holds_until_its_release() {
        let input = InputConfig::default();
        let mut held = HeldKeys::default();

        let press = held.route(&[plain(Key::Z, true)], &input, false);
        assert_eq!(press.edges, vec![PadEdge::Press(PadPort::A, Button::A)]);

        let release = held.route(&[plain(Key::Z, false)], &input, false);
        assert_eq!(release.edges, vec![PadEdge::Release(PadPort::A, Button::A)]);
    }

    #[test]
    fn a_modified_press_never_reaches_the_controller() {
        let input = InputConfig::default();
        let mut held = HeldKeys::default();

        assert!(
            held.route(&[ctrl(Key::Z, true)], &input, false)
                .edges
                .is_empty()
        );
        assert!(
            held.route(&[ctrl(Key::Z, false)], &input, false)
                .edges
                .is_empty(),
            "the release after a modified press has no hold to end"
        );
    }

    #[test]
    fn shift_counts_as_a_modifier() {
        let input = InputConfig::default();
        let mut held = HeldKeys::default();
        let shift_z = key_event(Key::Z, true, false, Modifiers::SHIFT);

        assert!(held.route(&[shift_z], &input, false).edges.is_empty());
    }

    #[test]
    fn a_modified_release_still_ends_an_unmodified_hold() {
        let input = InputConfig::default();
        let mut held = HeldKeys::default();
        held.route(&[plain(Key::Z, true)], &input, false);

        let release = held.route(&[ctrl(Key::Z, false)], &input, false);

        assert_eq!(
            release.edges,
            vec![PadEdge::Release(PadPort::A, Button::A)],
            "the hold began unmodified; the modifiers at release time do not matter"
        );
    }

    #[test]
    fn a_modified_press_while_held_does_not_disturb_the_hold() {
        let input = InputConfig::default();
        let mut held = HeldKeys::default();
        held.route(&[plain(Key::Z, true)], &input, false);

        assert!(
            held.route(&[ctrl(Key::Z, true)], &input, false)
                .edges
                .is_empty()
        );
        assert_eq!(
            held.route(&[plain(Key::Z, false)], &input, false).edges,
            vec![PadEdge::Release(PadPort::A, Button::A)]
        );
    }

    #[test]
    fn repeats_neither_press_again_nor_change_the_hold() {
        let input = InputConfig::default();
        let mut held = HeldKeys::default();
        held.route(&[plain(Key::Z, true)], &input, false);

        let repeat = held.route(
            &[key_event(Key::Z, true, true, Modifiers::NONE)],
            &input,
            false,
        );
        assert!(repeat.edges.is_empty());

        assert_eq!(
            held.route(&[plain(Key::Z, false)], &input, false).edges,
            vec![PadEdge::Release(PadPort::A, Button::A)],
            "exactly one release for the one real press"
        );
    }

    #[test]
    fn a_release_without_a_press_is_dropped() {
        let input = InputConfig::default();
        let mut held = HeldKeys::default();

        assert!(
            held.route(&[plain(Key::Z, false)], &input, false)
                .edges
                .is_empty()
        );
    }

    #[test]
    fn a_key_with_no_controller_binding_starts_no_hold() {
        let input = InputConfig::default();
        let mut held = HeldKeys::default();

        assert!(
            held.route(&[plain(Key::S, true)], &input, false)
                .edges
                .is_empty()
        );
        assert!(
            held.route(&[plain(Key::S, false)], &input, false)
                .edges
                .is_empty()
        );
    }

    #[test]
    fn a_modified_press_does_not_toggle_turbo_but_an_unmodified_one_does() {
        let mut input = InputConfig::default();
        input.set_turbo_keyboard(PadPort::A, Button::A, Some(Key::T));
        let mut held = HeldKeys::default();

        assert!(
            held.route(&[ctrl(Key::T, true)], &input, false)
                .turbo
                .is_empty()
        );
        assert_eq!(
            held.route(&[plain(Key::T, true)], &input, false).turbo,
            vec![TurboSourceEdge::pressed(
                PadPort::A,
                Button::A,
                TurboSourceId::Keyboard(Key::T)
            )],
            "the raw press edge reaches the Turbo module (the mode decides Latch vs Hold there)"
        );
        assert_eq!(
            held.route(&[plain(Key::T, false)], &input, false).turbo,
            vec![TurboSourceEdge::released(
                PadPort::A,
                Button::A,
                TurboSourceId::Keyboard(Key::T)
            )],
            "the raw release edge is reported in Latch mode too; the module keeps the latch"
        );
        assert_eq!(
            held.route(&[plain(Key::T, true)], &input, false).turbo,
            vec![TurboSourceEdge::pressed(
                PadPort::A,
                Button::A,
                TurboSourceId::Keyboard(Key::T)
            )],
            "the next fresh press is a fresh toggle"
        );
    }

    #[test]
    fn suppression_yields_nothing_and_keeps_the_hold() {
        let input = InputConfig::default();
        let mut held = HeldKeys::default();
        held.route(&[plain(Key::Z, true)], &input, false);

        let suppressed = held.route(&[plain(Key::Z, false)], &input, true);
        assert!(suppressed.edges.is_empty());

        assert_eq!(
            held.route(&[plain(Key::Z, false)], &input, false).edges,
            vec![PadEdge::Release(PadPort::A, Button::A)],
            "the release was not consumed while suppressed"
        );
    }

    #[test]
    fn a_key_held_across_a_suspend_is_released_and_then_re_pressed() {
        let input = InputConfig::default();
        let mut held = HeldKeys::default();
        held.route(&[plain(Key::Z, true)], &input, false);

        assert_eq!(
            held.suspend(&input).edges,
            vec![PadEdge::Release(PadPort::A, Button::A)]
        );
        assert!(!held.any_held(), "the modal pause keeps no hold");

        assert_eq!(
            held.resume(&input, |key| key == Key::Z).0.edges,
            vec![PadEdge::Press(PadPort::A, Button::A)],
            "a still-down key works again without a new press"
        );
        assert_eq!(
            held.route(&[plain(Key::Z, false)], &input, false).edges,
            vec![PadEdge::Release(PadPort::A, Button::A)],
            "and its real release still ends the hold"
        );
    }

    #[test]
    fn resume_forgets_a_suspended_key_that_was_let_go() {
        let input = InputConfig::default();
        let mut held = HeldKeys::default();
        held.route(&[plain(Key::Z, true)], &input, false);
        held.suspend(&input);

        assert!(held.resume(&input, |_| false).0.edges.is_empty());
        assert!(
            held.route(&[plain(Key::Z, false)], &input, false)
                .edges
                .is_empty(),
            "no press was restored, so no release is owed"
        );
    }

    #[test]
    fn release_all_drops_suspended_holds_too() {
        let input = InputConfig::default();
        let mut held = HeldKeys::default();
        held.route(&[plain(Key::Z, true)], &input, false);
        held.suspend(&input);

        assert!(
            held.release_all(&input).edges.is_empty(),
            "already released"
        );
        assert!(
            held.resume(&input, |_| true).0.edges.is_empty(),
            "a suspended hold does not survive the config pause"
        );
    }

    #[test]
    fn a_key_first_pressed_while_frozen_is_not_in_the_suspended_set() {
        let input = InputConfig::default();
        let mut held = HeldKeys::default();
        held.route(&[plain(Key::Z, true)], &input, false);
        held.suspend(&input);

        // The frozen pass discards this press (suppressed routing); it
        // never enters the suspended set a resume re-presses from.
        assert!(
            held.route(&[plain(Key::X, true)], &input, true)
                .edges
                .is_empty()
        );

        let resumed = held.resume(&input, |key| key == Key::Z || key == Key::X);
        assert_eq!(
            resumed.0.edges,
            vec![PadEdge::Press(PadPort::A, Button::A)],
            "only the pre-freeze hold re-presses; the during-freeze press stays dead"
        );
        assert!(
            held.route(&[plain(Key::X, false)], &input, false)
                .edges
                .is_empty(),
            "no release is owed for a press that never engaged"
        );
    }

    #[test]
    fn release_all_returns_every_owed_release_and_clears_the_set() {
        let input = InputConfig::default();
        let mut held = HeldKeys::default();
        held.route(&[plain(Key::Z, true), plain(Key::X, true)], &input, false);

        let mut releases = held.release_all(&input).edges;
        releases.sort_by_key(|edge| format!("{edge:?}"));

        assert_eq!(
            releases,
            vec![
                PadEdge::Release(PadPort::A, Button::A),
                PadEdge::Release(PadPort::A, Button::B),
            ]
        );
        assert!(
            held.release_all(&input).edges.is_empty(),
            "clearing is one-shot"
        );
    }

    fn hold_input() -> InputConfig {
        let mut input = InputConfig::default();
        input.set_turbo_mode(PadPort::A, TurboMode::Hold);
        input.set_turbo_keyboard(PadPort::A, Button::A, Some(Key::T));
        input
    }

    #[test]
    fn a_hold_keyboard_turbo_engages_on_press_and_disengages_on_release() {
        let input = hold_input();
        let mut held = HeldKeys::default();

        let press = held.route(&[plain(Key::T, true)], &input, false);
        assert_eq!(
            press.turbo,
            vec![TurboSourceEdge::pressed(
                PadPort::A,
                Button::A,
                TurboSourceId::Keyboard(Key::T)
            )],
            "holding the turbo key engages with no normal press needed"
        );
        assert!(
            press.edges.is_empty(),
            "a turbo-only key presses no NES button directly"
        );
        assert!(held.any_held(), "the engaged hold counts as held");

        let release = held.route(&[plain(Key::T, false)], &input, false);
        assert_eq!(
            release.turbo,
            vec![TurboSourceEdge::released(
                PadPort::A,
                Button::A,
                TurboSourceId::Keyboard(Key::T)
            )],
            "releasing the key exits turbo"
        );
        assert!(!held.any_held());
    }

    #[test]
    fn repeats_do_not_re_engage_a_keyboard_hold() {
        let input = hold_input();
        let mut held = HeldKeys::default();
        held.route(&[plain(Key::T, true)], &input, false);

        let repeat = held.route(
            &[key_event(Key::T, true, true, Modifiers::NONE)],
            &input,
            false,
        );
        assert!(
            repeat.turbo.is_empty(),
            "OS repeats do not restart the phase"
        );
        assert!(
            held.route(&[plain(Key::T, true)], &input, false)
                .turbo
                .is_empty(),
            "a duplicate press while already held does not double-engage"
        );
        assert_eq!(
            held.route(&[plain(Key::T, false)], &input, false).turbo,
            vec![TurboSourceEdge::released(
                PadPort::A,
                Button::A,
                TurboSourceId::Keyboard(Key::T)
            )],
            "one release ends the one engagement"
        );
    }

    #[test]
    fn a_modified_press_never_engages_a_hold_and_its_release_never_disengages() {
        let input = hold_input();
        let mut held = HeldKeys::default();

        assert!(
            held.route(&[ctrl(Key::T, true)], &input, false)
                .turbo
                .is_empty()
        );
        assert!(
            held.route(&[plain(Key::T, false)], &input, false)
                .turbo
                .is_empty(),
            "the release after a modified press has no hold to end"
        );

        held.route(&[plain(Key::T, true)], &input, false);
        assert_eq!(
            held.route(&[ctrl(Key::T, false)], &input, false).turbo,
            vec![TurboSourceEdge::released(
                PadPort::A,
                Button::A,
                TurboSourceId::Keyboard(Key::T)
            )],
            "a modified release still ends an unmodified hold"
        );
    }

    #[test]
    fn keyboard_turbo_edges_are_raw_in_both_modes() {
        let mut input = InputConfig::default();
        input.set_turbo_mode(PadPort::A, TurboMode::Hold);
        input.set_turbo_keyboard(PadPort::A, Button::A, Some(Key::T));
        input.set_turbo_keyboard(PadPort::B, Button::B, Some(Key::Y));
        let mut held = HeldKeys::default();

        assert_eq!(
            held.route(&[plain(Key::T, true)], &input, false).turbo,
            vec![TurboSourceEdge::pressed(
                PadPort::A,
                Button::A,
                TurboSourceId::Keyboard(Key::T)
            )],
            "port 1's raw press reaches the module"
        );
        assert_eq!(
            held.route(&[plain(Key::Y, true)], &input, false).turbo,
            vec![TurboSourceEdge::pressed(
                PadPort::B,
                Button::B,
                TurboSourceId::Keyboard(Key::Y)
            )],
            "port 2 (Latch) reports the same raw press shape"
        );
        assert_eq!(
            held.route(&[plain(Key::T, false)], &input, false).turbo,
            vec![TurboSourceEdge::released(
                PadPort::A,
                Button::A,
                TurboSourceId::Keyboard(Key::T)
            )]
        );
        assert_eq!(
            held.route(&[plain(Key::Y, false)], &input, false).turbo,
            vec![TurboSourceEdge::released(
                PadPort::B,
                Button::B,
                TurboSourceId::Keyboard(Key::Y)
            )],
            "port 2's raw release is reported too"
        );
    }

    #[test]
    fn release_all_disengages_a_keyboard_hold_and_forgets_the_key() {
        let input = hold_input();
        let mut held = HeldKeys::default();
        held.route(&[plain(Key::T, true)], &input, false);

        let released = held.release_all(&input);
        assert!(
            released.turbo.is_empty(),
            "the adapter forgets the source; the Turbo module's clear_all ends the engagement"
        );
        assert!(released.edges.is_empty());
        assert!(!held.any_held());

        assert!(
            held.route(&[plain(Key::T, false)], &input, false)
                .turbo
                .is_empty(),
            "a release after the clear has nothing to end"
        );
        assert_eq!(
            held.route(&[plain(Key::T, true)], &input, false).turbo,
            vec![TurboSourceEdge::pressed(
                PadPort::A,
                Button::A,
                TurboSourceId::Keyboard(Key::T)
            )],
            "only a fresh press engages again"
        );
    }

    #[test]
    fn a_press_during_suppression_does_not_engage_until_repressed() {
        let input = hold_input();
        let mut held = HeldKeys::default();

        assert!(
            held.route(&[plain(Key::T, true)], &input, true)
                .turbo
                .is_empty(),
            "a key pressed while suppressed (config pause) engages nothing"
        );
        assert!(
            held.route(&[plain(Key::T, false)], &input, false)
                .turbo
                .is_empty(),
            "still held across the pause does not engage on close; its release is a no-op"
        );
        assert_eq!(
            held.route(&[plain(Key::T, true)], &input, false).turbo,
            vec![TurboSourceEdge::pressed(
                PadPort::A,
                Button::A,
                TurboSourceId::Keyboard(Key::T)
            )],
            "released and re-pressed after the pause engages"
        );
    }

    #[test]
    fn suspend_and_resume_preserve_a_still_held_keyboard_hold() {
        let input = hold_input();
        let mut held = HeldKeys::default();
        held.route(&[plain(Key::T, true)], &input, false);

        let suspended = held.suspend(&input);
        assert!(
            suspended.turbo.is_empty() && suspended.edges.is_empty(),
            "suspend preserves the hold (no disengage, no normal release for a turbo-only key)"
        );
        assert!(!held.any_held(), "the modal pause keeps no active hold");

        let (resumed, snapshot) = held.resume(&input, |key| key == Key::T);
        assert!(
            resumed.turbo.is_empty() && resumed.edges.is_empty(),
            "a still-down key resumes with no edges: the Turbo module kept its set"
        );
        assert!(
            snapshot.contains(PadPort::A, Button::A, TurboSourceId::Keyboard(Key::T)),
            "and the resume snapshot reports the key still physically down"
        );
        assert!(held.any_held());

        assert_eq!(
            held.route(&[plain(Key::T, false)], &input, false).turbo,
            vec![TurboSourceEdge::released(
                PadPort::A,
                Button::A,
                TurboSourceId::Keyboard(Key::T)
            )],
            "its later real release disengages exactly once"
        );
    }

    #[test]
    fn suspending_one_port_turbo_preserves_its_keyboard_hold_until_resume() {
        // The Zapper suspends Port B's Hold engagements like a freeze:
        // a still-down key resumes silently (the resolver kept its
        // count), a let-go key disengages on resume, and Port A's
        // engagements are never touched.
        let mut input = InputConfig::default();
        input.set_turbo_mode(PadPort::A, TurboMode::Hold);
        input.set_turbo_keyboard(PadPort::A, Button::A, Some(Key::T));
        input.set_turbo_mode(PadPort::B, TurboMode::Hold);
        input.set_turbo_keyboard(PadPort::B, Button::B, Some(Key::Y));
        let mut held = HeldKeys::default();
        held.route(&[plain(Key::T, true), plain(Key::Y, true)], &input, false);

        held.suspend_port_turbo(PadPort::B);

        // Pressing the suspended key again while suspended re-engages
        // nothing (its engagement is already preserved).
        let again = held.route(&[plain(Key::Y, true)], &input, false);
        assert!(again.turbo.is_empty(), "no duplicate engagement");
        // Resuming with the key still down is silent; Port A releases
        // through its normal route the whole time.
        let snapshot = held.resume_port_turbo(PadPort::B, |key| key == Key::Y);
        assert!(
            snapshot.contains(PadPort::B, Button::B, TurboSourceId::Keyboard(Key::Y)),
            "still down is reported in the resume snapshot, silently"
        );
        assert_eq!(
            held.route(&[plain(Key::Y, false)], &input, false).turbo,
            vec![TurboSourceEdge::released(
                PadPort::B,
                Button::B,
                TurboSourceId::Keyboard(Key::Y)
            )],
            "its later real release disengages exactly once"
        );
        assert_eq!(
            held.route(&[plain(Key::T, false)], &input, false).turbo,
            vec![TurboSourceEdge::released(
                PadPort::A,
                Button::A,
                TurboSourceId::Keyboard(Key::T)
            )],
            "Port A was never suspended"
        );

        // Let go while suspended: resume owes the Disengage.
        let mut held = HeldKeys::default();
        held.route(&[plain(Key::Y, true)], &input, false);
        held.suspend_port_turbo(PadPort::B);
        let snapshot = held.resume_port_turbo(PadPort::B, |_| false);
        assert!(
            !snapshot.contains(PadPort::B, Button::B, TurboSourceId::Keyboard(Key::Y)),
            "a key let go during the suspension is absent from the resume snapshot"
        );
        assert!(
            held.route(&[plain(Key::Y, false)], &input, false)
                .turbo
                .is_empty(),
            "and no release edge is owed for it"
        );
    }

    #[test]
    fn resume_disengages_a_keyboard_hold_no_longer_down() {
        let input = hold_input();
        let mut held = HeldKeys::default();
        held.route(&[plain(Key::T, true)], &input, false);
        held.suspend(&input);

        let (resumed, snapshot) = held.resume(&input, |_| false);
        assert!(
            resumed.turbo.is_empty(),
            "resume reports no Turbo edges; the snapshot carries the reconciliation"
        );
        assert!(
            !snapshot.contains(PadPort::A, Button::A, TurboSourceId::Keyboard(Key::T)),
            "a key let go during the freeze is absent from the resume snapshot"
        );
        assert!(
            held.route(&[plain(Key::T, false)], &input, false)
                .turbo
                .is_empty(),
            "no second disengage is owed"
        );
    }

    #[test]
    fn release_all_disengages_a_suspended_keyboard_hold() {
        let input = hold_input();
        let mut held = HeldKeys::default();
        held.route(&[plain(Key::T, true)], &input, false);
        held.suspend(&input);

        assert!(
            held.release_all(&input).turbo.is_empty(),
            "the config pause that follows a rewind suspend forgets the source; the module clear ends the hold"
        );
        assert!(
            held.resume(&input, |_| true).0.turbo.is_empty(),
            "a suspended hold does not survive release_all"
        );
    }

    fn speed_input() -> InputConfig {
        let mut input = InputConfig::default();
        input.set_speed_keyboard(SpeedKind::Fast, Some(Key::Q));
        input.set_speed_keyboard(SpeedKind::Slow, Some(Key::W));
        input
    }

    #[test]
    fn a_held_keyboard_speed_key_engages_and_disengages() {
        let input = speed_input();
        let mut held = HeldKeys::default();

        let press = held.route(&[plain(Key::Q, true)], &input, false);
        assert_eq!(press.speed, vec![SpeedEdge::Engage(SpeedKind::Fast)]);
        assert!(press.edges.is_empty() && press.turbo.is_empty());
        assert!(held.any_held(), "the engaged speed key counts as held");

        let repeat = held.route(
            &[key_event(Key::Q, true, true, Modifiers::NONE)],
            &input,
            false,
        );
        assert!(repeat.speed.is_empty(), "OS repeats do not re-engage");
        assert!(
            held.route(&[plain(Key::Q, true)], &input, false)
                .speed
                .is_empty(),
            "a duplicate press while held does not double-engage"
        );

        assert_eq!(
            held.route(&[plain(Key::Q, false)], &input, false).speed,
            vec![SpeedEdge::Disengage(SpeedKind::Fast)]
        );
        assert!(!held.any_held());
    }

    #[test]
    fn a_modified_press_never_engages_keyboard_speed() {
        let input = speed_input();
        let mut held = HeldKeys::default();

        assert!(
            held.route(&[ctrl(Key::Q, true)], &input, false)
                .speed
                .is_empty()
        );
        assert!(
            held.route(&[plain(Key::Q, false)], &input, false)
                .speed
                .is_empty(),
            "the release after a modified press has no hold to end"
        );

        held.route(&[plain(Key::Q, true)], &input, false);
        assert_eq!(
            held.route(&[ctrl(Key::Q, false)], &input, false).speed,
            vec![SpeedEdge::Disengage(SpeedKind::Fast)],
            "a modified release still ends an unmodified hold"
        );
    }

    #[test]
    fn suspend_disengages_keyboard_speed_and_resume_never_reengages_it() {
        let input = speed_input();
        let mut held = HeldKeys::default();
        held.route(&[plain(Key::Q, true)], &input, false);

        let suspended = held.suspend(&input);
        assert_eq!(
            suspended.speed,
            vec![SpeedEdge::Disengage(SpeedKind::Fast)],
            "unlike Hold Turbo, speed is not preserved across a freeze"
        );
        assert!(!held.any_held());

        let resumed = held.resume(&input, |key| key == Key::Q);
        assert!(
            resumed.0.speed.is_empty(),
            "a still-down speed key does not re-engage on resume"
        );
        assert!(!held.any_held());
        assert!(
            held.route(&[plain(Key::Q, false)], &input, false)
                .speed
                .is_empty(),
            "its release disengages nothing"
        );
        assert_eq!(
            held.route(&[plain(Key::Q, true)], &input, false).speed,
            vec![SpeedEdge::Engage(SpeedKind::Fast)],
            "released and re-pressed, it engages again"
        );
    }

    #[test]
    fn release_all_disengages_keyboard_speed_and_forgets_the_key() {
        let input = speed_input();
        let mut held = HeldKeys::default();
        held.route(&[plain(Key::W, true)], &input, false);

        let released = held.release_all(&input);
        assert_eq!(
            released.speed,
            vec![SpeedEdge::Disengage(SpeedKind::Slow)],
            "config/focus clears end keyboard speed"
        );
        assert!(!held.any_held());
        assert!(
            held.route(&[plain(Key::W, false)], &input, false)
                .speed
                .is_empty()
        );
        assert_eq!(
            held.route(&[plain(Key::W, true)], &input, false).speed,
            vec![SpeedEdge::Engage(SpeedKind::Slow)],
            "only a fresh press engages again"
        );
    }

    #[test]
    fn forget_speed_disengages_keyboard_speed_until_repressed() {
        let input = speed_input();
        let mut held = HeldKeys::default();
        held.route(&[plain(Key::Q, true)], &input, false);

        assert_eq!(
            held.forget_speed(),
            vec![SpeedEdge::Disengage(SpeedKind::Fast)],
            "the halt clear owes the resolver one disengage"
        );
        assert!(!held.any_held());
        assert!(held.forget_speed().is_empty(), "forgetting is one-shot");
        assert!(
            held.route(&[plain(Key::Q, false)], &input, false)
                .speed
                .is_empty(),
            "the still-held key's release disengages nothing"
        );
        assert_eq!(
            held.route(&[plain(Key::Q, true)], &input, false).speed,
            vec![SpeedEdge::Engage(SpeedKind::Fast)],
            "released and re-pressed, it engages again"
        );
    }

    #[test]
    fn a_keyboard_and_gamepad_hold_or_together_without_restarting_the_phase() {
        use crate::input::{PadUuid, TurboMode};
        use crate::turbo::{TurboSourceId, TurboState};

        let input = hold_input();
        let mut held = HeldKeys::default();
        let mut turbo = TurboState::new([TurboMode::Hold, TurboMode::Hold]);
        let pad_source = TurboSourceId::Gamepad(PadUuid::new([9; 16]));

        let press = held.route(&[plain(Key::T, true)], &input, false);
        for edge in &press.turbo {
            turbo.apply_source_edge(*edge);
        }
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Press(PadPort::A, Button::A)],
            "keyboard engagement starts the ON phase"
        );

        // The gamepad source joins mid-phase.
        turbo.apply_source_edge(TurboSourceEdge::pressed(PadPort::A, Button::A, pad_source));
        assert!(turbo.step_frame().is_empty(), "phase 1");
        assert!(turbo.step_frame().is_empty(), "phase 2");
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Release(PadPort::A, Button::A)],
            "phase 3 ends ON: the second source did not restart the phase"
        );

        let release = held.route(&[plain(Key::T, false)], &input, false);
        for edge in &release.turbo {
            turbo.apply_source_edge(*edge);
        }
        assert!(
            turbo.any_active(),
            "the gamepad source still holds the slot"
        );
        assert!(turbo.step_frame().is_empty(), "phase 4");
        assert!(turbo.step_frame().is_empty(), "phase 5");
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Press(PadPort::A, Button::A)],
            "autofire continues on the remaining source"
        );

        turbo.apply_source_edge(TurboSourceEdge::released(PadPort::A, Button::A, pad_source));
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Release(PadPort::A, Button::A)],
            "both sources released exits turbo"
        );
        assert!(!turbo.any_active());
    }
}
