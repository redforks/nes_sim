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
use crate::input::{InputConfig, PadEdge, PadPort, TurboEdge, TurboMode};

/// This pass's keyboard controller edges and Turbo trigger edges. Latch-mode
/// ports report a fresh press ([`TurboEdge::Press`]); Hold-mode ports report
/// [`TurboEdge::Engage`] on the way down and [`TurboEdge::Disengage`] on the
/// way up, mirroring the gamepad poll so the two sources OR together in the
/// resolver.
#[derive(Debug, Default, PartialEq, Eq)]
pub(crate) struct KeyInput {
    pub(crate) edges: Vec<PadEdge>,
    pub(crate) turbo: Vec<TurboEdge>,
}

/// One keyboard Hold Turbo engagement: the key that engaged `button` (a
/// Turbo A/B button) on `port`. One entry per source, so a release (or a
/// clear) disengages exactly what its press engaged.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct HeldTurboKey {
    key: Key,
    port: PadPort,
    button: Button,
}

impl HeldTurboKey {
    fn disengage(self) -> TurboEdge {
        TurboEdge::Disengage(self.port, self.button)
    }
}

/// Keys whose press reached the controller. Tracking them is what makes a
/// release safe: a modified press never enters the set, so its release is
/// dropped, while a modified release of a key held unmodified still leaves.
#[derive(Debug, Default)]
pub(crate) struct HeldKeys {
    held: std::collections::BTreeSet<Key>,
    /// Hold-mode Turbo engagements from real presses. Latch-mode presses
    /// are not tracked: their release emits nothing.
    turbo_held: Vec<HeldTurboKey>,
    /// Keys released when a modal Rewind session began. They stay down
    /// physically until the player lets go, so exit re-presses the ones still
    /// down instead of waiting for a press that will never arrive.
    suspended: std::collections::BTreeSet<Key>,
    /// Hold-mode Turbo engagements suspended for Rewind Mode, mirroring
    /// [`Self::suspended`]: the resolver keeps their count and phase, so a
    /// still-down key resumes silently and a let-go key disengages on resume.
    suspended_turbo: Vec<HeldTurboKey>,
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
                    let mode = input.turbo_mode(port);
                    match mode {
                        TurboMode::Latch => routed.turbo.push(mode.down_edge(port, button)),
                        TurboMode::Hold => {
                            let entry = HeldTurboKey {
                                key: *key,
                                port,
                                button,
                            };
                            if !self.turbo_held.contains(&entry)
                                && !self.suspended_turbo.contains(&entry)
                            {
                                self.turbo_held.push(entry);
                                routed.turbo.push(mode.down_edge(port, button));
                            }
                        }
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
                    routed.turbo.push(entry.disengage());
                }
            }
        }
        routed
    }

    /// Whether any key is currently held by the controller, including a
    /// Hold-mode Turbo key that presses no NES button directly.
    pub(crate) fn any_held(&self) -> bool {
        !self.held.is_empty() || !self.turbo_held.is_empty()
    }

    /// Remove and return every Hold engagement for `key`, from the active
    /// set and from a suspended (Rewind) one alike.
    fn take_turbo_for_key(&mut self, key: Key) -> Vec<HeldTurboKey> {
        let mut taken = Vec::new();
        for set in [&mut self.turbo_held, &mut self.suspended_turbo] {
            let mut index = 0;
            while index < set.len() {
                if set[index].key == key {
                    taken.push(set.remove(index));
                } else {
                    index += 1;
                }
            }
        }
        taken
    }

    /// Release every held key for a modal pause (Rewind Mode) and remember
    /// them: their physical releases may never be routed while the mode owns
    /// input. Hold-mode Turbo engagements are preserved, not disengaged:
    /// the resolver keeps their count and phase across the pause (like a
    /// still-held gamepad trigger), and [`Self::resume`] sorts out which are
    /// still down.
    pub(crate) fn suspend(&mut self, input: &InputConfig) -> KeyInput {
        self.suspended = std::mem::take(&mut self.held);
        self.suspended_turbo = std::mem::take(&mut self.turbo_held);
        KeyInput {
            edges: self
                .suspended
                .iter()
                .flat_map(|key| input.keyboard_edges(*key, false, false))
                .collect(),
            turbo: Vec::new(),
        }
    }

    /// Re-press every suspended key that is still physically down, forgetting
    /// the rest. Called when the modal pause ends, so a key held across it
    /// works again without a new press. A still-down Hold engagement resumes
    /// silently (the resolver never dropped it, so a fresh engagement would
    /// double-count it); one that was let go disengages here, so no button
    /// strands on.
    pub(crate) fn resume(
        &mut self,
        input: &InputConfig,
        is_down: impl Fn(Key) -> bool,
    ) -> KeyInput {
        let suspended = std::mem::take(&mut self.suspended);
        let suspended_turbo = std::mem::take(&mut self.suspended_turbo);
        let mut resumed = KeyInput::default();
        for key in suspended.into_iter().filter(|key| is_down(*key)) {
            self.held.insert(key);
            resumed.edges.extend(input.keyboard_edges(key, true, false));
        }
        for entry in suspended_turbo {
            if is_down(entry.key) {
                self.turbo_held.push(entry);
            } else {
                resumed.turbo.push(entry.disengage());
            }
        }
        resumed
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
        KeyInput {
            edges: keys
                .into_iter()
                .flat_map(|key| input.keyboard_edges(key, false, false))
                .collect(),
            turbo: suspended_turbo
                .into_iter()
                .chain(turbo_held)
                .map(HeldTurboKey::disengage)
                .collect(),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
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
            vec![TurboEdge::Press(PadPort::A, Button::A)]
        );
        assert!(
            held.route(&[plain(Key::T, false)], &input, false)
                .turbo
                .is_empty(),
            "releasing a latch trigger emits nothing"
        );
        assert_eq!(
            held.route(&[plain(Key::T, true)], &input, false).turbo,
            vec![TurboEdge::Press(PadPort::A, Button::A)],
            "the next latch press toggles again"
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
            held.resume(&input, |key| key == Key::Z).edges,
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

        assert!(held.resume(&input, |_| false).edges.is_empty());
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
            held.resume(&input, |_| true).edges.is_empty(),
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
            resumed.edges,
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
            vec![TurboEdge::Engage(PadPort::A, Button::A)],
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
            vec![TurboEdge::Disengage(PadPort::A, Button::A)],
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
            vec![TurboEdge::Disengage(PadPort::A, Button::A)],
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
            vec![TurboEdge::Disengage(PadPort::A, Button::A)],
            "a modified release still ends an unmodified hold"
        );
    }

    #[test]
    fn each_ports_mode_governs_its_own_keyboard_turbo_bindings() {
        let mut input = InputConfig::default();
        input.set_turbo_mode(PadPort::A, TurboMode::Hold);
        input.set_turbo_keyboard(PadPort::A, Button::A, Some(Key::T));
        input.set_turbo_keyboard(PadPort::B, Button::B, Some(Key::Y));
        let mut held = HeldKeys::default();

        assert_eq!(
            held.route(&[plain(Key::T, true)], &input, false).turbo,
            vec![TurboEdge::Engage(PadPort::A, Button::A)],
            "port 1 is Hold"
        );
        assert_eq!(
            held.route(&[plain(Key::Y, true)], &input, false).turbo,
            vec![TurboEdge::Press(PadPort::B, Button::B)],
            "port 2 stays Latch"
        );
        assert_eq!(
            held.route(&[plain(Key::T, false)], &input, false).turbo,
            vec![TurboEdge::Disengage(PadPort::A, Button::A)]
        );
        assert!(
            held.route(&[plain(Key::Y, false)], &input, false)
                .turbo
                .is_empty(),
            "port 2's latch release emits nothing"
        );
    }

    #[test]
    fn release_all_disengages_a_keyboard_hold_and_forgets_the_key() {
        let input = hold_input();
        let mut held = HeldKeys::default();
        held.route(&[plain(Key::T, true)], &input, false);

        let released = held.release_all(&input);
        assert_eq!(
            released.turbo,
            vec![TurboEdge::Disengage(PadPort::A, Button::A)],
            "config/focus clears end Hold turbo"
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
            vec![TurboEdge::Engage(PadPort::A, Button::A)],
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
            vec![TurboEdge::Engage(PadPort::A, Button::A)],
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

        let resumed = held.resume(&input, |key| key == Key::T);
        assert!(
            resumed.turbo.is_empty() && resumed.edges.is_empty(),
            "a still-down key resumes silently: the resolver kept its engagement"
        );
        assert!(held.any_held());

        assert_eq!(
            held.route(&[plain(Key::T, false)], &input, false).turbo,
            vec![TurboEdge::Disengage(PadPort::A, Button::A)],
            "its later real release disengages exactly once"
        );
    }

    #[test]
    fn resume_disengages_a_keyboard_hold_no_longer_down() {
        let input = hold_input();
        let mut held = HeldKeys::default();
        held.route(&[plain(Key::T, true)], &input, false);
        held.suspend(&input);

        let resumed = held.resume(&input, |_| false);
        assert_eq!(
            resumed.turbo,
            vec![TurboEdge::Disengage(PadPort::A, Button::A)],
            "a key let go during Rewind disengages on resume, leaving nothing stuck"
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

        assert_eq!(
            held.release_all(&input).turbo,
            vec![TurboEdge::Disengage(PadPort::A, Button::A)],
            "the config pause that follows a rewind suspend still ends the hold"
        );
        assert!(
            held.resume(&input, |_| true).turbo.is_empty(),
            "a suspended hold does not survive release_all"
        );
    }

    #[test]
    fn a_keyboard_and_gamepad_hold_or_together_without_restarting_the_phase() {
        use crate::input::TurboState;

        let input = hold_input();
        let mut held = HeldKeys::default();
        let mut turbo = TurboState::default();
        let apply = |turbo: &mut TurboState, edges: &[TurboEdge]| {
            for edge in edges {
                match *edge {
                    TurboEdge::Engage(port, button) => turbo.engage(port, button),
                    TurboEdge::Disengage(port, button) => turbo.disengage(port, button),
                    TurboEdge::Press(port, button) => turbo.toggle(port, button),
                    TurboEdge::Cancel(_) => {}
                }
            }
        };

        let press = held.route(&[plain(Key::T, true)], &input, false);
        apply(&mut turbo, &press.turbo);
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Press(PadPort::A, Button::A)],
            "keyboard engagement starts the ON phase"
        );

        turbo.engage(PadPort::A, Button::A); // the gamepad source joins
        assert!(turbo.step_frame().is_empty(), "phase 1");
        assert!(turbo.step_frame().is_empty(), "phase 2");
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Release(PadPort::A, Button::A)],
            "phase 3 ends ON: the second source did not restart the phase"
        );

        let release = held.route(&[plain(Key::T, false)], &input, false);
        apply(&mut turbo, &release.turbo);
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

        turbo.disengage(PadPort::A, Button::A); // the gamepad source lets go
        assert_eq!(
            turbo.step_frame(),
            vec![PadEdge::Release(PadPort::A, Button::A)],
            "both sources released exits turbo"
        );
        assert!(!turbo.any_active());
    }
}
