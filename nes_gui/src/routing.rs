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
use crate::input::{InputConfig, PadEdge, PadPort};

/// This pass's keyboard controller edges and Turbo trigger presses.
#[derive(Debug, Default, PartialEq, Eq)]
pub(crate) struct KeyInput {
    pub(crate) edges: Vec<PadEdge>,
    pub(crate) turbo: Vec<(PadPort, Button)>,
}

/// Keys whose press reached the controller. Tracking them is what makes a
/// release safe: a modified press never enters the set, so its release is
/// dropped, while a modified release of a key held unmodified still leaves.
#[derive(Debug, Default)]
pub(crate) struct HeldKeys {
    held: std::collections::BTreeSet<Key>,
    /// Keys released when a modal Rewind session began. They stay down
    /// physically until the player lets go, so exit re-presses the ones still
    /// down instead of waiting for a press that will never arrive.
    suspended: std::collections::BTreeSet<Key>,
}

impl HeldKeys {
    /// Route one pass of key events to controller edges and Turbo toggles.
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
                    if let Some(button) = input.turbo_keyboard_button(port, *key) {
                        routed.turbo.push((port, button));
                    }
                }
            } else if self.held.remove(key) {
                routed
                    .edges
                    .extend(input.keyboard_edges(*key, false, false));
            }
        }
        routed
    }

    /// Whether any key is currently held by the controller.
    pub(crate) fn any_held(&self) -> bool {
        !self.held.is_empty()
    }

    /// Release every held key for a modal pause (Rewind Mode) and remember
    /// them: their physical releases may never be routed while the mode owns
    /// input.
    pub(crate) fn suspend(&mut self, input: &InputConfig) -> Vec<PadEdge> {
        self.suspended = std::mem::take(&mut self.held);
        self.suspended
            .iter()
            .flat_map(|key| input.keyboard_edges(*key, false, false))
            .collect()
    }

    /// Re-press every suspended key that is still physically down, forgetting
    /// the rest. Called when the modal pause ends, so a key held across it
    /// works again without a new press.
    pub(crate) fn resume(
        &mut self,
        input: &InputConfig,
        is_down: impl Fn(Key) -> bool,
    ) -> Vec<PadEdge> {
        let suspended = std::mem::take(&mut self.suspended);
        suspended
            .into_iter()
            .filter(|key| is_down(*key))
            .flat_map(|key| {
                self.held.insert(key);
                input.keyboard_edges(key, true, false)
            })
            .collect()
    }

    /// Every release still owed to the controller, clearing the held set.
    /// Used when the config window opens or focus is lost, where the real
    /// release may never arrive.
    pub(crate) fn release_all(&mut self, input: &InputConfig) -> Vec<PadEdge> {
        // A suspended hold is forgotten too: the pause that calls this (a
        // config window) swallows the releases that would end it.
        self.suspended.clear();
        let keys = std::mem::take(&mut self.held);
        keys.into_iter()
            .flat_map(|key| input.keyboard_edges(key, false, false))
            .collect()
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
            vec![(PadPort::A, Button::A)]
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
            held.suspend(&input),
            vec![PadEdge::Release(PadPort::A, Button::A)]
        );
        assert!(!held.any_held(), "the modal pause keeps no hold");

        assert_eq!(
            held.resume(&input, |key| key == Key::Z),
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

        assert!(held.resume(&input, |_| false).is_empty());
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

        assert!(held.release_all(&input).is_empty(), "already released");
        assert!(
            held.resume(&input, |_| true).is_empty(),
            "a suspended hold does not survive the config pause"
        );
    }

    #[test]
    fn release_all_returns_every_owed_release_and_clears_the_set() {
        let input = InputConfig::default();
        let mut held = HeldKeys::default();
        held.route(&[plain(Key::Z, true), plain(Key::X, true)], &input, false);

        let mut releases = held.release_all(&input);
        releases.sort_by_key(|edge| format!("{edge:?}"));

        assert_eq!(
            releases,
            vec![
                PadEdge::Release(PadPort::A, Button::A),
                PadEdge::Release(PadPort::A, Button::B),
            ]
        );
        assert!(held.release_all(&input).is_empty(), "clearing is one-shot");
    }
}
