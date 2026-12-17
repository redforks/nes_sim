//! winit key translation for the wgpu sink.
//!
//! Mirrors the SDL front end: native key events become the shared [`Action`]
//! vocabulary, and the frame driver applies movie-mode and key-repeat policy.
//! Pure translation is unit-testable without opening a window.

use crate::frame_driver::Action;
use nes_core::nes::controller::Button;
use winit::keyboard::KeyCode;

/// Physical key to NES pad button, matching [`crate::sdl::map_keycode_to_button`].
pub fn button_for_key(code: KeyCode) -> Option<Button> {
    match code {
        KeyCode::KeyZ | KeyCode::KeyM => Some(Button::A),
        KeyCode::KeyX | KeyCode::KeyW => Some(Button::B),
        KeyCode::Space => Some(Button::Select),
        KeyCode::Enter => Some(Button::Start),
        KeyCode::ArrowUp | KeyCode::KeyE => Some(Button::Up),
        KeyCode::ArrowDown | KeyCode::KeyJ => Some(Button::Down),
        KeyCode::ArrowLeft | KeyCode::KeyQ => Some(Button::Left),
        KeyCode::ArrowRight | KeyCode::KeyK => Some(Button::Right),
        _ => None,
    }
}

/// Translate one key press. Repeats are carried on hotkeys so the driver gates
/// them once; controller keys only act on the first press.
pub fn keydown(code: KeyCode, repeat: bool) -> Option<Action> {
    match code {
        KeyCode::Escape => (!repeat).then_some(Action::Quit),
        KeyCode::F2 => Some(Action::SoftReset { repeat }),
        KeyCode::F5 => Some(Action::SaveState { repeat }),
        KeyCode::F7 => Some(Action::LoadState { repeat }),
        KeyCode::F4 => {
            if repeat {
                None
            } else {
                eprintln!(">> Quitting application");
                Some(Action::Quit)
            }
        }
        _ => {
            if repeat {
                return None;
            }
            button_for_key(code).map(Action::PressButton)
        }
    }
}

/// Translate one key release; a non-controller key releases nothing.
pub fn keyup(code: KeyCode) -> Option<Action> {
    button_for_key(code).map(Action::ReleaseButton)
}

#[cfg(test)]
mod tests {
    use super::{keydown, keyup};
    use crate::frame_driver::{Action, InputSource, action_allowed, state_hotkey_arms_action};
    use nes_core::nes::controller::Button;
    use winit::keyboard::KeyCode;

    #[test]
    fn hotkeys_translate_to_shared_actions() {
        assert_eq!(keydown(KeyCode::Escape, false), Some(Action::Quit));
        assert_eq!(
            keydown(KeyCode::F2, false),
            Some(Action::SoftReset { repeat: false })
        );
        assert_eq!(
            keydown(KeyCode::F5, false),
            Some(Action::SaveState { repeat: false })
        );
        assert_eq!(
            keydown(KeyCode::F7, false),
            Some(Action::LoadState { repeat: false })
        );
        assert_eq!(keydown(KeyCode::F4, false), Some(Action::Quit));
    }

    #[test]
    fn controller_keys_match_the_sdl_mapping() {
        let expected = [
            (KeyCode::KeyZ, Button::A),
            (KeyCode::KeyM, Button::A),
            (KeyCode::KeyX, Button::B),
            (KeyCode::KeyW, Button::B),
            (KeyCode::Space, Button::Select),
            (KeyCode::Enter, Button::Start),
            (KeyCode::ArrowUp, Button::Up),
            (KeyCode::KeyE, Button::Up),
            (KeyCode::ArrowDown, Button::Down),
            (KeyCode::KeyJ, Button::Down),
            (KeyCode::ArrowLeft, Button::Left),
            (KeyCode::KeyQ, Button::Left),
            (KeyCode::ArrowRight, Button::Right),
            (KeyCode::KeyK, Button::Right),
        ];
        for (code, button) in expected {
            assert_eq!(keydown(code, false), Some(Action::PressButton(button)));
            assert_eq!(keyup(code), Some(Action::ReleaseButton(button)));
        }
        assert_eq!(keydown(KeyCode::KeyA, false), None);
        assert_eq!(keyup(KeyCode::KeyA), None);
    }

    #[test]
    fn repeats_are_carried_only_for_hotkeys_the_driver_gates() {
        assert_eq!(
            keydown(KeyCode::F5, true),
            Some(Action::SaveState { repeat: true })
        );
        assert_eq!(
            keydown(KeyCode::F7, true),
            Some(Action::LoadState { repeat: true })
        );
        assert_eq!(
            keydown(KeyCode::F2, true),
            Some(Action::SoftReset { repeat: true })
        );
        assert_eq!(keydown(KeyCode::Escape, true), None);
        assert_eq!(keydown(KeyCode::F4, true), None);
        assert_eq!(keydown(KeyCode::KeyZ, true), None);
    }

    /// Every action the wgpu front end can hand to the driver: each mapped
    /// pad key's press and release, plus every hotkey press.
    fn translated_actions() -> Vec<Action> {
        let pad_keys = [
            KeyCode::KeyZ,
            KeyCode::KeyM,
            KeyCode::KeyX,
            KeyCode::KeyW,
            KeyCode::Space,
            KeyCode::Enter,
            KeyCode::ArrowUp,
            KeyCode::KeyE,
            KeyCode::ArrowDown,
            KeyCode::KeyJ,
            KeyCode::ArrowLeft,
            KeyCode::KeyQ,
            KeyCode::ArrowRight,
            KeyCode::KeyK,
        ];
        let mut actions: Vec<Action> = pad_keys
            .into_iter()
            .flat_map(|code| [keydown(code, false), keyup(code)])
            .flatten()
            .collect();
        actions.extend(
            [
                KeyCode::Escape,
                KeyCode::F2,
                KeyCode::F4,
                KeyCode::F5,
                KeyCode::F7,
            ]
            .into_iter()
            .filter_map(|code| keydown(code, false)),
        );
        actions
    }

    #[test]
    fn movie_mode_filters_every_translated_action_except_quit() {
        let interactive = InputSource::Interactive;
        let movie = InputSource::Movie {
            logs: Vec::new().into_boxed_slice(),
            index: 0,
        };
        for action in translated_actions() {
            assert!(action_allowed(&interactive, &action), "{action:?}");
            assert_eq!(
                action_allowed(&movie, &action),
                matches!(action, Action::Quit),
                "movie playback must filter {action:?}"
            );
        }
    }

    #[test]
    fn repeated_state_hotkeys_never_arm() {
        let interactive = InputSource::Interactive;
        for code in [KeyCode::F5, KeyCode::F7] {
            let repeat = match keydown(code, true) {
                Some(Action::SaveState { repeat }) | Some(Action::LoadState { repeat }) => repeat,
                other => panic!("expected a state hotkey for {code:?}, got {other:?}"),
            };
            assert!(repeat, "{code:?} must carry the repeat flag");
            assert!(
                !state_hotkey_arms_action(&interactive, repeat),
                "{code:?} repeat must not arm"
            );
            assert!(
                state_hotkey_arms_action(&interactive, false),
                "{code:?} first press must arm"
            );
        }
    }
}
