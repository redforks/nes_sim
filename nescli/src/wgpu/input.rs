//! winit key translation for the wgpu sink.
//!
//! Mirrors the SDL front end: native key events become the shared [`Action`]
//! vocabulary, and the frame driver applies movie-mode and key-repeat policy.
//! Pure translation is unit-testable without opening a window.

use crate::frame_driver::Action;
use crate::pad_key::PadKey;
use nes_core::nes::controller::Button;
use winit::keyboard::KeyCode;

/// Physical key to NES pad button, matching [`crate::sdl::map_keycode_to_button`].
pub fn button_for_key(code: KeyCode) -> Option<Button> {
    pad_key_for_key(code).map(PadKey::button)
}

/// winit key names to the shared pad keys; the button table lives in
/// [`crate::pad_key`] so this mapping cannot drift from the SDL one.
fn pad_key_for_key(code: KeyCode) -> Option<PadKey> {
    match code {
        KeyCode::KeyZ | KeyCode::KeyM => Some(PadKey::A),
        KeyCode::KeyX | KeyCode::KeyW => Some(PadKey::B),
        KeyCode::Space => Some(PadKey::Select),
        KeyCode::Enter => Some(PadKey::Start),
        KeyCode::ArrowUp | KeyCode::KeyE => Some(PadKey::Up),
        KeyCode::ArrowDown | KeyCode::KeyJ => Some(PadKey::Down),
        KeyCode::ArrowLeft | KeyCode::KeyQ => Some(PadKey::Left),
        KeyCode::ArrowRight | KeyCode::KeyK => Some(PadKey::Right),
        _ => None,
    }
}

/// Translate one key press. Repeats are carried on hotkeys so the driver gates
/// them once; controller keys only act on the first press.
pub fn keydown(code: KeyCode, repeat: bool) -> Option<Action> {
    match code {
        KeyCode::Escape => Some(Action::KeyboardQuit {
            repeat,
            announce: false,
        }),
        KeyCode::F2 => Some(Action::SoftReset { repeat }),
        KeyCode::F5 => Some(Action::SaveState { repeat }),
        KeyCode::F7 => Some(Action::LoadState { repeat }),
        KeyCode::F4 => Some(Action::KeyboardQuit {
            repeat,
            announce: true,
        }),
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
    use winit::keyboard::KeyCode;

    #[test]
    fn hotkeys_translate_to_shared_actions() {
        assert_eq!(
            keydown(KeyCode::Escape, false),
            Some(Action::KeyboardQuit {
                repeat: false,
                announce: false,
            })
        );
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
        assert_eq!(
            keydown(KeyCode::F4, false),
            Some(Action::KeyboardQuit {
                repeat: false,
                announce: true,
            })
        );
    }

    /// Both native translators go through the shared [`crate::pad_key`]
    /// table, so equivalent SDL and winit key codes must agree.
    #[cfg(feature = "sdl")]
    #[test]
    fn controller_keys_match_the_sdl_mapping() {
        use crate::sdl::map_keycode_to_button;
        use sdl2::keyboard::Keycode;
        let pairs = [
            (KeyCode::KeyZ, Keycode::Z),
            (KeyCode::KeyM, Keycode::M),
            (KeyCode::KeyX, Keycode::X),
            (KeyCode::KeyW, Keycode::W),
            (KeyCode::Space, Keycode::Space),
            (KeyCode::Enter, Keycode::Return),
            (KeyCode::ArrowUp, Keycode::Up),
            (KeyCode::KeyE, Keycode::E),
            (KeyCode::ArrowDown, Keycode::Down),
            (KeyCode::KeyJ, Keycode::J),
            (KeyCode::ArrowLeft, Keycode::Left),
            (KeyCode::KeyQ, Keycode::Q),
            (KeyCode::ArrowRight, Keycode::Right),
            (KeyCode::KeyK, Keycode::K),
        ];
        for (winit_code, sdl_code) in pairs {
            assert_eq!(
                keydown(winit_code, false),
                map_keycode_to_button(sdl_code).map(Action::PressButton),
                "press {winit_code:?} vs {sdl_code:?}"
            );
            assert_eq!(
                keyup(winit_code),
                map_keycode_to_button(sdl_code).map(Action::ReleaseButton),
                "release {winit_code:?} vs {sdl_code:?}"
            );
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
        assert_eq!(
            keydown(KeyCode::Escape, true),
            Some(Action::KeyboardQuit {
                repeat: true,
                announce: false,
            })
        );
        assert_eq!(
            keydown(KeyCode::F4, true),
            Some(Action::KeyboardQuit {
                repeat: true,
                announce: true,
            })
        );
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
    fn movie_mode_filters_every_translated_action_except_window_close() {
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
