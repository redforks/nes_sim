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
    use crate::frame_driver::Action;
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
}
