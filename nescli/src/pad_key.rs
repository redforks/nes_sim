//! Neutral NES pad keys shared by the native key translators.
//!
//! Each front end maps its own key codes to [`PadKey`] (`sdl2::keyboard::Keycode`
//! in [`crate::sdl`], `winit::keyboard::KeyCode` in [`crate::wgpu`]); the
//! [`PadKey`] -> [`Button`] table lives here once, so the two native mappings
//! cannot drift.

use nes_core::nes::controller::Button;

/// One NES controller key, before a front end's native key code is attached.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum PadKey {
    A,
    B,
    Select,
    Start,
    Up,
    Down,
    Left,
    Right,
}

impl PadKey {
    /// The NES controller button this key drives.
    pub fn button(self) -> Button {
        match self {
            PadKey::A => Button::A,
            PadKey::B => Button::B,
            PadKey::Select => Button::Select,
            PadKey::Start => Button::Start,
            PadKey::Up => Button::Up,
            PadKey::Down => Button::Down,
            PadKey::Left => Button::Left,
            PadKey::Right => Button::Right,
        }
    }
}
