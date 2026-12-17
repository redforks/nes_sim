//! SDL front end for the shared frame driver.
//!
//! This module keeps only SDL-specific work: polling the event pump,
//! translating native events into the shared [`Action`] vocabulary, driving
//! [`FrameDriver`] once per iteration, and sleeping with the SDL loop's
//! sleeper according to the driver's [`Pacing`](crate::frame_driver::Pacing)
//! decision. Movie/hotkey/throttle policy lives in the driver, not here.

#[cfg(feature = "sdl")]
use super::map_keycode_to_button;
use super::render::NesRender;
use crate::audio::NesAudioDriver;
#[cfg(feature = "sdl")]
use crate::frame_driver::Action;
use crate::frame_driver::{FrameDriver, FrameOutcome};
use nes_core::{Plugin, nes::NesMcu, nes_machine::NesMachine};
#[cfg(feature = "sdl")]
use sdl2::{EventPump, event::Event, keyboard::Keycode};
#[cfg(not(feature = "sdl"))]
// Headless stub: `LoopInputs.event_pump` stays `None`, event block cfg'd out.
#[cfg(not(feature = "sdl"))]
pub type EventPump = ();
use std::{
    path::Path,
    sync::{
        Arc,
        atomic::{AtomicBool, Ordering},
    },
    time::Instant,
};

/// Caller-owned inputs for one [`run_event_loop`] call: the event pump
/// (`None` for non-window playback), the shared frame driver, the save-file
/// path (`Some` for interactive runs, where F5 saves and F7 loads there;
/// `None` for movie playback, where F5/F7 are ignored), and the OS shutdown
/// flag (`Some` for non-SDL video, where SIGINT/SIGTERM is the only exit;
/// `None` for SDL video, which exits through window/keys).
pub struct LoopInputs<'a> {
    pub event_pump: Option<&'a mut EventPump>,
    pub driver: &'a mut FrameDriver,
    pub state_path: Option<&'a Path>,
    pub shutdown: Option<Arc<AtomicBool>>,
}

/// Drive the shared driver until it reports [`FrameOutcome::Finished`] or the
/// OS shutdown flag is set.
#[cfg_attr(not(feature = "sdl"), allow(unused_mut))]
pub fn run_event_loop<P>(
    machine: &mut NesMachine<P>,
    render: &mut NesRender,
    audio: &mut NesAudioDriver,
    inputs: LoopInputs<'_>,
) where
    P: Plugin<NesMcu>,
{
    let LoopInputs {
        mut event_pump,
        driver,
        state_path,
        shutdown,
    } = inputs;
    // `spin_sleep` sleeps the bulk of the remaining budget with the OS
    // sleeper and spins the tail, landing the frame boundary more
    // precisely than `std::thread::sleep` alone.
    let sleeper = spin_sleep::SpinSleeper::default();

    loop {
        let frame_start = Instant::now();
        // OS shutdown (non-SDL video only): the handler only sets the
        // flag, so breaking here lets RAII cleanup (terminal restore,
        // ffmpeg finalize) run on the loop thread.
        if shutdown
            .as_deref()
            .is_some_and(|flag| flag.load(Ordering::SeqCst))
        {
            break;
        }
        // Event handling: translate every native event into one shared
        // action; the driver owns movie-mode and key-repeat filtering.
        #[cfg(feature = "sdl")]
        if let Some(pump) = event_pump.as_deref_mut() {
            for event in pump.poll_iter() {
                if let Some(action) = translate_event(event) {
                    driver.push_action(action);
                }
            }
        }
        #[cfg(not(feature = "sdl"))]
        let _ = event_pump;

        match driver.tick(frame_start, machine, render, audio, state_path) {
            FrameOutcome::Finished => break,
            FrameOutcome::Continue(pacing) => {
                if pacing.throttle {
                    sleeper.sleep_until(pacing.deadline);
                }
            }
        }
    }
}

/// Translate one SDL event into a shared action, if it maps to one.
#[cfg(feature = "sdl")]
fn translate_event(event: Event) -> Option<Action> {
    match event {
        Event::Quit { .. } => Some(Action::Quit),
        Event::KeyDown {
            keycode: Some(keycode),
            repeat,
            ..
        } => translate_keydown(keycode, repeat),
        Event::KeyUp {
            keycode: Some(keycode),
            repeat: false,
            ..
        } => map_keycode_to_button(keycode).map(Action::ReleaseButton),
        _ => None,
    }
}

/// SDL key names to shared actions. Repeats are carried on hotkeys so the
/// driver gates them once; controller keys only act on the first press.
#[cfg(feature = "sdl")]
fn translate_keydown(keycode: Keycode, repeat: bool) -> Option<Action> {
    match keycode {
        Keycode::Escape => Some(Action::KeyboardQuit {
            repeat,
            announce: false,
        }),
        Keycode::F2 => Some(Action::SoftReset { repeat }),
        Keycode::F5 => Some(Action::SaveState { repeat }),
        Keycode::F7 => Some(Action::LoadState { repeat }),
        Keycode::F4 => Some(Action::KeyboardQuit {
            repeat,
            announce: true,
        }),
        _ => {
            if repeat {
                return None;
            }
            map_keycode_to_button(keycode).map(Action::PressButton)
        }
    }
}

#[cfg(all(test, feature = "sdl"))]
mod tests {
    use super::{Action, translate_keydown};
    use nes_core::nes::controller::Button;
    use sdl2::keyboard::Keycode;

    #[test]
    fn hotkeys_translate_to_shared_actions() {
        assert_eq!(
            translate_keydown(Keycode::Escape, false),
            Some(Action::KeyboardQuit {
                repeat: false,
                announce: false,
            })
        );
        assert_eq!(
            translate_keydown(Keycode::F2, false),
            Some(Action::SoftReset { repeat: false })
        );
        assert_eq!(
            translate_keydown(Keycode::F5, false),
            Some(Action::SaveState { repeat: false })
        );
        assert_eq!(
            translate_keydown(Keycode::F7, false),
            Some(Action::LoadState { repeat: false })
        );
        assert_eq!(
            translate_keydown(Keycode::F4, false),
            Some(Action::KeyboardQuit {
                repeat: false,
                announce: true,
            })
        );
    }

    #[test]
    fn controller_keys_translate_to_press_actions() {
        assert_eq!(
            translate_keydown(Keycode::Z, false),
            Some(Action::PressButton(Button::A))
        );
        assert_eq!(
            translate_keydown(Keycode::X, false),
            Some(Action::PressButton(Button::B))
        );
        assert_eq!(
            translate_keydown(Keycode::Space, false),
            Some(Action::PressButton(Button::Select))
        );
        assert_eq!(
            translate_keydown(Keycode::Return, false),
            Some(Action::PressButton(Button::Start))
        );
        assert_eq!(
            translate_keydown(Keycode::Up, false),
            Some(Action::PressButton(Button::Up))
        );
        assert_eq!(translate_keydown(Keycode::A, false), None);
    }

    #[test]
    fn repeats_are_carried_only_for_hotkeys_the_driver_gates() {
        // State and quit hotkeys carry repeat so the driver can gate them;
        // controller keys never repeat.
        assert_eq!(
            translate_keydown(Keycode::F5, true),
            Some(Action::SaveState { repeat: true })
        );
        assert_eq!(
            translate_keydown(Keycode::F7, true),
            Some(Action::LoadState { repeat: true })
        );
        assert_eq!(
            translate_keydown(Keycode::F2, true),
            Some(Action::SoftReset { repeat: true })
        );
        assert_eq!(
            translate_keydown(Keycode::Escape, true),
            Some(Action::KeyboardQuit {
                repeat: true,
                announce: false,
            })
        );
        assert_eq!(
            translate_keydown(Keycode::F4, true),
            Some(Action::KeyboardQuit {
                repeat: true,
                announce: true,
            })
        );
        assert_eq!(translate_keydown(Keycode::Z, true), None);
    }
}
