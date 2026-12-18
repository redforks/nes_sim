//! Windowless front end loop for the shared frame driver.
//!
//! Serves the terminal sinks (sixel/kitty) and `none`: there is no native
//! event source, so the loop only checks the OS shutdown flag, ticks the
//! driver once per iteration, and sleeps according to the driver's
//! [`Pacing`](crate::frame_driver::Pacing) decision. Movie/hotkey/throttle
//! policy lives in the driver, not here.

use crate::audio::NesAudioDriver;
use crate::frame_driver::{FrameDriver, FrameOutcome};
use crate::render::NesRender;
use nes_core::{Plugin, nes::NesMcu, nes_machine::NesMachine};
use std::{
    path::Path,
    sync::{
        Arc,
        atomic::{AtomicBool, Ordering},
    },
    time::Instant,
};

/// Caller-owned inputs for one [`run`] call: the shared frame driver, the
/// save-file path (`Some` for interactive runs, where F5 saves and F7 loads
/// there; `None` for movie playback, where F5/F7 are ignored), and the OS
/// shutdown flag (`Some` for windowless video, where SIGINT/SIGTERM is the
/// only exit).
pub struct LoopInputs<'a> {
    pub driver: &'a mut FrameDriver,
    pub state_path: Option<&'a Path>,
    pub shutdown: Option<Arc<AtomicBool>>,
}

/// Drive the shared driver until it reports [`FrameOutcome::Finished`] or the
/// OS shutdown flag is set.
pub fn run<P>(
    machine: &mut NesMachine<P>,
    render: &mut NesRender,
    audio: &mut NesAudioDriver,
    inputs: LoopInputs<'_>,
) where
    P: Plugin<NesMcu>,
{
    let LoopInputs {
        driver,
        state_path,
        shutdown,
    } = inputs;
    // `spin_sleep` sleeps the bulk of the remaining budget with the OS
    // sleeper and spins the tail, landing the frame boundary more
    // precisely than `std::thread::sleep` alone.
    let sleeper = spin_sleep::SpinSleeper::default();
    #[cfg(feature = "gamepad")]
    let mut gamepads = crate::gamepad::Gamepads::open();

    loop {
        let frame_start = Instant::now();
        // OS shutdown: the handler only sets the flag, so breaking here
        // lets RAII cleanup (terminal restore, ffmpeg finalize) run on the
        // loop thread.
        if shutdown
            .as_deref()
            .is_some_and(|flag| flag.load(Ordering::SeqCst))
        {
            break;
        }

        #[cfg(feature = "gamepad")]
        if let Some(gamepads) = gamepads.as_mut() {
            gamepads.poll_into(driver);
        }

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
