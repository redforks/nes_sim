//! wgpu video sink adapter for the shared winit front end.
//!
//! Presentation runs on its own thread behind a latest-frame mailbox. A FIFO
//! surface can only display at the monitor's refresh rate, but emulation and
//! audio pace at the NTSC frame rate (60.0985 Hz). Presenting inline would let
//! `get_current_texture` block the emulation loop until the next vertical
//! blank, stretching every frame to 60 Hz and draining the audio queue; here
//! the worker presents the newest frame it has and the emulation loop never
//! waits for vsync. When the display is slower than emulation, stale frames
//! are skipped instead of slowing the machine down.

use super::presenter::Presenter;
use crate::{
    audio::NesAudioDriver,
    frame_driver::FrameDriver,
    render::NesRender,
    video::WindowSpec,
    window_app::{WindowPresenter, run_window_loop},
};
use nes_core::{Plugin, nes::NesMcu, nes_machine::NesMachine};
use std::{
    path::Path,
    sync::{Arc, Condvar, Mutex},
    thread::{self, JoinHandle},
};
use winit::{dpi::PhysicalSize, window::Window};

/// Run the winit/wgpu front end until the driver finishes (window close, quit
/// hotkey, movie end or trim). Returns after the event loop exits.
pub fn run_wgpu_loop<P>(
    machine: &mut NesMachine<P>,
    render: &mut NesRender,
    audio: &mut NesAudioDriver,
    driver: &mut FrameDriver,
    state_path: Option<&Path>,
    window: WindowSpec,
) -> anyhow::Result<()>
where
    P: Plugin<NesMcu>,
{
    run_window_loop::<P, WgpuPresenter>(machine, render, audio, driver, state_path, window)
}

/// What the worker thread wakes up for: a newer frame, a pacing change, a
/// resize, or shutdown. Only the latest frame is kept, so the main loop never
/// blocks and stale frames are dropped on a vsync-bound display.
#[derive(Default)]
struct PresentState {
    frame: Option<Vec<u8>>,
    throttled: bool,
    pacing_dirty: bool,
    resize: Option<PhysicalSize<u32>>,
    exit: bool,
}

struct Shared {
    state: Mutex<PresentState>,
    wake: Condvar,
}

impl Shared {
    fn lock(&self) -> std::sync::MutexGuard<'_, PresentState> {
        self.state
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner())
    }
}

fn present_worker(mut presenter: Presenter, shared: Arc<Shared>) {
    loop {
        let (frame, throttled, pacing_dirty, resize, exit) = {
            let mut state = shared.lock();
            loop {
                if state.exit
                    || state.frame.is_some()
                    || state.pacing_dirty
                    || state.resize.is_some()
                {
                    break;
                }
                state = shared
                    .wake
                    .wait(state)
                    .unwrap_or_else(|poisoned| poisoned.into_inner());
            }
            let exit = state.exit;
            let frame = state.frame.take();
            let throttled = state.throttled;
            let pacing_dirty = std::mem::replace(&mut state.pacing_dirty, false);
            let resize = state.resize.take();
            (frame, throttled, pacing_dirty, resize, exit)
        };
        if exit {
            break;
        }
        if let Some(size) = resize {
            presenter.resize(size);
        }
        if pacing_dirty {
            presenter.set_pacing(throttled);
        }
        if let Some(frame) = frame {
            presenter.present(&frame);
        }
    }
}

struct WgpuPresenter {
    shared: Arc<Shared>,
    worker: Option<JoinHandle<()>>,
}

impl WindowPresenter for WgpuPresenter {
    fn new(window: Arc<Window>) -> anyhow::Result<Self> {
        let presenter = Presenter::new(window).map_err(anyhow::Error::msg)?;
        let shared = Arc::new(Shared {
            state: Mutex::new(PresentState {
                throttled: true,
                pacing_dirty: true,
                ..PresentState::default()
            }),
            wake: Condvar::new(),
        });
        let worker_shared = shared.clone();
        let worker = thread::Builder::new()
            .name("nes-wgpu-present".to_owned())
            .spawn(move || present_worker(presenter, worker_shared))?;
        Ok(Self {
            shared,
            worker: Some(worker),
        })
    }

    fn resize(&mut self, size: PhysicalSize<u32>) {
        self.shared.lock().resize = Some(size);
        self.shared.wake.notify_one();
    }

    fn present(&mut self, frame: Option<&[u8]>, throttled: bool) {
        let mut state = self.shared.lock();
        let mut wake = false;
        if state.throttled != throttled {
            state.throttled = throttled;
            state.pacing_dirty = true;
            wake = true;
        }
        if let Some(frame) = frame {
            state.frame = Some(frame.to_vec());
            wake = true;
        }
        drop(state);
        if wake {
            self.shared.wake.notify_one();
        }
    }
}

impl Drop for WgpuPresenter {
    fn drop(&mut self) {
        {
            let mut state = self.shared.lock();
            state.exit = true;
            state.frame = None;
        }
        self.shared.wake.notify_all();
        if let Some(worker) = self.worker.take() {
            let _ = worker.join();
        }
    }
}
