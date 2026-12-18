//! Wayland shm video sink adapter for the shared winit front end.

use super::presenter::WaylandPresenter;
use crate::{
    audio::NesAudioDriver,
    frame_driver::FrameDriver,
    render::NesRender,
    video::WindowSpec,
    window_app::{WindowPresenter, run_window_loop},
};
use nes_core::{Plugin, nes::NesMcu, nes_machine::NesMachine};
use std::{path::Path, sync::Arc};
use winit::{dpi::PhysicalSize, window::Window};

/// Run the winit/Wayland front end until the driver finishes (window close,
/// quit hotkey, movie end or trim). Returns after the event loop exits.
pub fn run_wayland_loop<P>(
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
    run_window_loop::<P, WaylandPresenter>(machine, render, audio, driver, state_path, window)
}

impl WindowPresenter for WaylandPresenter {
    fn new(window: Arc<Window>) -> anyhow::Result<Self> {
        WaylandPresenter::new(window)
    }

    fn resize(&mut self, size: PhysicalSize<u32>) {
        WaylandPresenter::resize(self, size);
    }

    fn present(&mut self, frame: Option<&[u8]>, _throttled: bool) {
        if let Some(frame) = frame {
            WaylandPresenter::present(self, frame);
        }
    }
}
