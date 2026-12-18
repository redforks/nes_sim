//! wgpu video sink adapter for the shared winit front end.

use super::presenter::Presenter;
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

struct WgpuPresenter {
    presenter: Presenter,
}

impl WindowPresenter for WgpuPresenter {
    fn new(window: Arc<Window>) -> anyhow::Result<Self> {
        let presenter = Presenter::new(window).map_err(anyhow::Error::msg)?;
        Ok(Self { presenter })
    }

    fn resize(&mut self, size: PhysicalSize<u32>) {
        self.presenter.resize(size);
    }

    fn present(&mut self, frame: Option<&[u8]>, throttled: bool) {
        self.presenter.set_pacing(throttled);
        if let Some(frame) = frame {
            self.presenter.present(frame);
        }
    }
}
