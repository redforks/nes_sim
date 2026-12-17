//! winit front end for the shared frame driver.
//!
//! winit owns the main thread: the window and the wgpu presenter are created on
//! `resumed`, and the driver ticks once per event-loop wait. The driver returns
//! the same [`Pacing`](crate::frame_driver::Pacing) decision the shared run loop
//! uses; here it maps to `ControlFlow::WaitUntil` (throttled) or
//! `ControlFlow::Poll` (unthrottled) instead of a sleeper.

use super::{
    FrameMailbox, input,
    presenter::{Presenter, palette_table},
};
use crate::audio::NesAudioDriver;
use crate::frame_driver::{Action, FrameDriver, FrameOutcome};
use crate::render::NesRender;
use crate::video::WindowSpec;
use nes_core::{Plugin, nes::NesMcu, nes_machine::NesMachine};
use std::{path::Path, sync::Arc, time::Instant};
use winit::{
    application::ApplicationHandler,
    dpi::PhysicalSize,
    event::WindowEvent,
    event_loop::{ActiveEventLoop, ControlFlow, EventLoop},
    keyboard::PhysicalKey,
    window::{Window, WindowId},
};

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
    let event_loop = EventLoop::new()?;
    let frame_slot = FrameMailbox::default();
    // The window alone needs no RGBA framebuffer: let the PPU keep its palette
    // indices and resolve them in the shader. Recording/terminal still read
    // the host-flushed frame, so they keep the normal mailbox path.
    let gpu_palette = !render.needs_host_frame();
    machine.set_palette_convert_on_gpu(gpu_palette);
    if !gpu_palette {
        render.set_wgpu_frame_sink(frame_slot.clone());
    }
    let mut app = WgpuApp {
        window: None,
        presenter: None,
        driver,
        machine,
        render,
        audio,
        state_path,
        window_spec: window,
        frame_slot,
        gpu_palette,
        next_frame_at: None,
        finished: false,
    };
    event_loop.run_app(&mut app)?;
    Ok(())
}

struct WgpuApp<'a, P>
where
    P: Plugin<NesMcu>,
{
    window: Option<Arc<Window>>,
    presenter: Option<Presenter>,
    driver: &'a mut FrameDriver,
    machine: &'a mut NesMachine<P>,
    render: &'a mut NesRender,
    audio: &'a mut NesAudioDriver,
    state_path: Option<&'a Path>,
    window_spec: WindowSpec,
    /// Filled by `NesRender` each frame and consumed here after the tick.
    frame_slot: FrameMailbox,
    /// The PPU skipped its VBL flush; read indices and splits from the
    /// machine instead of the RGBA mailbox.
    gpu_palette: bool,
    next_frame_at: Option<Instant>,
    finished: bool,
}

impl<P> WgpuApp<'_, P>
where
    P: Plugin<NesMcu>,
{
    fn present_frame(&mut self) {
        let Some(presenter) = self.presenter.as_mut() else {
            return;
        };
        if self.gpu_palette {
            let ppu = self.machine.mcu().ppu();
            presenter.present_indices(
                ppu.palette_indices(),
                ppu.color_splits(),
                ppu.final_segment_mask(),
            );
            return;
        }
        let slot = self.frame_slot.borrow();
        if let Some(frame) = slot.as_deref() {
            presenter.present(frame);
        }
    }
}

impl<P> ApplicationHandler for WgpuApp<'_, P>
where
    P: Plugin<NesMcu>,
{
    fn resumed(&mut self, event_loop: &ActiveEventLoop) {
        if self.window.is_some() {
            return;
        }
        let attributes = Window::default_attributes()
            .with_title(self.window_spec.title)
            .with_inner_size(PhysicalSize::new(
                self.window_spec.width,
                self.window_spec.height,
            ))
            .with_min_inner_size(PhysicalSize::new(
                self.window_spec.width,
                self.window_spec.height,
            ))
            .with_max_inner_size(PhysicalSize::new(
                self.window_spec.width,
                self.window_spec.height,
            ));
        let window = match event_loop.create_window(attributes) {
            Ok(window) => Arc::new(window),
            Err(error) => {
                eprintln!("failed to create wgpu window: {error}");
                event_loop.exit();
                return;
            }
        };
        match Presenter::new(window.clone()) {
            Ok(presenter) => {
                if self.gpu_palette {
                    presenter.upload_palette(&palette_table(self.machine.mcu().ppu()));
                }
                self.presenter = Some(presenter);
                self.window = Some(window);
                self.next_frame_at = None;
                event_loop.set_control_flow(ControlFlow::Poll);
            }
            Err(error) => {
                eprintln!("{error}");
                event_loop.exit();
            }
        }
    }

    fn suspended(&mut self, _event_loop: &ActiveEventLoop) {
        // Mobile-style suspension invalidates the surface; recreate on the
        // next resume. Desktop never emits this.
        self.presenter = None;
        self.window = None;
        self.next_frame_at = None;
    }

    fn window_event(
        &mut self,
        event_loop: &ActiveEventLoop,
        _window_id: WindowId,
        event: WindowEvent,
    ) {
        match event {
            WindowEvent::CloseRequested => {
                // Same exit path as a quit action: the driver sees the
                // action and finishes on the next tick.
                self.driver.push_action(Action::Quit);
                self.next_frame_at = None;
                event_loop.set_control_flow(ControlFlow::Poll);
            }
            WindowEvent::Destroyed => {
                self.finished = true;
                event_loop.exit();
            }
            WindowEvent::Resized(size) => {
                if let Some(presenter) = self.presenter.as_mut() {
                    presenter.resize(size);
                }
            }
            WindowEvent::KeyboardInput { event, .. } => {
                let PhysicalKey::Code(code) = event.physical_key else {
                    return;
                };
                let action = match event.state {
                    winit::event::ElementState::Pressed => input::keydown(code, event.repeat),
                    winit::event::ElementState::Released => input::keyup(code),
                };
                if let Some(action) = action {
                    self.driver.push_action(action);
                }
            }
            _ => {}
        }
    }

    fn about_to_wait(&mut self, event_loop: &ActiveEventLoop) {
        if self.finished {
            event_loop.exit();
            return;
        }
        if self.presenter.is_none() {
            return;
        }
        // Winit may call `about_to_wait` for unrelated wakeups: only tick when
        // the pacing deadline has actually arrived.
        if let Some(deadline) = self.next_frame_at
            && Instant::now() < deadline
        {
            event_loop.set_control_flow(ControlFlow::WaitUntil(deadline));
            return;
        }
        let frame_start = Instant::now();
        match self.driver.tick(
            frame_start,
            self.machine,
            self.render,
            self.audio,
            self.state_path,
        ) {
            FrameOutcome::Finished => {
                self.finished = true;
                event_loop.exit();
            }
            FrameOutcome::Continue(pacing) => {
                self.present_frame();
                if pacing.throttle {
                    self.next_frame_at = Some(pacing.deadline);
                    event_loop.set_control_flow(ControlFlow::WaitUntil(pacing.deadline));
                } else {
                    self.next_frame_at = None;
                    event_loop.set_control_flow(ControlFlow::Poll);
                }
            }
        }
    }
}
