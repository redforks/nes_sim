//! Shared winit front end for the windowed video sinks.
//!
//! winit owns the main thread and turns native window/key events into the
//! shared [`Action`] vocabulary; each sink supplies only a
//! [`WindowPresenter`]. The driver returns the same
//! [`Pacing`](crate::frame_driver::Pacing) decision the windowless run loop
//! uses; here it maps to `ControlFlow::WaitUntil` (throttled) or
//! `ControlFlow::Poll` (unthrottled) instead of a sleeper.

use crate::audio::NesAudioDriver;
use crate::frame_driver::{Action, FrameDriver, FrameOutcome};
#[cfg(feature = "gamepad")]
use crate::gamepad::Gamepads;
use crate::input;
use crate::render::NesRender;
use crate::video::{FrameMailbox, WindowSpec};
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

/// A windowed video sink driven by [`run_window_loop`].
pub(crate) trait WindowPresenter: Sized {
    /// Build the presenter for the window created in winit's `resumed`.
    fn new(window: Arc<Window>) -> anyhow::Result<Self>;

    /// A new window size, in physical pixels.
    fn resize(&mut self, size: PhysicalSize<u32>);

    /// Present one logical 1x RGBA frame (if the driver produced one) for a
    /// tick whose pacing decision was `throttled`.
    fn present(&mut self, frame: Option<&[u8]>, throttled: bool);
}

/// Run a windowed front end until the driver finishes (window close, quit
/// hotkey, movie end or trim). Returns after the event loop exits.
pub(crate) fn run_window_loop<P, W>(
    machine: &mut NesMachine<P>,
    render: &mut NesRender,
    audio: &mut NesAudioDriver,
    driver: &mut FrameDriver,
    state_path: Option<&Path>,
    window: WindowSpec,
) -> anyhow::Result<()>
where
    P: Plugin<NesMcu>,
    W: WindowPresenter,
{
    let event_loop = EventLoop::new()?;
    let frame_slot = FrameMailbox::default();
    render.set_window_frame_sink(frame_slot.clone());
    let mut app = WindowApp::<P, W> {
        window: None,
        presenter: None,
        driver,
        machine,
        render,
        audio,
        state_path,
        window_spec: window,
        frame_slot,
        next_frame_at: None,
        finished: false,
        #[cfg(feature = "gamepad")]
        gamepads: Gamepads::open(),
    };
    event_loop.run_app(&mut app)?;
    Ok(())
}

struct WindowApp<'a, P, W>
where
    P: Plugin<NesMcu>,
    W: WindowPresenter,
{
    window: Option<Arc<Window>>,
    presenter: Option<W>,
    driver: &'a mut FrameDriver,
    machine: &'a mut NesMachine<P>,
    render: &'a mut NesRender,
    audio: &'a mut NesAudioDriver,
    state_path: Option<&'a Path>,
    window_spec: WindowSpec,
    /// Filled by `NesRender` each frame and consumed here after the tick.
    frame_slot: FrameMailbox,
    next_frame_at: Option<Instant>,
    finished: bool,
    #[cfg(feature = "gamepad")]
    gamepads: Option<Gamepads>,
}

impl<P, W> WindowApp<'_, P, W>
where
    P: Plugin<NesMcu>,
    W: WindowPresenter,
{
    fn present_frame(&mut self, throttled: bool) {
        let Some(presenter) = self.presenter.as_mut() else {
            return;
        };
        let slot = self.frame_slot.borrow();
        presenter.present(slot.as_deref(), throttled);
    }
}

impl<P, W> ApplicationHandler for WindowApp<'_, P, W>
where
    P: Plugin<NesMcu>,
    W: WindowPresenter,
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
                log::error!("failed to create window: {error}");
                event_loop.exit();
                return;
            }
        };
        match W::new(window.clone()) {
            Ok(presenter) => {
                self.presenter = Some(presenter);
                self.window = Some(window);
                self.next_frame_at = None;
                event_loop.set_control_flow(ControlFlow::Poll);
            }
            Err(error) => {
                log::error!("{error}");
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
        #[cfg(feature = "gamepad")]
        if let Some(gamepads) = self.gamepads.as_mut() {
            gamepads.poll_into(self.driver);
        }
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
                self.present_frame(pacing.throttle);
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
