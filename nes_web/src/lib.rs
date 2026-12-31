#![cfg(target_arch = "wasm32")]

use log::{debug, info};
use nes_core::EmptyPlugin;
use nes_core::ines::INesFile;
use nes_core::nes::controller::Button;
use nes_core::nes_machine::NesMachine;
use nes_core::timing::FRAME_DURATION;
use std::panic;
use wasm_bindgen::JsCast;
use wasm_bindgen::prelude::*;
use web_sys::{CanvasRenderingContext2d, HtmlCanvasElement, window};

mod canvas_render;
mod drivers;

use canvas_render::CanvasRender;
use drivers::apu::WebAudioDriver;

#[wasm_bindgen]
pub struct Machine {
    inner: NesMachine<nes_core::EmptyPlugin<nes_core::nes::NesMcu>>,
    render: CanvasRender,
    audio: WebAudioDriver,
}

#[wasm_bindgen]
pub fn new_machine(canvas_id: &str, ines: Vec<u8>) -> Result<Machine, JsValue> {
    debug!("new_machine");
    let ines = INesFile::new(ines)
        .map_err(|err| JsValue::from_str(&format!("invalid iNES ROM: {err}")))?;

    let ctx = get_canvas_context(canvas_id);
    let render = CanvasRender::new(ctx, 256, 240);
    let audio = WebAudioDriver::new()?;
    // Build the machine at the AudioContext's actual rate (48 kHz on the
    // web sink): the worklet plays the samples it receives 1:1, so a core
    // left on the 44.1 kHz default would be pitch-shifted by the context.
    let machine = NesMachine::new_with_sample_rate(&ines, EmptyPlugin::new(), audio.sample_rate());

    Ok(Machine {
        inner: machine,
        render,
        audio,
    })
}

/// Wall-clock duration of one NTSC frame in milliseconds, so the browser
/// loop paces emulation from the same constant as the desktop front ends.
#[wasm_bindgen]
pub fn frame_duration_ms() -> f64 {
    FRAME_DURATION.as_secs_f64() * 1000.0
}

#[wasm_bindgen]
impl Machine {
    pub fn process_frame(&mut self) {
        let output = self.inner.process_frame();
        self.render.present_frame_bytes(output.frame);
        self.audio.push_samples(output.audio);
        self.audio.flush_frame();
    }

    /// Front-panel RESET button: execution restarts, state persists.
    pub fn reset(&mut self) {
        self.inner.soft_reset();
    }

    /// Power cycle: RAM cleared, cartridge rebuilt, clock restarted.
    pub fn hard_reset(&mut self) {
        self.inner.hard_reset();
    }

    /// Explicit RESET-button reset (same as [`Self::reset`]).
    pub fn soft_reset(&mut self) {
        self.inner.soft_reset();
    }

    /// NOTE (ticket #144): the pre-owned-buffer `press_button` /
    /// `release_button` names were intentionally renamed to
    /// `press_controller_a` / `release_controller_a` to match the
    /// [`NesMachine`] API — a compile fix, not a behavior change.
    pub fn key_down(&mut self, key: &str) {
        if let Some(button) = map_key_to_button(key) {
            self.inner.press_controller_a(button);
        }
    }

    pub fn key_up(&mut self, key: &str) {
        if let Some(button) = map_key_to_button(key) {
            self.inner.release_controller_a(button);
        }
    }
}

fn get_canvas_context(canvas_id: &str) -> CanvasRenderingContext2d {
    let window = window().unwrap();
    let document = window.document().unwrap();
    let canvas: HtmlCanvasElement = document
        .get_element_by_id(canvas_id)
        .unwrap()
        .dyn_into()
        .unwrap();
    canvas
        .get_context("2d")
        .unwrap()
        .unwrap()
        .dyn_into()
        .unwrap()
}

fn map_key_to_button(key: &str) -> Option<Button> {
    match key {
        "ArrowUp" => Some(Button::Up),
        "ArrowDown" => Some(Button::Down),
        "ArrowLeft" => Some(Button::Left),
        "ArrowRight" => Some(Button::Right),
        "KeyZ" => Some(Button::A),
        "KeyX" => Some(Button::B),
        "Space" => Some(Button::Select),
        "Enter" => Some(Button::Start),
        _ => None,
    }
}

#[wasm_bindgen]
pub fn init() {
    panic::set_hook(Box::new(console_error_panic_hook::hook));
    console_log::init_with_level(log::Level::Info).unwrap();
    info!("log inited");
}
