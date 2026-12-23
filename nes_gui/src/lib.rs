//! eframe front end for the NES emulator.
//!
//! The crate is the GUI shell around [`nes_core`]: it owns the window, the
//! File and Control menus, ROM loading, per-port input translation and frame
//! presentation. All emulation policy stays in `nes_core`; this crate only
//! drives it.

mod audio;
mod config;
mod font;
mod gamepad;
mod hotkeys;
mod idle;
mod input;
mod language;
mod monitor;
mod palette;
mod recent;
mod rewind;
mod rewind_settings;
mod routing;
#[cfg(test)]
mod test_support;
mod video_filter;
mod zoom;

// Catalogs live under the crate root and are embedded at compile time; English
// is the fallback for any key a translation is missing.
rust_i18n::i18n!("locales", fallback = "en");

use rust_i18n::t;

use std::path::Path;
use std::time::{Duration, Instant};

use eframe::App;
use eframe::egui::{
    self, CentralPanel, Color32, ColorImage, Image, MenuBar, Panel, TextureHandle, TextureOptions,
    Ui, ViewportCommand,
};
use eframe::{egui_wgpu, wgpu};
use nes_audio::{AudioOutput, CpalAudioSink, MAX_STEREO_WIDTH, MIN_STEREO_WIDTH};
use nes_core::{
    EmptyPlugin, ExecuteResult,
    ines::INesFile,
    nes::NesMcu,
    nes::apu::ApuTraceChannel,
    nes::controller::Button,
    nes::ppu::palette::ColorTheme,
    nes_machine::NesMachine,
    snapshot::{load_state_json, save_state_json},
};

use audio::{AudioConfig, OFFERED_SAMPLE_RATES, PlaybackMode};
use font::{FontConfig, FontWindow};
use gamepad::{ConnectedPad, Gamepads};
use hotkeys::{
    Hotkey, HotkeyCaptureResult, HotkeyCommand, HotkeysConfig, captured_hotkey, dispatch,
};
use idle::{IdleGuard, SystemInhibitor, should_inhibit};
use input::{
    BUTTONS, BindingTarget, CaptureResult, InputConfig, PadEdge, PadPin, PadPort, PadPresses,
    PadStatus, PadUuid, TURBO_BUTTONS, TurboEdge, TurboState, captured_key, captured_pad_button,
    gamepad_button_name, pad_status, turbo_index,
};
use language::{Language, LanguageConfig};
use monitor::{ApuMonitor, MinMax, decimate, format_extreme};
use palette::{AttributionDialog, BuiltinPalette, PaletteError, PaletteSelection, PaletteState};
use recent::RecentRoms;
use rewind::{
    CAPTURE_INTERVAL_FRAMES, DEFAULT_DEPTH_SECONDS, RewindBuffer, RewindCommand, RewindEntry,
    RewindExit, RewindInput,
};
use rewind_settings::{MAX_DEPTH_SECONDS, MIN_DEPTH_SECONDS, RewindCaptureResult, RewindConfig};
use routing::HeldKeys;
use video_filter::{VideoFilter, VideoFilterConfig};
use zoom::{Zoom, ZoomConfig};

/// Width of the NES visible frame in pixels.
const FRAME_WIDTH: usize = 256;
/// Height of the NES visible frame in pixels.
const FRAME_HEIGHT: usize = 240;
/// One NTSC PPU frame: 89,342 dots at 5,369,318 Hz (~60.0988 Hz). Pacing at
/// this rate keeps the APU's sample production matched to the frame cadence
/// at whatever APU Sample Rate the machine was built at (the core default is
/// 44 100 Hz; the GUI player may choose another), so the live audio queue
/// neither drains nor overflows.
const FRAME_DURATION: Duration = Duration::from_nanos(16_639_357);
/// Height of one APU Monitor graph, in pixels.
const MONITOR_GRAPH_HEIGHT: f32 = 70.0;
/// A fixed Window Zoom may miss the fit by one window-system rounding step.
/// Drawing a hair past the edge is invisible; capping would make every fixed
/// level permanently short.
const ZOOM_ROUNDING_SLACK: f32 = 1.0;

/// Converts egui's irregular repaint cadence into the NES frame cadence.
///
/// One repaint is not one emulated frame: egui repaints on input events and at
/// the display rate, neither of which is the NES rate. Stepping only when a
/// wall-clock deadline is due keeps audio production matched to the device
/// consuming it, and the bounded catch-up keeps a slow pass from spiralling.
struct FramePacer {
    next: Instant,
}

impl FramePacer {
    /// Frames one late repaint may run, so a slow pass catches up without a
    /// long burst.
    const MAX_CATCH_UP: u32 = 3;
    /// Behind by more than this (window drag, debugger): resync instead of
    /// replaying the gap.
    const MAX_LAG: Duration = Duration::from_millis(250);

    fn new(now: Instant) -> Self {
        Self { next: now }
    }

    /// Advance the deadline to `now` and return how many frames are due.
    fn steps(&mut self, now: Instant) -> u32 {
        let mut steps = 0;
        while now >= self.next && steps < Self::MAX_CATCH_UP {
            self.next += FRAME_DURATION;
            steps += 1;
        }
        if now.saturating_duration_since(self.next) > Self::MAX_LAG {
            self.next = now;
        }
        steps
    }

    /// Time until the next frame is due; zero when one already is.
    fn time_until_next(&self, now: Instant) -> Duration {
        self.next.saturating_duration_since(now)
    }
}

/// The machine this front end drives: `nes_core` with no plugin.
type NesGuiMachine = NesMachine<EmptyPlugin<NesMcu>>;

/// Read and parse a `.nes` ROM.
///
/// This duplicates `nescli`'s binary-internal wrapper (it is not
/// importable). IO errors keep the OS error display; every parse failure
/// reads `invalid iNES header`.
fn load_ines_file(path: &Path) -> Result<INesFile, String> {
    let bytes = std::fs::read(path).map_err(|err| err.to_string())?;
    INesFile::new(bytes).map_err(|err| err.to_string())
}

/// The menu label for a ROM path: its file name, or the whole path when it
/// has no final component.
fn rom_display_name(path: &Path) -> String {
    path.file_name()
        .map(|name| name.to_string_lossy().into_owned())
        .unwrap_or_else(|| path.display().to_string())
}

/// What the file dialog produced this pass.
enum LoadInput {
    /// The dialog was cancelled (or failed to open): change nothing.
    Cancelled,
    /// A file was picked; `file_name` is the display name component.
    Chosen {
        file_name: String,
        rom: Result<INesFile, String>,
    },
}

/// Why a running machine froze.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Halt {
    /// The CPU hit an invalid instruction (`ExecuteResult::Halt`).
    InvalidInstruction,
    /// The machine returned `ExecuteResult::Stop(code)`.
    Stopped(u8),
}

impl Halt {
    /// The exact status text for this halt reason.
    fn status_text(self) -> String {
        match self {
            Self::InvalidInstruction => t!("status.halted_invalid_instruction").to_string(),
            Self::Stopped(code) => t!("status.stopped_with_code", code = code).to_string(),
        }
    }
}

/// A menu button that shows its command's shortcut hint, if bound. The hint
/// still renders on a disabled item, so a reset explains why it does nothing
/// with no ROM loaded.
fn command_button(ui: &mut Ui, label: &str, hint: Option<String>, enabled: bool) -> egui::Response {
    let mut button = egui::Button::new(label);
    if let Some(hint) = hint {
        button = button.shortcut_text(hint);
    }
    ui.add_enabled(enabled, button)
}

/// The GUI's load slot: nothing loaded, or a running machine with its frame
/// texture. `message` overrides the derived status line (load errors); `halt`
/// records why a machine stopped stepping.
enum LoadState {
    Empty {
        message: Option<StatusMessage>,
    },
    Running {
        machine: Box<NesGuiMachine>,
        /// The ROM the machine was built from. Kept so a live APU Sample Rate
        /// change can rebuild the machine at the new rate exactly as a ROM
        /// load would, without re-reading the file.
        rom: Box<INesFile>,
        texture: TextureHandle,
        /// The latest RGBA frame, kept for the wgpu passthrough's own texture:
        /// the egui texture above stays the fallback path.
        frame_rgba: Vec<u8>,
        file_name: String,
        /// Overrides the derived status line (load errors).
        message: Option<StatusMessage>,
        /// A `Stop`/`Halt` result froze the machine: keep the last frame,
        /// stop stepping and stop requesting repaints until another ROM is
        /// loaded.
        halt: Option<Halt>,
        /// The rolling Rewind Buffer and Rewind Mode cursor. Scoped to this
        /// machine: a new machine starts empty, and resets clear it.
        rewind: RewindBuffer,
    },
}

/// A status-line override kept as its cause, not as rendered text, so a live
/// language switch retranslates it.
#[derive(Debug, Clone, PartialEq, Eq)]
enum StatusMessage {
    /// A ROM failed to load; the payload is the raw load error.
    LoadFailed(String),
    /// The machine stopped with nothing loaded; the halt text is the status.
    Halted(Halt),
}

impl StatusMessage {
    /// The current-language text.
    fn text(&self) -> String {
        match self {
            Self::LoadFailed(error) => t!("status.failed_to_load", error = error).to_string(),
            Self::Halted(halt) => halt.status_text(),
        }
    }

    /// The failure text this message reports, if it reports one. Both
    /// variants are failures: a load error and a halt.
    fn failure_text(&self) -> Option<String> {
        match self {
            Self::LoadFailed(_) | Self::Halted(_) => Some(self.text()),
        }
    }
}

/// Append the palette-unavailable reason to a status line, in the same shape
/// as the audio-error suffix. No recorded error leaves the line untouched.
fn palette_status(base: String, error: Option<&PaletteError>) -> String {
    match error {
        Some(error) => t!(
            "status.with_error",
            base = base,
            error = t!("status.palette_unavailable", error = error.reason())
        )
        .to_string(),
        None => base,
    }
}

/// The status text to draw over the bottom of a fullscreen picture, if any.
/// Fullscreen hides the status bar, but a failure must still explain a frozen
/// game: keep the failure text alone. A normal readout, the audio-unavailable
/// reason and the Turbo suffix never overlay, and nothing does outside
/// fullscreen.
fn fullscreen_overlay(fullscreen: bool, line: &str, failure: Option<&str>) -> Option<String> {
    if !fullscreen {
        return None;
    }
    let failure = failure?;
    // Only the failure survives: the bar's line may append an audio reason or
    // a Turbo suffix, and neither belongs on the clean picture.
    line.starts_with(failure).then(|| failure.to_owned())
}

/// One kind of reset offered by the Control menu.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum ResetKind {
    /// Power cycle (`NesMachine::hard_reset`).
    Hard,
    /// Front-panel RESET (`NesMachine::soft_reset`).
    Soft,
}

/// Apply a Control-menu reset to both the machine and the monitor history.
///
/// A hard reset is a power cycle: the core tap clears and the GUI mixed ring
/// must not keep older samples. A soft reset keeps the debug history on both
/// sides, so channel behavior across the reset stays visible.
fn reset_machine_and_monitor(load: &mut LoadState, monitor: &mut ApuMonitor, kind: ResetKind) {
    load.apply_reset(kind);
    if kind == ResetKind::Hard {
        monitor.clear_history();
    }
}

/// Hand the active Video Palette to a freshly loaded machine. The load path
/// and its test share this, so the test exercises the real wiring.
fn apply_active_palette(load: &mut LoadState, palette: &PaletteState) {
    load.set_color_theme(palette.theme());
}

/// Apply the monitor's open/freeze state to the running machine's core tap.
///
/// The monitor owns the checkbox state; this is the one place it reaches the
/// APU. Both directions are idempotent, so callers run it every pass:
/// enabling keeps the rolling history, disabling clears it.
fn sync_apu_trace(load: &mut LoadState, monitor: &ApuMonitor) {
    let enabled = monitor.is_open();
    if let LoadState::Running { machine, .. } = load {
        if enabled {
            machine.mcu_mut().enable_apu_trace();
            machine.mcu_mut().set_apu_trace_frozen(monitor.is_frozen());
        } else {
            machine.mcu_mut().disable_apu_trace();
        }
    }
}

/// Upload one RGBA frame into the GUI's frame texture and keep the bytes for
/// the wgpu passthrough, which owns its own texture.
fn set_frame_texture(texture: &mut TextureHandle, frame_rgba: &mut Vec<u8>, rgba: &[u8]) {
    let image = ColorImage::from_rgba_unmultiplied([FRAME_WIDTH, FRAME_HEIGHT], rgba);
    texture.set(image, TextureOptions::NEAREST);
    frame_rgba.clear();
    frame_rgba.extend_from_slice(rgba);
}

/// A black frame matching the initial egui texture, so the passthrough
/// samples opaque black before the first emulated frame arrives.
fn black_frame_rgba() -> Vec<u8> {
    Color32::BLACK.to_array().repeat(FRAME_WIDTH * FRAME_HEIGHT)
}

/// True for target formats whose writes are sRGB-encoded: the fragment shader
/// then decodes the gamma frame to linear and the hardware re-encodes it.
fn is_srgb(format: wgpu::TextureFormat) -> bool {
    matches!(
        format,
        wgpu::TextureFormat::Bgra8UnormSrgb | wgpu::TextureFormat::Rgba8UnormSrgb
    )
}

/// The GPU resources for the NES frame, owned by egui-wgpu's callback
/// resources because [`egui_wgpu::CallbackTrait::paint`] never sees the
/// `Renderer`.
struct FrameGpu {
    texture: wgpu::Texture,
    bind_group: wgpu::BindGroup,
    passthrough: wgpu::RenderPipeline,
    crt_lite: wgpu::RenderPipeline,
    scanlines: wgpu::RenderPipeline,
    crt_arcade: wgpu::RenderPipeline,
    lcd_grid: wgpu::RenderPipeline,
    scale2x: wgpu::RenderPipeline,
    super_eagle: wgpu::RenderPipeline,
    hq2x: wgpu::RenderPipeline,
    xbr: wgpu::RenderPipeline,
    two_x_sai: wgpu::RenderPipeline,
}

impl FrameGpu {
    /// Build every filter pipeline for the window's target format, or `None`
    /// when wgpu rejects them: the caller then keeps the plain egui image. The
    /// single sample matches eframe's default `NativeOptions` (no MSAA).
    fn new(device: &wgpu::Device, target_format: wgpu::TextureFormat) -> Option<Self> {
        Self::from_shader(device, target_format, include_str!("frame.wgsl"))
    }

    /// [`Self::new`] with the shader injected, so a test can force a failure.
    fn from_shader(
        device: &wgpu::Device,
        target_format: wgpu::TextureFormat,
        source: &str,
    ) -> Option<Self> {
        // A validation error is reported to the error scope instead of
        // panicking, so a broken shader degrades to the plain frame.
        let error_scope = device.push_error_scope(wgpu::ErrorFilter::Validation);
        let shader = device.create_shader_module(wgpu::ShaderModuleDescriptor {
            label: Some("nes frame shader"),
            source: wgpu::ShaderSource::Wgsl(source.into()),
        });
        let bind_group_layout = device.create_bind_group_layout(&wgpu::BindGroupLayoutDescriptor {
            label: Some("nes frame bind group layout"),
            entries: &[
                wgpu::BindGroupLayoutEntry {
                    binding: 0,
                    visibility: wgpu::ShaderStages::FRAGMENT,
                    ty: wgpu::BindingType::Texture {
                        sample_type: wgpu::TextureSampleType::Float { filterable: true },
                        view_dimension: wgpu::TextureViewDimension::D2,
                        multisampled: false,
                    },
                    count: None,
                },
                wgpu::BindGroupLayoutEntry {
                    binding: 1,
                    visibility: wgpu::ShaderStages::FRAGMENT,
                    ty: wgpu::BindingType::Sampler(wgpu::SamplerBindingType::Filtering),
                    count: None,
                },
            ],
        });
        let texture = device.create_texture(&wgpu::TextureDescriptor {
            label: Some("nes frame texture"),
            size: wgpu::Extent3d {
                width: FRAME_WIDTH as u32,
                height: FRAME_HEIGHT as u32,
                depth_or_array_layers: 1,
            },
            mip_level_count: 1,
            sample_count: 1,
            dimension: wgpu::TextureDimension::D2,
            format: wgpu::TextureFormat::Rgba8Unorm,
            usage: wgpu::TextureUsages::TEXTURE_BINDING | wgpu::TextureUsages::COPY_DST,
            view_formats: &[],
        });
        let view = texture.create_view(&wgpu::TextureViewDescriptor::default());
        let sampler = device.create_sampler(&wgpu::SamplerDescriptor {
            label: Some("nes frame nearest sampler"),
            mag_filter: wgpu::FilterMode::Nearest,
            min_filter: wgpu::FilterMode::Nearest,
            mipmap_filter: wgpu::MipmapFilterMode::Nearest,
            ..Default::default()
        });
        let bind_group = device.create_bind_group(&wgpu::BindGroupDescriptor {
            label: Some("nes frame bind group"),
            layout: &bind_group_layout,
            entries: &[
                wgpu::BindGroupEntry {
                    binding: 0,
                    resource: wgpu::BindingResource::TextureView(&view),
                },
                wgpu::BindGroupEntry {
                    binding: 1,
                    resource: wgpu::BindingResource::Sampler(&sampler),
                },
            ],
        });
        let pipeline_layout = device.create_pipeline_layout(&wgpu::PipelineLayoutDescriptor {
            label: Some("nes frame pipeline layout"),
            bind_group_layouts: &[Some(&bind_group_layout)],
            immediate_size: 0,
        });
        let passthrough = Self::pipeline(
            device,
            &shader,
            &pipeline_layout,
            target_format,
            "nes frame passthrough pipeline",
            if is_srgb(target_format) {
                "fs_main_srgb"
            } else {
                "fs_main"
            },
        );
        let crt_lite = Self::pipeline(
            device,
            &shader,
            &pipeline_layout,
            target_format,
            "nes frame CRT-lite pipeline",
            if is_srgb(target_format) {
                "fs_crt_lite_srgb"
            } else {
                "fs_crt_lite"
            },
        );
        let scanlines = Self::pipeline(
            device,
            &shader,
            &pipeline_layout,
            target_format,
            "nes frame scanlines pipeline",
            if is_srgb(target_format) {
                "fs_scanlines_srgb"
            } else {
                "fs_scanlines"
            },
        );
        let crt_arcade = Self::pipeline(
            device,
            &shader,
            &pipeline_layout,
            target_format,
            "nes frame CRT-arcade pipeline",
            if is_srgb(target_format) {
                "fs_crt_arcade_srgb"
            } else {
                "fs_crt_arcade"
            },
        );
        let lcd_grid = Self::pipeline(
            device,
            &shader,
            &pipeline_layout,
            target_format,
            "nes frame LCD-grid pipeline",
            if is_srgb(target_format) {
                "fs_lcd_grid_srgb"
            } else {
                "fs_lcd_grid"
            },
        );
        let scale2x = Self::pipeline(
            device,
            &shader,
            &pipeline_layout,
            target_format,
            "nes frame Scale2x pipeline",
            if is_srgb(target_format) {
                "fs_scale2x_srgb"
            } else {
                "fs_scale2x"
            },
        );
        let super_eagle = Self::pipeline(
            device,
            &shader,
            &pipeline_layout,
            target_format,
            "nes frame Super Eagle pipeline",
            if is_srgb(target_format) {
                "fs_super_eagle_srgb"
            } else {
                "fs_super_eagle"
            },
        );
        let hq2x = Self::pipeline(
            device,
            &shader,
            &pipeline_layout,
            target_format,
            "nes frame HQ2x pipeline",
            if is_srgb(target_format) {
                "fs_hq2x_srgb"
            } else {
                "fs_hq2x"
            },
        );
        let xbr = Self::pipeline(
            device,
            &shader,
            &pipeline_layout,
            target_format,
            "nes frame xBR pipeline",
            if is_srgb(target_format) {
                "fs_xbr_srgb"
            } else {
                "fs_xbr"
            },
        );
        let two_x_sai = Self::pipeline(
            device,
            &shader,
            &pipeline_layout,
            target_format,
            "nes frame 2xSaI pipeline",
            if is_srgb(target_format) {
                "fs_2xsai_srgb"
            } else {
                "fs_2xsai"
            },
        );
        if let Some(error) = pollster::block_on(error_scope.pop()) {
            log::warn!("Video Filter pipeline unavailable ({error}); using the plain frame");
            return None;
        }
        Some(Self {
            texture,
            bind_group,
            passthrough,
            crt_lite,
            scanlines,
            crt_arcade,
            lcd_grid,
            scale2x,
            super_eagle,
            hq2x,
            xbr,
            two_x_sai,
        })
    }

    /// The pipeline for one Filter Selection.
    fn pipeline_for(&self, filter: VideoFilter) -> &wgpu::RenderPipeline {
        match filter {
            VideoFilter::Off => &self.passthrough,
            VideoFilter::CrtLite => &self.crt_lite,
            VideoFilter::Scanlines => &self.scanlines,
            VideoFilter::CrtArcade => &self.crt_arcade,
            VideoFilter::LcdGrid => &self.lcd_grid,
            VideoFilter::Scale2x => &self.scale2x,
            VideoFilter::SuperEagle => &self.super_eagle,
            VideoFilter::Hq2x => &self.hq2x,
            VideoFilter::Xbr => &self.xbr,
            VideoFilter::TwoXSai => &self.two_x_sai,
        }
    }

    /// One fullscreen-triangle pipeline over the shared frame bind group.
    fn pipeline(
        device: &wgpu::Device,
        shader: &wgpu::ShaderModule,
        pipeline_layout: &wgpu::PipelineLayout,
        target_format: wgpu::TextureFormat,
        label: &str,
        entry_point: &str,
    ) -> wgpu::RenderPipeline {
        device.create_render_pipeline(&wgpu::RenderPipelineDescriptor {
            label: Some(label),
            layout: Some(pipeline_layout),
            vertex: wgpu::VertexState {
                module: shader,
                entry_point: Some("vs_main"),
                compilation_options: wgpu::PipelineCompilationOptions::default(),
                buffers: &[],
            },
            primitive: wgpu::PrimitiveState {
                topology: wgpu::PrimitiveTopology::TriangleList,
                ..Default::default()
            },
            depth_stencil: None,
            multisample: wgpu::MultisampleState::default(),
            fragment: Some(wgpu::FragmentState {
                module: shader,
                entry_point: Some(entry_point),
                compilation_options: wgpu::PipelineCompilationOptions::default(),
                targets: &[Some(wgpu::ColorTargetState {
                    format: target_format,
                    blend: Some(wgpu::BlendState::REPLACE),
                    write_mask: wgpu::ColorWrites::ALL,
                })],
            }),
            multiview_mask: None,
            cache: None,
        })
    }

    /// Copy the latest RGBA frame into the owned texture. Called in the UI pass
    /// before the callback is painted, so this same pass samples it.
    fn upload(&self, queue: &wgpu::Queue, rgba: &[u8]) {
        queue.write_texture(
            wgpu::TexelCopyTextureInfo {
                texture: &self.texture,
                mip_level: 0,
                origin: wgpu::Origin3d::ZERO,
                aspect: wgpu::TextureAspect::All,
            },
            rgba,
            wgpu::TexelCopyBufferLayout {
                offset: 0,
                bytes_per_row: Some((FRAME_WIDTH * 4) as u32),
                rows_per_image: Some(FRAME_HEIGHT as u32),
            },
            wgpu::Extent3d {
                width: FRAME_WIDTH as u32,
                height: FRAME_HEIGHT as u32,
                depth_or_array_layers: 1,
            },
        );
    }
}

/// The frame paint callback: draw the owned frame texture over its rect with
/// the selected Video Filter. It carries no geometry: egui sets the viewport
/// to the callback rect.
struct FrameCallback {
    filter: VideoFilter,
}

impl egui_wgpu::CallbackTrait for FrameCallback {
    fn paint(
        &self,
        _info: egui::PaintCallbackInfo,
        render_pass: &mut wgpu::RenderPass<'static>,
        callback_resources: &egui_wgpu::CallbackResources,
    ) {
        let Some(gpu) = callback_resources.get::<FrameGpu>() else {
            return;
        };
        render_pass.set_pipeline(gpu.pipeline_for(self.filter));
        render_pass.set_bind_group(0, &gpu.bind_group, &[]);
        render_pass.draw(0..3, 0..1);
    }
}

/// A release edge for every NES button on both ports: used when Rewind Mode
/// starts or ends so no button is stranded across the pause or the restore.
fn all_pad_releases() -> impl Iterator<Item = PadEdge> {
    PadPort::ALL.into_iter().flat_map(|port| {
        BUTTONS
            .into_iter()
            .map(move |button| PadEdge::Release(port, button))
    })
}

/// Paint the Rewind Mode overlay near the bottom of the frame: the offset
/// plus the `A Resume` / `B Cancel` hints, and a timeline bar of the buffered
/// range with the cursor marked. The text uses the installed text style, so
/// the Font setting reaches it like every other surface (ADR 0039).
/// Fit the NES frame into `available`, centered on both axes so the leftover
/// space becomes even letterbox bars. Fit uses the largest aspect-preserving
/// fractional scale; a fixed Window Zoom uses `N` physical pixels per NES
/// pixel (converted to egui points), capped at the fit scale so a smaller
/// window shrinks the picture instead of clipping it.
fn frame_rect(available: egui::Rect, zoom: Zoom, pixels_per_point: f32) -> egui::Rect {
    let fit =
        (available.width() / FRAME_WIDTH as f32).min(available.height() / FRAME_HEIGHT as f32);
    let scale = match zoom {
        Zoom::Fit => fit,
        Zoom::Fixed(n) => {
            let fixed = n as f32 / pixels_per_point;
            let fits = fixed * FRAME_WIDTH as f32 <= available.width() + ZOOM_ROUNDING_SLACK
                && fixed * FRAME_HEIGHT as f32 <= available.height() + ZOOM_ROUNDING_SLACK;
            if fits { fixed } else { fit }
        }
    };
    let size = egui::vec2(FRAME_WIDTH as f32 * scale, FRAME_HEIGHT as f32 * scale);
    egui::Rect::from_center_size(available.center(), size)
}

/// Height of the top-edge strip that reveals the floating menu bar.
const MENU_REVEAL_STRIP: f32 = 4.0;

/// Whether the floating menu bar is revealed in fullscreen. A pointer in the
/// top strip or a held Alt/Option reveals it; an open popup or a pointer over
/// the bar keeps it visible until both are gone and the pointer leaves.
fn menu_revealed(
    fullscreen: bool,
    pointer: Option<egui::Pos2>,
    alt_held: bool,
    popup_open: bool,
    bar_rect: Option<egui::Rect>,
) -> bool {
    if !fullscreen {
        return false;
    }
    if popup_open || alt_held {
        return true;
    }
    let Some(pointer) = pointer else {
        return false;
    };
    pointer.y <= MENU_REVEAL_STRIP || bar_rect.is_some_and(|bar| bar.contains(pointer))
}

/// Whether a menu or other memory-tracked popup is open. [`Context::any_popup_open`]
/// only sees popups drawn earlier in the *current* pass, so it reads false at the
/// start of a pass; the reveal and `Escape` decisions need the state carried over
/// from the previous pass, which egui keeps in memory.
fn menu_popup_open(ctx: &egui::Context) -> bool {
    egui::Popup::is_any_open(ctx)
}

/// Whether choosing `zoom` should grow the window to hold it. Fullscreen owns
/// the viewport size, so a fixed level there only changes the picture.
fn queues_zoom_resize(zoom: Zoom, fullscreen: bool) -> bool {
    !fullscreen && zoom.fixed().is_some()
}

/// Whether an `Escape` press this pass should leave fullscreen. It never
/// enters it, and it only leaves when nothing else consumed the press first:
/// the attribution modal closes on `Escape`, a menu popup closes on it, and an
/// open config surface may consume it (see
/// [`ConfigWindowState::consumes_escape`]). An Input or Rewind window that is
/// not capturing does not consume it, so `Escape` still leaves fullscreen.
fn escape_leaves_fullscreen(
    fullscreen: bool,
    attribution_open: bool,
    popup_was_open: bool,
    escape_consumed_by_config: bool,
) -> bool {
    fullscreen && !attribution_open && !popup_was_open && !escape_consumed_by_config
}

/// Remembers the windowed size across a fullscreen excursion so leaving
/// restores it exactly, whether Escape, a hotkey, the menu or the window
/// manager ends it. Fullscreen itself is derived from the viewport; this only
/// carries the size that cannot be.
#[derive(Default)]
struct WindowedSize {
    /// The size captured when fullscreen was entered.
    saved: Option<egui::Vec2>,
    /// The fullscreen flag seen on the previous pass.
    was_fullscreen: bool,
}

impl WindowedSize {
    /// Feed the current fullscreen flag and window size. On a windowed pass it
    /// saves the latest size (so an OS- or window-manager-initiated entry is
    /// covered too) and returns the size to restore exactly once when a
    /// fullscreen excursion just ended. A fullscreen pass changes nothing.
    fn observe(&mut self, fullscreen: bool, current: egui::Vec2) -> Option<egui::Vec2> {
        let left = self.was_fullscreen && !fullscreen;
        self.was_fullscreen = fullscreen;
        if left {
            return self.saved.take();
        }
        if !fullscreen {
            self.saved = Some(current);
        }
        None
    }
}

/// The floating box shared by the Rewind and failure overlays near the
/// bottom of `frame`: it wraps `text` to the frame, draws the translucent
/// background and the text, and hides instead of drawing something clipped
/// when the box cannot fit. `extra_height` reserves room below the text for
/// caller-drawn content.
struct OverlayBox {
    painter: egui::Painter,
    background: egui::Rect,
    padding: egui::Vec2,
    text_size: egui::Vec2,
    width: f32,
}

fn overlay_box(ui: &Ui, frame: egui::Rect, text: &str, extra_height: f32) -> Option<OverlayBox> {
    let font = egui::TextStyle::Body.resolve(ui.style());
    let padding = egui::vec2(12.0, 6.0);
    // A fixed Window Zoom can make the frame smaller than the UI text (1x on
    // a 2x display is 128x120 points). Wrap to the frame and hide rather than
    // draw something clipped or illegible.
    let wrap_width = (frame.width() - padding.x * 2.0).max(0.0);
    if wrap_width <= 0.0 {
        return None;
    }
    let galley = ui
        .painter()
        .layout(text.to_owned(), font, Color32::WHITE, wrap_width);
    let text_size = galley.size();
    let width = text_size.x.max(160.0).min(wrap_width);
    let size = egui::vec2(width, text_size.y + extra_height) + padding * 2.0;
    if size.x > frame.width() || size.y > frame.height() {
        return None;
    }
    let center = egui::pos2(frame.center().x, frame.bottom() - size.y * 0.5 - 12.0);
    let background = egui::Rect::from_center_size(center, size);
    if background.top() < frame.top() {
        return None;
    }
    let painter = ui.painter().clone();
    painter.rect_filled(background, 6.0, Color32::from_black_alpha(180));
    painter.galley(background.min + padding, galley, Color32::WHITE);
    Some(OverlayBox {
        painter,
        background,
        padding,
        text_size,
        width,
    })
}

/// Paint the Rewind Mode overlay near the bottom of the frame: the offset
/// plus the `A Resume` / `B Cancel` hints, and a timeline bar of the buffered
/// range with the cursor marked. The text uses the installed text style, so
/// the Font setting reaches it like every other surface (ADR 0039).
fn draw_rewind_overlay(ui: &Ui, frame: egui::Rect, text: &str, timeline: f32) {
    let bar_height = 4.0;
    let gap = 6.0;
    let Some(overlay) = overlay_box(ui, frame, text, gap + bar_height) else {
        return;
    };

    // The track spans the buffered range (oldest left, newest right); the
    // filled part is how far back the cursor sits.
    let bar = egui::Rect::from_min_size(
        egui::pos2(
            overlay.background.min.x + overlay.padding.x,
            overlay.background.min.y + overlay.padding.y + overlay.text_size.y + gap,
        ),
        egui::vec2(overlay.width, bar_height),
    );
    let radius = bar_height * 0.5;
    overlay
        .painter
        .rect_filled(bar, radius, Color32::from_white_alpha(60));
    let position = timeline.clamp(0.0, 1.0);
    overlay.painter.rect_filled(
        egui::Rect::from_min_max(
            bar.min,
            egui::pos2(bar.min.x + bar.width() * position, bar.max.y),
        ),
        radius,
        Color32::WHITE,
    );
}

/// Paint the failure status over the bottom of a fullscreen picture: the
/// status bar is hidden, but a halt, stop or load failure must not be silent.
/// The box matches the Rewind overlay's so it stays legible on any palette.
fn draw_status_overlay(ui: &Ui, frame: egui::Rect, text: &str) {
    let _ = overlay_box(ui, frame, text, 0.0);
}

impl LoadState {
    /// Install a Video Palette on the running machine. A no-op with nothing
    /// loaded: a machine built later receives the active palette after
    /// construction.
    fn set_color_theme(&mut self, theme: ColorTheme) {
        if let Self::Running { machine, .. } = self {
            machine.set_color_theme(theme);
        }
    }

    /// Turn the core's Stereo APU Mix on or off for the running machine. A
    /// no-op with nothing loaded: a machine built later receives the setting
    /// after construction.
    fn set_stereo_mix(&mut self, enabled: bool) {
        if let Self::Running { machine, .. } = self {
            machine.set_stereo_mix(enabled);
        }
    }

    /// Apply a Control-menu reset to the running machine and clear any halt,
    /// so stepping and repaints resume. A no-op with nothing loaded.
    fn apply_reset(&mut self, kind: ResetKind) {
        let Self::Running {
            machine,
            halt,
            rewind,
            ..
        } = self
        else {
            return;
        };
        match kind {
            ResetKind::Hard => machine.hard_reset(),
            ResetKind::Soft => machine.soft_reset(),
        }
        *halt = None;
        rewind.clear();
    }

    /// Resize the running Rewind Buffer to the capacity a depth implies,
    /// trimming the oldest entries. A no-op with nothing loaded.
    fn set_rewind_depth(&mut self, depth_seconds: u32) {
        let active = if let Self::Running { rewind, .. } = self {
            rewind.set_capacity(rewind::capacity_for_depth(depth_seconds));
            rewind.is_active()
        } else {
            false
        };
        // Trimming may have moved the cursor: keep the preview in step.
        if active {
            self.show_rewind_preview();
        }
    }

    /// Drop the running Rewind Buffer and leave Rewind Mode. A no-op with
    /// nothing loaded.
    fn clear_rewind(&mut self) {
        if let Self::Running { rewind, .. } = self {
            rewind.clear();
        }
    }

    /// Nothing loaded, no error.
    fn empty() -> Self {
        Self::Empty { message: None }
    }

    /// The status line to display.
    fn status_text(&self) -> String {
        match self {
            Self::Empty { message: None } => t!("status.no_rom_loaded").to_string(),
            Self::Empty {
                message: Some(message),
            }
            | Self::Running {
                message: Some(message),
                ..
            } => message.text(),
            Self::Running {
                message: None,
                halt: Some(halt),
                ..
            } => halt.status_text(),
            Self::Running {
                message: None,
                halt: None,
                file_name,
                ..
            } => t!("status.loaded", file = file_name).to_string(),
        }
    }

    /// The failure text worth keeping in fullscreen: a halt, a stop or a
    /// load failure. A normal readout is `None`, so the fullscreen overlay
    /// never shows a loaded-ROM line.
    fn failure_text(&self) -> Option<String> {
        match self {
            Self::Empty { message } => message.as_ref().and_then(StatusMessage::failure_text),
            Self::Running { message, halt, .. } => match message {
                Some(message) => message.failure_text(),
                None => halt.map(Halt::status_text),
            },
        }
    }

    /// Replace the override message (load error).
    fn with_message(mut self, message: Option<StatusMessage>) -> Self {
        match &mut self {
            Self::Empty { message: slot } | Self::Running { message: slot, .. } => *slot = message,
        }
        self
    }

    /// Put a freshly loaded machine in the running slot, reusing the existing
    /// texture or creating the first one.
    fn with_machine(
        self,
        machine: Box<NesGuiMachine>,
        rom: Box<INesFile>,
        file_name: String,
        make_texture: impl FnOnce() -> TextureHandle,
    ) -> Self {
        let (texture, frame_rgba) = match self {
            Self::Running {
                texture,
                frame_rgba,
                ..
            } => (texture, frame_rgba),
            Self::Empty { .. } => (make_texture(), black_frame_rgba()),
        };
        Self::Running {
            machine,
            rom,
            texture,
            frame_rgba,
            file_name,
            message: None,
            halt: None,
            rewind: RewindBuffer::new(DEFAULT_DEPTH_SECONDS),
        }
    }

    /// Whether a `Stop`/`Halt` result froze the machine.
    fn is_halted(&self) -> bool {
        matches!(self, Self::Running { halt: Some(_), .. })
    }

    /// Whether the frame loop should ask for another repaint: only while a
    /// machine is loaded and not halted. Pacing is re-armed every frame, so
    /// an overrunning frame simply runs late (no catch-up steps).
    fn wants_repaint(&self) -> bool {
        matches!(self, Self::Running { halt: None, .. })
    }

    /// Press/release this pass's controller edges on the running machine,
    /// dispatching each edge to the port it names.
    fn forward_pad_edges(&mut self, edges: impl IntoIterator<Item = PadEdge>) {
        if let Self::Running { machine, .. } = self {
            for edge in edges {
                match edge {
                    PadEdge::Press(PadPort::A, button) => machine.press_controller_a(button),
                    PadEdge::Press(PadPort::B, button) => machine.press_controller_b(button),
                    PadEdge::Release(PadPort::A, button) => machine.release_controller_a(button),
                    PadEdge::Release(PadPort::B, button) => machine.release_controller_b(button),
                }
            }
        }
    }

    /// Step and present one frame, then record its result.
    ///
    /// No-op while nothing is loaded or the machine is halted. A running
    /// frame's samples go to `audio` (push, then flush the frame tail), scaled
    /// by `gain`; empty and halted states push nothing. When the frame carries
    /// the interleaved left/right buffer, that is the one pushed, folded by
    /// the sink when the device has fewer channels. The monitor always reads
    /// the raw mono samples, before gain.
    #[cfg(test)]
    fn step_frame(&mut self, audio: Option<&mut AudioOutput>, monitor: &mut ApuMonitor, gain: f32) {
        self.step_frame_with_capture(audio, monitor, gain, false);
    }

    /// Step one frame, optionally capturing a Rewind Entry at the Frame
    /// boundary. The live loop passes the rewind setting; the plain
    /// [`Self::step_frame`] keeps the pure frame tests free of that
    /// bookkeeping.
    fn step_frame_with_capture(
        &mut self,
        audio: Option<&mut AudioOutput>,
        monitor: &mut ApuMonitor,
        gain: f32,
        capture_rewind: bool,
    ) {
        if self.is_halted() {
            return;
        }

        let result = match self {
            Self::Running {
                machine,
                texture,
                frame_rgba,
                ..
            } => {
                let output = machine.process_frame();
                let result = output.status;
                // The monitor reads the frame's mixed samples even when the
                // audio device is missing or muted: it never depends on the
                // cpal stream, and it stays mono.
                monitor.push_mixed(output.audio);
                if let Some(audio) = audio {
                    // The buffer's presence is the one truth about the layout:
                    // no separate flag can disagree with it.
                    match output.audio_stereo {
                        Some(stereo) => push_gained(
                            audio,
                            stereo,
                            gain,
                            AudioOutput::push_stereo_samples,
                            AudioOutput::flush_stereo_frame,
                        ),
                        None => push_gained(
                            audio,
                            output.audio,
                            gain,
                            AudioOutput::push_samples,
                            AudioOutput::flush_frame,
                        ),
                    }
                }
                set_frame_texture(texture, frame_rgba, output.frame);
                Some(result)
            }
            Self::Empty { .. } => None,
        };

        if let Some(result) = result {
            // A completed frame is the one Frame boundary; a halt or reset
            // mid-frame is not a capturable state.
            if capture_rewind && matches!(result, ExecuteResult::Continue) {
                self.capture_rewind();
            }
            self.record_frame_result(result);
        }
    }

    /// Capture one Rewind Entry at the Frame boundary, every
    /// [`CAPTURE_INTERVAL_FRAMES`] frames. Never captures while Rewind Mode is
    /// active or while the machine is halted; a failed save is logged and
    /// skipped, never fatal to emulation.
    fn capture_rewind(&mut self) -> bool {
        let Self::Running {
            machine, rewind, ..
        } = self
        else {
            return false;
        };
        let frame_no = machine.frame_no() as u64;
        if !frame_no.is_multiple_of(CAPTURE_INTERVAL_FRAMES) {
            return false;
        }
        match save_state_json(machine) {
            Ok(snapshot) => {
                let preview = machine
                    .mcu()
                    .ppu()
                    .frame_pixels()
                    .iter()
                    .flatten()
                    .copied()
                    .collect();
                rewind.capture(RewindEntry {
                    snapshot,
                    preview,
                    frame_no,
                })
            }
            Err(error) => {
                log::warn!("rewind capture failed at frame {frame_no}: {error}");
                false
            }
        }
    }

    /// Whether Rewind Mode is active: emulation stays paused until commit or
    /// cancel.
    fn rewind_active(&self) -> bool {
        matches!(self, Self::Running { rewind, .. } if rewind.is_active())
    }

    /// Enter Rewind Mode at the newest entry and show its preview.
    fn enter_rewind(&mut self) -> bool {
        let Self::Running { rewind, .. } = self else {
            return false;
        };
        if !rewind.enter() {
            return false;
        }
        self.show_rewind_preview();
        true
    }

    /// Step the cursor back one second (clamped) and show the preview.
    fn step_rewind(&mut self) -> bool {
        let Self::Running { rewind, .. } = self else {
            return false;
        };
        if rewind.step_back().is_none() {
            return false;
        }
        self.show_rewind_preview();
        true
    }

    /// Advance a held Y press at `now`: one entry per
    /// [`rewind::HOLD_REPEAT`], clamped at the oldest. Returns whether a
    /// preview exists.
    fn hold_rewind(&mut self, now: Instant) -> bool {
        let Self::Running { rewind, .. } = self else {
            return false;
        };
        if rewind.hold_step(now).is_none() {
            return false;
        }
        self.show_rewind_preview();
        true
    }

    /// End a held Y press, so the next hold starts a fresh repeat timer.
    fn release_rewind_hold(&mut self) {
        if let Self::Running { rewind, .. } = self {
            rewind.release_hold();
        }
    }

    /// Whether the preview cursor sits on the oldest entry.
    fn rewind_at_oldest(&self) -> bool {
        matches!(self, Self::Running { rewind, .. } if rewind.is_at_oldest())
    }

    /// Whether the preview cursor still sits on the newest entry, so the live
    /// machine has not been left behind.
    fn rewind_at_newest(&self) -> bool {
        matches!(self, Self::Running { rewind, .. } if rewind.is_at_newest())
    }

    /// Leave Rewind Mode keeping the buffer, without restoring an entry.
    fn leave_rewind(&mut self) -> bool {
        match self {
            Self::Running { rewind, .. } => rewind.leave(),
            Self::Empty { .. } => false,
        }
    }

    /// Show the cursor entry's stored frame in the frame texture.
    fn show_rewind_preview(&mut self) {
        let Self::Running {
            rewind,
            texture,
            frame_rgba,
            ..
        } = self
        else {
            return;
        };
        if let Some(entry) = rewind.preview() {
            set_frame_texture(texture, frame_rgba, &entry.preview);
        }
    }

    /// The emulated frame number the preview shows, for the overlay and
    /// tests.
    #[cfg(test)]
    fn rewind_preview_frame(&self) -> Option<u64> {
        match self {
            Self::Running { rewind, .. } => rewind.preview().map(|entry| entry.frame_no),
            Self::Empty { .. } => None,
        }
    }

    /// Seconds between the newest entry and the preview cursor.
    fn rewind_offset_seconds(&self) -> Option<f64> {
        match self {
            Self::Running { rewind, .. } => rewind.offset_seconds(),
            Self::Empty { .. } => None,
        }
    }

    /// Where the cursor sits on the buffered range, for the overlay bar.
    fn rewind_timeline_position(&self) -> Option<f32> {
        match self {
            Self::Running { rewind, .. } => rewind.timeline_position(),
            Self::Empty { .. } => None,
        }
    }

    /// The compact overlay line while Rewind Mode is active: offset plus the
    /// A/B hints. `None` outside the mode or before a preview exists.
    fn rewind_overlay_text(&self) -> Option<String> {
        // One decimal: five entries per emulated second, so whole seconds
        // would hide the oldest entry's true span.
        let seconds = format!("{:.1}", self.rewind_offset_seconds()?);
        let offset = if self.rewind_at_oldest() {
            t!("rewind.offset_at_oldest", seconds = seconds)
        } else {
            t!("rewind.offset", seconds = seconds)
        };
        Some(
            t!(
                "rewind.overlay",
                offset = offset,
                resume = t!("rewind.resume"),
                cancel = t!("rewind.cancel")
            )
            .to_string(),
        )
    }

    /// Commit the previewed entry: restore it, and only a healthy restore
    /// truncates the future and leaves Rewind Mode. The buffer is untouched
    /// when the restore fails, so the mode stays active on the same cursor.
    fn commit_rewind(&mut self) -> bool {
        self.exit_rewind(RewindExit::Commit)
    }

    /// Cancel Rewind Mode: restore the newest entry and leave the buffer
    /// unchanged. Only a healthy restore leaves the mode.
    fn cancel_rewind(&mut self) -> bool {
        self.exit_rewind(RewindExit::Cancel)
    }

    /// Restore the entry `exit` targets, then apply the exit. A failed restore
    /// leaves the mode where it was.
    fn exit_rewind(&mut self, exit: RewindExit) -> bool {
        let entry = match self {
            Self::Running { rewind, .. } => exit.target(rewind),
            Self::Empty { .. } => None,
        };
        let Some(entry) = entry else {
            return false;
        };
        if !self.restore_rewind_entry(&entry) {
            return false;
        }
        if let Self::Running { rewind, .. } = self {
            exit.apply(rewind);
        }
        true
    }

    /// Restore a Rewind Entry into the running machine. A successful restore
    /// clears the halt (the restored state is healthy) and leaves the stored
    /// preview on screen until the next emulated frame replaces it.
    fn restore_rewind_entry(&mut self, entry: &RewindEntry) -> bool {
        let Self::Running {
            machine,
            halt,
            texture,
            frame_rgba,
            ..
        } = self
        else {
            return false;
        };
        match load_state_json(machine, &entry.snapshot) {
            Ok(()) => {
                *halt = None;
                set_frame_texture(texture, frame_rgba, &entry.preview);
                true
            }
            Err(error) => {
                log::warn!("rewind restore failed at frame {}: {error}", entry.frame_no);
                false
            }
        }
    }

    /// Match one frame's [`ExecuteResult`], mirroring `nescli`'s
    /// present-then-match handling: `ShouldReset` soft-resets and keeps
    /// running; `Stop`/`Halt` freeze the machine.
    fn record_frame_result(&mut self, result: ExecuteResult) {
        match result {
            ExecuteResult::Continue => {}
            ExecuteResult::ShouldReset => {
                if let Self::Running {
                    machine, rewind, ..
                } = self
                {
                    machine.soft_reset();
                    rewind.clear();
                }
            }
            ExecuteResult::Stop(code) => self.freeze(Halt::Stopped(code)),
            ExecuteResult::Halt => self.freeze(Halt::InvalidInstruction),
        }
    }

    /// Freeze a running machine with `halt`; with nothing loaded, show the
    /// halt text as the status instead.
    fn freeze(&mut self, halt: Halt) {
        match self {
            Self::Running { halt: slot, .. } => *slot = Some(halt),
            Self::Empty { message } => *message = Some(StatusMessage::Halted(halt)),
        }
    }

    /// Apply one dialog outcome: the pure, unit-tested seam.
    ///
    /// `make_texture` is only called when a first successful load needs the
    /// frame texture (the app supplies the egui context; tests supply a
    /// scratch texture). A cancel is a no-op; a failure keeps any running
    /// machine and only replaces the status.
    fn with_load_input(
        self,
        input: LoadInput,
        sample_rate: u32,
        make_texture: impl FnOnce() -> TextureHandle,
    ) -> Self {
        match input {
            LoadInput::Cancelled => self,
            LoadInput::Chosen { file_name, rom } => match rom {
                Ok(ines) => {
                    let machine = Box::new(NesGuiMachine::new_with_sample_rate(
                        &ines,
                        EmptyPlugin::new(),
                        sample_rate,
                    ));
                    self.with_machine(machine, Box::new(ines), file_name, make_texture)
                }
                Err(error) => self.with_message(Some(StatusMessage::LoadFailed(error))),
            },
        }
    }
}

/// The GUI's live audio slot.
///
/// One stream lives at a time: it opens after the first successful ROM load,
/// survives reloads and halts, and is replaced only when the Stereo Widener
/// toggle needs a different device config. A device that cannot open leaves
/// the slot empty and its reason in the status line; emulation keeps running
/// silently.
struct GuiAudio {
    output: Option<AudioOutput>,
    /// Why the device could not open, kept raw so the status line renders it
    /// in the current language.
    error: Option<String>,
    /// Control > Mute: drop frame samples instead of queueing them.
    muted: bool,
    /// Rewind Mode's temporary mute. The sink is muted while either this or
    /// the user's Mute setting is on; leaving Rewind Mode restores only the
    /// user's choice.
    rewind_muted: bool,
    /// The Stereo Width currently applied to the sink; zero while the
    /// widener is off. A failed reopen leaves it unchanged. This mirrors
    /// `AudioConfig::effective_width()` deliberately: ADR 0046 keeps the
    /// applied value separate so a failed reopen never changes what the live
    /// stream is doing.
    width: f32,
    /// The APU Sample Rate the live stream was opened for; `None` while no
    /// stream is open. The machine feeds samples at this rate, so a stream
    /// opened for a different rate can never play the new machine correctly.
    sample_rate: Option<u32>,
    /// Why the last live APU Sample Rate change was abandoned, kept as its
    /// cause so the status line follows the current language. Stream failures
    /// are already carried by `error`, so only snapshot/restore failures land
    /// here.
    rate_error: Option<RateChangeError>,
}

impl GuiAudio {
    fn new() -> Self {
        Self {
            output: None,
            error: None,
            muted: false,
            rewind_muted: false,
            width: 0.0,
            sample_rate: None,
            rate_error: None,
        }
    }

    /// Open the device at `sample_rate` when no stream is live, or when the
    /// live one was opened for another rate; a stream at the same rate is
    /// kept, so it survives reloads. A successful open inherits the current
    /// mute state and width and clears any stale rate-change reason. A failed
    /// open leaves the slot empty: a stream opened for another rate cannot
    /// play the new machine's samples, so it is dropped rather than kept at
    /// the wrong pitch, and the reason goes to the status line. This differs
    /// from [`Self::reopen`], which keeps the old stream because its caller
    /// abandons the change as a whole.
    fn ensure_open(
        &mut self,
        sample_rate: u32,
        open: impl FnOnce() -> Result<AudioOutput, String>,
    ) {
        if self.output.is_some() && self.sample_rate == Some(sample_rate) {
            return;
        }
        match open() {
            Ok(mut output) => {
                output.set_muted(self.muted || self.rewind_muted);
                output.set_stereo_width(self.width);
                self.output = Some(output);
                self.sample_rate = Some(sample_rate);
                self.error = None;
                self.rate_error = None;
            }
            Err(error) => {
                if self.sample_rate != Some(sample_rate) {
                    self.output = None;
                    self.sample_rate = None;
                }
                self.error = Some(error);
            }
        }
    }

    /// Replace the live stream with a freshly opened one at `sample_rate`,
    /// keeping the old stream until the new one is ready. On success the new
    /// stream inherits mute and `width` and any stale rate-change reason is
    /// cleared; on failure the old stream stays, the width and rate are not
    /// changed, and the device reason goes to the status line. Returns
    /// whether the swap happened.
    fn reopen(
        &mut self,
        open: impl FnOnce() -> Result<AudioOutput, String>,
        width: f32,
        sample_rate: u32,
    ) -> bool {
        match open() {
            Ok(mut output) => {
                output.set_muted(self.muted || self.rewind_muted);
                output.set_stereo_width(width);
                // The old stream's queued chunks belong to the old device
                // config and rate: mark them stale before the stream is
                // dropped, so nothing from the abandoned stream plays on.
                if let Some(old) = self.output.as_mut() {
                    old.discard();
                }
                self.output = Some(output);
                self.width = width;
                self.sample_rate = Some(sample_rate);
                self.error = None;
                self.rate_error = None;
                true
            }
            Err(error) => {
                self.error = Some(error);
                false
            }
        }
    }

    fn output_mut(&mut self) -> Option<&mut AudioOutput> {
        self.output.as_mut()
    }

    fn is_open(&self) -> bool {
        self.output.is_some()
    }

    fn is_muted(&self) -> bool {
        self.muted
    }

    /// The width currently applied to the sink; observed by the reopen tests.
    #[cfg(test)]
    fn width(&self) -> f32 {
        self.width
    }

    /// The rate the live stream was opened for; observed by the rate tests.
    #[cfg(test)]
    fn sample_rate(&self) -> Option<u32> {
        self.sample_rate
    }

    /// Mute the live sink too, so queued audio goes silent immediately.
    fn set_muted(&mut self, muted: bool) {
        self.muted = muted;
        if let Some(output) = self.output.as_mut() {
            output.set_muted(self.muted || self.rewind_muted);
        }
    }

    /// Rewind Mode's temporary mute, independent of the user's setting.
    fn set_rewind_muted(&mut self, muted: bool) {
        self.rewind_muted = muted;
        if let Some(output) = self.output.as_mut() {
            output.set_muted(self.muted || self.rewind_muted);
        }
    }

    fn rewind_muted(&self) -> bool {
        self.rewind_muted
    }

    /// Drop audio already queued in the sink; used when a rewind leaves the
    /// abandoned future behind.
    fn discard(&mut self) {
        if let Some(output) = self.output.as_mut() {
            output.discard();
        }
    }

    /// Set the Stereo Width on the live sink and remember it for the next
    /// open. The GUI setting decides the value; the sink just applies it.
    fn set_stereo_width(&mut self, width: f32) {
        self.width = width;
        if let Some(output) = self.output.as_mut() {
            output.set_stereo_width(width);
        }
    }

    /// `base` plus the device-open reason, rendered now so it follows the
    /// current language, when there is one.
    fn status_text(&self, base: String) -> String {
        let base = match &self.error {
            Some(error) => t!(
                "status.with_error",
                base = base,
                error = t!("status.audio_unavailable", error = error)
            )
            .to_string(),
            None => base,
        };
        match self.rate_error.as_ref().and_then(RateChangeError::text) {
            Some(error) => t!("status.with_error", base = base, error = error).to_string(),
            None => base,
        }
    }

    /// Remember why a rate change was abandoned; cleared by the next attempt
    /// or the next successful audio open.
    fn set_rate_error(&mut self, error: RateChangeError) {
        self.rate_error = Some(error);
    }

    fn clear_rate_error(&mut self) {
        self.rate_error = None;
    }
}

/// End a Rewind Mode session: unmute the sink, discard the abandoned
/// future's queued audio and re-arm the frame pacer, exactly once.
///
/// The temporary rewind mute is the session marker, so a second call (the
/// same pass, a later pass, or a boundary that already cleaned up) is a
/// no-op: commit, cancel, config pause and machine boundaries can all call
/// this without double-discarding or double-rearming.
fn end_rewind_session(load: &mut LoadState, audio: &mut GuiAudio, pacer: &mut FramePacer) -> bool {
    load.release_rewind_hold();
    if !audio.rewind_muted() {
        return false;
    }
    audio.set_rewind_muted(false);
    audio.discard();
    *pacer = FramePacer::new(Instant::now());
    true
}

/// Leave Rewind Mode when a config window opens: restore the newest entry
/// only if the player stepped away from it, dropping the buffer if that
/// restore fails; then end the session so no mute, queued audio or stale
/// cursor survives the pause.
///
/// At the newest entry the live machine is already the newest state: restoring
/// the entry would silently move it back to the last captured Frame boundary
/// (up to eleven frames), so the session just ends with the buffer kept.
fn leave_rewind_for_config(
    load: &mut LoadState,
    audio: &mut GuiAudio,
    pacer: &mut FramePacer,
) -> bool {
    if load.rewind_active() {
        let left = if load.rewind_at_newest() {
            load.leave_rewind()
        } else if load.cancel_rewind() {
            true
        } else {
            load.clear_rewind();
            true
        };
        debug_assert!(left && !load.rewind_active(), "the mode always ends here");
    }
    end_rewind_session(load, audio, pacer)
}

/// Samples per stack chunk when gain-scaling one frame, so playback never
/// allocates on the audio path.
const GAIN_CHUNK: usize = 256;

/// Push one frame's samples through the Output Gain, then release the frame
/// tail. The buffer is a fixed stack array; the sink's chunker already
/// accepts arbitrary slice lengths.
///
/// `push` and `flush` are the mono or stereo pair of [`AudioOutput`] methods,
/// so the gain loop is written once for both layouts.
fn push_gained(
    audio: &mut AudioOutput,
    samples: &[f32],
    gain: f32,
    push: impl Fn(&mut AudioOutput, &[f32]),
    flush: impl Fn(&mut AudioOutput),
) {
    let mut scaled = [0.0f32; GAIN_CHUNK];
    for chunk in samples.chunks(GAIN_CHUNK) {
        for (out, &sample) in scaled.iter_mut().zip(chunk) {
            *out = audio::apply_gain(sample, gain);
        }
        push(audio, &scaled[..chunk.len()]);
    }
    flush(audio);
}

/// Which mutually exclusive stereo effect a toggle addresses.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum StereoChoice {
    Widener,
    Mix,
}

impl StereoChoice {
    fn enabled(self, config: &AudioConfig) -> bool {
        match self {
            Self::Widener => config.stereo_enabled(),
            Self::Mix => config.stereo_mix_enabled(),
        }
    }

    /// Set the flag; [`AudioConfig`] enforces the mutual exclusion.
    fn set(self, config: &mut AudioConfig, enabled: bool) {
        match self {
            Self::Widener => config.set_stereo_enabled(enabled),
            Self::Mix => config.set_stereo_mix_enabled(enabled),
        }
    }
}

/// Why a live APU Sample Rate change was abandoned. Kept as its cause so the
/// status line renders it in the current language; a stream failure is
/// already carried by [`GuiAudio::error`].
#[derive(Debug, Clone, PartialEq, Eq)]
enum RateChangeError {
    /// The running machine could not be snapshotted before the swap.
    Save(String),
    /// The snapshot did not restore into the machine built at the new rate.
    Restore(String),
    /// The audio stream could not reopen; the device reason is in
    /// [`GuiAudio::error`].
    Stream,
}

impl RateChangeError {
    /// The current-language text, or `None` when the device error already
    /// explains the failure.
    fn text(&self) -> Option<String> {
        match self {
            Self::Save(error) | Self::Restore(error) => {
                Some(t!("status.rate_change_failed", error = error).to_string())
            }
            Self::Stream => None,
        }
    }
}

/// Apply an APU Sample Rate choice, returning whether it was persisted.
///
/// With nothing loaded only the setting changes; the next load builds the
/// machine and opens the sink at it. With a machine running the change is one
/// all-or-nothing transaction ([`apply_live_sample_rate`]): only a successful
/// swap updates the setting, so a failure leaves the dropdown showing the
/// applied rate, the persisted value unchanged, and the reason in the status
/// line.
fn apply_sample_rate_setting(
    load: &mut LoadState,
    audio: &mut GuiAudio,
    config: &mut AudioConfig,
    palette: &PaletteState,
    sample_rate: u32,
    open: impl FnOnce(PlaybackMode, u32) -> Result<AudioOutput, String>,
    restore: impl FnOnce(&mut NesGuiMachine, &str) -> Result<(), String>,
) -> bool {
    audio.clear_rate_error();
    if config.sample_rate() == sample_rate {
        return true;
    }
    match load {
        LoadState::Empty { .. } => {
            config.set_sample_rate(sample_rate);
            config.save_sample_rate();
            true
        }
        LoadState::Running { .. } => {
            match apply_live_sample_rate(load, audio, config, palette, sample_rate, open, restore) {
                Ok(()) => {
                    config.set_sample_rate(sample_rate);
                    config.save_sample_rate();
                    true
                }
                Err(error) => {
                    if !matches!(error, RateChangeError::Stream) {
                        audio.set_rate_error(error);
                    }
                    false
                }
            }
        }
    }
}

/// Move a running game to a new APU Sample Rate as one transaction: snapshot
/// the machine, build a new one at `sample_rate` carrying the presentation
/// state a ROM load would, restore the snapshot, reopen the stream (dropping
/// queued old-rate audio), and only then swap the machine in. The Rewind
/// Buffer is part of `load` but is deliberately untouched: its entries are
/// opaque snapshots that restore best-effort across rates (ADR 0054).
///
/// On failure nothing is swapped: the old machine, old stream and old rate
/// keep running (a successful open has already replaced the stream, so the
/// swap order is restore, reopen, machine). Frame pacing is not touched
/// either: the next frame is due at the same deadline, so no catch-up burst
/// follows.
fn apply_live_sample_rate(
    load: &mut LoadState,
    audio: &mut GuiAudio,
    config: &AudioConfig,
    palette: &PaletteState,
    sample_rate: u32,
    open: impl FnOnce(PlaybackMode, u32) -> Result<AudioOutput, String>,
    restore: impl FnOnce(&mut NesGuiMachine, &str) -> Result<(), String>,
) -> Result<(), RateChangeError> {
    let LoadState::Running { machine, rom, .. } = load else {
        return Ok(());
    };
    let snapshot =
        save_state_json(machine).map_err(|error| RateChangeError::Save(error.to_string()))?;
    let mut rebuilt =
        NesGuiMachine::new_with_sample_rate(rom.as_ref(), EmptyPlugin::new(), sample_rate);
    rebuilt.set_color_theme(palette.theme());
    rebuilt.set_stereo_mix(config.stereo_mix_enabled());
    restore(&mut rebuilt, &snapshot).map_err(RateChangeError::Restore)?;
    let mode = config.playback_mode();
    let width = config.effective_width();
    if !audio.reopen(|| open(mode, sample_rate), width, sample_rate) {
        return Err(RateChangeError::Stream);
    }
    **machine = rebuilt;
    Ok(())
}

/// Apply a stereo-effect toggle to the live stream: the seam behind both
/// [`NesGuiApp::set_stereo_enabled`] and [`NesGuiApp::set_stereo_mix_enabled`],
/// with `open` injected so the reopen lifecycle is testable.
///
/// Enabling or disabling needs a different device config, so an open stream is
/// reopened through `open`, which receives the mode the tentative settings ask
/// for. Only a successful swap keeps the new toggles. A failed reopen reverts
/// both flags, keeps the old stream and leaves the device reason in the status
/// line. With no stream open the choice just applies on the next open. Returns
/// whether the change stands and should be persisted.
fn apply_stereo_setting(
    audio: &mut GuiAudio,
    config: &mut AudioConfig,
    choice: StereoChoice,
    enabled: bool,
    open: impl FnOnce(PlaybackMode) -> Result<AudioOutput, String>,
) -> bool {
    if choice.enabled(config) == enabled {
        return false;
    }
    let previous = (config.stereo_enabled(), config.stereo_mix_enabled());
    choice.set(config, enabled);
    let mode = config.playback_mode();
    let width = config.effective_width();
    let sample_rate = config.sample_rate();
    if audio.is_open() {
        if !audio.reopen(|| open(mode), width, sample_rate) {
            config.restore_stereo_flags(previous.0, previous.1);
            return false;
        }
    } else {
        // No stream yet: the choice applies on the next open.
        audio.set_stereo_width(width);
    }
    true
}

/// Open the GUI's cpal output at `sample_rate` for `mode`: a stereo-capable
/// config when a stereo effect is on, the mono-preferring choice otherwise.
/// The sink tries `sample_rate` as the Device Sample Rate first and resamples
/// when the device does not offer it. A failure is returned raw; the status
/// line renders it in the current language.
fn open_cpal_audio(mode: PlaybackMode, sample_rate: u32) -> Result<AudioOutput, String> {
    let sink = match mode {
        PlaybackMode::Mono => CpalAudioSink::open(sample_rate),
        PlaybackMode::Widener => CpalAudioSink::open_stereo(sample_rate),
        PlaybackMode::StereoMix => CpalAudioSink::open_stereo_mix(sample_rate),
    };
    sink.map(|sink| AudioOutput::new(Box::new(sink)))
        .map_err(|error| format!("{error:#}"))
}

/// A pad's display label: its name, or the UUID when gilrs reports no name.
fn pad_label(name: &str, uuid: PadUuid) -> String {
    if name.is_empty() {
        uuid.to_hex()
    } else {
        name.to_owned()
    }
}

/// Which kind of binding a capture is waiting for.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum BindingKind {
    Keyboard,
    Gamepad,
}

impl BindingKind {
    /// Whether this cell waits for a pad button rather than a key.
    fn is_gamepad(self) -> bool {
        matches!(self, Self::Gamepad)
    }

    /// The Rewind capture this cell arms for `command`.
    fn rewind_capture(self, command: RewindCommand) -> CaptureRequest {
        match self {
            Self::Keyboard => CaptureRequest::RewindKey(command),
            Self::Gamepad => CaptureRequest::RewindPad(command),
        }
    }

    /// Unbind one Rewind command from this cell's input kind.
    fn clear_rewind(self, config: &mut RewindConfig, command: RewindCommand) {
        match self {
            Self::Keyboard => config.clear_key(command),
            Self::Gamepad => config.clear_pad(command),
        }
    }
}

/// The cell waiting for the next key or pad button, if a capture is armed.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct Capture {
    target: BindingTarget,
    kind: BindingKind,
}

/// What an armed capture is waiting for: an Input cell or a Hotkey command.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum CaptureRequest {
    Input(Capture),
    Hotkey(HotkeyCommand),
    /// A Controller 1 pad button for one Rewind command.
    RewindPad(RewindCommand),
    /// A modal keyboard key for one Rewind command.
    RewindKey(RewindCommand),
}

impl CaptureRequest {
    /// Whether this armed capture consumes pad buttons.
    fn wants_pad(self) -> bool {
        match self {
            Self::Input(capture) => capture.kind.is_gamepad(),
            Self::RewindPad(_) => true,
            Self::Hotkey(_) | Self::RewindKey(_) => false,
        }
    }
}

/// The config surface that is open, if any. At most one is open at a time.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum ConfigWindow {
    Input,
    Hotkeys,
    Rewind,
}

/// The shared state of a config window.
///
/// While a config window is open the emulator pauses and controller edges are
/// suppressed. Opening or closing drops the armed capture, so the key that
/// opened the window can never bind a cell.
#[derive(Debug, Default)]
struct ConfigWindowState {
    open: Option<ConfigWindow>,
    /// The cell waiting for the next key or pad button, if a capture is armed.
    capture: Option<CaptureRequest>,
    /// Release edges produced while the window suppressed controller input.
    /// Replayed on close so a pad that moved or disconnected cannot leave a
    /// button stuck on the paused machine.
    pending_pad_releases: Vec<PadEdge>,
}

impl ConfigWindowState {
    /// Whether any config window is open: emulation pauses and controller
    /// input is suppressed while it is.
    fn is_open(&self) -> bool {
        self.open.is_some()
    }

    /// Whether `window` is the one showing.
    fn is_showing(&self, window: ConfigWindow) -> bool {
        self.open == Some(window)
    }

    /// Open `window`, replacing any other config surface and dropping the
    /// armed capture.
    fn open(&mut self, window: ConfigWindow) {
        self.open = Some(window);
        self.capture = None;
    }

    /// Close the window and drop the armed capture. Suppressed releases stay
    /// queued for the caller to replay.
    fn close(&mut self) {
        self.open = None;
        self.capture = None;
    }

    /// Whether this surface consumes an `Escape` press this pass: an armed
    /// capture cancels, and the Hotkeys window closes when nothing is armed.
    /// The Input and Rewind windows leave `Escape` alone otherwise.
    fn consumes_escape(&self) -> bool {
        self.capture.is_some() || self.is_showing(ConfigWindow::Hotkeys)
    }

    /// Keep suppressed release edges so closing cannot strand a button.
    fn suppress(&mut self, edges: impl IntoIterator<Item = PadEdge>) {
        self.pending_pad_releases.extend(
            edges
                .into_iter()
                .filter(|edge| matches!(edge, PadEdge::Release(..))),
        );
    }

    /// Drain the releases suppressed while the window was open.
    fn take_pending_releases(&mut self) -> Vec<PadEdge> {
        std::mem::take(&mut self.pending_pad_releases)
    }
}

/// A refused capture or pad pin, stored as data so a live language switch
/// retranslates a notice that is still on screen.
#[derive(Debug, Clone, PartialEq, Eq)]
enum Notice {
    /// A controller key is already bound to an unmodified hotkey.
    KeyBoundToHotkey { key: String, command: HotkeyCommand },
    /// A captured key or pad button is already bound to another NES cell.
    KeyBoundToController { name: String, target: BindingTarget },
    /// A hotkey is already bound to a controller binding.
    HotkeyBoundToController {
        hotkey: String,
        target: BindingTarget,
    },
    /// A hotkey is already bound to another GUI command.
    HotkeyBoundToCommand {
        hotkey: String,
        command: HotkeyCommand,
    },
    /// The pad is already pinned to another controller port.
    PadPinned { port: PadPort },
    /// A captured pad button is already bound to another Rewind command.
    RewindButtonBound {
        name: String,
        command: RewindCommand,
    },
    /// A captured key is already bound to another Rewind command.
    RewindKeyBound { key: String, command: RewindCommand },
}

impl Notice {
    /// The current-language text.
    fn text(&self) -> String {
        match self {
            Self::KeyBoundToHotkey { key, command } => t!(
                "input.notice.bound_to_hotkey",
                key = key,
                hotkey = command.label()
            )
            .into_owned(),
            Self::KeyBoundToController { name, target } => t!(
                "input.notice.bound_to_controller",
                name = name,
                port = target.port.number(),
                button = target.label()
            )
            .into_owned(),
            Self::HotkeyBoundToController { hotkey, target } => t!(
                "hotkeys.conflict_controller",
                hotkey = hotkey,
                port = target.port.number(),
                button = target.label()
            )
            .to_string(),
            Self::HotkeyBoundToCommand { hotkey, command } => t!(
                "hotkeys.conflict_command",
                hotkey = hotkey,
                command = command.label()
            )
            .to_string(),
            Self::PadPinned { port } => {
                t!("input.notice.pad_pinned", port = port.number()).into_owned()
            }
            Self::RewindButtonBound { name, command } => t!(
                "rewind.notice.bound_button",
                name = name,
                command = command.label()
            )
            .into_owned(),
            Self::RewindKeyBound { key, command } => t!(
                "rewind.notice.bound_key",
                key = key,
                command = command.label()
            )
            .into_owned(),
        }
    }
}

/// The cached CJK fallback lookup, with its three states named so the field
/// needs no decoding comment.
#[derive(Debug, Default)]
enum CjkFallback {
    /// Discovery has not run yet.
    #[default]
    NotLookedUp,
    /// Discovery ran and no CJK-capable font is installed.
    NoneInstalled,
    /// Discovery found this face.
    Face(font::LoadedFace),
}

/// The eframe application: menu, load slot, presentation, live audio.
pub struct NesGuiApp {
    load: LoadState,
    /// File > Recent ROMs, newest first, persisted across runs.
    recent: RecentRoms,
    /// One live output stream for the app's lifetime, opened after the first
    /// successful ROM load.
    audio: GuiAudio,
    /// Wall-clock frame pacing, so repaints do not set the emulation rate.
    pacer: FramePacer,
    /// Holds the OS idle assertion while gameplay runs, so the screen does
    /// not blank or sleep mid-level.
    idle: IdleGuard<SystemInhibitor>,
    /// Per-port keyboard mapping, persisted in the shared settings file.
    input: InputConfig,
    /// GUI command shortcuts, persisted in the shared settings file.
    hotkeys: HotkeysConfig,
    /// The open config surface, its armed capture, and the releases it
    /// suppressed. Emulation pauses and input is suppressed while it is open.
    config: ConfigWindowState,
    /// Output Gain, persisted in the shared settings file. An output setting,
    /// not monitor state: it scales playback even while the monitor is closed.
    audio_config: AudioConfig,
    /// Config > Audio... is showing. Runtime-only and independent of the
    /// modal config windows and the APU Monitor.
    audio_window_open: bool,
    /// Config > APU Monitor... window state and the GUI-owned mixed ring.
    /// Runtime-only, like the config window's open flag.
    monitor: ApuMonitor,
    /// Config > Palette choice, persisted in the shared settings file.
    palette: PaletteState,
    /// The About Builtin Palettes modal; runtime-only, never persisted.
    attribution: AttributionDialog,
    /// Global UI font size, persisted in the shared settings file.
    font: FontConfig,
    /// Config > Font... is showing; its draft previews live.
    font_window: FontWindow,
    /// Installed font families, discovered the first time the picker needs
    /// them and cached afterwards, so startup pays nothing.
    system_fonts: Option<font::SystemFonts>,
    /// Filter text for the family list; UI-only, never persisted.
    font_filter: String,
    /// Family last handed to egui: the outer `None` means definitions were
    /// never installed, `Some(None)` the built-in font and `Some(Some(name))`
    /// a system family. One field, so "not installed yet" cannot be confused
    /// with "the built-in font is installed".
    applied_family: Option<Option<String>>,
    /// Whether the last installed definitions included the CJK fallback, so a
    /// language change reinstalls even when the family did not change.
    applied_cjk: bool,
    /// Interface language, applied to the i18n runtime and the menu.
    language: Language,
    /// Persisted language choice, in the shared `settings.toml`.
    language_config: LanguageConfig,
    /// The discovered CJK fallback face, cached while Chinese is active.
    cjk_fallback: CjkFallback,
    /// Why the last capture was refused, shown beside its cell.
    capture_notice: Option<(BindingTarget, Notice)>,
    /// Why the last hotkey capture was refused, shown beside its row.
    hotkey_notice: Option<(HotkeyCommand, Notice)>,
    /// Why the last Pad Pin change was refused, shown under that port.
    pin_notice: Option<(PadPort, Notice)>,
    /// Rewind bindings, depth, overlay and enablement, persisted in the
    /// shared settings file.
    rewind_config: RewindConfig,
    /// Why the last Rewind binding capture was refused, shown beside its row.
    rewind_notice: Option<(RewindCommand, BindingKind, Notice)>,
    /// Window Zoom choice, persisted in the shared settings file.
    zoom: ZoomConfig,
    /// Video Filter selection, persisted in the shared settings file.
    video_filter: VideoFilterConfig,
    /// A fixed Window Zoom was chosen or restored: resize the window to it
    /// at the end of this pass.
    pending_zoom_resize: bool,
    /// The windowed size to put back when a fullscreen excursion ends; it
    /// tracks the latest windowed size every pass so an OS-initiated entry is
    /// restored too.
    windowed_size: WindowedSize,
    /// Latched Turbo A/B state and the combined A/B resolver.
    turbo: TurboState,
    /// Keys whose press reached the controller; a release only reaches it
    /// for one of these.
    held_keys: HeldKeys,
    /// A Rewind session released held keys: re-press the ones still down on
    /// the next pass that is not paused.
    pending_key_resume: bool,
    /// Physical pads on the two controller ports; `None` when gilrs cannot
    /// initialize, which leaves keyboard input working.
    gamepads: Option<Gamepads>,
    /// Why the gamepad subsystem failed to open, shown in the input window so
    /// it is distinct from a working system with no pad connected.
    gamepad_error: Option<String>,
    /// The floating fullscreen menu bar's rect from the last pass, so a
    /// pointer resting on the revealed bar keeps it visible.
    menu_bar_rect: Option<egui::Rect>,
}

impl NesGuiApp {
    /// Build the app. No texture is created until the first ROM loads, and no
    /// audio device is opened until the first load succeeds.
    pub fn new(cc: &eframe::CreationContext<'_>) -> Self {
        let (gamepads, gamepad_error) = match Gamepads::open() {
            Ok(gamepads) => (Some(gamepads), None),
            Err(error) => (None, Some(error)),
        };
        let font = FontConfig::load();
        font::apply(&cc.egui_ctx, font.base_size());
        // The saved choice wins; on first run the OS locale decides and the
        // detected choice is saved once.
        let mut language_config = LanguageConfig::load();
        let language = language_config.resolve(sys_locale::get_locale().as_deref());
        rust_i18n::set_locale(language.tag());
        let zoom = ZoomConfig::load();
        let pending_zoom_resize = zoom.zoom().fixed().is_some();
        let video_filter = VideoFilterConfig::load();
        // The pipelines live in the renderer's callback resources: `paint`
        // cannot reach the renderer itself. A rejected pipeline leaves the
        // map without them, so every frame falls back to the plain image.
        if let Some(render_state) = &cc.wgpu_render_state
            && let Some(gpu) = FrameGpu::new(&render_state.device, render_state.target_format)
        {
            render_state.renderer.write().callback_resources.insert(gpu);
        }
        let mut app = Self {
            load: LoadState::empty(),
            recent: RecentRoms::load(),
            audio: GuiAudio::new(),
            pacer: FramePacer::new(Instant::now()),
            idle: IdleGuard::new(SystemInhibitor),
            input: InputConfig::load(),
            hotkeys: HotkeysConfig::load(),
            config: ConfigWindowState::default(),
            audio_config: AudioConfig::load(),
            audio_window_open: false,
            monitor: ApuMonitor::new(),
            palette: PaletteState::load(),
            attribution: AttributionDialog::default(),
            font,
            font_window: FontWindow::default(),
            system_fonts: None,
            font_filter: String::new(),
            applied_family: None,
            applied_cjk: false,
            language,
            language_config,
            cjk_fallback: CjkFallback::NotLookedUp,
            capture_notice: None,
            hotkey_notice: None,
            pin_notice: None,
            rewind_config: RewindConfig::load(),
            rewind_notice: None,
            zoom,
            video_filter,
            pending_zoom_resize,
            windowed_size: WindowedSize::default(),
            turbo: TurboState::default(),
            held_keys: HeldKeys::default(),
            pending_key_resume: false,
            gamepads,
            gamepad_error,
            menu_bar_rect: None,
        };
        // Restore the saved family (the only way to know whether it is still
        // installed) and install the CJK fallback when Chinese is active.
        app.sync_preview_font(&cc.egui_ctx);
        app
    }

    /// Hold the OS idle assertion exactly while gameplay runs: a machine is
    /// stepping frames, no config window or Rewind Mode pauses it, and the
    /// window is not minimized. Both `ui` and `logic` call this: eframe runs
    /// no `ui` pass while minimized, so `logic` is the only place a minimize
    /// can release the assertion, and `ui` is the only place a halt (which
    /// requests no further pass) can.
    fn sync_idle_inhibition(&mut self, frame: &eframe::Frame) {
        let minimized = frame
            .winit_window()
            .and_then(|window| window.is_minimized())
            .unwrap_or(false);
        self.idle.sync(should_inhibit(
            self.load.wants_repaint(),
            self.config.is_open(),
            self.load.rewind_active(),
            minimized,
        ));
    }

    /// The cached system font database, scanned on first use.
    fn system_fonts(&mut self) -> &font::SystemFonts {
        self.system_fonts
            .get_or_insert_with(font::SystemFonts::load)
    }

    /// Install the previewed family when it changed since the last pass.
    ///
    /// The comparison borrows the preview, so an unchanged pass allocates
    /// nothing; only a change copies the family name.
    fn sync_preview_font(&mut self, ctx: &egui::Context) {
        let family = self.font_window.preview_family(self.font.family());
        let cjk = self.language.needs_cjk_fallback();
        if self.applied_cjk == cjk
            && self
                .applied_family
                .as_ref()
                .is_some_and(|applied| applied.as_deref() == family)
        {
            return;
        }
        let family = family.map(str::to_owned);
        self.install_font(ctx, family.as_deref());
    }

    /// The CJK fallback face, discovered once while Chinese is active and
    /// cached. A system without a CJK font logs a warning and renders tofu:
    /// no font is bundled with the GUI.
    fn cjk_fallback(&mut self) -> Option<font::LoadedFace> {
        if let CjkFallback::Face(face) = &self.cjk_fallback {
            return Some(face.clone());
        }
        if matches!(&self.cjk_fallback, CjkFallback::NoneInstalled) {
            return None;
        }
        let discovered = self.system_fonts().cjk_fallback();
        self.cjk_fallback = match &discovered {
            Some(face) => CjkFallback::Face(face.clone()),
            None => {
                log::warn!("no CJK-capable system font found; Chinese text may not render");
                CjkFallback::NoneInstalled
            }
        };
        discovered
    }

    /// Install one family into egui, with the CJK fallback behind it while
    /// Chinese is active. A family that is no longer installed resolves to no
    /// face, which silently installs the built-in font; the saved name is
    /// kept by [`FontConfig`] regardless.
    fn install_font(&mut self, ctx: &egui::Context, family: Option<&str>) {
        let face = family.and_then(|name| self.system_fonts().face(name));
        let cjk = if self.language.needs_cjk_fallback() {
            self.cjk_fallback()
        } else {
            None
        };
        ctx.set_fonts(font::definitions(face, cjk));
        self.applied_family = Some(family.map(str::to_owned));
        self.applied_cjk = self.language.needs_cjk_fallback();
        // `set_fonts` takes effect on the next pass.
        ctx.request_repaint();
    }

    /// Switch language live: update the runtime locale, persist the tag and
    /// reinstall the fonts so a CJK fallback appears or disappears now.
    fn set_language(&mut self, ctx: &egui::Context, language: Language) {
        if self.language == language {
            return;
        }
        self.language = language;
        rust_i18n::set_locale(language.tag());
        self.language_config.set(language);
        // The CJK need changed, so the preview sync reinstalls the definitions
        // even when the family did not.
        self.sync_preview_font(ctx);
    }

    fn load_rom(&mut self, ctx: &egui::Context, input: LoadInput) {
        let loaded = matches!(&input, LoadInput::Chosen { rom: Ok(_), .. });
        let sample_rate = self.audio_config.sample_rate();
        let previous = std::mem::replace(&mut self.load, LoadState::empty());
        self.load = previous.with_load_input(input, sample_rate, || {
            ctx.load_texture(
                "nes_frame",
                ColorImage::filled([FRAME_WIDTH, FRAME_HEIGHT], Color32::BLACK),
                TextureOptions::NEAREST,
            )
        });
        // A failed load never opens or feeds a device; a successful one opens
        // the stream once and keeps it across later reloads and halts.
        if loaded {
            // A fresh machine starts clean: a rate-change failure from the
            // previous game no longer explains the status line.
            self.audio.clear_rate_error();
            // The fresh buffer starts at the configured depth, not the
            // module default.
            self.load
                .set_rewind_depth(self.rewind_config.depth_seconds());
            // The stereo settings decide both the device config and the
            // width the fresh stream starts with; the machine gets the core
            // stereo switch after construction.
            let mode = self.audio_config.playback_mode();
            self.audio
                .set_stereo_width(self.audio_config.effective_width());
            self.audio
                .ensure_open(sample_rate, || open_cpal_audio(mode, sample_rate));
            self.load
                .set_stereo_mix(self.audio_config.stereo_mix_enabled());
            // A ROM load builds a new machine with a fresh tap.
            self.monitor.clear_history();
            // The new machine starts with the active palette, so a choice
            // made before the load carries over.
            apply_active_palette(&mut self.load, &self.palette);
            // A load is a fresh start: the machine is replaced, so a Turbo
            // release edge has no one to reach and the whole resolver resets.
            // The pacing gap since the last frame is not replayed either.
            self.turbo = TurboState::default();
            self.held_keys = HeldKeys::default();
            self.pacer = FramePacer::new(Instant::now());
        }
    }

    /// Load `path` and keep the recent list honest: a successful load moves
    /// it to the front, a failed one drops it.
    fn load_path(&mut self, ctx: &egui::Context, path: &Path) {
        let rom = load_ines_file(path);
        let loaded = rom.is_ok();
        let input = LoadInput::Chosen {
            file_name: rom_display_name(path),
            rom,
        };
        self.load_rom(ctx, input);
        if loaded {
            self.recent.record(path);
        } else {
            self.recent.remove(path);
        }
    }

    /// Feed normal A/B edges to the Turbo resolver; queue every other edge to
    /// forward unchanged.
    fn feed_edges(
        &mut self,
        edges: impl IntoIterator<Item = PadEdge>,
        immediate: &mut Vec<PadEdge>,
    ) {
        for edge in edges {
            match edge {
                PadEdge::Press(port, button) if turbo_index(button).is_some() => {
                    self.turbo.press(port, button);
                }
                PadEdge::Release(port, button) if turbo_index(button).is_some() => {
                    self.turbo.release(port, button);
                }
                other => immediate.push(other),
            }
        }
    }

    /// The formatted shortcut hint for `command`, if it is bound.
    fn shortcut_hint(&self, command: HotkeyCommand, is_mac: bool) -> Option<String> {
        self.hotkeys
            .binding(command)
            .map(|hotkey| hotkey.format(is_mac))
    }

    /// Apply the APU Sample Rate choice. With nothing loaded it is recorded for
    /// the next load; with a game running it is applied live as one transaction,
    /// keeping the machine's progress and Rewind Buffer and reverting on any
    /// failure (see [`apply_sample_rate_setting`]).
    fn set_sample_rate(&mut self, sample_rate: u32) {
        apply_sample_rate_setting(
            &mut self.load,
            &mut self.audio,
            &mut self.audio_config,
            &self.palette,
            sample_rate,
            open_cpal_audio,
            |machine, snapshot| {
                load_state_json(machine, snapshot).map_err(|error| error.to_string())
            },
        );
    }

    /// Toggle the Stereo Widener. Enabling turns the Stereo APU Mix off (the
    /// two are mutually exclusive), so the stream reopens in the widener's
    /// mode; only a successful swap is persisted. A failed reopen reverts both
    /// toggles and leaves the device reason in the status line.
    fn set_stereo_enabled(&mut self, enabled: bool) {
        let sample_rate = self.audio_config.sample_rate();
        if apply_stereo_setting(
            &mut self.audio,
            &mut self.audio_config,
            StereoChoice::Widener,
            enabled,
            |mode| open_cpal_audio(mode, sample_rate),
        ) {
            self.audio_config.save_stereo_widener();
            self.audio_config.save_stereo_mix();
            self.load
                .set_stereo_mix(self.audio_config.stereo_mix_enabled());
        }
    }

    /// Toggle the Stereo APU Mix. Enabling turns the Stereo Widener off and
    /// reopens the stream for the stereo input path; only a successful swap is
    /// persisted and forwarded to the machine. A failed reopen reverts both
    /// toggles and leaves the device reason in the status line.
    fn set_stereo_mix_enabled(&mut self, enabled: bool) {
        let sample_rate = self.audio_config.sample_rate();
        if apply_stereo_setting(
            &mut self.audio,
            &mut self.audio_config,
            StereoChoice::Mix,
            enabled,
            |mode| open_cpal_audio(mode, sample_rate),
        ) {
            self.audio_config.save_stereo_mix();
            self.audio_config.save_stereo_widener();
            self.load
                .set_stereo_mix(self.audio_config.stereo_mix_enabled());
        }
    }

    /// Toggle Control > Mute. The menu item and the Mute hotkey share it.
    fn toggle_mute(&mut self) {
        self.audio.set_muted(!self.audio.is_muted());
    }

    /// The first modal Rewind key pressed this pass, while Rewind Mode owns
    /// input. OS key repeats are ignored: a hold is driven by the repeat clock.
    fn rewind_key_command(&self, ui: &Ui) -> Option<RewindCommand> {
        ui.input(|state| {
            state.events.iter().find_map(|event| match event {
                egui::Event::Key {
                    key,
                    pressed: true,
                    repeat: false,
                    ..
                } => self.rewind_config.key_owner(*key),
                _ => None,
            })
        })
    }

    /// Whether the modal Rewind key is physically held, for hold-scrub.
    fn rewind_key_held(&self, ui: &Ui) -> bool {
        let Some(key) = self.rewind_config.key_binding(RewindCommand::Rewind) else {
            return false;
        };
        ui.input(|state| state.key_down(key))
    }

    /// Enter Rewind Mode: keep every Turbo latch but re-resolve it on exit,
    /// suspend keyboard holds, release every controller button and mute the
    /// sink. Controller input is suppressed while the mode is active.
    fn begin_rewind(&mut self) {
        let mut immediate = Vec::new();
        let releases = self.held_keys.suspend(&self.input);
        self.feed_edges(releases, &mut immediate);
        self.turbo.pause_for_rewind();
        self.load.forward_pad_edges(immediate);
        self.load.forward_pad_edges(all_pad_releases());
        self.load.release_rewind_hold();
        self.audio.set_rewind_muted(true);
    }

    /// Clear the Turbo latches of pads that left while Rewind Mode was
    /// active: their releases may never arrive, so a preserved latch would
    /// strand on.
    fn clear_lost_pad_turbo(&mut self, edges: Vec<TurboEdge>) {
        for edge in edges {
            if let TurboEdge::Cancel(port) = edge {
                let releases = self.turbo.clear_port(port);
                self.load.forward_pad_edges(releases);
            }
        }
    }

    /// Leave Rewind Mode after a commit or cancel: unmute, drop the abandoned
    /// future's queued audio, re-arm pacing so the pause is not replayed as a
    /// catch-up burst, and make the physical pad and keyboard authoritative
    /// again. Held keys are re-pressed on the next unpaused pass, mirroring
    /// the pad's forget-and-repoll.
    fn finish_rewind(&mut self) {
        end_rewind_session(&mut self.load, &mut self.audio, &mut self.pacer);
        self.load.forward_pad_edges(all_pad_releases());
        if let Some(gamepads) = &mut self.gamepads {
            gamepads.forget_held();
        }
        self.pending_key_resume = true;
    }

    /// Choose a Video Palette: persist it and recolor the running machine.
    /// A failed selection keeps the previous choice and records the reason.
    fn set_palette(&mut self, selection: PaletteSelection) {
        if let Ok(theme) = self.palette.select(selection) {
            self.load.set_color_theme(theme);
        }
    }

    /// Open a config surface, dropping any stale capture state. The menu and
    /// the Input/Hotkeys hotkeys share it.
    fn open_config(&mut self, window: ConfigWindow) {
        self.config.open(window);
        self.capture_notice = None;
        self.hotkey_notice = None;
        self.rewind_notice = None;
    }

    /// Choose a Window Zoom level. A fixed level queues the window resize
    /// that makes its N× frame fit, except in fullscreen, where the viewport
    /// already owns the size; Fit leaves the window alone.
    fn set_zoom(&mut self, ctx: &egui::Context, zoom: Zoom) {
        self.zoom.set(zoom);
        if queues_zoom_resize(zoom, Self::is_fullscreen(ctx)) {
            self.pending_zoom_resize = true;
        }
    }

    /// Apply a new Rewind depth live: the running buffer resizes (trimming the
    /// oldest entries) and the setting is persisted by the caller when the
    /// slider interaction ends.
    fn set_rewind_depth(&mut self, seconds: u32) {
        self.rewind_config.set_depth(seconds);
        self.load
            .set_rewind_depth(self.rewind_config.depth_seconds());
    }

    /// Turn rewind on or off, persisting the choice. Disabling clears the
    /// history and leaves Rewind Mode, so no stale mute or cursor survives.
    fn set_rewind_enabled(&mut self, enabled: bool) {
        self.rewind_config.set_enabled(enabled);
        if !enabled {
            self.load.clear_rewind();
            self.finish_rewind();
        }
    }

    /// Ask the viewport to close. File > Exit and the Exit hotkey share it.
    fn request_exit(&self, ctx: &egui::Context) {
        ctx.send_viewport_cmd(ViewportCommand::Close);
    }

    /// Run this pass's bound hotkey, if any. Suppressed while a config window
    /// is open or a capture is armed; effects reuse the menu action paths so a
    /// hotkey and a menu click cannot diverge.
    fn handle_hotkeys(&mut self, ui: &Ui) {
        let suppressed = self.config.is_open() || self.config.capture.is_some();
        let running = matches!(&self.load, LoadState::Running { .. });
        let input = &self.input;
        let command = ui.input(|state| {
            dispatch(&self.hotkeys, &state.events, suppressed, running, |key| {
                input.keyboard_owner(key).is_some()
            })
        });
        match command {
            Some(HotkeyCommand::Mute) => self.toggle_mute(),
            Some(HotkeyCommand::HardReset) => {
                reset_machine_and_monitor(&mut self.load, &mut self.monitor, ResetKind::Hard)
            }
            Some(HotkeyCommand::SoftReset) => {
                reset_machine_and_monitor(&mut self.load, &mut self.monitor, ResetKind::Soft)
            }
            Some(HotkeyCommand::OpenInput) => self.open_config(ConfigWindow::Input),
            Some(HotkeyCommand::OpenHotkeys) => self.open_config(ConfigWindow::Hotkeys),
            Some(HotkeyCommand::Exit) => self.request_exit(ui.ctx()),
            Some(HotkeyCommand::Fullscreen) => self.toggle_fullscreen(ui.ctx()),
            None => {}
        }
    }

    /// Whether the viewport is in OS fullscreen. Derived from the viewport,
    /// never stored: an OS- or window-manager-initiated exit is reflected on
    /// the next pass without extra bookkeeping.
    fn is_fullscreen(ctx: &egui::Context) -> bool {
        ctx.input(|input| input.viewport().fullscreen.unwrap_or(false))
    }

    /// The one fullscreen entry/exit path: the Config checkbox, the Fullscreen
    /// hotkey and `Escape` all come through here so none can diverge. Entering
    /// drops any queued zoom resize because fullscreen owns the viewport size;
    /// the windowed size to restore is tracked by [`WindowedSize::observe`] on
    /// every windowed pass, so nothing is remembered here.
    fn set_fullscreen(&mut self, ctx: &egui::Context, fullscreen: bool) {
        if fullscreen == Self::is_fullscreen(ctx) {
            return;
        }
        if fullscreen {
            self.pending_zoom_resize = false;
        }
        ctx.send_viewport_cmd(ViewportCommand::Fullscreen(fullscreen));
    }

    /// Flip fullscreen through the one entry/exit path.
    fn toggle_fullscreen(&mut self, ctx: &egui::Context) {
        let fullscreen = !Self::is_fullscreen(ctx);
        self.set_fullscreen(ctx, fullscreen);
    }

    /// Leave fullscreen on `Escape`, which never enters it. The press is only
    /// acted on when nothing else consumed it first; see
    /// [`escape_leaves_fullscreen`].
    fn handle_escape_fullscreen(
        &mut self,
        ui: &Ui,
        popup_was_open: bool,
        escape_consumed_by_config: bool,
    ) {
        if !escape_leaves_fullscreen(
            Self::is_fullscreen(ui.ctx()),
            self.attribution.is_open(),
            popup_was_open,
            escape_consumed_by_config,
        ) {
            return;
        }
        let pressed = ui.input(|state| {
            state.events.iter().any(|event| {
                matches!(
                    event,
                    egui::Event::Key {
                        key: egui::Key::Escape,
                        pressed: true,
                        repeat: false,
                        ..
                    }
                )
            })
        });
        if pressed {
            self.set_fullscreen(ui.ctx(), false);
        }
    }

    fn show_menu(&mut self, ui: &mut Ui) {
        let is_mac = ui.ctx().os().is_mac();
        Panel::top("menu_bar").show(ui, |ui| {
            MenuBar::new().ui(ui, |ui| self.menu_bar_contents(ui, is_mac));
        });
    }

    /// The floating menu bar drawn over the picture in fullscreen. It never
    /// takes layout space: an [`egui::Area`] is its own layer, so revealing or
    /// hiding it cannot move or resize the frame.
    fn show_floating_menu(&mut self, ctx: &egui::Context, popup_open: bool) {
        let revealed = menu_revealed(
            true,
            ctx.pointer_hover_pos(),
            ctx.input(|input| input.modifiers.alt),
            popup_open,
            self.menu_bar_rect,
        );
        if !revealed {
            self.menu_bar_rect = None;
            return;
        }
        let is_mac = ctx.os().is_mac();
        let area = egui::Area::new(egui::Id::unique("floating_menu_bar"))
            .fixed_pos(egui::Pos2::ZERO)
            .order(egui::Order::Foreground)
            .show(ctx, |ui| {
                egui::Frame::menu(ui.style()).show(ui, |ui| {
                    ui.set_min_width(ui.available_width());
                    MenuBar::new().ui(ui, |ui| self.menu_bar_contents(ui, is_mac));
                });
            });
        self.menu_bar_rect = Some(area.response.rect);
    }

    /// The File, Control and Config menus, shared by the docked bar and the
    /// floating fullscreen bar.
    fn menu_bar_contents(&mut self, ui: &mut Ui, is_mac: bool) {
        ui.menu_button(t!("menu.file"), |ui| {
            if ui.button(t!("menu.file.load")).clicked() {
                let picked = rfd::FileDialog::new()
                    .add_filter("NES ROM", &["nes"])
                    .pick_file();
                match picked {
                    Some(path) => self.load_path(ui.ctx(), &path),
                    // A cancelled dialog is a no-op in the load seam.
                    None => self.load_rom(ui.ctx(), LoadInput::Cancelled),
                }
                ui.close();
            }

            if !self.recent.is_empty() {
                let mut chosen = None;
                ui.menu_button(t!("menu.file.recent_roms"), |ui| {
                    for path in self.recent.paths() {
                        if ui.button(rom_display_name(path)).clicked() {
                            chosen = Some(path.clone());
                            ui.close();
                        }
                    }
                    ui.separator();
                    if ui.button(t!("menu.file.clear_recent")).clicked() {
                        self.recent.clear();
                        ui.close();
                    }
                });
                if let Some(path) = chosen {
                    self.load_path(ui.ctx(), &path);
                }
            }

            let hint = self.shortcut_hint(HotkeyCommand::Exit, is_mac);
            if command_button(ui, &t!("menu.file.exit"), hint, true).clicked() {
                self.request_exit(ui.ctx());
            }
        });

        ui.menu_button(t!("menu.control"), |ui| {
            let muted = self.audio.is_muted();
            let hint = self.shortcut_hint(HotkeyCommand::Mute, is_mac);
            // `Button::selected` only tints the row; a check mark is
            // what makes the toggle state readable in a menu.
            let mute = t!("menu.control.mute");
            let label = if muted {
                format!("✔ {mute}")
            } else {
                mute.to_string()
            };
            let mut button = egui::Button::new(label);
            if let Some(hint) = hint {
                button = button.shortcut_text(hint);
            }
            if ui.add(button).clicked() {
                self.toggle_mute();
                ui.close();
            }
            ui.separator();
            let enabled = matches!(&self.load, LoadState::Running { .. });
            let hint = self.shortcut_hint(HotkeyCommand::HardReset, is_mac);
            if command_button(ui, &t!("menu.control.hard_reset"), hint, enabled).clicked() {
                reset_machine_and_monitor(&mut self.load, &mut self.monitor, ResetKind::Hard);
                ui.close();
            }
            let hint = self.shortcut_hint(HotkeyCommand::SoftReset, is_mac);
            if command_button(ui, &t!("menu.control.soft_reset"), hint, enabled).clicked() {
                reset_machine_and_monitor(&mut self.load, &mut self.monitor, ResetKind::Soft);
                ui.close();
            }
        });

        ui.menu_button(t!("menu.config"), |ui| {
            let hint = self.shortcut_hint(HotkeyCommand::OpenInput, is_mac);
            if command_button(ui, &t!("menu.config.input"), hint, true).clicked() {
                self.open_config(ConfigWindow::Input);
                ui.close();
            }
            let hint = self.shortcut_hint(HotkeyCommand::OpenHotkeys, is_mac);
            if command_button(ui, &t!("menu.config.hotkeys"), hint, true).clicked() {
                self.open_config(ConfigWindow::Hotkeys);
                ui.close();
            }
            if ui.button(t!("menu.config.rewind")).clicked() {
                self.open_config(ConfigWindow::Rewind);
                ui.close();
            }
            if ui.button(t!("menu.config.font")).clicked() {
                self.font_filter.clear();
                let current = self.font.choice();
                self.font_window.begin(current);
                ui.close();
            }
            ui.menu_button(t!("menu.config.language"), |ui| {
                for language in Language::ALL {
                    // Native labels are never translated: each entry
                    // is written in the language it selects.
                    if ui
                        .radio(self.language == language, language.native_label())
                        .clicked()
                    {
                        self.set_language(ui.ctx(), language);
                        ui.close();
                    }
                }
            });
            ui.menu_button(t!("menu.config.palette"), |ui| {
                let active = self.palette.active();
                for builtin in BuiltinPalette::ALL {
                    let selection = PaletteSelection::Builtin(builtin);
                    if ui.radio(active == selection, builtin.label()).clicked() {
                        self.set_palette(selection);
                        ui.close();
                    }
                }
                ui.separator();
                // The custom entry is status, not a choice: the file
                // dialog is the only reload action.
                if let PaletteSelection::Custom(path) = &active {
                    ui.label(rom_display_name(path))
                        .on_hover_text(path.display().to_string());
                }
                if ui.button(t!("menu.config.palette.load")).clicked() {
                    let filter = t!("palette.dialog.filter").to_string();
                    if let Some(path) = rfd::FileDialog::new()
                        .add_filter(&filter, &["pal"])
                        .pick_file()
                    {
                        self.set_palette(PaletteSelection::Custom(path));
                    }
                    ui.close();
                }
                if ui.button(t!("menu.config.palette.about")).clicked() {
                    // Attribution only: it never loads or changes a palette.
                    self.attribution.open();
                    ui.close();
                }
            });
            ui.menu_button(t!("menu.config.zoom"), |ui| {
                let current = self.zoom.zoom();
                for zoom in Zoom::all() {
                    let label = match zoom {
                        Zoom::Fit => t!("menu.config.zoom.fit").into_owned(),
                        Zoom::Fixed(n) => format!("{n}×"),
                    };
                    if ui.radio(current == zoom, label).clicked() {
                        self.set_zoom(ui.ctx(), zoom);
                        ui.close();
                    }
                }
            });
            ui.menu_button(t!("menu.config.video_filter"), |ui| {
                let current = self.video_filter.filter();
                for filter in VideoFilter::ALL {
                    // The upscalers form their own group after the effects.
                    if filter == VideoFilter::Scale2x {
                        ui.separator();
                    }
                    if ui
                        .radio(current == filter, t!(filter.label_key()))
                        .clicked()
                    {
                        self.video_filter.set(filter);
                        ui.close();
                    }
                }
            });
            if ui.button(t!("menu.config.audio")).clicked() {
                self.audio_window_open = true;
                ui.close();
            }
            let mut monitor_open = self.monitor.is_open();
            if ui
                .checkbox(&mut monitor_open, t!("menu.config.apu_monitor"))
                .changed()
            {
                self.monitor.set_open(monitor_open);
                ui.close();
            }
            let mut fullscreen = Self::is_fullscreen(ui.ctx());
            if ui
                .checkbox(&mut fullscreen, t!("menu.config.fullscreen"))
                .changed()
            {
                self.set_fullscreen(ui.ctx(), fullscreen);
                ui.close();
            }
        });
    }

    fn show_frame(
        &mut self,
        ui: &mut Ui,
        fullscreen: bool,
        render_state: Option<&egui_wgpu::RenderState>,
    ) {
        let zoom = self.zoom.zoom();
        let filter = self.video_filter.filter();
        let pixels_per_point = ui.ctx().pixels_per_point();
        // Fullscreen is edge to edge: the default panel margin would leave an
        // 8-point border around the picture, so Fit could never fill the
        // monitor.
        let panel = if fullscreen {
            CentralPanel::no_frame()
        } else {
            CentralPanel::default()
        };
        // The status bar is hidden in fullscreen, but a halt, stop or load
        // failure still has to explain a frozen picture.
        let line = palette_status(
            self.audio.status_text(self.load.status_text()),
            self.palette.error(),
        );
        let failure = self.load.failure_text();
        let overlay = fullscreen_overlay(fullscreen, &line, failure.as_deref());
        let mut frame_area = egui::Rect::ZERO;
        panel.show(ui, |ui| {
            frame_area = ui.available_rect_before_wrap();
            match &self.load {
                LoadState::Running {
                    texture,
                    frame_rgba,
                    ..
                } => {
                    let rect = frame_rect(frame_area, zoom, pixels_per_point);
                    // The wgpu passthrough owns its texture and samples it in
                    // this same pass (the upload precedes the callback); the
                    // egui texture is only the fallback when no callback is
                    // available.
                    let response = if let Some(render_state) = render_state
                        && let Some(gpu) = render_state
                            .renderer
                            .read()
                            .callback_resources
                            .get::<FrameGpu>()
                    {
                        gpu.upload(&render_state.queue, frame_rgba);
                        ui.painter().add(egui_wgpu::Callback::new_paint_callback(
                            rect,
                            FrameCallback { filter },
                        ));
                        ui.allocate_rect(rect, egui::Sense::hover())
                    } else {
                        ui.put(
                            rect,
                            Image::from_texture(texture).fit_to_exact_size(rect.size()),
                        )
                    };
                    if self.rewind_config.overlay()
                        && let (Some(text), Some(timeline)) = (
                            self.load.rewind_overlay_text(),
                            self.load.rewind_timeline_position(),
                        )
                    {
                        draw_rewind_overlay(ui, response.rect, &text, timeline);
                    }
                    if let Some(text) = &overlay {
                        draw_status_overlay(ui, response.rect, text);
                    }
                }
                LoadState::Empty { .. } => {
                    ui.label(t!("status.no_rom_loaded"));
                    if let Some(text) = &overlay {
                        draw_status_overlay(ui, frame_area, text);
                    }
                }
            }
        });
        self.apply_pending_zoom_resize(ui.ctx(), frame_area);
    }

    /// Grow the window to hold the selected fixed Window Zoom plus the menu
    /// and status chrome, clamped to the monitor. Fit never resizes. A window
    /// that is still too small is capped by [`frame_rect`], not clipped.
    fn apply_pending_zoom_resize(&mut self, ctx: &egui::Context, frame_area: egui::Rect) {
        if !std::mem::take(&mut self.pending_zoom_resize) {
            return;
        }
        // Fullscreen owns the viewport size; the fixed level is drawn capped
        // at the monitor instead of resizing the window under it.
        if Self::is_fullscreen(ctx) {
            return;
        }
        let Some(n) = self.zoom.zoom().fixed() else {
            return;
        };
        let points_per_pixel = n as f32 / ctx.pixels_per_point();
        let frame = egui::vec2(
            FRAME_WIDTH as f32 * points_per_pixel,
            FRAME_HEIGHT as f32 * points_per_pixel,
        );
        // Everything outside the frame: menu bar, status bar and margins.
        let viewport = ctx.input(|input| input.viewport_rect().size());
        let chrome = (viewport - frame_area.size()).max(egui::Vec2::ZERO);
        let mut desired = frame + chrome;
        if let Some(monitor) = ctx.input(|input| input.viewport().monitor_size) {
            desired.x = desired.x.min(monitor.x);
            desired.y = desired.y.min(monitor.y);
        }
        ctx.send_viewport_cmd(ViewportCommand::InnerSize(desired));
    }

    /// Feed one key event to the armed capture, or close the Hotkeys window
    /// on `Escape` when no capture is armed. Only called on a pass that
    /// started with the window open, so the key that opened it is not eaten.
    /// A gamepad capture only reacts to `Escape`; other keys belong to the
    /// keyboard cell.
    fn handle_key_capture(&mut self, ui: &Ui) {
        match self.config.capture {
            Some(CaptureRequest::Input(capture)) => {
                let Some(key) = ui.input(|state| captured_key(&state.events)) else {
                    return;
                };
                match capture.kind {
                    BindingKind::Keyboard => {
                        if let Some(notice) = controller_capture_conflict(&self.hotkeys, key) {
                            self.capture_notice = Some((capture.target, notice));
                            return;
                        }
                        match self.input.capture_key(capture.target, key) {
                            CaptureResult::Assigned | CaptureResult::Cancelled => {
                                self.config.capture = None;
                                self.capture_notice = None;
                            }
                            CaptureResult::Conflict(owner) => {
                                self.capture_notice = Some((
                                    capture.target,
                                    Notice::KeyBoundToController {
                                        name: key.name().to_owned(),
                                        target: owner,
                                    },
                                ));
                            }
                        }
                    }
                    BindingKind::Gamepad => {
                        if key == egui::Key::Escape {
                            self.config.capture = None;
                            self.capture_notice = None;
                        }
                    }
                }
            }
            Some(CaptureRequest::RewindPad(_)) => {
                // Escape cancels a pad capture, like the NES gamepad cells.
                if ui.input(|state| {
                    state.events.iter().any(|event| {
                        matches!(
                            event,
                            egui::Event::Key {
                                key: egui::Key::Escape,
                                pressed: true,
                                repeat: false,
                                ..
                            }
                        )
                    })
                }) {
                    self.config.capture = None;
                    self.rewind_notice = None;
                }
            }
            Some(CaptureRequest::Hotkey(command)) => {
                let Some(hotkey) = ui.input(|state| captured_hotkey(&state.events)) else {
                    return;
                };
                let is_mac = ui.ctx().os().is_mac();
                if let Some(notice) = hotkey_capture_conflict(&self.input, hotkey, is_mac) {
                    self.hotkey_notice = Some((command, notice));
                    return;
                }
                match self.hotkeys.capture(command, hotkey) {
                    HotkeyCaptureResult::Assigned | HotkeyCaptureResult::Cancelled => {
                        self.config.capture = None;
                        self.hotkey_notice = None;
                    }
                    HotkeyCaptureResult::Conflict(owner) => {
                        self.hotkey_notice = Some((
                            command,
                            Notice::HotkeyBoundToCommand {
                                hotkey: hotkey.format(is_mac),
                                command: owner,
                            },
                        ));
                    }
                }
            }
            Some(CaptureRequest::RewindKey(command)) => {
                let Some(key) = ui.input(|state| captured_key(&state.events)) else {
                    return;
                };
                // Escape is a normal key here: it is the Cancel default. The
                // armed cell itself cancels a capture.
                match self.rewind_config.capture_key(command, key) {
                    RewindCaptureResult::Assigned => {
                        self.config.capture = None;
                        self.rewind_notice = None;
                    }
                    RewindCaptureResult::Conflict(owner) => {
                        self.rewind_notice = Some((
                            command,
                            BindingKind::Keyboard,
                            Notice::RewindKeyBound {
                                key: key.name().to_owned(),
                                command: owner,
                            },
                        ));
                    }
                }
            }
            None => {
                // With no capture armed, Escape dismisses the Hotkeys window.
                if self.config.is_showing(ConfigWindow::Hotkeys)
                    && ui.input(|state| {
                        state.events.iter().any(|event| {
                            matches!(
                                event,
                                egui::Event::Key {
                                    key: egui::Key::Escape,
                                    pressed: true,
                                    repeat: false,
                                    ..
                                }
                            )
                        })
                    })
                {
                    self.config.close();
                }
            }
        }
    }

    /// Feed the first pad button pressed this pass to the armed gamepad
    /// capture. A NES-cell conflict is refused per port and names the owning
    /// NES button; a Rewind conflict names the owning Rewind command.
    fn handle_gamepad_capture(&mut self, presses: PadPresses) {
        match self.config.capture {
            Some(CaptureRequest::Input(capture)) if capture.kind.is_gamepad() => {
                let Some(pad_button) = captured_pad_button(capture.target, presses) else {
                    return;
                };
                match self.input.capture_gamepad(capture.target, pad_button) {
                    CaptureResult::Assigned | CaptureResult::Cancelled => {
                        self.config.capture = None;
                        self.capture_notice = None;
                    }
                    CaptureResult::Conflict(owner) => {
                        let name = gamepad_button_name(pad_button)
                            .map(str::to_owned)
                            .unwrap_or_else(|| t!("input.that_button").into_owned());
                        self.capture_notice = Some((
                            capture.target,
                            Notice::KeyBoundToController {
                                name,
                                target: owner,
                            },
                        ));
                    }
                }
            }
            Some(CaptureRequest::RewindPad(command)) => {
                // Rewind is Controller 1 only, so only that pad's press counts.
                let Some(press) = presses[PadPort::A.index()] else {
                    return;
                };
                match self.rewind_config.capture_pad(command, press.button) {
                    RewindCaptureResult::Assigned => {
                        self.config.capture = None;
                        self.rewind_notice = None;
                    }
                    RewindCaptureResult::Conflict(owner) => {
                        let name = gamepad_button_name(press.button)
                            .map(str::to_owned)
                            .unwrap_or_else(|| t!("input.that_button").into_owned());
                        self.rewind_notice = Some((
                            command,
                            BindingKind::Gamepad,
                            Notice::RewindButtonBound {
                                name,
                                command: owner,
                            },
                        ));
                    }
                }
            }
            _ => {}
        }
    }

    /// The Config > Input... window: one section per controller, one row per
    /// NES button. Each port section names its connected pad and each row has
    /// a keyboard and a gamepad cell.
    fn show_input_window(&mut self, ui: &mut Ui) {
        let pad_names = self
            .gamepads
            .as_ref()
            .map(Gamepads::pad_names)
            .unwrap_or([None, None]);
        let connected_pads = self
            .gamepads
            .as_ref()
            .map(Gamepads::connected_pads)
            .unwrap_or_default();
        let gamepad_error = self.gamepad_error.clone();
        self.show_config_window(
            ui,
            ConfigWindow::Input,
            &t!("input.title"),
            |app, ui, close_requested| {
                // The same precedence banner heads the Hotkeys window.
                ui.label(t!("common.precedence_banner"));
                ui.separator();
                for port in PadPort::ALL {
                    ui.heading(t!("input.controller", port = port.number()));
                    let pinned_name = app.input.pin(port).map(|pin| pin.name.clone());
                    match pad_status(
                        pad_names[port.index()].as_deref(),
                        gamepad_error.as_deref(),
                        pinned_name.as_deref(),
                    ) {
                        PadStatus::Unavailable(error) => {
                            ui.colored_label(
                                Color32::RED,
                                t!("input.gamepad_unavailable", error = error),
                            );
                        }
                        PadStatus::Connected(name) => {
                            ui.label(t!("input.gamepad", name = name));
                        }
                        PadStatus::WaitingFor(name) => {
                            ui.weak(t!("input.waiting_for", name = name));
                        }
                        PadStatus::Waiting => {
                            ui.weak(t!("input.no_gamepad"));
                        }
                    }
                    app.pin_selector(ui, port, &connected_pads);
                    for button in BUTTONS {
                        app.binding_row(ui, port, button, false, &pad_names);
                    }
                    ui.add_space(4.0);
                    ui.label(t!("input.turbo"));
                    for button in TURBO_BUTTONS {
                        app.binding_row(ui, port, button, true, &pad_names);
                    }
                    ui.separator();
                }
                ui.horizontal(|ui| {
                    if ui.button(t!("input.reset_defaults")).clicked() {
                        app.input.reset_defaults();
                        app.config.capture = None;
                        app.capture_notice = None;
                        app.pin_notice = None;
                    }
                    if ui.button(t!("input.close")).clicked() {
                        *close_requested = true;
                    }
                });
            },
        );
    }

    /// The Config > Hotkeys... window: one row per command with a clickable
    /// capture cell, Clear, and Reset Defaults. The shared config-window state
    /// pauses emulation and suppresses controller input while it is open.
    ///
    /// It stays in this file beside the Input window and the app state both
    /// drive; extracting only Hotkeys would split two parallel surfaces.
    fn show_hotkeys_window(&mut self, ui: &mut Ui) {
        let is_mac = ui.ctx().os().is_mac();
        self.show_config_window(
            ui,
            ConfigWindow::Hotkeys,
            &t!("hotkeys.title"),
            |app, ui, close_requested| {
                ui.label(t!("common.precedence_banner"));
                ui.separator();
                for command in HotkeyCommand::ALL {
                    ui.horizontal(|ui| {
                        ui.add_sized([96.0, 20.0], egui::Label::new(command.label()));
                        let armed = app.config.capture == Some(CaptureRequest::Hotkey(command));
                        let cell = if armed {
                            t!("hotkeys.press_a_key").to_string()
                        } else {
                            app.hotkeys
                                .binding(command)
                                .map(|hotkey| hotkey.format(is_mac))
                                .unwrap_or_else(|| t!("hotkeys.unbound").to_string())
                        };
                        if ui.selectable_label(armed, cell).clicked() {
                            app.config.capture = Some(CaptureRequest::Hotkey(command));
                            app.hotkey_notice = None;
                        }
                        if ui.small_button(t!("hotkeys.clear")).clicked() {
                            app.hotkeys.clear(command);
                            if armed {
                                app.config.capture = None;
                            }
                            app.hotkey_notice = None;
                        }
                        if let Some((notice_command, notice)) = &app.hotkey_notice
                            && *notice_command == command
                        {
                            ui.colored_label(Color32::RED, notice.text());
                        }
                    });
                }
                ui.separator();
                ui.horizontal(|ui| {
                    if ui.button(t!("hotkeys.reset_defaults")).clicked() {
                        app.hotkeys.reset_defaults();
                        app.config.capture = None;
                        app.hotkey_notice = None;
                    }
                    if ui.button(t!("hotkeys.close")).clicked() {
                        *close_requested = true;
                    }
                });
            },
        );
    }

    /// The Config > Rewind... window: enablement, depth, overlay, the memory
    /// estimate, Controller 1 pad bindings and the modal keyboard bindings.
    /// The shared config-window state pauses emulation and suppresses
    /// controller input while it is open.
    fn show_rewind_window(&mut self, ui: &mut Ui) {
        let has_pad = self
            .gamepads
            .as_ref()
            .is_some_and(|gamepads| gamepads.pad_names()[PadPort::A.index()].is_some());
        self.show_config_window(
            ui,
            ConfigWindow::Rewind,
            &t!("rewind.title"),
            |app, ui, close_requested| {
                let mut enabled = app.rewind_config.enabled();
                if ui.checkbox(&mut enabled, t!("rewind.enable")).changed() {
                    app.set_rewind_enabled(enabled);
                }
                let mut overlay = app.rewind_config.overlay();
                if ui
                    .checkbox(&mut overlay, t!("rewind.overlay_toggle"))
                    .changed()
                {
                    app.rewind_config.set_overlay(overlay);
                }
                ui.horizontal(|ui| {
                    ui.label(t!("rewind.depth"));
                    let mut depth = app.rewind_config.depth_seconds();
                    let response = ui.add(
                        egui::Slider::new(&mut depth, MIN_DEPTH_SECONDS..=MAX_DEPTH_SECONDS)
                            .suffix(t!("rewind.seconds_suffix")),
                    );
                    if depth != app.rewind_config.depth_seconds() {
                        app.set_rewind_depth(depth);
                    }
                    // Like Output Gain: live while dragging, persisted once.
                    if response.drag_stopped() || response.lost_focus() {
                        app.rewind_config.save();
                    }
                });
                let megabytes = app.rewind_memory_estimate() as f64 / (1024.0 * 1024.0);
                ui.label(t!(
                    "rewind.memory_estimate",
                    megabytes = format!("{megabytes:.1}")
                ));
                ui.separator();
                ui.heading(t!("rewind.pad_section"));
                for command in RewindCommand::ALL {
                    app.rewind_binding_row(ui, command, BindingKind::Gamepad, has_pad);
                }
                ui.separator();
                ui.heading(t!("rewind.keyboard_section"));
                ui.label(t!("rewind.keyboard_hint"));
                for command in RewindCommand::ALL {
                    app.rewind_binding_row(ui, command, BindingKind::Keyboard, has_pad);
                }
                ui.separator();
                ui.horizontal(|ui| {
                    if ui.button(t!("rewind.reset_defaults")).clicked() {
                        app.rewind_config.reset_defaults();
                        app.config.capture = None;
                        app.rewind_notice = None;
                        app.load.set_rewind_depth(app.rewind_config.depth_seconds());
                    }
                    if ui.button(t!("rewind.close")).clicked() {
                        *close_requested = true;
                    }
                });
            },
        );
        // The depth slider persists when its interaction ends; a window
        // closed mid-interaction still saves the last value it applied.
        if !self.config.is_showing(ConfigWindow::Rewind) {
            self.rewind_config.save();
        }
    }

    /// Estimated Rewind Buffer bytes at the configured depth: the live
    /// buffer's own mean snapshot size when a machine runs, the nominal size
    /// otherwise.
    fn rewind_memory_estimate(&self) -> usize {
        match &self.load {
            LoadState::Running { rewind, .. } => rewind.estimated_bytes(),
            LoadState::Empty { .. } => rewind::estimated_bytes(
                self.rewind_config.capacity(),
                rewind::NOMINAL_SNAPSHOT_BYTES,
            ),
        }
    }

    /// One Rewind binding row: the command label, its pad or keyboard cell
    /// and Clear. Clicking an armed cell cancels its capture.
    fn rewind_binding_row(
        &mut self,
        ui: &mut Ui,
        command: RewindCommand,
        kind: BindingKind,
        has_pad: bool,
    ) {
        let request = kind.rewind_capture(command);
        ui.horizontal(|ui| {
            ui.add_sized([96.0, 20.0], egui::Label::new(command.label()));
            let armed = self.config.capture == Some(request);
            let bound = match kind {
                BindingKind::Keyboard => self
                    .rewind_config
                    .key_binding(command)
                    .map(|key| key.name().to_owned()),
                BindingKind::Gamepad => self
                    .rewind_config
                    .pad_binding(command)
                    .and_then(gamepad_button_name)
                    .map(str::to_owned),
            };
            let cell = if armed {
                match (kind, has_pad) {
                    (BindingKind::Keyboard, _) => t!("rewind.press_key").into_owned(),
                    (BindingKind::Gamepad, false) => t!("rewind.no_gamepad_capture").into_owned(),
                    (BindingKind::Gamepad, true) => t!("rewind.press_pad_button").into_owned(),
                }
            } else {
                bound.unwrap_or_else(|| t!("rewind.unbound").into_owned())
            };
            if ui.selectable_label(armed, cell).clicked() {
                if armed {
                    self.config.capture = None;
                } else {
                    self.config.capture = Some(request);
                }
                self.rewind_notice = None;
            }
            if ui.small_button(t!("rewind.clear")).clicked() {
                kind.clear_rewind(&mut self.rewind_config, command);
                if armed {
                    self.config.capture = None;
                }
                self.rewind_notice = None;
            }
            if let Some((notice_command, notice_kind, notice)) = &self.rewind_notice
                && *notice_command == command
                && *notice_kind == kind
            {
                ui.colored_label(Color32::RED, notice.text());
            }
        });
    }

    /// Draw a config window and close the shared config state when its
    /// title-bar close button or its Close button dismisses it. `body` draws
    /// the contents and may set `close_requested`.
    fn show_config_window(
        &mut self,
        ui: &mut Ui,
        window: ConfigWindow,
        title: &str,
        body: impl FnOnce(&mut Self, &mut Ui, &mut bool),
    ) {
        let mut open = self.config.is_showing(window);
        let mut close_requested = false;
        egui::Window::new(title)
            .open(&mut open)
            .collapsible(false)
            .resizable(false)
            .show(ui.ctx(), |ui| body(self, ui, &mut close_requested));
        if close_requested {
            open = false;
        }
        if !open {
            self.config.close();
        }
    }

    /// The Config > Font... window: a filter box, the installed family list,
    /// a size slider, preview text, and Cancel/Accept. The draft restyles the
    /// whole UI live; only Accept persists it.
    fn show_font_window(&mut self, ui: &mut Ui) {
        if !self.font_window.is_open() {
            return;
        }
        // Discovery is lazy: it runs the first time the window is shown and
        // the database stays cached on the app afterwards.
        let families = self.system_fonts().families();
        let mut open = true;
        let mut cancel_requested = false;
        let mut accept_requested = false;
        let mut chosen_family: Option<String> = None;
        egui::Window::new(t!("font_window.title"))
            .open(&mut open)
            .collapsible(false)
            .resizable(false)
            .show(ui.ctx(), |ui| {
                let mut size = self.font_window.draft().size;
                if ui
                    .add(
                        egui::Slider::new(&mut size, font::MIN_BASE_SIZE..=font::MAX_BASE_SIZE)
                            .text(t!("font_window.size")),
                    )
                    .changed()
                {
                    self.font_window.choose_size(size);
                    // The styles are applied at the start of the next pass.
                    ui.ctx().request_repaint();
                }
                ui.separator();
                ui.horizontal(|ui| {
                    ui.label(t!("font_window.family"));
                    ui.add(
                        egui::TextEdit::singleline(&mut self.font_filter)
                            .hint_text(t!("font_window.filter_placeholder")),
                    );
                });
                egui::ScrollArea::vertical()
                    .max_height(180.0)
                    .show(ui, |ui| {
                        for family in families
                            .iter()
                            .filter(|family| font::matches_filter(family, &self.font_filter))
                        {
                            let selected =
                                self.font_window.draft().family.as_deref() == Some(family.as_str());
                            if ui.selectable_label(selected, family).clicked() {
                                chosen_family = Some(family.clone());
                            }
                        }
                    });
                ui.separator();
                ui.label(t!("font_window.preview"));
                ui.heading(t!("font_window.preview_heading"));
                ui.label(t!("font_window.preview_body"));
                ui.small(t!("font_window.preview_small"));
                ui.monospace(t!("font_window.preview_monospace"));
                ui.separator();
                ui.horizontal(|ui| {
                    if ui.button(t!("font_window.cancel")).clicked() {
                        cancel_requested = true;
                    }
                    if ui.button(t!("font_window.accept")).clicked() {
                        accept_requested = true;
                    }
                });
            });
        if let Some(family) = chosen_family {
            self.font_window.choose_family(Some(family));
            ui.ctx().request_repaint();
        }
        // The title bar's close button behaves like Cancel: a draft is never
        // persisted by merely closing the window.
        if !open || cancel_requested {
            self.font_window.cancel();
            ui.ctx().request_repaint();
        } else if accept_requested && let Some(accepted) = self.font_window.accept() {
            self.font.set(accepted);
            ui.ctx().request_repaint();
        }
    }

    /// The Config > Audio... window: non-modal live playback settings. Unlike
    /// the Input/Hotkeys/Rewind windows it never pauses emulation or suppresses
    /// input, and it is independent of the APU Monitor.
    fn show_audio_window(&mut self, ui: &mut Ui) {
        if !self.audio_window_open {
            return;
        }
        let mut open = true;
        egui::Window::new(t!("audio_window.title"))
            .open(&mut open)
            .collapsible(false)
            .resizable(false)
            .default_size([360.0, 280.0])
            .show(ui.ctx(), |ui| {
                // Live while dragging (the in-memory value applies every
                // frame), persisted only when the interaction ends.
                let mut gain = self.audio_config.gain();
                let response = ui.add(
                    egui::Slider::new(&mut gain, audio::MIN_GAIN..=audio::MAX_GAIN)
                        .text(t!("audio_window.gain"))
                        .fixed_decimals(2),
                );
                if gain != self.audio_config.gain() {
                    self.audio_config.set_gain(gain);
                }
                if response.drag_stopped() || response.lost_focus() {
                    self.audio_config.save_gain();
                }
                ui.separator();
                // The APU Sample Rate applies immediately: a running game is
                // swapped to a machine and stream at the new rate in one
                // transaction, and a failure leaves the applied rate (and so
                // this dropdown) unchanged.
                ui.horizontal(|ui| {
                    ui.label(t!("audio_window.sample_rate"));
                    let mut sample_rate = self.audio_config.sample_rate();
                    egui::ComboBox::from_id_salt("audio_sample_rate")
                        .selected_text(format!("{sample_rate} Hz"))
                        .show_ui(ui, |ui| {
                            for offered in OFFERED_SAMPLE_RATES {
                                ui.selectable_value(
                                    &mut sample_rate,
                                    offered,
                                    format!("{offered} Hz"),
                                );
                            }
                        });
                    if sample_rate != self.audio_config.sample_rate() {
                        self.set_sample_rate(sample_rate);
                    }
                });
                ui.separator();
                ui.label(t!("audio_window.stereo"));
                // The Stereo section holds both mutually exclusive strategies:
                // the core's per-channel mix and the sink-side widener.
                let mut mix = self.audio_config.stereo_mix_enabled();
                if ui
                    .checkbox(&mut mix, t!("audio_window.stereo_mix"))
                    .changed()
                {
                    self.set_stereo_mix_enabled(mix);
                }
                let widener_available = !self.audio_config.stereo_mix_enabled();
                ui.add_enabled_ui(widener_available, |ui| {
                    // Toggling reopens the stream for the widener's device
                    // config; the slider applies live and persists when the
                    // interaction ends, matching Output Gain.
                    let mut enabled = self.audio_config.stereo_enabled();
                    if ui
                        .checkbox(&mut enabled, t!("audio_window.stereo_widener"))
                        .changed()
                    {
                        self.set_stereo_enabled(enabled);
                    }
                    let mut width = self.audio_config.stereo_width();
                    let response = ui.add_enabled(
                        self.audio_config.stereo_enabled(),
                        egui::Slider::new(&mut width, MIN_STEREO_WIDTH..=MAX_STEREO_WIDTH)
                            .text(t!("audio_window.stereo_width"))
                            .fixed_decimals(2),
                    );
                    if width != self.audio_config.stereo_width() {
                        self.audio_config.set_stereo_width(width);
                        let effective = self.audio_config.effective_width();
                        self.audio.set_stereo_width(effective);
                    }
                    if response.drag_stopped() || response.lost_focus() {
                        self.audio_config.save_stereo_widener();
                    }
                });
            });
        if !open {
            self.audio_window_open = false;
        }
    }

    /// The Config > APU Monitor... window: a non-modal, live scope that
    /// keeps emulation running (unlike the Input window). Its open state is
    /// runtime-only; closing it drops the core trace and clears history.
    fn show_apu_monitor(&mut self, ui: &mut Ui) {
        if !self.monitor.is_open() {
            return;
        }
        let mut open = true;
        egui::Window::new(t!("apu_monitor.title"))
            .open(&mut open)
            .collapsible(false)
            .resizable(true)
            .default_size([480.0, 620.0])
            .show(ui.ctx(), |ui| {
                let mut frozen = self.monitor.is_frozen();
                if ui.checkbox(&mut frozen, t!("apu_monitor.freeze")).changed() {
                    self.monitor.set_frozen(frozen);
                }
                ui.separator();
                self.draw_apu_monitor(ui);
            });
        if !open {
            self.monitor.set_open(false);
        }
    }

    /// Draw the channel graphs from the machine's active trace. Read-only:
    /// the trace serves two slices, so drawing copies nothing.
    fn draw_apu_monitor(&self, ui: &mut Ui) {
        let trace = match &self.load {
            LoadState::Running { machine, .. } => machine.mcu().apu_trace(),
            LoadState::Empty { .. } => None,
        };
        let Some(trace) = trace else {
            ui.label(t!("apu_monitor.no_trace"));
            return;
        };
        egui::ScrollArea::vertical()
            .auto_shrink([false, false])
            .show(ui, |ui| {
                for channel in ApuTraceChannel::ALL {
                    let ring = trace.channel(channel);
                    let (oldest, newest) = ring.slices();
                    draw_step_graph(ui, channel, oldest, newest);
                }
                // The mixed ring is fed from the same frames as the channel
                // rings, so all six graphs share one time window.
                let mixed = self.monitor.mixed();
                let (oldest, newest) = mixed.slices();
                debug_assert_eq!(oldest.len() + newest.len(), mixed.len());
                draw_line_graph(
                    ui,
                    &t!("apu_monitor.mixed"),
                    mixed.extremes(),
                    oldest,
                    newest,
                );
            });
    }

    /// The Pad Pin dropdown for one controller: Automatic, every connected
    /// pad, and the current pin's label even while that pad is absent.
    fn pin_selector(&mut self, ui: &mut Ui, port: PadPort, connected: &[ConnectedPad]) {
        let current = self.input.pin(port).cloned();
        let selected_text = current.as_ref().map_or_else(
            || t!("input.automatic").into_owned(),
            |pin| pad_label(&pin.name, pin.uuid),
        );
        ui.horizontal(|ui| {
            ui.label(t!("input.pad"));
            egui::ComboBox::from_id_salt(("pad_pin", port.index()))
                .selected_text(selected_text)
                .show_ui(ui, |ui| {
                    if ui
                        .selectable_label(current.is_none(), t!("input.automatic"))
                        .clicked()
                    {
                        self.change_pin(port, None);
                    }
                    for pad in connected {
                        let selected = current.as_ref().is_some_and(|pin| pin.uuid == pad.uuid);
                        let name = pad_label(&pad.name, pad.uuid);
                        let label = match pad.port {
                            Some(assigned) if assigned != port => t!(
                                "input.pad_on_controller",
                                name = name,
                                port = assigned.number()
                            )
                            .into_owned(),
                            _ => name,
                        };
                        if ui.selectable_label(selected, label).clicked() {
                            self.change_pin(
                                port,
                                Some(PadPin {
                                    uuid: pad.uuid,
                                    name: pad.name.clone(),
                                }),
                            );
                        }
                    }
                });
        });
        if let Some((notice_port, notice)) = &self.pin_notice
            && *notice_port == port
        {
            ui.colored_label(Color32::RED, notice.text());
        }
    }

    /// Apply one pin change, keeping the refusal next to the port it was made
    /// on. The adapter reconciles on the next poll, which reserves or frees
    /// the slot.
    fn change_pin(&mut self, port: PadPort, pin: Option<PadPin>) {
        match self.input.set_pin(port, pin) {
            Ok(()) => self.pin_notice = None,
            Err(owner) => {
                self.pin_notice = Some((port, Notice::PadPinned { port: owner }));
            }
        }
    }

    /// One NES button's row: name, keyboard cell, gamepad cell. Turbo rows
    /// reuse the cells for the Turbo slots.
    fn binding_row(
        &mut self,
        ui: &mut Ui,
        port: PadPort,
        button: Button,
        turbo: bool,
        pad_names: &[Option<String>; PadPort::ALL.len()],
    ) {
        let target = if turbo {
            BindingTarget::turbo(port, button)
        } else {
            BindingTarget::new(port, button)
        };
        ui.horizontal(|ui| {
            ui.add_sized([64.0, 20.0], egui::Label::new(target.label()));
            self.binding_cell(ui, target, BindingKind::Keyboard, pad_names);
            self.binding_cell(ui, target, BindingKind::Gamepad, pad_names);
            if let Some((notice_target, notice)) = &self.capture_notice
                && *notice_target == target
            {
                ui.colored_label(Color32::RED, notice.text());
            }
        });
    }

    /// One editable binding cell: click to arm capture, Clear to unbind. A
    /// gamepad cell only offers capture when the target port has a pad.
    fn binding_cell(
        &mut self,
        ui: &mut Ui,
        target: BindingTarget,
        kind: BindingKind,
        pad_names: &[Option<String>; PadPort::ALL.len()],
    ) {
        let armed = self.config.capture == Some(CaptureRequest::Input(Capture { target, kind }));
        let has_pad = pad_names[target.port.index()].is_some();
        let bound = match (kind, target.turbo) {
            (BindingKind::Keyboard, false) => self
                .input
                .keyboard_binding(target.port, target.button)
                .map(|key| key.name().to_owned()),
            (BindingKind::Keyboard, true) => self
                .input
                .turbo_keyboard_binding(target.port, target.button)
                .map(|key| key.name().to_owned()),
            (BindingKind::Gamepad, false) => self
                .input
                .gamepad_binding(target.port, target.button)
                .and_then(gamepad_button_name)
                .map(str::to_owned),
            (BindingKind::Gamepad, true) => self
                .input
                .turbo_gamepad_binding(target.port, target.button)
                .and_then(gamepad_button_name)
                .map(str::to_owned),
        };
        let cell = match kind {
            BindingKind::Keyboard if armed => t!("input.press_key").into_owned(),
            BindingKind::Gamepad if armed && !has_pad => {
                t!("input.no_gamepad_capture").into_owned()
            }
            BindingKind::Gamepad if armed => t!("input.press_pad_button").into_owned(),
            _ => bound.unwrap_or_else(|| t!("input.unbound").into_owned()),
        };
        if ui.selectable_label(armed, cell).clicked() {
            self.config.capture = Some(CaptureRequest::Input(Capture { target, kind }));
            self.capture_notice = None;
        }
        if ui.small_button(t!("input.clear")).clicked() {
            match (kind, target.turbo) {
                (BindingKind::Keyboard, false) => {
                    self.input.clear_keyboard(target.port, target.button)
                }
                (BindingKind::Keyboard, true) => {
                    self.input.clear_turbo_keyboard(target.port, target.button)
                }
                (BindingKind::Gamepad, false) => {
                    self.input.clear_gamepad(target.port, target.button)
                }
                (BindingKind::Gamepad, true) => {
                    self.input.clear_turbo_gamepad(target.port, target.button)
                }
            }
            if armed {
                self.config.capture = None;
            }
            self.capture_notice = None;
        }
    }
}

/// Why a controller key capture is refused: an unmodified hotkey already owns
/// the key. Modified hotkeys may share the base key with a controller Binding.
fn controller_capture_conflict(hotkeys: &HotkeysConfig, key: egui::Key) -> Option<Notice> {
    hotkeys
        .unmodified_owner(key)
        .map(|command| Notice::KeyBoundToHotkey {
            key: key.name().to_owned(),
            command,
        })
}

/// Why a hotkey capture is refused: an unmodified hotkey would collide with a
/// controller Binding (normal or Turbo, either port). A modified hotkey is
/// reserved for hotkeys and may share the base key.
fn hotkey_capture_conflict(input: &InputConfig, hotkey: Hotkey, is_mac: bool) -> Option<Notice> {
    if hotkey.modifiers.is_modified() {
        return None;
    }
    input
        .keyboard_owner(hotkey.key)
        .map(|target| Notice::HotkeyBoundToController {
            hotkey: hotkey.format(is_mac),
            target,
        })
}

impl App for NesGuiApp {
    /// eframe runs no `ui` pass while the window is hidden or minimized, but
    /// still calls `logic` for a requested repaint: the only chance to
    /// release the idle assertion when the game is minimized.
    fn logic(&mut self, _ctx: &egui::Context, frame: &mut eframe::Frame) {
        self.sync_idle_inhibition(frame);
    }

    fn ui(&mut self, ui: &mut Ui, frame: &mut eframe::Frame) {
        // Derive every text style from one size before drawing: the menu bar,
        // the Font window and the status bar are separate Uis, so only a
        // global style reaches all of them. The draft previews while the Font
        // window is open; otherwise the accepted size applies.
        font::apply(
            ui.ctx(),
            self.font_window.preview_size(self.font.base_size()),
        );
        self.sync_preview_font(ui.ctx());

        // Capture only feeds from a pass that started with a config window
        // open: the click/key that opened it must not also arm or bind a cell.
        let config_was_open = self.config.is_open();
        // Fullscreen hides the chrome; an OS- or window-manager-initiated
        // exit flips the viewport flag and the next pass draws it again.
        let fullscreen = Self::is_fullscreen(ui.ctx());
        // Leaving fullscreen puts back the windowed size tracked on earlier
        // windowed passes, however it was left. One pass later, so the
        // viewport has already left fullscreen when the size command lands.
        if let Some(size) = self
            .windowed_size
            .observe(fullscreen, ui.ctx().viewport_rect().size())
        {
            ui.ctx().send_viewport_cmd(ViewportCommand::InnerSize(size));
        }
        // A popup open at the start of this pass consumes `Escape` when egui
        // closes it, so the same press must not also leave fullscreen.
        let popup_was_open = menu_popup_open(ui.ctx());
        // The config surface that consumed `Escape` this pass, if any: the
        // decision is taken before `handle_key_capture` closes a window.
        let escape_consumed_by_config = self.config.consumes_escape();
        if fullscreen {
            self.show_floating_menu(ui.ctx(), popup_was_open);
        } else {
            self.menu_bar_rect = None;
            self.show_menu(ui);
        }

        if config_was_open {
            self.handle_key_capture(ui);
        } else {
            self.handle_hotkeys(ui);
        }
        self.handle_escape_fullscreen(ui, popup_was_open, escape_consumed_by_config);

        // A menu or hotkey reset clears the buffer and with it the mode; leave
        // Rewind Mode's temporary mute and pacing behind too, so audio cannot
        // stay muted after the mode is gone.
        if self.audio.rewind_muted() && !self.load.rewind_active() {
            self.finish_rewind();
        }

        // Opening a config window clears every Turbo latch and ends every
        // keyboard hold: the releases are trusted now because no later event
        // will deliver them while the window swallows input. Feed them through
        // the resolver first so a Turbo count drops before its latch clears.
        if !config_was_open && self.config.is_open() {
            // A config window pauses the machine: Rewind Mode never survives
            // that pause, so cancel it and end its mute/pacing session now.
            leave_rewind_for_config(&mut self.load, &mut self.audio, &mut self.pacer);
            let mut immediate = Vec::new();
            let releases = self.held_keys.release_all(&self.input);
            self.feed_edges(releases, &mut immediate);
            immediate.extend(self.turbo.clear_all());
            self.load.forward_pad_edges(immediate);
        }

        // A window that lost focus may never deliver the key/pad releases
        // behind a hold or latch; drop them rather than fire unseen.
        if !ui.ctx().input(|state| state.focused)
            && (self.turbo.any_active() || self.held_keys.any_held())
        {
            let mut immediate = Vec::new();
            let releases = self.held_keys.release_all(&self.input);
            self.feed_edges(releases, &mut immediate);
            immediate.extend(self.turbo.clear_all());
            self.load.forward_pad_edges(immediate);
        }

        // Poll pads once per pass while a machine is loaded or a config
        // window is open (capture needs fresh pad state). Held-state diffing,
        // hotplug and disconnect releases all happen in the adapter; while the
        // window is open its edges are generated but suppressed with all other
        // emulator input.
        let capturing_pad = self.config.capture.is_some_and(CaptureRequest::wants_pad);
        let mut pad_edges = Vec::new();
        let mut turbo_edges = Vec::new();
        let mut pad_rewind = gamepad::PadRewind::default();
        if (self.config.is_open() || matches!(self.load, LoadState::Running { .. }))
            && let Some(gamepads) = &mut self.gamepads
        {
            let poll = gamepads.poll(&self.input, &self.rewind_config, capturing_pad);
            pad_edges = poll.edges;
            turbo_edges = poll.turbo;
            pad_rewind = poll.rewind;
            if capturing_pad {
                self.handle_gamepad_capture(poll.presses);
            }
        }

        if self.config.is_showing(ConfigWindow::Input) {
            self.show_input_window(ui);
        }
        if self.config.is_showing(ConfigWindow::Hotkeys) {
            self.show_hotkeys_window(ui);
        }
        if self.config.is_showing(ConfigWindow::Rewind) {
            self.show_rewind_window(ui);
        }
        self.show_font_window(ui);
        self.show_audio_window(ui);
        self.show_apu_monitor(ui);
        // Enable the tap only while the monitor is open; enabling is
        // idempotent, closing drops the trace and its history.
        sync_apu_trace(&mut self.load, &self.monitor);

        let config_open = self.config.is_open();
        if config_open {
            // Suppressed input still changes pad held state. Keep the release
            // edges so closing the window cannot strand a pressed button.
            self.config.suppress(pad_edges);
            for edge in turbo_edges {
                if let TurboEdge::Cancel(port) = edge {
                    let releases = self.turbo.clear_port(port);
                    self.load.forward_pad_edges(releases);
                }
            }
            // Continuous repaint keeps a gamepad/key capture responsive.
            ui.ctx().request_repaint();
        } else {
            if config_was_open {
                // Closing resumes: re-arm pacing so the paused span is not
                // replayed as a catch-up burst, and drop the capture state.
                self.pacer = FramePacer::new(Instant::now());
                self.config.close();
                self.capture_notice = None;
                self.pin_notice = None;
                if let Some(gamepads) = &mut self.gamepads {
                    gamepads.forget_held();
                }
                let releases = self.turbo.clear_all();
                self.load.forward_pad_edges(releases);
            }

            // Rewind Mode is modal over Controller 1's pad and the modal
            // keys: Y or the Rewind key enters or steps, A or Commit resumes,
            // B or Cancel returns. Every other controller edge is suppressed
            // while it is active, and the pass that enters or leaves is
            // suppressed too, so the same A/B press never reaches the NES
            // controller.
            let was_rewinding = self.load.rewind_active();
            // The Rewind key also enters from normal play; Commit and Cancel
            // are dropped there by the routing.
            let key_command = self.rewind_key_command(ui);
            // Only Rewind repeats while held: Commit and Cancel are one-shot.
            let rewind_held = pad_rewind.held || (was_rewinding && self.rewind_key_held(ui));
            let rewinding = RewindInput::route(
                was_rewinding,
                self.rewind_config.enabled(),
                pad_rewind.pressed,
                key_command,
                rewind_held,
            );
            let mut handled = was_rewinding;
            if was_rewinding {
                match rewinding.command {
                    Some(RewindCommand::Rewind) => {
                        self.load.step_rewind();
                    }
                    Some(RewindCommand::Commit) if self.load.commit_rewind() => {
                        self.finish_rewind();
                    }
                    Some(RewindCommand::Cancel) if self.load.cancel_rewind() => {
                        self.finish_rewind();
                    }
                    _ => {}
                }
                // Holding Y keeps scrubbing; release stops at once.
                if self.load.rewind_active() {
                    if rewinding.held {
                        self.load.hold_rewind(Instant::now());
                    } else {
                        self.load.release_rewind_hold();
                    }
                }
            } else if rewinding.enters && self.load.enter_rewind() {
                self.begin_rewind();
                handled = true;
            }

            if handled {
                // Paused: keep polling the pad for the next command and
                // forward nothing to the machine this pass. A pad that leaves
                // still clears its Turbo latches: its releases may never come.
                self.clear_lost_pad_turbo(turbo_edges);
                ui.ctx().request_repaint();
            } else {
                let key_input =
                    ui.input(|state| self.held_keys.route(&state.events, &self.input, false));
                let mut immediate = Vec::new();
                let pending = self.config.take_pending_releases();
                self.feed_edges(pending, &mut immediate);
                self.feed_edges(pad_edges, &mut immediate);
                for edge in turbo_edges {
                    match edge {
                        TurboEdge::Press(port, button) => self.turbo.toggle(port, button),
                        TurboEdge::Cancel(port) => immediate.extend(self.turbo.clear_port(port)),
                    }
                }
                self.feed_edges(key_input.edges, &mut immediate);
                for (port, button) in key_input.turbo {
                    self.turbo.toggle(port, button);
                }
                self.load.forward_pad_edges(immediate);

                // Repaints are event- and display-driven; the pacer decides how many
                // emulated frames are actually due so audio production matches the
                // device consuming it. Turbo resolves per frame, never per repaint.
                let now = Instant::now();
                for _ in 0..self.pacer.steps(now) {
                    self.load.forward_pad_edges(self.turbo.step_frame());
                    self.load.step_frame_with_capture(
                        self.audio.output_mut(),
                        &mut self.monitor,
                        self.audio_config.gain(),
                        self.rewind_config.enabled(),
                    );
                }
                if self.load.is_halted() {
                    let releases = self.turbo.clear_all();
                    self.load.forward_pad_edges(releases);
                }
            }
        }

        // A Rewind session released held keys. Once the mode and any config
        // pause are over, re-press the ones still physically down so they work
        // again without a new press, mirroring the pad's re-poll.
        if self.pending_key_resume && !self.config.is_open() && !self.load.rewind_active() {
            self.pending_key_resume = false;
            let down = ui.input(|state| state.keys_down.clone());
            let edges = self
                .held_keys
                .resume(&self.input, |key| down.contains(&key));
            self.load.forward_pad_edges(edges);
        }

        // The status bar is drawn after stepping: a `Stop`/`Halt` result sets
        // its status during the step, and the halted pass requests no further
        // repaint, so drawing it earlier would leave the old text on screen.
        // Fullscreen hides it; a halt, stop or load failure still overlays the
        // picture through `fullscreen_overlay`.
        if !fullscreen {
            Panel::bottom("status_bar").show(ui, |ui| {
                let mut status = palette_status(
                    self.audio.status_text(self.load.status_text()),
                    self.palette.error(),
                );
                if let Some(suffix) = self.turbo.status_suffix() {
                    status.push_str(&suffix);
                }
                ui.label(status);
            });
        }

        self.show_frame(ui, fullscreen, frame.wgpu_render_state());

        if self.load.wants_repaint() && !self.config.is_open() && !self.load.rewind_active() {
            ui.ctx()
                .request_repaint_after(self.pacer.time_until_next(Instant::now()));
        }

        // Hold the OS awake exactly while gameplay runs. Stepping stops on
        // halt, config windows and Rewind Mode; `logic` covers minimized.
        self.sync_idle_inhibition(frame);

        // Drawn last so it sits above the menu bar, frame and status bar.
        self.attribution.show(ui.ctx());
    }
}

/// The translated channel name, looked up per channel in the catalog. `DMC`
/// is an abbreviation rather than a word, so both catalogs keep its value
/// verbatim.
fn channel_label(channel: ApuTraceChannel) -> String {
    let label = match channel {
        ApuTraceChannel::Pulse1 => t!("apu_monitor.channel.pulse_1"),
        ApuTraceChannel::Pulse2 => t!("apu_monitor.channel.pulse_2"),
        ApuTraceChannel::Triangle => t!("apu_monitor.channel.triangle"),
        ApuTraceChannel::Noise => t!("apu_monitor.channel.noise"),
        ApuTraceChannel::Dmc => t!("apu_monitor.channel.dmc"),
    };
    label.to_string()
}

/// The mixed graph's extremes readout: one catalog entry around the fixed
/// signed three-decimal numbers, so a translation can reorder the words.
fn extremes_readout(pair: Option<MinMax<f32>>) -> String {
    match pair {
        Some(pair) => t!(
            "apu_monitor.extremes",
            min = format_extreme(pair.min),
            max = format_extreme(pair.max)
        )
        .to_string(),
        None => t!("apu_monitor.extremes_empty").to_string(),
    }
}

/// Paint one sample-and-hold step graph over the shared rolling window.
/// Vertical scale is the channel's raw range, horizontal the full ring.
fn draw_step_graph(ui: &mut Ui, channel: ApuTraceChannel, oldest: &[u8], newest: &[u8]) {
    ui.horizontal(|ui| {
        ui.label(channel_label(channel));
        ui.label(channel.level_range());
    });
    let max = channel.max_level().max(1) as f32;
    draw_decimated(
        ui,
        oldest,
        newest,
        egui::Stroke::new(1.0, Color32::LIGHT_GREEN),
        false,
        |level: u8, rect: &egui::Rect| rect.bottom() - rect.height() * (level as f32 / max),
    );
}

/// Paint one normalized mixed-output graph over the shared rolling window.
/// The vertical axis is fixed to -1.0..=1.0, the mixer's clamped range, with
/// a faint zero line. The readout beside the label reports the signed extremes
/// of the whole ring, so it agrees with the samples the graph represents
/// rather than only the decimated columns.
fn draw_line_graph(
    ui: &mut Ui,
    label: &str,
    extremes: Option<MinMax<f32>>,
    oldest: &[f32],
    newest: &[f32],
) {
    ui.horizontal(|ui| {
        ui.label(label);
        ui.label(extremes_readout(extremes));
    });
    draw_decimated(
        ui,
        oldest,
        newest,
        egui::Stroke::new(1.0, Color32::LIGHT_BLUE),
        true,
        |sample: f32, rect: &egui::Rect| {
            // The mixer clamps to +/-1.0; clamp again so a future change
            // cannot draw outside the graph.
            rect.center().y - sample.clamp(-1.0, 1.0) * rect.height() * 0.5
        },
    );
}

/// Paint one min/max column per pixel column and carry both envelope edges
/// into the next column.
///
/// The graph width bounds the work, not the history length, and every sample
/// lands in exactly one column, so an isolated single-sample spike still
/// reaches its column's `min`/`max` pair. `y_at` maps one value to a pixel row
/// inside the graph rect.
fn draw_decimated<T: Copy + PartialOrd>(
    ui: &mut Ui,
    oldest: &[T],
    newest: &[T],
    stroke: egui::Stroke,
    zero_line: bool,
    y_at: impl Fn(T, &egui::Rect) -> f32,
) {
    let (rect, _response) = ui.allocate_exact_size(
        egui::vec2(ui.available_width(), MONITOR_GRAPH_HEIGHT),
        egui::Sense::hover(),
    );
    let painter = ui.painter_at(rect);
    painter.rect_filled(rect, 0.0, Color32::from_gray(16));
    if zero_line {
        painter.line_segment(
            [
                egui::pos2(rect.left(), rect.center().y),
                egui::pos2(rect.right(), rect.center().y),
            ],
            egui::Stroke::new(1.0, Color32::from_gray(48)),
        );
    }

    let decimated = decimate(oldest, newest, rect.width().max(1.0) as usize);
    let columns = decimated.len();
    if columns == 0 {
        return;
    }
    let x_at =
        |column: usize| rect.left() + rect.width() * ((column as f32 + 0.5) / columns as f32);

    let mut previous: Option<(f32, T, T)> = None;
    for (column, pair) in decimated.enumerate() {
        let x = x_at(column);
        painter.line_segment(
            [
                egui::pos2(x, y_at(pair.min, &rect)),
                egui::pos2(x, y_at(pair.max, &rect)),
            ],
            stroke,
        );
        if let Some((previous_x, previous_min, previous_max)) = previous {
            for value in [previous_min, previous_max] {
                painter.line_segment(
                    [
                        egui::pos2(previous_x, y_at(value, &rect)),
                        egui::pos2(x, y_at(value, &rect)),
                    ],
                    stroke,
                );
            }
        }
        previous = Some((x, pair.min, pair.max));
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::hotkeys::HotkeyModifiers;
    use eframe::egui::{Color32, ColorImage, Context, Key, TextureHandle, TextureOptions};
    use nes_audio::{AudioOutput, LiveAudio};
    use nes_core::{SystemClock, ines::INesFile, mcu::Mcu, nes::controller::Button};
    use std::{
        cell::{Cell, RefCell},
        rc::Rc,
    };

    #[test]
    fn the_frame_is_centered_with_even_letterbox_bars() {
        let available =
            egui::Rect::from_min_size(egui::pos2(10.0, 20.0), egui::vec2(1000.0, 500.0));
        let rect = frame_rect(available, Zoom::Fit, 1.0);

        assert_eq!(rect.center(), available.center());
        // Height is the limiting axis here, so the frame fills it and the
        // horizontal bars take the rest.
        assert!((rect.height() - available.height()).abs() < 0.01);
        assert!((rect.width() - 500.0 * FRAME_WIDTH as f32 / FRAME_HEIGHT as f32).abs() < 0.01);
        assert!(
            (rect.left() - available.left()).abs() - (available.right() - rect.right()).abs()
                < 0.01
        );
    }

    #[test]
    fn a_width_limited_frame_keeps_its_aspect_and_centers_vertically() {
        let available = egui::Rect::from_min_size(egui::pos2(0.0, 0.0), egui::vec2(512.0, 1000.0));
        let rect = frame_rect(available, Zoom::Fit, 1.0);

        assert_eq!(rect.center(), available.center());
        assert!((rect.width() - available.width()).abs() < 0.01);
        assert!((rect.height() - 512.0 * FRAME_HEIGHT as f32 / FRAME_WIDTH as f32).abs() < 0.01);
    }

    #[test]
    fn a_fixed_zoom_is_exact_when_it_fits() {
        let available = egui::Rect::from_min_size(egui::pos2(0.0, 0.0), egui::vec2(1000.0, 800.0));
        let rect = frame_rect(available, Zoom::Fixed(2), 1.0);

        assert_eq!(rect.center(), available.center());
        assert!((rect.width() - 512.0).abs() < 0.01);
        assert!((rect.height() - 480.0).abs() < 0.01);
    }

    #[test]
    fn a_fixed_zoom_is_physical_pixels_on_a_hidpi_display() {
        let available = egui::Rect::from_min_size(egui::pos2(0.0, 0.0), egui::vec2(1000.0, 800.0));
        // 4 device pixels per NES pixel is 2 points at a 2x pixels-per-point.
        let rect = frame_rect(available, Zoom::Fixed(4), 2.0);

        assert!((rect.width() - 512.0).abs() < 0.01);
        assert!((rect.height() - 480.0).abs() < 0.01);
    }

    #[test]
    fn a_fixed_zoom_larger_than_the_window_is_capped_at_fit() {
        let available = egui::Rect::from_min_size(egui::pos2(0.0, 0.0), egui::vec2(300.0, 200.0));
        let rect = frame_rect(available, Zoom::Fixed(9), 1.0);

        assert_eq!(rect.center(), available.center());
        // Height is the limiting axis, so the picture fills it instead of
        // being clipped at 9x.
        assert!((rect.height() - available.height()).abs() < 0.01);
    }

    fn menu_bar_rect() -> egui::Rect {
        egui::Rect::from_min_size(egui::Pos2::ZERO, egui::vec2(800.0, 20.0))
    }

    #[test]
    fn the_menu_bar_is_never_revealed_outside_fullscreen() {
        assert!(!menu_revealed(
            false,
            Some(egui::pos2(50.0, 1.0)),
            true,
            true,
            Some(menu_bar_rect())
        ));
    }

    #[test]
    fn the_pointer_in_the_top_strip_reveals_the_menu_bar() {
        assert!(menu_revealed(
            true,
            Some(egui::pos2(50.0, 1.0)),
            false,
            false,
            None
        ));
        assert!(!menu_revealed(
            true,
            Some(egui::pos2(50.0, 50.0)),
            false,
            false,
            None
        ));
    }

    #[test]
    fn holding_alt_reveals_the_menu_bar() {
        assert!(menu_revealed(
            true,
            Some(egui::pos2(50.0, 500.0)),
            true,
            false,
            None
        ));
        assert!(!menu_revealed(
            true,
            Some(egui::pos2(50.0, 500.0)),
            false,
            false,
            None
        ));
    }

    #[test]
    fn an_open_popup_keeps_the_menu_bar_revealed() {
        assert!(menu_revealed(
            true,
            Some(egui::pos2(50.0, 500.0)),
            false,
            true,
            None
        ));
    }

    #[test]
    fn the_pointer_over_the_bar_keeps_it_revealed() {
        assert!(menu_revealed(
            true,
            Some(egui::pos2(50.0, 10.0)),
            false,
            false,
            Some(menu_bar_rect())
        ));
        assert!(!menu_revealed(
            true,
            Some(egui::pos2(50.0, 30.0)),
            false,
            false,
            Some(menu_bar_rect())
        ));
    }

    #[test]
    fn a_gone_pointer_hides_the_menu_bar() {
        assert!(!menu_revealed(true, None, false, false, None));
    }

    #[test]
    fn escape_leaves_fullscreen_when_nothing_consumed_it() {
        assert!(escape_leaves_fullscreen(true, false, false, false));
    }

    #[test]
    fn escape_never_enters_fullscreen() {
        assert!(!escape_leaves_fullscreen(false, false, false, false));
    }

    #[test]
    fn escape_that_closed_the_attribution_modal_does_not_leave_fullscreen() {
        assert!(!escape_leaves_fullscreen(true, true, false, false));
    }

    #[test]
    fn escape_that_closed_a_menu_popup_does_not_leave_fullscreen() {
        assert!(!escape_leaves_fullscreen(true, false, true, false));
    }

    #[test]
    fn escape_consumed_by_a_config_surface_does_not_leave_fullscreen() {
        assert!(!escape_leaves_fullscreen(true, false, false, true));
    }

    #[test]
    fn the_hotkeys_window_consumes_escape_but_the_input_and_rewind_windows_do_not() {
        let mut config = ConfigWindowState::default();
        config.open(ConfigWindow::Input);
        assert!(!config.consumes_escape());
        config.open(ConfigWindow::Hotkeys);
        assert!(config.consumes_escape());
        config.open(ConfigWindow::Rewind);
        assert!(!config.consumes_escape());
    }

    #[test]
    fn an_armed_capture_consumes_escape_in_any_window() {
        let mut config = ConfigWindowState::default();
        config.open(ConfigWindow::Input);
        config.capture = Some(CaptureRequest::Hotkey(HotkeyCommand::Mute));
        assert!(config.consumes_escape());
    }

    #[test]
    fn fit_fills_a_fullscreen_monitor_with_the_largest_aspect_preserving_picture() {
        let monitor = egui::Rect::from_min_size(egui::pos2(0.0, 0.0), egui::vec2(1920.0, 1080.0));
        let rect = frame_rect(monitor, Zoom::Fit, 1.0);

        assert_eq!(rect.center(), monitor.center());
        // A 16:9 monitor is wider than the 4:3 frame, so height is limiting.
        assert!((rect.height() - monitor.height()).abs() < 0.01);
        assert!((rect.width() - 1080.0 * FRAME_WIDTH as f32 / FRAME_HEIGHT as f32).abs() < 0.01);
    }

    #[test]
    fn a_fixed_zoom_in_fullscreen_stays_exact_and_centered() {
        let monitor =
            egui::Rect::from_min_size(egui::pos2(100.0, 50.0), egui::vec2(1920.0, 1080.0));
        let rect = frame_rect(monitor, Zoom::Fixed(3), 1.0);

        assert_eq!(rect.center(), monitor.center());
        assert!((rect.width() - 768.0).abs() < 0.01);
        assert!((rect.height() - 720.0).abs() < 0.01);
    }

    #[test]
    fn a_fixed_zoom_in_fullscreen_never_queues_a_window_resize() {
        assert!(!queues_zoom_resize(Zoom::Fixed(3), true));
        assert!(queues_zoom_resize(Zoom::Fixed(3), false));
        assert!(!queues_zoom_resize(Zoom::Fit, true));
        assert!(!queues_zoom_resize(Zoom::Fit, false));
    }

    #[test]
    fn leaving_fullscreen_restores_the_size_from_before_it() {
        let mut size = WindowedSize::default();
        // Every windowed pass saves the latest size; the last one before the
        // excursion is what comes back.
        assert_eq!(size.observe(false, egui::vec2(1024.0, 768.0)), None);
        assert_eq!(size.observe(false, egui::vec2(800.0, 600.0)), None);
        assert_eq!(size.observe(true, egui::vec2(1920.0, 1080.0)), None);
        assert_eq!(size.observe(true, egui::vec2(1920.0, 1080.0)), None);
        assert_eq!(
            size.observe(false, egui::vec2(1920.0, 1080.0)),
            Some(egui::vec2(800.0, 600.0))
        );
        // Restored once: later windowed passes change nothing.
        assert_eq!(size.observe(false, egui::vec2(800.0, 600.0)), None);
    }

    #[test]
    fn an_os_initiated_fullscreen_exit_restores_the_same_size() {
        // Nothing calls a toggle on the way out: the viewport flag flips.
        let mut size = WindowedSize::default();
        size.observe(false, egui::vec2(640.0, 480.0));
        assert_eq!(size.observe(true, egui::vec2(1920.0, 1080.0)), None);
        assert_eq!(
            size.observe(false, egui::vec2(1920.0, 1080.0)),
            Some(egui::vec2(640.0, 480.0))
        );
    }

    #[test]
    fn entering_without_an_explicit_remember_still_restores() {
        // No toggle path ran before the viewport reported fullscreen, yet the
        // windowed pass already saved the size.
        let mut size = WindowedSize::default();
        size.observe(false, egui::vec2(900.0, 700.0));
        size.observe(true, egui::vec2(1600.0, 900.0));
        assert_eq!(
            size.observe(false, egui::vec2(1600.0, 900.0)),
            Some(egui::vec2(900.0, 700.0))
        );
    }

    #[test]
    fn a_new_fullscreen_excursion_remembers_the_new_size() {
        let mut size = WindowedSize::default();
        size.observe(false, egui::vec2(800.0, 600.0));
        size.observe(true, egui::vec2(1920.0, 1080.0));
        size.observe(false, egui::vec2(1920.0, 1080.0));

        size.observe(false, egui::vec2(1024.0, 768.0));
        size.observe(true, egui::vec2(1920.0, 1080.0));
        assert_eq!(
            size.observe(false, egui::vec2(1920.0, 1080.0)),
            Some(egui::vec2(1024.0, 768.0))
        );
    }

    fn test_texture() -> TextureHandle {
        Context::default().load_texture(
            "test",
            ColorImage::filled([1, 1], Color32::BLACK),
            TextureOptions::NEAREST,
        )
    }

    /// A minimal valid iNES image: NROM, one 16 KiB PRG page, no CHR.
    fn test_ines() -> INesFile {
        let mut image = vec![0x4e, 0x45, 0x53, 0x1a, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0];
        image.extend(std::iter::repeat_n(0u8, 16 * 1024));
        INesFile::new(image).expect("minimal test ROM is valid")
    }

    fn chosen(file_name: &str, rom: Result<INesFile, String>) -> LoadInput {
        LoadInput::Chosen {
            file_name: file_name.to_owned(),
            rom,
        }
    }

    /// Records emitted audio chunks through shared state, so a test can
    /// inspect them after `step_frame` returns.
    #[derive(Clone, Default)]
    struct RecordingSink {
        chunks: Rc<RefCell<Vec<Vec<f32>>>>,
        stereo_chunks: Rc<RefCell<Vec<Vec<f32>>>>,
        muted: Rc<Cell<bool>>,
        width: Rc<Cell<f32>>,
        discarded: Rc<Cell<usize>>,
    }

    impl LiveAudio for RecordingSink {
        fn push(&mut self, chunk: &[f32]) {
            self.chunks.borrow_mut().push(chunk.to_vec());
        }

        fn push_stereo(&mut self, chunk: &[f32]) {
            self.stereo_chunks.borrow_mut().push(chunk.to_vec());
        }

        fn set_muted(&mut self, muted: bool) {
            self.muted.set(muted);
        }

        fn set_stereo_width(&mut self, width: f32) {
            self.width.set(width);
        }

        fn discard(&mut self) {
            self.discarded.set(self.discarded.get() + 1);
        }
    }

    fn audio_output() -> (AudioOutput, RecordingSink) {
        let sink = RecordingSink::default();
        (AudioOutput::new(Box::new(sink.clone())), sink)
    }

    fn running_state() -> LoadState {
        LoadState::empty().with_load_input(
            chosen("game.nes", Ok(test_ines())),
            audio::DEFAULT_SAMPLE_RATE,
            test_texture,
        )
    }

    #[test]
    fn a_rom_load_builds_the_machine_at_the_chosen_apu_sample_rate() {
        let state = LoadState::empty().with_load_input(
            chosen("game.nes", Ok(test_ines())),
            22_050,
            test_texture,
        );

        let LoadState::Running { machine, .. } = &state else {
            panic!("expected a running machine");
        };
        assert_eq!(machine.mcu().apu().sample_rate(), 22_050);
    }

    #[test]
    fn the_default_config_loads_a_game_at_48k() {
        let config = AudioConfig::default();
        assert_eq!(config.sample_rate(), 48_000);

        let state = LoadState::empty().with_load_input(
            chosen("game.nes", Ok(test_ines())),
            config.sample_rate(),
            test_texture,
        );

        let LoadState::Running { machine, .. } = &state else {
            panic!("expected a running machine");
        };
        assert_eq!(machine.mcu().apu().sample_rate(), 48_000);
    }

    fn machine_clock(state: &LoadState) -> u64 {
        match state {
            LoadState::Running { machine, .. } => machine.clock_cycles(),
            LoadState::Empty { .. } => panic!("expected a running machine"),
        }
    }

    fn machine_apu_rate(state: &LoadState) -> u32 {
        match state {
            LoadState::Running { machine, .. } => machine.mcu().apu().sample_rate(),
            LoadState::Empty { .. } => panic!("expected a running machine"),
        }
    }

    /// The real restore step the app passes into the transaction.
    fn restore_snapshot(machine: &mut NesGuiMachine, snapshot: &str) -> Result<(), String> {
        load_state_json(machine, snapshot).map_err(|error| error.to_string())
    }

    #[test]
    fn a_live_rate_change_rebuilds_the_machine_and_stream_together() {
        let mut state = running_state();
        run_frames(&mut state, 24);
        let frame = emulated_frame(&state);
        let clock = machine_clock(&state);
        let (old_output, old_sink) = audio_output();
        let mut audio = GuiAudio::new();
        audio.ensure_open(48_000, || Ok(old_output));
        let mut config = AudioConfig::default();
        let palette = PaletteState::default();
        let opened = Rc::new(Cell::new(0));
        let opened_seen = opened.clone();

        let applied = apply_sample_rate_setting(
            &mut state,
            &mut audio,
            &mut config,
            &palette,
            96_000,
            move |_mode, rate| {
                opened_seen.set(rate);
                let (output, _sink) = audio_output();
                Ok(output)
            },
            restore_snapshot,
        );

        assert!(applied);
        assert_eq!(opened.get(), 96_000, "the sink is asked for the new rate");
        assert_eq!(audio.sample_rate(), Some(96_000));
        assert_eq!(config.sample_rate(), 96_000);
        assert_eq!(machine_apu_rate(&state), 96_000);
        assert_eq!(emulated_frame(&state), frame, "same frame position");
        assert_eq!(machine_clock(&state), clock, "same emulated clock");
        assert_eq!(
            old_sink.discarded.get(),
            1,
            "queued old-rate audio is dropped"
        );

        run_frames(&mut state, 1);
        assert_eq!(emulated_frame(&state), frame + 1, "the game continues");
    }

    #[test]
    fn a_live_rate_change_leaves_the_next_frame_deadline_untouched() {
        // The swap rebuilds the machine and the stream but must not re-arm or
        // flush the pacer: the next frame stays due at the same deadline, so
        // no catch-up burst follows. The pacer is a separate value in the app
        // loop, so this is the closest seam the headless tests have; a full
        // `update` pass needs a real `eframe::Frame`.
        let mut state = running_state();
        run_frames(&mut state, 24);
        let (old_output, _sink) = audio_output();
        let mut audio = GuiAudio::new();
        audio.ensure_open(48_000, || Ok(old_output));
        let mut config = AudioConfig::default();
        let palette = PaletteState::default();

        let now = Instant::now();
        let mut pacer = FramePacer::new(now);
        assert_eq!(pacer.steps(now), 1, "the first frame is due immediately");
        let deadline = pacer.time_until_next(now);
        assert_eq!(deadline, FRAME_DURATION);

        let applied = apply_sample_rate_setting(
            &mut state,
            &mut audio,
            &mut config,
            &palette,
            96_000,
            |_mode, _rate| {
                let (output, _sink) = audio_output();
                Ok(output)
            },
            restore_snapshot,
        );

        assert!(applied);
        assert_eq!(
            pacer.time_until_next(now),
            deadline,
            "the swap must not move the next frame deadline"
        );
        assert_eq!(pacer.steps(now), 0, "no frame is due yet");
        assert_eq!(
            pacer.steps(now + deadline),
            1,
            "exactly one frame is due at the deadline: no catch-up burst"
        );
    }

    #[test]
    fn a_live_rate_change_keeps_the_rewind_buffer_usable() {
        let mut state = running_state();
        run_frames(&mut state, 120);
        assert_eq!(buffered_entries(&state), 10);
        let mut audio = GuiAudio::new();
        let (output, _sink) = audio_output();
        audio.ensure_open(48_000, || Ok(output));
        let mut config = AudioConfig::default();
        let palette = PaletteState::default();

        let applied = apply_sample_rate_setting(
            &mut state,
            &mut audio,
            &mut config,
            &palette,
            22_050,
            |_mode, _rate| {
                let (output, _sink) = audio_output();
                Ok(output)
            },
            restore_snapshot,
        );

        assert!(applied);
        assert_eq!(buffered_entries(&state), 10, "entries survive the swap");
        assert!(state.enter_rewind());
        assert_eq!(state.rewind_preview_frame(), Some(120));
        assert!(state.step_rewind());
        assert!(
            state.commit_rewind(),
            "an entry saved at the old rate restores best-effort"
        );
        assert_eq!(emulated_frame(&state), 60);
    }

    #[test]
    fn a_failed_restore_keeps_the_old_machine_stream_and_rate() {
        let mut state = running_state();
        run_frames(&mut state, 24);
        let frame = emulated_frame(&state);
        let clock = machine_clock(&state);
        let (old_output, old_sink) = audio_output();
        let mut audio = GuiAudio::new();
        audio.ensure_open(48_000, || Ok(old_output));
        let store = test_support::write_store("restore_fail", "[audio]\nsample_rate = 48000\n");
        let mut config = AudioConfig::load_from(Some(store.clone()));
        let palette = PaletteState::default();

        let applied = apply_sample_rate_setting(
            &mut state,
            &mut audio,
            &mut config,
            &palette,
            96_000,
            |_mode, _rate| {
                let (output, _sink) = audio_output();
                Ok(output)
            },
            |_machine, _snapshot| Err("injected restore failure".to_owned()),
        );

        assert!(!applied);
        assert_eq!(config.sample_rate(), 48_000, "the dropdown reverts");
        assert_eq!(
            audio.sample_rate(),
            Some(48_000),
            "the old stream rate stays"
        );
        assert_eq!(machine_apu_rate(&state), 48_000, "the old machine stays");
        assert_eq!(emulated_frame(&state), frame);
        assert_eq!(machine_clock(&state), clock);
        assert!(
            audio
                .status_text("Loaded: game.nes".to_owned())
                .contains("injected restore failure")
        );
        let persisted = std::fs::read_to_string(&store).unwrap();
        assert!(persisted.contains("sample_rate = 48000"), "{persisted}");
        assert_eq!(old_sink.discarded.get(), 0, "nothing was dropped");
        audio.output_mut().unwrap().push_samples(&[1.0; 1024]);
        assert!(
            !old_sink.chunks.borrow().is_empty(),
            "the old stream still receives audio"
        );
        test_support::cleanup(&store);
    }

    #[test]
    fn a_failed_stream_reopen_keeps_the_old_machine_stream_and_rate() {
        let mut state = running_state();
        run_frames(&mut state, 24);
        let frame = emulated_frame(&state);
        let (old_output, old_sink) = audio_output();
        let mut audio = GuiAudio::new();
        audio.ensure_open(48_000, || Ok(old_output));
        let store = test_support::write_store("stream_fail", "[audio]\nsample_rate = 48000\n");
        let mut config = AudioConfig::load_from(Some(store.clone()));
        let palette = PaletteState::default();

        let applied = apply_sample_rate_setting(
            &mut state,
            &mut audio,
            &mut config,
            &palette,
            96_000,
            |_mode, _rate| Err("no default cpal output device".to_owned()),
            restore_snapshot,
        );

        assert!(!applied);
        assert_eq!(config.sample_rate(), 48_000, "the dropdown reverts");
        assert_eq!(
            audio.sample_rate(),
            Some(48_000),
            "the old stream rate stays"
        );
        assert_eq!(machine_apu_rate(&state), 48_000, "the old machine stays");
        assert_eq!(emulated_frame(&state), frame);
        assert!(
            audio
                .status_text("Loaded: game.nes".to_owned())
                .contains("no default cpal output device")
        );
        let persisted = std::fs::read_to_string(&store).unwrap();
        assert!(persisted.contains("sample_rate = 48000"), "{persisted}");
        assert_eq!(old_sink.discarded.get(), 0, "nothing was dropped");
        test_support::cleanup(&store);
    }

    #[test]
    fn a_rate_choice_with_no_game_is_persisted_for_the_next_load() {
        let store = test_support::write_store("no_game", "");
        let mut config = AudioConfig::load_from(Some(store.clone()));
        let mut state = LoadState::empty();
        let mut audio = GuiAudio::new();
        let palette = PaletteState::default();

        let applied = apply_sample_rate_setting(
            &mut state,
            &mut audio,
            &mut config,
            &palette,
            96_000,
            |_mode, _rate| panic!("nothing loaded: no stream is opened"),
            |_machine, _snapshot| panic!("nothing loaded: no machine is rebuilt"),
        );

        assert!(applied);
        assert_eq!(config.sample_rate(), 96_000);
        let persisted = std::fs::read_to_string(&store).unwrap();
        assert!(persisted.contains("sample_rate = 96000"), "{persisted}");
        test_support::cleanup(&store);
    }

    /// The top-left RGBA pixel of the next rendered frame.
    fn first_frame_pixel(state: &mut LoadState) -> [u8; 4] {
        let LoadState::Running { machine, .. } = state else {
            panic!("expected a running machine");
        };
        let output = machine.process_frame();
        output.frame[0..4]
            .try_into()
            .expect("the frame starts with a whole RGBA pixel")
    }

    #[test]
    fn selecting_a_palette_recolors_the_next_frame() {
        let mut default_state = running_state();
        let default_pixel = first_frame_pixel(&mut default_state);

        let mut recolored = running_state();
        let mut palette = PaletteState::default();
        recolored.set_color_theme(
            palette
                .select(PaletteSelection::Builtin(BuiltinPalette::DigitalPrime))
                .expect("a builtin resolves"),
        );

        assert_ne!(
            first_frame_pixel(&mut recolored),
            default_pixel,
            "the next rendered frame uses the chosen palette"
        );
    }

    #[test]
    fn a_palette_chosen_before_a_load_reaches_the_new_machine() {
        let mut palette = PaletteState::default();
        palette
            .select(PaletteSelection::Builtin(BuiltinPalette::Magnum))
            .expect("a builtin resolves");

        let mut loaded = LoadState::empty().with_load_input(
            chosen("game.nes", Ok(test_ines())),
            audio::DEFAULT_SAMPLE_RATE,
            test_texture,
        );
        // The same helper load_rom calls: the new machine receives the active
        // palette after construction.
        apply_active_palette(&mut loaded, &palette);

        let mut default_state = running_state();
        assert_ne!(
            first_frame_pixel(&mut loaded),
            first_frame_pixel(&mut default_state)
        );
    }

    #[test]
    fn setting_a_palette_with_nothing_loaded_is_a_no_op() {
        let mut state = LoadState::empty();

        state.set_color_theme(PaletteState::default().theme());

        assert!(matches!(state, LoadState::Empty { .. }));
    }

    #[test]
    fn palette_status_appends_the_localized_reason() {
        let error = PaletteError::UnknownBuiltin("nope".to_owned());

        assert_eq!(
            palette_status("Loaded: game.nes".to_owned(), Some(&error)),
            "Loaded: game.nes | palette unavailable: Unknown builtin palette: nope"
        );
        assert_eq!(
            palette_status("Loaded: game.nes".to_owned(), None),
            "Loaded: game.nes"
        );
    }

    #[test]
    fn a_halt_status_overlays_in_fullscreen() {
        let mut state = running_state();
        state.record_frame_result(ExecuteResult::Halt);
        let line = state.status_text();

        assert_eq!(
            fullscreen_overlay(true, &line, state.failure_text().as_deref()),
            Some("Halted: invalid instruction".to_owned())
        );
    }

    #[test]
    fn a_stop_status_overlays_in_fullscreen() {
        let mut state = running_state();
        state.record_frame_result(ExecuteResult::Stop(7));
        let line = state.status_text();

        assert_eq!(
            fullscreen_overlay(true, &line, state.failure_text().as_deref()),
            Some("Stopped with code 7".to_owned())
        );
    }

    #[test]
    fn a_load_failure_overlays_in_fullscreen() {
        let state = LoadState::empty().with_load_input(
            chosen("broken.nes", Err("invalid iNES header".to_owned())),
            audio::DEFAULT_SAMPLE_RATE,
            test_texture,
        );
        let line = state.status_text();

        assert_eq!(
            fullscreen_overlay(true, &line, state.failure_text().as_deref()),
            Some("Failed to load: invalid iNES header".to_owned())
        );
    }

    #[test]
    fn a_normal_status_does_not_overlay_in_fullscreen() {
        let state = running_state();
        let line = state.status_text();

        assert_eq!(
            fullscreen_overlay(true, &line, state.failure_text().as_deref()),
            None
        );
    }

    #[test]
    fn an_audio_reason_does_not_overlay_in_fullscreen() {
        let mut audio = GuiAudio::new();
        audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, || {
            Err("no default cpal output device".to_owned())
        });
        let state = running_state();
        let line = audio.status_text(state.status_text());

        assert!(
            line.contains("audio unavailable"),
            "the reason must be on the line for this test to bite"
        );
        assert_eq!(
            fullscreen_overlay(true, &line, state.failure_text().as_deref()),
            None
        );
    }

    #[test]
    fn a_turbo_suffix_does_not_overlay_in_fullscreen() {
        let mut turbo = TurboState::default();
        turbo.toggle(PadPort::A, Button::A);
        let state = running_state();
        let suffix = turbo.status_suffix().expect("the latch is active");
        let line = format!("{}{}", state.status_text(), suffix);

        assert!(
            line.contains("Turbo"),
            "the suffix must be on the line for this test to bite"
        );
        assert_eq!(
            fullscreen_overlay(true, &line, state.failure_text().as_deref()),
            None
        );
    }

    #[test]
    fn a_failure_does_not_overlay_outside_fullscreen() {
        let mut state = running_state();
        state.record_frame_result(ExecuteResult::Halt);
        let line = state.status_text();

        assert_eq!(
            fullscreen_overlay(false, &line, state.failure_text().as_deref()),
            None
        );
    }

    #[test]
    fn a_failure_overlay_drops_the_audio_reason() {
        let mut audio = GuiAudio::new();
        audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, || {
            Err("no default cpal output device".to_owned())
        });
        let mut state = running_state();
        state.record_frame_result(ExecuteResult::Halt);
        let line = audio.status_text(state.status_text());

        assert_eq!(
            fullscreen_overlay(true, &line, state.failure_text().as_deref()),
            Some("Halted: invalid instruction".to_owned())
        );
    }

    #[test]
    fn a_running_frame_forwards_its_samples() {
        let mut state = running_state();
        let (mut audio, sink) = audio_output();

        state.step_frame(Some(&mut audio), &mut ApuMonitor::new(), 1.0);

        assert!(
            !sink.chunks.borrow().is_empty(),
            "the frame's flushed tail reaches the sink"
        );
    }

    #[test]
    fn a_running_frame_forwards_its_stereo_buffer_when_the_mix_is_on() {
        let mut state = running_state();
        state.set_stereo_mix(true);
        let (mut audio, sink) = audio_output();

        state.step_frame(Some(&mut audio), &mut ApuMonitor::new(), 1.0);

        let stereo = sink.stereo_chunks.borrow();
        assert!(!stereo.is_empty(), "the stereo path reaches the sink");
        assert!(
            stereo.iter().all(|chunk| chunk.len() % 2 == 0),
            "every chunk carries whole left/right frames"
        );
        assert!(
            sink.chunks.borrow().is_empty(),
            "the mono path is not used while the mix is on"
        );
    }

    #[test]
    fn stereo_mix_setting_reaches_the_machine() {
        let mut state = running_state();

        state.set_stereo_mix(true);
        let LoadState::Running { machine, .. } = &state else {
            panic!("expected a running machine");
        };
        assert!(machine.stereo_mix_enabled());

        state.set_stereo_mix(false);
        let LoadState::Running { machine, .. } = &state else {
            panic!("expected a running machine");
        };
        assert!(!machine.stereo_mix_enabled());
    }

    #[test]
    fn monitor_records_mixed_samples_without_an_audio_device() {
        let mut state = running_state();
        let mut monitor = ApuMonitor::new();
        monitor.set_open(true);

        state.step_frame(None, &mut monitor, 1.0);

        assert!(
            monitor.mixed().len() > 0,
            "the monitor does not depend on cpal opening"
        );
    }

    #[test]
    fn closed_monitor_records_no_mixed_samples() {
        let mut state = running_state();
        let mut monitor = ApuMonitor::new();

        state.step_frame(None, &mut monitor, 1.0);

        assert_eq!(monitor.mixed().len(), 0);
    }

    /// Samples in one channel ring of the active trace, or zero when the tap
    /// is off.
    fn traced_samples(state: &LoadState) -> usize {
        let LoadState::Running { machine, .. } = state else {
            return 0;
        };
        machine
            .mcu()
            .apu_trace()
            .map_or(0, |trace| trace.channel(ApuTraceChannel::Pulse1).len())
    }

    #[test]
    fn channel_and_mixed_rings_receive_the_same_frames() {
        let mut state = running_state();
        let mut monitor = ApuMonitor::new();
        monitor.set_open(true);
        sync_apu_trace(&mut state, &monitor);

        for _ in 0..3 {
            state.step_frame(None, &mut monitor, 1.0);
        }

        let LoadState::Running { machine, .. } = &state else {
            panic!("expected a running machine");
        };
        let trace = machine.mcu().apu_trace().expect("tap is enabled");
        assert!(monitor.mixed().len() > 0);
        for channel in ApuTraceChannel::ALL {
            assert_eq!(
                trace.channel(channel).len(),
                monitor.mixed().len(),
                "{channel:?} and the mixed ring saw the same frames"
            );
        }
    }

    #[test]
    fn enabling_and_disabling_the_monitor_clears_both_rings() {
        let mut state = running_state();
        let mut monitor = ApuMonitor::new();
        monitor.set_open(true);
        sync_apu_trace(&mut state, &monitor);
        state.step_frame(None, &mut monitor, 1.0);
        assert!(monitor.mixed().len() > 0);
        assert!(traced_samples(&state) > 0);

        monitor.set_open(false);
        sync_apu_trace(&mut state, &monitor);
        assert_eq!(monitor.mixed().len(), 0, "disabling clears the mixed ring");
        assert_eq!(
            traced_samples(&state),
            0,
            "disabling drops the channel rings"
        );

        monitor.set_open(true);
        sync_apu_trace(&mut state, &monitor);
        assert_eq!(
            monitor.mixed().len(),
            0,
            "enabling starts the mixed ring empty"
        );
        assert_eq!(
            traced_samples(&state),
            0,
            "enabling starts the channel rings empty"
        );
    }

    #[test]
    fn freeze_pauses_both_channel_and_mixed_acquisition() {
        let mut state = running_state();
        let mut monitor = ApuMonitor::new();
        monitor.set_open(true);
        sync_apu_trace(&mut state, &monitor);
        state.step_frame(None, &mut monitor, 1.0);
        let channel_samples = traced_samples(&state);
        let mixed_samples = monitor.mixed().len();
        assert!(channel_samples > 0 && mixed_samples > 0);

        monitor.set_frozen(true);
        sync_apu_trace(&mut state, &monitor);
        for _ in 0..2 {
            state.step_frame(None, &mut monitor, 1.0);
        }
        assert_eq!(
            traced_samples(&state),
            channel_samples,
            "freeze holds the channel rings"
        );
        assert_eq!(
            monitor.mixed().len(),
            mixed_samples,
            "freeze holds the mixed ring"
        );

        monitor.set_frozen(false);
        sync_apu_trace(&mut state, &monitor);
        state.step_frame(None, &mut monitor, 1.0);
        assert!(
            traced_samples(&state) > channel_samples,
            "unfreeze resumes the channel rings"
        );
        assert!(
            monitor.mixed().len() > mixed_samples,
            "unfreeze resumes the mixed ring"
        );
    }

    #[test]
    fn hard_reset_clears_both_histories_but_soft_reset_keeps_them() {
        let mut state = running_state();
        let mut monitor = ApuMonitor::new();
        monitor.set_open(true);
        sync_apu_trace(&mut state, &monitor);
        state.step_frame(None, &mut monitor, 1.0);
        assert!(traced_samples(&state) > 0 && monitor.mixed().len() > 0);

        reset_machine_and_monitor(&mut state, &mut monitor, ResetKind::Soft);
        state.step_frame(None, &mut monitor, 1.0);
        assert!(
            traced_samples(&state) > 0,
            "soft reset keeps the channel history"
        );
        assert!(
            monitor.mixed().len() > 0,
            "soft reset keeps the mixed history"
        );

        reset_machine_and_monitor(&mut state, &mut monitor, ResetKind::Hard);
        assert_eq!(
            traced_samples(&state),
            0,
            "hard reset clears the channel history"
        );
        assert_eq!(
            monitor.mixed().len(),
            0,
            "hard reset clears the mixed history"
        );
    }

    #[test]
    fn muting_playback_does_not_change_the_mixed_ring() {
        let mut muted_state = running_state();
        let mut plain_state = running_state();
        let mut muted_monitor = ApuMonitor::new();
        let mut plain_monitor = ApuMonitor::new();
        muted_monitor.set_open(true);
        plain_monitor.set_open(true);
        let (mut muted_audio, _) = audio_output();
        muted_audio.set_muted(true);
        let (mut plain_audio, _) = audio_output();

        muted_state.step_frame(Some(&mut muted_audio), &mut muted_monitor, 1.0);
        plain_state.step_frame(Some(&mut plain_audio), &mut plain_monitor, 1.0);

        assert_eq!(
            muted_monitor.mixed().slices(),
            plain_monitor.mixed().slices(),
            "the mixed ring taps before the sink, so mute cannot change it"
        );
    }

    fn flattened(sink: &RecordingSink) -> Vec<f32> {
        sink.chunks.borrow().iter().flatten().copied().collect()
    }

    #[test]
    fn gain_scales_and_clamps_samples_before_the_sink() {
        let (mut audio, sink) = audio_output();

        push_gained(
            &mut audio,
            &[0.25, -0.25, 0.75, -0.75],
            2.0,
            AudioOutput::push_samples,
            AudioOutput::flush_frame,
        );

        assert_eq!(flattened(&sink), vec![0.5, -0.5, 1.0, -1.0]);
    }

    #[test]
    fn zero_gain_sends_silence_to_the_sink() {
        let (mut audio, sink) = audio_output();

        push_gained(
            &mut audio,
            &[0.25, -0.75],
            0.0,
            AudioOutput::push_samples,
            AudioOutput::flush_frame,
        );

        assert_eq!(flattened(&sink), vec![0.0, 0.0]);
    }

    #[test]
    fn stereo_gain_scales_and_clamps_pairs_before_the_sink() {
        let (mut audio, sink) = audio_output();

        push_gained(
            &mut audio,
            &[0.25, -0.25, 0.75, -0.75],
            2.0,
            AudioOutput::push_stereo_samples,
            AudioOutput::flush_stereo_frame,
        );

        let flat: Vec<f32> = sink
            .stereo_chunks
            .borrow()
            .iter()
            .flatten()
            .copied()
            .collect();
        assert_eq!(flat, vec![0.5, -0.5, 1.0, -1.0]);
    }

    #[test]
    fn gain_does_not_change_the_mixed_ring() {
        let mut silent_state = running_state();
        let mut plain_state = running_state();
        let mut silent_monitor = ApuMonitor::new();
        let mut plain_monitor = ApuMonitor::new();
        silent_monitor.set_open(true);
        plain_monitor.set_open(true);
        let (mut silent_audio, _) = audio_output();
        let (mut plain_audio, _) = audio_output();

        silent_state.step_frame(Some(&mut silent_audio), &mut silent_monitor, 0.0);
        plain_state.step_frame(Some(&mut plain_audio), &mut plain_monitor, 1.0);

        assert_eq!(
            silent_monitor.mixed().slices(),
            plain_monitor.mixed().slices(),
            "the mixed ring taps before gain"
        );
    }

    #[test]
    fn nothing_loaded_forwards_no_samples() {
        let mut state = LoadState::empty();
        let (mut audio, sink) = audio_output();

        state.step_frame(Some(&mut audio), &mut ApuMonitor::new(), 1.0);

        assert!(sink.chunks.borrow().is_empty());
    }

    #[test]
    fn a_halted_machine_forwards_no_samples() {
        let mut state = running_state();
        state.record_frame_result(ExecuteResult::Halt);
        let (mut audio, sink) = audio_output();

        state.step_frame(Some(&mut audio), &mut ApuMonitor::new(), 1.0);

        assert!(sink.chunks.borrow().is_empty());
    }

    #[test]
    fn audio_opens_once_and_survives_reloads() {
        let mut audio = GuiAudio::new();
        let opens = Rc::new(RefCell::new(0));

        for _ in 0..2 {
            let opens = opens.clone();
            audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, move || {
                *opens.borrow_mut() += 1;
                let (output, _sink) = audio_output();
                Ok(output)
            });
        }

        assert_eq!(*opens.borrow(), 1, "the stream opens only once");
        assert!(audio.output_mut().is_some());
    }

    #[test]
    fn a_stream_opened_for_another_rate_is_reopened_and_reapplies_mute_and_width() {
        let mut audio = GuiAudio::new();
        let (old_output, old_sink) = audio_output();
        audio.ensure_open(44_100, || Ok(old_output));
        audio.set_muted(true);
        audio.set_stereo_width(0.5);

        let (new_output, new_sink) = audio_output();
        audio.ensure_open(96_000, || Ok(new_output));

        assert_eq!(audio.sample_rate(), Some(96_000));
        assert!(new_sink.muted.get(), "mute is reapplied");
        assert_eq!(new_sink.width.get(), 0.5, "the width is reapplied");
        audio.output_mut().unwrap().push_samples(&[1.0; 1024]);
        assert!(
            old_sink.chunks.borrow().is_empty(),
            "the old stream is dropped"
        );
        assert!(!new_sink.chunks.borrow().is_empty());
    }

    #[test]
    fn a_failed_open_at_another_rate_drops_the_old_stream() {
        let mut audio = GuiAudio::new();
        let (old_output, _) = audio_output();
        audio.ensure_open(44_100, || Ok(old_output));

        audio.ensure_open(96_000, || Err("no default cpal output device".to_owned()));

        assert!(
            audio.output_mut().is_none(),
            "a stream at another rate cannot play the new machine"
        );
        assert_eq!(audio.sample_rate(), None);
        assert_eq!(
            audio.status_text("Loaded: game.nes".to_owned()),
            "Loaded: game.nes | audio unavailable: no default cpal output device"
        );
    }

    #[test]
    fn a_widener_toggle_reopens_at_the_configured_rate() {
        let mut audio = GuiAudio::new();
        let (old_output, _) = audio_output();
        audio.ensure_open(44_100, || Ok(old_output));
        let mut config = AudioConfig::default();
        config.set_sample_rate(96_000);

        let applied =
            apply_stereo_setting(&mut audio, &mut config, StereoChoice::Widener, true, |_| {
                let (output, _sink) = audio_output();
                Ok(output)
            });

        assert!(applied);
        assert_eq!(audio.sample_rate(), Some(96_000));
    }

    #[test]
    fn mute_reaches_the_open_sink_and_survives_reopening() {
        let mut audio = GuiAudio::new();
        audio.set_muted(true);

        let (output, sink) = audio_output();
        audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, || Ok(output));

        assert!(sink.muted.get(), "opening applies the current mute state");
        assert!(audio.output_mut().is_some(), "the stream stays available");

        audio.set_muted(false);
        assert!(!sink.muted.get(), "unmuting reaches the sink");
    }

    #[test]
    fn audio_open_failure_is_reported_and_the_next_attempt_succeeds() {
        let mut audio = GuiAudio::new();
        let opens = Rc::new(RefCell::new(0));

        let first = opens.clone();
        audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, move || {
            *first.borrow_mut() += 1;
            Err("no default cpal output device".to_owned())
        });
        assert!(audio.output_mut().is_none());
        assert_eq!(
            audio.status_text("Loaded: game.nes".to_owned()),
            "Loaded: game.nes | audio unavailable: no default cpal output device"
        );

        let second = opens.clone();
        audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, move || {
            *second.borrow_mut() += 1;
            let (output, _sink) = audio_output();
            Ok(output)
        });

        assert_eq!(*opens.borrow(), 2, "a failed open is retried");
        assert!(audio.output_mut().is_some());
        assert_eq!(
            audio.status_text("Loaded: game.nes".to_owned()),
            "Loaded: game.nes"
        );
    }

    #[test]
    fn opening_applies_the_current_width() {
        let mut audio = GuiAudio::new();
        audio.set_stereo_width(0.25);
        let (output, sink) = audio_output();

        audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, || Ok(output));

        assert_eq!(sink.width.get(), 0.25, "opening applies the current width");
    }

    #[test]
    fn width_reaches_the_open_sink() {
        let mut audio = GuiAudio::new();
        let (output, sink) = audio_output();
        audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, || Ok(output));

        audio.set_stereo_width(0.5);

        assert_eq!(sink.width.get(), 0.5);
    }

    #[test]
    fn rewind_mute_is_temporary_and_independent_of_the_user_mute() {
        let mut audio = GuiAudio::new();
        let (output, sink) = audio_output();
        audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, || Ok(output));

        audio.set_rewind_muted(true);
        assert!(sink.muted.get(), "entering Rewind Mode mutes the sink");
        audio.set_rewind_muted(false);
        assert!(
            !sink.muted.get(),
            "leaving restores the user's unmuted state"
        );

        audio.set_muted(true);
        audio.set_rewind_muted(true);
        audio.set_rewind_muted(false);
        assert!(sink.muted.get(), "the user's mute survives leaving rewind");
    }

    #[test]
    fn discard_reaches_the_open_sink() {
        let mut audio = GuiAudio::new();
        let (output, sink) = audio_output();
        audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, || Ok(output));

        audio.discard();

        assert_eq!(sink.discarded.get(), 1);
    }

    #[test]
    fn a_successful_reopen_swaps_the_sink_and_reapplies_mute_and_width() {
        let mut audio = GuiAudio::new();
        let (old_output, old_sink) = audio_output();
        audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, || Ok(old_output));
        audio.set_muted(true);

        let (new_output, new_sink) = audio_output();
        assert!(audio.reopen(|| Ok(new_output), 0.75, audio::DEFAULT_SAMPLE_RATE));

        assert!(new_sink.muted.get(), "mute is reapplied to the new stream");
        assert_eq!(new_sink.width.get(), 0.75, "the new width is applied");
        assert_eq!(audio.width(), 0.75);

        // Feeding now reaches the new sink only: the old stream is dropped.
        audio.output_mut().unwrap().push_samples(&[1.0; 1024]);
        assert!(!new_sink.chunks.borrow().is_empty());
        assert!(old_sink.chunks.borrow().is_empty());
    }

    #[test]
    fn a_failed_reopen_keeps_the_old_stream_and_reports_the_error() {
        let mut audio = GuiAudio::new();
        let (old_output, old_sink) = audio_output();
        audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, || Ok(old_output));

        assert!(!audio.reopen(
            || Err("no two-channel cpal output config".to_owned()),
            0.75,
            audio::DEFAULT_SAMPLE_RATE
        ));

        assert_eq!(audio.width(), 0.0, "a failed reopen keeps the old width");
        assert!(audio.output_mut().is_some(), "the old stream stays open");

        audio.output_mut().unwrap().push_samples(&[1.0; 1024]);
        assert!(
            !old_sink.chunks.borrow().is_empty(),
            "the old sink is still fed"
        );
        assert_eq!(
            audio.status_text("Loaded: game.nes".to_owned()),
            "Loaded: game.nes | audio unavailable: no two-channel cpal output config"
        );
    }

    #[test]
    fn a_successful_reopen_clears_a_stale_rate_change_error() {
        let mut audio = GuiAudio::new();
        let (output, _sink) = audio_output();
        audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, || Ok(output));
        audio.set_rate_error(RateChangeError::Restore("injected".to_owned()));
        assert!(
            audio
                .status_text("Loaded: game.nes".to_owned())
                .contains("injected"),
            "the abandoned rate change is reported first"
        );

        let (new_output, _new_sink) = audio_output();
        assert!(audio.reopen(|| Ok(new_output), 0.0, audio::DEFAULT_SAMPLE_RATE));

        assert_eq!(
            audio.status_text("Loaded: game.nes".to_owned()),
            "Loaded: game.nes",
            "a later successful audio operation clears the stale reason"
        );
    }

    #[test]
    fn enabling_the_widener_reopens_and_reapplies_mute_and_width() {
        let mut audio = GuiAudio::new();
        let (old_output, old_sink) = audio_output();
        audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, || Ok(old_output));
        audio.set_muted(true);
        let mut config = AudioConfig::default();

        let (new_output, new_sink) = audio_output();
        let applied =
            apply_stereo_setting(&mut audio, &mut config, StereoChoice::Widener, true, |_| {
                Ok(new_output)
            });

        assert!(applied, "a successful reopen keeps the toggle");
        assert!(config.stereo_enabled());
        assert!(new_sink.muted.get(), "Mute is reapplied to the new stream");
        assert_eq!(
            new_sink.width.get(),
            config.effective_width(),
            "the effective width is forwarded"
        );
        audio.output_mut().unwrap().push_samples(&[1.0; 1024]);
        assert!(!new_sink.chunks.borrow().is_empty());
        assert!(
            old_sink.chunks.borrow().is_empty(),
            "the old stream is dropped"
        );
    }

    #[test]
    fn a_failed_reopen_reverts_the_widener_toggle() {
        let mut audio = GuiAudio::new();
        let (old_output, old_sink) = audio_output();
        audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, || Ok(old_output));
        let mut config = AudioConfig::default();

        let applied =
            apply_stereo_setting(&mut audio, &mut config, StereoChoice::Widener, true, |_| {
                Err("no two-channel cpal output config".to_owned())
            });

        assert!(!applied);
        assert!(
            !config.stereo_enabled(),
            "the failed toggle is reverted, not persisted"
        );
        audio.output_mut().unwrap().push_samples(&[1.0; 1024]);
        assert!(
            !old_sink.chunks.borrow().is_empty(),
            "the old stream is still fed"
        );
        assert_eq!(
            audio.status_text("Loaded: game.nes".to_owned()),
            "Loaded: game.nes | audio unavailable: no two-channel cpal output config"
        );
    }

    #[test]
    fn enabling_the_stereo_mix_turns_the_widener_off_and_reopens() {
        let mut audio = GuiAudio::new();
        let (old_output, old_sink) = audio_output();
        audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, || Ok(old_output));
        audio.set_muted(true);
        let mut config = AudioConfig::default();
        config.set_stereo_enabled(true);
        config.set_stereo_width(0.8);

        let (new_output, new_sink) = audio_output();
        let applied =
            apply_stereo_setting(&mut audio, &mut config, StereoChoice::Mix, true, |_| {
                Ok(new_output)
            });

        assert!(applied);
        assert!(config.stereo_mix_enabled());
        assert!(!config.stereo_enabled(), "the widener is turned off first");
        assert!(new_sink.muted.get(), "Mute is reapplied");
        assert_eq!(new_sink.width.get(), 0.0, "the widener width is zeroed");
        audio.output_mut().unwrap().push_samples(&[1.0; 1024]);
        assert!(!new_sink.chunks.borrow().is_empty());
        assert!(
            old_sink.chunks.borrow().is_empty(),
            "the old stream is dropped"
        );
    }

    #[test]
    fn a_failed_stereo_mix_reopen_reverts_both_toggles() {
        let mut audio = GuiAudio::new();
        let (old_output, old_sink) = audio_output();
        audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, || Ok(old_output));
        let mut config = AudioConfig::default();
        config.set_stereo_enabled(true);

        let applied =
            apply_stereo_setting(&mut audio, &mut config, StereoChoice::Mix, true, |_| {
                Err("no two-channel cpal output config".to_owned())
            });

        assert!(!applied);
        assert!(!config.stereo_mix_enabled(), "the mix toggle is reverted");
        assert!(config.stereo_enabled(), "the widener toggle is restored");
        audio.output_mut().unwrap().push_samples(&[1.0; 1024]);
        assert!(
            !old_sink.chunks.borrow().is_empty(),
            "the old stream is still fed"
        );
        assert_eq!(
            audio.status_text("Loaded: game.nes".to_owned()),
            "Loaded: game.nes | audio unavailable: no two-channel cpal output config"
        );
    }

    #[test]
    fn stereo_mix_without_an_open_stream_applies_on_the_next_open() {
        let mut audio = GuiAudio::new();
        let mut config = AudioConfig::default();

        assert!(apply_stereo_setting(
            &mut audio,
            &mut config,
            StereoChoice::Mix,
            true,
            |_| panic!("nothing to reopen when no stream is open"),
        ));
        assert!(config.stereo_mix_enabled());
        assert_eq!(audio.width(), 0.0);
    }

    #[test]
    fn a_widener_toggle_reopens_in_widener_mode_and_stops_the_mix() {
        let mut audio = GuiAudio::new();
        let (old_output, _old_sink) = audio_output();
        audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, || Ok(old_output));
        let mut config = AudioConfig::default();
        config.set_stereo_mix_enabled(true);

        let (new_output, new_sink) = audio_output();
        let opened = Rc::new(RefCell::new(None));
        let seen = opened.clone();
        let applied = apply_stereo_setting(
            &mut audio,
            &mut config,
            StereoChoice::Widener,
            true,
            move |mode| {
                *seen.borrow_mut() = Some(mode);
                Ok(new_output)
            },
        );

        assert!(applied);
        assert_eq!(*opened.borrow(), Some(PlaybackMode::Widener));
        assert!(config.stereo_enabled());
        assert!(!config.stereo_mix_enabled(), "the mix is turned off first");
        assert_eq!(new_sink.width.get(), config.effective_width());
    }

    #[test]
    fn status_text_is_unchanged_without_an_audio_error() {
        assert_eq!(
            GuiAudio::new().status_text("Loaded: game.nes".to_owned()),
            "Loaded: game.nes"
        );
    }

    #[test]
    fn default_keys_map_to_port_one_and_not_port_two() {
        let input = InputConfig::default();
        let table = [
            (Key::Z, Button::A),
            (Key::X, Button::B),
            (Key::Space, Button::Select),
            (Key::Enter, Button::Start),
            (Key::ArrowUp, Button::Up),
            (Key::ArrowDown, Button::Down),
            (Key::ArrowLeft, Button::Left),
            (Key::ArrowRight, Button::Right),
        ];
        for (key, button) in table {
            assert_eq!(
                input.keyboard_button(PadPort::A, key),
                Some(button),
                "key {key:?}"
            );
            assert_eq!(input.keyboard_button(PadPort::B, key), None, "key {key:?}");
        }
        // The old hardcoded aliases are no longer bound: the config defaults
        // replaced that table.
        for key in [Key::M, Key::W, Key::E, Key::J, Key::Q, Key::K] {
            assert_eq!(
                input.keyboard_button(PadPort::A, key),
                None,
                "alias {key:?}"
            );
        }
        assert_eq!(input.keyboard_button(PadPort::A, Key::F2), None);
        assert_eq!(input.keyboard_button(PadPort::A, Key::Escape), None);
    }

    #[test]
    fn repeats_do_not_press_but_release_always_releases() {
        let input = InputConfig::default();

        assert_eq!(
            input.keyboard_edges(Key::Z, true, false),
            vec![PadEdge::Press(PadPort::A, Button::A)]
        );
        assert!(input.keyboard_edges(Key::Z, true, true).is_empty());
        assert_eq!(
            input.keyboard_edges(Key::Z, false, false),
            vec![PadEdge::Release(PadPort::A, Button::A)]
        );
        assert!(input.keyboard_edges(Key::F2, true, false).is_empty());
    }

    /// The A-button line of both pads, sampled through the controller strobe.
    fn a_button_held(state: &mut LoadState) -> (bool, bool) {
        let LoadState::Running { machine, .. } = state else {
            panic!("expected a running machine");
        };
        let clock = SystemClock::default();
        machine.mcu_mut().write(0x4016, 1, clock);
        let pads = (
            machine.mcu().peek(0x4016) & 0x01 == 0x01,
            machine.mcu().peek(0x4017) & 0x01 == 0x01,
        );
        machine.mcu_mut().write(0x4016, 0, clock);
        pads
    }

    #[test]
    fn pad_edges_reach_the_controller_port_they_name() {
        let mut state = running_state();

        state.forward_pad_edges([
            PadEdge::Press(PadPort::A, Button::A),
            PadEdge::Press(PadPort::B, Button::A),
        ]);
        assert_eq!(a_button_held(&mut state), (true, true));

        state.forward_pad_edges([PadEdge::Release(PadPort::A, Button::A)]);
        assert_eq!(
            a_button_held(&mut state),
            (false, true),
            "port B stays held"
        );

        state.forward_pad_edges([PadEdge::Release(PadPort::B, Button::A)]);
        assert_eq!(a_button_held(&mut state), (false, false));

        state.forward_pad_edges([PadEdge::Press(PadPort::B, Button::A)]);
        assert_eq!(a_button_held(&mut state), (false, true), "only port B");
    }

    #[test]
    fn success_from_empty_runs_with_loaded_status() {
        let state = LoadState::empty().with_load_input(
            chosen("game.nes", Ok(test_ines())),
            audio::DEFAULT_SAMPLE_RATE,
            test_texture,
        );

        match &state {
            LoadState::Running { file_name, .. } => assert_eq!(file_name, "game.nes"),
            LoadState::Empty { .. } => panic!("expected a running machine"),
        }
        assert_eq!(state.status_text(), "Loaded: game.nes");
    }

    #[test]
    fn success_while_running_replaces_the_machine() {
        // Advance the running machine so replacement is observable.
        let mut state = LoadState::empty().with_load_input(
            chosen("first.nes", Ok(test_ines())),
            audio::DEFAULT_SAMPLE_RATE,
            test_texture,
        );
        if let LoadState::Running { machine, .. } = &mut state {
            let _ = machine.tick();
        }

        let state = state.with_load_input(
            chosen("second.nes", Ok(test_ines())),
            audio::DEFAULT_SAMPLE_RATE,
            test_texture,
        );

        match &state {
            LoadState::Running {
                machine, file_name, ..
            } => {
                assert_eq!(file_name, "second.nes");
                assert_eq!(machine.clock_cycles(), 0, "fresh machine");
            }
            LoadState::Empty { .. } => panic!("expected a running machine"),
        }
        assert_eq!(state.status_text(), "Loaded: second.nes");
    }

    #[test]
    fn failure_while_running_keeps_the_machine_and_reports_the_error() {
        let mut state = LoadState::empty().with_load_input(
            chosen("first.nes", Ok(test_ines())),
            audio::DEFAULT_SAMPLE_RATE,
            test_texture,
        );
        if let LoadState::Running { machine, .. } = &mut state {
            let _ = machine.tick();
        }

        let clock = match &state {
            LoadState::Running { machine, .. } => machine.clock_cycles(),
            LoadState::Empty { .. } => panic!("expected a running machine"),
        };
        assert!(clock > 0);

        let state = state.with_load_input(
            chosen("broken.nes", Err("invalid iNES header".to_owned())),
            audio::DEFAULT_SAMPLE_RATE,
            test_texture,
        );

        match &state {
            LoadState::Running {
                machine, file_name, ..
            } => {
                assert_eq!(file_name, "first.nes");
                assert_eq!(machine.clock_cycles(), clock, "previous machine kept");
            }
            LoadState::Empty { .. } => panic!("expected the previous machine to be kept"),
        }
        assert_eq!(state.status_text(), "Failed to load: invalid iNES header");
    }

    #[test]
    fn failure_from_empty_stays_empty_and_reports_the_error() {
        let state = LoadState::empty().with_load_input(
            chosen("broken.nes", Err("invalid iNES header".to_owned())),
            audio::DEFAULT_SAMPLE_RATE,
            test_texture,
        );

        assert!(matches!(state, LoadState::Empty { .. }));
        assert_eq!(state.status_text(), "Failed to load: invalid iNES header");
    }

    #[test]
    fn cancel_changes_nothing() {
        let empty = LoadState::empty();
        let cancelled = empty.with_load_input(
            LoadInput::Cancelled,
            audio::DEFAULT_SAMPLE_RATE,
            test_texture,
        );
        assert_eq!(cancelled.status_text(), "No ROM loaded");

        let mut running = LoadState::empty().with_load_input(
            chosen("game.nes", Ok(test_ines())),
            audio::DEFAULT_SAMPLE_RATE,
            test_texture,
        );
        if let LoadState::Running { machine, .. } = &mut running {
            let _ = machine.tick();
        }
        let clock = match &running {
            LoadState::Running { machine, .. } => machine.clock_cycles(),
            LoadState::Empty { .. } => panic!("expected a running machine"),
        };
        let cancelled = running.with_load_input(
            LoadInput::Cancelled,
            audio::DEFAULT_SAMPLE_RATE,
            test_texture,
        );
        assert_eq!(cancelled.status_text(), "Loaded: game.nes");
        match cancelled {
            LoadState::Running { machine, .. } => assert_eq!(machine.clock_cycles(), clock),
            LoadState::Empty { .. } => panic!("expected the machine to survive a cancel"),
        }
    }

    #[test]
    fn hard_reset_clears_the_halt_and_restarts_the_clock() {
        let mut state = LoadState::empty().with_load_input(
            chosen("game.nes", Ok(test_ines())),
            audio::DEFAULT_SAMPLE_RATE,
            test_texture,
        );
        if let LoadState::Running { machine, .. } = &mut state {
            let _ = machine.tick();
        }
        let clock = match &state {
            LoadState::Running { machine, .. } => machine.clock_cycles(),
            LoadState::Empty { .. } => panic!("expected a running machine"),
        };
        assert!(
            clock > 0,
            "the tick must advance the clock for this test to bite"
        );
        state.record_frame_result(ExecuteResult::Stop(3));
        assert!(state.is_halted());

        state.apply_reset(ResetKind::Hard);

        assert!(!state.is_halted());
        assert!(state.wants_repaint());
        match &state {
            LoadState::Running { machine, .. } => assert_eq!(machine.clock_cycles(), 0),
            LoadState::Empty { .. } => panic!("expected a running machine"),
        }
    }

    #[test]
    fn soft_reset_clears_the_halt_and_keeps_running() {
        let mut state = LoadState::empty().with_load_input(
            chosen("game.nes", Ok(test_ines())),
            audio::DEFAULT_SAMPLE_RATE,
            test_texture,
        );
        if let LoadState::Running { machine, .. } = &mut state {
            let _ = machine.tick();
        }
        let clock = match &state {
            LoadState::Running { machine, .. } => machine.clock_cycles(),
            LoadState::Empty { .. } => panic!("expected a running machine"),
        };
        assert!(
            clock > 0,
            "the tick must advance the clock for this test to bite"
        );
        state.record_frame_result(ExecuteResult::Halt);
        assert!(state.is_halted());

        state.apply_reset(ResetKind::Soft);

        assert!(!state.is_halted());
        assert!(state.wants_repaint());
        assert_eq!(state.status_text(), "Loaded: game.nes");
        match &state {
            LoadState::Running { machine, .. } => assert_eq!(machine.clock_cycles(), clock),
            LoadState::Empty { .. } => panic!("expected a running machine"),
        }
    }

    #[test]
    fn reset_with_nothing_loaded_changes_nothing() {
        let mut state = LoadState::empty();

        state.apply_reset(ResetKind::Soft);

        assert!(matches!(state, LoadState::Empty { .. }));
        assert_eq!(state.status_text(), "No ROM loaded");
    }

    #[test]
    fn halt_freezes_on_the_last_frame_with_the_halt_status() {
        let mut state = LoadState::empty().with_load_input(
            chosen("game.nes", Ok(test_ines())),
            audio::DEFAULT_SAMPLE_RATE,
            test_texture,
        );

        state.record_frame_result(ExecuteResult::Halt);

        assert!(state.is_halted());
        assert!(!state.wants_repaint(), "a halted machine must not repaint");
        assert_eq!(state.status_text(), "Halted: invalid instruction");
    }

    #[test]
    fn stop_freezes_with_its_code() {
        let mut state = LoadState::empty().with_load_input(
            chosen("game.nes", Ok(test_ines())),
            audio::DEFAULT_SAMPLE_RATE,
            test_texture,
        );

        state.record_frame_result(ExecuteResult::Stop(7));

        assert!(state.is_halted());
        assert!(!state.wants_repaint());
        assert_eq!(state.status_text(), "Stopped with code 7");
    }

    #[test]
    fn should_reset_keeps_running() {
        let mut state = LoadState::empty().with_load_input(
            chosen("game.nes", Ok(test_ines())),
            audio::DEFAULT_SAMPLE_RATE,
            test_texture,
        );

        state.record_frame_result(ExecuteResult::ShouldReset);

        assert!(!state.is_halted());
        assert!(state.wants_repaint());
        assert_eq!(state.status_text(), "Loaded: game.nes");
    }

    #[test]
    fn continue_keeps_running() {
        let mut state = LoadState::empty().with_load_input(
            chosen("game.nes", Ok(test_ines())),
            audio::DEFAULT_SAMPLE_RATE,
            test_texture,
        );

        state.record_frame_result(ExecuteResult::Continue);

        assert!(!state.is_halted());
        assert!(state.wants_repaint());
        assert_eq!(state.status_text(), "Loaded: game.nes");
    }

    #[test]
    fn nothing_loaded_never_requests_repaints() {
        assert!(!LoadState::empty().wants_repaint());
        let failed = LoadState::empty().with_load_input(
            chosen("broken.nes", Err("invalid iNES header".to_owned())),
            audio::DEFAULT_SAMPLE_RATE,
            test_texture,
        );
        assert!(!failed.wants_repaint());
    }

    #[test]
    fn loading_a_new_rom_clears_the_halt() {
        let mut state = LoadState::empty().with_load_input(
            chosen("first.nes", Ok(test_ines())),
            audio::DEFAULT_SAMPLE_RATE,
            test_texture,
        );
        state.record_frame_result(ExecuteResult::Halt);
        assert!(state.is_halted());

        let state = state.with_load_input(
            chosen("second.nes", Ok(test_ines())),
            audio::DEFAULT_SAMPLE_RATE,
            test_texture,
        );

        assert!(!state.is_halted());
        assert!(state.wants_repaint());
        assert_eq!(state.status_text(), "Loaded: second.nes");
    }

    #[test]
    fn a_failed_load_keeps_a_halted_machine_halted() {
        let mut state = LoadState::empty().with_load_input(
            chosen("game.nes", Ok(test_ines())),
            audio::DEFAULT_SAMPLE_RATE,
            test_texture,
        );
        state.record_frame_result(ExecuteResult::Halt);

        let state = state.with_load_input(
            chosen("broken.nes", Err("invalid iNES header".to_owned())),
            audio::DEFAULT_SAMPLE_RATE,
            test_texture,
        );

        assert!(state.is_halted());
        assert!(!state.wants_repaint());
        assert_eq!(state.status_text(), "Failed to load: invalid iNES header");
    }

    #[test]
    fn parse_failure_reads_invalid_ines_header() {
        let path = std::env::temp_dir().join(format!(
            "nes_gui_invalid_{}_{}.nes",
            std::process::id(),
            line!()
        ));
        std::fs::write(&path, b"not a rom").unwrap();

        assert_eq!(load_ines_file(&path).unwrap_err(), "invalid iNES header");

        std::fs::remove_file(&path).unwrap();
    }

    #[test]
    fn unreadable_file_reports_the_os_error() {
        let path = std::env::temp_dir().join(format!(
            "nes_gui_missing_{}_{}.nes",
            std::process::id(),
            line!()
        ));
        let _ = std::fs::remove_file(&path);

        let error = load_ines_file(&path).unwrap_err();

        assert!(
            error.contains("No such file or directory"),
            "unexpected error: {error}"
        );
    }

    /// Feed the pacer repaint timestamps at `hz` for `seconds` and count steps.
    fn paced_steps(hz: u32, seconds: u32) -> u32 {
        let start = std::time::Instant::now();
        let mut pacer = FramePacer::new(start);
        let mut steps = 0;
        for i in 1..=hz as u64 * seconds as u64 {
            let now = start + Duration::from_secs_f64(i as f64 / hz as f64);
            steps += pacer.steps(now);
        }
        steps
    }

    #[test]
    fn the_pacer_steps_at_the_nes_frame_rate_whatever_the_repaint_rate() {
        // The audio device consumes the machine's APU Sample Rate in samples
        // per second (44 100 Hz by default; the GUI choice may differ), so the
        // pacer must produce one NES frame per FRAME_DURATION regardless of
        // how often egui repaints.
        let expected = (10.0 / FRAME_DURATION.as_secs_f64()).round() as i64;
        for hz in [58, 60, 144] {
            let steps = paced_steps(hz, 10) as i64;
            assert!(
                (steps - expected).abs() <= 1,
                "repaint {hz} Hz stepped {steps} frames, expected ~{expected}"
            );
        }
    }

    #[test]
    fn repeated_repaints_at_the_same_instant_step_one_frame() {
        let now = std::time::Instant::now();
        let mut pacer = FramePacer::new(now);

        assert_eq!(pacer.steps(now), 1);
        for _ in 0..100 {
            assert_eq!(pacer.steps(now), 0, "an event repaint must not add a frame");
        }
    }

    #[test]
    fn a_long_stall_resyncs_instead_of_bursting() {
        let start = std::time::Instant::now();
        let mut pacer = FramePacer::new(start);
        let stalled = start + Duration::from_secs(5);

        assert_eq!(pacer.steps(stalled), FramePacer::MAX_CATCH_UP);
        // The deadline resynced to the stall, so the next pass runs one frame.
        assert_eq!(pacer.steps(stalled), 1);
        assert!(pacer.time_until_next(stalled) <= FRAME_DURATION);
    }

    #[test]
    fn opening_a_config_window_marks_it_open_and_drops_the_capture() {
        let mut config = ConfigWindowState {
            capture: Some(CaptureRequest::Hotkey(HotkeyCommand::Mute)),
            ..ConfigWindowState::default()
        };

        config.open(ConfigWindow::Input);

        assert!(config.is_open());
        assert!(config.is_showing(ConfigWindow::Input));
        assert_eq!(
            config.capture, None,
            "the key that opened the window cannot bind a cell"
        );
    }

    #[test]
    fn opening_one_config_window_replaces_the_other() {
        let mut config = ConfigWindowState::default();
        config.open(ConfigWindow::Input);

        config.open(ConfigWindow::Hotkeys);

        assert!(config.is_showing(ConfigWindow::Hotkeys));
        assert!(!config.is_showing(ConfigWindow::Input));
    }

    #[test]
    fn closing_returns_the_releases_suppressed_while_open() {
        let mut config = ConfigWindowState::default();
        config.open(ConfigWindow::Input);
        config.suppress([
            PadEdge::Press(PadPort::A, Button::A),
            PadEdge::Release(PadPort::A, Button::A),
        ]);

        config.close();

        assert!(!config.is_open());
        assert_eq!(
            config.take_pending_releases(),
            vec![PadEdge::Release(PadPort::A, Button::A)],
            "only releases are replayed; a suppressed press never reached the machine"
        );
        assert!(
            config.take_pending_releases().is_empty(),
            "draining is one-shot"
        );
    }

    #[test]
    fn an_unmodified_hotkey_refuses_a_controller_capture() {
        let hotkeys = HotkeysConfig::default();

        assert_eq!(
            controller_capture_conflict(&hotkeys, Key::M).map(|notice| notice.text()),
            Some("M is already bound to the Mute hotkey.".to_owned())
        );
        assert_eq!(
            controller_capture_conflict(&hotkeys, Key::Q),
            None,
            "Ctrl+Q is modified and may share the base key"
        );
        assert_eq!(controller_capture_conflict(&hotkeys, Key::S), None);
    }

    #[test]
    fn a_controller_binding_refuses_an_unmodified_hotkey_capture() {
        let input = InputConfig::default();

        assert_eq!(
            hotkey_capture_conflict(&input, Hotkey::new(Key::Z, HotkeyModifiers::NONE), false)
                .map(|notice| notice.text()),
            Some("Z is already bound to Controller 1 A.".to_owned())
        );
        assert_eq!(
            hotkey_capture_conflict(&input, Hotkey::new(Key::Z, HotkeyModifiers::CTRL), false),
            None,
            "a modified hotkey may share the base key"
        );
        assert_eq!(
            hotkey_capture_conflict(&input, Hotkey::new(Key::S, HotkeyModifiers::NONE), false),
            None
        );
    }

    #[test]
    fn a_turbo_keyboard_cell_also_refuses_an_unmodified_hotkey_capture() {
        let mut input = InputConfig::default();
        input.set_turbo_keyboard(PadPort::A, Button::A, Some(Key::T));

        assert_eq!(
            hotkey_capture_conflict(&input, Hotkey::new(Key::T, HotkeyModifiers::NONE), false)
                .map(|notice| notice.text()),
            Some("T is already bound to Controller 1 Turbo A.".to_owned())
        );
    }

    /// A unique settings file under the temp dir, cleaned by the caller.
    fn temp_settings(tag: &str) -> std::path::PathBuf {
        std::env::temp_dir()
            .join(format!("nes_gui_cross_{}_{tag}", std::process::id()))
            .join(config::SETTINGS_FILE)
    }

    #[test]
    fn all_settings_sections_coexist_in_one_document() {
        let path = temp_settings("all");
        std::fs::create_dir_all(path.parent().unwrap()).unwrap();
        std::fs::write(
            &path,
            "# my settings\n\n# input stays here\n[input]\nfuture = \"keep\"\n\n# font stays here\n[font]\nfuture = \"keep\"\n\n# audio stays here\n[audio]\nfuture = \"keep\"\n\n# widener stays here\n[audio.stereo_widener]\nfuture = \"keep\"\n\n# hotkeys stay here\n[hotkeys]\nfuture = \"keep\"\n\n# language stays here\n[language]\nfuture = \"keep\"\n",
        )
        .unwrap();

        let mut input = InputConfig::load_from(Some(path.clone()));
        input.set_keyboard(PadPort::A, Button::A, Some(Key::Z));
        let mut font = FontConfig::load_from(Some(path.clone()));
        font.set(font::FontChoice {
            size: 20.0,
            family: Some("Cross Family".to_owned()),
        });
        let mut audio = AudioConfig::load_from(Some(path.clone()));
        audio.set_gain(2.0);
        audio.save_gain();
        audio.set_stereo_enabled(true);
        audio.set_stereo_width(0.75);
        audio.save_stereo_widener();
        let mut hotkeys = HotkeysConfig::load_from(Some(path.clone()));
        hotkeys.set(
            HotkeyCommand::Exit,
            Some(Hotkey::new(Key::F7, HotkeyModifiers::CTRL)),
        );
        let mut language = LanguageConfig::load_from(Some(path.clone()));
        language.set(Language::SimplifiedChinese);

        // Each section reloads its own value from the shared document.
        assert_eq!(
            InputConfig::load_from(Some(path.clone())).keyboard_button(PadPort::A, Key::Z),
            Some(Button::A)
        );
        let font = FontConfig::load_from(Some(path.clone()));
        assert_eq!(font.base_size(), 20.0);
        assert_eq!(font.family(), Some("Cross Family"));
        let audio = AudioConfig::load_from(Some(path.clone()));
        assert_eq!(audio.gain(), 2.0);
        assert!(audio.stereo_enabled());
        assert_eq!(audio.stereo_width(), 0.75);
        assert_eq!(
            HotkeysConfig::load_from(Some(path.clone())).binding(HotkeyCommand::Exit),
            Some(Hotkey::new(Key::F7, HotkeyModifiers::CTRL))
        );
        assert_eq!(
            LanguageConfig::load_from(Some(path.clone())).saved(),
            Some(Language::SimplifiedChinese)
        );

        // ...and every save left the other sections' comments and unknown
        // keys alone.
        let body = std::fs::read_to_string(&path).unwrap();
        for marker in [
            "# my settings",
            "# input stays here",
            "# font stays here",
            "# audio stays here",
            "# widener stays here",
            "# hotkeys stay here",
            "# language stays here",
        ] {
            assert!(body.contains(marker), "lost {marker:?}: {body}");
        }
        for section in [
            "input",
            "font",
            "audio",
            "audio.stereo_widener",
            "hotkeys",
            "language",
        ] {
            assert!(
                body.contains(&format!("[{section}]")),
                "lost [{section}]: {body}"
            );
        }
        assert_eq!(body.matches("future = \"keep\"").count(), 6, "{body}");
        std::fs::remove_dir_all(path.parent().unwrap()).unwrap();
    }

    #[test]
    fn closing_drops_the_armed_capture() {
        let mut config = ConfigWindowState {
            capture: Some(CaptureRequest::Hotkey(HotkeyCommand::Mute)),
            ..ConfigWindowState::default()
        };

        config.close();

        assert_eq!(config.capture, None);
    }

    /// Step `frames` emulated frames with Rewind capture enabled.
    fn run_frames(state: &mut LoadState, frames: usize) {
        let mut monitor = ApuMonitor::new();
        for _ in 0..frames {
            state.step_frame_with_capture(None, &mut monitor, 1.0, true);
        }
    }

    fn emulated_frame(state: &LoadState) -> u64 {
        match state {
            LoadState::Running { machine, .. } => machine.frame_no() as u64,
            LoadState::Empty { .. } => panic!("expected a running machine"),
        }
    }

    fn buffered_entries(state: &LoadState) -> usize {
        match state {
            LoadState::Running { rewind, .. } => rewind.len(),
            LoadState::Empty { .. } => panic!("expected a running machine"),
        }
    }

    #[test]
    fn rewind_captures_one_entry_every_twelfth_frame() {
        let mut state = running_state();
        run_frames(&mut state, 11);
        assert_eq!(buffered_entries(&state), 0, "nothing before the boundary");
        run_frames(&mut state, 1);
        assert_eq!(buffered_entries(&state), 1, "first Frame boundary");
        run_frames(&mut state, 24);
        assert_eq!(buffered_entries(&state), 3);
    }

    #[test]
    fn rewind_steps_back_a_second_and_previews_the_stored_frame() {
        let mut state = running_state();
        run_frames(&mut state, 120); // entries at frames 12, 24, ..., 120
        assert_eq!(buffered_entries(&state), 10);

        assert!(state.enter_rewind());
        assert_eq!(state.rewind_preview_frame(), Some(120));
        assert_eq!(state.rewind_offset_seconds(), Some(0.0));

        assert!(state.step_rewind());
        assert_eq!(state.rewind_preview_frame(), Some(60), "one second back");
        assert_eq!(state.rewind_offset_seconds(), Some(1.0));
        assert_eq!(
            state.rewind_overlay_text().as_deref(),
            Some("Rewind 1.0s   A Resume   B Cancel")
        );
        assert_eq!(
            emulated_frame(&state),
            120,
            "preview does not touch the machine"
        );

        assert!(state.step_rewind());
        assert_eq!(
            state.rewind_preview_frame(),
            Some(12),
            "clamped at the oldest"
        );
        assert!(state.step_rewind());
        assert_eq!(state.rewind_preview_frame(), Some(12), "still clamped");
    }

    #[test]
    fn rewind_commit_restores_the_preview_and_keeps_older_history() {
        let mut state = running_state();
        run_frames(&mut state, 120);
        assert!(state.enter_rewind());
        assert!(state.step_rewind());
        assert_eq!(state.rewind_preview_frame(), Some(60));

        assert!(state.commit_rewind());

        assert!(!state.rewind_active());
        assert_eq!(
            emulated_frame(&state),
            60,
            "the previewed entry is restored"
        );
        assert!(state.enter_rewind());
        assert_eq!(
            state.rewind_preview_frame(),
            Some(60),
            "newer entries are gone, so the committed entry is newest"
        );
        assert!(state.step_rewind());
        assert_eq!(
            state.rewind_preview_frame(),
            Some(12),
            "older history survived the commit"
        );
    }

    #[test]
    fn rewind_cancel_restores_the_newest_and_keeps_the_buffer() {
        let mut state = running_state();
        run_frames(&mut state, 120);
        assert!(state.enter_rewind());
        assert!(state.step_rewind());
        assert_eq!(state.rewind_preview_frame(), Some(60));

        assert!(state.cancel_rewind());

        assert!(!state.rewind_active());
        assert_eq!(emulated_frame(&state), 120, "newest entry restored");
        assert_eq!(buffered_entries(&state), 10, "cancel keeps the buffer");
    }

    #[test]
    fn rewind_works_from_a_halted_machine_and_commit_resumes_it() {
        let mut state = running_state();
        run_frames(&mut state, 24);
        state.record_frame_result(ExecuteResult::Halt);
        assert!(state.is_halted());

        assert!(state.enter_rewind());
        assert!(state.step_rewind());
        assert!(state.commit_rewind());

        assert!(!state.is_halted(), "a healthy restore clears the halt");
        assert_eq!(emulated_frame(&state), 12);
        run_frames(&mut state, 1);
        assert!(emulated_frame(&state) > 12, "the machine runs again");
    }

    #[test]
    fn a_reset_clears_the_rewind_buffer() {
        let mut state = running_state();
        run_frames(&mut state, 24);
        assert_eq!(buffered_entries(&state), 2);
        state.apply_reset(ResetKind::Soft);
        assert_eq!(buffered_entries(&state), 0, "soft reset clears");

        let mut state = running_state();
        run_frames(&mut state, 24);
        assert_eq!(buffered_entries(&state), 2);
        state.apply_reset(ResetKind::Hard);
        assert_eq!(buffered_entries(&state), 0, "hard reset clears");
    }

    #[test]
    fn a_rom_load_clears_the_rewind_buffer() {
        let mut state = running_state();
        run_frames(&mut state, 24);
        assert_eq!(buffered_entries(&state), 2);

        state = state.with_load_input(
            chosen("other.nes", Ok(test_ines())),
            audio::DEFAULT_SAMPLE_RATE,
            test_texture,
        );

        assert_eq!(buffered_entries(&state), 0, "history never spans machines");
    }

    #[test]
    fn a_frame_loop_soft_reset_clears_rewind_and_leaves_the_mode() {
        let mut state = running_state();
        run_frames(&mut state, 24);
        assert!(state.enter_rewind());

        state.record_frame_result(ExecuteResult::ShouldReset);

        assert!(!state.rewind_active());
        assert_eq!(buffered_entries(&state), 0);
        assert_eq!(state.rewind_preview_frame(), None);
        assert!(!state.enter_rewind(), "no old entry can be restored");
    }

    #[test]
    fn a_reset_during_rewind_mode_forgets_every_entry() {
        for kind in [ResetKind::Hard, ResetKind::Soft] {
            let mut state = running_state();
            run_frames(&mut state, 24);
            assert!(state.enter_rewind());

            state.apply_reset(kind);

            assert!(!state.rewind_active(), "{kind:?} reset ends the mode");
            assert_eq!(buffered_entries(&state), 0, "{kind:?} reset clears");
            assert_eq!(state.rewind_preview_frame(), None);
            assert!(!state.enter_rewind(), "{kind:?}: nothing to restore");
        }
    }

    #[test]
    fn a_rom_load_during_rewind_mode_replaces_the_machine_and_the_mode() {
        let mut state = running_state();
        run_frames(&mut state, 24);
        assert!(state.enter_rewind());

        state = state.with_load_input(
            chosen("other.nes", Ok(test_ines())),
            audio::DEFAULT_SAMPLE_RATE,
            test_texture,
        );

        assert!(!state.rewind_active(), "the old mode does not survive");
        assert_eq!(buffered_entries(&state), 0, "history never spans machines");
        assert_eq!(state.rewind_preview_frame(), None);
        assert!(!state.enter_rewind(), "no entry from the old machine");
    }

    #[test]
    fn commit_and_cancel_each_end_the_rewind_session_once() {
        for commit in [true, false] {
            let mut state = running_state();
            run_frames(&mut state, 120);
            assert!(state.enter_rewind());
            assert!(state.step_rewind());

            let (output, sink) = audio_output();
            let mut audio = GuiAudio::new();
            audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, || Ok(output));
            audio.set_rewind_muted(true);
            let mut pacer = FramePacer::new(Instant::now() - Duration::from_secs(1));

            let restored = if commit {
                state.commit_rewind()
            } else {
                state.cancel_rewind()
            };
            assert!(restored);
            assert!(end_rewind_session(&mut state, &mut audio, &mut pacer));
            assert!(
                !end_rewind_session(&mut state, &mut audio, &mut pacer),
                "a second call must not discard or re-arm again"
            );

            assert_eq!(sink.discarded.get(), 1, "queued audio dropped once");
            assert!(!audio.rewind_muted());
            assert_eq!(
                pacer.steps(Instant::now()),
                1,
                "the pacer is re-armed: no catch-up burst"
            );
        }
    }

    #[test]
    fn opening_a_config_window_cancels_rewind_and_leaves_no_mode_state() {
        let mut state = running_state();
        run_frames(&mut state, 120);
        assert!(state.enter_rewind());
        assert!(state.step_rewind());
        assert_eq!(state.rewind_preview_frame(), Some(60));

        let (output, sink) = audio_output();
        let mut audio = GuiAudio::new();
        audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, || Ok(output));
        audio.set_rewind_muted(true);
        let mut pacer = FramePacer::new(Instant::now() - Duration::from_secs(1));

        assert!(leave_rewind_for_config(&mut state, &mut audio, &mut pacer));

        assert!(!state.rewind_active(), "the mode does not survive");
        assert_eq!(state.rewind_preview_frame(), None);
        assert_eq!(emulated_frame(&state), 120, "cancel restores newest");
        assert_eq!(buffered_entries(&state), 10, "cancel keeps the buffer");
        assert!(!audio.rewind_muted());
        assert_eq!(sink.discarded.get(), 1);
        assert_eq!(pacer.steps(Instant::now()), 1, "pacing restarts");

        assert!(
            !leave_rewind_for_config(&mut state, &mut audio, &mut pacer),
            "closing the window has nothing left to clean up"
        );
        assert_eq!(sink.discarded.get(), 1);
    }

    #[test]
    fn opening_a_config_window_at_the_newest_entry_keeps_the_live_machine() {
        let mut state = running_state();
        run_frames(&mut state, 125); // live frame 125, newest entry 120

        assert!(state.enter_rewind());
        assert!(state.rewind_at_newest());

        let (output, sink) = audio_output();
        let mut audio = GuiAudio::new();
        audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, || Ok(output));
        audio.set_rewind_muted(true);
        let mut pacer = FramePacer::new(Instant::now() - Duration::from_secs(1));

        assert!(leave_rewind_for_config(&mut state, &mut audio, &mut pacer));

        assert_eq!(
            emulated_frame(&state),
            125,
            "opening a window must not silently rewind to the last capture"
        );
        assert!(!state.rewind_active(), "the mode does not survive");
        assert_eq!(buffered_entries(&state), 10, "the buffer is kept");
        assert!(!audio.rewind_muted());
        assert_eq!(sink.discarded.get(), 1, "queued audio dropped once");
        assert_eq!(pacer.steps(Instant::now()), 1, "pacing restarts");
    }

    #[test]
    fn the_config_pause_keeps_the_machine_runnable_after_it_closes() {
        let mut state = running_state();
        run_frames(&mut state, 120);
        assert!(state.enter_rewind());
        assert!(state.step_rewind());

        let (output, _sink) = audio_output();
        let mut audio = GuiAudio::new();
        audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, || Ok(output));
        audio.set_rewind_muted(true);
        let mut pacer = FramePacer::new(Instant::now());
        leave_rewind_for_config(&mut state, &mut audio, &mut pacer);

        // Closing the window re-arms the pacer and the machine steps again
        // from the restored newest frame, with no rewind state involved.
        let pacer = FramePacer::new(Instant::now());
        run_frames(&mut state, 12);

        assert_eq!(emulated_frame(&state), 132, "emulation resumes");
        assert!(!state.rewind_active());
        assert_eq!(
            pacer.time_until_next(Instant::now()),
            Duration::ZERO,
            "a fresh pacer is immediately due"
        );
    }

    #[test]
    fn holding_y_scrubs_on_the_repeat_clock_and_release_stops() {
        let mut state = running_state();
        run_frames(&mut state, 120); // entries at frames 12..120
        assert!(state.enter_rewind());
        let start = Instant::now();

        assert!(state.step_rewind(), "the tap steps one second");
        assert_eq!(state.rewind_preview_frame(), Some(60));

        assert!(state.hold_rewind(start), "arming keeps the preview");
        assert_eq!(state.rewind_preview_frame(), Some(60), "no step yet");
        assert!(state.hold_rewind(start + Duration::from_millis(49)));
        assert_eq!(state.rewind_preview_frame(), Some(60), "not due");
        assert!(state.hold_rewind(start + Duration::from_millis(50)));
        assert_eq!(state.rewind_preview_frame(), Some(48), "4x: one entry");
        assert!(state.hold_rewind(start + Duration::from_millis(100)));
        assert_eq!(state.rewind_preview_frame(), Some(36));

        state.release_rewind_hold();
        assert!(state.hold_rewind(start + Duration::from_millis(500)));
        assert_eq!(
            state.rewind_preview_frame(),
            Some(36),
            "release stops immediately; a new hold re-arms"
        );
        assert!(state.hold_rewind(start + Duration::from_millis(550)));
        assert_eq!(state.rewind_preview_frame(), Some(24));
    }

    #[test]
    fn the_hold_clamps_at_the_oldest_entry_and_the_overlay_shows_the_maximum() {
        let mut state = running_state();
        run_frames(&mut state, 120);
        assert!(state.enter_rewind());
        let start = Instant::now();
        state.step_rewind();

        for millis in (0..=1000).step_by(50) {
            state.hold_rewind(start + Duration::from_millis(millis));
        }

        assert_eq!(state.rewind_preview_frame(), Some(12), "the oldest entry");
        assert_eq!(
            state.rewind_overlay_text().as_deref(),
            Some("Rewind 1.8s (oldest)   A Resume   B Cancel")
        );
        // Further rewind input is a no-op, never a wrap.
        state.hold_rewind(start + Duration::from_secs(60));
        assert_eq!(state.rewind_preview_frame(), Some(12));
        assert!(state.commit_rewind(), "the clamped entry commits");
    }

    #[test]
    fn disabling_rewind_clears_the_history_and_leaves_the_mode() {
        let mut state = running_state();
        run_frames(&mut state, 24);
        assert!(state.enter_rewind());

        state.clear_rewind();

        assert_eq!(buffered_entries(&state), 0);
        assert!(!state.rewind_active());
    }

    #[test]
    fn changing_depth_resizes_the_running_buffer_and_trims_the_oldest() {
        let mut state = running_state();
        run_frames(&mut state, 720); // 60 entries, capped at the 10 s capacity of 50
        assert_eq!(buffered_entries(&state), 50);

        state.set_rewind_depth(5);

        assert_eq!(buffered_entries(&state), 25, "5 seconds of entries");
        assert!(state.enter_rewind());
        assert_eq!(
            state.rewind_preview_frame(),
            Some(720),
            "the newest entry survives the trim"
        );
    }

    #[test]
    fn capture_is_refused_while_rewind_mode_is_active() {
        let mut state = running_state();
        run_frames(&mut state, 24);
        assert!(state.enter_rewind());
        let before = buffered_entries(&state);

        run_frames(&mut state, 24);

        assert_eq!(buffered_entries(&state), before);
    }

    #[test]
    fn an_open_menu_popup_is_seen_at_the_start_of_the_next_pass() {
        let ctx = Context::default();
        let popup = egui::Id::unique("menu_popup_regression");
        // A menu opens during one pass...
        let mut output = ctx.run_ui(egui::RawInput::default(), |ctx| {
            egui::Popup::open_id(ctx, popup);
        });
        output.textures_delta.clear();
        // ...and the next pass decides whether to reveal the floating bar
        // before drawing any menu. ctx.any_popup_open() only sees popups drawn
        // in the current pass, so it reads false here; menu_popup_open must
        // see the state carried over from the previous pass.
        let mut seen = None;
        let mut output = ctx.run_ui(egui::RawInput::default(), |ctx| {
            seen = Some((menu_popup_open(ctx), ctx.any_popup_open()));
        });
        output.textures_delta.clear();
        assert_eq!(
            seen,
            Some((true, false)),
            "the reveal decision needs the popup state from the previous pass"
        );
    }

    /// Only the two 8-bit sRGB surface formats take the linear-output path.
    #[test]
    fn only_srgb_texture_formats_take_the_linear_path() {
        assert!(is_srgb(wgpu::TextureFormat::Bgra8UnormSrgb));
        assert!(is_srgb(wgpu::TextureFormat::Rgba8UnormSrgb));
        assert!(!is_srgb(wgpu::TextureFormat::Bgra8Unorm));
        assert!(!is_srgb(wgpu::TextureFormat::Rgba8Unorm));
    }

    /// The frame shader parses and validates with naga, the validator wgpu
    /// itself uses, so a WGSL typo fails in `just unit-test` without a GPU.
    #[test]
    fn the_frame_shader_validates() {
        let module =
            naga::front::wgsl::parse_str(include_str!("frame.wgsl")).expect("frame.wgsl parses");
        naga::valid::Validator::new(
            naga::valid::ValidationFlags::all(),
            naga::valid::Capabilities::all(),
        )
        .validate(&module)
        .expect("frame.wgsl validates");

        let entries: Vec<&str> = module
            .entry_points
            .iter()
            .map(|entry| entry.name.as_str())
            .collect();
        for required in [
            "vs_main",
            "fs_main",
            "fs_main_srgb",
            "fs_crt_lite",
            "fs_crt_lite_srgb",
            "fs_scanlines",
            "fs_scanlines_srgb",
            "fs_crt_arcade",
            "fs_crt_arcade_srgb",
            "fs_lcd_grid",
            "fs_lcd_grid_srgb",
            "fs_scale2x",
            "fs_scale2x_srgb",
            "fs_super_eagle",
            "fs_super_eagle_srgb",
            "fs_hq2x",
            "fs_hq2x_srgb",
            "fs_xbr",
            "fs_xbr_srgb",
            "fs_2xsai",
            "fs_2xsai_srgb",
        ] {
            assert!(
                entries.contains(&required),
                "missing entry point {required}: {entries:?}"
            );
        }
    }

    /// A wgpu device plus the frame GPU built for it, shared by the opt-in
    /// GPU tests below.
    fn test_gpu() -> (wgpu::Device, wgpu::Queue, FrameGpu) {
        let instance = wgpu::Instance::default();
        let adapter =
            pollster::block_on(instance.request_adapter(&wgpu::RequestAdapterOptions::default()))
                .expect("an adapter");
        let (device, queue) =
            pollster::block_on(adapter.request_device(&wgpu::DeviceDescriptor::default()))
                .expect("a device");
        let gpu = FrameGpu::new(&device, wgpu::TextureFormat::Rgba8Unorm).expect("pipelines");
        (device, queue, gpu)
    }

    /// Deterministic and high-frequency: every NES pixel differs.
    fn test_frame() -> Vec<u8> {
        let mut rgba = Vec::with_capacity(FRAME_WIDTH * FRAME_HEIGHT * 4);
        for y in 0..FRAME_HEIGHT {
            for x in 0..FRAME_WIDTH {
                rgba.extend_from_slice(&[
                    (x as u8).wrapping_mul(3),
                    (y as u8).wrapping_mul(5),
                    ((x ^ y) as u8).wrapping_mul(7),
                    255,
                ]);
            }
        }
        rgba
    }

    /// Render one Video Filter over the uploaded frame and read the whole RGBA
    /// image back, tightly packed (the wgpu row padding is stripped).
    fn render_filter(
        device: &wgpu::Device,
        queue: &wgpu::Queue,
        gpu: &FrameGpu,
        filter: VideoFilter,
        width: u32,
        height: u32,
    ) -> Vec<u8> {
        let target = device.create_texture(&wgpu::TextureDescriptor {
            label: Some("video filter test target"),
            size: wgpu::Extent3d {
                width,
                height,
                depth_or_array_layers: 1,
            },
            mip_level_count: 1,
            sample_count: 1,
            dimension: wgpu::TextureDimension::D2,
            format: wgpu::TextureFormat::Rgba8Unorm,
            usage: wgpu::TextureUsages::RENDER_ATTACHMENT | wgpu::TextureUsages::COPY_SRC,
            view_formats: &[],
        });
        let view = target.create_view(&wgpu::TextureViewDescriptor::default());
        let mut encoder = device.create_command_encoder(&wgpu::CommandEncoderDescriptor::default());
        {
            let mut pass = encoder.begin_render_pass(&wgpu::RenderPassDescriptor {
                label: Some("video filter test pass"),
                color_attachments: &[Some(wgpu::RenderPassColorAttachment {
                    view: &view,
                    resolve_target: None,
                    ops: wgpu::Operations {
                        load: wgpu::LoadOp::Clear(wgpu::Color::BLACK),
                        store: wgpu::StoreOp::Store,
                    },
                    depth_slice: None,
                })],
                depth_stencil_attachment: None,
                timestamp_writes: None,
                occlusion_query_set: None,
                multiview_mask: None,
            });
            pass.set_pipeline(gpu.pipeline_for(filter));
            pass.set_bind_group(0, &gpu.bind_group, &[]);
            pass.draw(0..3, 0..1);
        }
        let unpadded = width * 4;
        let padded = unpadded.div_ceil(wgpu::COPY_BYTES_PER_ROW_ALIGNMENT)
            * wgpu::COPY_BYTES_PER_ROW_ALIGNMENT;
        let readback = device.create_buffer(&wgpu::BufferDescriptor {
            label: Some("video filter test readback"),
            size: u64::from(padded) * u64::from(height),
            usage: wgpu::BufferUsages::COPY_DST | wgpu::BufferUsages::MAP_READ,
            mapped_at_creation: false,
        });
        encoder.copy_texture_to_buffer(
            wgpu::TexelCopyTextureInfo {
                texture: &target,
                mip_level: 0,
                origin: wgpu::Origin3d::ZERO,
                aspect: wgpu::TextureAspect::All,
            },
            wgpu::TexelCopyBufferInfo {
                buffer: &readback,
                layout: wgpu::TexelCopyBufferLayout {
                    offset: 0,
                    bytes_per_row: Some(padded),
                    rows_per_image: Some(height),
                },
            },
            wgpu::Extent3d {
                width,
                height,
                depth_or_array_layers: 1,
            },
        );
        queue.submit([encoder.finish()]);
        readback.slice(..).map_async(wgpu::MapMode::Read, |_| {});
        device
            .poll(wgpu::PollType::wait_indefinitely())
            .expect("the readback maps");
        let data = readback.slice(..).get_mapped_range().expect("mapped range");
        let mut out = Vec::with_capacity((unpadded * height) as usize);
        for row in 0..height {
            let start = (row * padded) as usize;
            out.extend_from_slice(&data[start..start + unpadded as usize]);
        }
        drop(data);
        readback.unmap();
        out
    }

    /// One RGBA pixel of a tightly packed image.
    fn pixel(rgba: &[u8], width: u32, x: u32, y: u32) -> [u8; 4] {
        let start = ((y * width + x) * 4) as usize;
        rgba[start..start + 4].try_into().expect("four channels")
    }

    /// Opt-in GPU golden (#333): render each accepted filter look over a fixed
    /// synthetic frame at 3x and compare a 64x64 crop. It needs a wgpu adapter,
    /// so it is ignored by default and run by `just video-filter-gpu-test`.
    /// Set `NES_GUI_UPDATE_GOLDEN=1` to rewrite the goldens after an accepted
    /// look change.
    #[test]
    #[ignore = "needs a wgpu adapter; run with just video-filter-gpu-test"]
    fn video_filter_golden() {
        let (device, queue, gpu) = test_gpu();
        gpu.upload(&queue, &test_frame());

        const SCALE: u32 = 3;
        const CROP: u32 = 64;
        let width = FRAME_WIDTH as u32 * SCALE;
        let height = FRAME_HEIGHT as u32 * SCALE;
        for filter in VideoFilter::ALL {
            let rendered = render_filter(&device, &queue, &gpu, filter, width, height);
            let mut got = Vec::with_capacity((CROP * CROP * 4) as usize);
            for y in 0..CROP {
                for x in 0..CROP {
                    got.extend_from_slice(&pixel(&rendered, width, x, y));
                }
            }

            let golden_path = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join(format!(
                "goldens/video-filter-{}-3x-64x64.rgba",
                filter.id()
            ));
            if std::env::var_os("NES_GUI_UPDATE_GOLDEN").is_some() {
                std::fs::create_dir_all(golden_path.parent().unwrap()).unwrap();
                std::fs::write(&golden_path, &got).unwrap();
                continue;
            }
            let golden = std::fs::read(&golden_path).unwrap_or_else(|error| {
                panic!(
                    "cannot read {} ({error}); regenerate with NES_GUI_UPDATE_GOLDEN=1",
                    golden_path.display()
                )
            });
            assert_eq!(got.len(), golden.len(), "{} golden size", filter.id());
            let max_diff = got
                .iter()
                .zip(&golden)
                .map(|(a, b)| a.abs_diff(*b))
                .max()
                .unwrap_or(0);
            assert!(
                max_diff <= 3,
                "Video Filter {} golden drifted (max channel diff {max_diff}); if the look \
                 change is intended, regenerate with NES_GUI_UPDATE_GOLDEN=1",
                filter.id()
            );
        }
    }

    /// Opt-in 4K timing companion to the golden: one full-frame pass per
    /// filter, printed for the record. No assertion: GPU clocks and adapters
    /// vary. Run with `just video-filter-gpu-test`.
    #[test]
    #[ignore = "needs a wgpu adapter; run with just video-filter-gpu-test"]
    fn video_filter_4k_timing() {
        let (device, queue, gpu) = test_gpu();

        const WIDTH: u32 = 3840;
        const HEIGHT: u32 = 2160;
        let target = device.create_texture(&wgpu::TextureDescriptor {
            label: Some("video filter 4K timing target"),
            size: wgpu::Extent3d {
                width: WIDTH,
                height: HEIGHT,
                depth_or_array_layers: 1,
            },
            mip_level_count: 1,
            sample_count: 1,
            dimension: wgpu::TextureDimension::D2,
            format: wgpu::TextureFormat::Rgba8Unorm,
            usage: wgpu::TextureUsages::RENDER_ATTACHMENT,
            view_formats: &[],
        });
        let view = target.create_view(&wgpu::TextureViewDescriptor::default());

        for filter in VideoFilter::ALL {
            let mut warmup =
                device.create_command_encoder(&wgpu::CommandEncoderDescriptor::default());
            {
                let mut pass = warmup.begin_render_pass(&wgpu::RenderPassDescriptor {
                    label: Some("video filter 4K warmup"),
                    color_attachments: &[Some(wgpu::RenderPassColorAttachment {
                        view: &view,
                        resolve_target: None,
                        ops: wgpu::Operations {
                            load: wgpu::LoadOp::Clear(wgpu::Color::BLACK),
                            store: wgpu::StoreOp::Store,
                        },
                        depth_slice: None,
                    })],
                    depth_stencil_attachment: None,
                    timestamp_writes: None,
                    occlusion_query_set: None,
                    multiview_mask: None,
                });
                pass.set_pipeline(gpu.pipeline_for(filter));
                pass.set_bind_group(0, &gpu.bind_group, &[]);
                pass.draw(0..3, 0..1);
            }
            queue.submit([warmup.finish()]);
            device
                .poll(wgpu::PollType::wait_indefinitely())
                .expect("warmup done");

            const RUNS: u32 = 5;
            let start = std::time::Instant::now();
            for _ in 0..RUNS {
                let mut encoder =
                    device.create_command_encoder(&wgpu::CommandEncoderDescriptor::default());
                {
                    let mut pass = encoder.begin_render_pass(&wgpu::RenderPassDescriptor {
                        label: Some("video filter 4K timing"),
                        color_attachments: &[Some(wgpu::RenderPassColorAttachment {
                            view: &view,
                            resolve_target: None,
                            ops: wgpu::Operations {
                                load: wgpu::LoadOp::Clear(wgpu::Color::BLACK),
                                store: wgpu::StoreOp::Store,
                            },
                            depth_slice: None,
                        })],
                        depth_stencil_attachment: None,
                        timestamp_writes: None,
                        occlusion_query_set: None,
                        multiview_mask: None,
                    });
                    pass.set_pipeline(gpu.pipeline_for(filter));
                    pass.set_bind_group(0, &gpu.bind_group, &[]);
                    pass.draw(0..3, 0..1);
                }
                queue.submit([encoder.finish()]);
                device
                    .poll(wgpu::PollType::wait_indefinitely())
                    .expect("pass done");
            }
            println!(
                "4K {}: {:.3} ms",
                filter.id(),
                start.elapsed().as_secs_f64() * 1000.0 / f64::from(RUNS)
            );
        }
    }

    /// Opt-in GPU no-op check: at exactly one device pixel per NES pixel every
    /// filter's fade is 0, so each must render byte-identically to Off.
    #[test]
    #[ignore = "needs a wgpu adapter; run with just video-filter-gpu-test"]
    fn video_filters_are_a_no_op_at_1x() {
        let (device, queue, gpu) = test_gpu();
        gpu.upload(&queue, &test_frame());

        let width = FRAME_WIDTH as u32;
        let height = FRAME_HEIGHT as u32;
        let off = render_filter(&device, &queue, &gpu, VideoFilter::Off, width, height);
        for filter in VideoFilter::ALL {
            let got = render_filter(&device, &queue, &gpu, filter, width, height);
            assert!(got == off, "{} is not a no-op at 1x", filter.id());
        }
    }

    /// Opt-in GPU check at a fractional Fit scale (1.5x): the fade is 0.5, so
    /// each upscaled fragment must differ from both the nearest 1x sample and
    /// the full 2x algorithm output. That pins 0 < fade < 1.
    #[test]
    #[ignore = "needs a wgpu adapter; run with just video-filter-gpu-test"]
    fn video_filter_fades_in_at_a_fractional_scale() {
        let (device, queue, gpu) = test_gpu();
        // Flat 8x8 blocks: Scale2x only rewrites a pixel when its neighbours
        // tie, which a per-pixel gradient almost never does.
        const PALETTE: [[u8; 3]; 4] = [[220, 40, 40], [40, 200, 60], [50, 60, 230], [230, 210, 50]];
        let mut frame = Vec::with_capacity(FRAME_WIDTH * FRAME_HEIGHT * 4);
        for y in 0..FRAME_HEIGHT {
            for x in 0..FRAME_WIDTH {
                let color = PALETTE[((x / 8) * 3 + y / 8) % PALETTE.len()];
                frame.extend_from_slice(&[color[0], color[1], color[2], 255]);
            }
        }
        gpu.upload(&queue, &frame);

        let nearest = render_filter(&device, &queue, &gpu, VideoFilter::Off, 256, 240);
        let full = render_filter(&device, &queue, &gpu, VideoFilter::Scale2x, 512, 480);
        let faded = render_filter(&device, &queue, &gpu, VideoFilter::Scale2x, 384, 360);

        let mut pinned = 0;
        for y in 0..360u32 {
            for x in 0..384u32 {
                // The shader's own cell/sub math at 1.5x.
                let pos_x = (x as f32 + 0.5) / 1.5;
                let pos_y = (y as f32 + 0.5) / 1.5;
                let cell_x = pos_x.floor();
                let cell_y = pos_y.floor();
                let sub_x = (pos_x * 2.0).floor() - cell_x * 2.0;
                let sub_y = (pos_y * 2.0).floor() - cell_y * 2.0;

                let near = pixel(&nearest, 256, cell_x as u32, cell_y as u32);
                let full_px = pixel(
                    &full,
                    512,
                    cell_x as u32 * 2 + sub_x as u32,
                    cell_y as u32 * 2 + sub_y as u32,
                );
                // Only pin fragments where nearest and the full algorithm
                // differ enough that a 0.5 mix cannot round back to either.
                let spread = near
                    .iter()
                    .zip(full_px.iter())
                    .map(|(a, b)| a.abs_diff(*b))
                    .max()
                    .unwrap();
                if spread < 8 {
                    continue;
                }
                let got = pixel(&faded, 384, x, y);
                assert_ne!(got, near, "fade is 0 at ({x}, {y})");
                assert_ne!(got, full_px, "fade is 1 at ({x}, {y})");
                pinned += 1;
            }
        }
        assert!(pinned > 1000, "only {pinned} fragments pinned the fade");
    }
}
