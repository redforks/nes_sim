//! eframe front end for the NES emulator.
//!
//! The crate is the GUI shell around [`nes_core`]: it owns the window, the
//! File and Control menus, ROM loading, per-port input translation and frame
//! presentation. All emulation policy stays in `nes_core`; this crate only
//! drives it.

mod config;
mod font;
mod gamepad;
mod input;
mod monitor;
mod recent;

use std::path::Path;
use std::time::{Duration, Instant};

use eframe::App;
use eframe::egui::{
    self, CentralPanel, Color32, ColorImage, Image, MenuBar, Panel, TextureHandle, TextureOptions,
    Ui, ViewportCommand,
};
use nes_audio::{AudioOutput, CpalAudioSink};
use nes_core::{
    EmptyPlugin, ExecuteResult, ines::INesFile, nes::NesMcu, nes::apu::ApuTraceChannel,
    nes::controller::Button, nes_machine::NesMachine,
};

use font::{FontConfig, FontWindow};
use gamepad::{ConnectedPad, Gamepads};
use input::{
    BUTTONS, BindingTarget, CaptureResult, InputConfig, PadEdge, PadPin, PadPort, PadStatus,
    PadUuid, TURBO_BUTTONS, TurboEdge, TurboState, captured_key, captured_pad_button,
    gamepad_button_name, pad_status, turbo_index,
};
use monitor::{ApuMonitor, decimate};
use recent::RecentRoms;

/// Width of the NES visible frame in pixels.
const FRAME_WIDTH: usize = 256;
/// Height of the NES visible frame in pixels.
const FRAME_HEIGHT: usize = 240;
/// One NTSC PPU frame: 89,342 dots at 5,369,318 Hz (~60.0988 Hz). Pacing at
/// this rate makes the APU produce exactly `Apu::SAMPLE_RATE` samples per
/// second, so the live audio queue neither drains nor overflows.
const FRAME_DURATION: Duration = Duration::from_nanos(16_639_357);
/// Height of one APU Monitor graph, in pixels.
const MONITOR_GRAPH_HEIGHT: f32 = 70.0;
/// Static label of the mixed-output graph: name plus its normalized range.
const MIXED_GRAPH_LABEL: &str = "Mixed  \u{b1}1.0";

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
            Self::InvalidInstruction => "Halted: invalid instruction".to_owned(),
            Self::Stopped(code) => format!("Stopped with code {code}"),
        }
    }
}

/// The GUI's load slot: nothing loaded, or a running machine with its frame
/// texture. `message` overrides the derived status line (load errors); `halt`
/// records why a machine stopped stepping.
enum LoadState {
    Empty {
        message: Option<String>,
    },
    Running {
        machine: Box<NesGuiMachine>,
        texture: TextureHandle,
        file_name: String,
        /// Overrides the derived status line (load errors).
        message: Option<String>,
        /// A `Stop`/`Halt` result froze the machine: keep the last frame,
        /// stop stepping and stop requesting repaints until another ROM is
        /// loaded.
        halt: Option<Halt>,
    },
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

impl LoadState {
    /// Apply a Control-menu reset to the running machine and clear any halt,
    /// so stepping and repaints resume. A no-op with nothing loaded.
    fn apply_reset(&mut self, kind: ResetKind) {
        let Self::Running { machine, halt, .. } = self else {
            return;
        };
        match kind {
            ResetKind::Hard => machine.hard_reset(),
            ResetKind::Soft => machine.soft_reset(),
        }
        *halt = None;
    }

    /// Nothing loaded, no error.
    fn empty() -> Self {
        Self::Empty { message: None }
    }

    /// The status line to display.
    fn status_text(&self) -> String {
        match self {
            Self::Empty { message: None } => "No ROM loaded".to_owned(),
            Self::Empty {
                message: Some(message),
            }
            | Self::Running {
                message: Some(message),
                ..
            } => message.clone(),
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
            } => format!("Loaded: {file_name}"),
        }
    }

    /// Replace the override message (load error).
    fn with_message(mut self, message: Option<String>) -> Self {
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
        file_name: String,
        make_texture: impl FnOnce() -> TextureHandle,
    ) -> Self {
        let texture = match self {
            Self::Running { texture, .. } => texture,
            Self::Empty { .. } => make_texture(),
        };
        Self::Running {
            machine,
            texture,
            file_name,
            message: None,
            halt: None,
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
    /// frame's samples go to `audio` (push, then flush the frame tail); empty
    /// and halted states push nothing.
    fn step_frame(&mut self, audio: Option<&mut AudioOutput>, monitor: &mut ApuMonitor) {
        if self.is_halted() {
            return;
        }

        let result = match self {
            Self::Running {
                machine, texture, ..
            } => {
                let output = machine.process_frame();
                let result = output.status;
                // The monitor reads the frame's mixed samples even when the
                // audio device is missing or muted: it never depends on the
                // cpal stream.
                monitor.push_mixed(output.audio);
                if let Some(audio) = audio {
                    audio.push_samples(output.audio);
                    audio.flush_frame();
                }
                let image =
                    ColorImage::from_rgba_unmultiplied([FRAME_WIDTH, FRAME_HEIGHT], output.frame);
                texture.set(image, TextureOptions::NEAREST);
                Some(result)
            }
            Self::Empty { .. } => None,
        };

        if let Some(result) = result {
            self.record_frame_result(result);
        }
    }

    /// Match one frame's [`ExecuteResult`], mirroring `nescli`'s
    /// present-then-match handling: `ShouldReset` soft-resets and keeps
    /// running; `Stop`/`Halt` freeze the machine.
    fn record_frame_result(&mut self, result: ExecuteResult) {
        match result {
            ExecuteResult::Continue => {}
            ExecuteResult::ShouldReset => {
                if let Self::Running { machine, .. } = self {
                    machine.soft_reset();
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
            Self::Empty { message } => *message = Some(halt.status_text()),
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
        make_texture: impl FnOnce() -> TextureHandle,
    ) -> Self {
        match input {
            LoadInput::Cancelled => self,
            LoadInput::Chosen { file_name, rom } => match rom {
                Ok(ines) => {
                    let machine = Box::new(NesGuiMachine::new(&ines, EmptyPlugin::new()));
                    self.with_machine(machine, file_name, make_texture)
                }
                Err(error) => self.with_message(Some(format!("Failed to load: {error}"))),
            },
        }
    }
}

/// The GUI's live audio slot.
///
/// One stream lives for the app's lifetime: it opens after the first
/// successful ROM load and survives reloads and halts. A device that cannot
/// open leaves the slot empty and its reason in the status line; emulation
/// keeps running silently.
struct GuiAudio {
    output: Option<AudioOutput>,
    /// Why the device could not open, appended to the status line.
    error: Option<String>,
    /// Control > Mute: drop frame samples instead of queueing them.
    muted: bool,
}

impl GuiAudio {
    fn new() -> Self {
        Self {
            output: None,
            error: None,
            muted: false,
        }
    }

    /// Open the device when no stream is live yet; once open it is kept, so a
    /// stream survives reloads. A failed open is retried on the next call.
    /// A successful open inherits the current mute state.
    fn ensure_open(&mut self, open: impl FnOnce() -> Result<AudioOutput, String>) {
        if self.output.is_some() {
            return;
        }
        match open() {
            Ok(mut output) => {
                output.set_muted(self.muted);
                self.output = Some(output);
                self.error = None;
            }
            Err(error) => self.error = Some(error),
        }
    }

    fn output_mut(&mut self) -> Option<&mut AudioOutput> {
        self.output.as_mut()
    }

    fn is_muted(&self) -> bool {
        self.muted
    }

    /// Mute the live sink too, so queued audio goes silent immediately.
    fn set_muted(&mut self, muted: bool) {
        self.muted = muted;
        if let Some(output) = self.output.as_mut() {
            output.set_muted(muted);
        }
    }

    /// `base` plus the device-open reason, when there is one.
    fn status_text(&self, base: String) -> String {
        match &self.error {
            Some(error) => format!("{base} | {error}"),
            None => base,
        }
    }
}

/// Open the GUI's cpal output, formatting the failure for the status line.
fn open_cpal_audio() -> Result<AudioOutput, String> {
    CpalAudioSink::open()
        .map(|sink| AudioOutput::new(Box::new(sink)))
        .map_err(|error| format!("audio unavailable: {error:#}"))
}

/// A pad's display label: its name, or the UUID when gilrs reports no name.
fn pad_label(name: &str, uuid: PadUuid) -> String {
    if name.is_empty() {
        uuid.to_hex()
    } else {
        name.to_owned()
    }
}

/// This pass's keyboard controller edges and Turbo toggles.
struct KeyInput {
    edges: Vec<PadEdge>,
    turbo: Vec<(PadPort, Button)>,
}

/// Collect this pass's controller edges from egui's key events, translated
/// through the active per-port mapping, plus fresh Turbo trigger presses.
fn key_input(ui: &Ui, input: &InputConfig) -> KeyInput {
    ui.input(|state| {
        let mut edges = Vec::new();
        let mut turbo = Vec::new();
        for event in &state.events {
            let egui::Event::Key {
                key,
                pressed,
                repeat,
                ..
            } = event
            else {
                continue;
            };
            edges.extend(input.keyboard_edges(*key, *pressed, *repeat));
            if *pressed && !*repeat {
                for port in PadPort::ALL {
                    if let Some(button) = input.turbo_keyboard_button(port, *key) {
                        turbo.push((port, button));
                    }
                }
            }
        }
        KeyInput { edges, turbo }
    })
}

/// Which kind of binding a capture is waiting for.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum BindingKind {
    Keyboard,
    Gamepad,
}

/// The cell waiting for the next key or pad button, if a capture is armed.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct Capture {
    target: BindingTarget,
    kind: BindingKind,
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
    /// Per-port keyboard mapping, persisted beside the Recent ROMs list.
    input: InputConfig,
    /// Config > Input... is showing; emulation pauses and input is suppressed.
    input_window_open: bool,
    /// Config > APU Monitor... window state and the GUI-owned mixed ring.
    /// Runtime-only, like the Input window's open flag.
    monitor: ApuMonitor,
    /// Global UI font size, persisted beside the input mapping.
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
    /// The cell waiting for the next key or pad button, if a capture is armed.
    capture: Option<Capture>,
    /// Why the last capture was refused, shown beside its cell.
    capture_notice: Option<(BindingTarget, String)>,
    /// Why the last Pad Pin change was refused, shown under that port.
    pin_notice: Option<(PadPort, String)>,
    /// Release edges produced while the Input window suppressed controller
    /// input. Replayed on close so a pad that moved or disconnected cannot
    /// leave a button stuck on the paused machine.
    pending_pad_releases: Vec<PadEdge>,
    /// Latched Turbo A/B state and the combined A/B resolver.
    turbo: TurboState,
    /// Physical pads on the two controller ports; `None` when gilrs cannot
    /// initialize, which leaves keyboard input working.
    gamepads: Option<Gamepads>,
    /// Why the gamepad subsystem failed to open, shown in the input window so
    /// it is distinct from a working system with no pad connected.
    gamepad_error: Option<String>,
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
        // A saved family is restored now (that is the only way to know whether
        // it is still installed); with no saved family, discovery waits for
        // the picker.
        let family = font.family().map(str::to_owned);
        let mut app = Self {
            load: LoadState::empty(),
            recent: RecentRoms::load(),
            audio: GuiAudio::new(),
            pacer: FramePacer::new(Instant::now()),
            input: InputConfig::load(),
            input_window_open: false,
            monitor: ApuMonitor::new(),
            font,
            font_window: FontWindow::default(),
            system_fonts: None,
            font_filter: String::new(),
            applied_family: family.is_none().then_some(None),
            capture: None,
            capture_notice: None,
            pin_notice: None,
            pending_pad_releases: Vec::new(),
            turbo: TurboState::default(),
            gamepads,
            gamepad_error,
        };
        if let Some(family) = &family {
            app.install_font(&cc.egui_ctx, Some(family));
        }
        app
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
        if self
            .applied_family
            .as_ref()
            .is_some_and(|applied| applied.as_deref() == family)
        {
            return;
        }
        let family = family.map(str::to_owned);
        self.install_font(ctx, family.as_deref());
    }

    /// Install one family into egui. A family that is no longer installed
    /// resolves to no face, which silently installs the built-in font; the
    /// saved name is kept by [`FontConfig`] regardless.
    fn install_font(&mut self, ctx: &egui::Context, family: Option<&str>) {
        let face = family.and_then(|name| self.system_fonts().face(name));
        ctx.set_fonts(font::definitions(face));
        self.applied_family = Some(family.map(str::to_owned));
        // `set_fonts` takes effect on the next pass.
        ctx.request_repaint();
    }

    fn load_rom(&mut self, ctx: &egui::Context, input: LoadInput) {
        let loaded = matches!(&input, LoadInput::Chosen { rom: Ok(_), .. });
        let previous = std::mem::replace(&mut self.load, LoadState::empty());
        self.load = previous.with_load_input(input, || {
            ctx.load_texture(
                "nes_frame",
                ColorImage::filled([FRAME_WIDTH, FRAME_HEIGHT], Color32::BLACK),
                TextureOptions::NEAREST,
            )
        });
        // A failed load never opens or feeds a device; a successful one opens
        // the stream once and keeps it across later reloads and halts.
        if loaded {
            self.audio.ensure_open(open_cpal_audio);
            // A ROM load builds a new machine with a fresh tap.
            self.monitor.clear_history();
            // A load is a fresh start: the machine is replaced, so a Turbo
            // release edge has no one to reach and the whole resolver resets.
            // The pacing gap since the last frame is not replayed either.
            self.turbo = TurboState::default();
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

    fn show_menu(&mut self, ui: &mut Ui) {
        Panel::top("menu_bar").show(ui, |ui| {
            MenuBar::new().ui(ui, |ui| {
                ui.menu_button("File", |ui| {
                    if ui.button("Load").clicked() {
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
                        ui.menu_button("Recent ROMs", |ui| {
                            for path in self.recent.paths() {
                                if ui.button(rom_display_name(path)).clicked() {
                                    chosen = Some(path.clone());
                                    ui.close();
                                }
                            }
                            ui.separator();
                            if ui.button("Clear Recent").clicked() {
                                self.recent.clear();
                                ui.close();
                            }
                        });
                        if let Some(path) = chosen {
                            self.load_path(ui.ctx(), &path);
                        }
                    }

                    if ui.button("Exit").clicked() {
                        ui.ctx().send_viewport_cmd(ViewportCommand::Close);
                    }
                });

                ui.menu_button("Control", |ui| {
                    let mut muted = self.audio.is_muted();
                    if ui.checkbox(&mut muted, "Mute").clicked() {
                        self.audio.set_muted(muted);
                        ui.close();
                    }
                    ui.separator();
                    let enabled = matches!(&self.load, LoadState::Running { .. });
                    if ui
                        .add_enabled(enabled, egui::Button::new("Hard Reset"))
                        .clicked()
                    {
                        reset_machine_and_monitor(
                            &mut self.load,
                            &mut self.monitor,
                            ResetKind::Hard,
                        );
                        ui.close();
                    }
                    if ui
                        .add_enabled(enabled, egui::Button::new("Soft Reset"))
                        .clicked()
                    {
                        reset_machine_and_monitor(
                            &mut self.load,
                            &mut self.monitor,
                            ResetKind::Soft,
                        );
                        ui.close();
                    }
                });

                ui.menu_button("Config", |ui| {
                    if ui.button("Input...").clicked() {
                        self.input_window_open = true;
                        self.capture = None;
                        self.capture_notice = None;
                        ui.close();
                    }
                    if ui.button("Font...").clicked() {
                        self.font_filter.clear();
                        let current = self.font.choice();
                        self.font_window.begin(current);
                        ui.close();
                    }
                    let mut monitor_open = self.monitor.is_open();
                    if ui.checkbox(&mut monitor_open, "APU Monitor...").changed() {
                        self.monitor.set_open(monitor_open);
                        ui.close();
                    }
                });
            });
        });
    }

    fn show_frame(&self, ui: &mut Ui) {
        CentralPanel::default().show(ui, |ui| match &self.load {
            LoadState::Running { texture, .. } => {
                let available = ui.available_size();
                let scale =
                    (available.x / FRAME_WIDTH as f32).min(available.y / FRAME_HEIGHT as f32);
                let size = egui::vec2(FRAME_WIDTH as f32 * scale, FRAME_HEIGHT as f32 * scale);
                ui.add(Image::from_texture(texture).fit_to_exact_size(size));
            }
            LoadState::Empty { .. } => {
                ui.label("No ROM loaded");
            }
        });
    }

    /// Feed one key event to the armed capture. Only called on a pass that
    /// started with the window open, so the key that opened it is not eaten.
    /// A gamepad capture only reacts to `Escape`; other keys belong to the
    /// keyboard cell.
    fn handle_key_capture(&mut self, ui: &Ui) {
        let Some(capture) = self.capture else {
            return;
        };
        let Some(key) = ui.input(|state| captured_key(&state.events)) else {
            return;
        };
        match capture.kind {
            BindingKind::Keyboard => match self.input.capture_key(capture.target, key) {
                CaptureResult::Assigned | CaptureResult::Cancelled => {
                    self.capture = None;
                    self.capture_notice = None;
                }
                CaptureResult::Conflict(owner) => {
                    self.capture_notice = Some((
                        capture.target,
                        format!(
                            "{} is already bound to Controller {} {}.",
                            key.name(),
                            owner.port.number(),
                            owner.label()
                        ),
                    ));
                }
            },
            BindingKind::Gamepad => {
                if key == egui::Key::Escape {
                    self.capture = None;
                    self.capture_notice = None;
                }
            }
        }
    }

    /// Feed the first pad button pressed this pass to the armed gamepad
    /// capture. A conflict is refused per port and names the owning NES
    /// button.
    fn handle_gamepad_capture(&mut self, pad_button: gilrs::Button) {
        let Some(capture) = self.capture else {
            return;
        };
        if capture.kind != BindingKind::Gamepad {
            return;
        }
        match self.input.capture_gamepad(capture.target, pad_button) {
            CaptureResult::Assigned | CaptureResult::Cancelled => {
                self.capture = None;
                self.capture_notice = None;
            }
            CaptureResult::Conflict(owner) => {
                let name = gamepad_button_name(pad_button).unwrap_or("That button");
                self.capture_notice = Some((
                    capture.target,
                    format!(
                        "{name} is already bound to Controller {} {}.",
                        owner.port.number(),
                        owner.label()
                    ),
                ));
            }
        }
    }

    /// The Config > Input... window: one section per controller, one row per
    /// NES button. Each port section names its connected pad and each row has
    /// a keyboard and a gamepad cell.
    fn show_input_window(&mut self, ui: &mut Ui) {
        let mut open = self.input_window_open;
        let mut close_requested = false;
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
        egui::Window::new("Input")
            .open(&mut open)
            .collapsible(false)
            .resizable(false)
            .show(ui.ctx(), |ui| {
                for port in PadPort::ALL {
                    ui.heading(format!("Controller {}", port.number()));
                    let pinned_name = self.input.pin(port).map(|pin| pin.name.clone());
                    match pad_status(
                        pad_names[port.index()].as_deref(),
                        gamepad_error.as_deref(),
                        pinned_name.as_deref(),
                    ) {
                        PadStatus::Unavailable(error) => {
                            ui.colored_label(Color32::RED, format!("Gamepad unavailable: {error}"));
                        }
                        PadStatus::Connected(name) => {
                            ui.label(format!("Gamepad: {name}"));
                        }
                        PadStatus::WaitingFor(name) => {
                            ui.weak(format!("Waiting for {name}"));
                        }
                        PadStatus::Waiting => {
                            ui.weak("No gamepad connected");
                        }
                    }
                    self.pin_selector(ui, port, &connected_pads);
                    for button in BUTTONS {
                        self.binding_row(ui, port, button, false, &pad_names);
                    }
                    ui.add_space(4.0);
                    ui.label("Turbo");
                    for button in TURBO_BUTTONS {
                        self.binding_row(ui, port, button, true, &pad_names);
                    }
                    ui.separator();
                }
                ui.horizontal(|ui| {
                    if ui.button("Reset Defaults").clicked() {
                        self.input.reset_defaults();
                        self.capture = None;
                        self.capture_notice = None;
                        self.pin_notice = None;
                    }
                    if ui.button("Close").clicked() {
                        close_requested = true;
                    }
                });
            });
        if close_requested {
            open = false;
        }
        self.input_window_open = open;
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
        egui::Window::new("Font")
            .open(&mut open)
            .collapsible(false)
            .resizable(false)
            .show(ui.ctx(), |ui| {
                let mut size = self.font_window.draft().size;
                if ui
                    .add(
                        egui::Slider::new(&mut size, font::MIN_BASE_SIZE..=font::MAX_BASE_SIZE)
                            .text("Size"),
                    )
                    .changed()
                {
                    self.font_window.choose_size(size);
                    // The styles are applied at the start of the next pass.
                    ui.ctx().request_repaint();
                }
                ui.separator();
                ui.horizontal(|ui| {
                    ui.label("Family");
                    ui.text_edit_singleline(&mut self.font_filter);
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
                ui.label("Preview");
                ui.heading("Heading");
                ui.label("Body text: The quick brown fox jumps over the lazy dog.");
                ui.small("Small text: 0123456789");
                ui.monospace("Monospace: 0123456789");
                ui.separator();
                ui.horizontal(|ui| {
                    if ui.button("Cancel").clicked() {
                        cancel_requested = true;
                    }
                    if ui.button("Accept").clicked() {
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

    /// The Config > APU Monitor... window: a non-modal, live scope that
    /// keeps emulation running (unlike the Input window). Its open state is
    /// runtime-only; closing it drops the core trace and clears history.
    fn show_apu_monitor(&mut self, ui: &mut Ui) {
        if !self.monitor.is_open() {
            return;
        }
        let mut open = true;
        egui::Window::new("APU Monitor")
            .open(&mut open)
            .collapsible(false)
            .resizable(true)
            .default_size([480.0, 320.0])
            .show(ui.ctx(), |ui| {
                let mut frozen = self.monitor.is_frozen();
                if ui.checkbox(&mut frozen, "Freeze").changed() {
                    self.monitor.set_frozen(frozen);
                }
                self.draw_apu_monitor(ui);
            });
        if !open {
            self.monitor.set_open(false);
        }
    }

    /// Start the core tap while the monitor is open and drop it when closed.
    /// Both directions are idempotent, so this runs every pass: enabling
    /// keeps the rolling history, disabling clears it.
    fn sync_apu_trace(&mut self) {
        let enabled = self.monitor.is_open();
        if let LoadState::Running { machine, .. } = &mut self.load {
            if enabled {
                machine.mcu_mut().enable_apu_trace();
                machine
                    .mcu_mut()
                    .set_apu_trace_frozen(self.monitor.is_frozen());
            } else {
                machine.mcu_mut().disable_apu_trace();
            }
        }
    }

    /// Draw the channel graphs from the machine's active trace. Read-only:
    /// the trace serves two slices, so drawing copies nothing.
    fn draw_apu_monitor(&self, ui: &mut Ui) {
        let trace = match &self.load {
            LoadState::Running { machine, .. } => machine.mcu().apu().trace(),
            LoadState::Empty { .. } => None,
        };
        let Some(trace) = trace else {
            ui.label("No active APU trace (load a ROM to see channel levels)");
            return;
        };
        egui::ScrollArea::vertical()
            .auto_shrink([false, false])
            .show(ui, |ui| {
                for channel in ApuTraceChannel::ALL {
                    let ring = trace.channel(channel);
                    let (oldest, newest) = ring.slices();
                    draw_step_graph(
                        ui,
                        channel_label(channel),
                        channel.max_level(),
                        oldest,
                        newest,
                    );
                }
                // The mixed ring is fed from the same frames as the channel
                // rings, so all six graphs share one time window.
                let mixed = self.monitor.mixed();
                let (oldest, newest) = mixed.slices();
                debug_assert_eq!(oldest.len() + newest.len(), mixed.len());
                draw_line_graph(ui, MIXED_GRAPH_LABEL, oldest, newest);
            });
    }

    /// The Pad Pin dropdown for one controller: Automatic, every connected
    /// pad, and the current pin's label even while that pad is absent.
    fn pin_selector(&mut self, ui: &mut Ui, port: PadPort, connected: &[ConnectedPad]) {
        let current = self.input.pin(port).cloned();
        let selected_text = current.as_ref().map_or_else(
            || "Automatic".to_owned(),
            |pin| pad_label(&pin.name, pin.uuid),
        );
        ui.horizontal(|ui| {
            ui.label("Pad:");
            egui::ComboBox::from_id_salt(("pad_pin", port.index()))
                .selected_text(selected_text)
                .show_ui(ui, |ui| {
                    if ui
                        .selectable_label(current.is_none(), "Automatic")
                        .clicked()
                    {
                        self.change_pin(port, None);
                    }
                    for pad in connected {
                        let selected = current.as_ref().is_some_and(|pin| pin.uuid == pad.uuid);
                        let name = pad_label(&pad.name, pad.uuid);
                        let label = match pad.port {
                            Some(assigned) if assigned != port => {
                                format!("{name} (Controller {})", assigned.number())
                            }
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
        if let Some((notice_port, message)) = &self.pin_notice
            && *notice_port == port
        {
            ui.colored_label(Color32::RED, message);
        }
    }

    /// Apply one pin change, keeping the refusal next to the port it was made
    /// on. The adapter reconciles on the next poll, which reserves or frees
    /// the slot.
    fn change_pin(&mut self, port: PadPort, pin: Option<PadPin>) {
        match self.input.set_pin(port, pin) {
            Ok(()) => self.pin_notice = None,
            Err(owner) => {
                self.pin_notice = Some((
                    port,
                    format!(
                        "That gamepad is already assigned to Controller {}.",
                        owner.number()
                    ),
                ));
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
            if let Some((notice_target, message)) = &self.capture_notice
                && *notice_target == target
            {
                ui.colored_label(Color32::RED, message);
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
        let armed = self.capture == Some(Capture { target, kind });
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
            BindingKind::Keyboard if armed => "Press a key... (Esc cancels)".to_owned(),
            BindingKind::Gamepad if armed && !has_pad => {
                "No gamepad on this controller; connect one (Esc cancels)".to_owned()
            }
            BindingKind::Gamepad if armed => "Press a pad button... (Esc cancels)".to_owned(),
            _ => bound.unwrap_or_else(|| "Unbound".to_owned()),
        };
        if ui.selectable_label(armed, cell).clicked() {
            self.capture = Some(Capture { target, kind });
            self.capture_notice = None;
        }
        if ui.small_button("Clear").clicked() {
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
                self.capture = None;
            }
            self.capture_notice = None;
        }
    }
}

impl App for NesGuiApp {
    fn ui(&mut self, ui: &mut Ui, _frame: &mut eframe::Frame) {
        // Derive every text style from one size before drawing: the menu bar,
        // the Font window and the status bar are separate Uis, so only a
        // global style reaches all of them. The draft previews while the Font
        // window is open; otherwise the accepted size applies.
        font::apply(
            ui.ctx(),
            self.font_window.preview_size(self.font.base_size()),
        );
        self.sync_preview_font(ui.ctx());

        // Capture only feeds from a pass that started with the window open:
        // the click/key that opened it must not also arm or bind a cell.
        let input_was_open = self.input_window_open;
        self.show_menu(ui);

        if input_was_open {
            self.handle_key_capture(ui);
        }

        // Opening the window clears every Turbo latch. Forward the release
        // now: pending releases are replayed through the resolver, which would
        // swallow it (the resolver already recorded the button as up).
        if !input_was_open && self.input_window_open {
            let releases = self.turbo.clear_all();
            self.load.forward_pad_edges(releases);
        }

        // A window that lost focus may never deliver the key/pad releases
        // behind a latch; drop them rather than fire unseen.
        if !ui.ctx().input(|state| state.focused) && self.turbo.any_active() {
            let releases = self.turbo.clear_all();
            self.load.forward_pad_edges(releases);
        }

        // Poll pads once per pass while a machine is loaded or the input
        // window is open (capture needs fresh pad state). Held-state diffing,
        // hotplug and disconnect releases all happen in the adapter; while the
        // window is open its edges are generated but suppressed with all other
        // emulator input.
        let capturing_pad = self
            .capture
            .is_some_and(|capture| capture.kind == BindingKind::Gamepad);
        let mut pad_edges = Vec::new();
        let mut turbo_edges = Vec::new();
        if (self.input_window_open || matches!(self.load, LoadState::Running { .. }))
            && let Some(gamepads) = &mut self.gamepads
        {
            let poll = gamepads.poll(&self.input, capturing_pad);
            pad_edges = poll.edges;
            turbo_edges = poll.turbo;
            if capturing_pad
                && let Some(target) = self.capture.map(|capture| capture.target)
                && let Some(button) = captured_pad_button(target, poll.presses)
            {
                self.handle_gamepad_capture(button);
            }
        }

        if self.input_window_open {
            self.show_input_window(ui);
        }
        self.show_font_window(ui);
        self.show_apu_monitor(ui);
        // Enable the tap only while the monitor is open; enabling is
        // idempotent, closing drops the trace and its history.
        self.sync_apu_trace();

        let input_open = self.input_window_open;
        if input_open {
            // Suppressed input still changes pad held state. Keep the release
            // edges so closing the window cannot strand a pressed button.
            self.pending_pad_releases.extend(
                pad_edges
                    .into_iter()
                    .filter(|edge| matches!(edge, PadEdge::Release(..))),
            );
            for edge in turbo_edges {
                if let TurboEdge::Cancel(port) = edge {
                    let releases = self.turbo.clear_port(port);
                    self.load.forward_pad_edges(releases);
                }
            }
            // Continuous repaint keeps a gamepad/key capture responsive.
            ui.ctx().request_repaint();
        } else {
            if input_was_open {
                // Closing resumes: re-arm pacing so the paused span is not
                // replayed as a catch-up burst, and drop the capture state.
                self.pacer = FramePacer::new(Instant::now());
                self.capture = None;
                self.capture_notice = None;
                self.pin_notice = None;
                if let Some(gamepads) = &mut self.gamepads {
                    gamepads.forget_held();
                }
                let releases = self.turbo.clear_all();
                self.load.forward_pad_edges(releases);
            }

            let key_input = key_input(ui, &self.input);
            let mut immediate = Vec::new();
            let pending = std::mem::take(&mut self.pending_pad_releases);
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
                self.load
                    .step_frame(self.audio.output_mut(), &mut self.monitor);
            }
            if self.load.is_halted() {
                let releases = self.turbo.clear_all();
                self.load.forward_pad_edges(releases);
            }
        }

        // The status bar is drawn after stepping: a `Stop`/`Halt` result sets
        // its status during the step, and the halted pass requests no further
        // repaint, so drawing it earlier would leave the old text on screen.
        Panel::bottom("status_bar").show(ui, |ui| {
            let mut status = self.audio.status_text(self.load.status_text());
            if let Some(suffix) = self.turbo.status_suffix() {
                status.push_str(&suffix);
            }
            ui.label(status);
        });

        self.show_frame(ui);

        if self.load.wants_repaint() && !self.input_window_open {
            ui.ctx()
                .request_repaint_after(self.pacer.time_until_next(Instant::now()));
        }
    }
}

/// Static graph label per channel: name plus raw range. A match (not a
/// `format!`) keeps per-frame drawing allocation-free, and the compiler
/// flags it when the channel set grows.
fn channel_label(channel: ApuTraceChannel) -> &'static str {
    match channel {
        ApuTraceChannel::Pulse1 => "Pulse 1  0-15",
        ApuTraceChannel::Pulse2 => "Pulse 2  0-15",
        ApuTraceChannel::Triangle => "Triangle  0-15",
        ApuTraceChannel::Noise => "Noise  0-15",
        ApuTraceChannel::Dmc => "DMC  0-127",
    }
}

/// Paint one sample-and-hold step graph over the shared rolling window.
/// Vertical scale is per graph (`max_level`), horizontal is the full ring.
fn draw_step_graph(ui: &mut Ui, label: &str, max_level: u8, oldest: &[u8], newest: &[u8]) {
    ui.label(label);
    let (rect, _response) = ui.allocate_exact_size(
        egui::vec2(ui.available_width(), MONITOR_GRAPH_HEIGHT),
        egui::Sense::hover(),
    );
    let painter = ui.painter_at(rect);
    painter.rect_filled(rect, 0.0, Color32::from_gray(16));

    // One min/max pair per pixel column bounds the work by the graph width,
    // not by the 4096-sample history.
    let decimated = decimate(oldest, newest, rect.width().max(1.0) as usize);
    let columns = decimated.len();
    if columns == 0 {
        return;
    }
    let max = max_level.max(1) as f32;
    let stroke = egui::Stroke::new(1.0, Color32::LIGHT_GREEN);
    let x_at =
        |column: usize| rect.left() + rect.width() * ((column as f32 + 0.5) / columns as f32);
    let y_at = |level: u8| rect.bottom() - rect.height() * (level as f32 / max);

    let mut previous: Option<(f32, u8, u8)> = None;
    for (column, pair) in decimated.enumerate() {
        let x = x_at(column);
        // The column's full range keeps an isolated one-sample spike visible.
        painter.line_segment(
            [egui::pos2(x, y_at(pair.min)), egui::pos2(x, y_at(pair.max))],
            stroke,
        );
        if let Some((previous_x, previous_min, previous_max)) = previous {
            // Sample-and-hold: carry both envelope edges into the new column.
            for level in [previous_min, previous_max] {
                painter.line_segment(
                    [
                        egui::pos2(previous_x, y_at(level)),
                        egui::pos2(x, y_at(level)),
                    ],
                    stroke,
                );
            }
        }
        previous = Some((x, pair.min, pair.max));
    }
}

/// Paint one normalized mixed-output graph as a polyline over the shared
/// rolling window. The vertical axis is fixed to -1.0..=1.0, the mixer's
/// clamped range, with a faint zero line.
fn draw_line_graph(ui: &mut Ui, label: &str, oldest: &[f32], newest: &[f32]) {
    ui.label(label);
    let (rect, _response) = ui.allocate_exact_size(
        egui::vec2(ui.available_width(), MONITOR_GRAPH_HEIGHT),
        egui::Sense::hover(),
    );
    let painter = ui.painter_at(rect);
    painter.rect_filled(rect, 0.0, Color32::from_gray(16));
    painter.line_segment(
        [
            egui::pos2(rect.left(), rect.center().y),
            egui::pos2(rect.right(), rect.center().y),
        ],
        egui::Stroke::new(1.0, Color32::from_gray(48)),
    );

    // The same width-bounded decimation as the channel graphs.
    let decimated = decimate(oldest, newest, rect.width().max(1.0) as usize);
    let columns = decimated.len();
    if columns == 0 {
        return;
    }
    let stroke = egui::Stroke::new(1.0, Color32::LIGHT_BLUE);
    let x_at =
        |column: usize| rect.left() + rect.width() * ((column as f32 + 0.5) / columns as f32);
    // The mixer clamps to +/-1.0; clamp again so a future change cannot draw
    // outside the graph.
    let y_at = |sample: f32| rect.center().y - sample.clamp(-1.0, 1.0) * rect.height() * 0.5;

    let mut previous: Option<(f32, f32, f32)> = None;
    for (column, pair) in decimated.enumerate() {
        let x = x_at(column);
        painter.line_segment(
            [egui::pos2(x, y_at(pair.min)), egui::pos2(x, y_at(pair.max))],
            stroke,
        );
        if let Some((previous_x, previous_min, previous_max)) = previous {
            for sample in [previous_min, previous_max] {
                painter.line_segment(
                    [
                        egui::pos2(previous_x, y_at(sample)),
                        egui::pos2(x, y_at(sample)),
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
    use eframe::egui::{Color32, ColorImage, Context, Key, TextureHandle, TextureOptions};
    use nes_audio::{AudioOutput, LiveAudio};
    use nes_core::{SystemClock, ines::INesFile, mcu::Mcu, nes::controller::Button};
    use std::{
        cell::{Cell, RefCell},
        rc::Rc,
    };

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
        muted: Rc<Cell<bool>>,
    }

    impl LiveAudio for RecordingSink {
        fn push(&mut self, chunk: &[f32]) {
            self.chunks.borrow_mut().push(chunk.to_vec());
        }

        fn set_muted(&mut self, muted: bool) {
            self.muted.set(muted);
        }
    }

    fn audio_output() -> (AudioOutput, RecordingSink) {
        let sink = RecordingSink::default();
        (AudioOutput::new(Box::new(sink.clone())), sink)
    }

    fn running_state() -> LoadState {
        LoadState::empty().with_load_input(chosen("game.nes", Ok(test_ines())), test_texture)
    }

    #[test]
    fn a_running_frame_forwards_its_samples() {
        let mut state = running_state();
        let (mut audio, sink) = audio_output();

        state.step_frame(Some(&mut audio), &mut ApuMonitor::new());

        assert!(
            !sink.chunks.borrow().is_empty(),
            "the frame's flushed tail reaches the sink"
        );
    }

    #[test]
    fn every_channel_graph_label_names_its_channel_and_raw_range() {
        for channel in ApuTraceChannel::ALL {
            let label = channel_label(channel);
            assert!(
                label.starts_with(channel.name()),
                "{channel:?} label names the channel: {label}"
            );
            assert!(
                label.contains(&format!("0-{}", channel.max_level())),
                "{channel:?} label names its raw range: {label}"
            );
        }
    }

    #[test]
    fn monitor_records_mixed_samples_without_an_audio_device() {
        let mut state = running_state();
        let mut monitor = ApuMonitor::new();
        monitor.set_open(true);

        state.step_frame(None, &mut monitor);

        assert!(
            monitor.mixed().len() > 0,
            "the monitor does not depend on cpal opening"
        );
    }

    #[test]
    fn closed_monitor_records_no_mixed_samples() {
        let mut state = running_state();
        let mut monitor = ApuMonitor::new();

        state.step_frame(None, &mut monitor);

        assert_eq!(monitor.mixed().len(), 0);
    }

    fn enable_trace(state: &mut LoadState) {
        if let LoadState::Running { machine, .. } = state {
            machine.mcu_mut().enable_apu_trace();
        }
    }

    fn disable_trace(state: &mut LoadState) {
        if let LoadState::Running { machine, .. } = state {
            machine.mcu_mut().disable_apu_trace();
        }
    }

    fn set_trace_frozen(state: &mut LoadState, frozen: bool) {
        if let LoadState::Running { machine, .. } = state {
            machine.mcu_mut().set_apu_trace_frozen(frozen);
        }
    }

    /// Samples in one channel ring of the active trace, or zero when the tap
    /// is off.
    fn traced_samples(state: &LoadState) -> usize {
        let LoadState::Running { machine, .. } = state else {
            return 0;
        };
        machine
            .mcu()
            .apu()
            .trace()
            .map_or(0, |trace| trace.channel(ApuTraceChannel::Pulse1).len())
    }

    #[test]
    fn channel_and_mixed_rings_receive_the_same_frames() {
        let mut state = running_state();
        let mut monitor = ApuMonitor::new();
        monitor.set_open(true);
        enable_trace(&mut state);

        for _ in 0..3 {
            state.step_frame(None, &mut monitor);
        }

        let LoadState::Running { machine, .. } = &state else {
            panic!("expected a running machine");
        };
        let trace = machine.mcu().apu().trace().expect("tap is enabled");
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
        enable_trace(&mut state);
        state.step_frame(None, &mut monitor);
        assert!(monitor.mixed().len() > 0);
        assert!(traced_samples(&state) > 0);

        monitor.set_open(false);
        disable_trace(&mut state);
        assert_eq!(monitor.mixed().len(), 0, "disabling clears the mixed ring");
        assert_eq!(
            traced_samples(&state),
            0,
            "disabling drops the channel rings"
        );

        monitor.set_open(true);
        enable_trace(&mut state);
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
        enable_trace(&mut state);
        state.step_frame(None, &mut monitor);
        let channel_samples = traced_samples(&state);
        let mixed_samples = monitor.mixed().len();
        assert!(channel_samples > 0 && mixed_samples > 0);

        monitor.set_frozen(true);
        set_trace_frozen(&mut state, true);
        for _ in 0..2 {
            state.step_frame(None, &mut monitor);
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
        set_trace_frozen(&mut state, false);
        state.step_frame(None, &mut monitor);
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
        enable_trace(&mut state);
        state.step_frame(None, &mut monitor);
        assert!(traced_samples(&state) > 0 && monitor.mixed().len() > 0);

        reset_machine_and_monitor(&mut state, &mut monitor, ResetKind::Soft);
        state.step_frame(None, &mut monitor);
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

        muted_state.step_frame(Some(&mut muted_audio), &mut muted_monitor);
        plain_state.step_frame(Some(&mut plain_audio), &mut plain_monitor);

        assert_eq!(
            muted_monitor.mixed().slices(),
            plain_monitor.mixed().slices(),
            "the mixed ring taps before the sink, so mute cannot change it"
        );
    }

    #[test]
    fn nothing_loaded_forwards_no_samples() {
        let mut state = LoadState::empty();
        let (mut audio, sink) = audio_output();

        state.step_frame(Some(&mut audio), &mut ApuMonitor::new());

        assert!(sink.chunks.borrow().is_empty());
    }

    #[test]
    fn a_halted_machine_forwards_no_samples() {
        let mut state = running_state();
        state.record_frame_result(ExecuteResult::Halt);
        let (mut audio, sink) = audio_output();

        state.step_frame(Some(&mut audio), &mut ApuMonitor::new());

        assert!(sink.chunks.borrow().is_empty());
    }

    #[test]
    fn audio_opens_once_and_survives_reloads() {
        let mut audio = GuiAudio::new();
        let opens = Rc::new(RefCell::new(0));

        for _ in 0..2 {
            let opens = opens.clone();
            audio.ensure_open(move || {
                *opens.borrow_mut() += 1;
                let (output, _sink) = audio_output();
                Ok(output)
            });
        }

        assert_eq!(*opens.borrow(), 1, "the stream opens only once");
        assert!(audio.output_mut().is_some());
    }

    #[test]
    fn mute_reaches_the_open_sink_and_survives_reopening() {
        let mut audio = GuiAudio::new();
        audio.set_muted(true);

        let (output, sink) = audio_output();
        audio.ensure_open(|| Ok(output));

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
        audio.ensure_open(move || {
            *first.borrow_mut() += 1;
            Err("no default cpal output device".to_owned())
        });
        assert!(audio.output_mut().is_none());
        assert_eq!(
            audio.status_text("Loaded: game.nes".to_owned()),
            "Loaded: game.nes | no default cpal output device"
        );

        let second = opens.clone();
        audio.ensure_open(move || {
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
        let state =
            LoadState::empty().with_load_input(chosen("game.nes", Ok(test_ines())), test_texture);

        match &state {
            LoadState::Running { file_name, .. } => assert_eq!(file_name, "game.nes"),
            LoadState::Empty { .. } => panic!("expected a running machine"),
        }
        assert_eq!(state.status_text(), "Loaded: game.nes");
    }

    #[test]
    fn success_while_running_replaces_the_machine() {
        // Advance the running machine so replacement is observable.
        let mut state =
            LoadState::empty().with_load_input(chosen("first.nes", Ok(test_ines())), test_texture);
        if let LoadState::Running { machine, .. } = &mut state {
            let _ = machine.tick();
        }

        let state = state.with_load_input(chosen("second.nes", Ok(test_ines())), test_texture);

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
        let mut state =
            LoadState::empty().with_load_input(chosen("first.nes", Ok(test_ines())), test_texture);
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
            test_texture,
        );

        assert!(matches!(state, LoadState::Empty { .. }));
        assert_eq!(state.status_text(), "Failed to load: invalid iNES header");
    }

    #[test]
    fn cancel_changes_nothing() {
        let empty = LoadState::empty();
        let cancelled = empty.with_load_input(LoadInput::Cancelled, test_texture);
        assert_eq!(cancelled.status_text(), "No ROM loaded");

        let mut running =
            LoadState::empty().with_load_input(chosen("game.nes", Ok(test_ines())), test_texture);
        if let LoadState::Running { machine, .. } = &mut running {
            let _ = machine.tick();
        }
        let clock = match &running {
            LoadState::Running { machine, .. } => machine.clock_cycles(),
            LoadState::Empty { .. } => panic!("expected a running machine"),
        };
        let cancelled = running.with_load_input(LoadInput::Cancelled, test_texture);
        assert_eq!(cancelled.status_text(), "Loaded: game.nes");
        match cancelled {
            LoadState::Running { machine, .. } => assert_eq!(machine.clock_cycles(), clock),
            LoadState::Empty { .. } => panic!("expected the machine to survive a cancel"),
        }
    }

    #[test]
    fn hard_reset_clears_the_halt_and_restarts_the_clock() {
        let mut state =
            LoadState::empty().with_load_input(chosen("game.nes", Ok(test_ines())), test_texture);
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
        let mut state =
            LoadState::empty().with_load_input(chosen("game.nes", Ok(test_ines())), test_texture);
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
        let mut state =
            LoadState::empty().with_load_input(chosen("game.nes", Ok(test_ines())), test_texture);

        state.record_frame_result(ExecuteResult::Halt);

        assert!(state.is_halted());
        assert!(!state.wants_repaint(), "a halted machine must not repaint");
        assert_eq!(state.status_text(), "Halted: invalid instruction");
    }

    #[test]
    fn stop_freezes_with_its_code() {
        let mut state =
            LoadState::empty().with_load_input(chosen("game.nes", Ok(test_ines())), test_texture);

        state.record_frame_result(ExecuteResult::Stop(7));

        assert!(state.is_halted());
        assert!(!state.wants_repaint());
        assert_eq!(state.status_text(), "Stopped with code 7");
    }

    #[test]
    fn should_reset_keeps_running() {
        let mut state =
            LoadState::empty().with_load_input(chosen("game.nes", Ok(test_ines())), test_texture);

        state.record_frame_result(ExecuteResult::ShouldReset);

        assert!(!state.is_halted());
        assert!(state.wants_repaint());
        assert_eq!(state.status_text(), "Loaded: game.nes");
    }

    #[test]
    fn continue_keeps_running() {
        let mut state =
            LoadState::empty().with_load_input(chosen("game.nes", Ok(test_ines())), test_texture);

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
            test_texture,
        );
        assert!(!failed.wants_repaint());
    }

    #[test]
    fn loading_a_new_rom_clears_the_halt() {
        let mut state =
            LoadState::empty().with_load_input(chosen("first.nes", Ok(test_ines())), test_texture);
        state.record_frame_result(ExecuteResult::Halt);
        assert!(state.is_halted());

        let state = state.with_load_input(chosen("second.nes", Ok(test_ines())), test_texture);

        assert!(!state.is_halted());
        assert!(state.wants_repaint());
        assert_eq!(state.status_text(), "Loaded: second.nes");
    }

    #[test]
    fn a_failed_load_keeps_a_halted_machine_halted() {
        let mut state =
            LoadState::empty().with_load_input(chosen("game.nes", Ok(test_ines())), test_texture);
        state.record_frame_result(ExecuteResult::Halt);

        let state = state.with_load_input(
            chosen("broken.nes", Err("invalid iNES header".to_owned())),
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
        // The audio device consumes Apu::SAMPLE_RATE samples per second, so the
        // pacer must produce one NES frame per FRAME_DURATION regardless of how
        // often egui repaints.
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
}
