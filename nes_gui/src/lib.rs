//! eframe front end for the NES emulator.
//!
//! The crate is the GUI shell around [`nes_core`]: it owns the window, the
//! File menu, ROM loading, keyboard translation and frame presentation. All
//! emulation policy stays in `nes_core`; this crate only drives it.

use std::path::Path;
use std::time::Duration;

use eframe::App;
use eframe::egui::{
    self, CentralPanel, Color32, ColorImage, Image, Key, MenuBar, Panel, TextureHandle,
    TextureOptions, Ui, ViewportCommand,
};
use nes_core::{
    EmptyPlugin, ExecuteResult,
    ines::INesFile,
    nes::{NesMcu, controller::Button},
    nes_machine::NesMachine,
};

/// Width of the NES visible frame in pixels.
pub const FRAME_WIDTH: usize = 256;
/// Height of the NES visible frame in pixels.
pub const FRAME_HEIGHT: usize = 240;
/// Delay between emulated frames while the machine runs (~60 Hz).
pub const FRAME_REPAINT_DELAY: Duration = Duration::from_millis(16);

/// The machine type this front end drives: `nes_core` with no plugin.
pub type NesGuiMachine = NesMachine<EmptyPlugin<NesMcu>>;

/// egui key to NES controller button (port A), adopting `nescli`'s table.
pub fn button_for_key(key: Key) -> Option<Button> {
    match key {
        Key::Z | Key::M => Some(Button::A),
        Key::X | Key::W => Some(Button::B),
        Key::Space => Some(Button::Select),
        Key::Enter => Some(Button::Start),
        Key::ArrowUp | Key::E => Some(Button::Up),
        Key::ArrowDown | Key::J => Some(Button::Down),
        Key::ArrowLeft | Key::Q => Some(Button::Left),
        Key::ArrowRight | Key::K => Some(Button::Right),
        _ => None,
    }
}

/// One controller edge produced by a key event.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum PadEdge {
    Press(Button),
    Release(Button),
}

/// Translate one egui key event into a controller edge.
///
/// Presses act only on the first event (OS key repeats are ignored);
/// releases always release. Non-pad keys produce nothing.
pub fn pad_edge(key: Key, pressed: bool, repeat: bool) -> Option<PadEdge> {
    let button = button_for_key(key)?;
    match (pressed, repeat) {
        (true, false) => Some(PadEdge::Press(button)),
        (true, true) => None,
        (false, _) => Some(PadEdge::Release(button)),
    }
}

/// Read and parse a `.nes` ROM.
///
/// This duplicates `nescli`'s binary-internal wrapper (it is not
/// importable). IO errors keep the OS error display; every parse failure
/// reads `invalid iNES header`.
pub fn load_ines_file(path: &Path) -> Result<INesFile, String> {
    let bytes = std::fs::read(path).map_err(|err| err.to_string())?;
    INesFile::new(bytes).map_err(|err| err.to_string())
}

/// What the file dialog produced this pass.
pub enum LoadInput {
    /// The dialog was cancelled (or failed to open): change nothing.
    Cancelled,
    /// A file was picked; `file_name` is the display name component.
    Chosen {
        file_name: String,
        rom: Result<INesFile, String>,
    },
}

/// The GUI's load slot: nothing loaded, or a running machine with its frame
/// texture. `status` overrides the derived status line (load errors, halt).
pub enum LoadState {
    Empty {
        status: Option<String>,
    },
    Running {
        machine: Box<NesGuiMachine>,
        texture: TextureHandle,
        file_name: String,
        status: Option<String>,
        /// A `Stop`/`Halt` status froze the machine: keep the last frame,
        /// stop stepping and stop requesting repaints until another ROM is
        /// loaded.
        halted: bool,
    },
}

impl LoadState {
    /// Nothing loaded, no error.
    pub fn empty() -> Self {
        Self::Empty { status: None }
    }

    /// The status line to display.
    pub fn status_text(&self) -> String {
        match self {
            Self::Empty { status: None } => "No ROM loaded".to_owned(),
            Self::Empty {
                status: Some(status),
            }
            | Self::Running {
                status: Some(status),
                ..
            } => status.clone(),
            Self::Running {
                status: None,
                file_name,
                ..
            } => format!("Loaded: {file_name}"),
        }
    }

    /// Replace the override status (error, halt, stop).
    pub fn set_status(&mut self, status: Option<String>) {
        match self {
            Self::Empty { status: slot } | Self::Running { status: slot, .. } => *slot = status,
        }
    }

    /// Whether a `Stop`/`Halt` result froze the machine.
    pub fn is_halted(&self) -> bool {
        matches!(self, Self::Running { halted: true, .. })
    }

    /// Whether the frame loop should ask for another repaint: only while a
    /// machine is loaded and not halted. Pacing is re-armed every frame, so
    /// an overrunning frame simply runs late (no catch-up steps).
    pub fn wants_repaint(&self) -> bool {
        matches!(self, Self::Running { halted: false, .. })
    }

    /// Match one frame's [`ExecuteResult`], mirroring `nescli`'s
    /// present-then-match handling: `ShouldReset` soft-resets and keeps
    /// running; `Stop`/`Halt` freeze the machine and set the status line.
    pub fn apply_frame_result(&mut self, result: ExecuteResult) {
        match result {
            ExecuteResult::Continue => {}
            ExecuteResult::ShouldReset => {
                if let Self::Running { machine, .. } = self {
                    machine.soft_reset();
                }
            }
            ExecuteResult::Stop(code) => {
                if let Self::Running { halted, .. } = self {
                    *halted = true;
                }
                self.set_status(Some(format!("Stopped with code {code}")));
            }
            ExecuteResult::Halt => {
                if let Self::Running { halted, .. } = self {
                    *halted = true;
                }
                self.set_status(Some("Halted: invalid instruction".to_owned()));
            }
        }
    }

    /// Apply one dialog outcome: the pure, unit-tested seam.
    ///
    /// `make_texture` is only called when a first successful load needs the
    /// frame texture (the app supplies the egui context; tests supply a
    /// scratch texture). A cancel is a no-op; a failure keeps any running
    /// machine and only replaces the status.
    pub fn apply(self, input: LoadInput, make_texture: impl FnOnce() -> TextureHandle) -> Self {
        match input {
            LoadInput::Cancelled => self,
            LoadInput::Chosen { file_name, rom } => match rom {
                Ok(ines) => {
                    let machine = Box::new(NesGuiMachine::new(&ines, EmptyPlugin::new()));
                    match self {
                        Self::Empty { .. } => Self::Running {
                            machine,
                            texture: make_texture(),
                            file_name,
                            status: None,
                            halted: false,
                        },
                        Self::Running { texture, .. } => Self::Running {
                            machine,
                            texture,
                            file_name,
                            status: None,
                            halted: false,
                        },
                    }
                }
                Err(error) => {
                    let status = Some(format!("Failed to load: {error}"));
                    match self {
                        Self::Empty { .. } => Self::Empty { status },
                        Self::Running {
                            machine,
                            texture,
                            file_name,
                            halted,
                            ..
                        } => Self::Running {
                            machine,
                            texture,
                            file_name,
                            status,
                            halted,
                        },
                    }
                }
            },
        }
    }
}

/// The eframe application: menu, load slot, presentation, silent audio drain.
pub struct NesGuiApp {
    load: LoadState,
}

impl NesGuiApp {
    /// Build the app. No texture is created until the first ROM loads.
    pub fn new(_cc: &eframe::CreationContext<'_>) -> Self {
        Self {
            load: LoadState::empty(),
        }
    }

    fn apply_load(&mut self, ctx: &egui::Context, input: LoadInput) {
        let previous = std::mem::replace(&mut self.load, LoadState::empty());
        self.load = previous.apply(input, || {
            ctx.load_texture(
                "nes_frame",
                ColorImage::filled([FRAME_WIDTH, FRAME_HEIGHT], Color32::BLACK),
                TextureOptions::NEAREST,
            )
        });
    }

    /// Apply this pass's keyboard edges before the machine steps.
    fn apply_keyboard(&mut self, ui: &Ui) {
        let edges: Vec<PadEdge> = ui.input(|input| {
            input
                .events
                .iter()
                .filter_map(|event| match event {
                    egui::Event::Key {
                        key,
                        pressed,
                        repeat,
                        ..
                    } => pad_edge(*key, *pressed, *repeat),
                    _ => None,
                })
                .collect()
        });

        if let LoadState::Running { machine, .. } = &mut self.load {
            for edge in edges {
                match edge {
                    PadEdge::Press(button) => machine.press_controller_a(button),
                    PadEdge::Release(button) => machine.release_controller_a(button),
                }
            }
        }
    }

    /// Step one frame, present it, drain the audio, and react to the status.
    fn step_frame(&mut self) {
        if self.load.is_halted() {
            return;
        }

        let status = match &mut self.load {
            LoadState::Running {
                machine, texture, ..
            } => {
                let (status, image) = {
                    let output = machine.process_frame();
                    let status = output.status;
                    let image = ColorImage::from_rgba_unmultiplied(
                        [FRAME_WIDTH, FRAME_HEIGHT],
                        output.frame,
                    );
                    // v1 is silent: the samples are drained by dropping the
                    // frame output at the end of this block.
                    (status, image)
                };
                texture.set(image, TextureOptions::NEAREST);
                Some(status)
            }
            LoadState::Empty { .. } => None,
        };

        if let Some(status) = status {
            self.load.apply_frame_result(status);
        }
    }

    fn show_menu(&mut self, ui: &mut Ui) {
        Panel::top("menu_bar").show(ui, |ui| {
            MenuBar::new().ui(ui, |ui| {
                ui.menu_button("File", |ui| {
                    if ui.button("Load").clicked() {
                        if let Some(path) = rfd::FileDialog::new()
                            .add_filter("NES ROM", &["nes"])
                            .pick_file()
                        {
                            let file_name = path
                                .file_name()
                                .map(|name| name.to_string_lossy().into_owned())
                                .unwrap_or_else(|| path.display().to_string());
                            let input = LoadInput::Chosen {
                                file_name,
                                rom: load_ines_file(&path),
                            };
                            self.apply_load(ui.ctx(), input);
                        }
                        ui.close();
                    }
                    if ui.button("Exit").clicked() {
                        ui.ctx().send_viewport_cmd(ViewportCommand::Close);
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
}

impl App for NesGuiApp {
    fn ui(&mut self, ui: &mut Ui, _frame: &mut eframe::Frame) {
        self.show_menu(ui);

        self.apply_keyboard(ui);
        self.step_frame();

        // The status bar is drawn after stepping: a `Stop`/`Halt` result sets
        // its status during the step, and the halted pass requests no further
        // repaint, so drawing it earlier would leave the old text on screen.
        Panel::bottom("status_bar").show(ui, |ui| {
            ui.label(self.load.status_text());
        });

        self.show_frame(ui);

        if self.load.wants_repaint() {
            ui.ctx().request_repaint_after(FRAME_REPAINT_DELAY);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use eframe::egui::{Color32, ColorImage, Context, Key, TextureHandle, TextureOptions};
    use nes_core::{ines::INesFile, nes::controller::Button};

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

    #[test]
    fn every_key_and_alias_maps_to_its_button() {
        let table = [
            (Key::Z, Button::A),
            (Key::M, Button::A),
            (Key::X, Button::B),
            (Key::W, Button::B),
            (Key::Space, Button::Select),
            (Key::Enter, Button::Start),
            (Key::ArrowUp, Button::Up),
            (Key::E, Button::Up),
            (Key::ArrowDown, Button::Down),
            (Key::J, Button::Down),
            (Key::ArrowLeft, Button::Left),
            (Key::Q, Button::Left),
            (Key::ArrowRight, Button::Right),
            (Key::K, Button::Right),
        ];
        for (key, button) in table {
            assert_eq!(button_for_key(key), Some(button), "key {key:?}");
        }
        assert_eq!(button_for_key(Key::F2), None);
        assert_eq!(button_for_key(Key::Escape), None);
    }

    #[test]
    fn repeats_do_not_press_but_release_always_releases() {
        assert_eq!(
            pad_edge(Key::Z, true, false),
            Some(PadEdge::Press(Button::A))
        );
        assert_eq!(pad_edge(Key::Z, true, true), None);
        assert_eq!(
            pad_edge(Key::Z, false, false),
            Some(PadEdge::Release(Button::A))
        );
        assert_eq!(pad_edge(Key::F2, true, false), None);
    }

    #[test]
    fn success_from_empty_runs_with_loaded_status() {
        let state = LoadState::empty().apply(chosen("game.nes", Ok(test_ines())), test_texture);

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
            LoadState::empty().apply(chosen("first.nes", Ok(test_ines())), test_texture);
        if let LoadState::Running { machine, .. } = &mut state {
            let _ = machine.tick();
        }

        let state = state.apply(chosen("second.nes", Ok(test_ines())), test_texture);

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
            LoadState::empty().apply(chosen("first.nes", Ok(test_ines())), test_texture);
        if let LoadState::Running { machine, .. } = &mut state {
            let _ = machine.tick();
        }

        let clock = match &state {
            LoadState::Running { machine, .. } => machine.clock_cycles(),
            LoadState::Empty { .. } => panic!("expected a running machine"),
        };
        assert!(clock > 0);

        let state = state.apply(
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
        let state = LoadState::empty().apply(
            chosen("broken.nes", Err("invalid iNES header".to_owned())),
            test_texture,
        );

        assert!(matches!(state, LoadState::Empty { .. }));
        assert_eq!(state.status_text(), "Failed to load: invalid iNES header");
    }

    #[test]
    fn cancel_changes_nothing() {
        let empty = LoadState::empty();
        let cancelled = empty.apply(LoadInput::Cancelled, test_texture);
        assert_eq!(cancelled.status_text(), "No ROM loaded");

        let mut running =
            LoadState::empty().apply(chosen("game.nes", Ok(test_ines())), test_texture);
        if let LoadState::Running { machine, .. } = &mut running {
            let _ = machine.tick();
        }
        let clock = match &running {
            LoadState::Running { machine, .. } => machine.clock_cycles(),
            LoadState::Empty { .. } => panic!("expected a running machine"),
        };
        let cancelled = running.apply(LoadInput::Cancelled, test_texture);
        assert_eq!(cancelled.status_text(), "Loaded: game.nes");
        match cancelled {
            LoadState::Running { machine, .. } => assert_eq!(machine.clock_cycles(), clock),
            LoadState::Empty { .. } => panic!("expected the machine to survive a cancel"),
        }
    }

    #[test]
    fn halt_freezes_on_the_last_frame_with_the_halt_status() {
        let mut state = LoadState::empty().apply(chosen("game.nes", Ok(test_ines())), test_texture);

        state.apply_frame_result(ExecuteResult::Halt);

        assert!(state.is_halted());
        assert!(!state.wants_repaint(), "a halted machine must not repaint");
        assert_eq!(state.status_text(), "Halted: invalid instruction");
    }

    #[test]
    fn stop_freezes_with_its_code() {
        let mut state = LoadState::empty().apply(chosen("game.nes", Ok(test_ines())), test_texture);

        state.apply_frame_result(ExecuteResult::Stop(7));

        assert!(state.is_halted());
        assert!(!state.wants_repaint());
        assert_eq!(state.status_text(), "Stopped with code 7");
    }

    #[test]
    fn should_reset_keeps_running() {
        let mut state = LoadState::empty().apply(chosen("game.nes", Ok(test_ines())), test_texture);

        state.apply_frame_result(ExecuteResult::ShouldReset);

        assert!(!state.is_halted());
        assert!(state.wants_repaint());
        assert_eq!(state.status_text(), "Loaded: game.nes");
    }

    #[test]
    fn continue_keeps_running() {
        let mut state = LoadState::empty().apply(chosen("game.nes", Ok(test_ines())), test_texture);

        state.apply_frame_result(ExecuteResult::Continue);

        assert!(!state.is_halted());
        assert!(state.wants_repaint());
        assert_eq!(state.status_text(), "Loaded: game.nes");
    }

    #[test]
    fn nothing_loaded_never_requests_repaints() {
        assert!(!LoadState::empty().wants_repaint());
        let failed = LoadState::empty().apply(
            chosen("broken.nes", Err("invalid iNES header".to_owned())),
            test_texture,
        );
        assert!(!failed.wants_repaint());
    }

    #[test]
    fn loading_a_new_rom_clears_the_halt() {
        let mut state =
            LoadState::empty().apply(chosen("first.nes", Ok(test_ines())), test_texture);
        state.apply_frame_result(ExecuteResult::Halt);
        assert!(state.is_halted());

        let state = state.apply(chosen("second.nes", Ok(test_ines())), test_texture);

        assert!(!state.is_halted());
        assert!(state.wants_repaint());
        assert_eq!(state.status_text(), "Loaded: second.nes");
    }

    #[test]
    fn a_failed_load_keeps_a_halted_machine_halted() {
        let mut state = LoadState::empty().apply(chosen("game.nes", Ok(test_ines())), test_texture);
        state.apply_frame_result(ExecuteResult::Halt);

        let state = state.apply(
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
}
