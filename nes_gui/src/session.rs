//! Running-machine session for the GUI: the load slot, the live audio
//! stream, and the transactions that swap machine or stream underneath a
//! running game (APU Sample Rate, stereo effect, Rewind Mode exit).
//!
//! Depth lives here: callers in `lib.rs` drive frames, resets and rewind
//! through `LoadState` and `GuiAudio` without seeing the `Empty`/`Running`
//! split or the rollback ordering of a live rate/stereo change.

use std::path::{Path, PathBuf};
use std::time::{Duration, Instant};

use eframe::egui::{Color32, ColorImage, TextureHandle, TextureOptions};
use nes_audio::{AudioOutput, CpalAudioSink};
use nes_core::{
    EmptyPlugin, ExecuteResult,
    ines::INesFile,
    nes::NesMcu,
    nes::ppu::palette::ColorTheme,
    nes_machine::NesMachine,
    snapshot::{load_state_json, peek_snapshot_header, rom_sha256, save_state_json},
};
use rust_i18n::t;

use crate::audio::{AudioConfig, PlaybackMode};
use crate::config::CommitOutcome;
use crate::input::{PadEdge, PadPort, PlaybackSpeed};
use crate::monitor::ApuMonitor;
use crate::palette::{PaletteError, PaletteState};
use crate::rewind::{
    CAPTURE_INTERVAL_FRAMES, DEFAULT_DEPTH_SECONDS, RewindBuffer, RewindEntry, RewindExit,
};
use crate::{FRAME_DURATION, FRAME_HEIGHT, FRAME_WIDTH};

/// Converts egui's irregular repaint cadence into the NES frame cadence.
///
/// One repaint is not one emulated frame: egui repaints on input events and at
/// the display rate, neither of which is the NES rate. Stepping only when a
/// wall-clock deadline is due keeps audio production matched to the device
/// consuming it, and the bounded catch-up keeps a slow pass from spiralling.
pub(crate) struct FramePacer {
    next: Instant,
}

impl FramePacer {
    /// Frames one late repaint may run, so a slow pass catches up without a
    /// long burst.
    pub(crate) const MAX_CATCH_UP: u32 = 3;
    /// Behind by more than this (window drag, debugger): resync instead of
    /// replaying the gap.
    const MAX_LAG: Duration = Duration::from_millis(250);

    pub(crate) fn new(now: Instant) -> Self {
        Self { next: now }
    }

    /// Advance the deadline to `now` and return how many frames are due
    /// at the nominal rate. [`Self::steps_at`] with `Normal` is exactly
    /// this path, interval and cap included. Production stepping goes
    /// through `steps_at`; this nominal-rate form is the test seam.
    #[cfg(test)]
    pub(crate) fn steps(&mut self, now: Instant) -> u32 {
        self.steps_at(now, PlaybackSpeed::Normal)
    }

    /// Advance the deadline to `now` and return how many frames are due
    /// at `speed`: the frame interval scales (a quarter at 4x, four times
    /// at 1/4x), while the catch-up cap keeps bounding the same nominal
    /// wall-clock burst (three nominal intervals' worth of frames) and a
    /// long lag still resyncs instead of replaying the gap.
    pub(crate) fn steps_at(&mut self, now: Instant, speed: PlaybackSpeed) -> u32 {
        let (numerator, denominator) = speed.interval_ratio();
        let interval = FRAME_DURATION * numerator / denominator;
        let max_steps = (Self::MAX_CATCH_UP * denominator / numerator).max(1);
        let mut steps = 0;
        while now >= self.next && steps < max_steps {
            self.next += interval;
            steps += 1;
        }
        if now.saturating_duration_since(self.next) > Self::MAX_LAG {
            self.next = now;
        }
        steps
    }

    /// Time until the next frame is due; zero when one already is.
    pub(crate) fn time_until_next(&self, now: Instant) -> Duration {
        self.next.saturating_duration_since(now)
    }
}

/// The machine this front end drives: `nes_core` with no plugin.
pub(crate) type NesGuiMachine = NesMachine<EmptyPlugin<NesMcu>>;

/// Read and parse a `.nes` ROM.
///
/// This duplicates `nescli`'s binary-internal wrapper (it is not
/// importable). IO errors keep the OS error display; every parse failure
/// reads `invalid iNES header`.
pub(crate) fn load_ines_file(path: &Path) -> Result<INesFile, String> {
    let bytes = std::fs::read(path).map_err(|err| err.to_string())?;
    INesFile::new(bytes).map_err(|err| err.to_string())
}

/// The menu label for a ROM path: its file name, or the whole path when it
/// has no final component.
pub(crate) fn rom_display_name(path: &Path) -> String {
    path.file_name()
        .map(|name| name.to_string_lossy().into_owned())
        .unwrap_or_else(|| path.display().to_string())
}

/// What the file dialog produced this pass.
// Transient dialog result: boxing the ROM would add indirection at every
// construction site for no benefit, since the enum is consumed immediately.
#[allow(clippy::large_enum_variant)]
pub(crate) enum LoadInput {
    /// The dialog was cancelled (or failed to open): change nothing.
    Cancelled,
    /// A file was picked; `file_name` is the display name component and
    /// `rom_path` is the path it was picked from (the session stores it
    /// for save-state prefill and the canonicalized envelope path).
    Chosen {
        file_name: String,
        rom_path: Option<PathBuf>,
        rom: Result<INesFile, String>,
    },
}

/// Why a running machine froze.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Halt {
    /// The CPU hit an invalid instruction (`ExecuteResult::Halt`).
    InvalidInstruction,
    /// The machine returned `ExecuteResult::Stop(code)`.
    Stopped(u8),
}

impl Halt {
    /// The exact status text for this halt reason.
    pub(crate) fn status_text(self) -> String {
        match self {
            Self::InvalidInstruction => t!("status.halted_invalid_instruction").to_string(),
            Self::Stopped(code) => t!("status.stopped_with_code", code = code).to_string(),
        }
    }
}

/// The GUI's load slot: nothing loaded, or a running machine with its frame
/// texture. `message` overrides the derived status line (load errors); `halt`
/// records why a machine stopped stepping.
pub(crate) enum LoadState {
    Empty {
        message: Option<StatusMessage>,
    },
    Running {
        machine: Box<NesGuiMachine>,
        /// The ROM the machine was built from. Kept so a live APU Sample Rate
        /// change can rebuild the machine at the new rate exactly as a ROM
        /// load would, without re-reading the file.
        rom: Box<INesFile>,
        /// The path `rom` was loaded from, when the load knew one. Save
        /// State canonicalizes it at save time for the envelope and
        /// prefills its dialog from it; in-place loads never consult it.
        rom_path: Option<PathBuf>,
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
        /// A user Pause (Control > Pause/Resume): frozen like a halt, but
        /// resumable, runtime-only and never persisted. Resets and ROM
        /// loads clear it.
        paused: bool,
        /// The rolling Rewind Buffer and Rewind Mode cursor. Scoped to this
        /// machine: a new machine starts empty, and resets clear it.
        rewind: RewindBuffer,
    },
}

/// A status-line override kept as its cause, not as rendered text, so a live
/// language switch retranslates it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum StatusMessage {
    /// A ROM failed to load; the payload is the raw load error.
    LoadFailed(String),
    /// A save state was written; the payload is its display file name.
    StateSaved(String),
    /// A save state was loaded; the payload is its display file name.
    StateLoaded(String),
    /// A save state was refused or failed to write; the payload is the
    /// raw error.
    StateSaveFailed(String),
    /// A save state file was refused; the payload is the raw error.
    StateLoadFailed(String),
    /// The machine stopped with nothing loaded; the halt text is the status.
    Halted(Halt),
}

impl StatusMessage {
    /// The current-language text.
    pub(crate) fn text(&self) -> String {
        match self {
            Self::LoadFailed(error) => t!("status.failed_to_load", error = error).to_string(),
            Self::StateSaved(file) => t!("status.state_saved", file = file).to_string(),
            Self::StateLoaded(file) => t!("status.state_loaded", file = file).to_string(),
            Self::StateSaveFailed(error) => {
                t!("status.state_save_failed", error = error).to_string()
            }
            Self::StateLoadFailed(error) => {
                t!("status.state_load_failed", error = error).to_string()
            }
            Self::Halted(halt) => halt.status_text(),
        }
    }

    /// The failure text this message reports, if it reports one. Load
    /// errors, save-state failures and a halt are failures; a saved or
    /// loaded state is a normal readout.
    pub(crate) fn failure_text(&self) -> Option<String> {
        match self {
            Self::LoadFailed(_)
            | Self::StateSaveFailed(_)
            | Self::StateLoadFailed(_)
            | Self::Halted(_) => Some(self.text()),
            Self::StateSaved(_) | Self::StateLoaded(_) => None,
        }
    }
}

/// What a Load State transaction did. `LoadedSwitched` carries the ROM
/// path taken from the save file's envelope, so the app layer can apply
/// the ROM-load side-effects (Recent ROMs, palette, APU Sample Rate,
/// stereo) that only a machine replacement needs; an in-place restore
/// keeps the current machine and settings. `Inert` is the Rewind Mode
/// gate (nothing changed, not even the status line); `Refused` set a
/// failure status and left the session otherwise untouched.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum StateLoadOutcome {
    Inert,
    Refused,
    LoadedInPlace,
    LoadedSwitched(PathBuf),
}

impl StateLoadOutcome {
    /// Whether a state was actually loaded (in place or by switching).
    #[cfg(test)]
    pub(crate) fn is_loaded(&self) -> bool {
        matches!(self, Self::LoadedInPlace | Self::LoadedSwitched(_))
    }
}

/// Append the palette-unavailable reason to a status line, in the same shape
/// as the audio-error suffix. No recorded error leaves the line untouched.
pub(crate) fn palette_status(base: String, error: Option<&PaletteError>) -> String {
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

/// One kind of reset offered by the Control menu.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum ResetKind {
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
pub(crate) fn reset_machine_and_monitor(
    load: &mut LoadState,
    monitor: &mut ApuMonitor,
    kind: ResetKind,
) {
    load.apply_reset(kind);
    if kind == ResetKind::Hard {
        monitor.clear_history();
    }
}

/// Hand the active Video Palette to a freshly loaded machine. The load path
/// and its test share this, so the test exercises the real wiring.
pub(crate) fn apply_active_palette(load: &mut LoadState, palette: &PaletteState) {
    load.set_color_theme(palette.theme());
}

/// Apply the monitor's open/freeze state to the running machine's core tap.
///
/// The monitor owns the checkbox state; this is the one place it reaches the
/// APU. Both directions are idempotent, so callers run it every pass:
/// enabling keeps the rolling history, disabling clears it.
pub(crate) fn sync_apu_trace(load: &mut LoadState, monitor: &ApuMonitor) {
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

impl LoadState {
    /// Install a Video Palette on the running machine. A no-op with nothing
    /// loaded: a machine built later receives the active palette after
    /// construction.
    pub(crate) fn set_color_theme(&mut self, theme: ColorTheme) {
        if let Self::Running { machine, .. } = self {
            machine.set_color_theme(theme);
        }
    }

    /// Turn the core's Stereo APU Mix on or off for the running machine. A
    /// no-op with nothing loaded: a machine built later receives the setting
    /// after construction.
    pub(crate) fn set_stereo_mix(&mut self, enabled: bool) {
        if let Self::Running { machine, .. } = self {
            machine.set_stereo_mix(enabled);
        }
    }

    /// Apply a Control-menu reset to the running machine and clear any halt
    /// or user Pause, so stepping and repaints resume. A no-op with nothing
    /// loaded.
    pub(crate) fn apply_reset(&mut self, kind: ResetKind) {
        let Self::Running {
            machine,
            halt,
            paused,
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
        *paused = false;
        rewind.clear();
    }

    /// Resize the running Rewind Buffer to the capacity a depth implies,
    /// trimming the oldest entries. A no-op with nothing loaded.
    pub(crate) fn set_rewind_depth(&mut self, depth_seconds: u32) {
        let active = if let Self::Running { rewind, .. } = self {
            rewind.set_capacity(crate::rewind::capacity_for_depth(depth_seconds));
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
    pub(crate) fn clear_rewind(&mut self) {
        if let Self::Running { rewind, .. } = self {
            rewind.clear();
        }
    }

    /// Nothing loaded, no error.
    pub(crate) fn empty() -> Self {
        Self::Empty { message: None }
    }

    /// The status line to display.
    pub(crate) fn status_text(&self) -> String {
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
                paused: true,
                ..
            } => t!("status.paused").to_string(),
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
    pub(crate) fn failure_text(&self) -> Option<String> {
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
        rom_path: Option<PathBuf>,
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
            rom_path,
            texture,
            frame_rgba,
            file_name,
            message: None,
            halt: None,
            paused: false,
            rewind: RewindBuffer::new(DEFAULT_DEPTH_SECONDS),
        }
    }

    /// Whether a `Stop`/`Halt` result froze the machine.
    pub(crate) fn is_halted(&self) -> bool {
        matches!(self, Self::Running { halt: Some(_), .. })
    }

    /// Whether the user froze the machine with Pause.
    pub(crate) fn is_paused(&self) -> bool {
        matches!(self, Self::Running { paused: true, .. })
    }

    /// Whether the Pause/Resume item may act: a ROM is loaded and the
    /// machine is not halted or rewinding, or it is already paused (so
    /// the same item resumes).
    pub(crate) fn can_toggle_pause(&self) -> bool {
        match self {
            Self::Running { paused: true, .. } => true,
            Self::Running { halt, rewind, .. } => halt.is_none() && !rewind.is_active(),
            Self::Empty { .. } => false,
        }
    }

    /// Whether Save State may act: a ROM is loaded and the session is not
    /// in Rewind Mode (a save would capture the rewind-restore boundary).
    pub(crate) fn can_save_state(&self) -> bool {
        matches!(self, Self::Running { rewind, .. } if !rewind.is_active())
    }

    /// Whether Load State may act: with no ROM loaded (loading from empty
    /// switches to the save's ROM) or with a running machine, including a
    /// halted one. Inert only during Rewind Mode, like Save State.
    pub(crate) fn can_load_state(&self) -> bool {
        match self {
            Self::Empty { .. } => true,
            Self::Running { rewind, .. } => !rewind.is_active(),
        }
    }

    /// Seed for the Save State dialog (the loaded ROM's directory and its
    /// file stem with a `.state` extension), or the reason it cannot be formed.
    /// Save State is enabled whenever a machine is running, so a missing
    /// seed (no known ROM path, no file stem, or a non-UTF-8 stem) must
    /// surface as a reported save failure rather than falling through
    /// silently; no lossy fallback file name is invented.
    pub(crate) fn save_dialog_seed_or_error(&self) -> Result<(PathBuf, String), String> {
        let Self::Running {
            rom_path: Some(path),
            ..
        } = self
        else {
            return Err(match self {
                Self::Running { .. } => "no ROM path is known for the loaded ROM".to_string(),
                Self::Empty { .. } => "no ROM is loaded".to_string(),
            });
        };
        let stem = path
            .file_stem()
            .ok_or_else(|| {
                format!(
                    "the loaded ROM path {} has no file name to seed the save file name from",
                    path.display()
                )
            })?
            .to_str()
            .ok_or_else(|| {
                format!(
                    "the loaded ROM file name {} is not valid UTF-8",
                    path.display()
                )
            })?;
        Ok((
            path.parent().unwrap_or(Path::new("")).to_path_buf(),
            format!("{stem}.state"),
        ))
    }

    /// Report a Save State failure that happens before a target path
    /// exists (the dialog seed): warn through the `log` facade and put
    /// the failure on the status line, like a failed save write.
    pub(crate) fn fail_state_save(&mut self, error: String) {
        log::warn!("save state failed: {error}");
        self.set_message(StatusMessage::StateSaveFailed(error));
    }

    /// Report a Load State failure that happens before the load
    /// seam itself runs (Continue's Auto Save validation): warn
    /// through the `log` facade and put the failure on the status
    /// line, like a refused load.
    pub(crate) fn fail_state_load(&mut self, error: String) {
        log::warn!("load state failed: {error}");
        self.set_message(StatusMessage::StateLoadFailed(error));
    }

    /// The directory the loaded ROM was picked from, when known. Used to
    /// seed the Load State dialog.
    pub(crate) fn rom_directory(&self) -> Option<PathBuf> {
        match self {
            Self::Running {
                rom_path: Some(path),
                ..
            } => path.parent().map(Path::to_path_buf),
            _ => None,
        }
    }

    fn set_message(&mut self, message: StatusMessage) {
        match self {
            Self::Empty { message: slot } | Self::Running { message: slot, .. } => {
                *slot = Some(message);
            }
        }
    }

    /// Write an envelope `{rom_path, snapshot}` holding this machine's
    /// current snapshot to `target`, transactionally: the full text is
    /// written and synced to a temporary sibling file, then renamed over
    /// `target`, so a failed save never corrupts a previous checkpoint
    /// at that path. `rom_path` is the canonicalized path the loaded ROM
    /// came from. Inert (returns `false`, status untouched) while
    /// rewinding; a failed save leaves the machine untouched.
    pub(crate) fn save_state_to(&mut self, target: &Path) -> bool {
        if !self.can_save_state() {
            return false;
        }
        match self.save_state_envelope(target) {
            Ok(()) => {
                self.set_message(StatusMessage::StateSaved(state_display_name(target)));
                true
            }
            Err(error) => {
                log::warn!("save state failed: {error}");
                self.set_message(StatusMessage::StateSaveFailed(error));
                false
            }
        }
    }

    fn save_state_envelope(&self, target: &Path) -> Result<(), String> {
        let Self::Running {
            machine,
            rom_path: Some(rom_path),
            ..
        } = self
        else {
            return Err("no ROM path is known for the loaded ROM".to_string());
        };
        let canonical = std::fs::canonicalize(rom_path).map_err(|error| {
            format!(
                "cannot resolve the loaded ROM path {}: {error}",
                rom_path.display()
            )
        })?;
        let canonical = canonical
            .to_str()
            .ok_or_else(|| "the loaded ROM path is not valid UTF-8".to_string())?;
        let dto_text = save_state_json(machine.as_ref()).map_err(|error| error.to_string())?;
        let snapshot: serde_json::Value =
            serde_json::from_str(&dto_text).map_err(|error| error.to_string())?;
        let envelope = serde_json::json!({
            "rom_path": canonical,
            "snapshot": snapshot,
        });
        let text = serde_json::to_string_pretty(&envelope).map_err(|error| error.to_string())?;
        write_state_transaction(target, &text)
    }

    /// Load the save state at `target`. The file may be an envelope or a
    /// plain snapshot DTO.
    ///
    /// When a ROM is loaded and its hash matches the peeked save hash,
    /// the restore happens in place and the stored `rom_path` is never
    /// consulted, so it succeeds even if the ROM file has moved. On any
    /// other hash — a different ROM loaded, or nothing loaded — the
    /// envelope's stored `rom_path` is required: that ROM is read and
    /// parsed directly, a temporary machine is built from it at
    /// `sample_rate`, the restore is verified on the temporary machine
    /// (`load_state_json` refuses a hash, version or mapper mismatch
    /// before mutating, so a replaced ROM file at the same path is
    /// refused too), and the temporary machine swaps in only on success.
    /// Every failure leaves the empty state or the current machine, its
    /// Rewind Buffer, halt and Pause untouched. A successful load in
    /// either branch clears halt, Pause and the Rewind Buffer (a switch
    /// gets a fresh buffer from `with_machine`, a ROM load's clearing);
    /// the app layer additionally resets Turbo, held input, queued audio
    /// and the APU monitor, and on a switch applies the ROM-load
    /// side-effects. `make_texture` is called only when a switching load
    /// from empty needs the first frame texture, mirroring ROM loads.
    /// Inert while rewinding.
    pub(crate) fn load_state_from(
        &mut self,
        target: &Path,
        sample_rate: u32,
        make_texture: impl FnOnce() -> TextureHandle,
    ) -> StateLoadOutcome {
        if !self.can_load_state() {
            return StateLoadOutcome::Inert;
        }
        match self.load_state_file(target, sample_rate, make_texture) {
            Ok(outcome) => {
                if let Self::Running {
                    halt,
                    paused,
                    rewind,
                    message,
                    ..
                } = self
                {
                    *halt = None;
                    *paused = false;
                    rewind.clear();
                    *message = Some(StatusMessage::StateLoaded(state_display_name(target)));
                }
                outcome
            }
            Err(error) => {
                log::warn!("load state failed: {error}");
                self.set_message(StatusMessage::StateLoadFailed(error));
                StateLoadOutcome::Refused
            }
        }
    }

    fn load_state_file(
        &mut self,
        target: &Path,
        sample_rate: u32,
        make_texture: impl FnOnce() -> TextureHandle,
    ) -> Result<StateLoadOutcome, String> {
        let text = std::fs::read_to_string(target)
            .map_err(|error| format!("cannot read {}: {error}", target.display()))?;
        let (dto_text, header, stored_rom_path) = unwrap_snapshot_text(&text)?;
        let matches_loaded = match self {
            Self::Running { rom, .. } => header.rom_sha256 == sha256_hex(&rom_sha256(rom.as_ref())),
            Self::Empty { .. } => false,
        };
        if matches_loaded {
            // Version, mapper and every structural check are refused
            // inside `load_state_json` before it mutates the machine.
            match self {
                Self::Running { machine, .. } => load_state_json(machine.as_mut(), &dto_text)
                    .map_err(|error| error.to_string())?,
                Self::Empty { .. } => {
                    return Err("no ROM is loaded".to_string());
                }
            }
            return Ok(StateLoadOutcome::LoadedInPlace);
        }
        // Switching load: the stored path is the only ROM source.
        let Some(stored_rom_path) = stored_rom_path else {
            return Err(format!(
                "save state is for ROM {} and stores no ROM path; it was not loaded",
                header.rom_sha256
            ));
        };
        let ines = load_ines_file(&stored_rom_path).map_err(|error| {
            format!(
                "cannot load the ROM at {}: {error}",
                stored_rom_path.display()
            )
        })?;
        let mut temporary =
            NesGuiMachine::new_with_sample_rate(&ines, EmptyPlugin::new(), sample_rate);
        // Fully verify the restore on the temporary machine before any
        // visible side-effect: version, hash and mapper refusals all
        // happen here, leaving the current session untouched.
        load_state_json(&mut temporary, &dto_text).map_err(|error| error.to_string())?;
        let file_name = rom_display_name(&stored_rom_path);
        let previous = std::mem::replace(self, Self::empty());
        *self = previous.with_machine(
            Box::new(temporary),
            Box::new(ines),
            Some(stored_rom_path.clone()),
            file_name,
            make_texture,
        );
        Ok(StateLoadOutcome::LoadedSwitched(stored_rom_path))
    }

    /// Whether the frame loop should ask for another repaint: only while a
    /// machine is loaded and not halted or paused. Pacing is re-armed every
    /// frame, so an overrunning frame simply runs late (no catch-up steps).
    pub(crate) fn wants_repaint(&self) -> bool {
        matches!(
            self,
            Self::Running {
                halt: None,
                paused: false,
                ..
            }
        )
    }

    /// Press/release this pass's controller edges on the running machine,
    /// dispatching each edge to the port it names.
    pub(crate) fn forward_pad_edges(&mut self, edges: impl IntoIterator<Item = PadEdge>) {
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

    /// Connect or disconnect the Zapper on controller port 2. Connecting
    /// also aims it at `aim`; callers that select the Zapper without a
    /// pointer pass an off-screen aim so it can never sense light.
    /// No-op unless a machine is running. The connection and aim are
    /// host state: they are not part of a save-state snapshot.
    pub(crate) fn set_zapper_connected(&mut self, connected: bool, aim: (u16, u16)) {
        if let Self::Running { machine, .. } = self {
            machine.connect_zapper(connected);
            machine.aim_zapper(aim.0, aim.1);
        }
    }

    /// Aim the Zapper without changing its connection. Host state like
    /// the connection: not part of a snapshot, and a no-op unless a
    /// machine is running.
    pub(crate) fn aim_zapper(&mut self, aim: (u16, u16)) {
        if let Self::Running { machine, .. } = self {
            machine.aim_zapper(aim.0, aim.1);
        }
    }

    /// Pull the Zapper trigger once. Like the aim, host state rather
    /// than snapshot state, and a no-op unless a machine is running;
    /// the core decides how long the pulled trigger reads held and
    /// ignores re-pulls while that hold is in flight.
    pub(crate) fn trigger_zapper(&mut self) {
        if let Self::Running { machine, .. } = self {
            machine.trigger_zapper();
        }
    }

    /// Step and present one frame, then record its result.
    ///
    /// No-op while nothing is loaded or the machine is halted or paused. A running
    /// frame's samples go to `audio` (push, then flush the frame tail), scaled
    /// by `gain`; empty, halted and paused states push nothing. When the frame carries
    /// the interleaved left/right buffer, that is the one pushed, folded by
    /// the sink when the device has fewer channels. The monitor always reads
    /// the raw mono samples, before gain.
    #[cfg(test)]
    pub(crate) fn step_frame(
        &mut self,
        audio: Option<&mut AudioOutput>,
        monitor: &mut ApuMonitor,
        gain: f32,
    ) {
        self.step_frame_with_capture(audio, monitor, gain, false);
    }

    /// Step one frame, optionally capturing a Rewind Entry at the Frame
    /// boundary. The live loop passes the rewind setting; the plain
    /// [`Self::step_frame`] keeps the pure frame tests free of that
    /// bookkeeping.
    #[cfg(test)]
    pub(crate) fn step_frame_with_capture(
        &mut self,
        audio: Option<&mut AudioOutput>,
        monitor: &mut ApuMonitor,
        gain: f32,
        capture_rewind: bool,
    ) {
        self.step_frame_with_capture_at_speed(audio, monitor, gain, capture_rewind, false, true);
    }

    /// Step one frame at a Playback Speed: `drop_audio` drops the
    /// frame's samples instead of pushing them (no pitch processing),
    /// returning the dropped sample count so the caller can feed the
    /// sink one computed stretch of silence per batch (see
    /// [`SilencePacing`] and [`Self::push_speed_silence`]). `present`
    /// false steps without replacing the presented texture, so at 4x
    /// only the last stepped frame of a repaint reaches the screen.
    /// Rewind capture is per emulated frame either way, and the monitor
    /// still reads the raw samples.
    pub(crate) fn step_frame_with_capture_at_speed(
        &mut self,
        audio: Option<&mut AudioOutput>,
        monitor: &mut ApuMonitor,
        gain: f32,
        capture_rewind: bool,
        drop_audio: bool,
        present: bool,
    ) -> usize {
        if self.is_halted() || self.is_paused() {
            return 0;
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
                let dropped_len = match output.audio_stereo {
                    Some(stereo) => {
                        if drop_audio {
                            stereo.len()
                        } else if let Some(audio) = audio {
                            push_gained(
                                audio,
                                stereo,
                                gain,
                                AudioOutput::push_stereo_samples,
                                AudioOutput::flush_stereo_frame,
                            );
                            0
                        } else {
                            0
                        }
                    }
                    None => {
                        if drop_audio {
                            output.audio.len()
                        } else if let Some(audio) = audio {
                            push_gained(
                                audio,
                                output.audio,
                                gain,
                                AudioOutput::push_samples,
                                AudioOutput::flush_frame,
                            );
                            0
                        } else {
                            0
                        }
                    }
                };
                if present {
                    set_frame_texture(texture, frame_rgba, output.frame);
                }
                Some((result, dropped_len))
            }
            Self::Empty { .. } => None,
        };

        if let Some((result, dropped_len)) = result {
            // A completed frame is the one Frame boundary; a halt or reset
            // mid-frame is not a capturable state.
            if capture_rewind && matches!(result, ExecuteResult::Continue) {
                self.capture_rewind();
            }
            self.record_frame_result(result);
            dropped_len
        } else {
            0
        }
    }

    /// Feed `len` samples of silence for a batch of stepped frames at a
    /// modified Playback Speed, in the machine's current audio layout.
    /// One stretch per batch: the caller computed `len` from the batch's
    /// dropped samples via [`SilencePacing`], so the sink receives
    /// silence for the nominal interval the batch covered, never one
    /// frame of silence per stepped frame.
    pub(crate) fn push_speed_silence(&self, audio: Option<&mut AudioOutput>, len: usize) {
        let Some(audio) = audio else { return };
        if len == 0 {
            return;
        }
        match self {
            Self::Running { machine, .. } if machine.stereo_mix_enabled() => push_silence(
                audio,
                len,
                AudioOutput::push_stereo_samples,
                AudioOutput::flush_stereo_frame,
            ),
            Self::Running { .. } => push_silence(
                audio,
                len,
                AudioOutput::push_samples,
                AudioOutput::flush_frame,
            ),
            Self::Empty { .. } => {}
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
    pub(crate) fn rewind_active(&self) -> bool {
        matches!(self, Self::Running { rewind, .. } if rewind.is_active())
    }

    /// Enter Rewind Mode at the newest entry and show its preview.
    /// Refused while user-paused: one freeze at a time, so the player
    /// resumes first.
    pub(crate) fn enter_rewind(&mut self) -> bool {
        if self.is_paused() {
            return false;
        }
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
    pub(crate) fn step_rewind(&mut self) -> bool {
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
    /// [`crate::rewind::HOLD_REPEAT`], clamped at the oldest. Returns whether a
    /// preview exists.
    pub(crate) fn hold_rewind(&mut self, now: Instant) -> bool {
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
    pub(crate) fn release_rewind_hold(&mut self) {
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
    pub(crate) fn rewind_at_newest(&self) -> bool {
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
    pub(crate) fn rewind_preview_frame(&self) -> Option<u64> {
        match self {
            Self::Running { rewind, .. } => rewind.preview().map(|entry| entry.frame_no),
            Self::Empty { .. } => None,
        }
    }

    /// Seconds between the newest entry and the preview cursor.
    pub(crate) fn rewind_offset_seconds(&self) -> Option<f64> {
        match self {
            Self::Running { rewind, .. } => rewind.offset_seconds(),
            Self::Empty { .. } => None,
        }
    }

    /// Where the cursor sits on the buffered range, for the overlay bar.
    pub(crate) fn rewind_timeline_position(&self) -> Option<f32> {
        match self {
            Self::Running { rewind, .. } => rewind.timeline_position(),
            Self::Empty { .. } => None,
        }
    }

    /// The compact overlay line while Rewind Mode is active: offset plus the
    /// A/B hints. `None` outside the mode or before a preview exists.
    pub(crate) fn rewind_overlay_text(&self) -> Option<String> {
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
    pub(crate) fn commit_rewind(&mut self) -> bool {
        self.exit_rewind(RewindExit::Commit)
    }

    /// Cancel Rewind Mode: restore the newest entry and leave the buffer
    /// unchanged. Only a healthy restore leaves the mode.
    pub(crate) fn cancel_rewind(&mut self) -> bool {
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
    pub(crate) fn record_frame_result(&mut self, result: ExecuteResult) {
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
    pub(crate) fn with_load_input(
        self,
        input: LoadInput,
        sample_rate: u32,
        make_texture: impl FnOnce() -> TextureHandle,
    ) -> Self {
        match input {
            LoadInput::Cancelled => self,
            LoadInput::Chosen {
                file_name,
                rom_path,
                rom,
            } => match rom {
                Ok(ines) => {
                    let machine = Box::new(NesGuiMachine::new_with_sample_rate(
                        &ines,
                        EmptyPlugin::new(),
                        sample_rate,
                    ));
                    self.with_machine(machine, Box::new(ines), rom_path, file_name, make_texture)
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
pub(crate) struct GuiAudio {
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
    pub(crate) fn new() -> Self {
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
    pub(crate) fn ensure_open(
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
    pub(crate) fn reopen(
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

    pub(crate) fn output_mut(&mut self) -> Option<&mut AudioOutput> {
        self.output.as_mut()
    }

    pub(crate) fn is_open(&self) -> bool {
        self.output.is_some()
    }

    pub(crate) fn is_muted(&self) -> bool {
        self.muted
    }

    /// The width currently applied to the sink; observed by the reopen tests.
    #[cfg(test)]
    pub(crate) fn width(&self) -> f32 {
        self.width
    }

    /// The rate the live stream was opened for; observed by the rate tests.
    #[cfg(test)]
    pub(crate) fn sample_rate(&self) -> Option<u32> {
        self.sample_rate
    }

    /// Mute the live sink too, so queued audio goes silent immediately.
    pub(crate) fn set_muted(&mut self, muted: bool) {
        self.muted = muted;
        if let Some(output) = self.output.as_mut() {
            output.set_muted(self.muted || self.rewind_muted);
        }
    }

    /// Rewind Mode's temporary mute, independent of the user's setting.
    pub(crate) fn set_rewind_muted(&mut self, muted: bool) {
        self.rewind_muted = muted;
        if let Some(output) = self.output.as_mut() {
            output.set_muted(self.muted || self.rewind_muted);
        }
    }

    pub(crate) fn rewind_muted(&self) -> bool {
        self.rewind_muted
    }

    /// Drop audio already queued in the sink; used when a rewind leaves the
    /// abandoned future behind.
    pub(crate) fn discard(&mut self) {
        if let Some(output) = self.output.as_mut() {
            output.discard();
        }
    }

    /// Set the Stereo Width on the live sink and remember it for the next
    /// open. The GUI setting decides the value; the sink just applies it.
    pub(crate) fn set_stereo_width(&mut self, width: f32) {
        self.width = width;
        if let Some(output) = self.output.as_mut() {
            output.set_stereo_width(width);
        }
    }

    /// `base` plus the device-open reason, rendered now so it follows the
    /// current language, when there is one.
    pub(crate) fn status_text(&self, base: String) -> String {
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
    pub(crate) fn set_rate_error(&mut self, error: RateChangeError) {
        self.rate_error = Some(error);
    }

    pub(crate) fn clear_rate_error(&mut self) {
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
pub(crate) fn end_rewind_session(
    load: &mut LoadState,
    audio: &mut GuiAudio,
    pacer: &mut FramePacer,
) -> bool {
    load.release_rewind_hold();
    if !audio.rewind_muted() {
        return false;
    }
    audio.set_rewind_muted(false);
    audio.discard();
    *pacer = FramePacer::new(Instant::now());
    true
}

/// Toggle the user Pause, mirroring [`end_rewind_session`]'s session
/// transitions.
///
/// Entering a pause discards queued audio at once (no temporary mute; the
/// user's Mute setting is neither read nor written) and nothing is pushed
/// while paused. Resuming clears the flag and re-arms the pacer, so the
/// first resumed frame is on time and no catch-up burst follows a long
/// pause. Returns whether the pause state changed: with nothing loaded,
/// while halted, or during Rewind Mode nothing happens.
pub(crate) fn toggle_pause(
    load: &mut LoadState,
    audio: &mut GuiAudio,
    pacer: &mut FramePacer,
) -> bool {
    if !load.can_toggle_pause() {
        return false;
    }
    let LoadState::Running { paused, .. } = load else {
        return false;
    };
    if *paused {
        *paused = false;
        *pacer = FramePacer::new(Instant::now());
    } else {
        *paused = true;
        audio.discard();
    }
    true
}

/// Whether a frozen pass must request the next repaint so the pad is
/// polled again on the following pass.
///
/// The gamepad is polled only inside a pass, so Rewind Mode lives or dies
/// by the repaint loop: the pass that enters the mode (`was_rewinding` is
/// still false there, but the mode is active by the time the pass ends)
/// and every pass while active must request the next one, or no further
/// pass runs until an egui event (a key press) happens to wake the
/// window — gamepad-only Rewind input would never be seen. A user Pause
/// deliberately requests none: it is treated exactly like halted, and a
/// pad loss is picked up on the next event-driven pass.
pub(crate) fn frozen_pass_repaints(was_rewinding: bool, load: &LoadState) -> bool {
    was_rewinding || load.rewind_active()
}

/// Leave Rewind Mode when a config window opens: restore the newest entry
/// only if the player stepped away from it, dropping the buffer if that
/// restore fails; then end the session so no mute, queued audio or stale
/// cursor survives the pause.
///
/// At the newest entry the live machine is already the newest state: restoring
/// the entry would silently move it back to the last captured Frame boundary
/// (up to eleven frames), so the session just ends with the buffer kept.
pub(crate) fn leave_rewind_for_config(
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
pub(crate) fn push_gained(
    audio: &mut AudioOutput,
    samples: &[f32],
    gain: f32,
    push: impl Fn(&mut AudioOutput, &[f32]),
    flush: impl Fn(&mut AudioOutput),
) {
    let mut scaled = [0.0f32; GAIN_CHUNK];
    for chunk in samples.chunks(GAIN_CHUNK) {
        for (out, &sample) in scaled.iter_mut().zip(chunk) {
            *out = crate::audio::apply_gain(sample, gain);
        }
        push(audio, &scaled[..chunk.len()]);
    }
    flush(audio);
}

/// Converts samples dropped by a batch of stepped frames at a modified
/// Playback Speed into the silence owed for the nominal interval that
/// batch covered: a quarter of the dropped length at 4x, four times it
/// at 1/4x. The sub-sample remainder (< the denominator) carries into
/// the next batch, so four 4x frames feed exactly one nominal frame of
/// silence however the batches fall; [`Self::reset`] on a speed change
/// discards the carry with the abandoned queue.
#[derive(Debug, Default)]
pub(crate) struct SilencePacing {
    remainder: usize,
}

impl SilencePacing {
    pub(crate) fn reset(&mut self) {
        self.remainder = 0;
    }

    /// Silence samples owed for `dropped_len` dropped stepped samples at
    /// `speed`, carrying the fractional remainder forward.
    pub(crate) fn take(&mut self, dropped_len: usize, speed: PlaybackSpeed) -> usize {
        let (numerator, denominator) = speed.interval_ratio();
        let (numerator, denominator) = (numerator as usize, denominator as usize);
        let total = self.remainder + dropped_len * numerator;
        self.remainder = total % denominator;
        total / denominator
    }
}

/// Push `len` samples of silence through the same push/flush pair
/// [`push_gained`] uses, so a modified-speed frame feeds the sink the
/// same cadence of chunks it would have fed real samples.
pub(crate) fn push_silence(
    audio: &mut AudioOutput,
    len: usize,
    push: impl Fn(&mut AudioOutput, &[f32]),
    flush: impl Fn(&mut AudioOutput),
) {
    let silence = [0.0f32; GAIN_CHUNK];
    let mut remaining = len;
    while remaining > 0 {
        let chunk = GAIN_CHUNK.min(remaining);
        push(audio, &silence[..chunk]);
        remaining -= chunk;
    }
    flush(audio);
}

/// Which mutually exclusive stereo effect a toggle addresses.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum StereoChoice {
    Widener,
    Mix,
}

impl StereoChoice {
    pub(crate) fn enabled(self, config: &AudioConfig) -> bool {
        match self {
            Self::Widener => config.stereo_enabled(),
            Self::Mix => config.stereo_mix_enabled(),
        }
    }

    /// Stage the flag in memory; [`AudioConfig`] enforces the mutual
    /// exclusion. Persistence happens only through
    /// [`AudioConfig::commit_stereo`] after the live reopen succeeds.
    pub(crate) fn set(self, config: &mut AudioConfig, enabled: bool) {
        match self {
            Self::Widener => config.set_stereo_enabled_in_memory(enabled),
            Self::Mix => config.set_stereo_mix_enabled_in_memory(enabled),
        }
    }
}

/// Why a live APU Sample Rate change was abandoned. Kept as its cause so the
/// status line renders it in the current language; a stream failure is
/// already carried by [`GuiAudio::error`].
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum RateChangeError {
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
    pub(crate) fn text(&self) -> Option<String> {
        match self {
            Self::Save(error) | Self::Restore(error) => {
                Some(t!("status.rate_change_failed", error = error).to_string())
            }
            Self::Stream => None,
        }
    }
}

/// Apply an APU Sample Rate choice as one commit and return its outcome.
///
/// With nothing loaded only the setting changes; the next load builds the
/// machine and opens the sink at it. With a machine running the change is one
/// all-or-nothing transaction ([`apply_live_sample_rate`]) applied first:
/// only a successful swap updates the setting and persists it
/// (`Persisted`, or `AppliedOnly` when the write is refused), so a failure
/// is `Rejected` — the old rate, machine and stream keep running, nothing
/// is written, and the reason is in the status line. Choosing the current
/// rate is `Unchanged`.
pub(crate) fn apply_sample_rate_setting(
    load: &mut LoadState,
    audio: &mut GuiAudio,
    config: &mut AudioConfig,
    palette: &PaletteState,
    sample_rate: u32,
    open: impl FnOnce(PlaybackMode, u32) -> Result<AudioOutput, String>,
    restore: impl FnOnce(&mut NesGuiMachine, &str) -> Result<(), String>,
) -> CommitOutcome {
    audio.clear_rate_error();
    let target = crate::audio::sanitize_sample_rate(sample_rate);
    if config.sample_rate() == target {
        return CommitOutcome::Unchanged;
    }
    match load {
        LoadState::Empty { .. } => {
            config.set_sample_rate_in_memory(target);
            config.commit_sample_rate()
        }
        LoadState::Running { .. } => {
            match apply_live_sample_rate(load, audio, config, palette, target, open, restore) {
                Ok(()) => {
                    config.set_sample_rate_in_memory(target);
                    config.commit_sample_rate()
                }
                Err(error) => {
                    let reason = error
                        .text()
                        .unwrap_or_else(|| "the audio stream could not be reopened".to_owned());
                    if !matches!(error, RateChangeError::Stream) {
                        audio.set_rate_error(error);
                    }
                    CommitOutcome::Rejected(reason)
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
/// for. Only a successful swap keeps the new toggles, and only then are
/// both flags persisted as one composite commit (`Persisted`, or
/// `AppliedOnly` when the write is refused). A failed reopen is
/// `Rejected`: both flags revert, nothing is written, the old stream
/// stays, and the device reason is in the status line. With no stream
/// open the choice just applies on the next open. Re-choosing the
/// current flag is `Unchanged`.
pub(crate) fn apply_stereo_setting(
    audio: &mut GuiAudio,
    config: &mut AudioConfig,
    choice: StereoChoice,
    enabled: bool,
    open: impl FnOnce(PlaybackMode) -> Result<AudioOutput, String>,
) -> CommitOutcome {
    if choice.enabled(config) == enabled {
        return CommitOutcome::Unchanged;
    }
    let previous = (config.stereo_enabled(), config.stereo_mix_enabled());
    choice.set(config, enabled);
    let mode = config.playback_mode();
    let width = config.effective_width();
    let sample_rate = config.sample_rate();
    if audio.is_open() {
        if !audio.reopen(|| open(mode), width, sample_rate) {
            config.restore_stereo_flags(previous.0, previous.1);
            return CommitOutcome::Rejected("the audio stream could not be reopened".to_owned());
        }
    } else {
        // No stream yet: the choice applies on the next open.
        audio.set_stereo_width(width);
    }
    config.commit_stereo()
}

/// Lowercase hex of a SHA-256 digest, matching the stored snapshot form.
pub(crate) fn sha256_hex(bytes: &[u8; 32]) -> String {
    bytes.iter().map(|byte| format!("{byte:02x}")).collect()
}

/// Display name of a save-state file for the status line.
fn state_display_name(target: &Path) -> String {
    target
        .file_name()
        .map(|name| name.to_string_lossy().into_owned())
        .unwrap_or_else(|| target.to_string_lossy().into_owned())
}

/// Extract the snapshot DTO text from a save file: an envelope's nested
/// `snapshot`, or the file itself when it is a plain snapshot DTO. An
/// envelope's string `rom_path` is returned alongside; a plain DTO (or a
/// malformed non-string `rom_path`) yields `None`. The caller consults
/// the path only on a switching load: an in-place hash match never
/// reads it, so a stale or malformed stored path cannot block it.
fn unwrap_snapshot_text(
    text: &str,
) -> Result<(String, nes_core::snapshot::SnapshotHeader, Option<PathBuf>), String> {
    let value: serde_json::Value =
        serde_json::from_str(text).map_err(|error| format!("save state is corrupt: {error}"))?;
    if let Some(snapshot) = value.get("snapshot") {
        let dto_text = snapshot.to_string();
        let header = peek_snapshot_header(&dto_text).map_err(|error| error.to_string())?;
        let rom_path = value
            .get("rom_path")
            .and_then(serde_json::Value::as_str)
            .map(PathBuf::from);
        Ok((dto_text, header, rom_path))
    } else {
        let header = peek_snapshot_header(text).map_err(|error| error.to_string())?;
        Ok((text.to_string(), header, None))
    }
}

/// Write `text` to `target` transactionally: write and sync a temporary
/// sibling file, then rename it over `target`. On any failure the
/// temporary file is removed and a previous file at `target` is intact.
pub(crate) fn write_state_transaction(target: &Path, text: &str) -> Result<(), String> {
    use std::io::Write as _;
    static TEMP_COUNTER: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);
    let dir = target.parent().unwrap_or(Path::new("."));
    let file_name = target
        .file_name()
        .ok_or_else(|| format!("{} has no file name", target.display()))?
        .to_string_lossy();
    let unique = TEMP_COUNTER.fetch_add(1, std::sync::atomic::Ordering::SeqCst);
    let temp = dir.join(format!(".{file_name}.tmp-{}-{unique}", std::process::id()));
    let attempt = (|| -> Result<(), String> {
        let mut file = std::fs::File::create(&temp)
            .map_err(|error| format!("cannot create {}: {error}", temp.display()))?;
        file.write_all(text.as_bytes())
            .map_err(|error| format!("cannot write {}: {error}", temp.display()))?;
        file.sync_all()
            .map_err(|error| format!("cannot sync {}: {error}", temp.display()))?;
        drop(file);
        std::fs::rename(&temp, target)
            .map_err(|error| format!("cannot save to {}: {error}", target.display()))
    })();
    if attempt.is_err() {
        let _ = std::fs::remove_file(&temp);
    }
    attempt
}

/// Open the GUI's cpal output at `sample_rate` for `mode`: a stereo-capable
/// config when a stereo effect is on, the mono-preferring choice otherwise.
/// The sink tries `sample_rate` as the Device Sample Rate first and resamples
/// when the device does not offer it. A failure is returned raw; the status
/// line renders it in the current language.
pub(crate) fn open_cpal_audio(mode: PlaybackMode, sample_rate: u32) -> Result<AudioOutput, String> {
    let sink = match mode {
        PlaybackMode::Mono => CpalAudioSink::open(sample_rate),
        PlaybackMode::Widener => CpalAudioSink::open_stereo(sample_rate),
        PlaybackMode::StereoMix => CpalAudioSink::open_stereo_mix(sample_rate),
    };
    sink.map(|sink| AudioOutput::new(Box::new(sink)))
        .map_err(|error| format!("{error:#}"))
}
