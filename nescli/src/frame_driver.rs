//! Shared per-frame driver for every video sink.
//!
//! The driver owns the policy that must not drift between front ends: movie
//! source advancement, reset precedence, controller latching, fast-forward/
//! idle skip, [`ExecuteResult`] handling, trim-after, extra-frames countdown,
//! hotkey repeat gating and the throttle decision. It has no winit types:
//! front ends translate native events into [`Action`]s, push them here, and
//! pace themselves from the returned [`Pacing`] decision.
//!
//! Input authority is mode-dependent: interactive honors quit, soft reset,
//! save/load state and controller actions; movie playback honors only
//! window/OS close (`Action::Quit`), never a keyboard quit.
//! Reset precedence is movie-driven reset first (`hard_reset` > `soft_reset`)
//! with `ShouldReset -> soft_reset` shared by both modes; the sources are
//! mutually exclusive per mode. One movie entry plays one frame and consumes
//! one index, reset entries included. End of movie keeps the
//! `--extra-frames` countdown verbatim, including the `trim_after` early exit
//! and the auto-fast-forward idle handling (which also covers past-the-end
//! frames).

use crate::save_state::{load_machine_from_path, save_machine_to_path};
use nes_core::{
    Plugin,
    movie::{GamepadInput, InputLog},
    nes::{NesMcu, controller::Button},
    nes_machine::NesMachine,
    timing::FRAME_DURATION,
};
use std::{
    cell::Cell,
    collections::VecDeque,
    path::Path,
    rc::Rc,
    time::{Duration, Instant},
};

/// Frames one late stretch may catch up before the pacer resynchronizes,
/// matching the GUI's pacing contract.
const MAX_CATCH_UP: u32 = 3;
/// Behind by more than this (debugger, process suspend): drop the backlog
/// instead of replaying it.
const MAX_LAG: Duration = Duration::from_millis(250);

/// Accumulated NTSC frame deadlines for throttled playback.
///
/// Deadlines advance on a fixed [`FRAME_DURATION`] grid rather than being
/// re-anchored to each real tick: a slow wake-up or presentation stall must
/// not turn into permanent slow motion. Catch-up is bounded: at most
/// [`MAX_CATCH_UP`] late frames replay, and a stall longer than [`MAX_LAG`]
/// resynchronizes to the current time.
struct FramePacer {
    next: Option<Instant>,
    catching_up: u32,
}

impl FramePacer {
    fn new() -> Self {
        Self {
            next: None,
            catching_up: 0,
        }
    }

    /// Return the deadline for the next frame after the one emitted at
    /// `now`; `throttled == false` forgets the grid so re-throttling starts
    /// fresh.
    fn deadline(&mut self, now: Instant, throttled: bool) -> Instant {
        if !throttled {
            self.next = None;
            self.catching_up = 0;
            return now;
        }
        let scheduled = *self.next.get_or_insert(now);
        let lag = now.saturating_duration_since(scheduled);
        let mut deadline = scheduled + FRAME_DURATION;
        if lag > FRAME_DURATION {
            self.catching_up += 1;
        } else {
            self.catching_up = 0;
        }
        if lag > MAX_LAG || self.catching_up > MAX_CATCH_UP {
            deadline = now + FRAME_DURATION;
            self.catching_up = 0;
        }
        self.next = Some(deadline);
        deadline
    }
}

/// Reset a movie entry asks for, applied before its frame is emulated.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum MovieReset {
    Hard,
    Soft,
}

/// One movie entry decoded for the frame that plays it: the reset to apply
/// first, then both ports' inputs for that same frame.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct MovieFrame {
    pub reset: Option<MovieReset>,
    pub port0: GamepadInput,
    pub port1: GamepadInput,
}

/// Decode the movie entry at `index` into the frame that plays it. Hard reset
/// wins over soft reset. `None` past the end of the movie. Pure: needs no
/// window and no machine.
pub fn movie_frame_at(logs: &[InputLog], index: usize) -> Option<MovieFrame> {
    logs.get(index).map(|log| MovieFrame {
        reset: if log.command.hard_reset() {
            Some(MovieReset::Hard)
        } else if log.command.soft_reset() {
            Some(MovieReset::Soft)
        } else {
            None
        },
        port0: log.port0,
        port1: log.port1,
    })
}

/// Which input feeds the driver: live keyboard/actions or a recorded movie.
pub enum InputSource {
    Interactive,
    Movie { logs: Box<[InputLog]>, index: usize },
}

impl InputSource {
    /// True for movie playback; interactive input is live actions.
    pub fn is_movie(&self) -> bool {
        matches!(self, InputSource::Movie { .. })
    }

    /// The movie frame at the current index, or `None` for interactive mode
    /// and past-the-end playback.
    pub fn movie_frame(&self) -> Option<MovieFrame> {
        match self {
            InputSource::Interactive => None,
            InputSource::Movie { logs, index } => movie_frame_at(logs, *index),
        }
    }

    /// Advance past the consumed movie frame; a no-op for interactive mode.
    pub fn advance(&mut self) {
        if let InputSource::Movie { index, .. } = self {
            *index += 1;
        }
    }
}

/// Mode-gated pacing and end-of-movie knobs. Interactive uses
/// [`DriverOptions::interactive`] (windowed, always throttled, no countdown);
/// playback fills every field from its action flags.
pub struct DriverOptions {
    pub no_throttle: bool,
    pub has_output: bool,
    pub auto_fast_forward: bool,
    pub trim_after: u32,
    pub extra_frames: u32,
}

impl DriverOptions {
    /// Interactive `run`: always windowed, never fast-forwards, never trims,
    /// never counts down.
    pub fn interactive() -> Self {
        Self {
            no_throttle: false,
            has_output: false,
            auto_fast_forward: false,
            trim_after: 0,
            extra_frames: 0,
        }
    }
}

/// Fast-forward state shared with the unified audio driver: the precomputed
/// idle ranges plus the skip flag the audio wrapper reads per flush.
pub struct FastForwardState {
    pub ranges: Vec<(usize, usize)>,
    pub skip: Rc<Cell<bool>>,
}

/// One pacing decision for both modes: interactive always sleeps the
/// remaining frame budget; playback sleeps when throttled and not recording.
/// The video sink never changes pacing: `--video-out none` still throttles
/// to the NTSC frame rate unless `--no-throttle` or `--output` is given.
pub fn should_throttle(source: &InputSource, opts: &DriverOptions) -> bool {
    matches!(source, InputSource::Interactive) || (!opts.no_throttle && !opts.has_output)
}

/// One semantic input action, shared by every front end.
///
/// Window/OS close (`Quit`) is not a hotkey: it is always honored, even in
/// movie playback. Keyboard quit carries the key event's `repeat` flag and
/// whether it announces itself (F4), so both the repeat gate and the message
/// are driver policy instead of each front end's event match.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[cfg_attr(not(feature = "wgpu"), allow(dead_code))]
pub enum Action {
    /// Window or OS close request: always honored.
    Quit,
    /// Escape/F4: honored only outside movie playback and without repeat.
    /// `announce` prints `>> Quitting application` once (F4).
    KeyboardQuit {
        repeat: bool,
        announce: bool,
    },
    SoftReset {
        repeat: bool,
    },
    SaveState {
        repeat: bool,
    },
    LoadState {
        repeat: bool,
    },
    PressButton {
        port: PadPort,
        button: Button,
    },
    ReleaseButton {
        port: PadPort,
        button: Button,
    },
}

/// The NES controller port an [`Action`] targets: A is port 1 (`$4016`), B is
/// port 2 (`$4017`). The keyboard drives A; a physical gamepad claims the
/// first free port.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[cfg_attr(not(feature = "gamepad"), allow(dead_code))]
pub enum PadPort {
    A,
    B,
}

/// True when `action` may run for `source`: movie playback honors only
/// window/OS close, so a recorded run stays deterministic. A keyboard quit
/// is a hotkey, so it also needs a first press (no key repeat).
pub fn action_allowed(source: &InputSource, action: &Action) -> bool {
    match action {
        Action::Quit => true,
        Action::KeyboardQuit { repeat, .. } => !repeat && !source.is_movie(),
        _ => !source.is_movie(),
    }
}

/// F5 (save) and F7 (load) arm only outside movie playback and with no key
/// repeat. The mode part mirrors [`action_allowed`]; the repeat part is the
/// hotkey-specific gate.
pub fn state_hotkey_arms_action(source: &InputSource, repeat: bool) -> bool {
    !repeat && !source.is_movie()
}

/// One pacing decision: whether to sleep and the frame deadline to sleep to.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Pacing {
    pub throttle: bool,
    pub deadline: Instant,
}

/// Result of one driver step: keep looping with this pacing, or exit.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum FrameOutcome {
    Continue(Pacing),
    Finished,
}

/// The video operations the driver performs on a frame sink. Implemented by
/// the render path in [`crate::render`]; the driver never names a front-end type.
pub trait FrameSink {
    fn set_input(&mut self, port0: &GamepadInput, port1: &GamepadInput);
    fn set_fast_forward(&mut self, enabled: bool);
    fn present_frame_bytes(&mut self, frame_bytes: &[u8]);
}

/// The audio operations the driver performs on an audio sink. Implemented by
/// the audio driver in [`crate::audio`].
pub trait AudioSink {
    fn push_samples(&mut self, samples: &[f32]);
    fn flush_frame(&mut self);
}

fn set_controller_from_gamepad<P>(machine: &mut NesMachine<P>, input: &GamepadInput, port_b: bool)
where
    P: Plugin<NesMcu>,
{
    for (button, pressed) in [
        (Button::A, input.a()),
        (Button::B, input.b()),
        (Button::Select, input.select()),
        (Button::Start, input.start()),
        (Button::Up, input.up()),
        (Button::Down, input.down()),
        (Button::Left, input.left()),
        (Button::Right, input.right()),
    ] {
        if pressed {
            if port_b {
                machine.press_controller_b(button);
            } else {
                machine.press_controller_a(button);
            }
        } else if port_b {
            machine.release_controller_b(button);
        } else {
            machine.release_controller_a(button);
        }
    }
}

fn apply_movie_reset<P>(machine: &mut NesMachine<P>, reset: MovieReset)
where
    P: Plugin<NesMcu>,
{
    match reset {
        MovieReset::Hard => machine.hard_reset(),
        MovieReset::Soft => machine.soft_reset(),
    }
}

fn set_controller_a_from_gamepad<P>(machine: &mut NesMachine<P>, input: &GamepadInput)
where
    P: Plugin<NesMcu>,
{
    set_controller_from_gamepad(machine, input, false);
}

fn set_controller_b_from_gamepad<P>(machine: &mut NesMachine<P>, input: &GamepadInput)
where
    P: Plugin<NesMcu>,
{
    set_controller_from_gamepad(machine, input, true);
}

/// Owns the per-frame policy and the input source it applies to.
pub struct FrameDriver {
    source: InputSource,
    opts: DriverOptions,
    fast_forward: Option<FastForwardState>,
    extra_frames_remaining: u32,
    save_requested: bool,
    pending: VecDeque<Action>,
    pacer: FramePacer,
}

impl FrameDriver {
    pub fn new(
        source: InputSource,
        opts: DriverOptions,
        fast_forward: Option<FastForwardState>,
    ) -> Self {
        let extra_frames_remaining = opts.extra_frames;
        Self {
            source,
            opts,
            fast_forward,
            extra_frames_remaining,
            save_requested: false,
            pending: VecDeque::new(),
            pacer: FramePacer::new(),
        }
    }

    /// The input source this driver consumes (read-only for tests).
    #[cfg(test)]
    pub fn source(&self) -> &InputSource {
        &self.source
    }

    /// Queue one translated action for the next [`FrameDriver::tick`].
    #[cfg_attr(not(feature = "wgpu"), allow(dead_code))]
    pub fn push_action(&mut self, action: Action) {
        self.pending.push_back(action);
    }

    /// Apply one action. Returns true when the loop must exit.
    fn apply_action<P>(
        &mut self,
        action: Action,
        machine: &mut NesMachine<P>,
        state_path: Option<&Path>,
    ) -> bool
    where
        P: Plugin<NesMcu>,
    {
        if !action_allowed(&self.source, &action) {
            return false;
        }
        match action {
            Action::Quit => return true,
            Action::KeyboardQuit { announce, .. } => {
                if announce {
                    log::info!(">> Quitting application");
                }
                return true;
            }
            Action::SoftReset { repeat } => {
                if !repeat {
                    log::info!(">> Resetting simulator");
                    machine.soft_reset();
                }
            }
            Action::SaveState { repeat } => {
                // Save the simulator state; the write runs right after the
                // next `process_frame()` returns.
                if state_hotkey_arms_action(&self.source, repeat) {
                    self.save_requested = true;
                }
            }
            Action::LoadState { repeat } => {
                // Load in place before the frame: the restored state is
                // emulated by this very iteration. A failed load leaves the
                // machine untouched and the game keeps running.
                if state_hotkey_arms_action(&self.source, repeat)
                    && let Some(path) = state_path
                {
                    match load_machine_from_path(machine, path) {
                        Ok(message) => log::info!("{message}"),
                        Err(message) => log::warn!("{message}"),
                    }
                }
            }
            Action::PressButton { port, button } => match port {
                PadPort::A => machine.press_controller_a(button),
                PadPort::B => machine.press_controller_b(button),
            },
            Action::ReleaseButton { port, button } => match port {
                PadPort::A => machine.release_controller_a(button),
                PadPort::B => machine.release_controller_b(button),
            },
        }
        false
    }

    /// Drive one loop iteration: apply queued actions, play the current movie
    /// entry (reset precedence + controller latch), emulate one frame unless
    /// the entry was reset-only, handle the frame status, trim-after,
    /// extra-frames countdown, then return the pacing decision.
    ///
    /// `frame_start` is when the front end began this iteration (before event
    /// polling), so the deadline preserves the original frame budget.
    pub fn tick<P, R, A>(
        &mut self,
        frame_start: Instant,
        machine: &mut NesMachine<P>,
        render: &mut R,
        audio: &mut A,
        state_path: Option<&Path>,
    ) -> FrameOutcome
    where
        P: Plugin<NesMcu>,
        R: FrameSink,
        A: AudioSink,
    {
        // Apply queued actions in event order. Movie playback drops every
        // non-quit action inside `apply_action`.
        while let Some(action) = self.pending.pop_front() {
            if self.apply_action(action, machine, state_path) {
                return FrameOutcome::Finished;
            }
        }

        // Movie-driven reset wins over any other reset source; the two
        // sources are mutually exclusive per mode. The index advances once per
        // iteration at the end of the tick, reset entries included. A reset
        // entry consumes its index but emulates no frame (FCEUX movie
        // semantics): the next entry plays on the first emulated frame.
        let mut reset_only = false;
        if let Some(frame) = self.source.movie_frame() {
            if let Some(reset) = frame.reset {
                apply_movie_reset(machine, reset);
                reset_only = true;
            }
            set_controller_a_from_gamepad(machine, &frame.port0);
            set_controller_b_from_gamepad(machine, &frame.port1);
            render.set_input(&frame.port0, &frame.port1);
        }

        // Auto fast-forward: idle stretches (plus past-the-end frames) set
        // the shared skip flag and the render fast-forward flag.
        if self.opts.auto_fast_forward
            && let InputSource::Movie { logs, index } = &self.source
        {
            let is_idle = if *index >= logs.len() {
                true
            } else {
                self.fast_forward.as_ref().is_some_and(|ff| {
                    ff.ranges
                        .iter()
                        .any(|&(start, end)| *index >= start && *index < end)
                })
            };
            if let Some(ff) = &self.fast_forward {
                ff.skip.set(is_idle);
            }
            render.set_fast_forward(is_idle);
        }

        // One frame: present owned PPU framebuffer, queue owned APU audio,
        // then match the frame status for both modes. Skipped for a movie
        // reset-only entry; trim, countdown and index advance still run.
        if !reset_only {
            let output = machine.process_frame();
            let status = output.status;
            render.present_frame_bytes(output.frame);
            audio.push_samples(output.audio);
            audio.flush_frame();
            // The save runs in the same iteration that emulated the frame,
            // before any further emulation: present/push/flush never touch
            // the machine, so the stored state is exactly the
            // post-`process_frame()` state. It waits until the output borrow
            // ends (above) before reborrowing `machine`.
            if self.save_requested {
                self.save_requested = false;
                if let Some(path) = state_path {
                    match save_machine_to_path(machine, path) {
                        Ok(message) => log::info!("{message}"),
                        Err(message) => log::warn!("{message}"),
                    }
                }
            }
            match status {
                nes_core::ExecuteResult::Continue => {}
                nes_core::ExecuteResult::ShouldReset => {
                    log::info!("CPU reset requested");
                    machine.soft_reset();
                }
                nes_core::ExecuteResult::Stop(code) => {
                    log::error!("Execution stopped with code {}", code);
                    return FrameOutcome::Finished;
                }
                nes_core::ExecuteResult::Halt => {
                    log::info!("Cpu halt, possible because of an invalid instruction");
                    return FrameOutcome::Finished;
                }
            }
        }

        // Trim-after early exit (playback only: interactive passes 0).
        if self.opts.trim_after > 0 && machine.frame_no() >= self.opts.trim_after as usize {
            log::info!(">> Trim after {} frames", self.opts.trim_after);
            return FrameOutcome::Finished;
        }

        // End-of-movie extra-frames countdown (playback only).
        if let InputSource::Movie { logs, index } = &self.source
            && *index >= logs.len()
        {
            if self.extra_frames_remaining == 0 {
                log::info!(
                    ">> End of movie reached (after {} extra frames)",
                    self.opts.extra_frames
                );
                return FrameOutcome::Finished;
            }
            self.extra_frames_remaining -= 1;
        }

        let throttle = should_throttle(&self.source, &self.opts);
        let pacing = Pacing {
            throttle,
            deadline: self.pacer.deadline(frame_start, throttle),
        };

        // Advance past the consumed movie frame.
        self.source.advance();

        FrameOutcome::Continue(pacing)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::audio::NesAudioDriver;
    use crate::render::NesRender;
    use nes_core::{
        EmptyPlugin,
        ines::INesFile,
        movie::{Command, InputLog},
        nes::NesMcu,
        nes_machine::NesMachine,
    };

    fn movie_source() -> InputSource {
        InputSource::Movie {
            logs: vec![InputLog::new(
                Command::default(),
                GamepadInput::default(),
                GamepadInput::default(),
            )]
            .into_boxed_slice(),
            index: 0,
        }
    }

    fn movie_opts(no_throttle: bool, has_output: bool) -> DriverOptions {
        DriverOptions {
            no_throttle,
            has_output,
            auto_fast_forward: false,
            trim_after: 0,
            extra_frames: 0,
        }
    }

    #[test]
    fn state_hotkeys_arm_only_for_interactive_without_repeat() {
        // Movie-mode no-op (#196): F5/F7 never fire during playback, so a
        // recorded run stays deterministic.
        let interactive = InputSource::Interactive;
        assert!(state_hotkey_arms_action(&interactive, false));
        assert!(!state_hotkey_arms_action(&interactive, true));
        assert!(!state_hotkey_arms_action(&movie_source(), false));
        assert!(!state_hotkey_arms_action(&movie_source(), true));
    }

    #[test]
    fn movie_mode_allows_only_quit_actions() {
        let movie = movie_source();
        let interactive = InputSource::Interactive;
        let actions = [
            Action::Quit,
            Action::KeyboardQuit {
                repeat: false,
                announce: false,
            },
            Action::KeyboardQuit {
                repeat: false,
                announce: true,
            },
            Action::SoftReset { repeat: false },
            Action::SaveState { repeat: false },
            Action::LoadState { repeat: false },
            Action::PressButton {
                port: PadPort::A,
                button: Button::A,
            },
            Action::ReleaseButton {
                port: PadPort::B,
                button: Button::A,
            },
        ];
        for action in actions {
            assert!(action_allowed(&interactive, &action), "{action:?}");
            assert_eq!(
                action_allowed(&movie, &action),
                matches!(action, Action::Quit),
                "movie playback filters {action:?}"
            );
        }
    }

    #[test]
    fn keyboard_quit_needs_interactive_mode_and_no_repeat() {
        let interactive = InputSource::Interactive;
        let movie = movie_source();
        for announce in [false, true] {
            let first = Action::KeyboardQuit {
                repeat: false,
                announce,
            };
            let repeat = Action::KeyboardQuit {
                repeat: true,
                announce,
            };
            assert!(action_allowed(&interactive, &first), "{first:?}");
            assert!(!action_allowed(&interactive, &repeat), "{repeat:?}");
            assert!(!action_allowed(&movie, &first), "{first:?}");
            assert!(!action_allowed(&movie, &repeat), "{repeat:?}");
        }
    }

    #[test]
    fn movie_tick_ignores_keyboard_quit_but_window_close_finishes() {
        let mut machine = machine();
        let mut render = test_render();
        let mut audio = test_audio();
        let mut driver = FrameDriver::new(
            movie_of(vec![
                entry(Command::default(), a_pressed()),
                entry(Command::default(), a_pressed()),
                entry(Command::default(), a_pressed()),
            ]),
            DriverOptions::interactive(),
            None,
        );
        driver.push_action(Action::KeyboardQuit {
            repeat: false,
            announce: true,
        });
        assert!(
            matches!(
                driver.tick(Instant::now(), &mut machine, &mut render, &mut audio, None),
                FrameOutcome::Continue(_)
            ),
            "movie playback must ignore Escape/F4"
        );
        driver.push_action(Action::Quit);
        assert_eq!(
            driver.tick(Instant::now(), &mut machine, &mut render, &mut audio, None),
            FrameOutcome::Finished,
            "window close still exits during movie playback"
        );
    }

    #[test]
    fn interactive_always_throttles_regardless_of_flags() {
        let source = InputSource::Interactive;
        for no_throttle in [false, true] {
            for has_output in [false, true] {
                assert!(
                    should_throttle(&source, &movie_opts(no_throttle, has_output)),
                    "interactive must throttle (no_throttle={no_throttle} has_output={has_output})",
                );
            }
        }
    }

    #[test]
    fn movie_throttles_only_when_throttled_and_not_recording() {
        let source = movie_source();
        assert!(should_throttle(&source, &movie_opts(false, false)));
        assert!(!should_throttle(&source, &movie_opts(true, false)));
        assert!(!should_throttle(&source, &movie_opts(false, true)));
        assert!(!should_throttle(&source, &movie_opts(true, true)));
    }

    fn entry(command: Command, port0: GamepadInput) -> InputLog {
        InputLog::new(command, port0, GamepadInput::default())
    }

    fn a_pressed() -> GamepadInput {
        GamepadInput::new().with_a(true)
    }

    fn b_pressed() -> GamepadInput {
        GamepadInput::new().with_b(true)
    }

    fn movie_of(logs: Vec<InputLog>) -> InputSource {
        InputSource::Movie {
            logs: logs.into_boxed_slice(),
            index: 0,
        }
    }

    fn frame(reset: Option<MovieReset>, port0: GamepadInput) -> Option<MovieFrame> {
        Some(MovieFrame {
            reset,
            port0,
            port1: GamepadInput::default(),
        })
    }

    fn index_of(source: &InputSource) -> usize {
        match source {
            InputSource::Movie { index, .. } => *index,
            InputSource::Interactive => panic!("expected a movie source"),
        }
    }

    /// Mirrors the driver's per-iteration bookkeeping without emulating a
    /// frame: read the frame the iteration plays, then consume exactly one
    /// index.
    fn play(source: &mut InputSource, frames: usize) -> Vec<Option<MovieFrame>> {
        (0..frames)
            .map(|_| {
                let frame = source.movie_frame();
                source.advance();
                frame
            })
            .collect()
    }

    #[test]
    fn soft_reset_entry_then_normal_entry_plays_both_in_order() {
        let mut source = movie_of(vec![
            entry(Command::new().with_soft_reset(true), a_pressed()),
            entry(Command::default(), b_pressed()),
        ]);
        assert_eq!(
            play(&mut source, 2),
            vec![
                frame(Some(MovieReset::Soft), a_pressed()),
                frame(None, b_pressed()),
            ],
        );
        assert_eq!(index_of(&source), 2);
    }

    #[test]
    fn hard_reset_entry_then_normal_entry_plays_both_in_order() {
        let mut source = movie_of(vec![
            entry(Command::new().with_hard_reset(true), a_pressed()),
            entry(Command::default(), b_pressed()),
        ]);
        assert_eq!(
            play(&mut source, 2),
            vec![
                frame(Some(MovieReset::Hard), a_pressed()),
                frame(None, b_pressed()),
            ],
        );
        assert_eq!(index_of(&source), 2);
    }

    #[test]
    fn consecutive_reset_entries_each_play_once_in_order() {
        let mut source = movie_of(vec![
            entry(Command::new().with_soft_reset(true), a_pressed()),
            entry(Command::new().with_hard_reset(true), b_pressed()),
            entry(Command::default(), a_pressed().with_b(true)),
        ]);
        assert_eq!(
            play(&mut source, 3),
            vec![
                frame(Some(MovieReset::Soft), a_pressed()),
                frame(Some(MovieReset::Hard), b_pressed()),
                frame(None, a_pressed().with_b(true)),
            ],
        );
        assert_eq!(index_of(&source), 3);
    }

    #[test]
    fn reset_entry_as_last_entry_ends_movie_after_one_step() {
        let mut source = movie_of(vec![entry(
            Command::new().with_hard_reset(true),
            a_pressed(),
        )]);
        assert_eq!(
            play(&mut source, 1),
            vec![frame(Some(MovieReset::Hard), a_pressed())],
        );
        assert_eq!(index_of(&source), 1);
        assert_eq!(source.movie_frame(), None);
    }

    #[test]
    fn movie_without_reset_entries_plays_each_entry_once() {
        let mut source = movie_of(vec![
            entry(Command::default(), a_pressed()),
            entry(Command::default(), b_pressed()),
            entry(Command::default(), GamepadInput::default()),
        ]);
        assert_eq!(
            play(&mut source, 3),
            vec![
                frame(None, a_pressed()),
                frame(None, b_pressed()),
                frame(None, GamepadInput::default()),
            ],
        );
        assert_eq!(index_of(&source), 3);
    }

    #[test]
    fn interactive_source_has_no_movie_frame_and_advance_is_noop() {
        let mut source = InputSource::Interactive;
        assert!(!source.is_movie());
        assert_eq!(source.movie_frame(), None);
        source.advance();
        assert_eq!(source.movie_frame(), None);
    }

    #[test]
    fn movie_source_starts_at_frame_zero() {
        match movie_source() {
            InputSource::Movie { index, .. } => assert_eq!(index, 0),
            InputSource::Interactive => panic!("expected a movie source"),
        }
    }

    // --- driver tick -------------------------------------------------------

    /// Minimal valid NROM iNES file (mirrors the `run`/`save_state` fixture).
    fn nrom_file() -> INesFile {
        let mut rom = Vec::new();
        rom.extend_from_slice(&[0x4e, 0x45, 0x53, 0x1a, 0x01, 0x01, 0x00, 0x00]);
        rom.extend_from_slice(&[0; 8]);
        let prg_len = 16 * 1024;
        rom.extend_from_slice(&[0x4C, 0x00, 0x80]);
        rom.extend(std::iter::repeat_n(0, prg_len - 3));
        rom.extend(std::iter::repeat_n(0, 8 * 1024));
        INesFile::new(rom).unwrap()
    }

    fn machine() -> NesMachine<EmptyPlugin<NesMcu>> {
        NesMachine::new(&nrom_file(), EmptyPlugin::new())
    }

    fn test_render() -> NesRender {
        NesRender::new(None, 0, 1)
    }

    fn test_audio() -> NesAudioDriver {
        NesAudioDriver::new(None, None, Rc::new(Cell::new(false)), 0)
    }

    #[test]
    fn quit_action_finishes_before_playing_or_advancing() {
        let mut machine = machine();
        let mut render = test_render();
        let mut audio = test_audio();
        let mut driver = FrameDriver::new(
            movie_of(vec![entry(Command::default(), a_pressed())]),
            DriverOptions::interactive(),
            None,
        );
        driver.push_action(Action::Quit);
        assert_eq!(
            driver.tick(Instant::now(), &mut machine, &mut render, &mut audio, None),
            FrameOutcome::Finished
        );
        assert_eq!(machine.frame_no(), 0, "quit must not emulate a frame");
        assert_eq!(index_of(driver.source()), 0, "quit must not consume input");
    }

    #[test]
    fn reset_only_entry_consumes_its_index_without_emulating() {
        let mut machine = machine();
        let mut render = test_render();
        let mut audio = test_audio();
        let mut driver = FrameDriver::new(
            movie_of(vec![entry(
                Command::new().with_soft_reset(true),
                a_pressed(),
            )]),
            DriverOptions::interactive(),
            None,
        );
        let outcome = driver.tick(Instant::now(), &mut machine, &mut render, &mut audio, None);
        assert!(matches!(outcome, FrameOutcome::Continue(_)));
        assert_eq!(machine.frame_no(), 0, "reset entry emulates no frame");
        assert_eq!(
            index_of(driver.source()),
            1,
            "reset entry consumes its index"
        );
    }

    #[test]
    fn interactive_tick_throttles_to_the_ntsc_frame_duration() {
        let mut machine = machine();
        let mut render = test_render();
        let mut audio = test_audio();
        let mut driver =
            FrameDriver::new(InputSource::Interactive, DriverOptions::interactive(), None);
        let start = Instant::now();
        match driver.tick(start, &mut machine, &mut render, &mut audio, None) {
            FrameOutcome::Continue(pacing) => {
                assert!(pacing.throttle);
                assert_eq!(pacing.deadline, start + FRAME_DURATION);
            }
            FrameOutcome::Finished => panic!("interactive tick must continue"),
        }
        assert_eq!(machine.frame_no(), 1);
    }

    #[test]
    fn pacing_deadlines_accumulate_on_the_frame_grid() {
        let mut machine = machine();
        let mut render = test_render();
        let mut audio = test_audio();
        let mut driver =
            FrameDriver::new(InputSource::Interactive, DriverOptions::interactive(), None);
        let start = Instant::now();
        let first = match driver.tick(start, &mut machine, &mut render, &mut audio, None) {
            FrameOutcome::Continue(pacing) => pacing.deadline,
            FrameOutcome::Finished => panic!("interactive tick must continue"),
        };
        // Wake 0.4 ms late: the next deadline stays on the original grid
        // instead of re-anchoring to the late tick.
        let late = start + FRAME_DURATION + Duration::from_micros(400);
        match driver.tick(late, &mut machine, &mut render, &mut audio, None) {
            FrameOutcome::Continue(pacing) => {
                assert_eq!(pacing.deadline, first + FRAME_DURATION);
            }
            FrameOutcome::Finished => panic!("interactive tick must continue"),
        }
    }

    #[test]
    fn pacing_resynchronizes_after_a_long_stall() {
        let mut machine = machine();
        let mut render = test_render();
        let mut audio = test_audio();
        let mut driver =
            FrameDriver::new(InputSource::Interactive, DriverOptions::interactive(), None);
        let start = Instant::now();
        let _ = driver.tick(start, &mut machine, &mut render, &mut audio, None);
        // A 400 ms stall exceeds MAX_LAG: resync to now + one frame.
        let stalled = start + Duration::from_millis(400);
        match driver.tick(stalled, &mut machine, &mut render, &mut audio, None) {
            FrameOutcome::Continue(pacing) => {
                assert_eq!(pacing.deadline, stalled + FRAME_DURATION);
            }
            FrameOutcome::Finished => panic!("interactive tick must continue"),
        }
    }

    #[test]
    fn pacer_bounds_catch_up_and_resyncs_after_max_lag() {
        let mut pacer = FramePacer::new();
        let t0 = Instant::now();
        assert_eq!(pacer.deadline(t0, true), t0 + FRAME_DURATION);
        // One frame late for MAX_CATCH_UP ticks: keep advancing the grid.
        let mut now = t0 + FRAME_DURATION * 2 + Duration::from_millis(1);
        for _ in 0..MAX_CATCH_UP {
            let deadline = pacer.deadline(now, true);
            assert_ne!(deadline, now + FRAME_DURATION, "still replaying grid");
            now += FRAME_DURATION;
        }
        // The next late tick exceeds MAX_CATCH_UP and resynchronizes.
        assert_eq!(pacer.deadline(now, true), now + FRAME_DURATION);
        // A stall beyond MAX_LAG also resynchronizes.
        let scheduled = now + FRAME_DURATION;
        let stalled = scheduled + MAX_LAG + Duration::from_millis(1);
        assert_eq!(pacer.deadline(stalled, true), stalled + FRAME_DURATION);
        // Unthrottled resets the grid; re-throttling starts at now.
        let resumed = stalled + Duration::from_secs(1);
        assert_eq!(pacer.deadline(resumed, false), resumed);
        assert_eq!(
            pacer.deadline(resumed + Duration::from_millis(5), true),
            resumed + Duration::from_millis(5) + FRAME_DURATION
        );
    }

    #[test]
    fn movie_tick_skips_throttle_when_unthrottled() {
        let mut machine = machine();
        let mut render = test_render();
        let mut audio = test_audio();
        let mut driver = FrameDriver::new(
            movie_of(vec![entry(Command::default(), a_pressed())]),
            movie_opts(true, false),
            None,
        );
        match driver.tick(Instant::now(), &mut machine, &mut render, &mut audio, None) {
            FrameOutcome::Continue(pacing) => assert!(!pacing.throttle),
            FrameOutcome::Finished => panic!("first movie frame must continue"),
        }
    }

    #[test]
    fn trim_after_ends_the_loop_at_the_absolute_frame() {
        let mut machine = machine();
        let mut render = test_render();
        let mut audio = test_audio();
        let mut driver = FrameDriver::new(
            InputSource::Interactive,
            DriverOptions {
                trim_after: 2,
                ..DriverOptions::interactive()
            },
            None,
        );
        let mut tick = |driver: &mut FrameDriver, machine: &mut _| {
            driver.tick(Instant::now(), machine, &mut render, &mut audio, None)
        };
        assert!(matches!(
            tick(&mut driver, &mut machine),
            FrameOutcome::Continue(_)
        ));
        assert_eq!(
            tick(&mut driver, &mut machine),
            FrameOutcome::Finished,
            "frame 2 hits the trim limit"
        );
        assert_eq!(machine.frame_no(), 2);
    }

    #[test]
    fn end_of_movie_counts_down_extra_frames_then_finishes() {
        let mut machine = machine();
        let mut render = test_render();
        let mut audio = test_audio();
        let mut driver = FrameDriver::new(
            movie_of(vec![entry(Command::default(), a_pressed())]),
            DriverOptions {
                extra_frames: 1,
                ..movie_opts(false, false)
            },
            None,
        );
        let mut tick = |driver: &mut FrameDriver, machine: &mut _| {
            driver.tick(Instant::now(), machine, &mut render, &mut audio, None)
        };
        // Frame 1 plays the only movie entry.
        assert!(matches!(
            tick(&mut driver, &mut machine),
            FrameOutcome::Continue(_)
        ));
        // Frame 2 is past the end: one extra frame is consumed.
        assert!(matches!(
            tick(&mut driver, &mut machine),
            FrameOutcome::Continue(_)
        ));
        // Frame 3 is past the end with the countdown exhausted.
        assert_eq!(tick(&mut driver, &mut machine), FrameOutcome::Finished);
    }

    /// A movie run through the wgpu sink: every played frame reaches the
    /// window mailbox as the clean 1x picture and the recording as the Nx
    /// upscale with the record-only overlay, then end of movie finishes.
    #[cfg(any(feature = "wgpu", feature = "wayland"))]
    #[test]
    fn movie_playback_feeds_clean_window_frames_and_overlaid_recording_to_the_end() {
        use crate::presentation::{record_dims, upscale_into};
        use std::{cell::RefCell, sync::mpsc};

        let mut machine = machine();
        let sink = Rc::new(RefCell::new(None));
        let (tx, rx) = mpsc::channel();
        let mut render = NesRender::new(Some(tx), 0, 4);
        render.set_window_frame_sink(sink.clone());
        render.set_overlay_enabled(true);
        let mut audio = test_audio();
        let mut driver = FrameDriver::new(
            movie_of(vec![
                entry(Command::default(), a_pressed()),
                entry(Command::default(), b_pressed()),
            ]),
            DriverOptions {
                extra_frames: 0,
                ..movie_opts(false, true)
            },
            None,
        );
        let (rw, rh) = record_dims(4);
        for _ in 0..2 {
            assert!(matches!(
                driver.tick(Instant::now(), &mut machine, &mut render, &mut audio, None),
                FrameOutcome::Continue(_)
            ));
            let mailbox = sink.borrow().clone().expect("wgpu frame present");
            assert_eq!(
                mailbox.len(),
                256 * 240 * 4,
                "window gets the logical 1x frame"
            );
            let recorded = rx.try_recv().expect("recording frame sent");
            assert_eq!(recorded.len(), rw * rh * 4, "recording gets the Nx frame");
            let mut clean = vec![0u8; rw * rh * 4];
            upscale_into(&mailbox, &mut clean, 4);
            assert_ne!(recorded, clean, "overlay stays record-only");
        }
        assert_eq!(
            driver.tick(Instant::now(), &mut machine, &mut render, &mut audio, None),
            FrameOutcome::Finished,
            "the movie ends after its entries and extra frames"
        );
    }
}
