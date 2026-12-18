//! Host-window description and the CLI video sink choice.
//!
//! The window spec and the frame mailbox are only consumed by windowed front
//! ends, so builds without one allow them to stay unused.
#![cfg_attr(not(any(feature = "wgpu", feature = "wayland")), allow(dead_code))]

use crate::terminal::TerminalVideo;
use std::{cell::RefCell, rc::Rc};

/// One-slot frame mailbox between the shared render path and a windowed
/// presenter: the renderer copies the logical 1x RGBA frame in, and the winit
/// front end reads it after each driver tick. The buffer is reused across
/// frames.
pub(crate) type FrameMailbox = Rc<RefCell<Option<Vec<u8>>>>;

/// Window title and size for one windowed consumer.
/// Size follows `--zoom N`: `256*N x 240*N`.
pub struct WindowSpec {
    pub title: &'static str,
    pub width: u32,
    pub height: u32,
}

/// Build a window for `--zoom N` (1-8): `256*N x 240*N`.
pub fn window_for_zoom(title: &'static str, zoom: u8) -> WindowSpec {
    let z = zoom as u32;
    WindowSpec {
        title,
        width: 256 * z,
        height: 240 * z,
    }
}

/// Interactive `run` window title (size follows `--zoom`).
pub const INTERACTIVE_TITLE: &str =
    "NES Simulator - Arrows move, Z/X A/B, Space Select, Enter Start";
/// Movie playback window title (size follows `--zoom`).
pub const PLAYBACK_TITLE: &str = "NES Simulator - Movie Playback";

/// Interactive window at `--zoom N`.
pub fn interactive_window(zoom: u8) -> WindowSpec {
    window_for_zoom(INTERACTIVE_TITLE, zoom)
}

/// Movie playback window at `--zoom N`.
pub fn playback_window(zoom: u8) -> WindowSpec {
    window_for_zoom(PLAYBACK_TITLE, zoom)
}

/// CLI video sink. Single source for `--video-out`.
#[derive(clap::ValueEnum, Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum VideoOut {
    /// wgpu window owned by winit (requires the `wgpu` feature).
    #[default]
    Wgpu,
    /// winit window presenting 1x shm frames, scaled by the compositor
    /// through wp_viewporter (requires the `wayland` feature).
    Wayland,
    /// Sixel escape sequences on stdout.
    Sixel,
    /// Kitty graphics protocol on stdout.
    Kitty,
    /// No video output. Still renders frames host-side; nothing is shown.
    None,
}

impl VideoOut {
    pub fn terminal(self) -> Option<TerminalVideo> {
        match self {
            VideoOut::Wgpu => None,
            VideoOut::Wayland => None,
            VideoOut::Sixel => Some(TerminalVideo::Sixel),
            VideoOut::Kitty => Some(TerminalVideo::Kitty),
            VideoOut::None => None,
        }
    }

    /// True for the sinks that own a window (`Wgpu`, `Wayland`) and therefore
    /// exit through it. Windowless sinks (`Sixel`, `Kitty`, `None`) instead
    /// warn that there is no keyboard input and rely on the Ctrl-C flag.
    pub fn has_window(self) -> bool {
        matches!(self, VideoOut::Wgpu | VideoOut::Wayland)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn interactive_window_spec_preserves_run_title_and_size() {
        let w = interactive_window(2);
        assert_eq!(
            w.title,
            "NES Simulator - Arrows move, Z/X A/B, Space Select, Enter Start"
        );
        assert_eq!(w.title, INTERACTIVE_TITLE);
        assert_eq!(w.width, 512);
        assert_eq!(w.height, 480);
    }

    #[test]
    fn playback_window_spec_preserves_movie_title_and_size() {
        let w = playback_window(4);
        assert_eq!(w.title, "NES Simulator - Movie Playback");
        assert_eq!(w.title, PLAYBACK_TITLE);
        assert_eq!(w.width, 1024);
        assert_eq!(w.height, 960);
    }

    #[test]
    fn zoom_windows_scale_linearly() {
        let w1 = interactive_window(1);
        assert_eq!((w1.width, w1.height), (256, 240));
        let w2 = interactive_window(2);
        assert_eq!((w2.width, w2.height), (512, 480));
        assert_eq!(w2.title, INTERACTIVE_TITLE);
        let w8 = playback_window(8);
        assert_eq!((w8.width, w8.height), (2048, 1920));
        assert_eq!(w8.title, PLAYBACK_TITLE);
    }

    #[test]
    fn wgpu_is_the_default_and_a_windowed_sink() {
        assert_eq!(VideoOut::default(), VideoOut::Wgpu);
        assert_eq!(VideoOut::Wgpu.terminal(), None);
        assert!(VideoOut::Wgpu.has_window());
        assert_eq!(VideoOut::Wayland.terminal(), None);
        assert!(VideoOut::Wayland.has_window());
    }

    #[test]
    fn windowless_sinks_do_not_own_a_window() {
        // The no-keyboard warning and the Ctrl-C shutdown flag both follow
        // this one predicate, so the matrix cannot drift between them.
        for (video, has_window) in [
            (VideoOut::Wgpu, true),
            (VideoOut::Wayland, true),
            (VideoOut::Sixel, false),
            (VideoOut::Kitty, false),
            (VideoOut::None, false),
        ] {
            assert_eq!(video.has_window(), has_window, "{video:?}");
        }
    }
}
