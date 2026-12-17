//! SDL video driver factory.
//!
//! Opens the SDL window canvas for the SDL video sink; live audio is created
//! independently by `crate::audio::create_audio_driver`, and recording is
//! handled by the unified `NesRender`/`NesAudioDriver` types themselves.

use super::WindowSpec;
use anyhow::Result;
use sdl2::{Sdl, render::Canvas, video::Window};

/// Open the SDL window canvas unless `no_window`.
///
/// Titles and sizes come from the [`WindowSpec`]; a windowless run (terminal
/// or no video sink) passes `no_window` and gets `None`.
pub fn create_sdl_video(
    sdl_context: &Sdl,
    window: &WindowSpec,
    no_window: bool,
) -> Result<Option<Canvas<Window>>> {
    if no_window {
        return Ok(None);
    }
    let video_subsystem = sdl_context.video().map_err(|e| anyhow::anyhow!(e))?;
    let window = video_subsystem
        .window(window.title, window.width, window.height)
        .position_centered()
        .build()
        .map_err(|e| anyhow::anyhow!(e))?;
    Ok(Some(
        window
            .into_canvas()
            .build()
            .map_err(|e| anyhow::anyhow!(e))?,
    ))
}

#[cfg(test)]
mod tests {
    use super::super::{INTERACTIVE_TITLE, PLAYBACK_TITLE, interactive_window, playback_window};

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
}
