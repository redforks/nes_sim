//! Unified SDL driver factory (ticket #121).
//!
//! Merges the SDL halves of the interactive `run` driver setup
//! (windowed/interactive-only) and the pre-merge movie-playback driver setup
//! (windowed/windowless x movie) into a single factory. Both callers share one `AudioSpecDesired`
//! construction and one window/canvas branch; only the [`WindowSpec`] (title
//! and size) and the `no_window` flag differ.
//!
//! Recording is handled by the unified types themselves (`NesRender`'s video
//! transmitter and `NesAudioDriver`'s audio transmitter, each with its
//! fast-forward flag and trim policy). The unified render type lives in
//! `super::render` (#122); the unified audio type lives in `super`.

use super::{AUDIO_CHUNK_SAMPLES, AUDIO_SAMPLE_RATE, NesAudioDriver};
use anyhow::Result;
use sdl2::{Sdl, audio::AudioSpecDesired, render::Canvas, video::Window};
use std::{cell::Cell, rc::Rc, sync::mpsc};

/// Window title and size for one SDL consumer.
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

/// Open the shared SDL audio queue and, unless `no_window`, the window canvas.
///
/// Returns the canvas (`None` when windowless) plus the unified audio driver.
/// Titles, sizes and the windowless-`None` canvas behavior are preserved verbatim
/// from the two merged constructors. Pass `audio_tx = None` and
/// `trim_frames = 0` for interactive mode; movie playback passes its channel
/// and trim count. The `ff_skip` flag is shared with `FastForwardState`.
pub fn create_sdl_drivers(
    sdl_context: &Sdl,
    window: &WindowSpec,
    no_window: bool,
    want_audio: bool,
    audio_tx: Option<mpsc::Sender<Vec<u8>>>,
    ff_skip: Rc<Cell<bool>>,
    trim_frames: u32,
) -> Result<(Option<Canvas<Window>>, NesAudioDriver)> {
    let audio_queue = if want_audio {
        let audio_subsystem = sdl_context.audio().map_err(|e| anyhow::anyhow!(e))?;
        let audio_spec = AudioSpecDesired {
            freq: Some(AUDIO_SAMPLE_RATE),
            channels: Some(1),
            samples: Some(AUDIO_CHUNK_SAMPLES as u16),
        };
        let audio_queue = audio_subsystem
            .open_queue::<f32, _>(None, &audio_spec)
            .map_err(|e| anyhow::anyhow!(e))?;
        audio_queue.resume();
        Some(audio_queue)
    } else {
        None
    };
    let audio_driver = NesAudioDriver::new(audio_queue, audio_tx, ff_skip, trim_frames);

    let canvas = if !no_window {
        let video_subsystem = sdl_context.video().map_err(|e| anyhow::anyhow!(e))?;
        let window = video_subsystem
            .window(window.title, window.width, window.height)
            .position_centered()
            .build()
            .map_err(|e| anyhow::anyhow!(e))?;
        Some(
            window
                .into_canvas()
                .build()
                .map_err(|e| anyhow::anyhow!(e))?,
        )
    } else {
        None
    };

    Ok((canvas, audio_driver))
}

#[cfg(test)]
mod tests {
    use super::{INTERACTIVE_TITLE, PLAYBACK_TITLE, interactive_window, playback_window};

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
