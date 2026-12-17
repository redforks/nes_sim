#[cfg(feature = "sdl")]
pub mod drivers;
pub mod event_loop;
pub mod presentation;
#[cfg(feature = "sdl")]
pub mod presenter;
pub mod render;

pub use crate::terminal::TerminalVideo;
#[cfg(feature = "sdl")]
pub use drivers::create_sdl_video;

use crate::audio::AudioOut;

/// Window title and size for one SDL consumer.
/// Size follows `--zoom N`: `256*N x 240*N`.
/// SDL-free so headless (`--no-default-features`) builds keep window specs.
#[cfg_attr(not(feature = "sdl"), allow(dead_code))]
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

/// SDL canvas handle: real canvas with `sdl`, unit without.
#[cfg(feature = "sdl")]
pub(crate) type SdlCanvas = sdl2::render::Canvas<sdl2::video::Window>;
#[cfg(not(feature = "sdl"))]
pub(crate) type SdlCanvas = ();
/// SDL context handle: real `Sdl` with `sdl`, unit without.
#[cfg(feature = "sdl")]
pub(crate) type SdlContext = sdl2::Sdl;
#[cfg(not(feature = "sdl"))]
pub(crate) type SdlContext = ();

/// CLI video sink. Single source for `--video-out`.
#[derive(clap::ValueEnum, Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum VideoOut {
    /// SDL2 window (current behavior).
    #[default]
    Sdl,
    /// wgpu window owned by winit (requires the `wgpu` feature).
    Wgpu,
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
            VideoOut::Sdl | VideoOut::Wgpu => None,
            VideoOut::Sixel => Some(TerminalVideo::Sixel),
            VideoOut::Kitty => Some(TerminalVideo::Kitty),
            VideoOut::None => None,
        }
    }

    /// True for the sinks that own a window (`Sdl`, `Wgpu`) and therefore
    /// exit through it. Windowless sinks (`Sixel`, `Kitty`, `None`) instead
    /// warn that there is no keyboard input and rely on the Ctrl-C flag.
    pub fn has_window(self) -> bool {
        matches!(self, VideoOut::Sdl | VideoOut::Wgpu)
    }
}

/// SDL subsystems one run needs, decided purely from the CLI sinks.
///
/// Video is needed only by the SDL window sink; audio only by the SDL audio
/// queue. `--video-out wgpu` needs no SDL video, and with a `cpal` or `none`
/// audio sink it needs no SDL at all.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct SdlSubsystems {
    pub video: bool,
    pub audio: bool,
}

impl SdlSubsystems {
    pub fn for_sinks(video_out: VideoOut, audio_out: AudioOut) -> Self {
        Self {
            video: matches!(video_out, VideoOut::Sdl),
            audio: matches!(audio_out, AudioOut::Sdl),
        }
    }

    /// True when the run needs the SDL library initialized at all.
    pub fn any(self) -> bool {
        self.video || self.audio
    }
}
/// Needed by the binary (`crate::sdl::NesRender` et al.); unused in the lib
/// surface, which only exposes encoders/upscale to benches.
#[allow(unused_imports)]
pub(crate) use event_loop::{LoopInputs, run_event_loop};
#[allow(unused_imports)]
pub(crate) use render::NesRender;

#[cfg(feature = "sdl")]
use nes_core::nes::controller::Button;
#[cfg(feature = "sdl")]
use sdl2::keyboard::Keycode;

/// Re-export sdl2 so downstream crates can use its types without a direct dependency.
#[cfg(feature = "sdl")]
pub use sdl2;

#[cfg(feature = "sdl")]
pub fn map_keycode_to_button(keycode: Keycode) -> Option<Button> {
    pad_key_for_keycode(keycode).map(crate::pad_key::PadKey::button)
}

/// SDL key names to the shared pad keys; the button table lives in
/// [`crate::pad_key`] so the winit mapping cannot drift from this one.
#[cfg(feature = "sdl")]
fn pad_key_for_keycode(keycode: Keycode) -> Option<crate::pad_key::PadKey> {
    use crate::pad_key::PadKey;
    match keycode {
        Keycode::Z | Keycode::M => Some(PadKey::A),
        Keycode::X | Keycode::W => Some(PadKey::B),
        Keycode::Space => Some(PadKey::Select),
        Keycode::Return => Some(PadKey::Start),
        Keycode::Up | Keycode::E => Some(PadKey::Up),
        Keycode::Down | Keycode::J => Some(PadKey::Down),
        Keycode::Left | Keycode::Q => Some(PadKey::Left),
        Keycode::Right | Keycode::K => Some(PadKey::Right),
        _ => None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// SDL chunks at the shared desktop cadence: the chunk size the queue
    /// threshold derives from is the 1024-sample playback cadence, so a
    /// change here must be a deliberate cross-sink decision. The rate
    /// itself stays at the `Apu::SAMPLE_RATE` associated path (#142).
    #[test]
    fn wgpu_is_a_windowed_sink_like_sdl() {
        assert_eq!(VideoOut::Wgpu.terminal(), None);
        assert_eq!(VideoOut::Sdl.terminal(), None);
    }

    #[test]
    fn windowed_sinks_own_a_window_and_windowless_sinks_do_not() {
        // The no-keyboard warning and the Ctrl-C shutdown flag both follow
        // this one predicate, so the matrix cannot drift between them.
        for (video, has_window) in [
            (VideoOut::Sdl, true),
            (VideoOut::Wgpu, true),
            (VideoOut::Sixel, false),
            (VideoOut::Kitty, false),
            (VideoOut::None, false),
        ] {
            assert_eq!(video.has_window(), has_window, "{video:?}");
        }
    }

    #[test]
    fn sdl_subsystems_follow_video_and_audio_independently() {
        use AudioOut::{Cpal as AudioCpal, None as AudioNone, Sdl as AudioSdl};
        use VideoOut::{Kitty, None as VideoNone, Sdl, Sixel, Wgpu};
        let cases = [
            (
                Sdl,
                AudioSdl,
                SdlSubsystems {
                    video: true,
                    audio: true,
                },
            ),
            (
                Sdl,
                AudioNone,
                SdlSubsystems {
                    video: true,
                    audio: false,
                },
            ),
            (
                Wgpu,
                AudioSdl,
                SdlSubsystems {
                    video: false,
                    audio: true,
                },
            ),
            (
                Wgpu,
                AudioNone,
                SdlSubsystems {
                    video: false,
                    audio: false,
                },
            ),
            (
                Wgpu,
                AudioCpal,
                SdlSubsystems {
                    video: false,
                    audio: false,
                },
            ),
            (
                Sixel,
                AudioSdl,
                SdlSubsystems {
                    video: false,
                    audio: true,
                },
            ),
            (
                Kitty,
                AudioNone,
                SdlSubsystems {
                    video: false,
                    audio: false,
                },
            ),
            (
                VideoNone,
                AudioNone,
                SdlSubsystems {
                    video: false,
                    audio: false,
                },
            ),
        ];
        for (video, audio, expected) in cases {
            let needs = SdlSubsystems::for_sinks(video, audio);
            assert_eq!(needs, expected, "{video:?} + {audio:?}");
            assert_eq!(
                needs.any(),
                expected.video || expected.audio,
                "{video:?} + {audio:?}"
            );
        }
    }

    #[test]
    fn wgpu_video_needs_only_audio_from_sdl() {
        // SDL audio stays independent of video: wgpu video initializes no SDL
        // video, and with audio none it initializes no SDL at all.
        assert_eq!(
            SdlSubsystems::for_sinks(VideoOut::Wgpu, AudioOut::Sdl),
            SdlSubsystems {
                video: false,
                audio: true
            }
        );
        assert!(!SdlSubsystems::for_sinks(VideoOut::Wgpu, AudioOut::None).any());
    }
}
