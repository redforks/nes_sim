#[cfg(feature = "sdl")]
pub mod drivers;
pub mod event_loop;
pub mod presentation;
#[cfg(feature = "sdl")]
pub mod presenter;
pub mod render;

pub use crate::terminal::TerminalVideo;
#[cfg(feature = "sdl")]
pub use drivers::create_sdl_drivers;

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
/// SDL audio queue handle: real queue with `sdl`, unit without.
#[cfg(feature = "sdl")]
pub(crate) type AudioQueueHandle = sdl2::audio::AudioQueue<f32>;
#[cfg(not(feature = "sdl"))]
pub(crate) type AudioQueueHandle = ();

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

/// CLI audio sink. Single source for `--audio-out`.
#[derive(clap::ValueEnum, Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum AudioOut {
    /// SDL2 audio queue (current behavior).
    #[default]
    Sdl,
    /// No live audio. `--output` recording keeps its track.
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
/// queue. `--video-out wgpu` needs no SDL video, and with `--audio-out none`
/// it needs no SDL at all.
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

use nes_core::audio_chunk::ChunkedAudioPush;
#[cfg(feature = "sdl")]
use nes_core::nes::controller::Button;
#[cfg(feature = "sdl")]
use sdl2::keyboard::Keycode;
use std::{cell::Cell, rc::Rc, sync::mpsc};

/// Re-export sdl2 so downstream crates can use its types without a direct dependency.
#[cfg(feature = "sdl")]
pub use sdl2;

#[cfg_attr(not(feature = "sdl"), allow(dead_code))]
pub const AUDIO_SAMPLE_RATE: i32 = nes_core::nes::apu::Apu::SAMPLE_RATE as i32;
/// Re-exported so queue sizing (`drivers.rs`) and thresholds name one cadence.
#[cfg_attr(not(feature = "sdl"), allow(unused_imports))]
pub use nes_core::audio_chunk::AUDIO_CHUNK_SAMPLES;
#[cfg_attr(not(feature = "sdl"), allow(dead_code))]
const AUDIO_MAX_QUEUED_BYTES: u32 = (AUDIO_SAMPLE_RATE as u32) * 4 / 2;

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

/// Unified audio driver: SDL playback runs unless built without a queue
/// (`--audio-out none`); recording into `audio_tx` is gated by `Option`
/// exactly like `NesRender::video_tx`. A `None` queue skips the SDL audio
/// subsystem entirely so audio-less servers never fail on open, while the
/// `--output` ffmpeg track keeps flowing through `sample_buf`/`send_policy`.
/// Interactive mode passes `audio_tx = None`, movie mode passes its channel.
/// The fast-forward skip flag is shared with `FastForwardState` via `Rc`
/// because `NesMachine` exposes `render_mut()` but no `audio_mut()`.
#[cfg_attr(not(feature = "sdl"), allow(dead_code))]
pub struct NesAudioDriver {
    #[cfg_attr(not(feature = "sdl"), allow(dead_code))]
    queue: Option<AudioQueueHandle>,
    #[cfg_attr(not(feature = "sdl"), allow(dead_code))]
    chunker: ChunkedAudioPush,
    audio_tx: Option<mpsc::Sender<Vec<u8>>>,
    sample_buf: Vec<f32>,
    ff_skip: Rc<Cell<bool>>,
    send_policy: crate::recording_send::RecordingSendPolicy,
}

impl NesAudioDriver {
    pub fn new(
        queue: Option<AudioQueueHandle>,
        audio_tx: Option<mpsc::Sender<Vec<u8>>>,
        ff_skip: Rc<Cell<bool>>,
        trim_frames: u32,
    ) -> Self {
        Self {
            queue,
            chunker: ChunkedAudioPush::new(),
            audio_tx,
            sample_buf: Vec::new(),
            ff_skip,
            send_policy: crate::recording_send::RecordingSendPolicy::new(trim_frames),
        }
    }
}

/// Queue one chunk unless the SDL queue is over the pressure threshold
/// (the old `try_flush` clear-on-full, applied at the shared chunk
/// boundary instead of a hand-rolled loop).
#[cfg(feature = "sdl")]
fn emit_chunk(queue: &AudioQueueHandle, chunk: &[f32]) {
    if queue.size() >= AUDIO_MAX_QUEUED_BYTES {
        return;
    }
    queue
        .queue_audio(chunk)
        .expect("failed to queue SDL audio samples");
}

impl NesAudioDriver {
    pub fn push_samples(&mut self, samples: &[f32]) {
        #[cfg(feature = "sdl")]
        if self.queue.is_some() {
            // Borrow once: queue outlives the closure call.
            let queue = self.queue.as_ref().expect("checked above");
            self.chunker.push(samples, |chunk| emit_chunk(queue, chunk));
        }
        if self.audio_tx.is_some() {
            self.sample_buf.extend_from_slice(samples);
        }
    }

    pub fn flush_frame(&mut self) {
        #[cfg(feature = "sdl")]
        if self.queue.is_some() {
            let queue = self.queue.as_ref().expect("checked above");
            self.chunker.flush(|chunk| emit_chunk(queue, chunk));
        }
        let send_audio = self.send_policy.should_send(self.ff_skip.get());
        if let Some(ref tx) = self.audio_tx {
            if !self.sample_buf.is_empty() && send_audio {
                let bytes: Vec<u8> = self
                    .sample_buf
                    .iter()
                    .flat_map(|s| s.to_le_bytes())
                    .collect();
                let _ = tx.send(bytes);
            }
            self.sample_buf.clear();
        }
    }
}

/// The driver-facing audio operations, forwarded to the inherent methods so
/// `FrameDriver` depends on the trait, not on this type.
impl crate::frame_driver::AudioSink for NesAudioDriver {
    fn push_samples(&mut self, samples: &[f32]) {
        NesAudioDriver::push_samples(self, samples);
    }

    fn flush_frame(&mut self) {
        NesAudioDriver::flush_frame(self);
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
        use AudioOut::{None as AudioNone, Sdl as AudioSdl};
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

    #[test]
    fn sdl_chunks_at_the_shared_desktop_cadence() {
        assert_eq!(AUDIO_CHUNK_SAMPLES, 1024);
        assert_eq!(
            AUDIO_SAMPLE_RATE,
            nes_core::nes::apu::Apu::SAMPLE_RATE as i32
        );
        assert_eq!(
            AUDIO_MAX_QUEUED_BYTES,
            (AUDIO_SAMPLE_RATE as u32) * 4 / 2,
            "queue-pressure threshold stays a half-second of mono f32 audio"
        );
    }
}
