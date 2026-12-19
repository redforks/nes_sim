# cpal audio sink beside the SDL queue

## Status

accepted; the SDL audio queue and SDL default are superseded by [0029](0029-remove-sdl-front-end.md); the cpal sink and per-frame chunker moved to `nes_audio` (see [0034](0034-shared-nes-audio-crate-and-gui-live-audio.md))

## Context

`--audio-out` offered only `sdl` and `none`, so every run with live sound initialized SDL even when the window came from wgpu or no window existed at all. cpal is a low-level cross-platform audio library that opens the platform's output device directly (ALSA on Linux, CoreAudio on macOS, WASAPI on Windows) with a callback-pull API: the device asks for interleaved samples on its own thread.

## Decision

- `--audio-out` gains `cpal` beside `sdl` and `none`; `sdl` stays the default, so existing behavior does not change.
- `cpal` is an optional dependency behind a default-on `cpal` Cargo feature, mirroring `sdl`/`wgpu`: the value always parses, and a build without the feature rejects it at runtime with a rebuild hint.
- Audio driver creation is split from SDL video creation (`create_audio_driver` vs `create_sdl_video`). `NesAudioDriver` owns one boxed `LiveAudio` sink (SDL queue or cpal stream) plus the shared chunker and recording sender, so both backends keep the same 1024-sample cadence, half-second pressure budget and `--output` track.
- The cpal sink prefers a 44100 Hz device config (f32, then i16/u16, then fewest channels); when the device only offers another rate it takes the default config and linearly resamples. Mono is duplicated across the device's channels and converted to its sample format. A missing device or stream failure is a hard error.
- Emulation-thread samples reach the callback through a bounded `sync_channel` of 1024-sample chunks (half a second). A full channel drops the newest chunk, like the SDL queue pressure policy; an empty one fills silence.

## Considered Options

- **Replace SDL audio with cpal outright.** Rejected for now: it changes the default behavior of every run; the additive change is smoke-tested first.
- **Non-default `cpal` feature.** Rejected: `--audio-out cpal` should work in a default build, as `--video-out wgpu` does; no-feature builds still fail with a clear hint.
- **`ringbuf` or a hand-rolled atomic ring.** Rejected: the bounded std channel needs no new dependency and no unsafe; the callback's lock is only taken at chunk granularity, like the SDL queue.
- **Demand 44100 Hz mono f32.** Rejected: many devices default to 48 kHz stereo; a linear resample and channel duplication keep them working.
- **Warn and mute when the device cannot open.** Rejected: an explicit `--audio-out cpal` should fail like the SDL queue open does.

## Consequences

- `--video-out wgpu --audio-out cpal` runs with no SDL at all, including a `--no-default-features --features wgpu,cpal` build.
- The default Linux build now also needs ALSA development headers (`libasound2-dev` or equivalent) for cpal.
- The realtime callback path (device open, stream lifetime) stays manually smoke-tested; config choice, resampling, channel fill and buffering are unit-tested.
