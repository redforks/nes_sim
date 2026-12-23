# NES Audio

Shared live audio output for the desktop front ends. Read this file when touching the sink seam, the per-frame chunker, or the cpal backend.

## Source Layout

- `src/lib.rs` - `LiveAudio` sink trait, `AudioOutput` (the chunker plus one sink), the default sample-rate constant and the chunk-size re-export.
- `src/cpal_sink.rs` - `CpalAudioSink`: device/config choice, the bounded chunk channel, mono or interleaved-stereo input to device conversion, resampling and queue pressure. Compiled only with the `cpal` feature.

## cpal Feature

`cpal` is optional and on by default (`default = ["cpal"]`), so `cargo test -p nes_audio` runs the sink tests. Without it the trait and the chunker still compile; the sink and its device code are left out. `nescli` disables the default features and forwards its own `cpal` feature; `nes_gui` enables it.

## Key Contracts

- `LiveAudio` is the seam: `AudioOutput` sees only `push(&[f32])`, `push_stereo(&[f32])`, `set_muted(bool)`, `set_stereo_width(f32)` and `discard()`, so chunking stays backend-independent and a fake sink can test it. `push_stereo` carries interleaved left/right frames; its default folds each pair to `(L+R)/2` and feeds `push`, while the cpal sink overrides it. Both setters default to a no-op; the cpal sink overrides them. `discard` drops audio already queued without reopening the stream, defaults to a no-op for sinks without a queue, leaves mute and Stereo Width untouched, and later pushes play normally; the cpal sink tags each queued chunk with a discard generation so only audio from before the discard is dropped.
- `AudioOutput::push_stereo_samples` / `flush_stereo_frame` are the stereo twin of `push_samples` / `flush_frame`: the stereo chunker stages whole left/right frames only and emits chunks of `AUDIO_STEREO_CHUNK_SAMPLES` (1024 frames), so a pair is never split.
- `AudioOutput::push_samples` feeds one frame's mono samples at the sink's input rate; `flush_frame` releases the staged partial tail at frame end. Front ends call both each frame (see `nes_core/AGENTS.md` drain contract).
- Queue policy (half-second bounded channel sized from the opened Device Sample Rate, drop the newest chunk on pressure, silence on underrun, preferred Device Sample Rate and linear resampling) lives in the cpal sink; the rationale is ADR-0028 and ADR-0034.
- The Stereo Widener runs in the cpal callback, after resampling, so its 4 ms delay and 400 Hz one-pole high-pass are computed from the device sample rate. This crate is the single source of the width setting's bounds (`MIN_STEREO_WIDTH`, `MAX_STEREO_WIDTH`), its `DEFAULT_STEREO_WIDTH` and `clamp_stereo_width`; the GUI imports them instead of redefining literals. A non-finite width collapses to zero, so it never widens. The sink itself starts at width 0 so front ends that never set a width keep the plain mono duplication. Width 0 is bit-identical to that duplication for in-range input on a stereo device.
- Widener channel mapping: one channel bypasses the widener (clamped mono sample), two or more channels fill the first pair with L/R and leave the rest silent, and every written channel is clamped to `-1.0..=1.0`. Muted frames still drain the feeder and advance the widener state, but write zero. The delay line is allocated when the stream is built, never in the callback.
- Every opener takes the caller's `preferred_rate`: it is both the rate the queued samples are produced at (the APU Sample Rate) and the Device Sample Rate the config choice tries first. `CpalAudioSink::open` keeps the mono-preferring `preferred_config` choice, while `open_stereo` (Stereo Widener) asks for an explicit two-channel config -- the preferred rate when the device offers it, otherwise the device default only if that default is two-channel -- and fails rather than opening a mono stream. `open_stereo_mix` (Stereo APU Mix) accepts a one- or two-channel config (two preferred, one folds `(L+R)/2`), makes the queue carry interleaved left/right frames and bypasses the widener. When the device does not offer the preferred rate, the existing fallback applies and the feeder resamples linearly from the preferred rate to the opened rate. `nescli` passes `AUDIO_SAMPLE_RATE` (44.1 kHz) and behaves as before; `nes_gui` passes its persisted APU Sample Rate. A failed reopen in the GUI keeps the old stream and reverts the toggle.
- cpal stream errors are reported through the `log` facade (`log` is a normal, non-optional dependency), per ADR-0045.

## Tests

```bash
cargo test -p nes_audio                       # chunker + cpal sink tests
cargo check -p nes_audio --no-default-features # no-cpal build
```

The real device path (open, stream lifetime) stays manually smoke-tested.
