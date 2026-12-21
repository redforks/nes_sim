# NES Audio

Shared live audio output for the desktop front ends. Read this file when touching the sink seam, the per-frame chunker, or the cpal backend.

## Source Layout

- `src/lib.rs` - `LiveAudio` sink trait, `AudioOutput` (the chunker plus one sink), the shared sample-rate constant and the chunk-size re-export.
- `src/cpal_sink.rs` - `CpalAudioSink`: device/config choice, the bounded chunk channel, mono-to-device conversion, resampling and queue pressure. Compiled only with the `cpal` feature.

## cpal Feature

`cpal` is optional and on by default (`default = ["cpal"]`), so `cargo test -p nes_audio` runs the sink tests. Without it the trait and the chunker still compile; the sink and its device code are left out. `nescli` disables the default features and forwards its own `cpal` feature; `nes_gui` enables it.

## Key Contracts

- `LiveAudio` is the seam: `AudioOutput` sees only `push(&[f32])`, so chunking stays backend-independent and a fake sink can test it.
- `AudioOutput::push_samples` feeds one frame's mono samples at 44.1 kHz; `flush_frame` releases the staged partial tail at frame end. Front ends call both each frame (see `nes_core/AGENTS.md` drain contract).
- Queue policy (half-second bounded channel, drop the newest chunk on pressure, silence on underrun, 44.1 kHz preference and linear resampling) lives in the cpal sink; the rationale is ADR-0028 and ADR-0034.
- cpal stream errors are reported through the `log` facade (`log` is a normal, non-optional dependency), per ADR-0045.

## Tests

```bash
cargo test -p nes_audio                       # chunker + cpal sink tests
cargo check -p nes_audio --no-default-features # no-cpal build
```

The real device path (open, stream lifetime) stays manually smoke-tested.
