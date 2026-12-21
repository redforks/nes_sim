# Shared nes_audio crate and GUI live audio

> The no-mute decision is superseded by [ADR 0038](0038-gui-mute-toggle.md). The rest stands.

## Context

The cpal sink, the 1024-sample chunker, the bounded queue and the resampler lived inside `nescli` (ADR-0028). `nes_gui` emulated and drew NES games but drained each frame's samples by dropping them, so the desktop GUI was silent. Giving it audio by copying `nescli`'s sink would leave two implementations of the queue policy that could silently drift.

## Decision

- A new workspace member `nes_audio` owns the `LiveAudio` sink trait, `AudioOutput` (the chunker plus one sink, with `push_samples` and `flush_frame`), `CpalAudioSink`, the shared sample-rate constant and the chunk-size re-export.
- `cpal` is an optional feature of `nes_audio`, on by default so its sink tests run under a plain `cargo test -p nes_audio`: without it the trait and the chunker still compile, and the cpal sink and its device code are left out. `nescli` disables `nes_audio`'s default features and forwards its own `cpal` feature to `nes_audio/cpal`; `nes_gui` enables it.
- `nescli`'s `NesAudioDriver` embeds `AudioOutput` and keeps only CLI-specific behavior: the recording sender, the sample buffer and the fast-forward send policy.
- `nes_gui`'s application owns one optional `AudioOutput` for its lifetime. It opens after the first successful ROM load and keeps the stream across reloads and halts; a halt leaves the stream open but stops pushing samples.
- `LoadState::step_frame` takes `Option<&mut AudioOutput>`: a running frame pushes the frame's samples and then flushes the frame tail; empty and halted states push nothing.
- A device-open failure is not fatal in the GUI: audio stays off, the reason is appended to the status line, and emulation continues. The CLI keeps its hard error for an explicitly requested `--audio-out cpal` (ADR-0028).
- The GUI has no mute or volume controls in this version.

## Considered Options

- **Duplicate the cpal sink in `nes_gui`.** Rejected: chunking, queue pressure and resampling would be two implementations that drift, and a fix would land twice.
- **Make GUI audio optional behind a feature.** Rejected: the GUI is a desktop app whose point is complete playback, and the shared crate still keeps the no-cpal path for `nescli` builds.
- **Fail the GUI when no device opens.** Rejected: a missing sound card must not block the emulator window; the status line carries the reason instead.
- **Flush queued audio on ROM reload.** Rejected: it needs stream churn or a queue drain, and up to half a second of the previous game playing out is an accepted trade-off.
- **Add mute or volume now.** Rejected: it would force settings-persistence decisions into a focused change.

## Consequences

- Both front ends share one cpal sink, chunker and queue policy; a fix lands once.
- `nes_gui` now needs ALSA development headers on Linux, like the default CLI build.
- The real device path (open, stream lifetime) stays manually smoke-tested; the frame-to-audio wiring is unit-tested with a recording fake sink.
- A ROM reload may play out up to half a second of the previous game's queued audio.
