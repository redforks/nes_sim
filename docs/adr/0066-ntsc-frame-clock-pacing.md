# Emulation cadence follows the NTSC frame clock, not display refresh

## Status

accepted

## Context

The core produces one NTSC frame every 89,342 PPU dots at the 5,369,319 Hz
master clock: 16.639 ms, or 60.0985 Hz, with ~733.80 APU samples per frame at
44.1 kHz. Three front ends paced emulation independently and disagreed:

- `nes_gui` already used a 16,639,357 ns frame duration with accumulated
  deadlines, a 3-frame catch-up cap and a 250 ms lag resync.
- `nescli` used `1_000_000_000 / 60` ns (60.000 Hz) and re-anchored each
  deadline to the actual wake-up time. Every oversleep became permanent slow
  motion, and the 0.164% rate deficit drained the audio queue by ~72
  samples/s. Its ffmpeg recording input also declared `-r 60`.
- `www/index.js` ran one emulated frame per `requestAnimationFrame`, so the
  speed followed the monitor refresh (2x at 120 Hz, 2.4x at 144 Hz), a hidden
  tab froze emulation while audio kept draining, and the 44.1 kHz APU output
  was fed straight into a typical 48 kHz `AudioContext` without resampling.

Display refresh is a presentation cadence, not a property of the emulated
machine. Vsync-bound surfaces cannot present 60.0985 frames/s on a 60.00 Hz
panel, so coupling emulation to presentation inevitably either slows the
machine or drops audio.

## Decision

- **One timing source in `nes_core::timing`.** `CPU_CLOCK_HZ`,
  `MASTER_CLOCK_HZ`, `DOTS_PER_FRAME`, `FRAME_DURATION` (derived from the
  clock, 16,639,354 ns) and the exact rational frame rate
  (`FRAME_RATE_NUMERATOR / FRAME_RATE_DENOMINATOR = 5,369,319 / 89,342`) are
  public core constants. `nes_gui`, `nescli`, `nes_web` and the core's own
  test/master-clock constants consume them instead of restating 60 or 44.1k.
- **Emulation is paced on the wall clock at `FRAME_DURATION`.**
  `nescli` advances accumulated deadlines on the frame grid with a 3-frame
  catch-up cap and a 250 ms resync, matching the GUI pacer; unthrottled runs
  forget the grid. `www` runs a `requestAnimationFrame` accumulator at the
  same interval, capped and resynced the same way, and resets on
  `visibilitychange` so a hidden tab does not replay its gap.
- **Presentation is best-effort.** `nescli`'s wgpu sink hands frames to a
  dedicated presentation thread behind a latest-frame mailbox: FIFO/pacing
  switches and resizes are applied there, and a vsync-bound display drops
  stale frames instead of blocking the emulation loop. The Wayland sink's
  two-buffer release check already drops frames non-blockingly.
- **Recording uses the exact rational NTSC rate.** `--output` tells ffmpeg
  `-r 5369319/89342`, matching the frame-indexed movie timeline and the
  44.1 kHz audio track.
- **Web audio matches the context.** `nes_web` requests a 48 kHz
  `AudioContext` (falling back to the platform default if rejected) and
  constructs the machine with `new_with_sample_rate` at the context's actual
  rate, so the APU samples are played without resampling or pitch shift.
- The glossary's **Frame Budget** is revised to the NTSC frame duration,
  ~16.639 ms, instead of 16.6 ms / `1_000_000_000/60`.

PAL/Dendy timing remains out of scope: the core PPU is fixed at 262
scanlines and ignores the iNES timing mode, so PAL cannot be fixed by
changing a front-end rate.

## Consequences

- `nescli` interactive, movie playback and `--video-out none` run at the true
  NTSC rate; audio production matches consumption at 44.1 kHz without a
  standing underrun deficit.
- A 60 Hz FIFO display repeats or skips a displayed frame occasionally while
  emulation and audio stay real-time; a 120 Hz display shows every frame.
- `www` runs at 1x on any refresh rate, pauses cleanly while hidden, and
  plays audio at the browser's actual sample rate (48 kHz where available).
- Recorded files have the hardware-correct duration and audio sync.
- The old `TARGET_FRAME_DURATION` name disappears from `nescli`; docs and
  benchmarking language refer to the NTSC frame duration instead.

## Alternatives

- **Keep 60 Hz in `nescli` and 60.0985 Hz in `nes_gui`.** Rejected: the
  front ends would continue to diverge, and the CLI's audio deficit came
  directly from the 60 Hz grid.
- **Step `www` once per `requestAnimationFrame`.** Rejected: ties emulation
  speed to the monitor and stalls in hidden tabs.
- **Present inline on FIFO and let `get_current_texture` block.** Rejected:
  presentation quantization pulls the loop back to the display rate, which
  reintroduces the audio drift on 60 Hz panels.
- **Use `PresentMode::Immediate` while throttled.** Rejected: tearing during
  normal playback; FIFO plus frame dropping keeps the picture clean.
- **Resample the web APU output instead of matching the context rate.**
  Rejected: unnecessary work and a second resampler; the core already accepts
  a construction-time sample rate.
