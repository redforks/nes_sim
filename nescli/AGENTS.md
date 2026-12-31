# NES CLI

CLI tools for the NES emulator with wgpu/winit display and terminal output. Read this file when touching `run` / `info` / `convert`, window controls, or presentation.

Three optional Cargo features gate the sinks: `wgpu` (wgpu presentation in a winit window), `wayland` (wl_shm presentation into that same winit window, scaled by the compositor through `wp_viewporter`), `cpal` (cross-platform audio output), and `gamepad` (physical gamepad input through `gilrs`; links `libudev` on Linux). All are in the default feature set. `--no-default-features` builds a headless binary; passing `--video-out wgpu` without the `wgpu` feature is rejected at runtime with a rebuild hint, and `--video-out wayland` is rejected without the `wayland` feature or a Wayland session. The same rule applies to `--audio-out cpal` without the `cpal` feature.

For the per-frame contract (`process_frame()` save-point boundary, `FrameOutput`, drain cadence, `Apu::SAMPLE_RATE`), see `nes_core/AGENTS.md` — canonical there, not repeated here. Run `cargo run -p nescli -- <cmd> --help` for the full flag list.

## Commands

### `info` - Display ROM Information

```bash
cargo run -p nescli --release -- info <file.nes>
```

Shows:

- iNES header information
- Mapper number
- PRG/CHR ROM sizes
- Mirroring mode
- TV system (NTSC/PAL)

### `convert` - Convert an FM2 Movie to a Mesen Movie

```bash
cargo run -p nescli --release -- convert movie.fm2
cargo run -p nescli --release -- convert movie.fm2 -o movie.mmo --rom game.nes
```

Converts an FCEUX `.fm2` movie into a Mesen 2 `.mmo` movie (a zip holding
`GameSettings.txt` and `Input.txt`). Output defaults to the input path with a
`.mmo` extension. `--rom` is optional: it supplies the `GameFile` and `SHA1`
metadata and warns when the ROM does not match the FM2 checksum. Four-score,
FDS, and VS movies are rejected because a Mesen movie cannot represent them.

### `run` - Run with wgpu or Terminal Display

```bash
cargo run -p nescli --release -- run <file.nes>
cargo run -p nescli --release -- run <file.nes> --movie <movie.fm2|movie.bk2> [--video-out none] [--no-throttle] [--output out.mp4]
```

- Interactive mode (no `--movie`): opens a window at `--zoom N` (`256*N x 240*N`, default 2x 512x480), NTSC frame-rate (60.0985 Hz, `nes_core::timing::FRAME_DURATION`) pacing, keyboard input, and audio output. `--video-out wgpu` (default) opens a winit-owned wgpu window and draws the 1x frame as one nearest-sampled full-window quad. `--load-state <path>` loads a save file before the window opens (same code as F7); a missing/corrupt file fails pre-window, non-zero. F5/F7 save/load target stays `<rom-dir>/<rom-stem>.state`.
- Movie mode (`--movie`): plays `.fm2` or `.bk2` (parser selected by extension) in a `--zoom N` window (default 2x 512x480; `--zoom 4` restores the legacy 1024x960). Movie-only flags: `--no-throttle`, `--output` (ffmpeg recording), `--auto-fast-forward`, `--gamepad-overlay` (record-only: composited into `--output`, never into the wgpu/terminal game screen), `--trim-frames`, `--trim-after`, `--extra-frames`, `--idle-frames`, `--crf`, `--play-from-power-on` (BK2 only), `--load-state` (resume at the state's frame; savestate-anchored BK2 is refused). `--output` recording upscales the 1x frame host-side into a reused `256*N x 240*N` scratch frame. In a wgpu window movie mode honors only quit (window close, Escape, F4).
- `--zoom <1-9>` (default `2`) sets the host Window Zoom in both modes: wgpu window, `--output` recording, and `sixel`/`kitty` frames are all `256*N x 240*N`. PPU stays 1x.
- `--palette <file.pal>` overrides the color theme in both modes.
- `--video-out <wgpu|wayland|sixel|kitty|none>` (default `wgpu`) selects the video sink in both modes: `wgpu` opens a winit-owned wgpu window (requires the `wgpu` feature; same window size, nearest sampling, clean frame), `wayland` opens the same winit window but attaches 1x shm frames and lets the compositor scale them to `256*N x 240*N` through `wp_viewporter` (requires the `wayland` feature and a Wayland session; winit owns the keyboard), `sixel`/`kitty` write escape sequences to stdout on the alternate screen (cursor-home per frame, logs stay on stderr), `none` renders host-side with no output. Sixel/kitty bake the clean Nx frame (no overlay) and present it directly (slow at high N allowed, no cap). All sinks keep the NTSC frame-rate throttle policy (accumulated `FRAME_DURATION` deadlines, 3-frame catch-up cap, 250 ms lag resync). `wgpu` and `wayland` own a window and exit through it; `sixel`, `kitty` and `none` have no keyboard input (interactive warns on stderr, Ctrl-C stops). Kitty reuses image id 1 / placement id 1 with `q=2`, so each frame replaces the last. WezTerm needs `enable_kitty_graphics = true` in its config; sixel needs no flag.
- `--audio-out <cpal|none>` (default `cpal`) selects live audio in both modes: `cpal` opens a cpal output stream (requires the `cpal` feature), `none` skips live audio init and mutes live sound while `--output` recording keeps its track.

## Controls (wgpu/Wayland Runner)

The windowed runners map these keys; closing the window also quits.

| Key | Button |
| --- | --- |
| Arrow Keys | D-Pad |
| Z | A |
| X | B |
| Space | Select |
| Enter | Start |
| F2 | Reset |
| F4 | Quit |
| Escape | Quit |

With the `gamepad` feature, the first connected gamepad drives controller A and the second controller B: South is A, East is B, Select/Start are Select/Start, and the D-Pad or left stick (0.5 deadzone) is the direction pad. Gamepads have no hotkeys; window close and the keyboard still own quit. Movie playback filters gamepad input exactly like keyboard input.

## Frame Loop

The front ends run the shared `FrameDriver` (`nescli/src/frame_driver.rs`). It owns movie source advancement, reset precedence, controller latching, fast-forward/idle skip, `ExecuteResult` handling, trim-after, extra-frames countdown, key-repeat gating and the throttle decision, and has no windowing types. Front ends translate native events into shared `Action`s and apply the returned `Pacing` decision: `nescli/src/run_loop.rs` (terminal/none sinks) sleeps with `spin_sleep`, `nescli/src/window_app.rs` (wgpu and Wayland sinks) maps it to `ControlFlow::WaitUntil` or `ControlFlow::Poll`. Movie and hotkey policy is implemented and tested once in the driver. The wgpu presenter (`nescli/src/wgpu/presenter.rs`) uploads each 1x frame into one reused texture and draws one full-window quad, reconfigured on resize; its present mode follows pacing (FIFO throttled, IMMEDIATE unthrottled when supported, ADR 0031). The wgpu adapter (`nescli/src/wgpu/app.rs`) presents on a dedicated thread behind a latest-frame mailbox, so a vsync-bound surface drops stale frames instead of stalling emulation; the Wayland sink already drops frames when both shm buffers are held. The Wayland presenter (`nescli/src/wayland/presenter.rs`) attaches 1x shm buffers to winit's surface and relies on winit's `wp_viewport` destination (logical window size) for the zoom, falling back to creating the viewport when winit has none (ADR 0032). `--gamepad-overlay` stays record-only and never reaches the window.

## Audio

The front ends are per-frame sinks over the `nes_core` frame contract: each frame the driver presents `output.frame` and pushes `output.audio` into `nes_audio::AudioOutput`, which owns the 1024-sample chunker (`AUDIO_CHUNK_SAMPLES`) and the live sink, then calls `flush_frame()`. `NesAudioDriver` wraps that output and keeps only the CLI-specific behavior: the recording sender and sample buffer plus the fast-forward send policy. Recording additionally forwards the frame's samples to the encoder channel. Sample rate is the default core rate, `Apu::SAMPLE_RATE` (44.1 kHz `f32`; the CLI never sets another); the CLI consumes the mono `output.audio`, since the Stereo APU Mix is GUI-only. Mixing happens in the core APU and the sinks only transport frames of samples. `--audio-out cpal` feeds a bounded chunk channel consumed by the device callback (drops the newest chunk when full, silence on underrun), converting mono to the device's channels and sample format and linearly resampling when the device rate is not 44.1 kHz.
