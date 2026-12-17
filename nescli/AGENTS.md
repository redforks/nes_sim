# NES CLI

CLI tools for the NES emulator with SDL2 and wgpu/winit display. Read this file when touching `run` / `info` / `convert`, window controls, or presentation.

Three optional Cargo features gate the sinks: `sdl` (SDL2 video and audio), `wgpu` (wgpu presentation in a winit window) and `cpal` (cross-platform audio output). All three are in the default feature set. `--no-default-features --features wgpu` builds a wgpu-only binary; passing `--video-out wgpu` without the feature is rejected at runtime with a rebuild hint. The same rule applies to `--audio-out cpal` without the `cpal` feature.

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

### `run` - Run with SDL2, wgpu or Terminal Display

```bash
cargo run -p nescli --release -- run <file.nes>
cargo run -p nescli --release -- run <file.nes> --movie <movie.fm2|movie.bk2> [--video-out none] [--no-throttle] [--output out.mp4]
```

- Interactive mode (no `--movie`): opens a window at `--zoom N` (`256*N x 240*N`, default 2x 512x480), 60 FPS frame limiting, keyboard input, and audio output. `--video-out sdl` (default) opens the SDL2 window and shows the logical 1x 256x240 frame via one nearest-neighbour SDL scale-copy; `--video-out wgpu` opens a winit-owned wgpu window of the same size and draws the 1x frame as one nearest-sampled full-window quad. `--load-state <path>` loads a save file before the window opens (same code as F7); a missing/corrupt file fails pre-window, non-zero. F5/F7 save/load target stays `<rom-dir>/<rom-stem>.state`.
- Movie mode (`--movie`): plays `.fm2` or `.bk2` (parser selected by extension) in a `--zoom N` window (default 2x 512x480; `--zoom 4` restores the legacy 1024x960). Movie-only flags: `--no-throttle`, `--output` (ffmpeg recording), `--auto-fast-forward`, `--gamepad-overlay` (record-only: composited into `--output`, never into the SDL/wgpu/terminal game screen), `--trim-frames`, `--trim-after`, `--extra-frames`, `--idle-frames`, `--crf`, `--play-from-power-on` (BK2 only), `--load-state` (resume at the state's frame; savestate-anchored BK2 is refused). `--output` recording upscales the 1x frame host-side into a reused `256*N x 240*N` scratch frame. In a wgpu window movie mode honors only quit (window close, Escape, F4), exactly like the SDL movie path.
- `--zoom <1-8>` (default `2`) sets the host Window Zoom in both modes: SDL/wgpu window, `--output` recording, and `sixel`/`kitty` frames are all `256*N x 240*N`. PPU stays 1x. `--video-out none` shows nothing but recording still follows zoom.
- `--palette <file.pal>` overrides the color theme in both modes.
- `--video-out <sdl|wgpu|sixel|kitty|none>` (default `sdl`) selects the video sink in both modes: `sdl` opens the SDL2 window, `wgpu` opens a winit-owned wgpu window (requires the `wgpu` feature; same window size, nearest sampling, clean frame), `sixel`/`kitty` write escape sequences to stdout on the alternate screen (cursor-home per frame, logs stay on stderr), `none` renders host-side with no output. Sixel/kitty bake the clean Nx frame (no overlay) and present it directly (slow at high N allowed, no cap). All sinks keep the 60 FPS throttle policy. `sdl` and `wgpu` own a window and exit through it; `sixel`, `kitty` and `none` have no keyboard input (interactive warns on stderr, Ctrl-C stops). Kitty reuses image id 1 / placement id 1 with `q=2`, so each frame replaces the last. WezTerm needs `enable_kitty_graphics = true` in its config; sixel needs no flag.
- `--audio-out <sdl|cpal|none>` (default `sdl`) selects live audio in both modes: `sdl` opens the SDL audio queue, `cpal` opens a cpal output stream (requires the `cpal` feature; no SDL involved), `none` skips live audio init and mutes live sound while `--output` recording keeps its track. Under `--video-out wgpu`, SDL is initialized for audio only when `--audio-out sdl` (no SDL video, no event pump); `--video-out wgpu --audio-out cpal` and `--audio-out none` need no SDL at all.

## Controls (SDL2 and wgpu Runners)

Both windowed runners map the same keys; in the wgpu runner, closing the window also quits.

| Key | Button |
|-----|--------|
| Arrow Keys | D-Pad |
| Z | A |
| X | B |
| Space | Select |
| Enter | Start |
| F2 | Reset |
| F4 | Quit |
| Escape | Quit |

## Frame Loop

Both windowed front ends run the shared `FrameDriver` (`nescli/src/frame_driver.rs`). It owns movie source advancement, reset precedence, controller latching, fast-forward/idle skip, `ExecuteResult` handling, trim-after, extra-frames countdown, key-repeat gating and the throttle decision, and has no SDL or winit types. Front ends translate native events into shared `Action`s and apply the returned `Pacing` decision: `nescli/src/sdl/event_loop.rs` sleeps with `spin_sleep`, `nescli/src/wgpu/app.rs` maps it to `ControlFlow::WaitUntil` or `ControlFlow::Poll`. Movie and hotkey policy is implemented and tested once in the driver. The wgpu presenter (`nescli/src/wgpu/presenter.rs`) uploads each 1x frame into one reused texture and draws one full-window quad, reconfigured on resize; `--gamepad-overlay` stays record-only and never reaches either window.

## Audio

The windowed runners are per-frame sinks over the `nes_core` frame contract: each frame the driver presents `output.frame` and pushes `output.audio` through chunked queueing (`AUDIO_CHUNK_SAMPLES = 1024`) into the selected live sink plus `flush_frame()`. Recording additionally forwards the frame's samples to the encoder channel. Sample rate is `Apu::SAMPLE_RATE` (44.1 kHz mono `f32`); mixing happens in the core APU and the sinks only transport frames of samples. `--audio-out sdl` queues into SDL (drops on queue pressure); `--audio-out cpal` feeds a bounded chunk channel consumed by the device callback (drops the newest chunk when full, silence on underrun), converting mono to the device's channels and sample format and linearly resampling when the device rate is not 44.1 kHz.
