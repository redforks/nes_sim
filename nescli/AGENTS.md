# NES CLI

CLI tools for the NES emulator with SDL2 display. Read this file when touching `run` / `info` / `convert`, SDL controls, or presentation.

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

### `run` - Run with SDL2 Display

```bash
cargo run -p nescli --release -- run <file.nes>
cargo run -p nescli --release -- run <file.nes> --movie <movie.fm2|movie.bk2> [--video-out none] [--no-throttle] [--output out.mp4]
```

- Interactive mode (no `--movie`): opens an SDL2 window at `--zoom N` (`256*N x 240*N`, default 2x 512x480) via one SDL nearest-neighbour scale-copy of the logical 1x 256x240 frame, 60 FPS frame limiting, keyboard input, and audio output. `--load-state <path>` loads a save file before the window opens (same code as F7); a missing/corrupt file fails pre-window, non-zero. F5/F7 save/load target stays `<rom-dir>/<rom-stem>.state`.
- Movie mode (`--movie`): plays `.fm2` or `.bk2` (parser selected by extension) in a `--zoom N` window (default 2x 512x480; `--zoom 4` restores the legacy 1024x960). Movie-only flags: `--no-throttle`, `--output` (ffmpeg recording), `--auto-fast-forward`, `--gamepad-overlay` (record-only: composited into `--output`, never into the SDL/terminal game screen), `--trim-frames`, `--trim-after`, `--extra-frames`, `--idle-frames`, `--crf`, `--play-from-power-on` (BK2 only), `--load-state` (resume at the state's frame; savestate-anchored BK2 is refused). `--output` recording upscales the 1x frame host-side into a reused `256*N x 240*N` scratch frame.
- `--zoom <1-8>` (default `2`) sets the host Window Zoom in both modes: SDL window, `--output` recording, and `sixel`/`kitty` frames are all `256*N x 240*N`. PPU stays 1x. `--video-out none` shows nothing but recording still follows zoom.
- `--palette <file.pal>` overrides the color theme in both modes.
- `--video-out <sdl|sixel|kitty|none>` (default `sdl`) selects the video sink in both modes: `sdl` opens the SDL2 window, `sixel`/`kitty` write escape sequences to stdout on the alternate screen (cursor-home per frame, logs stay on stderr), `none` renders host-side with no output. Sixel/kitty bake the clean Nx frame (no overlay) and present it directly (slow at high N allowed, no cap). All non-SDL sinks keep 60 FPS throttle, have no keyboard input (interactive warns on stderr, Ctrl-C stops). Kitty reuses image id 1 / placement id 1 with `q=2`, so each frame replaces the last. WezTerm needs `enable_kitty_graphics = true` in its config; sixel needs no flag.
- `--audio-out <sdl|none>` (default `sdl`) selects live audio in both modes: `none` skips SDL audio init and mutes live sound while `--output` recording keeps its track.

## Controls (SDL2 Runner)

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

## Audio

The SDL2 runner is a per-frame sink over the `nes_core` frame contract: each frame it presents `output.frame` and pushes `output.audio` through chunked queueing (`AUDIO_CHUNK_SAMPLES = 1024`, drops on queue pressure) plus `flush_frame()`. Recording additionally forwards the frame's samples to the encoder channel. Sample rate is `Apu::SAMPLE_RATE` (44.1 kHz mono `f32`, host resamples if needed); mixing happens in the core APU and the SDL side only transports frames of samples.
