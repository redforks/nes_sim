# NES Emulator

An NES (Nintendo Entertainment System) emulator implemented in Rust with a modular architecture.

## Workspace Structure

| Crate | Purpose | Doc |
|---|---|---|
| `nes_core/` | Core emulation library (no std dependency except image/log) | [nes_core/AGENTS.md](nes_core/AGENTS.md) |
| `nes_audio/` | Shared live audio output for the desktop front ends (per-frame chunker + cpal sink) | [nes_audio/AGENTS.md](nes_audio/AGENTS.md) |
| `nes_cpu_test/` | CLI tool for running CPU test ROMs with exit code detection | [nes_cpu_test/AGENTS.md](nes_cpu_test/AGENTS.md) |
| `nes_web/` | WebAssembly build for browser-based emulation | - (no dedicated doc; see `nes_web/src/` and `www/`) |
| `nescli/` | CLI tools with wgpu/winit display and terminal output (wgpu presenter and winit front end under `nescli/src/wgpu/`, shared frame driver in `nescli/src/frame_driver.rs`, windowless loop in `nescli/src/run_loop.rs`) | [nescli/AGENTS.md](nescli/AGENTS.md) |
| `nes_gui/` | eframe GUI crate (File > Open (also the rebindable `OpenRom` hotkey, Ctrl+O by default)/Recent ROMs/Save State/Load State/Exit — Save/Load State write/read a GUI envelope file (canonicalized ROM path plus the unchanged Snapshot DTO) and a switching load can change ROMs, Ctrl-S/Ctrl-L by default and rebindable, Config > Input mapping for keyboard and gamepad on both controller ports plus the persisted Port 2 device selector (Gamepad default or mouse-driven Zapper, see ADR 0063), Config > Hotkeys for one keyboard shortcut per GUI command persisted in `settings.toml`, Config > Font for the global UI text size and system font family, Config > Language for the interface language (English/简体中文, persisted in `settings.toml`, with a CJK system-font fallback), Config > GPU... for the persisted Adapter Selection (Automatic, or one specific enumerated Adapter saved in settings.toml and applied at next launch), Config > Palette for the builtin NES palettes, a custom `.pal` file and the builtin attribution box, Config > Zoom for Fit or fixed 1x..9x Window Zoom, fullscreen mode (Config > Fullscreen or the Fullscreen hotkey, F11 by default, with a floating auto-hiding menu bar and Escape as exit-only), per-Pad-Port Turbo Mode (Latch by default, or direct Hold while a Turbo binding is held), Turbo A/B latches in Latch mode, momentary Player 1 Playback Speed (hold a remappable, persisted binding for 4x or 1/4x, audio dropped to silence while non-1x), Pad Pins selecting which gamepad drives each port, live cpal audio with a Control > Mute toggle and a Control > Pause/Resume toggle (also the `PauseResume` hotkey, F5 by default; runtime-only, no persisted setting), an Output Gain slider, an APU Sample Rate choice (11025/22050/32000/44100/48000/96000 Hz, default 48000, applied live to a running game by swapping machine and stream together and kept on ROM load), the optional Stereo Widener with its width slider and the optional Stereo APU Mix, all persisted in `settings.toml`, Config > APU Monitor... live channel scope, Rewind Mode driven by Controller 1 pad Y/A/B or modal keyboard keys over a rolling in-memory snapshot history, Config > Rewind... for its bindings, depth, overlay and enablement, a Home View (File > Home, also the startup view, with a single Recent Games tile grid at native 256x240 carrying datetimes, per-entry Auto Save Continue/Replay actions, and confirmed corner-✕ removal), automatic idle inhibition (screensaver and idle sleep) while gameplay runs) | [nes_gui/AGENTS.md](nes_gui/AGENTS.md) |
| `www/` | Frontend for WASM build | - |

Read the crate's `AGENTS.md` before touching that crate.

## Quick Start

### Building

```bash
cargo build --release              # Build all crates in release mode
```

On Linux, `nes_gui` needs ALSA development headers (`cpal`) and `libudev` development files plus `pkg-config` (`gilrs`, which is unconditional there; see ADR 0035).

### Testing

```bash
just unit-test                     # lib unit tests
just check                         # fmt, clippy, unit + integration tests, feature matrix
just passed                        # check + full ROM gate
```

### Web Development

```bash
just wasm-debug-build              # Build WASM
just web-start                     # Start dev server
```

### CLI Tools

See [nescli/AGENTS.md](nescli/AGENTS.md) for `run` (interactive + `--movie` playback), `info`, and `convert`.

## Architecture

See [nes_core/AGENTS.md](nes_core/AGENTS.md) for the emulation architecture (CPU, MCU, NES hardware, machine/frame execution, cartridge, PPU, APU, iNES). Domain language lives in `GLOSSARY.md`; decisions live in `docs/adr/`; review-time rules live in `CODING_STANDARDS.md`.

## Build System

This project uses [`just`](https://github.com/casey/just) as a command runner. See `justfile` for all available commands.

```bash
just --list                         # List all available commands
```

## Agent skills

### Issue tracker

Issues live in GitHub Issues (`redforks/nes_sim`) via the `gh` CLI. See `docs/agents/issue-tracker.md`.

### Triage labels

Default canonical roles (`needs-triage`, `needs-info`, `ready-for-agent`, `ready-for-human`, `wontfix`). See `docs/agents/triage-labels.md`.

### Domain docs

Single-context — one `GLOSSARY.md` and `docs/adr/` at the repo root. See `docs/agents/domain.md`.
