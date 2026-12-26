<!-- prettier-ignore -->
<div align="center">

# nes_sim

**A NES emulator workspace in Rust — core library plus desktop GUI, CLI, and WebAssembly front ends**

[![Rust](https://img.shields.io/badge/Rust-2024-dea584?style=flat-square&logo=rust)](https://www.rust-lang.org/)
[![eframe](https://img.shields.io/badge/eframe-0.38-blue?style=flat-square)](https://github.com/emilk/egui)
[![wgpu](https://img.shields.io/badge/wgpu-30.0.2-blue?style=flat-square)](https://wgpu.rs/)

[English](README.md) · [简体中文](README_CN.md)

[Features](#features) • [Quick start](#quick-start) • [Front ends](#front-ends) • [Workspace](#workspace) • [Development](#development)

</div>

`nes_sim` is a Nintendo Entertainment System emulator written in Rust. The emulation itself lives in the [`nes_core`](nes_core/AGENTS.md) library — a microcode-based 6502 CPU, a scanline-accurate PPU, a five-channel APU and a cartridge/mapper system — and is driven per frame through a single frame contract (`FrameOutput`: pixels, mono or stereo audio samples, status). On top of that core sit several front ends sharing the same machine: the [`nes_gui`](nes_gui/README.md) desktop application, the [`nescli`](nescli/AGENTS.md) command-line tools, a WebAssembly build ([`nes_web`](nes_web/src/lib.rs) + [`www/`](www/)) for the browser, and the [`nes_cpu_test`](nes_cpu_test/AGENTS.md) harness for running CPU/PPU/APU test ROMs against the core.

> [!NOTE]
> This README is the workspace overview. Per-crate contracts live in each crate's `AGENTS.md`; domain language lives in [`GLOSSARY.md`](GLOSSARY.md), design decisions in [`docs/adr/`](docs/adr/), and review-time rules in [`CODING_STANDARDS.md`](CODING_STANDARDS.md).

## Features

### Emulation core (`nes_core`)

- **Microcode 6502 CPU** — every official and unofficial opcode, cycle-accurate timing, interrupt handling (including the CLI/PLP/SEI delay corner), and a plugin hook used by the test harness to detect results.
- **Scanline-accurate PPU** — 3:1 PPU:CPU ratio, NMI generation from the dedicated vblank-entry event, a 256×240 RGBA framebuffer owned by the PPU and served zero-copy each frame, and palette handling with grayscale and color emphasis.
- **Five-channel APU** — Pulse 1/2, Triangle, Noise and DMC, mixed per frame; mono by default with an optional true-stereo mix (interleaved L/R) and an optional per-channel trace for the GUI's APU Monitor. The sample rate is a construction parameter (`44_100` Hz by default; the GUI offers more).
- **Cartridges & mappers** — iNES / NES 2.0 loading, including mappers 0 (NROM), 1 (MMC1), 2 (UxROM), 3 (CNROM), 4 (MMC3), 5 (MMC5, with its extra audio channels), 7 (AxROM), the VRC2/VRC4 family (21/22/23/25), 28 (Action53), 34 (BNROM/NINA-001) and 87 (J87).
- **Snapshots** — save/load at the frame boundary (scanline 241, dot 2–4) with version-checked restore; soft reset preserves the screen, hard reset returns the framebuffer to opaque black.
- **Minimal dependencies** in the core: no `std` dependency except `image`/`log`, so the same machine runs on desktop and in WebAssembly.

### Front ends

- **`nes_gui`** — the main desktop front end (eframe/egui + wgpu): Home view with recent games and auto-saves, save states, rewind, GPU video filters and palettes, remappable keyboard/gamepad input for both ports, turbo and playback speed, live cpal audio with stereo options, and English/简体中文 UI. See [`nes_gui/README.md`](nes_gui/README.md).
- **`nescli`** — CLI tools: `run` a ROM (wgpu/Wayland window, or terminal/none sinks), `info` to inspect a ROM header, and `convert` FM2 movies to Mesen format; movie playback, recording and cpal audio included.
- **`nes_web` + `www/`** — the WebAssembly build and its web page, serving the same core in the browser via canvas rendering.
- **`nes_cpu_test`** — a test-ROM runner with exit-code detection and dead-loop breaking, used by the `just` ROM-test recipes (6502 functional tests, blargg PPU/APU suites, nestest, mapper and timing tests).
- **`nes_audio`** — shared live audio output for the desktop front ends: a per-frame chunker plus an optional cpal sink (resampling, stereo widener, queue-pressure policy).

## Quick start

### Prerequisites

- A current stable Rust toolchain (the workspace uses edition 2024).
- [`just`](https://github.com/casey/just) for the project recipes (`just --list`).
- On Linux, for the desktop front ends: ALSA development headers (for `cpal` audio), `libudev` development files and `pkg-config` (for `gilrs` gamepads in `nes_gui`), plus a Wayland or X11 session. On Debian/Ubuntu these are typically `libasound2-dev`, `libudev-dev` and `pkg-config` (exact names vary by distribution).

### Build everything

```bash
cargo build --release              # all workspace crates
```

### Run the GUI

```bash
cargo run --release -p nes_gui     # then File > Load a .nes ROM (iNES / NES 2.0)
```

### Run the CLI

```bash
cargo run -p nescli --release -- info  game.nes   # inspect a ROM header
cargo run -p nescli --release -- run   game.nes   # play it (windowed or terminal)
cargo run -p nescli --release -- convert movie.fm2 # FM2 → Mesen movie
```

### Run in the browser

```bash
just wasm-debug-build              # build the WASM package (wasm-pack)
just web-start                     # build and serve www/ with its dev server
```

<details>
<summary><h3>Cross-compile nes_gui for Windows (from Linux)</h3></summary>

```bash
just build-nes_gui-windows
```

This builds `target/x86_64-pc-windows-gnu/<profile>/nes_gui.exe` and audits the result (Windows GUI subsystem, system-DLL-only imports). It needs the MinGW-w64 toolchain (`x86_64-w64-mingw32-gcc`); the recipe fails fast with install hints if it is missing.

</details>

## Front ends

| Front end | Entry point | Notes |
| --- | --- | --- |
| `nes_gui` | `cargo run --release -p nes_gui` | Default graphical front end; see [`nes_gui/README.md`](nes_gui/README.md) for controls, settings and features |
| `nescli` | `cargo run -p nescli --release -- <command>` | `info` / `run` / `convert`; wgpu, Wayland and terminal sinks, movie playback |
| `nes_web` + `www/` | `just web-start` | Browser build: canvas rendering, Web Audio output |
| `nes_cpu_test` | `cargo run -p nes_cpu_test --release -- -f <test.nes>` | Test-ROM harness; most ROM suites are wrapped by `just` recipes |

## Workspace

| Crate | Role | Guide |
| --- | --- | --- |
| [`nes_core`](nes_core/AGENTS.md) | Emulation library: microcode 6502 CPU, scanline-accurate PPU, 5-channel APU, cartridges/mappers, snapshots | [`nes_core/AGENTS.md`](nes_core/AGENTS.md) |
| [`nes_audio`](nes_audio/AGENTS.md) | Shared live audio output (per-frame chunker + cpal sink) for the desktop front ends | [`nes_audio/AGENTS.md`](nes_audio/AGENTS.md) |
| [`nes_gui`](nes_gui/README.md) | eframe GUI front end: Home view, save states, rewind, filters, remappable input, bilingual UI | [`nes_gui/README.md`](nes_gui/README.md) |
| [`nescli`](nescli/AGENTS.md) | CLI tools with wgpu/winit display, terminal output and movie playback | [`nescli/AGENTS.md`](nescli/AGENTS.md) |
| `nes_web` + `www/` | WebAssembly build and web page for browser-based emulation | [`nes_web/src/`](nes_web/src/) |
| [`nes_cpu_test`](nes_cpu_test/AGENTS.md) | CLI harness for CPU/PPU/APU test ROMs with exit-code detection | [`nes_cpu_test/AGENTS.md`](nes_cpu_test/AGENTS.md) |

Each crate has its own `AGENTS.md` with the contracts for its subsystem — read the crate's guide before touching that crate.

## Development

```bash
just unit-test   # lib unit tests across the workspace
just check       # fmt + clippy + unit/integration tests + feature matrix
just passed      # check + full ROM gate (all test-ROM suites)
just --list      # every recipe, including per-suite ROM tests and profiling
```

- The ROM gate (`just passed` and the `passed_*` recipes) runs the core against the classic test suites — 6502 functional/instruction/timing tests, blargg's PPU and APU suites, nestest, and mapper IRQ tests — through `nes_cpu_test`.
- Profiling recipes (`just profile`, `just profile-cachegrind`, `just profile-report`) sample the emulator under `perf` for hot-path analysis.
- Domain terms are defined in [`GLOSSARY.md`](GLOSSARY.md); architectural decisions are recorded as ADRs in [`docs/adr/`](docs/adr/); coding and review rules live in [`CODING_STANDARDS.md`](CODING_STANDARDS.md).

> [!NOTE]
> Licensing is per crate: `nes_gui` is GPL-3.0-or-later (see [`nes_gui/LICENSE`](nes_gui/LICENSE)); check the individual crate for its terms.
