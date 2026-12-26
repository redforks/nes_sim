<!-- prettier-ignore -->
<div align="center">

# nes_gui

**A desktop NES emulator front end built with Rust, [eframe](https://github.com/emilk/egui)/egui and wgpu**

[![Rust](https://img.shields.io/badge/Rust-2024-dea584?style=flat-square&logo=rust)](https://www.rust-lang.org/)
[![eframe](https://img.shields.io/badge/eframe-0.38-blue?style=flat-square)](https://github.com/emilk/egui)
[![wgpu](https://img.shields.io/badge/wgpu-30.0.2-blue?style=flat-square)](https://wgpu.rs/)
[![License: GPL-3.0-or-later](https://img.shields.io/badge/License-GPL--3.0--or--later-blue?style=flat-square)](LICENSE)

[English](README.md) · [简体中文](README_CN.md)

[Features](#features) • [Quick start](#quick-start) • [Controls](#controls) • [Settings](#settings) • [Workspace](#workspace)

</div>

`nes_gui` is the graphical front end of the `nes_sim` workspace (see the [workspace guide](../AGENTS.md)). It plays iNES / NES 2.0 ROMs on top of the `nes_core` emulation library, with live audio output through `nes_audio` (cpal), a GPU-rendered picture with selectable palettes and video filters, remappable keyboard and gamepad input for both controller ports, save states, rewind, and a Home view that keeps your recent games one click away.

> [!NOTE]
> This README focuses on `nes_gui`. For the emulation architecture (CPU, PPU, APU, mappers, frame execution) see [`nes_core/AGENTS.md`](../nes_core/AGENTS.md) and the ADRs in [`docs/adr/`](../docs/adr/).

## Features

### Playing games

- **Home view & recent games** — the startup screen is a tile grid of recently played games (native 256×240 thumbnails, last-played / auto-save datetime). Tiles with an auto-save slot offer **Continue** (restore where you left off) and **Replay** (fresh load from power-on); other tiles offer **Replay**. Leaving a game — entering Home, exiting, or loading another ROM — captures its auto-save and thumbnail automatically. The corner ✕ removes an entry (with confirmation) without touching the ROM file itself. `File > Recent ROMs` is also available as a plain menu.
- **Save / Load State** (`File`, `Ctrl+S` / `Ctrl+L` by default) — states are written transactionally as a GUI envelope (the ROM's canonical path plus the core snapshot). Loading a state for a different ROM switches ROMs automatically; any failure leaves the running machine untouched.
- **Pause / Resume** (`Control`, `F5` by default) — runtime-only, freezes the machine and suspends input, independently of rewind.
- **Rewind Mode** — hold or tap the rewind binding (Controller 1 pad **Y / A / B** by default, or modal keyboard **Backspace / Enter / Esc**) to scrub back through a rolling in-memory snapshot history (a frame captured every 12 frames), then commit or cancel. Depth is adjustable from 5–60 seconds (default 10 s) in `Config > Rewind...`, with an enable toggle, on-screen overlay and a memory estimate.
- **Hard / Soft Reset** and **Mute** from the `Control` menu (hotkeys below).

### Picture

- **GPU rendering** — frames are presented through a custom wgpu shader (`src/frame.wgsl`). `Config > GPU...` lets you pin a specific GPU adapter (or Automatic); the choice is persisted and applies on the next launch.
- **Palettes** (`Config > Palette`) — five builtins (*NES Default*, *Digital Prime (FBX)*, *Magnum (FBX)*, *Smooth V2 (FBX)*, *NES Classic (FBX)*, with an attribution box) or your own raw 192-byte `.pal` file.
- **Video filters** (`Config > Video Filter`) — 18 choices from **Off** and **Scanlines / CRT-lite / CRT-arcade / LCD grid** to pixel-art scalers (**Scale2x/3x/4x, ScaleFX, HQ2x/3x/4x, xBR-lv3, Super xBR, xBR-Hybrid, 2xSaI, Super 2xSaI, Super Eagle**) at their native scales.
- **Window zoom** (`Config > Zoom`) — *Fit to window* (default) or a fixed integer 1×–9× scale.
- **Fullscreen** (`Config > Fullscreen` or `F11`) — floating, auto-hiding menu bar; `Esc` exits fullscreen only.

### Sound

- **Live cpal output** with an output-gain slider and a **Mute** toggle ([`../nes_audio`](../nes_audio/AGENTS.md)).
- **APU sample rate** — 11025 / 22050 / 32000 / 44100 / 48000 / 96000 Hz (default 48000), applied live to a running game.
- **Stereo options** (mutually exclusive) — the *Stereo Widener* (mono in, widened stereo out, with a width slider) or the *Stereo APU Mix* (true per-channel stereo from the core).
- **APU Monitor** (`Config > APU Monitor...`) — a live scope of the five APU channels (Pulse 1/2, Triangle, Noise, DMC) plus the mixed output, with min/max readouts and freeze.

### Input

- **Two controller ports, keyboard and gamepad** — every NES button on both ports can be remapped by capture (`Config > Input...`), with conflict notices when a key/button is already taken. Player 1 keyboard defaults: `Z`/`X` = A/B, `Space`/`Enter` = Select/Start, arrow keys = D-pad. Port 2 starts unbound. Gamepad defaults follow the usual South=A / East=B layout on both ports.
- **Pad Pins** — assign a specific connected gamepad to each port, or leave it Automatic.
- **Turbo** — per-port Turbo for A and B, in **Latch** mode (press toggles autofire, the default) or **Hold** mode (autofire only while held). Defaults: gamepad LT = Turbo A, RT = Turbo B, no keyboard key.
- **Playback speed** — hold the Player 1 speed binding (gamepad **LT2** = fast 4×, **RT2** = slow ¼× by default; both or neither = 1×) to run momentarily faster or slower. Audio drops to silence at non-1× speeds.

### Interface

- **Languages** — English / 简体中文 (`Config > Language`), persisted; the first run follows your OS locale, and Chinese gets a CJK system-font fallback automatically.
- **Theme** — System / Dark / Light GUI chrome (`Config > Theme`), applied immediately, following the OS live in System mode. (The NES picture itself is governed by the Video Palette above.)
- **Font** — global UI text size (8–32, default 13) and system font family (`Config > Font...`), with a live preview.
- **Hotkeys** — one rebindable keyboard shortcut per GUI command (`Config > Hotkeys...`), persisted. Modified keys (Ctrl/Alt/Shift/Cmd) are reserved for hotkeys and are never sent to the controller.
- **Idle inhibition** — screensaver / idle sleep is held off automatically while gameplay runs, and released on pause, rewind, or minimize.

## Quick start

### Prerequisites

- A current stable Rust toolchain (the workspace uses edition 2024).
- On Linux: ALSA development headers (for `cpal` audio), `libudev` development files and `pkg-config` (for `gilrs` gamepads), plus a Wayland or X11 session.

> [!IMPORTANT]
> On Debian/Ubuntu the Linux headers are typically provided by packages such as `libasound2-dev`, `libudev-dev` and `pkg-config`. Exact package names vary by distribution and release.

### Build and run

```bash
# From the workspace root
cargo run --release -p nes_gui
```

Or build only the binary:

```bash
cargo build --release -p nes_gui
target/release/nes_gui
```

Then load a ROM with `File > Load` (or click a tile on the Home view). `.nes` files (iNES / NES 2.0) are supported; the core implements mappers 0 (NROM), 1 (MMC1), 2 (UxROM), 3 (CNROM), 4 (MMC3), 5 (MMC5), 7 (AxROM), 21/22/23/25 (VRC2/VRC4 family), 28 (Action53), 34 (BNROM/NINA-001) and 87 (J87).

<details>
<summary><h3>Cross-compile for Windows (from Linux)</h3></summary>

```bash
just build-nes_gui-windows
```

This builds `target/x86_64-pc-windows-gnu/<profile>/nes_gui.exe` and audits the result (Windows GUI subsystem, system-DLL-only imports). It needs the MinGW-w64 toolchain (`x86_64-w64-mingw32-gcc`); the recipe fails fast with install hints if it is missing.

</details>

## Controls

### Default controller bindings

| | Player 1 (Port A) | Player 2 (Port B) |
| --- | --- | --- |
| Keyboard | `Z` A · `X` B · `Space` Select · `Enter` Start · Arrows D-pad | _(unbound)_ |
| Gamepad | South A · East B · Select/Start · D-pad (left stick also works) | same layout by default |

Remap everything in `Config > Input...`. Unmodified keys bound to a controller win over hotkeys; keys with Ctrl/Alt/Shift/Cmd are hotkey-only.

### Default hotkeys

| Hotkey | Command |
| --- | --- |
| `F5` | Pause / Resume |
| `F11` | Fullscreen |
| `M` | Mute |
| `F2` | Soft Reset |
| `Ctrl+H` | Hard Reset |
| `Ctrl+S` / `Ctrl+L` | Save State / Load State |
| `Ctrl+I` / `Ctrl+K` | Open Input / Hotkeys windows |
| `Ctrl+Q` | Exit |

All of these can be rebound, unbound, or reset to defaults in `Config > Hotkeys...`.

### Rewind defaults

| Action | Controller 1 pad | Keyboard (modal) |
| --- | --- | --- |
| Enter / step back | `Y` (North) | `Backspace` |
| Commit | `A` (South) | `Enter` |
| Cancel | `B` (East) | `Esc` |

## Settings

Almost every preference lives in **one file**: `settings.toml` in the OS config directory for `nes_gui` (resolved via the `directories` crate — e.g. `~/.config/nes_gui/settings.toml` on Linux). The same directory holds `recent_roms.txt`, the `thumbs/` thumbnail store and the `autosaves/` slots used by the Home view.

- Hand-editing is safe by design: a malformed section falls back to its defaults for that launch only and is left untouched on disk, and comments / unknown keys in the file are preserved when the GUI writes.
- A changed GPU adapter selection applies on the next launch; a changed APU sample rate applies live (machine and audio stream are swapped together) and survives ROM loads.
- See [`AGENTS.md`](AGENTS.md) for the per-feature contracts and the ADR that owns each one.

## Workspace

| Crate | Role |
| --- | --- |
| [`nes_core`](../nes_core/AGENTS.md) | Emulation library: microcode 6502 CPU (official + unofficial opcodes), scanline-accurate PPU, 5-channel APU, cartridges/mappers, snapshots |
| [`nes_audio`](../nes_audio/AGENTS.md) | Shared live audio output (per-frame chunker + cpal sink) for the desktop front ends |
| **`nes_gui`** | This crate — the eframe GUI front end |
| [`nescli`](../nescli/AGENTS.md) | CLI tools with wgpu/winit display, terminal output and movie playback |
| `nes_web` + `www/` | WebAssembly build for browser-based emulation |
| `nes_cpu_test` | CLI tool for running CPU test ROMs with exit-code detection |

## Development

```bash
just unit-test   # library unit tests (includes headless egui_kittest GUI tests)
just check       # fmt + clippy + unit/integration tests + feature matrix
```

The GUI tests in [`src/e2e_tests.rs`](src/e2e_tests.rs) drive widgets headlessly (`egui_kittest`) with in-memory configs — no display, audio device, gamepad or GPU needed. The frame shader lives in [`src/frame.wgsl`](src/frame.wgsl); UI strings are in [`locales/en.yml`](locales/en.yml) / [`locales/zh-CN.yml`](locales/zh-CN.yml). GPL-3.0-or-later applies to this crate — see [`LICENSE`](LICENSE); if you adapt a shader or weight table for a Video Filter, follow the provenance policy in [`AGENTS.md`](AGENTS.md).

> [!TIP]
> Start ROM debugging from the status line at the bottom of the window: load failures, save-state errors, pause/halt state and active Turbo/speed modifiers are all reported there.
