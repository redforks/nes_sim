<!-- prettier-ignore -->
<div align="center">

# nes_sim

**A NES emulator with a desktop GUI, CLI, and WebAssembly front end**

[![Rust](https://img.shields.io/badge/Rust-2024-dea584?style=flat-square&logo=rust)](https://www.rust-lang.org/)
[![eframe](https://img.shields.io/badge/eframe-0.38-blue?style=flat-square)](https://github.com/emilk/egui)
[![wgpu](https://img.shields.io/badge/wgpu-30.0.2-blue?style=flat-square)](https://wgpu.rs/)

[English](README.md) · [简体中文](README_CN.md)

[Demos](#demos) • [Features](#features) • [Quick start](#quick-start) • [Controls](#controls) • [Settings](#settings) • [Other front ends](#other-front-ends) • [Development](#development) • [Passed test ROMs](#passed-test-roms)

</div>

`nes_sim` is a Nintendo Entertainment System emulator. The main desktop app, `nes_gui`, plays iNES / NES 2.0 ROMs with live audio, GPU-rendered video with selectable palettes and filters, save states, rewind, remappable keyboard and gamepad input for both controller ports, and an English / 简体中文 interface.

## Demos

Short loops play inline; click a demo to open the full 1080p H.264 MP4 with sound.

| Rewind Mode | Turbo | Playback Speed |
| :---: | :---: | :---: |
| [![Rewind Mode demo](https://nes-gui.pages.dev/demos/rewind.en.webp)](https://nes-gui.pages.dev/demos/rewind.en.mp4) | [![Turbo demo](https://nes-gui.pages.dev/demos/turbo.en.webp)](https://nes-gui.pages.dev/demos/turbo.en.mp4) | [![Playback Speed demo](https://nes-gui.pages.dev/demos/playback-speed.en.webp)](https://nes-gui.pages.dev/demos/playback-speed.en.mp4) |
| Freeze, step back through the rewind buffer, then resume. | Rapid-fire A/B in Latch or Hold mode. | Hold for 4× fast-forward or ¼× slow motion; release for 1×. |

## Features

### Playing games

- **Home view & recent games** — the startup screen is a tile grid of recently played games (native 256×240 thumbnails, last-played / auto-save datetime). Tiles with an auto-save slot offer **Continue** (restore where you left off) and **Replay** (fresh load from power-on); other tiles offer **Replay**. Leaving a game — entering Home, exiting, or loading another ROM — captures its auto-save and thumbnail automatically. The corner ✕ removes an entry (with confirmation) without touching the ROM file itself. `File > Recent ROMs` is also available as a plain menu.
- **Save / Load State** (`File`, `Ctrl+S` / `Ctrl+L` by default) — states are written transactionally as a GUI envelope (the ROM's canonical path plus the core snapshot). Loading a state for a different ROM switches ROMs automatically; any failure leaves the running machine untouched.
- **Pause / Resume** (`Control`, `F5` by default) — runtime-only, freezes the machine and suspends input, independently of rewind.
- **Rewind Mode** — hold or tap the rewind binding (Controller 1 pad **Y / A / B** by default, or modal keyboard **Backspace / Enter / Esc**) to scrub back through a rolling in-memory snapshot history (a frame captured every 12 frames), then commit or cancel. Depth is adjustable from 5–60 seconds (default 10 s) in `Config > Rewind...`, with an enable toggle, on-screen overlay and a memory estimate.
- **Hard / Soft Reset** and **Mute** from the `Control` menu (hotkeys below).

### Picture

- **GPU rendering** — frames are presented through the GPU. `Config > GPU...` lets you pin a specific GPU adapter (or Automatic); the choice is persisted and applies on the next launch.
- **Palettes** (`Config > Palette`) — five builtins (*NES Default*, *Digital Prime (FBX)*, *Magnum (FBX)*, *Smooth V2 (FBX)*, *NES Classic (FBX)*, with an attribution box) or your own raw 192-byte `.pal` file.
- **Video filters** (`Config > Video Filter`) — 18 choices from **Off** and **Scanlines / CRT-lite / CRT-arcade / LCD grid** to pixel-art scalers (**Scale2x/3x/4x, ScaleFX, HQ2x/3x/4x, xBR-lv3, Super xBR, xBR-Hybrid, 2xSaI, Super 2xSaI, Super Eagle**) at their native scales.
- **Window zoom** (`Config > Zoom`) — *Fit to window* (default) or a fixed integer 1×–9× scale.
- **Fullscreen** (`Config > Fullscreen` or `F11`) — floating, auto-hiding menu bar; `Esc` exits fullscreen only.

### Sound

- **Live audio output** with an output-gain slider and a **Mute** toggle.
- **APU sample rate** — 11025 / 22050 / 32000 / 44100 / 48000 / 96000 Hz (default 48000), applied live to a running game.
- **Stereo options** (mutually exclusive) — the *Stereo Widener* (mono in, widened stereo out, with a width slider) or the *Stereo APU Mix* (true per-channel stereo from the core).
- **APU Monitor** (`Config > APU Monitor...`) — a live scope of the five APU channels (Pulse 1/2, Triangle, Noise, DMC) plus the mixed output, with min/max readouts and freeze.

### Input

- **Two controller ports, keyboard and gamepad** — every NES button on both ports can be remapped by capture (`Config > Input...`), with conflict notices when a key/button is already taken. Player 1 keyboard defaults: `Z`/`X` = A/B, `Space`/`Enter` = Select/Start, arrow keys = D-pad. Port 2 starts unbound. Gamepad defaults follow the usual South=A / East=B layout on both ports.
- **Port 2 Zapper (mouse)** — `Config > Input...` has a **Device** selector for Port 2: **Gamepad** (the default) or **Zapper**, applied live and persisted across restarts. With Zapper selected, move the mouse over the game picture to aim and click the primary button to fire: only a fresh press starting inside the picture fires (holding does not autofire, and dragging a held pointer in does not fire). Over the picture the cursor is the larger Zapper cursor — a 32x32 logical-point OS cursor bitmap (light arms, dark outline, center gap, hotspot in the exact center, scaled for HiDPI) — including while paused/frozen and over an uncovered part of the picture while a config window is open — in-picture painted rewind/status overlays do not clear it, so it stays over the uncovered picture beneath them; it is the normal OS cursor over GUI menus/windows, outside the picture (letterbox included), on Home/Empty (no ROM loaded), and with Gamepad selected, falling back to the stock crosshair where custom cursor images are unsupported. The pointer is never locked or captured, the cursor is a real OS cursor rather than a reticle drawn into the picture (so it is not clipped at the picture edge), and there is no cursor-size setting. Outside the picture (letterbox included) the aim senses no light, and there is no aiming or firing while paused, rewinding, in a config window, on Home, halted/unloaded, unfocused, or over a GUI surface — clicks there are dropped, never queued. Port 2 keyboard/gamepad/Pad Pin/Turbo input is suppressed while Zapper is selected (the rows stay visible but disabled; bindings, Pad Pin and Turbo settings — including a latched or held Turbo — are preserved and resume on switching back to Gamepad); Port 1 is unchanged. Zapper aim and connection are live host state and are not stored in save states, rewind history, or autosaves. First cut — no remappable Zapper bindings, keyboard/gamepad Zapper controls, extra mouse buttons, autofire, pointer lock, quick-toggle hotkey, or sensitivity settings.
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
- [`just`](https://github.com/casey/just) for the project recipes (`just --list`).
- On Linux: ALSA development headers (for audio), `libudev` development files and `pkg-config` (for gamepads), plus a Wayland or X11 session.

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

Then load a ROM with `File > Open` (or click a tile on the Home view). `.nes` files (iNES / NES 2.0) are supported; the core implements mappers 0 (NROM), 1 (MMC1), 2 (UxROM), 3 (CNROM), 4 (MMC3), 5 (MMC5), 7 (AxROM), 21/22/23/25 (VRC2/VRC4 family), 28 (Action53), 34 (BNROM/NINA-001) and 87 (J87).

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

Remap everything in `Config > Input...`. Unmodified keys bound to a controller win over hotkeys; keys with Ctrl/Alt/Shift/Cmd are hotkey-only. Exception: when the Port 2 **Device** is **Zapper**, Player 2 is driven by the mouse instead (see Port 2 Zapper above), and the Port 2 keyboard/gamepad bindings in the table are inert until you switch the device back to Gamepad.

### Default hotkeys

| Hotkey | Command |
| --- | --- |
| `F5` | Pause / Resume |
| `F11` | Fullscreen |
| `M` | Mute |
| `F2` | Soft Reset |
| `Ctrl+H` | Hard Reset |
| `Ctrl+O` | Open (pick a ROM) |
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

> [!TIP]
> Start ROM debugging from the status line at the bottom of the window: load failures, save-state errors, pause/halt state and active Turbo/speed modifiers are all reported there.

## Settings

Almost every preference lives in **one file**: `settings.toml` in the OS config directory for `nes_gui` (e.g. `~/.config/nes_gui/settings.toml` on Linux). The same directory holds `recent_roms.txt`, the `thumbs/` thumbnail store and the `autosaves/` slots used by the Home view.

- Hand-editing is safe by design: a malformed section falls back to its defaults for that launch only and is left untouched on disk, and comments / unknown keys in the file are preserved when the GUI writes.
- A changed GPU adapter selection applies on the next launch; a changed APU sample rate applies live (machine and audio stream are swapped together) and survives ROM loads.

## Other front ends

| Front end | What it does | Entry point |
| --- | --- | --- |
| `nescli` | Command-line tools: `run` a ROM, `info` to inspect a ROM header, and `convert` FM2 movies to Mesen format; movie playback included | `cargo run -p nescli --release -- <command>` |
| `nes_web` + `www/` | WebAssembly build for browser-based emulation | `just wasm-debug-build`, then `just web-start` |
| `nes_cpu_test` | Test-ROM runner used by the suites below | `cargo run -p nes_cpu_test --release -- -f <test.nes>` |

## Development

```bash
just unit-test   # library unit tests (includes headless egui_kittest GUI tests)
just check       # fmt + clippy + unit/integration tests + feature matrix
just passed      # check + full ROM gate (all suites below)
just --list      # every available recipe
```

## Passed test ROMs

`just passed` runs the full ROM gate. The suites currently covered are:

**CPU**

- `6502_functional_test`
- `instr_misc`
- `instr_test` v3, v5 (`all_instrs`)
- `nes_instr_test`: `01-implied`, `02-immediate`, `03-zero_page`, `04-zp_xy`, `05-absolute`, `06-abs_xy`, `07-ind_x`, `08-ind_y`, `09-branches`, `10-stack`, `11-special`
- `instr_timing`
- `cpu_interrupts_v2`
- `cpu_timing_test6`
- `cpu_dummy_reads`
- `cpu_dummy_writes`: `cpu_dummy_writes_oam`, `cpu_dummy_writes_ppumem`
- `cpu_exec_space`: `test_cpu_exec_space_apu`, `test_cpu_exec_space_ppuio`
- `cpu_reset`: `ram_after_reset`, `registers`
- `branch_timing_tests`: `1.Branch_Basics`, `2.Backward_Branch`, `3.Forward_Branch`
- `nestest`
- `blargg_nes_cpu_test5`: `cpu`, `official`
- `imported_cpu_misc`: `exec_space_apu`, `exec_space_ppuio`, `flag_concurrency`

**PPU**

- `oam_read`, `oam_stress`, `oam3` (`oamtest3`), `ppu_open_bus`
- `ppu_read_buffer` (`test_ppu_read_buffer`)
- `sprite_hit_tests` (2005.10.05): `01.basics`, `02.alignment`, `03.corners`, `04.flip`, `05.left_clip`, `06.right_edge`, `07.screen_bottom`, `08.double_height`, `09.timing_basics`, `10.timing_order`, `11.edge_timing`
- `sprite_overflow_tests`: `1.Basics`, `2.Details`, `3.Timing`, `4.Obscure`, `5.Emulator`
- `scanline`
- `sprdma_and_dmc_dma`: `sprdma_and_dmc_dma`, `sprdma_and_dmc_dma_512`
- `vbl_nmi_timing`: `1.frame_basics`, `2.vbl_timing`, `3.even_odd_frames`, `4.vbl_clear_timing`, `5.nmi_suppression`, `6.nmi_disable`, `7.nmi_timing`
- `ppu_vbl_nmi`
- `nmi_sync`: `demo_ntsc`
- `spr_hit_extra`: `spr_hit_alignment`, `spr_hit_basics`, `spr_hit_corners`, `spr_hit_double_height`, `spr_hit_flip`, `spr_hit_left_clip`, `spr_hit_right_edge`, `spr_hit_screen_bottom`, `09-timing`, `10-timing_order`
- `imported_ppu_visual`: `_240pee`, `color`, `ntsc_torture`, `palette`
- Blargg PPU tests (2005.09.15b): `palette_ram`, `power_up_palette`, `sprite_ram`, `vbl_clear_time`, `vram_access`

**APU**

- `apu_mixer`: `dmc`, `noise`, `square`, `triangle`
- `apu_reset`: `4015_cleared`, `4017_timing`, `4017_written`, `irq_flag_cleared`, `len_ctrs_enabled`, `works_immediately`
- `apu_test`
- `dmc_dma_during_read4`: `dma_4016_read`, `dma_2007_read`, `dma_2007_write`, `read_write_2007`, `double_2007_read`
- Imported APU tests: `apu_env`, `dmc_pitch`, `lin_ctr`, `phase_reset`, `sweep_cutoff`, `sweep_sub`, `test_1`–`test_10`
- Audio pitch captures: `noise_pitch`, `square_pitch`, `triangle_pitch`
- Blargg APU tests (2005.07.30): `01.len_ctr`, `02.len_table`, `03.irq_flag`, `04.clock_jitter`, `05.len_timing_mode0`, `06.len_timing_mode1`, `07.irq_flag_timing`, `08.irq_timing`, `09.reset_timing`, `10.len_halt_timing`, `11.len_reload_timing`
- `dmc_tests`: `buffer_retained`, `latency`, `status`, `status_irq`
- `dpcmletterbox`
- `volume_tests`: `volumes`
- `test_apu_2`: `test_1`–`test_11`

**Mapper**

- `mmc3_test`: `1-clocking`, `2-details`, `3-A12_clocking`, `4-scanline_timing`, `5-MMC3`, `6-MMC6`
- `mmc3_test_2`: `1-clocking`, `2-details`, `3-A12_clocking`, `4-scanline_timing`, `5-MMC3`, `6-MMC3_alt`
- `mmc3_irq_tests`: `1.Clocking`, `2.Details`, `3.A12_clocking`, `4.Scanline_timing`, `5.MMC3_rev_A`, `6.MMC3_rev_B`
- `bntest`: `bntest_h`, `bntest_v`, `bntest_aorom`
- `MMC1_A12`: `mmc1_a12`
- VRC2/VRC4 `vrctests`: `vrctest21s1`, `vrctest21s2`, `vrctest22`, `vrctest23s1`, `vrctest23s2`, `vrctest23s3`, `vrctest25s1`, `vrctest25s2`, `vrctest25s3`
- `big_chr_ram` (MMC3 CHR-RAM banking)
- `mmc5`: `mmc5test` v2 (`mmc5-matrix`, `mmc5-matrix-fill`, `mmc5-matrix-right`), `mmc5exram`, `mmc5test` v1
- `test28` (Action 53)

**Input**

- Zapper tests: `zapper_flip`, `zapper_light`, `zapper_stream`, `zapper_trigger`

> [!NOTE]
> Licensing is per crate: `nes_gui` is GPL-3.0-or-later (see [`nes_gui/LICENSE`](nes_gui/LICENSE)); check the individual crate for its terms.
