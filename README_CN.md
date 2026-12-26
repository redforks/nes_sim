<!-- prettier-ignore -->
<div align="center">

# nes_sim

**Rust 编写的 NES 模拟器工作区 —— 核心库加桌面 GUI、命令行与 WebAssembly 前端**

[![Rust](https://img.shields.io/badge/Rust-2024-dea584?style=flat-square&logo=rust)](https://www.rust-lang.org/)
[![eframe](https://img.shields.io/badge/eframe-0.38-blue?style=flat-square)](https://github.com/emilk/egui)
[![wgpu](https://img.shields.io/badge/wgpu-30.0.2-blue?style=flat-square)](https://wgpu.rs/)

[English](README.md) · [简体中文](README_CN.md)

[功能](#功能) • [快速开始](#快速开始) • [前端](#前端) • [工作区](#工作区) • [开发](#开发)

</div>

`nes_sim` 是一个用 Rust 编写的 Nintendo Entertainment System（NES）模拟器。模拟本身位于 [`nes_core`](nes_core/AGENTS.md) 库中 —— 微码实现的 6502 CPU、扫描线精度的 PPU、五声道 APU 与卡带/Mapper 系统 —— 并通过单一的逐帧契约（`FrameOutput`：像素、单声道或立体声音频样本、状态）逐帧驱动。在这个核心之上，多个前端共享同一台虚拟机器：桌面应用 [`nes_gui`](nes_gui/README.md)、命令行工具 [`nescli`](nescli/AGENTS.md)、用于浏览器的 WebAssembly 构建（[`nes_web`](nes_web/src/lib.rs) + [`www/`](www/)），以及用于对核心运行 CPU/PPU/APU 测试 ROM 的 [`nes_cpu_test`](nes_cpu_test/AGENTS.md) 工具。

> [!NOTE]
> 本 README 是工作区总览。各 crate 的契约见其各自的 `AGENTS.md`；领域术语见 [`GLOSSARY.md`](GLOSSARY.md)，设计决策见 [`docs/adr/`](docs/adr/)，代码审查规则见 [`CODING_STANDARDS.md`](CODING_STANDARDS.md)。

## 功能

### 模拟核心（`nes_core`）

- **微码 6502 CPU** —— 支持全部官方与非官方指令、周期精确的时序与中断处理（包括 CLI/PLP/SEI 延迟角落情形），并提供插件钩子供测试工具检测结果。
- **扫描线精度 PPU** —— 3:1 的 PPU:CPU 时钟比、由专用进入 VBlank 事件产生的 NMI、由 PPU 持有的 256×240 RGBA 帧缓冲（逐帧零拷贝提供），以及带灰度与色调强调的调色板处理。
- **五声道 APU** —— Pulse 1/2、Triangle、Noise 与 DMC，逐帧混音；默认单声道，可选真立体声混音（交错左右声道），GUI 的 APU 监视器还可选用逐声道波形追踪。采样率是构建参数（默认 44_100 Hz；GUI 提供更多选项）。
- **卡带与 Mapper** —— 支持 iNES / NES 2.0，包括 Mapper 0（NROM）、1（MMC1）、2（UxROM）、3（CNROM）、4（MMC3）、5（MMC5，含其额外音频声道）、7（AxROM）、VRC2/VRC4 系列（21/22/23/25）、28（Action53）、34（BNROM/NINA-001）与 87（J87）。
- **快照** —— 在帧边界（扫描线 241、第 2–4 点）保存/读取并校验版本；软重置保留画面，硬重置使帧缓冲回到不透明黑色。
- **核心依赖极少**：除 `image`/`log` 外不依赖 `std`，因此同一台虚拟机既能跑在桌面上，也能跑在 WebAssembly 中。

### 前端

- **`nes_gui`** —— 主桌面前端（eframe/egui + wgpu）：带最近游戏与自动存档的主页、存档状态、回溯、GPU 视频滤镜与调色板、双端口可重映射键盘/手柄输入、连发与播放速度、带立体声选项的 cpal 实时音频，以及 English/简体中文界面。详见 [`nes_gui/README.md`](nes_gui/README_CN.md)。
- **`nescli`** —— 命令行工具：`run` 运行 ROM（wgpu/Wayland 窗口或终端/无显示输出）、`info` 查看 ROM 头信息、`convert` 把 FM2 电影转换为 Mesen 格式；包含电影播放、录制与 cpal 音频。
- **`nes_web` + `www/`** —— WebAssembly 构建及其网页，通过 Canvas 渲染在浏览器中运行同一核心。
- **`nes_cpu_test`** —— 带退出码检测与死循环破解的测试 ROM 运行器，供 `just` 的 ROM 测试配方使用（6502 功能测试、blargg 的 PPU/APU 测试套件、nestest，以及 Mapper 与时序测试）。
- **`nes_audio`** —— 桌面前端共享的实时音频输出：逐帧分块器加可选的 cpal 输出端（重采样、立体声扩展、队列压力策略）。

## 快速开始

### 前置条件

- 当前稳定版 Rust 工具链（工作区使用 edition 2024）。
- 项目配方工具 [`just`](https://github.com/casey/just)（`just --list`）。
- Linux 下桌面前端所需：ALSA 开发头文件（供 `cpal` 音频）、`libudev` 开发文件与 `pkg-config`（供 `nes_gui` 的 `gilrs` 手柄），以及 Wayland 或 X11 会话。Debian/Ubuntu 下通常为 `libasound2-dev`、`libudev-dev` 与 `pkg-config`（各发行版包名可能不同）。

### 构建全部

```bash
cargo build --release              # 全部工作区 crate
```

### 运行 GUI

```bash
cargo run --release -p nes_gui     # 然后在「文件 > 加载」中打开 .nes ROM（iNES / NES 2.0）
```

### 运行命令行工具

```bash
cargo run -p nescli --release -- info  game.nes   # 查看 ROM 头信息
cargo run -p nescli --release -- run   game.nes   # 运行游戏（窗口或终端）
cargo run -p nescli --release -- convert movie.fm2 # FM2 → Mesen 电影
```

### 在浏览器中运行

```bash
just wasm-debug-build              # 构建 WASM 包（需要 wasm-pack）
just web-start                     # 构建并用开发服务器提供 www/
```

<details>
<summary><h3>从 Linux 交叉编译 Windows 版 nes_gui</h3></summary>

```bash
just build-nes_gui-windows
```

该命令会构建出 `target/x86_64-pc-windows-gnu/<profile>/nes_gui.exe` 并审计产物（Windows GUI 子系统、仅系统 DLL 导入）。需要 MinGW-w64 工具链（`x86_64-w64-mingw32-gcc`）；缺失时该命令会快速失败并给出安装提示。

</details>

## 前端

| 前端 | 入口 | 说明 |
| --- | --- | --- |
| `nes_gui` | `cargo run --release -p nes_gui` | 默认图形前端；操作、设置与功能见 [`nes_gui/README_CN.md`](nes_gui/README_CN.md) |
| `nescli` | `cargo run -p nescli --release -- <命令>` | `info` / `run` / `convert`；wgpu、Wayland 与终端输出端，电影播放 |
| `nes_web` + `www/` | `just web-start` | 浏览器构建：Canvas 渲染、Web Audio 输出 |
| `nes_cpu_test` | `cargo run -p nes_cpu_test --release -- -f <test.nes>` | 测试 ROM 工具；大多数 ROM 套件都由 `just` 配方封装 |

## 工作区

| Crate | 角色 | 指南 |
| --- | --- | --- |
| [`nes_core`](nes_core/AGENTS.md) | 模拟库：微码 6502 CPU、扫描线精度 PPU、五声道 APU、卡带/Mapper、快照 | [`nes_core/AGENTS.md`](nes_core/AGENTS.md) |
| [`nes_audio`](nes_audio/AGENTS.md) | 桌面前端共享的实时音频输出（逐帧分块 + cpal 输出端） | [`nes_audio/AGENTS.md`](nes_audio/AGENTS.md) |
| [`nes_gui`](nes_gui/README_CN.md) | eframe 图形前端：主页、存档状态、回溯、滤镜、可重映射输入、双语界面 | [`nes_gui/README_CN.md`](nes_gui/README_CN.md) |
| [`nescli`](nescli/AGENTS.md) | 带 wgpu/winit 显示、终端输出与电影播放的命令行工具 | [`nescli/AGENTS.md`](nescli/AGENTS.md) |
| `nes_web` + `www/` | 面向浏览器的 WebAssembly 构建与网页 | [`nes_web/src/`](nes_web/src/) |
| [`nes_cpu_test`](nes_cpu_test/AGENTS.md) | 带退出码检测的 CPU/PPU/APU 测试 ROM 命令行工具 | [`nes_cpu_test/AGENTS.md`](nes_cpu_test/AGENTS.md) |

每个 crate 都有自己的 `AGENTS.md`，记录其子系统的契约 —— 动某个 crate 前先读其指南。

## 开发

```bash
just unit-test   # 工作区库单元测试
just check       # 格式检查 + clippy + 单元/集成测试 + feature 矩阵
just passed      # check + 完整 ROM 门禁（全部测试 ROM 套件）
just --list      # 全部配方，包括逐套件 ROM 测试与性能分析
```

- ROM 门禁（`just passed` 与各 `passed_*` 配方）通过 `nes_cpu_test` 让核心跑经典测试套件 —— 6502 功能/指令/时序测试、blargg 的 PPU 与 APU 套件、nestest 与 Mapper IRQ 测试。
- 性能分析配方（`just profile`、`just profile-cachegrind`、`just profile-report`）在 `perf` 下采样模拟器，定位热点路径。
- 领域术语定义在 [`GLOSSARY.md`](GLOSSARY.md)；架构决策记录为 [`docs/adr/`](docs/adr/) 中的 ADR；编码与审查规则见 [`CODING_STANDARDS.md`](CODING_STANDARDS.md)。

> [!NOTE]
> 许可证按 crate 而定：`nes_gui` 采用 GPL-3.0-or-later（见 [`nes_gui/LICENSE`](nes_gui/LICENSE)）；其余 crate 请查其各自条款。
