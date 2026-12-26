<!-- prettier-ignore -->
<div align="center">

# nes_gui

**基于 Rust、[eframe](https://github.com/emilk/egui)/egui 与 wgpu 构建的桌面 NES 模拟器前端**

[![Rust](https://img.shields.io/badge/Rust-2024-dea584?style=flat-square&logo=rust)](https://www.rust-lang.org/)
[![eframe](https://img.shields.io/badge/eframe-0.38-blue?style=flat-square)](https://github.com/emilk/egui)
[![wgpu](https://img.shields.io/badge/wgpu-30.0.2-blue?style=flat-square)](https://wgpu.rs/)
[![License: GPL-3.0-or-later](https://img.shields.io/badge/License-GPL--3.0--or--later-blue?style=flat-square)](LICENSE)

[English](README.md) · [简体中文](README_CN.md)

[功能](#功能) • [快速开始](#快速开始) • [操作](#操作) • [设置](#设置) • [工作区](#工作区)

</div>

`nes_gui` 是 `nes_sim` 工作区的图形前端（见[仓库根目录](../AGENTS.md)）。它在 `nes_core` 模拟库之上运行 iNES / NES 2.0 ROM，通过 `nes_audio`（cpal）输出实时音频；画面由 GPU 渲染，可选择调色板与视频滤镜；两个手柄端口的键盘与游戏手柄输入均可重映射；并提供存档状态、回溯（Rewind）以及一键继续的「主页」最近游戏视图。

> [!NOTE]
> 本 README 聚焦于 `nes_gui`。模拟架构（CPU、PPU、APU、Mapper、逐帧执行）见 [`nes_core/AGENTS.md`](../nes_core/AGENTS.md) 与 [`docs/adr/`](../docs/adr/) 中的 ADR。

## 功能

### 畅玩游戏

- **主页与最近游戏** —— 启动画面是最近游玩过的游戏磁贴网格（原生 256×240 缩略图，以及上次游玩 / 自动存档时间）。带自动存档磁贴提供两个操作：**继续**（回到离开时的状态）和**重玩**（从开机状态全新载入）；没有自动存档的磁贴则只提供**重玩**。离开游戏时（进入主页、退出应用或载入另一个 ROM）会自动为该游戏捕获自动存档并刷新缩略图。磁贴右上角的 ✕（带确认弹窗）仅删除该条目、缩略图与自动存档，不会动 ROM 文件本身。菜单 `文件 > 最近 ROM` 也同样可用。
- **保存 / 读取状态**（`文件` 菜单，默认 `Ctrl+S` / `Ctrl+L`）—— 状态以事务方式写入一个 GUI 信封文件（ROM 的规范化路径 + 核心快照）。读取不属于当前 ROM 的状态时会自动切换 ROM；任何失败都不会影响正在运行的机器。
- **暂停 / 继续**（`控制` 菜单，默认 `F5`）—— 仅运行时有效：冻结机器并挂起输入，且与回溯模式彼此独立。
- **回溯模式（Rewind Mode）** —— 按住或点按回溯绑定（默认：1 号手柄的 **Y / A / B** 键，或键盘模态键 **Backspace / Enter / Esc**），在滚动的内存快照历史中向后翻看（每 12 帧捕获一帧），然后提交或取消。在 `配置 > 回溯...` 中可调节深度（5–60 秒，默认 10 秒）、开关该功能、是否显示覆盖层，并查看内存估算。
- **硬重置 / 软重置** 与**静音**位于 `控制` 菜单（快捷键见下）。

### 画面

- **GPU 渲染** —— 帧通过自定义 wgpu 着色器（`src/frame.wgsl`）呈现。`配置 > GPU...` 可指定某个 GPU 适配器（或自动选择）；该选择会被持久化，并在下次启动时生效。
- **调色板**（`配置 > 调色板`）—— 五款内置调色板（*NES Default*、*Digital Prime (FBX)*、*Magnum (FBX)*、*Smooth V2 (FBX)*、*NES Classic (FBX)*，附署名说明框），或载入你自己的 192 字节原始 `.pal` 文件。
- **视频滤镜**（`配置 > 视频滤镜`）—— 共 18 种：从**关闭**与**扫描线 / CRT-lite / CRT-arcade / LCD grid**，到按原生倍率工作的像素画缩放器（**Scale2x/3x/4x、ScaleFX、HQ2x/3x/4x、xBR-lv3、Super xBR、xBR-Hybrid、2xSaI、Super 2xSaI、Super Eagle**）。
- **窗口缩放**（`配置 > 缩放`）—— *适应的窗口*（默认）或固定整数倍率 1×–9×。
- **全屏**（`配置 > 全屏` 或 `F11`）—— 浮动菜单栏会自动隐藏；`Esc` 仅用于退出全屏。

### 声音

- **cpal 实时输出**，带输出增益滑杆与**静音**开关（见 [`../nes_audio`](../nes_audio/AGENTS.md)）。
- **APU 采样率** —— 11025 / 22050 / 32000 / 44100 / 48000 / 96000 Hz（默认 48000），对运行中的游戏即时生效。
- **立体声选项**（两者互斥）—— *立体声扩展器（Stereo Widener）*（单声道输入、扩展为立体声，带宽度滑杆）或*立体声 APU 混音（Stereo APU Mix）*（来自核心的逐声道真立体声）。
- **APU 监视器**（`配置 > APU 监视器...`）—— 实时显示五个 APU 声道（Pulse 1/2、Triangle、Noise、DMC）与混合输出的波形，带最小/最大读数，并可冻结。

### 输入

- **双端口，键盘与游戏手柄** —— 两个端口上的每个 NES 按键都可在 `配置 > 输入...` 中通过捕获方式重映射，冲突时会有提示。玩家 1 的键盘默认布局：`Z`/`X` = A/B，`Space`/`Enter` = Select/Start，方向键 = 十字键。玩家 2 默认未绑定。两个端口的手柄默认均为常见的 South=A / East=B 布局。
- **手柄引脚（Pad Pins）** —— 可将某个已连接的手柄固定分配给某个端口，或保持自动。
- **Turbo（连发）** —— 每个端口都可为 A、B 分别设置 Turbo，并可选择**锁存（Latch）**模式（按一下切换连发，默认）或**直按（Hold）**模式（仅在按住时连发）。默认：手柄 LT = Turbo A、RT = Turbo B，键盘 Turbo 键未绑定。
- **播放速度** —— 按住玩家 1 的速度绑定（默认手柄 **LT2** = 快速 4×、**RT2** = 慢速 ¼×；同时按下或都不按为 1×）可临时加速或减速。非 1× 速度时音频会被静音。

### 界面

- **语言** —— English / 简体中文（`配置 > 语言`），会持久保存；首次运行时跟随操作系统语言，中文界面自动启用 CJK 系统字体回退。
- **主题** —— 窗口界面外观：跟随系统 / 深色 / 浅色（`配置 > 主题`），立即生效；「跟随系统」会实时响应操作系统外观。（游戏画面本身由上述视频调色板决定。）
- **字体** —— 全局界面文字大小（8–32，默认 13）与系统字体族（`配置 > 字体...`），附实时预览。
- **快捷键** —— 每个 GUI 命令都可在 `配置 > 快捷键...` 中重新绑定一个键盘快捷键，并持久保存。带修饰键的按键（Ctrl/Alt/Shift/Cmd）专属于快捷键，永远不会被发送给手柄。
- **闲置抑制** —— 游戏运行期间会自动阻止屏幕保护与系统闲置睡眠；暂停、回溯或最小化时自动释放。

## 快速开始

### 前置条件

- 当前稳定版 Rust 工具链（工作区使用 edition 2024）。
- Linux 下：ALSA 开发头文件（供 `cpal` 音频）、`libudev` 开发文件与 `pkg-config`（供 `gilrs` 游戏手柄），以及 Wayland 或 X11 会话。

> [!IMPORTANT]
> Debian/Ubuntu 下的相关开发包通常是 `libasound2-dev`、`libudev-dev` 与 `pkg-config`，但具体包名会因发行版与版本而异。

### 构建与运行

```bash
# 在工作区根目录执行
cargo run --release -p nes_gui
```

或只构建二进制：

```bash
cargo build --release -p nes_gui
target/release/nes_gui
```

然后通过主页磁贴或 `文件 > 加载` 打开 ROM。支持 `.nes` 文件（iNES / NES 2.0）；核心已实现 Mapper 0（NROM）、1（MMC1）、2（UxROM）、3（CNROM）、4（MMC3）、5（MMC5）、7（AxROM）、21/22/23/25（VRC2/VRC4 系列）、28（Action53）、34（BNROM/NINA-001）与 87（J87）。

<details>
<summary><h3>交叉编译 Windows 版本（在 Linux 上）</h3></summary>

```bash
just build-nes_gui-windows
```

该命令会构建出 `target/x86_64-pc-windows-gnu/<profile>/nes_gui.exe` 并审计产物（Windows GUI 子系统、仅系统 DLL 导入）。需要 MinGW-w64 工具链（`x86_64-w64-mingw32-gcc`）；缺失时该命令会快速失败并给出安装提示。

</details>

## 操作

### 默认控制器绑定

| | 玩家 1（A 端口） | 玩家 2（B 端口） |
| --- | --- | --- |
| 键盘 | `Z` A · `X` B · `Space` Select · `Enter` Start · 方向键十字键 | _（未绑定）_ |
| 游戏手柄 | South=A · East=B · Select/Start · 十字键（左摇杆同样有效） | 默认布局相同 |

全部可在 `配置 > 输入...` 中重映射。未加修饰键且已绑定到控制器的按键优先于快捷键；带 Ctrl/Alt/Shift/Cmd 的按键仅用于快捷键。

### 默认快捷键

| 快捷键 | 命令 |
| --- | --- |
| `F5` | 暂停 / 继续 |
| `F11` | 全屏 |
| `M` | 静音 |
| `F2` | 软重置 |
| `Ctrl+H` | 硬重置 |
| `Ctrl+S` / `Ctrl+L` | 保存状态 / 读取状态 |
| `Ctrl+I` / `Ctrl+K` | 打开输入 / 快捷键窗口 |
| `Ctrl+Q` | 退出 |

以上均可在 `配置 > 快捷键...` 中重新绑定、解除绑定或恢复默认。

### 回溯默认绑定

| 动作 | 1 号手柄 | 键盘（模态） |
| --- | --- | --- |
| 进入 / 向后翻看 | `Y`（North） | `Backspace` |
| 提交 | `A`（South） | `Enter` |
| 取消 | `B`（East） | `Esc` |

## 设置

几乎所有偏好都存放在**同一个文件**里：操作系统配置目录下的 `settings.toml`（通过 `directories` crate 解析，例如 Linux 上的 `~/.config/nes_gui/settings.toml`）。同目录下还有主页视图使用的 `recent_roms.txt`、`thumbs/` 缩略图目录与 `autosaves/` 自动存档目录。

- 手工编辑是安全的：某一段损坏时仅在本次启动时回退到该段默认值，磁盘上的文本不会被改动；GUI 写回时也会保留文件中的注释与未知键。
- GPU 适配器选择在下次启动时生效；APU 采样率的更改即时生效（机器与音频流一起切换），且在切换 ROM 后保持。
- 各功能的详细契约见 [`AGENTS.md`](AGENTS.md)，每项决策所属的 ADR 也记录在那里。

## 工作区

| Crate | 角色 |
| --- | --- |
| [`nes_core`](../nes_core/AGENTS.md) | 模拟库：微码 6502 CPU（官方 + 非官方指令）、扫描线精确的 PPU、5 声道 APU、卡带/Mapper、快照 |
| [`nes_audio`](../nes_audio/AGENTS.md) | 桌面前端共享的实时音频输出（按帧分块 + cpal 后端） |
| **`nes_gui`** | 本 crate —— eframe 图形前端 |
| [`nescli`](../nescli/AGENTS.md) | 命令行工具：wgpu/winit 显示、终端输出与电影播放 |
| `nes_web` + `www/` | 面向浏览器的 WebAssembly 构建 |
| `nes_cpu_test` | 运行 CPU 测试 ROM 并检测退出码的 CLI 工具 |

## 开发

```bash
just unit-test   # 库单元测试（包括无头 egui_kittest GUI 测试）
just check       # fmt + clippy + 单元/集成测试 + feature 矩阵
```

GUI 测试位于 [`src/e2e_tests.rs`](src/e2e_tests.rs)，使用 `egui_kittest` 以内存配置无头驱动控件——无需显示器、音频设备、游戏手柄或 GPU。帧着色器在 [`src/frame.wgsl`](src/frame.wgsl)；界面文案在 [`locales/en.yml`](locales/en.yml) / [`locales/zh-CN.yml`](locales/zh-CN.yml)。本 crate 采用 GPL-3.0-or-later，见 [`LICENSE`](LICENSE)；若需为视频滤镜改编着色器或权重表，请遵循 [`AGENTS.md`](AGENTS.md) 中的出处政策。

> [!TIP]
> 调试 ROM 时可先看窗口底部的状态行：载入失败、状态保存错误、暂停/停滞状态，以及当前生效的 Turbo / 速度修饰都会显示在那里。
