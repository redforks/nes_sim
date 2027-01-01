<!-- prettier-ignore -->
<div align="center">

# nes_sim

**带桌面 GUI、命令行与 WebAssembly 前端的 NES 模拟器**

[![Rust](https://img.shields.io/badge/Rust-2024-dea584?style=flat-square&logo=rust)](https://www.rust-lang.org/)
[![eframe](https://img.shields.io/badge/eframe-0.38-blue?style=flat-square)](https://github.com/emilk/egui)
[![wgpu](https://img.shields.io/badge/wgpu-30.0.2-blue?style=flat-square)](https://wgpu.rs/)

[English](README.md) · [简体中文](README_CN.md)

[演示](#演示) • [功能](#功能) • [快速开始](#快速开始) • [操作](#操作) • [设置](#设置) • [其他前端](#其他前端) • [开发](#开发) • [已通过的测试 ROM](#已通过的测试-rom)

</div>

`nes_sim` 是一个 Nintendo Entertainment System（NES）模拟器。主桌面应用 `nes_gui` 支持运行 iNES / NES 2.0 ROM，提供实时音频、GPU 渲染画面与可选调色板/视频滤镜、存档状态、倒带、双端口的可重映射键盘与游戏手柄输入，以及 English / 简体中文界面。

## 演示

演示以循环动态图内嵌播放；点击即可打开完整的 1080p H.264 MP4 视频（带声音）。

| 倒带模式 | Turbo（连发） | 播放速度 |
| :---: | :---: | :---: |
| [![倒带模式演示](https://nes-gui.pages.dev/demos/rewind.zh-CN.webp)](https://nes-gui.pages.dev/demos/rewind.zh-CN.mp4) | [![Turbo 连发演示](https://nes-gui.pages.dev/demos/turbo.zh-CN.webp)](https://nes-gui.pages.dev/demos/turbo.zh-CN.mp4) | [![播放速度演示](https://nes-gui.pages.dev/demos/playback-speed.zh-CN.webp)](https://nes-gui.pages.dev/demos/playback-speed.zh-CN.mp4) |
| 冻结画面，在倒带缓冲中向后回退，然后继续。 | 锁存 / 直按两种模式下的 A/B 连发。 | 按住加速 4× 或减速 ¼×，松开恢复 1×。 |

## 功能

### 游玩

- **主页与最近游戏** —— 启动画面是最近游玩过的游戏磁贴网格（原生 256×240 缩略图，以及上次游玩 / 自动存档时间）。带自动存档磁贴提供两个操作：**继续**（回到离开时的状态）和**重玩**（从开机状态全新载入）；没有自动存档的磁贴则只提供**重玩**。离开游戏时（进入主页、退出应用或载入另一个 ROM）会自动为该游戏捕获自动存档并刷新缩略图。磁贴右上角的 ✕（带确认弹窗）仅删除该条目、缩略图与自动存档，不会动 ROM 文件本身。菜单 `文件 > 最近 ROM` 也同样可用。
- **保存 / 读取状态**（`文件` 菜单，默认 `Ctrl+S` / `Ctrl+L`）—— 状态以事务方式写入一个 GUI 信封文件（ROM 的规范化路径 + 核心快照）。读取不属于当前 ROM 的状态时会自动切换 ROM；任何失败都不会影响正在运行的机器。
- **暂停 / 继续**（`控制` 菜单，默认 `F5`）—— 仅运行时有效：冻结机器并挂起输入，且与倒带模式彼此独立。
- **倒带模式（Rewind Mode）** —— 按住或点按倒带绑定（默认：1 号手柄的 **Y / A / B** 键，或键盘模态键 **Backspace / Enter / Esc**），在滚动的内存快照历史中向后翻看（每 12 帧捕获一帧），然后提交或取消。在 `配置 > 倒带...` 中可调节深度（5–60 秒，默认 10 秒）、开关该功能、是否显示覆盖层，并查看内存估算。
- **硬重置 / 软重置** 与**静音**位于 `控制` 菜单（快捷键见下）。

### 画面

- **GPU 渲染** —— 画面由 GPU 呈现。`配置 > GPU...` 可指定某个 GPU 适配器（或自动选择）；该选择会被持久化，并在下次启动时生效。
- **调色板**（`配置 > 调色板`）—— 五款内置调色板（*NES Default*、*Digital Prime (FBX)*、*Magnum (FBX)*、*Smooth V2 (FBX)*、*NES Classic (FBX)*，附署名说明框），或载入你自己的 192 字节原始 `.pal` 文件。
- **视频滤镜**（`配置 > 视频滤镜`）—— 共 18 种：从**关闭**与**扫描线 / CRT-lite / CRT-arcade / LCD grid**，到按原生倍率工作的像素画缩放器（**Scale2x/3x/4x、ScaleFX、HQ2x/3x/4x、xBR-lv3、Super xBR、xBR-Hybrid、2xSaI、Super 2xSaI、Super Eagle**）。
- **窗口缩放**（`配置 > 缩放`）—— *适应的窗口*（默认）或固定整数倍率 1×–9×。
- **全屏**（`配置 > 全屏` 或 `F11`）—— 浮动菜单栏会自动隐藏；`Esc` 仅用于退出全屏。

### 声音

- **实时音频输出**，带输出增益滑杆与**静音**开关。
- **APU 采样率** —— 11025 / 22050 / 32000 / 44100 / 48000 / 96000 Hz（默认 48000），对运行中的游戏即时生效。
- **立体声选项**（两者互斥）—— *立体声扩展器（Stereo Widener）*（单声道输入、扩展为立体声，带宽度滑杆）或*立体声 APU 混音（Stereo APU Mix）*（来自核心的逐声道真立体声）。
- **APU 监视器**（`配置 > APU 监视器...`）—— 实时显示五个 APU 声道（Pulse 1/2、Triangle、Noise、DMC）与混合输出的波形，带最小/最大读数，并可冻结。

### 输入

- **双端口，键盘与游戏手柄** —— 两个端口上的每个 NES 按键都可在 `配置 > 输入...` 中通过捕获方式重映射，冲突时会有提示。玩家 1 的键盘默认布局：`Z`/`X` = A/B，`Space`/`Enter` = Select/Start，方向键 = 十字键。玩家 2 默认未绑定。两个端口的手柄默认均为常见的 South=A / East=B 布局。
- **2 号端口光线枪（鼠标）** —— `配置 > 输入...` 中有 2 号端口的**设备**选择器：**手柄**（默认）或 **光线枪**，即时生效并持久保存，重启后仍有效。选中光线枪后，在游戏画面上方移动鼠标瞄准、点击主按钮发射：只有从画面内部开始的全新按下才会发射（按住不会连发，把已按住的指针拖入画面也不会发射）。画面上方的光标为更大的光线枪光标——一个 32x32 逻辑点的操作系统光标位图（浅色臂、深色描边、中心留空，热点位于正中心，并随 HiDPI 像素密度缩放）——暂停/冻结时亦然，配置窗口打开时在未被遮挡的画面部分亦然，画面内绘制的倒带/状态覆盖层也不会清除它、未被遮挡的画面上仍显示；在 GUI 菜单/窗口上方、画面之外（包括黑边）、主页/空视图（未加载 ROM）以及选中手柄时则为普通光标，在不支持自定义光标图像的后端回退为系统十字形光标。指针不会锁定或捕获；该光标是真正的系统光标而非绘制进画面的准星（因此不会在画面边缘被裁剪），也没有光标大小设置。画面之外（包括黑边）瞄准不检测光线；暂停、倒带、配置窗口、主页、停滞/未加载、窗口失去焦点或指针在 GUI 界面上方时不瞄准、不发射——此时的点击会被丢弃，绝不排队补发。选中光线枪期间 2 号端口的键盘/手柄/Pad Pins/Turbo 输入被抑制（对应行仍可见但禁用；绑定、Pad Pin 与 Turbo 设置——包括已锁定或按住的 Turbo——完整保留，切回手柄即恢复）；1 号端口不受影响。光线枪瞄准与连接是实时主机状态，不写入保存状态、倒带历史或自动存档。首个版本不支持：可重映射的光线枪绑定、键盘/手柄光线枪控制、额外鼠标按键、连发、指针锁定、快速切换快捷键或灵敏度设置。
- **手柄引脚（Pad Pins）** —— 可将某个已连接的手柄固定分配给某个端口，或保持自动。
- **Turbo（连发）** —— 每个端口都可为 A、B 分别设置 Turbo，并可选择**锁存（Latch）**模式（按一下切换连发，默认）或**直按（Hold）**模式（仅在按住时连发）。默认：手柄 LT = Turbo A、RT = Turbo B，键盘 Turbo 键未绑定。
- **播放速度** —— 按住玩家 1 的速度绑定（默认手柄 **LT2** = 快速 4×、**RT2** = 慢速 ¼×；同时按下或都不按为 1×）可临时加速或减速。非 1× 速度时音频会被静音。

### 界面

- **语言** —— English / 简体中文（`配置 > 语言`），会持久保存；首次运行时跟随操作系统语言，中文界面自动启用 CJK 系统字体回退。
- **主题** —— 窗口界面外观：跟随系统 / 深色 / 浅色（`配置 > 主题`），立即生效；「跟随系统」会实时响应操作系统外观。（游戏画面本身由上述视频调色板决定。）
- **字体** —— 全局界面文字大小（8–32，默认 13）与系统字体族（`配置 > 字体...`），附实时预览。
- **快捷键** —— 每个 GUI 命令都可在 `配置 > 快捷键...` 中重新绑定一个键盘快捷键，并持久保存。带修饰键的按键（Ctrl/Alt/Shift/Cmd）专属于快捷键，永远不会被发送给手柄。
- **闲置抑制** —— 游戏运行期间会自动阻止屏幕保护与系统闲置睡眠；暂停、倒带或最小化时自动释放。

## 快速开始

### 前置条件

- 当前稳定版 Rust 工具链（工作区使用 edition 2024）。
- 项目配方工具 [`just`](https://github.com/casey/just)（`just --list`）。
- Linux 下：ALSA 开发头文件（供音频使用）、`libudev` 开发文件与 `pkg-config`（供游戏手柄使用），以及 Wayland 或 X11 会话。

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

然后通过 `文件 > 加载` 或主页磁贴打开 ROM。支持 `.nes` 文件（iNES / NES 2.0）；核心已实现 Mapper 0（NROM）、1（MMC1）、2（UxROM）、3（CNROM）、4（MMC3）、5（MMC5）、7（AxROM）、21/22/23/25（VRC2/VRC4 系列）、28（Action53）、34（BNROM/NINA-001）与 87（J87）。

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

全部可在 `配置 > 输入...` 中重映射。未加修饰键且已绑定到控制器的按键优先于快捷键；带 Ctrl/Alt/Shift/Cmd 的按键仅用于快捷键。例外：当 2 号端口的**设备**为**光线枪**时，玩家 2 改由鼠标驱动（见上方「2 号端口光线枪」），表中 2 号端口的键盘/手柄绑定在切回手柄之前不起作用。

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

### 倒带默认绑定

| 动作 | 1 号手柄 | 键盘（模态） |
| --- | --- | --- |
| 进入 / 向后翻看 | `Y`（North） | `Backspace` |
| 提交 | `A`（South） | `Enter` |
| 取消 | `B`（East） | `Esc` |

> [!TIP]
> 调试 ROM 时可先看窗口底部的状态行：载入失败、状态保存错误、暂停/停滞状态，以及当前生效的 Turbo / 速度修饰都会显示在那里。

## 设置

几乎所有偏好都存放在**同一个文件**里：操作系统配置目录下的 `settings.toml`（例如 Linux 上的 `~/.config/nes_gui/settings.toml`）。同目录下还有主页视图使用的 `recent_roms.txt`、`thumbs/` 缩略图目录与 `autosaves/` 自动存档目录。

- 手工编辑是安全的：某一段损坏时仅在本次启动时回退到该段默认值，磁盘上的文本不会被改动；GUI 写回时也会保留文件中的注释与未知键。
- GPU 适配器选择在下次启动时生效；APU 采样率的更改即时生效（机器与音频流一起切换），且在切换 ROM 后保持。

## 其他前端

| 前端 | 用途 | 入口 |
| --- | --- | --- |
| `nescli` | 命令行工具：`run` 运行 ROM、`info` 查看 ROM 头信息、`convert` 把 FM2 电影转换为 Mesen 格式；包含电影播放 | `cargo run -p nescli --release -- <命令>` |
| `nes_web` + `www/` | 用于浏览器内模拟的 WebAssembly 构建 | `just wasm-debug-build`，然后 `just web-start` |
| `nes_cpu_test` | 供下方测试套件使用的测试 ROM 运行器 | `cargo run -p nes_cpu_test --release -- -f <test.nes>` |

## 开发

```bash
just unit-test   # 库单元测试（包括无头 egui_kittest GUI 测试）
just check       # 格式检查 + clippy + 单元/集成测试 + feature 矩阵
just passed      # check + 完整 ROM 门禁（下方全部测试套件）
just --list      # 全部可用配方
```

## 已通过的测试 ROM

`just passed` 会运行完整 ROM 门禁，目前覆盖的测试套件如下：

**CPU**

- `6502_functional_test`
- `instr_misc`
- `instr_test` v3、v5（`all_instrs`）
- `nes_instr_test`：`01-implied`、`02-immediate`、`03-zero_page`、`04-zp_xy`、`05-absolute`、`06-abs_xy`、`07-ind_x`、`08-ind_y`、`09-branches`、`10-stack`、`11-special`
- `instr_timing`
- `cpu_interrupts_v2`
- `cpu_timing_test6`
- `cpu_dummy_reads`
- `cpu_dummy_writes`：`cpu_dummy_writes_oam`、`cpu_dummy_writes_ppumem`
- `cpu_exec_space`：`test_cpu_exec_space_apu`、`test_cpu_exec_space_ppuio`
- `cpu_reset`：`ram_after_reset`、`registers`
- `branch_timing_tests`：`1.Branch_Basics`、`2.Backward_Branch`、`3.Forward_Branch`
- `nestest`
- `blargg_nes_cpu_test5`：`cpu`、`official`
- `imported_cpu_misc`：`exec_space_apu`、`exec_space_ppuio`、`flag_concurrency`

**PPU**

- `oam_read`、`oam_stress`、`oam3`（`oamtest3`）、`ppu_open_bus`
- `ppu_read_buffer`（`test_ppu_read_buffer`）
- `sprite_hit_tests`（2005.10.05）：`01.basics`、`02.alignment`、`03.corners`、`04.flip`、`05.left_clip`、`06.right_edge`、`07.screen_bottom`、`08.double_height`、`09.timing_basics`、`10.timing_order`、`11.edge_timing`
- `sprite_overflow_tests`：`1.Basics`、`2.Details`、`3.Timing`、`4.Obscure`、`5.Emulator`
- `scanline`
- `sprdma_and_dmc_dma`：`sprdma_and_dmc_dma`、`sprdma_and_dmc_dma_512`
- `vbl_nmi_timing`：`1.frame_basics`、`2.vbl_timing`、`3.even_odd_frames`、`4.vbl_clear_timing`、`5.nmi_suppression`、`6.nmi_disable`、`7.nmi_timing`
- `ppu_vbl_nmi`
- `nmi_sync`：`demo_ntsc`
- `spr_hit_extra`：`spr_hit_alignment`、`spr_hit_basics`、`spr_hit_corners`、`spr_hit_double_height`、`spr_hit_flip`、`spr_hit_left_clip`、`spr_hit_right_edge`、`spr_hit_screen_bottom`、`09-timing`、`10-timing_order`
- `imported_ppu_visual`：`_240pee`、`color`、`ntsc_torture`、`palette`
- Blargg PPU 测试（2005.09.15b）：`palette_ram`、`power_up_palette`、`sprite_ram`、`vbl_clear_time`、`vram_access`

**APU**

- `apu_mixer`：`dmc`、`noise`、`square`、`triangle`
- `apu_reset`：`4015_cleared`、`4017_timing`、`4017_written`、`irq_flag_cleared`、`len_ctrs_enabled`、`works_immediately`
- `apu_test`
- `dmc_dma_during_read4`：`dma_4016_read`、`dma_2007_read`、`dma_2007_write`、`read_write_2007`、`double_2007_read`
- 导入的 APU 测试：`apu_env`、`dmc_pitch`、`lin_ctr`、`phase_reset`、`sweep_cutoff`、`sweep_sub`、`test_1`–`test_10`
- 音频音高校验：`noise_pitch`、`square_pitch`、`triangle_pitch`
- Blargg APU 测试（2005.07.30）：`01.len_ctr`、`02.len_table`、`03.irq_flag`、`04.clock_jitter`、`05.len_timing_mode0`、`06.len_timing_mode1`、`07.irq_flag_timing`、`08.irq_timing`、`09.reset_timing`、`10.len_halt_timing`、`11.len_reload_timing`
- `dmc_tests`：`buffer_retained`、`latency`、`status`、`status_irq`
- `dpcmletterbox`
- `volume_tests`：`volumes`
- `test_apu_2`：`test_1`–`test_11`

**Mapper**

- `mmc3_test`：`1-clocking`、`2-details`、`3-A12_clocking`、`4-scanline_timing`、`5-MMC3`、`6-MMC6`
- `mmc3_test_2`：`1-clocking`、`2-details`、`3-A12_clocking`、`4-scanline_timing`、`5-MMC3`、`6-MMC3_alt`
- `mmc3_irq_tests`：`1.Clocking`、`2.Details`、`3.A12_clocking`、`4.Scanline_timing`、`5.MMC3_rev_A`、`6.MMC3_rev_B`
- `bntest`：`bntest_h`、`bntest_v`、`bntest_aorom`
- `MMC1_A12`：`mmc1_a12`
- VRC2/VRC4 `vrctests`：`vrctest21s1`、`vrctest21s2`、`vrctest22`、`vrctest23s1`、`vrctest23s2`、`vrctest23s3`、`vrctest25s1`、`vrctest25s2`、`vrctest25s3`
- `big_chr_ram`（MMC3 CHR-RAM banking）
- `mmc5`：`mmc5test` v2（`mmc5-matrix`、`mmc5-matrix-fill`、`mmc5-matrix-right`）、`mmc5exram`、`mmc5test` v1
- `test28`（Action 53）

**输入**

- 光线枪测试：`zapper_flip`、`zapper_light`、`zapper_stream`、`zapper_trigger`

> [!NOTE]
> 许可证按 crate 而定：`nes_gui` 采用 GPL-3.0-or-later（见 [`nes_gui/LICENSE`](nes_gui/LICENSE)）；其余 crate 请查其各自条款。
