# Research #249: `nes_core` integration surface for a playable `nes_gui`

- **Ticket:** #249 — "Research: nes_core integration surface for a playable nes_gui"
- **Base:** `main` @ `3ff0095b` ("feat(nescli): add gamepad input through gilrs")
- **Sources:** primary source in this repo only (no web needed). Every claim cites `file:line`.
- **Scope:** local-code inventory so the `nes_gui` spec can cite real signatures instead of guesses.

## TL;DR — the whole v1 surface fits in ~20 lines

```rust
use nes_core::{
    EmptyPlugin, ExecuteResult,
    ines::INesFile,
    nes::{NesMcu, controller::Button},
    nes_machine::NesMachine,
};

let rom_bytes = std::fs::read(path)?;                       // GUI-side wrapper, see §1
let file = INesFile::new(rom_bytes)?;                       // Err(FormatError::InvalidHeader) => "invalid iNES header"
let mut machine = NesMachine::new(&file, EmptyPlugin::new());

machine.press_controller_a(Button::A);                      // before process_frame(), see §4
let output = machine.process_frame();                       // borrows machine; frame + audio slices
let status = output.status;
texture.upload_rgba(output.frame);                          // 256*240*4 bytes, row-major RGBA, see §3
// audio: v1 discards output.audio entirely (safe: cleared next call, §3)
match status {                                              // copy nescli's handling, §3
    ExecuteResult::Continue => {}
    ExecuteResult::ShouldReset => machine.soft_reset(),    // unreachable with EmptyPlugin
    ExecuteResult::Stop(_) | ExecuteResult::Halt => { /* stop the loop */ }
}
machine.release_controller_a(Button::A);
```

No `.pal` load, no reset menu, no custom `Plugin`, no `tick()` stepping is needed for v1 (§2, §6, §7).

---

## 1. ROM load path

### 1.1 `INesFile::new` — `nes_core/src/ines.rs`

```rust
// nes_core/src/ines.rs:53
pub fn new(image: Vec<u8>) -> Result<Self, FormatError>
```

- It takes ownership of the whole file image as `Vec<u8>` (`nes_core/src/ines.rs:53`), and delegates to the internal parser, **collapsing every parse failure to the single variant** (`nes_core/src/ines.rs:54`):

  ```rust
  parser::parse_file(&image).map_err(|_| FormatError::InvalidHeader)
  ```

- The internal parser (`parse_file`, `nes_core/src/ines/parser.rs:131-134`) returns a winnow `ContextError`; that detail is discarded by the `map_err(|_| ...)` above. **There is exactly one error variant** (`nes_core/src/ines.rs:78-82`):

  ```rust
  #[derive(Debug, thiserror::Error)]
  pub enum FormatError {
      #[error("invalid iNES header")]
      InvalidHeader,
  }
  ```

  So a bad signature, a truncated file, and a truncated PRG/CHR body are **indistinguishable** to the caller — all surface as `invalid iNES header`. The GUI status line must not promise a more specific cause from this API.

- There is also a cheap pre-check if the spec wants one: `INesFile::is_valid(image: &[u8]) -> bool` (`nes_core/src/ines.rs:73-75`) only checks the 4-byte signature `4E 45 53 1A` (`nes_core/src/ines/parser.rs:7-13`). It is *not* sufficient as validation (a signed but truncated file still fails `new`); v1 does not need it.

- Consuming `Vec<u8>` means the GUI should read the file itself, e.g. `std::fs::read(path)`, and hand the bytes over. (nescli does exactly this, §1.2.)

### 1.2 How `nescli` wraps it — `nescli/src/actions.rs:13`

```rust
// nescli/src/actions.rs:13-18
pub fn read_ines_file(path: &Path) -> Result<INesFile, anyhow::Error> {
    let mut file = File::open(path)?;
    let mut buffer = Vec::new();
    file.read_to_end(&mut buffer)?;
    Ok(INesFile::new(buffer)?)
}
```

- IO errors (`File::open`, `read_to_end`) propagate via `?` into `anyhow::Error` with **no added context** (`nescli/src/actions.rs:14-16`); the `FormatError` propagates via `?` the same way (`nescli/src/actions.rs:17`).
- Call sites just use `?`: `let f = read_ines_file(&self.nes_file)?;` (`nescli/src/actions/run.rs:279`, also `nescli/src/actions/info.rs:13`).
- `read_ines_file` lives in the **binary** crate's module tree (`mod actions;` at `nescli/src/main.rs:4`); `nescli/src/lib.rs:7-8` exports only `presentation` and `terminal`. **A new `nes_gui` crate cannot import `read_ines_file`** — it must duplicate these 5 lines (or call `INesFile::new` directly after `fs::read`). This is a wrapper-duplication note for the spec, not a blocker.

### 1.3 Which error text should the GUI status line show?

- For a malformed ROM: **`invalid iNES header`** — the `Display` of `FormatError::InvalidHeader` (`nes_core/src/ines.rs:80`). Show `err.to_string()`.
- For a missing/unreadable file: the raw `std::io::Error` display from the `?`-propagated OS error (e.g. "No such file or directory (os error 2)") — nescli adds no context (`nescli/src/actions.rs:14-16`), so if the GUI adds its own prefix (path, "could not open ROM"), that text is GUI-invented and should be recorded as such in the spec.
- Because the parser detail is discarded (`nes_core/src/ines.rs:54`), the spec should state: *status line shows `invalid iNES header` for any parse failure; no finer distinction is available from `nes_core`.*

---

## 2. Machine construction — `EmptyPlugin` is sufficient

### 2.1 Signature — `nes_core/src/nes_machine.rs:52`

```rust
// nes_core/src/nes_machine.rs:48-54
impl<P> NesMachine<P> where P: Plugin<NesMcu> {
    pub fn new(file: &INesFile, plugin: P) -> Self { ... }
}
```

- `NesMachine::new` takes `&INesFile` (a borrow) and **clones it internally** (`file: file.clone()` at `nes_core/src/nes_machine.rs:72`), so the caller may drop its copy after construction; the machine keeps the ROM for `hard_reset` rebuilds (`nes_core/src/nes_machine.rs:40-43`).
- There is a test-hook variant `new_with_mmc3_irq_override` (`nes_core/src/nes_machine.rs:61-75`) — v1 does not need it; `new` delegates with `Mmc3IrqOverride::Auto` (`nes_core/src/nes_machine.rs:53`).

### 2.2 `Plugin` trait and `EmptyPlugin` — `nes_core/src/cpu.rs:1676-1712`

```rust
// nes_core/src/cpu.rs:1676-1688
pub trait Plugin<M: Mcu> {
    fn start(&mut self, view: &MachineView<M>);
    fn end(&mut self, view: &MachineView<M>);
    fn should_stop(&self) -> ExecuteResult { ExecuteResult::Continue }  // default
}

// nes_core/src/cpu.rs:1690-1706
pub struct EmptyPlugin<M: Mcu> { _phantom: PhantomData<M> }
impl<M: Mcu> EmptyPlugin<M> { pub fn new() -> Self { ... } }
impl<M: Mcu> Plugin<M> for EmptyPlugin<M> {
    fn start(&mut self, _: &MachineView<M>) {}
    fn end(&mut self, _: &MachineView<M>) {}
}
```

- `EmptyPlugin::new()` is `nes_core/src/cpu.rs:1695-1699`; its `start`/`end` are no-ops (`nes_core/src/cpu.rs:1703-1705`) and it inherits the default `should_stop() -> Continue` (`nes_core/src/cpu.rs:1685-1687`).
- **Conclusion: `EmptyPlugin<NesMcu>` is sufficient for a frontend that only calls `process_frame()`.** Nothing in the frame path requires a custom `Plugin`. A custom plugin is only needed to *stop* execution (`should_stop` returning `Stop`/`ShouldReset`) or observe instructions — that is test-harness machinery (`nes_cpu_test` plugins, e.g. `nes_cpu_test/src/plugin/timeout.rs:30-35` returning `ExecuteResult::Stop(2)`), not frontend machinery.
- Production proof, both shipped front ends use it exactly this way:
  - `nescli` interactive + movie: `NesMachine::new(f, EmptyPlugin::new())` at `nescli/src/actions/run.rs:294` and `nescli/src/actions/run.rs:537`.
  - `nes_web`: `NesMachine::new(&ines, EmptyPlugin::new())` at `nes_web/src/lib.rs:36`.
- The concrete type is `NesMachine<EmptyPlugin<NesMcu>>` (as spelled out in test helpers, e.g. `nescli/src/actions/run.rs:945-947`); with `EmptyPlugin::new()` the `M` parameter is inferred from the `Plugin<NesMcu>` bound at `nes_core/src/nes_machine.rs:50`.

---

## 3. Frame stepping — `process_frame()` drain contract and `ExecuteResult`

### 3.1 Signature and loop — `nes_core/src/nes_machine.rs:123`

```rust
// nes_core/src/nes_machine.rs:123
pub fn process_frame(&mut self) -> FrameOutput<'_>
```

- It clears the APU mix buffer **at the start of the call** (`nes_core/src/nes_machine.rs:124`; `clear_audio_buffer` at `nes_core/src/nes.rs:246-248`), then ticks until either `tick()` returns a non-`Continue` status **or** the PPU reports entering VBlank (scanline 241, dot 1), consuming that vblank-entry event (`nes_core/src/nes_machine.rs:125-136`). The stopping condition is the PPU's dedicated event, not the `$2002` flag, so game reads of `$2002` cannot break frame stepping (`nes_core/src/nes_machine.rs:103-108`).
- It returns borrows of the two owned buffers (`nes_core/src/nes_machine.rs:138-146`):

  ```rust
  // nes_core/src/nes_machine.rs:17-21
  pub struct FrameOutput<'a> {
      pub status: ExecuteResult,
      pub frame: &'a [u8],
      pub audio: &'a [f32],
  }
  ```

- **Early-exit nuance:** if `tick()` returns `Stop`/`ShouldReset`/`Halt` mid-frame, the loop breaks immediately (`nes_core/src/nes_machine.rs:128-131`) and the returned slices are whatever is buffered at that moment (the frame slice is always the full framebuffer, §3.2). This is why nescli presents the frame *before* matching the status (§3.4).

### 3.2 Frame layout (RGBA)

- `frame` is `256*240*4 = 245_760` bytes, row-major RGBA (`nes_core/src/nes_machine.rs:11`; dimensions `VISIBLE_WIDTH=256`, `VISIBLE_HEIGHT=240`, `TOTAL_PIXELS` at `nes_core/src/nes/ppu.rs:10-12`).
- It is a zero-copy `bytemuck::cast_slice` of the PPU-owned framebuffer (`frame_bytes`, `nes_core/src/nes/ppu.rs:817-821`), which is a `Box<[Pixel; TOTAL_PIXELS]>` written once per frame (`nes_core/src/nes/ppu.rs:570-573`).
- `Pixel` is `#[repr(transparent)] pub [u8; 4]` (R,G,B,A) (`nes_core/src/nes/ppu/palette.rs:1-3`); rendered pixels are built with `Pixel::new(r,g,b)` which sets alpha `0xff` (`nes_core/src/nes/ppu/palette.rs:6-8`). Indexing is `y * 256 + x` (`nes_core/src/nes/ppu.rs:829-833`, `get_pixel`).
- **GUI implication:** upload `output.frame` directly as a 256×240 RGBA8 texture (stride 1024 bytes); no channel swizzle or conversion is needed. Caveat: the power-up framebuffer is `Pixel::default()` = `[0,0,0,0]` (`nes_core/src/nes/ppu.rs:691`), so before the first VBlank flush an uploaded frame is transparent black, not opaque — invisible in practice because the first `process_frame()` completes a frame before any presentation.

### 3.3 Audio (v1 discards it — that is safe)

- `audio` is the frame's mixed **mono `f32`** samples (`nes_core/src/nes_machine.rs:11-13`) at the fixed rate `Apu::SAMPLE_RATE = 44_100` (`nes_core/src/nes/apu.rs:180`, "no setter" per `nes_core/src/nes/apu.rs:177-179`).
- **Drain contract** (`nes_core/src/nes_machine.rs:113-122`): because the buffer is cleared at the *start* of each `process_frame()` (`nes_core/src/nes_machine.rs:124`), discarding `output.audio` loses exactly one frame's samples and nothing accumulates — the next call starts clean. v1 may simply drop the slice.
- The trap this contract prevents: stepping with `process_frame()` but draining only once at the end via `audio_samples()` truncates to the last frame (`nes_core/src/nes_machine.rs:120-122`, pinned by the test at `nes_core/src/nes_machine.rs:576-599`). `audio_samples()` (`nes_core/src/nes_machine.rs:386-388`) exists for tick-stepped capture loops that never call `process_frame()` — **not** for `process_frame()` consumers. v1 GUI: ignore `output.audio`; do not call `audio_samples()`.
- (`FrameOutput::audio_bytes()` at `nes_core/src/nes_machine.rs:28-30` is the little-endian byte view for encoders — also not needed for v1.)

### 3.4 `ExecuteResult` — meanings and what the GUI must do

```rust
// nes_core/src/cpu.rs:1668-1674
pub enum ExecuteResult { Continue, Stop(u8), ShouldReset, Halt }
```

| Variant | Meaning | Source | Reachable with `EmptyPlugin`? | GUI action |
|---|---|---|---|---|
| `Continue` | Normal: frame completed at VBlank entry | `nes_core/src/nes_machine.rs:125,132-135` | yes — the normal case | present frame, keep looping |
| `ShouldReset` | A plugin's `should_stop()` asked for a CPU reset; returned at instruction boundary (`nes_core/src/cpu.rs:1087-1090`) | `nes_core/src/cpu.rs:1671`, `nes_core/src/cpu.rs:1090` | **no** — `EmptyPlugin` inherits `should_stop() -> Continue` (`nes_core/src/cpu.rs:1685-1687`) | mirror nescli: `soft_reset()` and continue (`nescli/src/frame_driver.rs:473-476`) — dead code in v1, but keeps the match exhaustive and future-proof |
| `Stop(code)` | A plugin halted execution with a code (test-harness exit codes) | `nes_core/src/cpu.rs:1670` | **no** (same reason) | mirror nescli: stop the loop (`nescli/src/frame_driver.rs:477-480`) |
| `Halt` | CPU executed an invalid instruction and froze; "only reset can recover" | `nes_core/src/cpu.rs:1672-1673`; freeze check returns `Halt` at `nes_core/src/cpu.rs:1035-1040` | **yes** — the only non-`Continue` status a v1 GUI can actually observe | mirror nescli: stop the loop (`nescli/src/frame_driver.rs:481-484`) |

- nescli's canonical handling — present *then* match (`nescli/src/frame_driver.rs:452-485`):

  ```rust
  let output = machine.process_frame();
  let status = output.status;
  render.present_frame_bytes(output.frame);
  audio.push_samples(output.audio);
  audio.flush_frame();
  // ... borrow must end before re-borrowing machine (nescli/src/frame_driver.rs:457-461)
  match status {
      Continue => {}
      ShouldReset => { eprintln!("CPU reset requested"); machine.soft_reset(); }
      Stop(code) => { eprintln!("Execution stopped with code {}", code); return Finished; }
      Halt => { eprintln!("Cpu halt, possible because of an invalid instruction"); return Finished; }
  }
  ```

- **Answer to "does any status require stopping the machine?":** `Stop` and `Halt` stop the frontend loop in nescli's policy (`nescli/src/frame_driver.rs:477-484`); `ShouldReset` requires a `soft_reset()` and then continues (`nescli/src/frame_driver.rs:473-476`). Note the deliberate divergence for `Halt`: the enum comment says "only reset can recover" (`nes_core/src/cpu.rs:1672`), yet the driver *stops* instead of resetting (`nescli/src/frame_driver.rs:481-484`). The v1 spec should record nescli's choice (stop + show status) if it wants identical UX, and note that auto-recovering via reset would be a behaviour change.
- Borrow discipline: `output` borrows `machine` for its lifetime; nescli copies `status` out and ends the borrow before calling `soft_reset()` (`nescli/src/frame_driver.rs:453,457-461`). The GUI must do the same (upload/copy the frame, drop `output`, then press/reset).

---

## 4. Input — signatures, latch timing, `Button`

### 4.1 Signatures — `nes_core/src/nes_machine.rs:390-404`

```rust
pub fn press_controller_a(&mut self, button: Button)      // :390
pub fn release_controller_a(&mut self, button: Button)    // :394
pub fn press_controller_b(&mut self, button: Button)      // :398
pub fn release_controller_b(&mut self, button: Button)    // :402
```

- All four are thin delegates to `NesMcu` (`nes_core/src/nes.rs:250-264`), which ORs/clears bits in the pad state: `press` is `self.bits |= btn as u8` and `release` is `self.bits &= !(btn as u8)` (`nes_core/src/nes/controller.rs:81-87`). Press/release are therefore **immediate bit mutations**, idempotent, and take effect at the next $4016/$4017 read — there is no queue inside `nes_core`.

### 4.2 The `Button` enum — `nes_core/src/nes/controller.rs:212-221`

```rust
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Button {
    A = 1, B = 0x2, Select = 0x4, Start = 0x8,
    Up = 0x10, Down = 0x20, Left = 0x40, Right = 0x80,
}
```

The discriminants are the NES shift-register bit order (A first, Right last) — recorded here because the spec's mapping table (§5) references these names.

### 4.3 Latch timing relative to `process_frame()`

The press takes effect on hardware timing, not frame timing: the pad's `bits` are the *live* button state; a game's $4016 strobe (write 1 → write 0) snapshots them into `locked_bits` which then drive the 8 reads (`reset_for_read`, `nes_core/src/nes/controller.rs:30-33`; while strobe is high, reads return the live A bit directly, `nes_core/src/nes/controller.rs:45-55`). So a press is visible to the game as soon as the game next strobes + reads — provided the press happened before that strobe inside the frame.

nescli's frontend contract, which the spec should adopt verbatim:

1. **Keyboard path:** native key events become `Action::PressButton{port:A,..}` / `ReleaseButton` (`nescli/src/input.rs:52-55,62-65`); `FrameDriver::tick` drains the pending-action queue **in event order at the top of the iteration, before any emulation** (`nescli/src/frame_driver.rs:404-410`), and `apply_action` calls `machine.press_controller_a/release_controller_a` (`nescli/src/frame_driver.rs:372-379`). Only then is `process_frame()` called (`nescli/src/frame_driver.rs:452`).
2. **Movie path (same rule):** `set_controller_a/b_from_gamepad` latch all 8 buttons per port from the movie entry (`nescli/src/frame_driver.rs:423-424`, helpers at `nescli/src/frame_driver.rs:234-260` and `272-284`), again before `process_frame()`.

**Rule for `nes_gui`:** apply every queued press/release *before* that frame's `process_frame()` call. Consequences the spec should state:

- A press+release pair both queued between frames nets to "not pressed" when the game strobes — sub-frame taps can be missed, exactly as in nescli (the pad has no edge latch; `bits` is level state, `nes_core/src/nes/controller.rs:81-87`).
- Pressing *after* `process_frame()` returns simply takes effect next frame (the bits persist until released); there is no same-frame retroactivity.
- Calling `press_controller_a` directly from the GUI event handler (single-threaded, between frames) is equivalent to nescli's queue-then-drain, as long as it happens before the next `process_frame()`. What must not happen is pressing from another thread while `process_frame()` holds `&mut machine`.

Port B exists (`press_controller_b`, `nes_core/src/nes_machine.rs:398-404`) but the keyboard drives **port A only** (`PadPort::A` hard-coded at `nescli/src/input.rs:52-55`); port B is claimed by physical gamepads in nescli. v1 keyboard-only GUI: use port A only.

---

## 5. Keyboard mapping to adopt (verbatim)

Two layers in nescli: physical winit keys → `PadKey` (`nescli/src/input.rs:19-31`), then `PadKey → Button` (`nescli/src/pad_key.rs:23-37`, the single shared table — "so the two native mappings cannot drift", `nescli/src/pad_key.rs:3-6`). Combined, the **exact default mapping** is:

| Physical key(s) | `PadKey` | `Button` | Citations |
|---|---|---|---|
| `Z` or `M` | `A` | `Button::A` | `nescli/src/input.rs:21`, `nescli/src/pad_key.rs:27` |
| `X` or `W` | `B` | `Button::B` | `nescli/src/input.rs:22`, `nescli/src/pad_key.rs:28` |
| `Space` | `Select` | `Button::Select` | `nescli/src/input.rs:23`, `nescli/src/pad_key.rs:29` |
| `Enter` | `Start` | `Button::Start` | `nescli/src/input.rs:24`, `nescli/src/pad_key.rs:30` |
| `ArrowUp` or `E` | `Up` | `Button::Up` | `nescli/src/input.rs:25`, `nescli/src/pad_key.rs:31` |
| `ArrowDown` or `J` | `Down` | `Button::Down` | `nescli/src/input.rs:26`, `nescli/src/pad_key.rs:32` |
| `ArrowLeft` or `Q` | `Left` | `Button::Left` | `nescli/src/input.rs:27`, `nescli/src/pad_key.rs:33` |
| `ArrowRight` or `K` | `Right` | `Button::Right` | `nescli/src/input.rs:28`, `nescli/src/pad_key.rs:34` |

Supporting details for the spec:

- `PadKey` has exactly 8 variants (`nescli/src/pad_key.rs:12-21`); `button()` is a total 1:1 match (`nescli/src/pad_key.rs:25-36`). `button_for_key` composes the two layers (`nescli/src/input.rs:13-15`).
- **Key repeat:** pad keys act only on first press — `keydown` returns `None` for repeats (`nescli/src/input.rs:48-51`); releases always emit `ReleaseButton` (`nescli/src/input.rs:60-66`). A GUI that forwards OS autorepeat events must replicate this suppression (or rely on press idempotence, §4.1 — but nescli's observable behaviour is suppression).
- **Doc discrepancy to flag in the spec:** `nescli/AGENTS.md`'s Controls table lists only the primary keys (Arrows, Z→A, X→B, Space→Select, Enter→Start). The secondary aliases **M, W, E, J, Q, K exist only in code** (`nescli/src/input.rs:21-28`) and are covered by the unit test's key list (`nescli/src/input.rs:137-152`). The spec should adopt the code table above, not the AGENTS.md subset, if it wants nescli-identical defaults.
- **Hotkeys are not part of the pad map:** `Escape`/`F4` quit, `F2` soft-reset, `F5`/`F7` save/load-state (`nescli/src/input.rs:37-47`). Per ticket scope (no Reset menu in v1), the GUI adopts only the pad rows; if it later adds quit/resize handling it should not silently inherit F2/F5/F7 semantics.

---

## 6. Palette default (no `.pal` loaded)

- A fresh `Ppu` is constructed with `color_theme: ColorTheme::default()` (`nes_core/src/nes/ppu.rs:690`, inside `Ppu::new`).
- `ColorTheme::default()` loads the **bundled 192-byte palette file** `nes_core/src/nes/ppu/default.pal` via `include_bytes!` (`nes_core/src/nes/ppu/palette.rs:32-36`); `load_from_pal_buf` converts 64 RGB triples to `Pixel`s with alpha `0xff` (`nes_core/src/nes/ppu/palette.rs:39-45`, `nes_core/src/nes/ppu/palette.rs:6-8`).
- So with no `.pal`, the machine produces exactly the colours in `nes_core/src/nes/ppu/default.pal` — there is no "unpaletted" or grayscale fallback path to configure.
- Override API: `NesMachine::set_color_theme(theme: ColorTheme)` (`nes_core/src/nes_machine.rs:418-420`) → `Ppu::set_color_theme` (`nes_core/src/nes/ppu.rs:728-730`).
- Where nescli overrides it: `load_palette(path: Option<&Path>) -> Result<Option<ColorTheme>, anyhow::Error>` reads exactly 192 bytes and calls `ColorTheme::load_from_pal_buf` (`nescli/src/actions.rs:21-29`); `RunAction::run` loads it beside the ROM (`nescli/src/actions/run.rs:280`) and both modes apply it **only when `Some`** — interactive `nescli/src/actions/run.rs:294-297`, movie `nescli/src/actions/run.rs:537-540` (same `if let Some(theme) = palette { machine.set_color_theme(theme); }` shape).
- **v1 GUI:** do nothing — default theme applies automatically. A future `--palette`-equivalent is the two calls above.

---

## 7. Confirming no other calls are needed for v1

- **Reset APIs exist but stay unused in v1** (per ticket: no Reset menu):
  - `pub fn soft_reset(&mut self)` — `nes_core/src/nes_machine.rs:343` (front-panel RESET: drains DMA, then resets CPU/PPU/APU while RAM/cartridge/controllers/clock survive, `nes_core/src/nes_machine.rs:331-360`).
  - `pub fn hard_reset(&mut self)` — `nes_core/src/nes_machine.rs:369` (power cycle: rebuilds cartridge from the retained ROM, clears RAM/clock/frame, preserves held buttons and host color theme, `nes_core/src/nes_machine.rs:362-375`).
  - Sole v1-adjacent use: the `ShouldReset -> soft_reset()` arm (§3.4), which is unreachable with `EmptyPlugin`. The spec should either include that arm as defensive exhaustiveness or explicitly note its unreachability — but no Reset *UI* is implied.
- **Not needed for v1** (exist, deliberately unused):
  - `tick()` (`nes_core/src/nes_machine.rs:155`) — per-dot stepping for capture/test loops; `process_frame()` is the frontend contract.
  - `audio_samples()` (`nes_core/src/nes_machine.rs:386-388`) — see drain trap in §3.3.
  - Zapper: `connect_zapper/aim_zapper/trigger_zapper` (`nes_core/src/nes_machine.rs:406-416`) — port-2 light gun, out of v1 scope.
  - `set_pc` (`nes_core/src/nes_machine.rs:427-432`), `cpu()`/`mcu()`/`mcu_mut()` accessors (`nes_core/src/nes_machine.rs:434-459`), `frame_no()` (`nes_core/src/nes_machine.rs:77-79`, used by nescli only for trim/save bookkeeping) — test/save-state machinery.
  - Save/load snapshot APIs — out of v1 scope entirely.
- **Frame pacing is frontend-owned, not core:** nescli's 60 fps budget lives in the driver (`TARGET_FRAME_DURATION`, `nescli/src/frame_driver.rs:36-37`); `nes_core` exposes no timer, vsync, or sleep hook. The GUI spec must define its own pacing (and its own event polling between frames, §4.3).

---

## 8. Spec-ready checklist (derived)

1. ROM: `fs::read` + `INesFile::new(bytes)`; on error show `err.to_string()` — parse failures read exactly `invalid iNES header` (§1.3). Duplicate nescli's 5-line wrapper; do not try to import it from `nescli` (§1.2).
2. Machine: `NesMachine::new(&file, EmptyPlugin::new())` once per ROM; keep the `INesFile` only until construction (machine clones it, §2.1).
3. Loop per frame: drain input events → `press/release_controller_a` → `process_frame()` → upload `output.frame` (256×240 RGBA8, stride 1024) → drop `output.audio` → match `status` per §3.4 table (present-before-match, end borrow before reset/stop).
4. Input: 8-key table in §5 (including code-only aliases M/W/E/J/Q/K), repeat-suppressed presses (§5), port A only (§4.3).
5. Palette: none (bundled `default.pal` via `ColorTheme::default()`, §6).
6. Explicitly excluded from v1: reset UI, `tick()`, `audio_samples()`, zapper, save-states, custom `Plugin`, audio output (samples discarded per §3.3).

## Open questions for the spec (not resolved here)

- Halt UX: stop-and-show (nescli behaviour, `nescli/src/frame_driver.rs:481-484`) vs. auto `soft_reset()` recovery (enum comment, `nes_core/src/cpu.rs:1672`) — ticket scope leans to the former by precedent, but the spec should decide explicitly.
- Should the `ShouldReset` arm exist at all given `EmptyPlugin` makes it unreachable (§3.4)? Recommended: keep for exhaustiveness, mark unreachable.
- Threading/event model: `press_*` must not run concurrently with `process_frame()` (§4.3); whether the GUI polls events between frames (nescli model) or queues them is a GUI-framework decision, but the *ordering rule* (apply before `process_frame()`) is fixed by §4.3.
