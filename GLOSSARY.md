# NES Emulator

## Language — Cartridge and Mapper

Core domain for the cartridge board: the memory it carries, and the chip that decides which bank each address slot points at.

**CHR (Character Data)**:
Tile graphics data stored in pattern tables, accessed by the PPU during rendering.
_Avoid_: Pattern table data, sprite data

**Cartridge**:
The board model: the memory the cartridge carries (PRG ROM, PRG RAM, CHR, nametables) together with the mapper chip that decides which bank every slot of the CPU and PPU address windows points at. Owns all cartridge memory and exposes CPU reads/writes plus PPU-side VRAM access.
_Avoid_: Cartridge trait, mapper-as-cartridge

**Mapper**:
The bank-switching chip on a cartridge board (NROM, UxROM, AxROM, CNROM, MMC1, MMC3, MMC5, VRC4, Nina-001, BxROM, J87, Action 53). Reacts to CPU register writes and PPU clock events by pointing slots at banks; it carries no cartridge memory and performs no data read of its own.
_Avoid_: Board, cartridge, CHR ROM

**Bank**:
The unit of switchable cartridge memory: 1 KB of bytes. Every switchable granularity (1 KB, 4 KB, 8 KB, 32 KB) is one bank or a run of consecutive banks.
_Avoid_: Page, block, chunk

**Bank slot**:
One position in a bank window. A slot holds a bank number.
_Avoid_: Entry, offset

**Bank window**:
The fixed set of slots the CPU or PPU can address. The PPU window covers `$0000-$3FFF` (8 pattern-table slots, 4 nametable slots, and the 4 `$3000-$3EFF` alias slots that repeat them); the PRG window covers `$8000-$FFFF` (32 PRG-ROM slots). PRG RAM (`$6000-$7FFF`) is a separate bank array outside the window with its own read/write pair. The mapper rewrites it; every access reads it.
_Avoid_: Page table, mapping array

**VRAM (cartridge)**:
The cartridge's PPU-addressable memory as a single address space: pattern tables (`$0000-$1FFF`, CHR ROM or CHR RAM) followed by the four nametable banks (`$2000-$3EFF`). Reached through one read/write pair, so no caller distinguishes CHR from nametable.
_Avoid_: CIRAM (nametable RAM only), CHR (pattern tables only)

**Mirroring**:
The board wiring that decides which nametable bank each of the four nametable slots shows: vertical repeats horizontally, horizontal repeats vertically, single-screen shows one bank in all four slots, four-screen wires all four banks. Expressed as slot entries, never as an address transform.
_Avoid_: address folding, NT remapping

**BxRom**:
Mapper 34 board variant (BNROM): flat 8KB CHR (no banking) and PRG banking via writes to `$8000-$FFFF`.
_Avoid_: BxROM, BNROM-with-CHR

**Nina001**:
Mapper 34 board variant (NINA-001): CHR in two 4KB banks via `$7FFE` (slot 0, selectable 0..15) and `$7FFF` (slot 1, selectable 0..15); PRG banking via `$8000-$FFFF` and `$7FFD` (bit 0).
_Avoid_: Nina-001

## Language — PPU Background Rendering

Core domain for how the PPU rasterizes the background layer.

**BackgroundActivation**:
Scroll-state snapshot latched at dot 0 of each visible scanline (and on-demand via `schedule_background_activation_if_visible` when `$2006` is written mid-scanline). Holds `vram_addr`, `fine_x`, `ctrl`, and `screen_x` activation offset. Provides the positional anchor for all background pixel rendering on that scanline. Once latched, ignores further scroll register changes until the next activation.
_Avoid_: background latch, scroll anchor

**TileCache**:
Four-byte cached render state for the current background tile, stored as a field on `Ppu`. Holds the nametable byte (tile index), attribute byte (2-bit palette select), and both bitplane rows (low, high) at the current fine_y. Filled once per tile from cartridge VRAM reads — matching the real PPU's tile-fetch cadence — then consumed for up to 8 horizontal pixels before unconditional refill. The first batch is shorter by `fine_x` to handle sub-tile scroll offsets. Invalidated at dot 0 and on `$2000`/`$2006` register writes.
_Avoid_: tile cache (lowercase c), pattern cache

**Render-state change**:
An event that alters how a visible pixel of the current scanline resolves, and that lands before that pixel is drawn: a mid-scanline `$2000`, `$2001`, or `$2006` write, a `$2007` write to palette, pattern, or nametable memory, or a cartridge bank or mirroring switch. Events after the scanline's last visible dot change no pixel of that scanline.
_Avoid_: config change, PPU config (**Config** is a different term: values fixed at load), state change (too broad)

## Language — PPU Frame Phases

Core domain for the four scanline bands of one NTSC frame (nesdev `PPU_rendering` line-by-line timing).

**PreRender**:
Scanline 261 (aka -1), the dummy line that fills the shift registers for the first two tiles of scanline 0. Vertical scroll reload runs here when rendering is enabled; sprite evaluation never runs here.
_Avoid_: prepare line, pre-frame, Cold-start (construction-only, not this line every frame)

**Visible**:
Scanlines 0–239, the picture region where background and sprite pixels are rendered.
_Avoid_: visible dots (1–256), visible area (dots 65–256 subset)

**PostRender**:
Scanline 240, the idle line after the picture and before the VBL flag sets. No memory accesses and no flag changes.
_Avoid_: post-frame, blanking line

**VerticalBlank**:
Scanlines 241–260, the blanking interval where the PPU makes no memory accesses so the program can freely access PPU memory. The VBL flag sets at tick 1 of scanline 241.
_Avoid_: vblank flag, post-render

## Language — System Timing

**Cold-start**:
A construction-only phase from `Ppu::new()` until the first 261→0 scanline wrap. The PPU starts at scanline 261 (pre-render) so that vertical scroll reload, background activation, and MMC3 A12 toggles all run before the first visible scanline 0; sprite evaluation is not part of this preparation — it does not happen on the pre-render line, so scanline 0 starts with no evaluated sprites. After the first wrap, the PPU enters normal frame operation. `Ppu::reset()` does _not_ re-enter Cold-start. Cold-start is a domain concept — no code field represents it; setting initial scanline to 261 is sufficient.
_Avoid_: warm-up, boot-phase, pre-frame, initialization phase

**SystemClock**:
A `Copy` newtype over `u64`. Represents the current master clock cycle. One system cycle equals one PPU dot. Every tick advances the clock by one. Owned by `Bus` (`Bus<M> {mcu, clock}`, ADR-0018); the machine loop advances it via `Bus::advance()` and CPU/DMA seams read the current dot through `bus.clock()` — no `(bus, clock)` parameter pairs and no hidden stamp copies inside `Cpu` or `NesMcu` (ADR-0018 field trims). Device seams that have no bus in their call chain (`Apu::write`, `Mapper::cpu_write`, `NesMcu::reset/tick_apu`, `Cpu::update_interrupt_lines`) keep a plain `SystemClock` value; `Mcu::write` carries the write's dot. Tests stage dots with `bus.set_clock()`.
_Avoid_: system cycles (use for the raw u64 count only), global clock, static clock, `(bus, clock)` pairs

**SystemClock phase**:
`SystemClock` phase helpers `is_cpu_clock()` (`cycles % 3 == 2`, the Last phase), `is_apu_clock()` (same), and `is_even_cpu_cycle()` derive CPU/APU cadence from the master dot. One CPU cycle spans 3 dots; the former `CpuClockPhase {First,Middle,Last}` enum was removed — callers use `clock.is_cpu_clock()` etc, not `clock.phase()`.

**Tick**:
A single system-cycle step at the bus's current dot (ADR-0018). `NesMachine::tick()` captures `bus.clock()` and calls each device's tick method in order: PPU → cartridge IRQ sample (CPU dot only) → APU (sample IRQ, tick) → `DmaBus` (DMC + OAM DMA arbitration) → interrupt lines → CPU (unless the `DmaBus` returned a non-`Idle` owner), then advances the bus's master clock once after the dot completes. Each device decides whether to advance its internal state from that dot. The `DmaBus` is the only DMA owner; DMC and OAM are not ticked separately outside it.
**Microcode**:
A single step of the CPU's internal microcode machine. Multiple microcodes may execute across several ticks to complete one 6502 instruction.

**Run to instruction boundary**:
Draining the CPU's microcode queue until it is empty — the edge between two 6502 instructions (including the interrupt/BRK/RESET tails). Three siblings: `Cpu::run_to_instruction_boundary(&mut bus, plugin)` is the CPU-only drain (advances the bus's master clock by one dot per microcode, no device ticks — the setup-time seam wrapped by `Machine::run_to_instruction_boundary` / `Machine::drain_to_instruction_boundary(plugin)`); `NesMachine::run_to_instruction_boundary()` is the full-interleaving drain (advances the bus clock via `NesMachine::tick()` with PPU/APU/DMA/NMI interleaving — the faithful seam). Microcodes must be drained via one of these named primitives, never in an ad-hoc tight loop.
_Avoid_: drain, flush queue, run until empty (use the canonical name)

**Frame**:

**Reset quiescence**:
The bus-drain contract of `NesMachine::soft_reset()`. While draining, in-flight OAM DMA holds the bus and DMC DMA freezes the CPU, so the CPU gets no cycles; PPU/APU keep interleaving and any DMA work already accepted by the bus completes before the device resets apply, and any pre-freeze CPU microcodes are discarded by those resets. Fresh DMC fetch requests are suppressed during the drain so a playing sample channel cannot extend it. The `DmaBus` owns DMA quiescence (`DmaBus::is_busy(&mcu)` / `DmaBus::suppress_new_dmc_requests(&mut mcu)` / `DmaBus::reset()`); `NesMcu::reset(clock)` re-anchors only time-relative PPU/APU state and `Cpu::reset` clears CPU state — time keeps running on the master `SystemClock`.
_Avoid_: hard abort, mid-DMA teardown, stale DMA

**Per-dot contract**:
The minimal pub surface of `Cpu` (ADR-0010, ADR-0017, ADR-0018): `tick(&mut self, bus: &mut Bus, plugin)` (→ `ExecuteResult`; the dot is `bus.clock()`), `update_interrupt_lines`, `reset`, `is_halted`, `microcodes_empty`, `run_to_instruction_boundary(&mut bus, plugin)`, plus read-only `a() / x() / y() / sp() / status() / pc() / flag()` and `snapshot()`. No `mcu()` walk, no `pub` register fields, no `pub(crate)` DMA helpers, no standalone `clock` parameter — memory and time both go through the `&mut Bus` parameter and DMA through the `DmaBus`. The one seam for instruction-boundary work is `run_to_instruction_boundary`, not a hand-rolled `while`.
_Avoid_: pub register fields, `cpu.mcu().ppu()`, `(ExecuteResult, bool)` tuple, `cpu.mcu()`

**CpuSnapshot**:
Owned copy `CpuSnapshot {a, x, y, sp, status, pc, halt}` returned by `Cpu::snapshot()` and held as `MachineView::cpu`. The read-model for register inspection; plugins/tools read `view.cpu.a` not `cpu.a`.
_Avoid_: direct `cpu.a` field access

**MachineView**:
Read-model snapshot `MachineView<'a, M: Mcu> {cpu: CpuSnapshot, mcu: &M, clock}` exposed to `Plugin::start(&MachineView)` / `end` (ADR-0018: the plugin seam reads the dot via `view.clock()`, no trailing `SystemClock`). For `NesMcu` it exposes `ppu_in_vblank()`, `ppu_rendering_enabled()`, `ppu_frame_no()`, `read_vram()`, `borrow_image_bytes()` / `borrow_pixels()` (plus the `borrow_image()` compat alias) without exposing `&Cpu` or `&Mcu` walks. Built as `MachineView::new(cpu.snapshot(), bus.mcu(), clock)` — inside `Cpu::tick` for the per-dot view; external tools (e.g. plugin unit tests) build it over a `(Cpu, Bus)` pair the same way.
_Avoid_: `&Cpu` in Plugin, `cpu.mcu().ppu()`, `mcu().peek` outside view

**Instruction boundary**:
The microcode queue drained, observed via `Cpu::microcodes_empty()`. `Cpu::tick` returns only `ExecuteResult` (`plugin.should_stop()` at a boundary, `Continue` mid-instruction, `Halt` when halted); callers that need the boundary read `microcodes_empty()` after the tick.
_Avoid_: `TickOutcome`, `(ExecuteResult, bool)` tuple, `instruction_done` unnamed bool


## Language — Mapper IRQ

Core domain for cartridge-generated interrupt requests on bank-switched mappers.

**IRQ Enable ('E')**:
Latched mapper control bit gating all IRQ clocking. When clear, neither the prescaler nor the counter advances. Set by IRQ Control writes; overwritten by the acknowledge transfer.
_Avoid_: enable-less counter, always-on IRQ

**Enable-after-acknowledge ('A')**:
Latched mapper control bit copied into IRQ Enable by an acknowledge write. Distinguishes one-shot from repeated IRQs.
_Avoid_: auto-enable, re-arm bit

**IRQ latch**:
Reload value for the IRQ counter, written as two nibbles on VRC4. Rewriting it alone never touches the counter.
_Avoid_: reload register

**IRQ prescaler**:
CPU-cycle divider feeding one counter clock; scanline mode approximates one scanline per count, cycle mode bypasses it. Reset by every IRQ Control write; frozen while disabled.
_Avoid_: dot counter, phase accumulator

**Inverted IRQ counter**:
Down-counting representation of the hardware's up-counter, seeded from the negated latch; reaching zero is the trip point and reseeds from the latch.
_Avoid_: countdown timer, wrapping trick

## Language — CPU Interrupt Recognition

**Interrupt recognition window**:
The span of dots during which an /NMI assertion's newest unconsumed rise is eligible at a hijack site, ending at that site's Hijack deadline. Declared per interrupt sequence as table data next to its micro-ops.
_Avoid_: poll window, recognition period, decision window

**Poll point**:
The CPU cycle within an instruction's microcode sequence where the interrupt lines are sampled for dispatch. Final micro-op by default; taken branches shift it to their last internal cycle; interrupt sequences suppress it on their final cycle.
_Avoid_: detect point, sample point, poll cycle

**Hijack deadline**:
Table-declared cutoff, in dots from sequence start, bounding which NMI rise can switch an in-flight BRK/IRQ vector fetch to the NMI vector.
_Avoid_: decision lag, decision_lag, lag constant

**Edge consumption**:
The single protocol marking an NMI rise consumed — recording the consumed assertion's rise time in `consumed_through` — so the sampler and later hijack checks cannot re-fire it while the line stays high.
_Avoid_: edge take, pending clear, hijack take

## Language — CPU Interrupt Handshake

Core domain for the per-dot PPU↔CPU and IRQ-producer↔CPU line sampling that feeds interrupt recognition.

**Interrupt lines**:
The per-dot bundle `{nmi, irq_level}` driven from devices into the CPU detectors. `nmi` is the PPU NMI bool (`v_blank && nmi_enable`, the `/NMI` line level); `irq_level` is the already time-corrected (APU +1, cartridge-quantized) level for this dot.
_Avoid_: interrupt bundle, irq_lines, line bundle

**NMI line**:
The PPU NMI bool for one dot: `v_blank && nmi_enable` (the `/NMI` line level), sampled atomically after the PPU tick. Same-dot suppression is not a separate flag: a `$2000`/`$2002` access on the set dot drops the level on the next dot, and the 1-dot assertion falls between the CPU sampler's dots, so no edge latches.
_Avoid_: nmi flag, nmi bundle, race flag

**APU IRQ skew (sampled IRQ)**:
The one-dot `pre-tick → visible next dot` mapping of the APU IRQ level. The level sampled BEFORE `tick_apu(clock)` becomes CPU-visible on `clock+1`; a transition `tick_apu` raises or clears reaches the detector on the next dot.
_Avoid_: delayed irq, apu lag, one-cycle delay

**Cartridge IRQ sample**:
The CPU-cycle quantization of mapper IRQ by sampling `cartridge_irq_pending()` only on the CPU dot (post-PPU, dot 2) in `NesMachine::tick_dot_2`. MMC3/VRC counters are PPU-dot-clocked, so a mid-cycle trip becomes CPU-visible at the next CPU boundary; tests pin the CPU-cycle quantization.
_Avoid_: cartridge bool, irq buffer, latched irq (ambiguous)

## Language — CPU Bus Cycles
**Bus cycle classification**:
The single source of truth for what a pending Microcode cycle drives on the bus — driven by `Microcode::exec` itself (ADR-0013, revises ADR-0007). Each `exec` drives its access (`Nop` is a true internal no-op with no bus activity, `read_zero_page` for `ZeroPage` dummy, `DummyReadAt` for branch fixup, `DummyStackRead` for RTS/RTI/PLP, etc.) and `bus_cycle` is derived from that execution, not a parallel classifier. The exhaustive match over `Microcode` (including `DummyReadAt(u16)`, `DummyStackRead`) classifies each driven access as `Read(ReadAddress::Latch(addr))`, `Read(Stack(...))`, `Write`, or `Internal`; DMC DMA halt decisions consume it and nothing else.
_Avoid_: cycle kind, write-operation check, bus op
**Halt-repeat read**:
The bus behavior while the CPU is RDY-halted by DMA: the bus re-drives the address the pending read cycle would drive. Internal cycles have no address of their own and repeat the last completed read. Write cycles never sit under a halt — the CPU is only halted between them.
_Avoid_: RDY repeat, dummy read (the DMA's own alignment cycles), repeated fetch

## Language — DMA Bus

Core domain for the single bus that the CPU, OAM DMA, and DMC DMA time-share. The bus is the deep module that localizes DMA arbitration; the PPU/APU/MCU are not bus owners.

**DmaBus**:
The struct that owns the active DMA transfer for both channels and the arbitration policy between them. Lives in `nes_core::dma_bus` as `struct DmaBus { dmc: DmcDma, oam: Option<OamActive> }`. Its interface is `tick(cpu, bus, clock) -> BusOwner`, `is_busy(&mcu) -> bool`, `suppress_new_dmc_requests(&mut mcu)`, `reset()`. `DmcDma`'s 7-state machine stays a private implementation detail behind it. (Formerly called the "DMA Bus", `Bus` in `nes_core::bus`; renamed `DmaBus` in ADR-0017 when the memory `Bus` took that name.)
_Avoid_: bus (unqualified for DMA), `Bus::tick` for DMA

**Bus (memory bus)**:
The CPU's external bus, `Bus<M: Mcu>` in `nes_core::bus` (ADR-0017, ADR-0018): the owner of the address-space `Mcu` **and the master `SystemClock`** a CPU drives. `Cpu` never stores memory or time; every CPU method that reads or writes them takes `&mut Bus<M>` (`bus.clock()` / `Bus::advance()`), and owners hold `cpu: Cpu` next to `bus: Bus<M>` as paired fields. Tests build the pair the same way (`Cpu::new()` + `Bus::new(mcu)`); stage dots with `bus.set_clock()`. `advance()` is machine-loop authority — one call per dot.
_Avoid_: bus (without qualifier) for the MCU wrapper, putting the `Mcu` back inside `Cpu`, advancing the bus clock per device call
_Avoid_: DMA coordinator (acceptable alias in prose, not in code), bus controller, DMA engine
_Avoid_: bus (without qualifier) for the MCU wrapper, putting the `Mcu` back inside `Cpu`
_Avoid_: DMA coordinator (acceptable alias in prose, not in code), bus controller, DMA engine

**BusOwner**:
Per-dot holder of the bus returned by `DmaBus::tick`: `Idle` (CPU owns the bus), `Oam` (OAM DMA held the bus this dot — includes halt, alignment, and transfer cycles), or `Dmc` (DMC DMA held/drove the bus this dot). The caller (`NesMachine::tick`) skips `Cpu::tick` / `update_interrupt_lines` when the owner is not `Idle`; DMC's `cpu.frozen` stall remains the same mechanism but is driven from inside `DmaBus::tick`.
_Avoid_: bus state, dma owner, active dma

**DMA arbitration (DMC-wins)**:
The single arbitration policy the `DmaBus` implements: a DMC DMA read (`dmc_drove_bus` true) that lands on an OAM DMA read phase (`!needs_startup_align && transfer_cycle.is_multiple_of(2)`) aborts the OAM read, which is redone after one alignment cycle (`needs_pause_align = true`). The `dmc_drove_bus` bool and the `NesMcu` collision predicate are a private branch inside `DmaBus::tick`; no external bool is threaded.
_Avoid_: collision handling (ok in commentary, not the canonical term), dma priority

**Bus quiescence**:
The condition `DmaBus::is_busy(&mcu)` used by `NesMachine::reset` to drain the bus. True while any DMA is active (`dmc.is_busy()` or OAM active) or a `$4014` OAM request is still queued in the producer. Drain loops `while dma_bus.is_busy()` with `dma_bus.suppress_new_dmc_requests()` each dot until quiet, then `dma_bus.reset()` clears both channels at once.
_Avoid_: dma busy, oam active, pending dma

**Raw timer period**:
A channel's timer-register countdown value, loaded directly into a timer. The pulse timer counts once per APU cycle, so a sequencer step lasts 2·(t+1) CPU cycles; the triangle timer counts once per CPU cycle, so a step lasts t+1 CPU cycles.
_Avoid_: period-table value (reserved for precomputed tables)

**Period table**:
Precomputed NTSC CPU-cycle intervals between output clocks for the noise (`$400E` shift-register clocks) and DMC (`$4010` output-level changes). Entries are even because hardware counts these channels internally in APU cycles (2 CPU cycles each); the stored value is already the observable CPU-cycle interval.
_Avoid_: octave framing of noise timing, half-rate correction

## Language -- PPU Sprites

Core domain for sprite (OAM) data representation and tile addressing.

**OAM (Object Attribute Memory)**:
256-byte memory holding 64 Sprites, accessed byte-wise via PPU registers $2003/$2004 and DMA. Typed access through the `Sprite` struct.
_Avoid_: sprite RAM, sprite buffer, OAM buffer

**Sprite**:
4-byte OAM entry containing Y position (top screen coordinate + 1), tile index, Attribute (palette/flip/priority flags), and X position.
_Avoid_: OAM entry, sprite record

**Attribute**:
Bitfield within each Sprite encoding: palette index (bits 0-1), behind-background priority (bit 5), horizontal flip (bit 6), vertical flip (bit 7). Bits 2-4 are unused.
_Avoid_: sprite flags, attribute byte

**TilePosition**:
Decoded tile location combining size (8x8 or 8x16), PatternBank, and tile index within that bank. Used for both background and sprite tile addressing. `resolve_pixel_addr(tile_y)` returns a `(plane0_addr, plane1_addr)` pair of CHR addresses for a given vertical pixel offset. Produced by `Sprite::tile_position()` for sprites and `PpuCtrl::background_tile_position(tile_idx)` for background tiles.
_Avoid_: tile address, sprite tile addr

**PatternBank**:
Either First ($0000) or Second ($1000) pattern table in VRAM. Selected per-sprite based on sprite size and PPU control register, or per-background-tile via `PpuCtrl::background_pattern_table()`.
_Avoid_: pattern table, CHR bank

**Secondary OAM**:
A double-buffered 8-entry sprite buffer inside the PPU. `SpriteManager` evaluates primary OAM during dots 65–256 of visible scanlines (0–239), starting at `OAMADDR` (`effective_index = (start_index + oam_index) & 0x3F` wrapping at 64, termination at 64 scanned) and copies up to 8 in-range sprites into the *next* buffer; the pre-render line (261) evaluates nothing, so scanline 0 starts with an empty buffer. `next_zero_sprite`/`current_zero_sprite` (`Option<Sprite>`) tracks whether OAM entry 0 survived evaluation so `sprite_zero_pixel_opaque` only fires for evaluated zero. At dot 0 each scanline, the buffers swap: the freshly populated buffer becomes *current* and feeds `find_sprite_pixel` for the whole scanline. During sprite tile fetches (dots 257–320 of visible and pre-render scanlines while rendering is enabled) hardware drives `OAMADDR` to 0; software polling `$2003` mid-frame observes that.
_Avoid_: sec OAM, sprite cache

**Sprite Row Cache**:
The `SpriteManager`'s per-scanline pattern-plane cache, index-parallel to Secondary OAM. Filled lazily on the first pixel request of a scanline: one `resolve_pixel_addr(src_y)` plus two cartridge VRAM reads per evaluated Sprite, with vertical flip and 8x16 height applied at fill time. The per-pixel path decodes from the cached `low`/`high` planes, and `sprite_zero_pixel_opaque` reads the cached row of the evaluated zero Sprite (no own fetch). Invalidated on the same events as the background `TileCache`: the dot-0 Secondary OAM swap, `$2000` control writes, PPUDATA writes below `$2000`, and reset.
_Avoid_: sprite cache, OAM cache

## Language — PPU VBL/NMI Race

**VBL set dot (enter_vblank)**:
Scanline 241 dot 1 — the single PPU tick where the VBL flag would set and the NMI edge would assert. `Ppu::tick` processes the current `timing.dot` then `advance`s; `enter_vblank()` is true only at `(241,1)`.
_Avoid_: vblank flag set, nmi set

**$2002 race window**:
Hardware PPU_frame_timing: a `$2002` read one PPU clock before the set dot (hardware dot 0 of scanline 241, observed as `timing.dot==1` at read time because `NesMachine::tick` advances PPU before the CPU read) suppresses the upcoming set entirely — flag never rises, NMI never asserts. A read on the set dot itself races the set and clears the flag; the resulting 1-dot `/NMI` assertion at `(241,1)` is never sampled by the CPU (which samples the line two dots back, once per CPU cycle), so no NMI fires. `suppress_vblank_pending` is the one-dot pending flag set at `dot==1` read time and consumed at the next `enter_vblank`.
_Avoid_: vblank suppression (overloaded), nmi suppression

## Language — Mapper MMC1

**MMC1 consecutive-cycle write filter**:
MMC1's serial port ignores data-bit writes (`$8000-$FFFF` with bit7 clear) that occur within 1 CPU cycle (3 PPU/system cycles) of the previous mapper write. Reset writes (`bit7 set`) are never ignored but do update the timestamp (`last_write_cycle: Option<SystemClock>`). The filter is checked in the mapper's CPU-write entry point (`Mapper::cpu_write(address, value, cycle: SystemClock)`) — a write arrives at its dot via `Mcu::write(address, value, clock)`, which forwards it (`NesMcu` no longer keeps a stamped `current_clock`). Bill & Ted's `INC $FF` (reset $FF then data $00 on next cycle) and Shinsenden's `RRA` (data then reset) pin the two sides.
_Avoid_: write filter, consecutive writes (without qualifier)

## Language — Bus Decoding

**Decode into NesMcu (not Ppu)**:
`Ppu` does not own the cartridge and does not implement `Mcu`. `NesMcu` owns `cartridge: Cartridge` and performs all CPU address decode: `0x0000-0x1FFF` LowerRam, `0x2000-0x3FFF` PPU regs via `Ppu::read_ppureg`/`write_ppureg` (taking `&mut Cartridge`), `0x4000-0x401F` APU/IO, `0x4020-0x4FFF` open bus, `0x5000-0x5FFF` open bus on reads with writes routed to `cartridge.write_expansion → mapper.cpu_write`, `0x6000-0x7FFF` PRG-RAM (open bus if `!prg_ram_enabled()`), `0x8000-0xFFFF` PRG-ROM via `cartridge.read`/`write(cycle)`. Undriven reads (`0x4020-0x5FFF`, disabled PRG-RAM) refresh the CPU open bus (`open_bus` latch) and the PPU latch decays via `open_bus_decay_ticks`, which gives each latch bit its own 3-30 ms deadline (bit 7 fastest; see `PPU_OPEN_BUS_DECAY_TICKS` in `nes_core/src/nes/ppu.rs`).
_Avoid_: Ppu as Mcu, cartridge in Ppu, open bus (without qualifier)

**Fast Path Contract**:
The `Mcu` fast-path methods (`read_zero_page`, `read_stack_page`, `write_zero_page`, `write_stack_page`) may skip the address-range dispatch of `read`/`write`, never an observable side effect; the fast writes forward the same `clock` dot as the generic write. A fast read latches the CPU open bus (`open_bus`) with the value read; a fast write latches it and deasserts both joypad `/OE` lines (`controller.a.oe`, `controller.b.oe`), in that order and at the same point in the sequence as a generic write. The bus wrapper (`NesMcu`) applies these effects and the identical ones on both routes, so the generic and fast paths cannot drift; the memory device (`LowerRam`) answers with pure array indexing and owns no bus state. The CPU's zero-page RMW read stamps `last_read_addr` like every other read.
_Avoid_: cheap read, direct RAM access, bypassing the bus

## Language — Controller Reading

**Strobe**:
Bit 0 of the value written to `$4016`; drives the 4021 Parallel/Serial control of both controllers. High: the shift register continuously reloads from live button state. Low: reads clock the register one bit each.
_Avoid_: stroke

**Frozen register**:
The button-state snapshot taken when strobe falls; all subsequent polled reads come from it until the next falling edge. Mid-poll input changes never leak into it.
_Avoid_: latch (overloaded), locked copy

**Bit position**:
Index of the next serial stage the poll reads from the frozen register. Advanced once per `$4016`/`$4017` read; reset only by a strobe falling edge.
_Avoid_: read offset

**/OE**:
Per-pad output-enable flag (`AController.oe`) for `$4016`/`$4017`: true while contiguous reads of the same register keep the line asserted, so the shift register clocks once per contiguous set rather than once per read. Reading the other port or any other bus access deasserts it.
_Avoid_: joypad1_oe/joypad2_oe (old bus-side names)

## Language — Zapper

**Zapper**:
Light gun on controller port 2, read through `$4017`: trigger on bit 4, light sense on bit 3 (0 = light detected, 1 = none). Disconnected reads return 0 and leave plain controller-B bits.
_Avoid_: light gun (in identifiers), zapper gun
_Chinese UI label_: 光线枪 (display only; identifiers and persisted values stay Zapper / zapper).

**Light sense**:
Aperture sampling of the rendered framebuffer around the aim point (7×7 pixels, radius 3): a pixel counts as light when brightness (R+G+B) ≥ 85. Gated by beam position — a row senses only once the beam has scanned it, and its phosphor persists ~20 scanlines.
_Avoid_: pixel detection, photodetection, light detect flag

**Port 2 device**:
Which device Pad Port 2 presents in `nes_gui`: a standard gamepad
(the default, stored Port 2 bindings/Pad Pin/Turbo drive it) or the
Zapper (the mouse pointer drives it and every standard Port 2 source
is suppressed while its stored settings are preserved). Persisted as
`[input.port2] device`; an absent or unknown word loads as Gamepad.
_Avoid_: controller type, port 2 mode

**Zapper cursor**:
The larger crosshair cursor shown while **Port 2 device** is the Zapper and the pointer is over the uncovered game picture (paused/frozen/config-open states included); the normal OS cursor shows elsewhere and when Gamepad is selected.
_Avoid_: custom reticle, Zapper reticle, Zapper crosshair, light-gun cursor

**Off-screen aim**:
The GUI's explicit Zapper aim `(1000, 1000)` used whenever no live
pointer drives the aim (outside the picture or its letterbox, no
pointer, or any non-live state): far outside the 256x240 frame and
the core's edge-bleed aperture, so the light sense always reads
no-light. Never `(256, 240)` or a clamped edge coordinate.
_Avoid_: clamped aim, edge aim, default aim (0, 0)

**Trigger release delay**:
A pulled trigger reads held for ~100 ms (178,977 CPU cycles) from the pull, regardless of how long the button stays down; re-pulling mid-hold does not extend it.
_Avoid_: trigger timeout, debounce

## Language — Video Palette

**Video Palette**:
The 64-entry RGB rendition applied to PPU color indices when the picture is converted to pixels. It is presentation, not game state: the running NES program never sees it. In core the type is `ColorTheme` (the name is unchanged); the GUI chooses one per session.
_Avoid_: Palette RAM, color table

**Palette RAM**:
The PPU's 32-byte palette memory at `$3F00-$3F1F`, where `$3F10/$14/$18/$1C` mirror `$3F00/$04/$08/$0C`, holding NES color indices that the running program writes. It is game state and belongs to a save state; a Video Palette only translates its indices to RGB.
_Avoid_: palette (alone), PPU palette

**Builtin Palette**:
A Video Palette shipped inside the GUI, named by a stable kebab-case ID (`default`, `digital-prime`, `magnum`, `smooth-v2`, `nes-classic`) and backed by a compile-time embedded 192-byte payload of 64 RGB triples. The label is presentation and may change or translate; the ID is what a Palette Selection stores.
_Avoid_: preset, theme

**Custom Palette**:
A Video Palette loaded from a raw 192-byte `.pal` file the user picks. The path is referenced, never copied, and stored as `file:<path>` in a Palette Selection; the file is read only at startup and when it is picked again, so editing it on disk changes nothing until then. A missing, unreadable or wrongly sized file falls back to the default picture without discarding the saved path.
_Avoid_: imported palette, user palette

**Palette Selection**:
The persisted choice of Video Palette: one `[palette] selection` string in the shared `settings.toml`, encoded as `builtin:<id>` or `file:<path>`. An unresolvable saved selection is kept on disk while the picture falls back to the default.
_Avoid_: palette setting, current palette (for the saved text)

## Language — Framebuffer Rendering

Core domain for PPU pixel output and host-side presentation. The PPU owns its buffers; there is no `Render`/`ImageRender` trait layer and no PPU zoom-factor generic. Host-side scaling is Window Zoom.

**Framebuffer**:
Owned RGBA pixel store `Box<[Pixel; 256 * 240]>` on the PPU, row-major at 256 by 240 output pixels, one `Pixel` (`#[repr(transparent)]` RGBA `[u8; 4]`) per pixel. Written once per frame by the VBL-set-dot flush in raster order; served zero-copy via `frame_bytes()` (byte view) and `frame_pixels()` (typed pixels).
_Avoid_: RgbaImage, image buffer (ambiguous), raw bytes (when meaning typed pixels)

**FrameOutput**:
Borrowed per-frame read `FrameOutput<'a> { status, frame: &'a [u8], audio: &'a [f32], audio_stereo: Option<&'a [f32]>, trace: Option<&'a ApuTrace> }` returned by `NesMachine::process_frame`. `frame` is the framebuffer bytes (`256*240*4`); `audio` is that frame's mixed mono samples; `audio_stereo` is the optional interleaved left/right buffer (two entries per mono sample) present only while the Stereo APU Mix is enabled; `audio_bytes()` is the zero-copy little-endian `f32` byte view of the mono `audio` for encoders; `trace` is the APU channel trace only while the APU Trace Tap is enabled. Per-frame consumers read here and never re-borrow the machine; the machine-level `audio_samples()` remains only for tick-stepped capture (see Drain cadence).
_Avoid_: re-borrowing the machine per frame, `ImageRender<N>` (retired), `Render` trait (retired)

**Drain cadence**:
Per-frame drain is canonical: `process_frame()` clears the APU buffer at the start of each call, so every call yields exactly one frame's samples and host/web sinks drain the returned `FrameOutput` the same frame. Tick-stepped capture (`--dump-audio`) is the deliberate exception: per-dot `tick()` stepping never clears, so the buffer accumulates the whole run for one end-of-run export. Stepping that loop via `process_frame()` without a per-frame drain truncates the dump to the last frame.
_Avoid_: end-of-run drain after per-frame stepping, per-sample `push_sample`/`flush` callbacks (retired)

**Reset picture**:
Soft reset (front-panel RESET) preserves the visible screen: the PPU keeps running mid-frame and the owned framebuffer is untouched. Hard reset (power cycle) returns the framebuffer to its power-up contents, opaque black `[0, 0, 0, 255]`, while the host color theme is preserved.
_Avoid_: blank-vs-preserved as accident, theme reset on power cycle

**Window Zoom**:
Host-side scale of the 1x NES frame, never a change to emulation. In `nescli` it is the integer `--zoom` N (1-9, default 2): the wgpu and Wayland windows, the `--output` recording, and the sixel/kitty terminal frames all display `256*N x 240*N`. In `nes_gui` it is either Fit to window (the default: the largest fractional, aspect-preserving fill) or a fixed N (1-9) where one NES pixel is N physical device pixels. While `nes_gui` is fullscreen the viewport is the monitor: Fit fills it, and a fixed N still means N physical device pixels, centered and capped by the available area. Choosing a fixed N there never resizes the window, and leaving fullscreen restores the windowed size. The PPU stays 1x; the wgpu window presents the logical 1x frame as one nearest-sampled quad, the Wayland sink attaches the 1x frame and lets the compositor scale it to the window, recording/sixel upscale host-side into Nx scratch, kitty sends wire 1x `256x240` with `c,r` display rect (terminal linear upscale, blur accepted) and falls back to host-baked Nx when cell size is unknown. Overlay icons stay 16px logical (baked paths use `16*N`px).
_Avoid_: PPU Zoom, zoom-factor generic

**Video Filter**:
Host-side GPU effect over the palette-applied NES frame, applied when the frame is presented and never to emulation. It is independent of the Video Palette (which maps NES colour indices to RGB) and of Window Zoom (which scales): `nes_gui` draws it at the final display size, samples the 1x NES frame, and derives NES-pixel geometry from the displayed size. It may resample neighbours of the 1x frame inside the displayed rect (the pixel-art upscalers read a small source neighbourhood: 3x3 for Scale2x and Scale3x, larger for HQ2x, HQ3x, HQ4x, xBR, Super xBR, xBR-Hybrid, 2xSaI, Super 2xSaI, Super Eagle, Scale4x and ScaleFX), but it never changes Window Zoom geometry or emulation. One named filter at a time (a multi-pass chain filter is still one named filter; see ADR 0058); the catalog is `off` (the plain frame), `scanlines` (the scanline alone), `crt-lite` (a parabolic scanline per NES row plus a three-column RGB aperture triad), `crt-arcade` (that CRT look plus barrel warp and vignette), `lcd-grid` (a per-pixel grid with a three-column RGB tint), `scale2x` (Scale2x/EPX edge-directed 2x smoothing), `scale3x` (Scale3x/EPX edge-directed 3x smoothing at native scale 3), `scale4x` (Scale4x/EPX edge-directed 4x smoothing, EPX applied twice, at native scale 4), `scalefx` (ScaleFX: multi-pass edge-directed 3x smoothing at native scale 3), `hq2x` (pattern-classified 2x smoothing), `hq3x` (pattern-classified 3x smoothing at native scale 3), `hq4x` (pattern-classified 4x smoothing at native scale 4), `xbr` (xBR-lv3: edge-directed 2x smoothing with corner detection; the persisted ID is `xbr`), `super-xbr` (Super xBR: multi-pass edge-directed 2x smoothing at native scale 2), `xbr-hybrid` (xBR-Hybrid: multi-pass xBR smoothing combined with Reverse-AA at native scale 2), `2xsai` (edge-directed 2x smoothing with blended edges), `super-2xsai` (edge-directed 2x smoothing with blended diagonals) and `super-eagle` (edge-directed 2x smoothing with diagonal interpolation), each fading out when a NES pixel is too small on screen to carry it, so fixed 1x is a no-op. It applies to every frame shown in the frame area, including Rewind previews, and never to overlays. The active filter is persisted as `[video] filter`; a failed or unavailable shader falls back to the unfiltered frame. ADR 0053, as amended by ADR 0058, owns the contract.
_Avoid_: palette (for colour mapping), shader (alone), post-process (alone)

**Filter Selection**:
The persisted choice of Video Filter: one `[video] filter` string in the shared `settings.toml`, either `off` or a stable kebab-case filter ID (`scanlines`, `crt-lite`, `crt-arcade`, `lcd-grid`, `scale2x`, `scale3x`, `scale4x`, `scalefx`, `hq2x`, `hq3x`, `hq4x`, `xbr`, `super-xbr`, `xbr-hybrid`, `2xsai`, `super-2xsai`, `super-eagle`), defaulting to `off`. An unknown saved ID is kept on disk while the picture falls back to the unfiltered frame; a malformed value also falls back without rewriting it. A variant in the same family (for example a different native scale) is a separate Filter Selection ID.
_Avoid_: filter setting, current filter (for the saved text)

**Adapter**:
One wgpu adapter enumerated for the host: a physical GPU seen through one backend, or a CPU software device. The same physical GPU can appear as several Adapters (one per backend), so an Adapter is not a GPU.
_Avoid_: GPU (ambiguous: physical device vs enumerated entry), device (the wgpu Device built on an Adapter)

**Adapter Selection**:
The persisted choice of Adapter for the `nes_gui` Eframe Front End: either Automatic (the wgpu/eframe default) or one specific Adapter, saved in the shared `settings.toml` and applied at startup only, never live. A saved Adapter that is absent at the next launch is kept on disk while that launch falls back to Automatic.
_Avoid_: GPU selection, graphics setting, current GPU (for the saved text)

**Fullscreen**:
The `nes_gui` transient presentation mode that puts the window into OS fullscreen on the monitor that already holds it. The menu bar and status bar are hidden and the NES frame fills the viewport. Toggled from Config > Fullscreen or the `Fullscreen` hotkey (F11 by default), and left by Escape, which never enters it. It is never persisted: the app always starts windowed. The state mirrors the egui viewport, so an OS- or window-manager-initiated exit restores the chrome without extra bookkeeping. Window Zoom still applies (see above).
_Avoid_: maximized (a window state, not OS fullscreen), borderless window

## Language — APU Monitoring

**APU Trace Tap**:
Runtime-gated recording inside the APU of one raw pre-mixer level per channel for every emitted APU sample, read as two chronological slices. Disabled by default and excluded from save states; ADR 0042 owns the full contract.
_Avoid_: APU capture, audio recorder (it records channel levels, not the mix)

**APU Monitor**:
The non-modal `nes_gui` Config > APU Monitor... window: a live, read-only scope over the APU Trace Tap plus a GUI-owned mixed-output ring, drawn as stacked graphs sharing one time window. The mixed graph reads the mono mix, so it shows ROM output rather than the Stereo APU Mix's playback placement. Emulation keeps running while it is open; ADR 0042 owns the contract.
_Avoid_: oscilloscope (no trigger or zoom), spectrum analyzer (time domain)

**Output Gain**:
The `nes_gui` playback multiplier applied to the mixed samples (mono, or interleaved stereo when the Stereo APU Mix is on) on their way to the live audio sink: linear, `0.0..=4.0`, default `1.0`, persisted as `[audio] gain` in `settings.toml` and applied even when no settings window is open. It scales the sink path only, after the monitor tap, so the APU Trace Tap, the mixed ring, the graphs and the Min/Max readout stay at the ROM's raw levels; the scaled sample is then clamped to `-1.0..=1.0`. Mute still silences the sink. ADR 0043 owns the contract.
_Avoid_: volume (it is a linear multiplier, not a level control), dB (there is no decibel scale)

**APU Sample Rate**:
The rate, in samples per second, at which the APU mixer emits mixed samples. In `nes_gui` the player chooses one of 11025, 22050, 32000, 44100, 48000 or 96000 Hz (default 48000), persisted as `[audio] sample_rate` in `settings.toml`; it is presentation and device-matching state, so it is excluded from save states and a snapshot restores into a machine at any rate. Changing it changes samples per second, not pitch or emulation timing.
_Avoid_: device sample rate (the rate the audio device runs at), output rate (ambiguous about which side changed)

**Device Sample Rate**:
The rate, in samples per second, at which the opened cpal stream runs. The **Audio Sink** tries the **APU Sample Rate** first and falls back to a device-supported rate with resampling when the device does not offer it, so the two rates may differ.
_Avoid_: APU sample rate (the mixer emission rate), hardware rate

**Audio Strategy**:
The single stereo-output choice the `nes_gui` audio settings hold as one value instead of two toggles: plain Mono, the Stereo Widener (with its remembered Stereo Width), or the Stereo APU Mix. Mutual exclusion is structural — the choice is restored whole when a stream reopen fails, and selecting a strategy persists both `[audio.stereo_widener]` and `[audio.stereo_mix]` tables, derived from the one choice, in a single commit, so a save can never restart with both effects enabled. A hand-edited file enabling both resolves to the Stereo APU Mix at load and is left untouched until the user changes a value. ADR 0065 owns the contract.
_Avoid_: stereo toggles (there is one choice, not two switches), widener/mix flags

**Stereo Widener**:
The optional `nes_gui` live-playback effect that spreads the mono mix across the device's first channel pair with a complementary comb: a 4 ms delayed copy is high-passed (one-pole at 400 Hz) into a side signal, added to the left channel and subtracted from the right, so the mono sum stays the original mix and bass stays centered. Off by default, toggled in the Config > Audio... window, and persisted as `[audio.stereo_widener] enabled` in `settings.toml`. It runs only in the cpal sink after the monitor tap, so the APU Trace Tap, graphs, trace, recording and core output stay mono and unchanged. Toggling reopens the stream with a two-channel config; a failed reopen keeps the old stream and reverts the toggle. It is one alternative of the **Audio Strategy** (mutually exclusive with the Stereo APU Mix by construction), and the widener controls are disabled while the mix is on. ADR 0046 owns the contract; ADR 0065 owns the single-choice representation.
_Avoid_: pseudo-stereo, stereoizer, chorus (it is a widener, not a modulated effect)

**Stereo Width**:
The Stereo Widener's strength, `0.0..=1.0`, default `0.5`, persisted as `[audio.stereo_widener] width`. Its bounds and clamp live once in `nes_audio`; on load and on the sink setter a non-finite value (`NaN` or an infinity) collapses to zero, so a corrupt setting never widens. Zero is no widening (bit-identical to plain mono duplication for in-range input on a two-channel device; the clamp and explicit channel mapping own the out-of-range and multi-channel cases); one is the full high-passed side signal. It has no effect while the Stereo Widener is off, but the configured width is remembered — and persisted in the widener table — while Mono or the Stereo APU Mix is the strategy, so switching back restores it. The Config > Audio... window shows it beside Output Gain.
_Avoid_: stereo (the widener is the effect), pan (it widens the image; it does not place a source)

**Stereo APU Mix**:
The optional per-channel stereo output of the NES APU: while enabled, the APU also produces an interleaved left/right buffer beside the unchanged mono mix, placing Pulse 1 slightly left, Pulse 2 slightly right, keeping Triangle and DMC centered, and widening Noise across both sides. Off by default, exposed only by the `nes_gui`, and one alternative of the **Audio Strategy**, mutually exclusive with the Stereo Widener by construction. It is playback presentation state: excluded from save states and movie formats, and the mono mix is bit-identical whether it is on or off. ADR 0048 owns the contract; ADR 0065 owns the single-choice representation.
_Avoid_: stereo widener (that spreads the mono mix instead), surround sound, stereo recording

**Channel Pan**:
A channel's fixed left/right placement in the Stereo APU Mix, expressed as a pair of gains where the panned-to side stays at unity and the opposite side attenuates. Center is unity on both sides and the extremes silence one side. Attenuation only: panning never boosts a channel.
_Avoid_: balance knob (there is no user control), volume, stereo width

**Noise Decorrelation**:
The Stereo APU Mix's rule that the left and right Noise differ in sequence instead of duplicating one generator: both sides follow the same Noise channel controls but run separate generator sequences, so the noise sounds wide rather than doubled. Only the mono sequence belongs to a save state; the other side is re-derived deterministically on restore.
_Avoid_: duplicated stereo noise, random seed

## Language — Rewind

Core domain for the GUI's rolling history and the mode that walks it.

**Rewind Mode**:
The modal `nes_gui` state that pauses emulation and mutes playback while the player walks back through the **Rewind Buffer** with a cursor. Pad Y enters it and steps back, A commits and B cancels; pad and modal keyboard bindings both drive those commands, and all NES controller input is suppressed until the mode ends. The stored preview frame is shown with an overlay of the offset. It can be entered from a running or halted machine. ADR 0049 owns the contract.
_Avoid_: rewind buffer (that is the history, not the mode), undo mode, pause menu

**Rewind Buffer**:
The bounded, in-memory rolling history of **Rewind Entries** for one machine lifetime, sized from the configured rewind depth; it discards the oldest entry when full. It never spans a ROM load or a reset, it does not record while Rewind Mode is active, and it is never persisted. ADR 0049 owns the contract.
_Avoid_: save-state list, history file, undo stack

**Rewind Entry**:
One Frame boundary in the Rewind Buffer: everything needed to preview and restore that moment, namely an emulator snapshot, the matching preview frame and the emulated frame number. The preview is part of the entry because a snapshot alone does not include the picture.
_Avoid_: save state (that is the on-disk format), snapshot (the emulator state inside the entry)

**Commit**:
The A action in Rewind Mode: resume from the previewed entry, which becomes the newest entry; newer history is discarded and older history is kept. Queued audio for the abandoned future is dropped and pacing restarts. There is no redo.
_Avoid_: resume (that is the visible effect), redo

**Cancel**:
The B action in Rewind Mode: resume from the newest entry and leave the Rewind Buffer unchanged, with the same audio discarding and pacing reset as **Commit**.
_Avoid_: undo (that is the commit), stop

## Language — Video Sinks and Frame Driving

Core domain for choosing where frames go and the per-frame policy every front end shares.

**Video Sink**:
The `--video-out` value selecting where presented frames go: `wgpu` (winit-owned wgpu window), `wayland` (winit-owned window with 1x shm frames scaled by the compositor), `sixel`/`kitty` (terminal escape sequences), or `none` (host-side render only). The sink never changes emulation, pacing, movie or recording semantics; `has_window()` separates windowed sinks from windowless ones. `--audio-out` is a separate sink choice.
_Avoid_: display backend, renderer (`NesRender` is the host-side frame consumer, not the sink choice)

**Audio Sink**:
The destination for live sound in a front end: in `nescli`, the `--audio-out` value (`cpal` cross-platform output stream, or `none` for muted live output while `--output` recording keeps its track); in `nes_gui`, the always-on cpal output opened after the first successful ROM load, with a Control > Mute toggle and the persisted **Output Gain** multiplier. Independent of the **Video Sink**: every combination is allowed. The cpal backend is gated by its Cargo feature; without it the CLI value still parses and is rejected at runtime with a rebuild hint.
_Avoid_: sound backend, audio device (the sink is the choice, not the hardware)

**Wgpu Sink**:
The `--video-out wgpu` windowed sink: winit owns the window and event loop, and wgpu presents the logical 1x 256x240 frame as one nearest-sampled quad covering the whole window. Requires the default-on `wgpu` Cargo feature; without it the CLI still parses the value and rejects it at runtime with a rebuild hint.
_Avoid_: GPU renderer, Vulkan window (wgpu picks the backend)

**Wayland Sink**:
The `--video-out wayland` windowed sink: winit owns the window, event loop and keyboard input, while `nescli/src/wayland/presenter.rs` attaches 1x 256x240 shm frames to winit's surface. Zoom is the compositor's job: the surface's `wp_viewport` destination (the logical window size) maps the 1x frame onto the `256*N x 240*N` window, so no Nx frame is baked and the compositor's filter decides sharpness. Requires the default-on `wayland` Cargo feature and a Wayland session; otherwise the CLI still parses the value and rejects it at runtime with a hint.
_Avoid_: Wayland backend (winit already selects the backend), software renderer (shm is the transport, not the renderer)

**Winit Front End**:
The `ApplicationHandler` in `nescli/src/window_app.rs` shared by the wgpu and Wayland sinks: it owns the main thread, creates the window on `resumed`, translates key/resize/close events, ticks the driver from `about_to_wait`, and delegates presentation to the sink's `WindowPresenter`. It maps the driver's Pacing to `ControlFlow::WaitUntil` (throttled) or `ControlFlow::Poll` (unthrottled) and contains no emulation policy.
_Avoid_: winit runner (ambiguous with the shared run loop), event loop (the `EventLoop` is the winit object)

**Eframe Front End**:
The `eframe::App` in `nes_gui/src/lib.rs`, entered from `nes_gui/src/main.rs`: it owns the window and main thread, draws the File menu (Open, Recent ROMs, Save State, Load State, Exit), the Control menu (Hard Reset, Soft Reset), the Config menu (Input..., Hotkeys..., Rewind..., Font..., Audio..., APU Monitor...) and the status line, translates egui key events and **Gamepad** edges through the per-port **Input Mapping** into controller edges for either **Pad Port**, steps the machine once per repaint, forwards each running frame's samples to the live audio output, uploads the 256x240 RGBA frame into a nearest-neighbour texture, and re-arms a ~16 ms repaint while running. The Config > Input... and Config > Hotkeys... windows pause emulation and suppress every controller edge while either is open; Config > Font... previews a **Font Setting**, Config > Audio... edits playback settings and Config > APU Monitor... shows the **APU Monitor** graph, all live without pausing. The native file dialog is `rfd`; the front end holds no emulation policy of its own: it forwards `nes_core`'s `ExecuteResult` (soft-reset, halt/stop) and presents frames.
_Avoid_: egui runner, eframe loop

**Pause**:
A user-chosen freeze of a running machine in the **Eframe Front End**, toggled from Control > Pause/Resume: no frames step, no audio plays, and controller input is held aside until resume. Distinct from a machine Halt, from a config window pausing emulation, and from **Rewind Mode**. A successful **Save State** load clears Pause like a ROM load or a reset does (resetting Turbo and held input with it); a failed load leaves Pause untouched (ADR 0056).
_Avoid_: halt, stopped

**Recent ROMs**:
The most-recently-used list of successfully loaded ROM paths shown under File > Recent ROMs and on the **Home View**'s Recent Games tiles, newest first and capped at 10. Each entry also carries the time its ROM was last successfully loaded, a **Thumbnail** and an **Auto Save** when they have been captured; a load attempted from File > Recent ROMs drops the entry when its file fails to load, while a **Home View** tile stays listed on failure until manually removed (ADR 0061), and Clear Recent empties the list together with its Auto Saves and Thumbnails.
_Avoid_: recent files, history

**Home View**:
The `nes_gui` view that replaces the frame area with the Recent Games tiles — each a game's **Thumbnail** at native 256x240 with its ROM name (plain text) and datetime below it, plus a Continue action (restoring its **Auto Save**) and Replay; a tile with no Auto Save shows Replay only. Reachable at any time; while it is shown a running machine is paused, Back leaves without loading and is shown only while a ROM is loaded, and clicking a tile's **Thumbnail** continues its Auto Save or loads the ROM fresh. A tile whose file was moved or deleted stays listed (activating it reports the load failure) until its confirmed Remove control deletes the entry, its **Thumbnail** and its **Auto Save** — never the ROM file itself.
_Avoid_: launcher, library (the view is not a ROM collection manager)

**Thumbnail**:
A captured NES frame image shown on a **Home View** tile, taken from the presented frame at the moment the player leaves a game — entering Home View, exiting the app, or a successful load replacing it — so it shows the exact frame that game's **Auto Save** restores; a leaving capture mid-**Rewind Mode** is the exception to the presented-frame rule, refreshing the thumbnail from the live machine's framebuffer rather than the presented preview pixels, so the tile's picture matches the frame its **Auto Save** restores. Distinct from a **Rewind Entry**'s in-memory preview and from the **Snapshot DTO** inside a save file, neither of which is a picture for display.
_Avoid_: snapshot (the DTO or in-memory state, never the image), screenshot thumbnail

**Auto Save**:
The GUI-owned persisted **Snapshot DTO** for one **Recent ROMs** entry, kept in the app config directory under a GUI-chosen name and overwritten in place each time the player leaves that game. Continue restores it; Replay ignores it and loads the ROM from power-on. Deleting or evicting the entry deletes its Auto Save. Distinct from a user-chosen **Save State** file, which it never overwrites, and from the **Thumbnail** picture captured beside it.
_Avoid_: snapshot (ambiguous with the DTO), checkpoint, resume save

**Shared Frame Driver** (`FrameDriver`):
The front-end-free per-frame policy in `nescli/src/frame_driver.rs`: applies queued Actions, advances the movie source, applies reset precedence, latches controllers, handles fast-forward/idle skip, `ExecuteResult`, trim-after and the extra-frames countdown, gates key repeats, and returns the throttle decision as Pacing. The Winit Front End and the windowless loop run it, so movie, hotkey and throttle semantics cannot drift between sinks; the Eframe Front End does not run it in v1 (it drives the machine directly).
_Avoid_: game loop (the front end owns the loop), event loop

**Action**:
One semantic input event shared by every front end (`Quit`, `SoftReset`, `SaveState`, `LoadState`, `PressButton { port, button }`, `ReleaseButton { port, button }`), translated from native winit keys and **Gamepad** events. Hotkeys carry the key event's `repeat` flag so the driver, not the front end, gates repeats and movie-mode filtering (`action_allowed`: movie playback honors only quit).
_Avoid_: event (the native event belongs to the front end), command (movie entries use `Command`)

**Gamepad**:
A physical controller read through `gilrs`. In `nescli` it sits behind the default-on `gamepad` Cargo feature; in `nes_gui` it is unconditional, because that front end is desktop-only and its input configuration is baseline (ADR 0035). By default the first connected pad drives NES controller A and the second controller B; hotplug reassigns free ports, unless a **Pad Pin** reserves a port for a specific pad. The left stick emulates the D-Pad past a 0.5 deadzone. Distinct from the movie's per-frame `GamepadInput` replay state, which remains a `nes_core` value.
_Avoid_: joystick, controller (the NES side is the controller port; a gamepad is the host device feeding it)

**Pad Port** (`PadPort`):
The NES controller port an **Action** targets: `A` (port 1, `$4016`) or `B` (port 2, `$4017`). A **Gamepad** claims the first free port unless a **Pad Pin** reserves one. In `nescli` keyboard input always targets A; in `nes_gui` keyboard and gamepad **Bindings** are configured per port through the **Input Mapping** (port 2 keyboard starts unbound), and one keyboard can hold bindings for both ports. It is not a player identity: connection order or an explicit Pad Pin decides the port.
_Avoid_: player number, joypad index

**Pad Pin**:
A persisted assignment of one **Gamepad**, identified by its stable `gilrs` UUID rather than its display name, to one **Pad Port**. A pinned port waits for that pad when it is absent instead of handing the port to another pad, and a pad can be pinned to at most one port. Both ports default to Automatic, which keeps connection-order assignment; the pad name is only a label in the UI.
_Avoid_: pad binding (that is a button **Binding**), controller selection

**Input Mapping**:
The per-port binding model in `nes_gui/src/input.rs`: each **Pad Port** holds eight keyboard slots and eight gamepad slots indexed by NES button in canonical order (A, B, Select, Start, Up, Down, Left, Right), plus two **Turbo** slots (A, B) that each hold an optional keyboard key and an optional gamepad button. It owns the defaults (port 1 keyboard `Z`/`X`/`Space`/`Enter` plus the arrows, port 2 keyboard unbound, both ports the conventional pad layout, gamepad Turbo A/B on the left/right triggers and no keyboard turbo), conflict checks, sanitizing and pure edge translation, and persists to the `[input]` section of `settings.toml` in the app config directory as named tables keyed by lowercase NES button name: `[input.port1.keyboard]`, `[input.port1.gamepad]`, `[input.port1.turbo.a]`/`.b` with optional `keyboard`/`gamepad` fields, and `[input.port1.pin]` with a hex `uuid` and display `name`, for both Pad Ports. Unbound cells, empty Turbo cells and an automatic Pad Pin are omitted. An absent table means the port's default; a present table is authoritative, so an omitted cell inside it is unbound and an empty table records an explicit clear of the whole group. A missing file or section loads defaults; a section that cannot be deserialized logs one warning and loads defaults; one unknown **Binding** name degrades to unbound rather than failing the file.
_Avoid_: keymap, controller config (the NES-side hardware is the controller; this is the host mapping)

**Binding**:
One NES button's assignment to a host input on one **Pad Port**: an egui `Key` for the keyboard cell or a `gilrs` button for the gamepad cell, persisted by its stable name. A cell holds at most one binding of each kind, so one NES button can have both a keyboard and a gamepad binding. Keyboard conflicts are checked across both ports and across normal and **Turbo** cells (one key drives only one controller cell); gamepad conflicts only within a port, likewise across normal and turbo cells (two pads may share a button for their own ports). `Escape` is reserved for capture cancel, and Clear unbinds one cell.
_Avoid_: shortcut, hotkey (hotkeys are separate from controller bindings)

**Hotkey**:
A front-end shortcut in `nes_gui`: one `HotkeyCommand` (Mute, Pause, Hard Reset, Soft Reset, Input, Hotkeys, Exit, Fullscreen, Save State, Load State, Open) assigned to an egui `Key` plus the raw Ctrl/Alt/Shift/Mac Cmd flags, persisted as `[hotkeys.<Command>]` tables in the shared `settings.toml`. Distinct from a controller **Binding**, which drives a NES button on a **Pad Port**: a Hotkey drives a GUI command, never the emulated controller. Matching is exact on the stored flags (Ctrl+S does not fire for Ctrl+Shift+S), the derived egui `command` flag is never persisted, and `Escape` is reserved for cancelling a capture or closing the window. A Mac Cmd binding persists as Cmd and stays inert on platforms without that key rather than being remapped.
_Avoid_: binding (that is controller-only), macro, global hotkey (these only work in the focused app window)

**Font Setting**:
The one global `nes_gui` UI text size and optional system font family, persisted as the `[font]` section of `settings.toml` in the app config directory. A single base size derives egui's text styles and applies them to both Interface Theme appearances (Dark and Light), so the menu bar, every window and the status bar share it; `pixels_per_point` is never touched, so the emulator image and layout do not scale. Config > Font... previews live; Cancel restores, Accept persists. See ADR 0039 for the size derivation and ADR 0040 for family discovery, fallback and persistence.
_Avoid_: font scale, zoom (that would imply scaling the image too)

**Interface Theme**:
The `nes_gui` chrome appearance choice — System, Dark, or Light — governing menus, windows, the status bar, and native window decoration only. System follows the OS appearance live, with Dark as the fallback when the OS appearance is unknown; a pick applies immediately. It never changes the NES picture: the **Video Palette** (`ColorTheme`), video filter, and frame rendering are untouched.
_Avoid_: theme (alone, ambiguous with the **Video Palette**'s `ColorTheme`), skin, color theme — internal identifiers, file names, locale keys, and documentation use Interface Theme / `interface_theme` naming; the mandated spellings `Config > Theme` (menu label text), `[theme]` (settings section), and the framework's `ThemePreference` API are the explicit carve-out

**Turbo**:
Autofire for NES A or B on one **Pad Port** under that port's **Turbo Mode**, alternating the button on and off through the same per-frame resolver in both modes. A **Rewind Mode** session and a user **Pause** preserve Turbo state; a config window, pad loss, focus loss, halt or ROM load still clear it.
_Avoid_: rapid fire, toggle (ambiguous without naming the mode)

**Turbo Mode**:
The per-**Pad Port** choice, defaulting to Latch, governing both keyboard and gamepad Turbo **Bindings** on that port. Latch: a fresh Turbo press toggles autofire until pressed again or the corresponding normal A/B input clears it. Hold: autofire runs only while a Turbo A/B Binding is physically held, and releasing it exits turbo. The **Input Mapping** persists the mode and the bindings (gamepad defaults are the left and right triggers, keyboard unbound).
_Avoid_: gamepad turbo mode (the mode governs keyboard bindings too)

**Playback Speed**:
The `nes_gui` host-side speed multiplier (1x, 4x, or 1/4x) in effect while a **Pad Port** A speed binding is held: 4x runs emulated frames faster and 1/4x slower, and release returns to 1x. Momentary only (no latch, unlike **Turbo Mode**): fast held alone is 4x and slow held alone is 1/4x, both held cancel to 1x, and releasing one of two applies the still-held other. Only Player 1 sources count (the pad driving Pad Port A, **Pad Pin** assignment included, and the Port A keyboard profile); Player 2 never changes it. The bindings are remappable in Config > Input and persisted like other controller bindings (gamepad defaults LeftTrigger2 = fast and RightTrigger2 = slow, keyboard unbound), but the current speed is presentation only — never persisted, never in a save state, and distinct from **Turbo** autofire and the movie idle skip. Unlike Turbo, speed is never preserved across a suspension: Pause, **Rewind Mode**, a config window, pad loss, focus loss, halt, or a ROM/save-state load clears it everywhere (resolver and device engagements alike), and a binding still physically held afterwards — including a trigger held when a pad first appears — does not engage until released and pressed again. While the effective multiplier is not 1x the status line shows `| 4x` or `| 1/4x` (both-held cancellation shows nothing), and the live sink is fed silence for the nominal interval the stepped frames covered instead of their samples, discarding queued 1x audio on engagement (ADR 0057).
_Avoid_: turbo speed, fast-forward (movie skip), emulation speed

**Pacing**:
One driver decision per frame: whether to throttle plus the frame deadline (`Pacing { throttle, deadline }`). Deadlines advance on an accumulated **Frame Duration** grid (3-frame catch-up cap, 250 ms lag resync), not re-anchored to the real wake-up time. The driver decides; the front end applies it: the windowless loop sleeps with `spin_sleep` until the deadline, the winit loop sets `ControlFlow::WaitUntil(deadline)` or `ControlFlow::Poll`. The video sink never changes pacing: interactive always throttles, movie playback throttles unless `--no-throttle` or `--output`.
_Avoid_: frame limiter (the decision, not the sleeper), vsync (the wgpu present mode is separate)

**Frame Duration**:
One NTSC PPU frame: 89,342 dots (341 x 262) at the 5,369,319 Hz master clock = 16.639 ms (60.0985 Hz), canonical as `nes_core::timing::FRAME_DURATION`. All front ends pace wall-clock emulation to this rate; display refresh and the audio device rate are presentation concerns and never redefine the emulated frame. The exact rational rate is `5,369,319 / 89,342`.
_Avoid_: 60 fps (as the emulation rate), 16.6 ms

## Language — Profiling & Performance

Core domain for measuring and optimizing emulation throughput. No-window != no-render; Self >3% defines a Hot Path.

**Profiling Profile**:
Cargo build profile `[profile.profiling]` inheriting `release` with full debug symbols (`debug=2`, `strip=false`, `lto=false`). Frame pointers forced via `RUSTFLAGS="-C force-frame-pointers=yes"` so `perf record -g` yields complete stacks. Never shipped; only for `perf.data`/`flamegraph`.
_Avoid_: release with debug, bench profile

**Headless Execution**:
Movie playback with no host window (`run --movie --video-out none`), still rendering through `NesRender` with no canvas. Playback renders a logical 1x frame since spec #38, so `set_pixel` and the frame upload stay below the 1% Self cut-off (the spec measured `set_pixel` ~2.3% while the display path replicated every pixel 4x4). Distinct from a future `NullRender` zero-render mode.
_Avoid_: no-render, offscreen

**No-throttle**:
Disabling the frame-deadline sleep in `RunAction` movie playback (`run --movie --no-throttle` skips the **Pacing** wait). Required for throughput measurement; with it, wall time is sleep-bound, not emulation-bound.
_Avoid_: unlimited fps, uncapped

**Frame Budget**:
Wall-clock budget per emulated frame: the NTSC **Frame Duration**, ~16.639 ms (`nes_core::timing::FRAME_DURATION`). `--video-out none`+`--no-throttle` measures headroom against this budget.
_Avoid_: frame limit, fps target, 16.6 ms

**Busy-Frame Fixture**:
Fixed save-state start point each frame-bench sample restores: a sprite-heavy gameplay frame per game, reached from power-on by a pinned input script and captured via `snapshot::save_state_json`. Every sample times the identical frame.
_Avoid_: complexed frame, saved state (ambiguous), test ROM

**Hot Path**:
Instruction sampling Self overhead >3% in `perf report --no-children`. Leaf cost after inlining; Children is call-graph roll-up. Baseline 2000-frame windowed `warped.fm2` sample (`--no-throttle`, profiling profile, frame pointers, `perf record -F 997 -g`): `Ppu::tick` 47.7%, `NesMachine::tick` 6.5%, `Microcode::exec` 6.2%, `Cartridge::read` 3.6%, `Cpu::tick` 3.4%, `SpriteManager::update_ctrl_status` 3.4%, `NesMcu::tick_apu` 3.3%, `Cartridge::on_ppu_tick` 3.0%. The shares are relative: spec #38 removed work around these leaves, so the survivors rank higher over a smaller total (instructions per frame 59.0 M to 51.0 M). A small per-Dot leaf can sample above its true cost — `update_ctrl_status` shows 3.4% Self, while removing the per-Dot status merge measured 0.4% of instructions in the spec #38 ablations; confirm a candidate with an ablation instead of acting on one symbol.
_Avoid_: hot spot (ambiguous), bottleneck (use only after budget miss)

**Sampling (perf)**:
`perf record -F 997 -g` sampling `cpu/cycles:Pu` at ~1kHz with call-graph into `/tmp/perf.data`. Text report via `perf report --stdio`. Overhead 1–2%; trade-off vs Cachegrind's cache-miss model (20× slower, not installed).
_Avoid_: tracing, instrumentation

**Flamegraph**:
Folded-stack visualization via `cargo flamegraph --profile profiling` collapsing `perf` samples into width proportional to Self overhead. Output `/tmp/flamegraph.svg`; complements `perf report` for call-graph navigation.
_Avoid_: flame chart (different), perf report (text)

## Language — Save state

**Save point**:
The frame boundary at which a save is taken: the moment `process_frame()` returns, at the end of the CPU cycle containing the VBlank set dot (241.1). The PPU timing there is scanline 241, dot 2–4. Mid-instruction CPU state at this point is part of the saved frame.
_Avoid_: scanline 261 save point, exact dot 0, exact VBlank set dot 241.1 as the returned timing

**Frame boundary**:
The end of the CPU cycle containing the VBlank set dot (PPU timing 241.2–241.4). The frame counter advances at the next 261→0 wrap, which happens inside the next `process_frame()` call, so a frame number read at the boundary is the count of completed wraps.
_Avoid_: frame end after scanline 261

**Save State**:
The on-disk file artifact holding one **Snapshot DTO** at a frame boundary, written and read through the GUI's File > Save State / Load State actions (ADR 0056). A `nes_gui` save file is a JSON envelope — the canonicalized absolute `rom_path` of the ROM the machine was built from plus the unchanged DTO nested as `snapshot` — so a switching load can build a replacement machine from the stored ROM; a plain DTO file (as `nescli` writes) carries no path and loads in the GUI only when its hash matches the loaded ROM. Distinct from the DTO it contains, from in-memory snapshots, and from a **Rewind Entry** (one buffered moment with its preview frame, never persisted as a file).
_Avoid_: snapshot (the DTO inside the file, or an in-memory capture), checkpoint file, slot

**Snapshot DTO**:
The versioned, serde-serialized mirror of emulator state that is written to a save file. Separate from core types, which carry no serde derives, and distinct from `CpuSnapshot`, which is the read-model for register inspection.
_Avoid_: save state (the file artifact, see **Save State**), `CpuSnapshot`

**Format version**:
The number in a snapshot that identifies its layout. It bumps on any layout change or change to a saved field's meaning. A load with a different format version is refused, not migrated.
_Avoid_: build version, emulator version

**Mapper state**:
The per-board part of a snapshot: the `MapperState` enum, with one variant per concrete mapper type holding that mapper's saved fields. Produced by `Mapper::snapshot` and applied by `Mapper::restore`.
_Avoid_: mapper snapshot (ambiguous with the file), cartridge state (covers memory too)

**Mapper tag**:
The `MapperState` variant name that identifies the concrete mapper type. A load whose saved tag differs from the rebuilt mapper's tag is refused.
_Avoid_: mapper ID (the iNES number, which maps to a tag but is not one)

**Config**:
Values set from the ROM header or CLI override that emulation never changes (for example VRC variant, MMC3 IRQ revision, MMC5 WRAM size). Rebuilt on load, never saved.
_Avoid_: state (config is not saved), settings

## Language — GUI Settings

**Settings file** (`settings.toml`):
The one TOML document where every persisted `nes_gui` preference lives, in the platform app config directory: `[input]`, `[font]`, `[audio]` (with the nested `[audio.stereo_widener]` and `[audio.stereo_mix]` tables), `[hotkeys]`, `[language]`, `[palette]` and `[rewind]` (with the nested `[rewind.pad]` and `[rewind.keyboard]` binding tables) as top-level tables. Missing sections, tables and keys mean defaults; unknown keys are ignored on load and preserved on save; comments and formatting survive a GUI write. The **Recent ROMs** list is not a setting and keeps its own text file. ADR 0045 owns the one-file decision.
_Avoid_: config.json, per-setting JSON files, settings.json

## Language — GUI Language

**Language setting**:
The desktop GUI's interface language, `English` or `简体中文`, persisted as a BCP 47 tag (`en`, `zh-CN`) in the `[language]` section of `settings.toml`. A saved choice always wins; only when none is usable does the OS locale decide, mapping any `zh*` tag to Simplified Chinese and everything else to English.
_Avoid_: locale (the OS tag that is mapped, not the stored choice), translation file

**CJK fallback**:
A CJK-capable system font appended behind the user's chosen font family while Chinese is active, so Han glyphs render without bundling a font. Discovered once from the system font database and cached; when none exists a warning is logged and Chinese may render as tofu.
_Avoid_: bundled font, default font

## Language — GUI Idle Inhibition

**Idle Inhibition**:
The OS assertion `nes_gui` holds while gameplay runs, keeping the display awake (no screensaver or blanking) and the system from idle-sleeping. Held only while a machine is stepping frames with no config window open, no Rewind Mode and no minimized window; released on any of those pauses. Best effort: a refused OS call is logged once and retried only after the next off-to-on transition.
_Avoid_: screensaver disable, caffeine, keep-awake
