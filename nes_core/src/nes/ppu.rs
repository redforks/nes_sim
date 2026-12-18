mod batch_convert;
mod oam;
pub mod palette;
// The former two-dot `pixel_pipeline` output stage is retired (ticket
// #62): per-dot geometry writes only the palette index into the flat
// buffer, and the frame is flushed in linear raster order at the VBL
// set dot — see `Ppu::flush_palette_index_buffer` in `ppu.rs`.
mod registers;
mod sprite;

use std::num::NonZeroU64;

use crate::nes::{
    mapper::{Cartridge, PpuFetchKind, PpuRenderState},
    ppu::{palette::ColorTheme, sprite::SpriteManager},
};
pub(crate) use oam::{Attribute, Oam, Sprite};
use palette::Palette;
pub use palette::Pixel;
use registers::{PpuCtrl, PpuMask, PpuStatus, Registers};
pub(crate) use sprite::{
    SpriteEvalModeTag, SpriteManagerState, SpriteOverflowEvalState, SpriteRowState,
};

// Pixel, palette data and COLORS are defined in the submodule `palette`.

/// Visible frame dimensions: the flat palette-index buffer holds exactly
/// one entry per visible beam position (`y * 256 + x`).
pub const VISIBLE_WIDTH: u16 = 256;
pub const VISIBLE_HEIGHT: u16 = 240;
pub const TOTAL_PIXELS: u16 = VISIBLE_HEIGHT * VISIBLE_WIDTH;

// PPU Timing Constants
/// PPU open-bus latch decay, in PPU dots at the NTSC dot clock
/// (21.477272/4 = 5.369318 MHz): the fastest 1-bit (bit 7) is gone after
/// 3 ms, the slowest (bit 0) after 30 ms. The latch is the `_io_db0`..`_io_db7`
/// trace capacitance inside the PPU, not OAM DRAM, so its timing is unrelated
/// to the ~1.3 ms OAM refresh figure.
///
/// Hardware: "At least one bit in this value decays after 3ms to 30ms, faster
/// when the PPU is warm" (https://www.nesdev.org/wiki/PPU_registers); measured
/// 4-21 ms across consoles, warm (https://forums.nesdev.org/viewtopic.php?t=24639).
/// The previous value here, 3_221_591 dots (~600 ms, ~36 frames), came from
/// blargg's `ppu_open_bus` readme ("about 600 milliseconds (some decay sooner)")
/// which describes the cold slowest-bit upper bound, not warm behaviour.
const PPU_OPEN_BUS_DECAY_TICKS: u64 = 16_108;
/// Extra hold time per lower bit: bit 7 = `PPU_OPEN_BUS_DECAY_TICKS` (3 ms),
/// bit 0 = 3 ms + 7 steps = 30 ms. Ascending hold time as the bit index falls
/// reproduces lidnariq's `$3F` -> `$1F` -> `$0F` observation on a warm PPU
/// (https://forums.nesdev.org/viewtopic.php?p=143801#p143801), where bit 5 goes
/// first, then bit 4, while bits 3-0 outlive a frame.
const PPU_OPEN_BUS_DECAY_STEP_TICKS: u64 = 20_710;
/// Hold time of the slowest latch bit: after this no bit of the latch is left.
#[cfg(test)]
const PPU_OPEN_BUS_DECAY_MAX_TICKS: u64 =
    PPU_OPEN_BUS_DECAY_TICKS + 7 * PPU_OPEN_BUS_DECAY_STEP_TICKS;

/// Per-bit decay deadline offset; bit 7 decays first, bit 0 last.
#[inline]
const fn open_bus_decay_ticks(bit: usize) -> u64 {
    PPU_OPEN_BUS_DECAY_TICKS + (7 - bit) as u64 * PPU_OPEN_BUS_DECAY_STEP_TICKS
}

/// Width of the back-to-back $2007 PPUDATA ignore window, in PPU dots
/// (~2 CPU cycles): a second read landing inside it is fully ignored.
/// Mesen2 sets `_ignoreVramRead = 6` at the read and decrements once per
/// PPU cycle, so read cycles through +5 are ignored and +6 is normal.
const PPUDATA_IGNORE_WINDOW_DOTS: u64 = 5;

/// Save-state mirror of [`TileCache`] in core types.
#[derive(Debug, Clone, Copy)]
pub(crate) struct TileCacheState {
    pub(crate) bitplane_low: u8,
    pub(crate) bitplane_high: u8,
    pub(crate) palette_idx: u8,
    pub(crate) remaining: u8,
}

/// Save-state mirror of [`BackgroundActivation`]: the register snapshot a
/// pending tile-cache fill will draw from.
#[derive(Debug, Clone, Copy)]
pub(crate) struct BackgroundActivationState {
    pub(crate) screen_x: u8,
    pub(crate) vram_addr: u16,
    pub(crate) fine_x: u8,
    pub(crate) ctrl: u8,
}

/// Full [`Ppu`] execution state for save-states (ticket #184).
///
/// Covers timing, registers, palette/OAM RAM, sprite evaluation, and the
/// tile/activation pipeline. Deliberately excluded (rebuilt or rewritten
/// each frame): framebuffer, palette index buffer, color splits, color
/// theme.
#[derive(Debug, Clone)]
pub(crate) struct PpuState {
    pub(crate) scanline: u16,
    pub(crate) dot: u16,
    pub(crate) odd_frame: bool,
    pub(crate) frame_no: usize,
    pub(crate) cycle: u64,
    pub(crate) vblank_entered: bool,
    pub(crate) suppress_vblank_pending: bool,
    pub(crate) ren_latched_at_338: bool,
    pub(crate) registers_ctrl: u8,
    pub(crate) registers_mask: u8,
    pub(crate) registers_status: u8,
    pub(crate) vram_addr: u16,
    pub(crate) temp_vram_addr: u16,
    pub(crate) fine_x: u8,
    pub(crate) write_toggle: bool,
    pub(crate) ppudata_buffer: u8,
    pub(crate) bus_latch: u8,
    pub(crate) bus_latch_decay_deadlines: [u64; 8],
    pub(crate) bus_latch_earliest_decay: u64,
    pub(crate) palette_data: [u8; 0x20],
    pub(crate) oam_data: [u8; 256],
    pub(crate) oam_addr: u8,
    pub(crate) sprite: SpriteManagerState,
    pub(crate) tile_cache: TileCacheState,
    pub(crate) background_anchor: Option<BackgroundActivationState>,
    pub(crate) pending_background_activation: Option<BackgroundActivationState>,
    pub(crate) ppudata_last_read: Option<(NonZeroU64, u8)>,
}

fn background_activation_state(a: &BackgroundActivation) -> BackgroundActivationState {
    BackgroundActivationState {
        screen_x: a.screen_x,
        vram_addr: a.vram_addr,
        fine_x: a.fine_x,
        ctrl: a.ctrl.into_bytes()[0],
    }
}

impl Ppu {
    /// Capture the full execution state.
    pub(crate) fn capture_ppu_state(&self) -> PpuState {
        PpuState {
            scanline: self.timing.scanline,
            dot: self.timing.dot,
            odd_frame: self.timing.odd_frame,
            frame_no: self.timing.frame_no,
            cycle: self.cycle,
            vblank_entered: self.vblank_entered,
            suppress_vblank_pending: self.suppress_vblank_pending,
            ren_latched_at_338: self.ren_latched_at_338,
            registers_ctrl: self.registers.ctrl.into_bytes()[0],
            registers_mask: self.registers.mask.into_bytes()[0],
            registers_status: self.registers.status.into_bytes()[0],
            vram_addr: self.registers.vram_addr,
            temp_vram_addr: self.registers.temp_vram_addr,
            fine_x: self.registers.fine_x,
            write_toggle: self.registers.write_toggle,
            ppudata_buffer: self.registers.ppudata_buffer,
            bus_latch: self.registers.bus_latch,
            bus_latch_decay_deadlines: self.registers.bus_latch_decay_deadlines,
            bus_latch_earliest_decay: self.registers.bus_latch_earliest_decay,
            palette_data: self.palette.data,
            oam_data: *self.oam.as_bytes(),
            oam_addr: self.oam_addr,
            sprite: self.sprite.capture_sprite_state(),
            tile_cache: TileCacheState {
                bitplane_low: self.tile_cache.bitplane_low,
                bitplane_high: self.tile_cache.bitplane_high,
                palette_idx: self.tile_cache.palette_base >> 2,
                remaining: 8 - self.tile_cache.col,
            },
            background_anchor: self
                .background_anchor
                .as_ref()
                .map(background_activation_state),
            pending_background_activation: self
                .pending_background_activation
                .as_ref()
                .map(background_activation_state),
            ppudata_last_read: self.ppudata_last_read,
        }
    }

    /// Restore a state previously produced by [`Self::capture_ppu_state`].
    /// The framebuffer, palette index buffer, color splits, and color theme
    /// are intentionally left untouched (excluded from the save format).
    #[inline(never)]
    pub(crate) fn restore_ppu_state(&mut self, s: &PpuState) {
        self.timing.scanline = s.scanline;
        self.timing.dot = s.dot;
        self.timing.odd_frame = s.odd_frame;
        self.timing.frame_no = s.frame_no;
        self.cycle = s.cycle;
        self.vblank_entered = s.vblank_entered;
        self.suppress_vblank_pending = s.suppress_vblank_pending;
        self.ren_latched_at_338 = s.ren_latched_at_338;
        self.registers.ctrl = PpuCtrl::from_bytes([s.registers_ctrl]);
        self.registers.mask = PpuMask::from_bytes([s.registers_mask]);
        self.registers.status = PpuStatus::from_bytes([s.registers_status]);
        // Derived, never serialized: rebuild from the restored registers.
        self.refresh_nmi_level();
        self.registers.vram_addr = s.vram_addr;
        self.registers.temp_vram_addr = s.temp_vram_addr;
        self.registers.fine_x = s.fine_x;
        self.registers.write_toggle = s.write_toggle;
        self.registers.ppudata_buffer = s.ppudata_buffer;
        self.registers.bus_latch = s.bus_latch;
        self.registers.bus_latch_decay_deadlines = s.bus_latch_decay_deadlines;
        self.registers.bus_latch_earliest_decay = s.bus_latch_earliest_decay;
        self.palette.data = s.palette_data;
        self.palette.refresh_lut();
        *self.oam.as_bytes_mut() = s.oam_data;
        self.oam_addr = s.oam_addr;
        self.sprite.restore_sprite_state(&s.sprite);
        self.tile_cache.bitplane_low = s.tile_cache.bitplane_low;
        self.tile_cache.bitplane_high = s.tile_cache.bitplane_high;
        self.tile_cache.palette_base = s.tile_cache.palette_idx << 2;
        self.tile_cache.col = 8 - s.tile_cache.remaining;
        // Derived, never serialized: re-expand from the restored planes.
        self.tile_cache.row = expand_row(
            s.tile_cache.bitplane_low,
            s.tile_cache.bitplane_high,
            s.tile_cache.palette_idx << 2,
        );
        self.background_anchor = s.background_anchor.map(|a| {
            BackgroundActivation::from_parts(
                a.screen_x,
                a.vram_addr,
                a.fine_x,
                PpuCtrl::from_bytes([a.ctrl]),
            )
        });
        self.pending_background_activation = s.pending_background_activation.map(|a| {
            BackgroundActivation::from_parts(
                a.screen_x,
                a.vram_addr,
                a.fine_x,
                PpuCtrl::from_bytes([a.ctrl]),
            )
        });
        self.ppudata_last_read = s.ppudata_last_read;
    }
}

/// Expands one pattern plane byte into eight byte slots: slot `k` holds
/// bit `7 - k` (i.e. the pixel column `k` selects the slot directly, no
/// per-pixel variable shift). Built once at compile time; 2 KiB, L1-hot.
const fn expand_plane_word(b: u8) -> u64 {
    let mut w = 0u64;
    let mut k = 0u32;
    while k < 8 {
        w |= (((b >> (7 - k)) & 1) as u64) << (8 * k);
        k += 1;
    }
    w
}

const EXPAND_PLANE: [u64; 256] = {
    let mut t = [0u64; 256];
    let mut b = 0usize;
    while b < 256 {
        t[b] = expand_plane_word(b as u8);
        b += 1;
    }
    t
};

/// Dots of a visible scanline that belong to a plain pixel group of
/// [`Ppu::tick_3_visible_pixels`]: `2..=253` minus `63..=65` (the group
/// holding the sprite-eval begin). 512 entries so any `u16` dot masks into
/// range with no bounds check; only the first 341 are ever addressed.
const FAST_PIXEL_DOT: [bool; 512] = {
    let mut table = [false; 512];
    let mut dot = 2usize;
    while dot <= 253 {
        table[dot] = !(dot >= 63 && dot <= 65);
        dot += 1;
    }
    table
};

/// Expand both pattern planes into eight combined color slots packed as
/// one `u64` (slot `i` in byte `i`), with the tile's palette base OR'd into
/// every column byte: no byte exceeds 15, so the OR cannot carry across a
/// byte boundary. The pixel path consumes one byte per shift (`row as u8`,
/// `row >>= 8`) instead of indexing a pattern array and OR-ing the base per
/// pixel.
fn expand_row(low: u8, high: u8, palette_base: u8) -> u64 {
    // Each expanded byte is 0 or 1, so shifting the high plane's
    // packed word left by one bit cannot carry across a byte
    // boundary: the bit shifted into byte `i` from byte `i - 1` is
    // that byte's `>> 7` term, always zero for a 0/1 byte. One OR
    // therefore combines both planes for all eight columns.
    let combined = EXPAND_PLANE[low as usize] | (EXPAND_PLANE[high as usize] << 1);
    combined | (0x0101_0101_0101_0101 * u64::from(palette_base))
}

#[derive(Copy, Clone)]
struct TileCache {
    bitplane_low: u8,
    bitplane_high: u8,
    /// Background palette index pre-shifted (`palette_idx << 2`): the
    /// `bg_lut` slot base, so the per-pixel path pays one OR instead
    /// of a shift plus an OR. Captured back to the unshifted index in
    /// the save-state mirror.
    palette_base: u8,
    /// Next sub-tile column to consume: `0..=7` while live, `8` when
    /// the cache is exhausted. The saved mirror stores the inverse
    /// (`remaining = 8 - col`), so a saved exhausted cache restores
    /// exhausted.
    col: u8,
    /// Per-column combined color indices with the palette base already
    /// OR'd in, packed one column per byte (see `expand_row`): the pixel
    /// path consumes it by shift instead of indexing a pattern array and
    /// OR-ing the base per pixel. Derived, never serialized: rebuilt from
    /// the planes on restore.
    row: u64,
}

impl Default for TileCache {
    fn default() -> Self {
        // Starts exhausted (`col == 8`, the old `remaining == 0`) so
        // the first pixel fetch fills before consuming, exactly as
        // the zeroed cache did.
        Self {
            bitplane_low: 0,
            bitplane_high: 0,
            palette_base: 0,
            col: 8,
            row: 0,
        }
    }
}

impl TileCache {
    #[inline]
    fn consume(&mut self) -> (u8, u8) {
        // `col` is `0..=7` by construction (`consume` only runs with
        // `col < 8`); masking keeps the shift in range without a panic
        // branch on the per-pixel path. The row byte carries the palette
        // base, so only the raw 2-bit color index is returned alongside.
        let s = (self.col & 7) * 8;
        self.col += 1;
        (self.palette_base, ((self.row >> s) as u8) & 0x03)
    }
}

/// A mid-frame `$2001` color change (ticket #63): the beam position at
/// which the change takes effect, plus the color configuration in force
/// before the write. The flush applies `mask` below `index` and the new
/// configuration at/after it — the new configuration is the next split's
/// `mask`, or the live mask at flush time for the final segment.
#[derive(Copy, Clone, Debug, PartialEq, Eq)]
pub struct ColorSplit {
    index: u16,
    mask: u8,
}

impl ColorSplit {
    pub const fn new(index: u16, mask: u8) -> Self {
        Self { index, mask }
    }

    /// Linear beam index where this split takes effect.
    pub const fn index(self) -> u16 {
        self.index
    }

    /// PPUMASK byte in force below [`Self::index`].
    pub const fn mask(self) -> u8 {
        self.mask
    }
}

/// One contiguous `[start, end)` run of pixels rendered under one PPUMASK
/// byte, in raster order.
#[derive(Copy, Clone, Debug, PartialEq, Eq)]
pub struct ColorSegment {
    start: usize,
    end: usize,
    mask: u8,
}

impl ColorSegment {
    pub const fn new(start: usize, end: usize, mask: u8) -> Self {
        Self { start, end, mask }
    }

    pub const fn start(self) -> usize {
        self.start
    }

    pub const fn end(self) -> usize {
        self.end
    }

    pub const fn mask(self) -> u8 {
        self.mask
    }

    pub fn contains(self, linear: usize) -> bool {
        (self.start..self.end).contains(&linear)
    }
}

/// One frame's color segments: the mid-frame splits plus the PPUMASK latched
/// at the VBL set dot for the final segment. A split closes the segment below
/// its index with its `mask`; the final segment uses `final_mask`.
#[derive(Copy, Clone)]
pub struct FrameSegments<'a> {
    splits: &'a [ColorSplit],
    final_mask: u8,
}

impl<'a> FrameSegments<'a> {
    pub const fn new(splits: &'a [ColorSplit], final_mask: u8) -> Self {
        Self { splits, final_mask }
    }

    /// Mid-frame color changes in beam order.
    pub fn splits(self) -> impl Iterator<Item = ColorSplit> + 'a {
        self.splits.iter().copied()
    }

    /// PPUMASK of the final segment, latched at the VBL set dot.
    pub const fn final_mask(self) -> u8 {
        self.final_mask
    }

    /// Contiguous `[start, end)` pixel ranges with the mask each renders
    /// under, in raster order. The one definition of segment boundaries: the
    /// host flush, the shader mirror and tests all follow it.
    pub fn segments(self) -> impl Iterator<Item = ColorSegment> + 'a {
        let total = usize::from(TOTAL_PIXELS);
        let mut start = 0usize;
        let mut splits = self.splits();
        std::iter::from_fn(move || {
            if let Some(split) = splits.next() {
                let end = usize::from(split.index()).min(total);
                let segment = ColorSegment::new(start, end, split.mask());
                start = end;
                Some(segment)
            } else if start < total {
                let segment = ColorSegment::new(start, total, self.final_mask);
                start = total;
                Some(segment)
            } else {
                None
            }
        })
    }

    /// Mask for one linear beam index: the first split above it, else the
    /// final mask. The shader's `segment_mask` is the WGSL mirror.
    pub fn mask_at(self, linear: u16) -> u8 {
        let linear = usize::from(linear);
        self.segments()
            .find(|segment| segment.contains(linear))
            .map_or(self.final_mask, ColorSegment::mask)
    }
}

#[derive(Copy, Clone)]
struct BackgroundActivation {
    screen_x: u8,
    vram_addr: u16,
    fine_x: u8,
    ctrl: PpuCtrl,
    // Anchor geometry derived once at snapshot/restore: the vertical half
    // and the nametable selects are screen_x-invariant, so the per-tile
    // fetch (`fetch_tile_data`, ~7680/frame) pays only the world_x add.
    // World X of the anchor tile's first column (`coarse_x * 8 + fine_x`).
    world_x_base: u16,
    /// Nametable X select bit of the anchor (`nt_select & 1`).
    nt_select_x_base: u8,
    /// `$2000 + nt_idx * $400 + nt_y * 32` for nametable-X select 0 and 1:
    /// the nametable byte address is one indexed load plus `nt_x`.
    nt_row_bases: [u16; 2],
    /// `$2000 + nt_idx * $400 + $3C0 + (nt_y >> 2) * 8` for nametable-X
    /// select 0 and 1: the attribute address adds only `nt_x >> 2`.
    attr_row_bases: [u16; 2],
    /// `((nt_y >> 1) & 1) << 2`: the scanline-fixed half of the attribute
    /// shift; the fetch adds the `nt_x` half.
    attr_shift_base: u8,
    /// `pattern_table_base + fine_y`: the tile fetch adds `nt_byte * 16`.
    pattern_base: u16,
}

impl BackgroundActivation {
    fn snapshot(ppu: &Ppu, screen_x: u8) -> Self {
        Self::from_parts(
            screen_x,
            ppu.registers.vram_addr,
            ppu.registers.fine_x,
            ppu.registers.ctrl,
        )
    }

    fn from_parts(screen_x: u8, vram_addr: u16, fine_x: u8, ctrl: PpuCtrl) -> Self {
        let coarse_x = vram_addr & 0x001F;
        let coarse_y = (vram_addr >> 5) & 0x001F;
        let fine_y = ((vram_addr >> 12) & 0x0007) as u8;
        let nt_select = ((vram_addr >> 10) & 0x03) as u8;
        let world_y = coarse_y * 8 + u16::from(fine_y);
        let wrapped_y = if world_y >= 240 {
            world_y - 240
        } else {
            world_y
        };
        let nt_y = (wrapped_y >> 3) as u8;
        let nt_select_x_base = nt_select & 0x01;
        let nt_select_y = ((nt_select >> 1) + u8::from(world_y >= 240)) & 0x01;
        let mut nt_row_bases = [0u16; 2];
        let mut attr_row_bases = [0u16; 2];
        for select_x in 0..2usize {
            let nt_base = 0x2000 + ((nt_select_y as usize) << 1 | select_x) as u16 * 0x0400;
            nt_row_bases[select_x] = nt_base + u16::from(nt_y) * 32;
            attr_row_bases[select_x] = nt_base + 0x03c0 + u16::from(nt_y >> 2) * 8;
        }
        let pattern_base = if ctrl.background_pattern_table() {
            0x1000
        } else {
            0
        } + u16::from(fine_y);
        Self {
            screen_x,
            vram_addr,
            fine_x,
            ctrl,
            world_x_base: coarse_x * 8 + u16::from(fine_x),
            nt_select_x_base,
            nt_row_bases,
            attr_row_bases,
            attr_shift_base: ((nt_y >> 1) & 0x01) << 2,
            pattern_base,
        }
    }
}

impl RenderingStatus {
    /// Band for one scanline number. Pure function of `scanline`, shared
    /// by `Timing::status` so the mapping lives in exactly one place.
    const fn for_scanline(scanline: u16) -> RenderingStatus {
        match scanline {
            0..=239 => RenderingStatus::Visible,
            240 => RenderingStatus::PostRender,
            241 => RenderingStatus::EnterVerticalBlank,
            261 => RenderingStatus::PreRender,
            _ => RenderingStatus::RemainVerticalBlank,
        }
    }
}
/// Scanline band of one NTSC frame (nesdev `PPU_rendering` line-by-line
/// timing). `Ppu::tick` dispatches on this; it is derived from
/// `Timing::scanline`, never stored (ADR-0019).
#[derive(Copy, Clone, Debug, PartialEq, Eq)]
pub(crate) enum RenderingStatus {
    /// Scanline 261 (aka -1): fills shift registers for scanline 0.
    PreRender,
    /// Scanlines 0–239: picture region.
    Visible,
    /// Scanline 240: idle line before VBL sets.
    PostRender,
    /// Scanline 241: vblank entry; the VBL flag sets at dot 1 and the
    /// buffered frame flushes.
    EnterVerticalBlank,
    /// Scanlines 242–260: remaining blanking interval, no memory accesses.
    RemainVerticalBlank,
}

#[derive(Copy, Clone, Default)]
pub struct Timing {
    scanline: u16,
    dot: u16,
    odd_frame: bool,
    frame_no: usize,
}

impl Timing {
    fn new() -> Self {
        Self {
            scanline: 261,
            dot: 0,
            odd_frame: false,
            frame_no: 0,
        }
    }

    fn reset(&mut self) {
        self.odd_frame = false;
    }

    fn next_visible_x(&self) -> Option<u8> {
        (self.in_visible_scanline() && self.is_visible_dots()).then(|| (self.dot - 1) as u8)
    }

    const fn is_visible_dots(&self) -> bool {
        self.dot >= 1 && self.dot <= 256
    }

    /// Return true if dot is in sprite-evaluation dots (65-256), after the
    /// secondary-OAM clear phase
    const fn in_sprite_eval_dots(&self) -> bool {
        // Single compare: dots are 0..=340, so `dot - 65` wraps for
        // dots below 65 and stays below 192 exactly for 65..=256.
        self.dot.wrapping_sub(65) < 192
    }

    #[inline]
    fn advance(&mut self, status: RenderingStatus, ren_latched_at_338: bool) {
        // Straight-line form of the old dot match: every dot below 339
        // just ticks on. Bit-identical wrap/odd-frame-skip below.
        if self.dot < 339
            || (self.dot == 339
                && (status != RenderingStatus::PreRender
                    || (!self.odd_frame || !ren_latched_at_338)))
        {
            self.dot += 1;
        } else {
            self.dot = 0;
            self.scanline += 1;
            if status == RenderingStatus::PreRender {
                self.scanline = 0;
                self.odd_frame = !self.odd_frame;
                self.frame_no += 1;
            }
        }
    }

    pub(crate) fn frame_no(&self) -> usize {
        self.frame_no
    }

    /// Restores the VBlank-entry save-point timing (ADR 0024): scanline
    /// 241, dot 2..=4, and the saved frame number. Callers validate the
    /// scanline/dot before calling.
    pub(crate) fn set_save_point(&mut self, scanline: u16, dot: u16, frame_no: usize) {
        self.scanline = scanline;
        self.dot = dot;
        self.frame_no = frame_no;
    }

    pub fn scanline(&self) -> u16 {
        self.scanline
    }

    pub fn dot(&self) -> u16 {
        self.dot
    }

    /// Scanline band for state dispatch (ADR-0019): derived from
    /// `scanline` alone (261 / <240 / ==240 / 241 / 242–260).
    const fn status(&self) -> RenderingStatus {
        RenderingStatus::for_scanline(self.scanline)
    }

    const fn in_visible_scanline(&self) -> bool {
        // Same ranges as `status()`: Visible is scanlines 0..=239.
        // A direct compare keeps the per-pixel callers lean.
        self.scanline < 240
    }

    /// Return true if ppu should active for current scanline.
    /// Note, if ppu rendering is disabled (both front and background), ppu is also disactivated
    fn in_ppu_active_line(&self) -> bool {
        // although line 261 is not visible, but ppu need to prepare for next frame first line
        // Same ranges as `status()`: Visible (0..=239) or PreRender (261).
        self.scanline < 240 || self.scanline == 261
    }
}

pub struct Ppu {
    registers: Registers,
    palette: Palette,
    oam: Oam,
    oam_addr: u8,
    color_theme: ColorTheme,
    /// Owned RGBA framebuffer (`256*240` pixels, row-major). Written once
    /// per frame by `flush_palette_index_buffer`; served zero-copy via
    /// `frame_bytes` / `frame_pixels`.
    framebuffer: Box<[Pixel; TOTAL_PIXELS as usize]>,

    timing: Timing,

    background_anchor: Option<BackgroundActivation>,
    pending_background_activation: Option<BackgroundActivation>,
    tile_cache: TileCache,
    sprite: SpriteManager,
    /// Set when a $2002 read lands one PPU clock before VBL flag set
    /// (scanline 241 dot 0); the next VBL set is suppressed entirely —
    /// flag never rises, NMI never asserts.
    suppress_vblank_pending: bool,

    /// Rendering-enabled sampled at pre-render dot 338. The odd-frame skipped
    /// clock decision uses this value, not live status at dot 339: blargg
    /// ppu_vbl_nmi 10-even_odd_timing requires a BG enable that becomes
    /// visible only at dot 339 to miss the skip, while one visible at 338
    /// still catches it.
    ren_latched_at_338: bool,

    /// Cumulative system cycle counter, incremented each tick.
    /// Replaces the global `get_system_cycles()` for PPU-internal timing.
    cycle: u64,
    /// Cycle and returned value of the last completing PPUDATA ($2007) read.
    /// A second read landing inside the PPUDATA ignore window (back-to-back
    /// dummy+real reads of page-crossing `lda abs,X`) is fully ignored on
    /// hardware (Mesen2) and re-returns this value. Ignored reads do not
    /// stamp the cycle.
    ///
    /// The stamped cycle is never zero: `$2007` reads are serviced inside
    /// the machine tick, which clocks the PPU before the CPU runs, so the
    /// power-up cycle 0 (before the first tick) cannot reach the stamp.
    ppudata_last_read: Option<(NonZeroU64, u8)>,
    /// Flat palette-index buffer for the current frame (ticket #62, batch
    /// color): one 6-bit palette entry per visible beam position, indexed
    /// by `y * 256 + x`. Allocated once in [`Self::new`] and reused every
    /// frame — no per-frame 61,440-byte allocation, no per-pixel
    /// `(x, y, palette_index)` tuples. The live per-dot path writes only
    /// the resolved palette index here; [`Self::flush_palette_index_buffer`]
    /// resolves indices to RGBA once at the VBL set dot before `finish()`.
    ///
    /// This retires the former two-dot `PixelPipeline` output stage as a
    /// per-pixel delay: raster order is preserved by the flush's linear
    /// scan, and any dot-level color landing offset becomes the stored
    /// split position rather than pipeline slots (see #63). Palette RAM is
    /// still read live at per-dot resolve time, so a palette write takes
    /// effect from its beam position without flushing geometry.
    palette_index_buffer: Box<[u8; VISIBLE_WIDTH as usize * VISIBLE_HEIGHT as usize]>,
    /// Mid-frame `$2001` color changes for the frame being buffered
    /// (ticket #63), in beam order. Consumed and cleared by
    /// [`Self::flush_palette_index_buffer`]; splits recorded after the
    /// flush (during vblank/pre-render) are discarded at the next frame
    /// start, since the live mask already carries them into that frame.
    /// With [`Self::defer_palette_flush`] the VBL flush is skipped
    /// and the splits stay readable through [`Self::frame_segments`] until
    /// the front end has converted the frame.
    color_splits: Vec<ColorSplit>,
    /// When set, the host front end converts [`Self::palette_indices`] on
    /// the GPU: the VBL set dot skips [`Self::flush_palette_index_buffer`]
    /// and leaves the palette index buffer and color splits intact for the
    /// front end to read. Host-only consumers (recording, terminal) need
    /// the flushed RGBA framebuffer, so only the wgpu-only path sets this.
    palette_flush_deferred: bool,
    /// PPUMASK captured at the VBL set dot, i.e. the color configuration of
    /// the final flush segment. A CPU write later in the same tick records a
    /// split at the frame end (index 61,440) and changes the live mask, so a
    /// GPU front end reading the live mask after `process_frame` would apply
    /// the new mask to the whole frame; this latch keeps the frame's mask.
    final_segment_mask: u8,
    /// Set when the PPU timing enters vblank (scanline 241, dot 1).
    /// This is a pure timing event, independent of the $2002 VBL flag
    /// (which `$2002` reads clear and the dot-0 race can suppress).
    /// `NesMachine::process_frame` consumes it via
    /// [`Self::take_vblank_entered`].
    vblank_entered: bool,
    /// Cached `/NMI` level: `status.v_blank() & ctrl.nmi_enable()`.
    ///
    /// `NesMachine` samples the line once per PPU dot, ~89k times per frame,
    /// and each sample re-read both bitfields through `get_bit`. Every site
    /// that can change either bit refreshes this field through
    /// [`Self::refresh_nmi_level`]; `nmi_line_cache_matches_registers_across_a_frame`
    /// checks the cache against the registers at every dot of a frame.
    nmi_level: bool,
    /// Whether the `/NMI` line may have changed since the machine loop last
    /// published it to the CPU detector. Set by every
    /// [`Self::refresh_nmi_level`] call site (all cold: vblank set/clear,
    /// `$2000`/`$2002`, restore, reset) and taken by the per-dot path: with
    /// ~89k dots per frame and a line that moves a handful of times, the
    /// detector update is skipped while clear — bit-exact, since a skipped
    /// update would have republished identical values (`asserted_since` only
    /// moves when the level does, and the dot-0 lagged sample then equals
    /// the already-stored one).
    nmi_dirty: bool,
    /// Cartridge capability cache: the board's mapper observes PPU dots
    /// (`on_ppu_tick`). Set once from the cartridge when the machine is
    /// built; defaults to true so a PPU paired with a cartridge directly
    /// (tests) keeps the hook.
    ppu_tick_hook: bool,
    /// Cartridge capability cache for `notify_vram_address` (A12-filtering
    /// scanline-IRQ boards). Same lifetime as `ppu_tick_hook`.
    vram_notify_hook: bool,
    /// `ppu_tick_hook || vram_notify_hook`, cached so the per-group fast-path
    /// gate spends one load instead of two plus an OR.
    ppu_hooks: bool,
}

/// PPU registers are mirrored every 8 bytes in range $2000-$3FFF;
/// this function normalized $2000, $2008, .. $3ff8 to $2000
fn normalize_ppu_addr(addr: u16) -> u16 {
    addr & 0x2007
}

/// Wrap a PPU address into the 16 KiB bus space.
///
/// `vram_addr` is 15 bits, so the `$4000` wrap decides palette vs cartridge:
/// after wrapping, `$3F00-$3FFF` is palette and everything below is cartridge
/// space. The `$3000-$3EFF` nametable mirror is deliberately not folded here:
/// the cartridge PPU window maps its alias slots to the same nametable banks
/// as `$2000-$2EFF`, so cartridge reads and writes agree either way.
///
/// `$4000` is a power of two, so the mask is exactly the modulo.
fn normalize_vram_addr(address: u16) -> u16 {
    address & 0x3FFF
}

impl Ppu {
    pub(crate) fn new() -> Self {
        Ppu {
            registers: Registers::new(),
            palette: Palette::default(),
            oam: Oam::default(),
            oam_addr: 0,
            color_theme: ColorTheme::default(),
            framebuffer: Box::new([Pixel::default(); TOTAL_PIXELS as usize]),
            timing: Timing::new(),
            background_anchor: None,
            pending_background_activation: None,
            tile_cache: TileCache::default(),
            sprite: SpriteManager::new(),
            suppress_vblank_pending: false,
            ren_latched_at_338: false,
            cycle: 0,
            ppudata_last_read: None,
            palette_index_buffer: Box::new([0; VISIBLE_WIDTH as usize * VISIBLE_HEIGHT as usize]),
            color_splits: Vec::new(),
            palette_flush_deferred: false,
            final_segment_mask: 0,
            vblank_entered: false,
            nmi_level: false,
            nmi_dirty: false,
            ppu_tick_hook: true,
            vram_notify_hook: true,
            ppu_hooks: true,
        }
    }

    /// Cache the cartridge's PPU-observation capabilities, so the per-dot
    /// path tests a PPU-local bool instead of reloading cartridge caps.
    pub(super) fn set_cartridge_hooks(&mut self, ppu_tick: bool, vram_notify: bool) {
        self.ppu_tick_hook = ppu_tick;
        self.vram_notify_hook = vram_notify;
        self.ppu_hooks = ppu_tick || vram_notify;
    }

    /// Whether the cartridge observes PPU dots (either hook). Cached at
    /// construction, so the machine loop's quiet-path gate reads one PPU
    /// field instead of walking into the cartridge.
    #[inline]
    pub(crate) fn has_ppu_hooks(&self) -> bool {
        self.ppu_hooks
    }

    pub(crate) fn set_color_theme(&mut self, theme: ColorTheme) {
        self.color_theme = theme;
    }

    /// Defer the VBL palette flush (host configuration, set before
    /// running): when enabled, the VBL set dot keeps the palette index
    /// buffer and color splits instead of flushing them into the RGBA
    /// framebuffer. A front end that resolves the indices itself (the wgpu
    /// sink) converts them in its fragment shader; every host-side consumer
    /// keeps the default flush.
    pub fn defer_palette_flush(&mut self, enabled: bool) {
        self.palette_flush_deferred = enabled;
    }

    /// Soft reset (front-panel RESET button): the PPU keeps running
    /// mid-frame — scanline, dot, and frame count survive — while the
    /// registers re-latch. OAM, palette, and VRAM survive with it.
    pub(crate) fn reset(&mut self) {
        // https://www.nesdev.org/wiki/PPU_power_up_state
        self.registers.reset();
        self.background_anchor = None;
        self.pending_background_activation = None;
        self.tile_cache = TileCache::default();
        self.timing.reset();
        self.sprite.reset();
        self.registers.write_scroll(0);
        self.ren_latched_at_338 = false;
        self.vblank_entered = false;
        self.refresh_nmi_level();
        // A mid-frame reset leaves pre-reset palette indices in the
        // buffer; they flush as stale values (and report stale to live
        // brightness queries) because the beam keeps advancing past them.
        self.color_splits.clear();
    }

    /// Hard reset (power cycle): the full power-up contract — timing
    /// restarts at pre-render scanline 261 with frame count zero, OAM,
    /// palette, and the frame buffer return to their power-up contents.
    /// The color theme is host configuration, so it is preserved.
    pub(super) fn reset_hard(&mut self) {
        // https://www.nesdev.org/wiki/PPU_power_up_state
        self.registers.reset();
        self.palette = Palette::default();
        self.oam = Oam::default();
        self.oam_addr = 0;
        self.timing = Timing::new();
        self.background_anchor = None;
        self.pending_background_activation = None;
        self.tile_cache = TileCache::default();
        self.sprite.reset();
        self.registers.write_scroll(0);
        self.suppress_vblank_pending = false;
        self.ren_latched_at_338 = false;
        self.cycle = 0;
        self.ppudata_last_read = None;
        self.palette_index_buffer.fill(0);
        self.framebuffer.fill(Pixel::default());
        self.color_splits.clear();
        self.vblank_entered = false;
        // Level may have moved without a refresh (see `nmi_dirty`): force
        // the next dots to republish so reset matches the slow path.
        self.nmi_dirty = true;
    }

    pub(crate) fn timing(&self) -> &Timing {
        &self.timing
    }

    /// Mutable timing for the save-state load path (ticket #192).
    pub(crate) fn timing_mut(&mut self) -> &mut Timing {
        &mut self.timing
    }

    /// Cumulative system cycle counter (ticket #192: saved as `clock`,
    /// restored into both the bus clock and this counter).
    #[allow(dead_code)]
    pub(crate) fn cycle(&self) -> u64 {
        self.cycle
    }

    /// Restores a saved cycle count (ticket #192 load path).
    pub(crate) fn set_cycle(&mut self, cycle: u64) {
        self.cycle = cycle;
    }

    /// Output width in pixels (`256`).
    #[inline]
    #[allow(dead_code)]
    pub(super) const fn width() -> u32 {
        VISIBLE_WIDTH as u32
    }

    /// Output height in pixels (`240`).
    #[inline]
    #[allow(dead_code)]
    pub(super) const fn height() -> u32 {
        VISIBLE_HEIGHT as u32
    }

    /// Raw byte view (`W*H*4` bytes, row-major RGBA) for host texture upload.
    #[inline]
    pub(crate) fn frame_bytes(&self) -> &[u8] {
        bytemuck::cast_slice(&*self.framebuffer)
    }

    /// Typed pixel view (`W*H` entries of `[R,G,B,A]`).
    #[inline]
    pub fn frame_pixels(&self) -> &[[u8; 4]] {
        bytemuck::cast_slice(&*self.framebuffer)
    }

    /// Flat palette-index buffer for the current frame: one 6-bit palette
    /// entry per visible beam position, indexed by `y * 256 + x`. Valid at the
    /// VBL boundary even when [`Self::defer_palette_flush`] skipped the RGBA
    /// flush; the GPU front end resolves these through
    /// [`Self::final_color_lut`] and [`Self::frame_segments`].
    pub fn palette_indices(&self) -> &[u8] {
        &self.palette_index_buffer[..]
    }

    /// The frame's color segments: mid-frame splits plus the PPUMASK latched
    /// at the VBL set dot. Use this (not [`Self::mask_bits`]) when the host
    /// flush was deferred.
    pub fn frame_segments(&self) -> FrameSegments<'_> {
        FrameSegments::new(&self.color_splits, self.final_segment_mask)
    }

    /// 64-entry final-color table for one PPUMASK configuration: exactly
    /// the per-segment LUT the batch flush uses (grayscale, palette lookup and
    /// emphasis folded together), for GPU palette conversion.
    pub fn final_color_lut(&self, mask_bits: u8) -> [Pixel; 64] {
        let lut = batch_convert::build_final_color_lut(
            &self.color_theme,
            PpuMask::from_bytes([mask_bits]),
        );
        std::array::from_fn(|index| Pixel(lut.words[index].0))
    }

    /// Read a single output pixel (for tests). Caller must guarantee bounds.
    #[allow(dead_code)]
    pub(crate) fn get_pixel(&self, x: u16, y: u16) -> [u8; 4] {
        let idx = (y * VISIBLE_WIDTH + x) as usize;
        bytemuck::cast(self.framebuffer[idx])
    }

    fn schedule_background_activation_if_visible(&mut self) {
        if self.rendering_enabled()
            && let Some(screen_x) = self.timing.next_visible_x()
        {
            let screen_x = screen_x.saturating_add(16);
            self.pending_background_activation =
                Some(BackgroundActivation::snapshot(self, screen_x));
        }
    }

    fn apply_pending_background_activation(&mut self, screen_x: u8) {
        if let Some(pending) = self.pending_background_activation
            && screen_x >= pending.screen_x
        {
            self.background_anchor = Some(pending);
            self.pending_background_activation = None;
        }
    }

    /// Increment fine Y in vram_addr. Called at dot 256 of each visible scanline
    /// when rendering is enabled. Wraps fine Y → coarse Y → nametable Y toggle.
    fn increment_vram_y(&mut self) {
        let fine_y = (self.registers.vram_addr >> 12) & 0x07;
        if fine_y < 7 {
            self.registers.vram_addr += 0x1000; // increment fine Y
        } else {
            self.registers.vram_addr &= !0x7000; // clear fine Y
            let mut coarse_y = (self.registers.vram_addr >> 5) & 0x1F;
            if coarse_y == 29 {
                coarse_y = 0;
                self.registers.vram_addr ^= 0x0800; // toggle nametable Y
            } else if coarse_y == 31 {
                coarse_y = 0; // wrap without toggling nametable
            } else {
                coarse_y += 1;
            }
            self.registers.vram_addr = (self.registers.vram_addr & !0x03E0) | (coarse_y << 5);
        }
    }

    /// Copy horizontal scroll bits (coarse X + nametable X) from temp to vram.
    /// Called at dot 257 of each visible/pre-render scanline when rendering is enabled.
    fn reload_horizontal_from_temp(&mut self) {
        // Horizontal bits: coarse X (bits 0-4) and nametable X (bit 10)
        self.registers.vram_addr =
            (self.registers.vram_addr & !0x041F) | (self.registers.temp_vram_addr & 0x041F);
    }

    /// Copy vertical scroll bits (coarse Y + nametable Y + fine Y) from temp to vram.
    /// Called at dots 280-304 of the pre-render scanline when rendering is enabled.
    fn reload_vertical_from_temp(&mut self) {
        // Vertical bits: coarse Y (bits 5-9), nametable Y (bit 11), fine Y (bits 12-14)
        self.registers.vram_addr =
            (self.registers.vram_addr & !0x7BE0) | (self.registers.temp_vram_addr & 0x7BE0);
    }

    pub(crate) fn rendering_enabled(&self) -> bool {
        self.registers.mask.background_enabled() || self.registers.mask.sprite_enabled()
    }

    /// Render-state snapshot for the mapper PPU-read seam (ticket #75):
    /// rendering from the PPUMASK enable bits, sprite size from PPUCTRL
    /// `$2000`, and the fetch phase as `dot % 8`. The mapper must not read
    /// these registers itself — the PPU owns the render gate. The fetch kind
    /// defaults to [`PpuFetchKind::Cpu`]: render-path call sites re-tag it
    /// (background in `fetch_tile_data`, sprite in `ensure_rows`).
    fn ppu_render_state(&self) -> PpuRenderState {
        self.render_state_from(self.registers.mask.bits())
    }

    /// Render state built from an already-read mask byte: the pixel path
    /// reads `PPUMASK` once per dot and must not re-enter the accessors that
    /// read exists to avoid.
    #[inline]
    fn render_state_from(&self, mask_bits: u8) -> PpuRenderState {
        PpuRenderState {
            rendering_enabled: mask_bits & PpuMask::RENDERING_ENABLED != 0,
            sprite_8x16: self.registers.ctrl.sprite_size_16(),
            // `fetch_phase` (`dot % 8`) is informational only (see the
            // struct docs): no mapper or core path reads it, so constant
            // 0 saves a modulo per build (~69k/frame) with no observable
            // change. The fetch kind below is always re-tagged by the
            // render-path caller before any mapper sees it.
            fetch_phase: 0,
            fetch: PpuFetchKind::Cpu,
        }
    }

    pub fn in_vblank(&self) -> bool {
        self.registers.status.v_blank()
    }

    /// Consume the vblank-entry timing event.
    ///
    /// Returns `true` once per entry into vblank (scanline 241, dot 1)
    /// and resets the internal flag, so `$2002` reads by the emulated
    /// program cannot interfere with frame stepping.
    pub(crate) fn take_vblank_entered(&mut self) -> bool {
        std::mem::take(&mut self.vblank_entered)
    }

    /// Peek whether vblank was entered (frame-loop fast path: avoids the
    /// take's store on the ~30k cycles per frame that are not the entry).
    #[inline]
    pub(crate) fn vblank_entered(&self) -> bool {
        self.vblank_entered
    }

    #[allow(dead_code)]
    pub(crate) fn oam_data(&self) -> &[u8; 256] {
        self.oam.as_bytes()
    }

    pub(crate) fn write_oam_data(&mut self, value: u8) {
        fn normalize_oam_byte(addr: u8, value: u8) -> u8 {
            if addr & 0x03 == 0x02 {
                value & 0xE3
            } else {
                value
            }
        }

        if self.oam_data_writes_ignored() {
            // Hardware: with background or sprite rendering enabled, $2004 writes
            // on visible lines 0-239 and the pre-render line (261) do not touch
            // OAM. OAMADDR instead does a glitchy +4 that bumps only its high
            // 6 bits, leaving the low 2 bits unchanged (nesdev PPU registers
            // §OAMDATA). `wrapping_add(4)` lands exactly on that mod-64 carry:
            // the low two bits of addr+4 equal the original low two bits. OAM
            // DMA rides this same path via the bus.
            self.oam_addr = self.oam_addr.wrapping_add(4);
            return;
        }

        let addr = self.oam_addr;
        self.oam.set_byte(addr, normalize_oam_byte(addr, value));
        self.oam_addr = addr.wrapping_add(1);
    }

    /// True while `$2004` writes are ignored on hardware: the pre-render
    /// line (261) or visible lines 0-239, provided either background or
    /// sprite rendering is enabled. Outside these windows writes take
    /// normal effect (readable during vblank, for example).
    fn oam_data_writes_ignored(&self) -> bool {
        self.rendering_enabled() && self.timing.in_ppu_active_line()
    }

    /// Clear the sprite status bits for a new frame: the pre-render line's
    /// dot-0 tick drops sprite-0 hit and sprite overflow. Called from
    /// [`Ppu::tick`]; the rest of PPUSTATUS follows one dot later at the
    /// pre-render dot-1 clear in `tick_pre_render`.
    fn clear_sprite_status(&mut self) {
        self.registers.status.set_sprite_zero_hit(false);
        self.registers.status.set_sprite_overflow(false);
        self.sprite.clear_pending();
    }

    /// Fetch half shared by the two active lines (ADR-0019): horizontal
    /// scroll reload (dot 257, including the OAMADDR-to-0 side effect) plus
    /// the filtered A12 notifications that clock MMC3 scanline IRQs. Runs
    /// on visible scanlines and the pre-render line when rendering is
    /// enabled — the `in_ppu_active_line()` half of the old `tick()` body,
    /// moved verbatim.
    #[inline(never)]
    fn tick_fetch_notify(&mut self, cartridge: &mut Cartridge) {
        // MMC3 scanline IRQs are driven by filtered PPU A12 rises.
        //
        // On the real NES the PPU address bus toggles A12 on each tile
        // fetch.  The MMC3 filters the rapid bouncing and effectively
        // clocks its IRQ counter once per scanline at the point where A12
        // rises from a sustained low period:
        //
        //   * When BG uses $0xxx and sprites use $1xxx: the rise occurs at
        //     the first sprite pattern fetch (~dot 260).
        //   * When BG uses $1xxx and sprites use $0xxx: the rise occurs at
        //     the first BG pattern fetch (~dot 4), with a second rise at
        //     the BG-prefetch after sprite fetches (~dot 324).
        //
        // We model this by emitting only pattern-table addresses (skipping
        // the nametable/attribute-table fetches that cause the filtered
        // bouncing).  BG pattern addresses are emitted on odd dots and
        // sprite pattern addresses on even dots, matching the real PPU's
        // memory-access phasing.
        //
        // Manual $2006/$2007 writes still reach the mapper directly.
        let dot = self.timing.dot;
        // Pattern-table notifications only happen on odd dots (the match
        // arms below all require odd dots), so gate on the dot phase first:
        // even dots skip the phase match entirely. Both call sites already
        // gate on the `vram_notify` hook, so no cartridge capability is
        // re-read here.
        if (dot & 1) == 1 {
            match dot {
                3..=256 | 323..=336 => {
                    // Notifications are shifted +2 dots (base 3/323 instead of 1/321)
                    // so that the first BG pattern appears at dot 7 rather than dot 5.
                    // Together with the sprite base (first pattern at dot 263), this
                    // gives the real hardware's 256-dot gap between mode $10 and $08.
                    let base_dot = if dot <= 256 { 3 } else { 323 };
                    // `/ 2 % 4` on an odd dot with a constant base: the
                    // shift-and-mask is the same value without the divide.
                    let fetch_type = (((dot - base_dot) >> 1) & 3) as usize;
                    if fetch_type >= 2 {
                        cartridge.notify_vram_address(
                            if self.registers.ctrl.background_pattern_table() {
                                0x1000
                            } else {
                                0x0000
                            },
                        );
                    }
                }
                259..=320 => {
                    // Sprite tile fetch: only pattern-table accesses (fetch types 2-3).
                    // Emitted on odd dots to align the MMC3 counter clock with the
                    // observed ~dot-260 hardware timing.
                    let fetch_type = (((dot - 259) >> 1) & 3) as usize;
                    if fetch_type >= 2 {
                        cartridge.notify_vram_address(
                            if self.registers.ctrl.sprite_size_16()
                                || self.registers.ctrl.sprite_pattern_table()
                            {
                                0x1000
                            } else {
                                0x0000
                            },
                        );
                    }
                }
                _ => {}
            }
        }
    }

    /// Dot-257 horizontal reload, shared by the visible and pre-render lines
    /// (ADR-0019). Kept out of the out-of-line notify body so boards without
    /// A12 filtering never pay a call per dot for it.
    #[inline]
    fn reload_horizontal_at_dot_257(&mut self) {
        // During sprite tile loading (dots 257-320 of visible scanlines and
        // the pre-render line) hardware drives OAMADDR to 0; software
        // polling $2003 mid-frame observes that.
        self.oam_addr = 0;
        self.reload_horizontal_from_temp();
    }

    /// Visible scanlines (0-239, ADR-0019): background anchor at dot 0,
    /// shared fetches, sprite-overflow evaluation, fine-Y increment, and
    /// pixel output. Moved verbatim out of `tick()`.
    #[inline]
    fn tick_visible(&mut self, cartridge: &mut Cartridge) {
        // PPUMASK is read once per dot: the pixel path below runs on 256 of
        // the 341 dots of every visible line, and each accessor re-loads the
        // register byte.
        let mask_bits = self.registers.mask.bits();
        // The beam position is fixed for the whole dot: only `advance`
        // (which runs after this in `tick`) mutates it, so every `&mut`
        // call below would force a reload of the same two half-words.
        // Hoist them into locals once; the mid-line `$2000`/`$2001` writes
        // that must stay live (`ctrl`, `mask`) are still read per use.
        let dot = self.timing.dot;
        let scanline = self.timing.scanline;

        if dot == 0 {
            self.sprite.swap_secondary_oam();
            if scanline == 0 {
                // New frame: discard splits recorded after the previous
                // flush (vblank/pre-render writes). The live mask already
                // carries those color changes into this frame, and any
                // mid-frame split from here on is recorded fresh. The
                // buffered-pixel cursor likewise restarts, so unscanned
                // beam positions of the new frame report black until the
                // beam writes them.
                self.color_splits.clear();
            }
            // compute background anchor at start of visible scanline
            self.background_anchor = Some(BackgroundActivation::snapshot(self, 0));
            self.pending_background_activation = None;
            self.fill_tile_cache(0, cartridge, mask_bits);
            // Resolve the sprite rows (and X-coverage mask) once at the start
            // of the line, so a line with no covered pixel never rebuilds them
            // at its first pixel. This pins the CHR bank and cartridge read
            // side effects seen at dot 0 for the whole line: `$2000` and
            // pattern-table writes still invalidate the rows, but a mid-line
            // bank switch no longer changes them. Hardware fetches sprite
            // patterns during the previous line's dots 257-320, so dot 0 is
            // earlier, not later, than the hardware fetch point.
            if mask_bits & PpuMask::SPRITE_ENABLED != 0 {
                let render = self.render_state_from(mask_bits);
                self.sprite
                    .ensure_rows(self.registers.ctrl, cartridge, scanline as u8, render);
            }
        }

        if mask_bits & PpuMask::RENDERING_ENABLED != 0 {
            if dot == 257 {
                self.reload_horizontal_at_dot_257();
            }
            if self.vram_notify_hook {
                self.tick_fetch_notify(cartridge);
            }

            if self.timing.in_sprite_eval_dots() {
                if dot == 65 {
                    self.sprite.begin_sprite_overflow_eval(self.oam_addr);
                }

                if (dot & 1) == 1 && !self.sprite.is_eval_done() {
                    self.sprite
                        .step_sprite_overflow_eval(scanline, self.registers.ctrl, &self.oam);
                }
                if dot == 256 {
                    // --- vram_addr management (rendering-enabled only) ---
                    // These model the real NES PPU's internal v-register updates:
                    // Fine Y increment at dot 256 of each visible scanline
                    self.increment_vram_y();
                }
            }
        }

        // Visible pixels are output on dots 1-256; dot 0 is the idle fetch
        // slot. Batch color (ticket #62): the live per-dot path resolves
        // geometry (TileCache background fetch, sprite evaluation, sprite-0
        // hit) into a palette index only and stores it in the flat buffer
        // at the beam position — no RGB work here. Color (grayscale and
        // emphasis) is applied once, at the flush in
        // `tick_vertical_blank_dot_1` below.
        // Mid-frame `$2001` color changes are recorded as split points
        // in `write_ppureg` and applied per segment by the flush below;
        // enable bits, by contrast, take effect here immediately.
        if dot.wrapping_sub(1) < 256 {
            self.render_and_store_pixel(
                cartridge,
                mask_bits,
                self.registers.ctrl,
                (dot - 1) as u8,
                scanline,
                dot,
            );
        }
    }

    /// One visible-line pixel: resolve the palette index and store it at the
    /// beam position. Shared by the per-dot path and the 3-dot fast path so
    /// the two cannot drift apart.
    #[inline(always)]
    fn render_and_store_pixel(
        &mut self,
        cartridge: &mut Cartridge,
        mask_bits: u8,
        ctrl: PpuCtrl,
        x: u8,
        scanline: u16,
        dot: u16,
    ) {
        let pixel_idx = self.render_pixel(cartridge, mask_bits, x, scanline as u8, ctrl);
        let index = scanline * VISIBLE_WIDTH + (dot - 1);
        unsafe {
            *self.palette_index_buffer.get_unchecked_mut(index as usize) = pixel_idx;
        }
    }

    /// Pre-render scanline (261, ADR-0019): sprite-status clear at dot 0,
    /// shared fetches, vertical scroll reload at dot 304, and the vblank
    /// flag clear at dot 1. Moved verbatim out of `tick()`.
    #[inline]
    fn tick_pre_render(&mut self, cartridge: &mut Cartridge) {
        match self.timing.dot {
            0 => {
                self.sprite.swap_secondary_oam();
                // The sprite status bits are cleared one PPU dot before the
                // rest of PPUSTATUS (vblank and the `$2006` toggle, cleared at
                // dot 1 below). Blargg's ppu_sprite_hit 09-timing
                // pins the sprite-0 hit clear boundary to the read at 6819
                // clocks into the frame with sub-test 9 leaving 6818 still set,
                // which is this dot-0 tick under the read-a-dot-late numbering
                // described on the dot-1 clear below.
                self.clear_sprite_status();
            }
            1 => {
                // Dot 1 drops the rest of PPUSTATUS (vblank and the `$2006`
                // toggle). An edge written during the tick that processes dot `d`
                // is observable to `$2002` reads whose timing already shows `d + 1`,
                // so this keeps the flag readable through the read at dot 1 and
                // clears it for the read at dot 2. Blargg's vbl_nmi_timing
                // 4.vbl_clear_timing pins that boundary: clearing on the dot-0 tick
                // is a "Cleared 1 PPU clock too early" failure.
                self.registers.status = PpuStatus::EMPTY;
                self.refresh_nmi_level();
                self.sprite.clear_pending();
            }
            304 => {
                // Vertical bits reload from temp at dots 280-304 of pre-render scanline
                if self.rendering_enabled() {
                    self.reload_vertical_from_temp();
                }
            }
            338 => {
                self.ren_latched_at_338 = self.rendering_enabled();
            }
            _ => {}
        }

        if self.rendering_enabled() {
            if self.timing.dot == 257 {
                self.reload_horizontal_at_dot_257();
            }
            if self.vram_notify_hook {
                self.tick_fetch_notify(cartridge);
            }
        }
    }

    /// VBL set dot of the vblank-entry line (241, ADR-0019): flush the
    /// buffered frame, then raise the vblank flag unless suppressed.
    #[inline(never)]
    fn tick_vertical_blank_dot_1(&mut self) {
        // Flush the whole frame's buffered palette indices into the
        // owned framebuffer (raster order), exactly once per frame,
        // at the VBL set dot. The GPU front end resolves the indices in
        // its shader instead, keeping the buffer and splits readable.
        if !self.palette_flush_deferred {
            self.flush_palette_index_buffer();
        }
        self.final_segment_mask = self.registers.mask.bits();
        self.vblank_entered = true;
        if !self.suppress_vblank_pending {
            self.registers.status.set_v_blank(true);
        } else {
            self.suppress_vblank_pending = false;
        }
        self.refresh_nmi_level();
    }

    // Marker costs one call per dot; pay it only when profiling.
    #[cfg_attr(
        any(
            feature = "hotpath",
            feature = "hotpath-cpu",
            feature = "hotpath-callgrind"
        ),
        hotpath::measure(impl_type = "Ppu")
    )]
    /// Folded advance of three quiet dots (no fetch, pixel, eval, or flag
    /// work): cycle/dot clocking, the sticky overflow latch, and the
    /// hblank dot-257 reloads. The caller (`NesMachine` quiet path)
    /// guarantees all three dots avoid dot-0, scanline wrap, vblank
    /// events, and mapper dot-hooks, and replays the /NMI samples and bus
    /// advances itself — end state matches three `tick()` calls dot for dot.
    #[inline]
    pub(crate) fn tick_quiet_3(&mut self, hblank_257: bool) {
        self.cycle += 3;
        // The overflow latch only moves one way here (sprite eval never
        // runs on quiet dots, so nothing re-arms it): one update covers
        // all three dots with the same end state.
        self.sprite.update_ctrl_status(&mut self.registers.status);
        if hblank_257 {
            // Dot-257 effects of the hblank fetch path (quiet boards have
            // no A12 notify by construction): OAMADDR drive plus the
            // horizontal scroll reload. Other hblank dots touch nothing
            // CPU-observable.
            self.oam_addr = 0;
            self.reload_horizontal_from_temp();
        }
        // No wrap by construction (first dot <= 337): plain increment.
        self.timing.dot += 3;
        debug_assert!(self.timing.dot <= 340);
    }

    /// Three dots in one call: the CPU cycle's worth of PPU dots on the
    /// slow path. Same per-dot body as [`Self::tick_dot`], but the call
    /// prologue/epilogue is paid once instead of three times, and the
    /// /NMI level after each dot is sampled in place. Value-exact with
    /// three `tick_dot` calls plus three `nmi_line` reads.
    pub(crate) fn tick_3(&mut self, cartridge: &mut Cartridge) -> u8 {
        if let Some(levels) = self.tick_3_visible_pixels(cartridge) {
            return levels;
        }
        self.tick_3_slow(cartridge)
    }

    /// Per-dot fallback of [`Self::tick_3`], outlined so the fast path keeps
    /// a small frame: inlining the whole per-dot body into `tick_3` forced
    /// every call (including the common pixel group) through its
    /// callee-saved prologue.
    #[inline(never)]
    #[cold]
    fn tick_3_slow(&mut self, cartridge: &mut Cartridge) -> u8 {
        // Bitmask instead of `[bool; 3]`: the levels stay in one register
        // instead of a stack slot written and reloaded around the loop.
        let mut levels = 0u8;
        for bit in 0..3 {
            self.tick_dot(cartridge);
            levels |= u8::from(self.nmi_line()) << bit;
        }
        levels
    }

    /// Three pixel-output dots of a visible scanline in one batch.
    ///
    /// A CPU cycle's three PPU dots run before the CPU that could write a
    /// register, so `PPUMASK`, `PPUCTRL`, the scanline and the mapper hooks
    /// cannot change inside the group: each is read once here instead of
    /// per dot. The batch stays clear of the dots with their own side
    /// effects (0/1, the sprite-eval begin at 65, `increment_vram_y` at 256,
    /// the hblank reload at 257), so the per-dot body reduces to the eval
    /// step on odd dots plus one rendered pixel.
    ///
    /// The /NMI line only moves at the vblank set/clear, which lie outside
    /// dots 2-253 of a visible scanline, so all three levels are equal.
    /// Returns `None` when the group is not a plain pixel group; the caller
    /// then runs the exact per-dot path.
    #[inline]
    fn tick_3_visible_pixels(&mut self, cartridge: &mut Cartridge) -> Option<u8> {
        let dot = self.timing.dot;
        let scanline = self.timing.scanline;
        // Ordered so the common case is two predictable tests: visible
        // scanline first, then one table lookup covering the pixel-output
        // dot window `2..=253` and the excluded groups 63-65 (sprite-eval
        // begin). The mask makes the index provably in range, so the
        // lookup needs no bounds check.
        if scanline >= 240 || !FAST_PIXEL_DOT[(dot & 511) as usize] {
            return None;
        }
        let mask_bits = self.registers.mask.bits();
        if mask_bits & PpuMask::RENDERING_ENABLED == 0 {
            // Rendering off: every pixel is the disabled color, and no CPU
            // write can land inside the group, so `vram_addr` cannot change
            // between these three dots. Emit them in one go instead of
            // three full per-dot dispatches. Boards with PPU dot hooks
            // still need every dot observable.
            if self.ppu_hooks {
                return None;
            }
            let color = self.palette.disabled_color_index(self.registers.vram_addr);
            let index = (scanline * VISIBLE_WIDTH + (dot - 1)) as usize;
            // SAFETY: the group is dots 2..=253 of a visible scanline, so
            // index..index+3 lies inside the 256x240 buffer.
            unsafe {
                let dst = self.palette_index_buffer.as_mut_ptr().add(index);
                *dst = color;
                *dst.add(1) = color;
                *dst.add(2) = color;
            }
            self.timing.dot = dot + 3;
            self.cycle += 3;
            self.sprite.update_ctrl_status(&mut self.registers.status);
            return Some(0);
        }
        if self.ppu_hooks {
            return None;
        }

        let ctrl = self.registers.ctrl;
        // Dots below 65 never reach the eval window, and the group cannot
        // cross 256, so the region is decided once. `is_eval_done` is
        // monotonic; a later no-op step after it flips is value-identical.
        // The eval steps run before the pixels below: eval only mutates the
        // next-line buffers and the $2004 copy latch, which no pixel work
        // reads, and no CPU access can land inside the group, so the
        // intermediate states are unobservable and the end state is
        // identical to the interleaved order.
        if dot >= 65 && !self.sprite.is_eval_done() {
            self.sprite
                .step_sprite_overflow_eval(scanline, ctrl, &self.oam);
            // A 3-dot group holds two odd dots when it starts on an odd
            // one, one otherwise: pay the parity branch once instead of
            // one per pixel.
            if dot & 1 == 1 {
                self.sprite
                    .step_sprite_overflow_eval(scanline, ctrl, &self.oam);
            }
        }
        // Batched background output: when background is enabled and no
        // sprite column can reach these three pixels, the whole per-pixel
        // sprite/zero-hit/left-clip machinery is provably skipped by
        // `render_pixel`, so emit the three background colors directly
        // (same tile-cache consume, same `bg_lut` lookup) with one buffer
        // index instead of three. The leftmost eight pixels keep the exact
        // path for the left-clip flags.
        let x0 = (dot - 1) as u8;
        // The leftmost eight pixels need the exact path only for the
        // left-clip flags: with both left columns enabled (the usual
        // PPUMASK $1E) the batched background body is value-identical
        // there too, and a sprite column would have disqualified the
        // group anyway (the zero-hit test needs a covered column).
        let left_clip_equal = x0 >= 8
            || (mask_bits & PpuMask::BACKGROUND_LEFT_ENABLED != 0
                && mask_bits & PpuMask::SPRITE_LEFT_ENABLED != 0);
        let batch = mask_bits & PpuMask::BACKGROUND_ENABLED != 0
            && left_clip_equal
            && (mask_bits & PpuMask::SPRITE_ENABLED == 0
                || !self.sprite.columns_3_may_hit(x0, scanline as u8));
        // `batch` is invariant across the group, so hoist it out of the loop:
        // the background-only body runs without a per-dot branch. The row and
        // column live in locals across the three dots and are written back
        // once (or on a refill), so each pixel costs register ops instead of
        // three loads plus three stores of the same fields.
        if batch {
            let mut dst = unsafe {
                self.palette_index_buffer
                    .as_mut_ptr()
                    .add((scanline * VISIBLE_WIDTH + (dot - 1)) as usize)
            };
            let mut col = self.tile_cache.col;
            if col >= 8 {
                self.fill_tile_cache((dot - 1) as u8, cartridge, mask_bits);
                col = self.tile_cache.col;
            }
            // Columns still live in `row`, shifted down to the next column
            // to consume: one register each, no per-pixel index.
            let mut row = self.tile_cache.row >> (col * 8);
            if col + 3 <= 8 {
                // Straight-line arm: the whole group stays inside one tile,
                // so the usual five-of-eight columns pay no refill test at
                // all. The row byte already carries the palette base, so the
                // lookup is the bare `bg_lut` slot.
                for _ in 0..3 {
                    let color = self.palette.get_background_color_index_base(0, row as u8);
                    row >>= 8;
                    // SAFETY: `dst` walks the same three slots as the
                    // per-pixel store, all inside the 256x240 buffer.
                    unsafe {
                        *dst = color;
                        dst = dst.add(1);
                    }
                }
                col += 3;
            } else {
                // Boundary-crossing arm: at most one refill, then continue.
                let mut remaining = 8 - col;
                for offset in 0..3u16 {
                    if remaining == 0 {
                        self.fill_tile_cache((dot + offset - 1) as u8, cartridge, mask_bits);
                        row = self.tile_cache.row >> (self.tile_cache.col * 8);
                        remaining = 8 - self.tile_cache.col;
                    }
                    let color = self.palette.get_background_color_index_base(0, row as u8);
                    row >>= 8;
                    remaining -= 1;
                    // SAFETY: as above.
                    unsafe {
                        *dst = color;
                        dst = dst.add(1);
                    }
                }
                col = 8 - remaining;
            }
            self.tile_cache.col = col;
        } else {
            self.render_3_exact(cartridge, mask_bits, ctrl, dot, scanline);
        }
        self.timing.dot = dot + 3;
        self.cycle += 3;
        // Applied once: only the eval step above can raise it, and no $2002
        // read can run before the group returns.
        self.sprite.update_ctrl_status(&mut self.registers.status);
        // /NMI cannot be asserted on visible scanlines: the vblank flag only
        // sets on scanline 241 dot 1 and clears on pre-render dot 1, so the
        // level is low for every dot this path accepts.
        debug_assert!(!self.nmi_line());
        Some(0)
    }

    /// Exact per-pixel fallback of the 3-dot group (sprite-covered columns,
    /// the leftmost eight pixels). Outlined out of the fast path so its
    /// inlined pixel machinery does not inflate the fast path's frame.
    #[inline(never)]
    #[cold]
    fn render_3_exact(
        &mut self,
        cartridge: &mut Cartridge,
        mask_bits: u8,
        ctrl: PpuCtrl,
        dot: u16,
        scanline: u16,
    ) {
        for offset in 0..3u16 {
            let d = dot + offset;
            self.render_and_store_pixel(cartridge, mask_bits, ctrl, (d - 1) as u8, scanline, d);
        }
    }

    /// One PPU dot. The frame loop batches three through [`Self::tick_3`];
    /// tests and step-stepped capture call it directly.
    #[inline]
    pub(crate) fn tick_dot(&mut self, cartridge: &mut Cartridge) {
        self.cycle += 1;
        crate::hotpath_cpu::hotpath_cpu_alias!(
            Self,
            concat!(module_path!(), "::Ppu::tick"),
            "tick"
        );
        self.sprite.update_ctrl_status(&mut self.registers.status);

        // Fast-path dispatch: visible lines are 240 of 262 scanlines, so
        // one compare skips the band computation + five-arm match below
        // for ~92% of dots. Other bands keep the exact helpers (ADR-0019).
        let scanline = self.timing.scanline;
        if scanline < 240 {
            self.tick_visible(cartridge);
            self.timing
                .advance(RenderingStatus::Visible, self.ren_latched_at_338);
        } else {
            match self.timing.status() {
                RenderingStatus::Visible => {
                    self.tick_visible(cartridge);
                    self.timing
                        .advance(RenderingStatus::Visible, self.ren_latched_at_338);
                }
                // Scanline 240: idle; the shared dot-0 swap and status pump
                // in `tick()` still run, but this line has no fetch, pixel,
                // or flag work.
                RenderingStatus::PostRender => {
                    self.timing
                        .advance(RenderingStatus::PostRender, self.ren_latched_at_338);
                }
                RenderingStatus::EnterVerticalBlank => {
                    if self.timing.dot == 1 {
                        self.tick_vertical_blank_dot_1();
                    }
                    self.timing
                        .advance(RenderingStatus::EnterVerticalBlank, self.ren_latched_at_338);
                }
                RenderingStatus::PreRender => {
                    self.tick_pre_render(cartridge);
                    self.timing
                        .advance(RenderingStatus::PreRender, self.ren_latched_at_338);
                }
                // Scanlines 242–260: fully idle; the frame flush already ran
                // on the entry line.
                RenderingStatus::RemainVerticalBlank => {
                    self.timing.advance(
                        RenderingStatus::RemainVerticalBlank,
                        self.ren_latched_at_338,
                    );
                }
            }
        }

        if self.ppu_tick_hook {
            cartridge.on_ppu_tick(self.timing.scanline);
        }
    }

    /// Beam index of the next visible pixel to be buffered, for recording
    /// a `$2001` color split. `self.timing` points at the next dot to be
    /// processed (a CPU write lands between ticks, after the previous
    /// dot has advanced), so the next visible pixel is:
    ///
    /// - dot 0 of a visible scanline: `scanline * 256` (its first pixel)
    /// - dots 1..=256 of a visible scanline: `scanline * 256 + (dot - 1)`
    /// - dots 257..=339 of a visible scanline: the first pixel of the
    ///   next scanline, clamped to the end of the frame on scanline 239
    /// - non-visible scanlines (240-261): the end of the frame, so a write
    ///   there affects no buffered pixel of the flushing frame
    ///
    /// For dots 1..=256 this is `scanline*256 + (dot-1)`, exactly the
    /// ticket #63 split formula `scanline*256 + dot` applied to the
    /// *accounted* dot (dot 0 is the idle fetch slot; the buffered index
    /// of the current dot is `dot - 1`). Non-visible scanlines clamp to
    /// the end of the frame: a `$2001` write there cannot colour any
    /// pixel of the frame being flushed, and the next frame starts with
    /// a fresh split list (cleared at scanline 0 dot 0).
    fn next_beam_index(&self) -> u16 {
        const FRAME_PIXELS: u16 = VISIBLE_WIDTH * VISIBLE_HEIGHT;
        if self.timing.scanline >= 240 {
            return FRAME_PIXELS;
        }
        match self.timing.dot {
            0 => self.timing.scanline * VISIBLE_WIDTH,
            1..=256 => self.timing.scanline * VISIBLE_WIDTH + (self.timing.dot - 1),
            _ => ((self.timing.scanline + 1) * VISIBLE_WIDTH).min(FRAME_PIXELS),
        }
    }

    /// Flush the frame's buffered palette indices through the Render seam
    /// in raster (linear buffer) order, segment-wise by recorded color
    /// splits (ticket #63). Runs once per frame at the VBL set dot, before
    /// `finish()`. The linear scan preserves the raster order the retired
    /// two-dot output pipeline used to provide.
    ///
    /// Each [`ColorSplit`] closes a segment: indices below its `index`
    /// use its `prior` configuration, and the segment starting at `index`
    /// uses the next split's `prior` — or the live mask at flush time for
    /// the final segment. Applying only the final mask to the whole frame
    /// would miss-color every pixel before a mid-frame write. Splits are
    /// consumed here and cleared, so they never leak into the next frame.
    ///
    /// Positions scanned this frame (up to the current beam position)
    /// hold this frame's indices; positions from the current beam
    /// position onward (and, after a mid-frame reset, pre-reset indices
    /// retained in the buffer) flush as the buffer's default or stale
    /// values respectively.
    ///
    fn flush_palette_index_buffer(&mut self) {
        // `flush_palette_index_buffer` runs at the VBL set dot, after the
        // frame is complete, so every buffer slot holds a scanned index
        // (a mid-frame soft reset leaves pre-reset slots as stale indices).
        let segments = FrameSegments::new(&self.color_splits, self.registers.mask.bits());
        for segment in segments.segments() {
            // Every flush segment goes through the per-segment 64-entry
            // LUT + batched gather (scalar or SSSE3, identical output).
            // Ticket #67 removed the small-segment bypass: one path, no
            // extra branch, and `perf` shows the flush is not the Hot Path.
            let lut = batch_convert::build_final_color_lut(
                &self.color_theme,
                PpuMask::from_bytes([segment.mask()]),
            );
            batch_convert::convert(
                &self.palette_index_buffer[segment.start()..segment.end()],
                &lut,
                &mut self.framebuffer[segment.start()..segment.end()],
            );
        }
        self.color_splits.clear();
    }

    /// Resolve one buffered palette index to its final pixel under a
    /// given stored color config. Hardware grayscale ANDs the 6-bit entry
    /// with $30 before the color lookup ($3F black renders as $30 white);
    /// emphasis tints are analog effects on the looked-up RGB. The flush
    /// passes each segment's stored [`PpuMask`] and the live
    /// brightness path ([`Self::pixel_brightness`]) passes the current
    /// mask, so the two share one resolution point and stay
    /// segment-compatible (ticket #67: no projection -> mask round
    /// trip).
    fn resolve_pixel(&self, palette_index: u8, config: PpuMask) -> Pixel {
        config.apply_effects(
            self.color_theme
                .color(config.grayscale_index(palette_index)),
        )
    }

    /// R+G+B luminance of the pixel at (`x`, `y`) for Zapper light
    /// sense, served live from the palette-index buffer: the buffered
    /// index is resolved on demand through the palette plus the current
    /// grayscale/emphasis logic, so light is detectable mid-frame,
    /// before the flush materializes the framebuffer. Beam positions
    /// not yet written this frame report black, matching the
    /// framebuffer's behaviour until the flush. Out-of-bounds
    /// coordinates also report black.
    pub(super) fn pixel_brightness(&self, x: u16, y: u16) -> u32 {
        if x >= VISIBLE_WIDTH || y >= VISIBLE_HEIGHT {
            return 0;
        }
        let index = y * VISIBLE_WIDTH + x;
        if index >= self.next_beam_index() {
            return 0;
        }
        let pixel = self.resolve_pixel(
            self.palette_index_buffer[index as usize],
            self.registers.mask,
        );
        let (r, g, b) = pixel.to_rgb();
        u32::from(r) + u32::from(g) + u32::from(b)
    }

    /// Atomically sampled NMI line for this dot.
    ///
    /// `v_blank && nmi_enable`. A `$2002` read (clears vblank) or a
    /// `$2000` write that disables NMI drops the level on the next dot;
    /// same-dot suppression falls out of the CPU sampler's phase (a 1-dot
    /// assertion at the set dot is never sampled — see `NmiDetector`).
    ///
    /// Reads the cached level: the two bits change only at the vblank set
    /// and clear, on `$2000` writes, and on restore, each of which calls
    /// [`Self::refresh_nmi_level`].
    #[inline]
    pub(crate) fn nmi_line(&self) -> bool {
        self.nmi_level
    }

    #[inline]
    fn refresh_nmi_level(&mut self) {
        self.nmi_level = self.registers.status.v_blank() & self.registers.ctrl.nmi_enable();
        self.nmi_dirty = true;
    }

    /// Take the publish-pending flag (see `nmi_dirty`): true when the line
    /// may have moved since the last detector update.
    #[inline]
    pub(crate) fn take_nmi_dirty(&mut self) -> bool {
        std::mem::replace(&mut self.nmi_dirty, false)
    }

    pub(crate) fn read_ppureg(&mut self, address: u16, cartridge: &mut Cartridge) -> u8 {
        let reg = normalize_ppu_addr(address);
        match reg {
            0x2002 => {
                let status = self.read_status();
                let status_bits = status.into_bytes()[0];
                let result = (status_bits & 0xE0) | (self.current_bus_latch() & 0x1F);
                self.refresh_bus_latch_bits(0xE0, status_bits);
                result
            }
            0x2004 => {
                let result = self.read_oam_data();
                self.refresh_bus_latch(result);
                result
            }
            0x2007 => self.read_vram_and_inc(cartridge),
            _ => self.current_bus_latch(),
        }
    }

    /// Side-effect-free peek of the PPU address space.
    ///
    /// Only `$2000-$3FFF` is valid: PPU registers are mirrored every 8 bytes
    /// (`addr & 0x2007`), so `$2008-$3FFF` resolve to `$2000-$2007`. Every
    /// other range belongs to another bus device, and
    /// [`crate::nes::NesMcu`] routes those itself in
    /// [`Mcu::peek`](crate::mcu::Mcu::peek), so an out-of-range address here
    /// is a caller bug: it asserts in debug builds and reads `0` in release
    /// rather than wrapping into an unrelated register.
    ///
    /// The result approximates what a hardware read would see, minus the side
    /// effects — exact behaviour lives in [`Self::read_ppureg`]:
    ///
    /// - `$2002` returns the status bits without clearing vblank and without
    ///   latching the open-bus low bits.
    /// - `$2007` reads VRAM at the current `vram_addr` directly: no read
    ///   buffer refill, no `PPUCTRL` address increment, no back-to-back ignore
    ///   window, no palette-grayscale override.
    /// - `$2004` goes through the rendering-aware [`Self::read_oam_data`].
    /// - Write-only registers (`$2000`, `$2001`, `$2003`, `$2005`, `$2006`) are
    ///   not readable on hardware; they read `0` here rather than the CPU bus
    ///   latch [`Self::read_ppureg`] returns.
    pub(crate) fn peek(&self, address: u16, cartridge: &Cartridge) -> u8 {
        if !(0x2000..=0x3fff).contains(&address) {
            debug_assert!(
                false,
                "Ppu::peek address {address:#06x} outside $2000-$3FFF"
            );
            return 0;
        }

        let reg = normalize_ppu_addr(address);
        match reg {
            0x2002 => self.registers.status.into_bytes()[0],
            0x2004 => self.read_oam_data(),
            0x2007 => self.read_vram(self.registers.vram_addr, cartridge),
            _ => 0,
        }
    }

    pub(crate) fn write_ppureg(&mut self, address: u16, value: u8, cartridge: &mut Cartridge) {
        self.refresh_bus_latch(value);
        let reg = normalize_ppu_addr(address);
        match reg {
            // PPUCTRL
            0x2000 => {
                let ctrl = PpuCtrl::from_bytes([value]);
                self.set_control_flags(ctrl);
                // Clearing the NMI enable drops the /NMI line from the
                // next dot's `nmi_line` sample.
                self.schedule_background_activation_if_visible();
            }
            0x2001 => {
                let prior = self.registers.mask;
                let mask = PpuMask::from_bytes([value]);
                self.registers.mask = mask;
                // Only the color bits are deferred: a write that changes
                // grayscale/emphasis becomes a split point carrying the
                // prior color configuration. The split is the next beam
                // position minus the pixels still in the retired
                // two-dot output stage: the old pipeline colored each
                // pixel with the mask at commit time (two ticks after
                // render), so rendered-but-uncommitted pixels take the
                // new color once the write lands. Two pixels are in
                // flight only while the beam is mid-render (next dots
                // 3..=257); at the line start (0..=1) the previous
                // line is fully committed, single pixels are in flight
                // at dots 2 and 258, and hblank/vblank writes have
                // nothing pending (blargg nmi_sync / dpcmletterbox draw
                // their lines with exactly this landing).
                if mask != prior {
                    let next = self.next_beam_index();
                    let pending = if self.timing.scanline >= 240 {
                        0
                    } else {
                        match self.timing.dot {
                            0 | 1 => 0,
                            2 | 258 => 1,
                            3..=257 => 2,
                            _ => 0,
                        }
                    };
                    let index = next.saturating_sub(pending);
                    self.color_splits.push(ColorSplit::new(index, prior.bits()));
                }
            }
            // OAMADDR
            0x2003 => {
                self.oam_addr = value;
            }
            // OAMDATA
            0x2004 => {
                self.write_oam_data(value);
            }
            // PPUSCROLL
            0x2005 => self.registers.write_scroll(value),
            // PPUADDR
            0x2006 => {
                self.write_vram_addr(value);
                cartridge.notify_vram_address(self.registers.vram_addr);
            }
            // PPUDATA
            0x2007 => {
                let write_addr = self.registers.vram_addr;
                self.write_vram(write_addr, value, cartridge);
                self.registers
                    .ctrl
                    .inc_ppu_addr(&mut self.registers.vram_addr);
                cartridge.notify_vram_address(self.registers.vram_addr);
                // A pattern-table write changes Sprite plane bytes; drop the
                // cached rows so the next pixel refetches.
                if write_addr < 0x2000 {
                    self.sprite.invalidate_rows();
                }
            }
            _ => {}
        }
    }

    pub(crate) fn read_vram(&self, address: u16, cartridge: &Cartridge) -> u8 {
        let addr = normalize_vram_addr(address);
        if addr < 0x3f00 {
            cartridge.read_vram(addr, self.ppu_render_state())
        } else {
            self.palette.read(addr)
        }
    }

    fn write_vram(&mut self, address: u16, value: u8, cartridge: &mut Cartridge) {
        let addr = normalize_vram_addr(address);
        if addr < 0x3f00 {
            cartridge.write_vram(addr, value);
        } else {
            self.palette.write(addr, value);
        }
    }

    fn write_vram_addr(&mut self, value: u8) {
        if self.registers.write_vram_addr(value) {
            self.schedule_background_activation_if_visible();
        }
    }

    #[inline]
    fn get_background_pixel(
        &mut self,
        screen_x: u8,
        cartridge: &Cartridge,
        mask_bits: u8,
    ) -> (u8, u8) {
        // `screen_x < 8` first: only the leftmost 8 pixels can be clipped,
        // so the mask test drops out for the other 248.
        if screen_x < 8 && mask_bits & PpuMask::BACKGROUND_LEFT_ENABLED == 0 {
            return (0, 0);
        }

        // Refill cache when empty or exhausted
        if self.tile_cache.col >= 8 {
            self.fill_tile_cache(screen_x, cartridge, mask_bits);
        }

        self.tile_cache.consume()
    }

    #[inline]
    fn fill_tile_cache(&mut self, screen_x: u8, cartridge: &Cartridge, mask_bits: u8) {
        // A pending activation only changes which anchor later fetches use,
        // so it is applied once per fill instead of once per pixel.
        self.apply_pending_background_activation(screen_x);

        // Borrow the anchor in place instead of copying it out per fill;
        // the snapshot fallback only materializes before the first dot-0
        // anchor of a frame.
        let snapshot;
        let background = match &self.background_anchor {
            Some(bg) => bg,
            None => {
                snapshot = BackgroundActivation::snapshot(self, 0);
                &snapshot
            }
        };

        self.tile_cache = fetch_tile_data(
            background,
            screen_x,
            cartridge,
            self.render_state_from(mask_bits),
        );
    }

    fn read_vram_and_inc(&mut self, cartridge: &mut Cartridge) -> u8 {
        // Two $2007 reads in quick succession (within the PPUDATA ignore
        // window, ~2 CPU cycles — the page-crossing dummy read of
        // `lda abs,X` followed by the real read) make the second read fully
        // ignored on hardware (Mesen2 `NesPpu::Read`): it re-returns the
        // previous read's value with no VRAM access, no address increment,
        // no read-buffer refill and no mapper notification. Ignored reads
        // do not re-arm the window — only a completing read does.
        if let Some((at, value)) = self.ppudata_last_read
            && self.cycle <= at.get() + PPUDATA_IGNORE_WINDOW_DOTS
        {
            return value;
        }

        let vram_addr = self.registers.vram_addr;
        let current = self.read_vram(vram_addr, cartridge);
        self.registers
            .ctrl
            .inc_ppu_addr(&mut self.registers.vram_addr);
        cartridge.notify_vram_address(self.registers.vram_addr);

        // Non-palette addresses use a read buffer (delayed by one read).
        // Palette addresses ($3F00-$3FFF) return immediately, but still
        // update the buffer with the nametable byte "underneath".
        let addr = normalize_vram_addr(vram_addr);
        let result = if addr >= 0x3F00 {
            // Palette: fill buffer with the nametable data underneath
            // (mirrored from $2F00-$2FFF). The returned value carries the
            // grayscale mask ($30) when grayscale is enabled, exactly like
            // the rendering path (Mesen2 `_paletteRamMask`).
            self.registers.ppudata_buffer = self.read_vram(addr - 0x1000, cartridge);
            let masked = self.registers.mask.grayscale_index(current);
            let result = (masked & 0x3F) | (self.current_bus_latch() & 0xC0);
            self.refresh_bus_latch_bits(0x3F, result);
            result
        } else {
            let buffered = self.registers.ppudata_buffer;
            self.registers.ppudata_buffer = current;
            self.refresh_bus_latch(buffered);
            buffered
        };
        // A $2007 read is serviced inside the machine tick, after the PPU
        // has been clocked, so the power-up cycle 0 can never be stamped.
        let Some(at) = NonZeroU64::new(self.cycle) else {
            unreachable!("PPU cycle is zero at $2007 read");
        };
        self.ppudata_last_read = Some((at, result));
        result
    }

    fn current_bus_latch(&mut self) -> u8 {
        self.registers.current_bus_latch(self.cycle)
    }

    fn refresh_bus_latch(&mut self, value: u8) {
        self.registers.refresh_bus_latch(value, self.cycle);
    }

    fn refresh_bus_latch_bits(&mut self, mask: u8, value: u8) {
        self.registers
            .refresh_bus_latch_bits(mask, value, self.cycle);
    }

    /// Read OAM data at current OAM address.
    ///
    /// With rendering enabled on visible lines (0-239) the PPU is
    /// mid-evaluation/fetch and $2004 exposes internal traffic instead of
    /// primary OAM (nesdev PPU registers §OAMDATA; Micro Machines relies on
    /// this): dots 1-64 return $FF (secondary-OAM clear phase), dots 65-256
    /// return the evaluation copy buffer, dots 257-320 return secondary OAM
    /// at the fetch position `(dot-257)/8*4 + min((dot-257)%8, 3)`. All other
    /// states (rendering disabled, blanking incl. the pre-render line) keep
    /// the primary-OAM-at-OAMADDR behavior. The eval machine is observed
    /// through a read-only projection (`copy_buffer`/`secondary_byte` take
    /// `&self`); this layer never mutates eval internals.
    fn read_oam_data(&self) -> u8 {
        if self.rendering_enabled() && self.timing.in_visible_scanline() {
            let dot = self.timing.dot;
            if (1..=64).contains(&dot) {
                return 0xFF;
            }
            if self.timing.in_sprite_eval_dots() {
                return self.sprite.copy_buffer();
            }
            if (257..=320).contains(&dot) {
                let rel = dot - 257;
                let step = (rel % 8).min(3);
                let index = (rel / 8 * 4 + step) as usize;
                return self.sprite.secondary_byte(index);
            }
        }
        self.oam.get_byte(self.oam_addr)
    }

    /// Set control flags (for testing)
    fn set_control_flags(&mut self, flags: PpuCtrl) {
        self.registers.set_control_flags(flags);
        // The sprite pattern table / sprite size selection lives in ctrl, so
        // the cached Sprite rows no longer match.
        self.sprite.invalidate_rows();
        self.refresh_nmi_level();
    }

    /// Read status register (for testing) - behaves like reading from 0x2002
    /// Returns the current status and clears the v_blank flag
    fn read_status(&mut self) -> PpuStatus {
        let r = self.registers.status;
        // One PPU clock before the VBL flag would set — hardware dot 0 of
        // scanline 241 — a $2002 read there reads 0 and flag never rises
        // this frame (PPU_frame_timing). At read time `timing` already
        // reflects the *next* dot (PPU tick runs before the CPU read in
        // `NesMachine::tick`), so hardware dot 0 appears as dot==1 here.
        // No edge to retract — the line never asserted.
        if self.timing.scanline == 241 && self.timing.dot == 1 {
            self.suppress_vblank_pending = true;
        }

        // Clear v_blank flag on read; that drops the /NMI line from the
        // next dot's `nmi_line` sample.
        self.registers.status.set_v_blank(false);
        self.refresh_nmi_level();
        self.registers.write_toggle = false; // Also reset write toggle on status read
        r
    }

    #[inline(always)]
    /// Beam position is passed in: `dot - 1` for dots 1-256 (the only
    /// caller), so the pixel path does not reload the dot half-word.
    /// `scanline`/`ctrl` are likewise line-stable for the rows/prefetch
    /// below (`ensure_rows` fills once per line, so later per-pixel `ctrl`
    /// loads are ignored anyway); `$2001` enable bits and `$2002` status
    /// stay live via `mask_bits`/`self.registers`.
    fn render_pixel(
        &mut self,
        cartridge: &Cartridge,
        mask_bits: u8,
        x: u8,
        scanline: u8,
        ctrl: PpuCtrl,
    ) -> u8 {
        if mask_bits & PpuMask::RENDERING_ENABLED == 0 {
            return self.palette.disabled_color_index(self.registers.vram_addr);
        }

        let (bg_palette_base, bg_color_idx) = if mask_bits & PpuMask::BACKGROUND_ENABLED != 0 {
            self.get_background_pixel(x, cartridge, mask_bits)
        } else {
            (0, 0)
        };

        // The scanline's sprite list is frozen after the dot-0 swap while
        // rendering is on; `find_sprite_pixel` on an empty list returns
        // `None` via the column pre-check below: empty columns (most of
        // every line — coverage caps at 8 sprites x 8 columns by
        // hardware) skip the render-state build, the row-ensure check,
        // and the candidate loop. A line-emptiness gate would lose on
        // sprite-dense lines; the column test wins on every line.
        let column_may_hit = mask_bits & PpuMask::SPRITE_ENABLED != 0
            // Left-clip flag first: games almost always show the left
            // column, so the `x` compare short-circuits away per pixel.
            && (mask_bits & PpuMask::SPRITE_LEFT_ENABLED != 0 || x >= 8)
            && self.sprite.column_may_hit(x, scanline);
        let sprite_pixel = if column_may_hit {
            let render = self.render_state_from(mask_bits);
            self.sprite
                .find_sprite_pixel(ctrl, cartridge, x, scanline, render)
        } else {
            None
        };

        // All pure reads, so the cheapest discriminators go first: a
        // column with no sprite coverage, a scanline whose cached rows
        // carry no sprite 0, a transparent background pixel, or the
        // rightmost column skips the rest of the conjunction.
        //
        // The row-cache predicate cannot be hoisted to the line start: the
        // rows are filled lazily by the sprite fetch above, so before the
        // first pixel of a line `rows_scanline` is still `None`. It is
        // therefore evaluated here, after that fetch, behind the column
        // gate that the same fetch already computed.
        //
        // The flag is written on the dot that outputs the hit pixel, not
        // queued: a $2002 read on the following dot must already observe it
        // (blargg's ppu_sprite_hit 09-timing pins the boundary to one PPU
        // clock). Queuing it for the next dot's latch made the hit one dot
        // late, which is exactly what sub-test 4 caught.
        // `column_may_hit` already implies sprites are enabled and a
        // nonzero `bg_color_idx` implies background is enabled, so the two
        // mask tests are dropped. `x >= 8` short-circuits the clip flags
        // for all but the leftmost 8 pixels.
        if column_may_hit
            && bg_color_idx != 0
            && x != 255
            && !self.registers.status.sprite_zero_hit()
            && (x >= 8
                || (mask_bits & PpuMask::BACKGROUND_LEFT_ENABLED != 0
                    && mask_bits & PpuMask::SPRITE_LEFT_ENABLED != 0))
            && self.sprite.zero_row_on_scanline(scanline)
            && self.sprite.sprite_zero_pixel_opaque(x, scanline)
        {
            self.registers.status.set_sprite_zero_hit(true);
        }

        match sprite_pixel {
            Some(sprite_pixel) if bg_color_idx == 0 || !sprite_pixel.behind_bg => self
                .palette
                .get_sprite_color_index(sprite_pixel.palette_idx, sprite_pixel.color_idx),
            _ => self
                .palette
                .get_background_color_index_base(bg_palette_base, bg_color_idx),
        }
    }
}

impl Default for Ppu {
    fn default() -> Self {
        Self::new()
    }
}

/// Fetch all four tile bytes for background rendering at a given screen pixel position.
///
/// Returns the populated [`TileCache`]: the tile's palette index, its
/// two pattern bitplanes, and the first sub-tile column to consume.
///
/// The divisions are written as shifts, masks and one range fold: `world_x`
/// stays below 512 so `/ 256` is the top bit and `% 256` the low byte, and
/// `world_y` folds at 240 (a multiple of 8, so the fine-Y low bits survive
/// the fold untouched). All values match the naive arithmetic exactly.
#[inline]
fn fetch_tile_data(
    background: &BackgroundActivation,
    screen_x: u8,
    cartridge: &Cartridge,
    mut render: PpuRenderState,
) -> TileCache {
    // Ticket #78: background fetches carry the Background kind so MMC5 picks
    // the background CHR bank set in 8x16 mode (nametable addresses are
    // unaffected — the bank hook declines `$2000+`).
    render.fetch = PpuFetchKind::Background;

    // Anchor geometry (coarse/fine decomposition, 240-fold, nametable
    // selects) is precomputed in `BackgroundActivation::from_parts`; only
    // the screen_x-dependent world X is computed here.
    let world_x = background.world_x_base + screen_x as u16;

    let nt_select_x = ((u16::from(background.nt_select_x_base) + (world_x >> 8)) & 0x01) as usize;

    let nt_x = ((world_x & 0xFF) >> 3) as u8;

    let nt_addr = background.nt_row_bases[nt_select_x] + u16::from(nt_x);
    let attr_addr = background.attr_row_bases[nt_select_x] + u16::from(nt_x >> 2);
    // Nametable and attribute bytes share one 1 KB bank, so the
    // cartridge serves both under one window lookup.
    let (nt_byte, attr_byte) = cartridge.read_nt_attr_bytes(nt_addr, attr_addr, render);

    let shift = background.attr_shift_base | ((nt_x >> 1) & 0x01) << 1;
    let palette_idx = (attr_byte >> shift) & 0x03;

    let low_addr = background.pattern_base + u16::from(nt_byte) * 16;
    let (bitplane_low, bitplane_high) = cartridge.read_tile_low_high(low_addr, render);

    let palette_base = palette_idx << 2;
    TileCache {
        bitplane_low,
        bitplane_high,
        palette_base,
        col: (world_x & 7) as u8,
        row: expand_row(bitplane_low, bitplane_high, palette_base),
    }
}

#[cfg(test)]
mod tests;
