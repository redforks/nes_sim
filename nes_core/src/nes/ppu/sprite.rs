use super::oam::{Attribute, Oam, Sprite};
use crate::nes::mapper::{Cartridge, PpuFetchKind, PpuRenderState};
use crate::nes::ppu::registers::{PpuCtrl, PpuStatus};
use tinyvec::ArrayVec;

#[derive(Copy, Clone, Default)]
enum SpriteOverflowEvalMode {
    #[default]
    Idle,
    ScanY,
    CopySprite {
        remaining_bytes: u8,
    },
    OverflowSearchDelay,
    OverflowSearch,
    Done,
}

#[derive(Copy, Clone, Default)]
struct SpriteOverflowEval {
    /// Count of sprites scanned so far this line (0..=64); the effective
    /// OAM index is (start_index + oam_index) % 64 — hardware evaluation
    /// starts at OAMADDR and wraps.
    oam_index: u8,
    byte_index: u8,
    start_index: u8,
    mode: SpriteOverflowEvalMode,
    pending_sprite_bytes: [u8; 4],
}

impl SpriteOverflowEval {
    /// OAM index this evaluation step reads: hardware evaluation starts at
    /// OAMADDR and wraps at 64, so the effective index is
    /// (start_index + oam_index) mod 64 while `oam_index` counts 0..=64.
    fn effective_index(&self) -> u8 {
        self.start_index.wrapping_add(self.oam_index) & 0x3f
    }
}

pub(super) struct SpriteManager {
    overflow_pending: bool,
    sprite_overflow_eval: SpriteOverflowEval,
    current_scanline_oam: ArrayVec<[Sprite; 8]>,
    next_scanline_oam: ArrayVec<[Sprite; 8]>,
    /// OAM entry 0 as evaluated onto the current/next scanline. The
    /// sprite-0 hit applies only to a sprite 0 that evaluation actually
    /// picked (≤8 in-range sprites, evaluation starting at OAMADDR).
    current_zero_sprite: Option<Sprite>,
    next_zero_sprite: Option<Sprite>,
    /// Pattern row cache, index-parallel to current_scanline_oam: one entry
    /// per evaluated Sprite for the scanline being rendered. Filled lazily on
    /// the first pixel request of a scanline (one resolve_pixel_addr plus two
    /// cartridge VRAM reads per Sprite), then decoded per pixel.
    rows: ArrayVec<[SpriteRow; 8]>,
    /// Screen Y the rows were resolved for; `u16::MAX` means the cache is
    /// empty or invalidated. Sentinel form (not `Option`): the per-pixel
    /// checks compare this every pixel, and one compare beats a
    /// discriminant+value compare. The save-state mirror keeps `Option`.
    rows_scanline: u16,
    /// Index of the evaluated OAM entry 0 within rows, when it survived
    /// evaluation; the sprite-0 hit reads that cached row. `u8::MAX` = none
    /// (valid indices are `0..8`).
    zero_row_idx: u8,
    /// `rows_scanline` gated on sprite 0 surviving evaluation: the scanline
    /// sprite 0's row is cached for, or `u16::MAX`. Folds the two compares
    /// of the old `zero_row_on_scanline` into one per-pixel compare; set
    /// exactly where `rows_scanline`/`zero_row_idx` are (fill, invalidate,
    /// restore).
    zero_row_scanline: u16,
    /// Per-column winning sprite pixel: `color_idx` in bits 0-1, palette in
    /// bits 2-3, behind-BG in bit 4; zero means no opaque sprite pixel. Built
    /// from the rows in OAM priority order (highest priority wins), so the
    /// per-pixel path is one load instead of a candidate walk over
    /// [`SpriteRow::pixel`]. Rebuilt whenever the rows are (one scanline at
    /// a time).
    column_color: [u8; 256],
    /// Internal OAM bus latch exposed by $2004 reads mid-render (Mesen
    /// `_oamCopybuffer`): $FF during the 1-64 clear phase, the last primary
    /// OAM byte read on odd eval dots during 65-256. Written only by the
    /// eval machine; the register layer observes it through `copy_buffer()`
    /// and never mutates it.
    oam_copybuffer: u8,
}

fn sprite_in_range(y: u8, scanline: u16, sprite_height: u8) -> bool {
    // sprite_y = (scanline + 1) - (y + 1) = scanline - y as an integer in
    // [-256, 261]: in range iff it lands in [0, sprite_height). The wrapping
    // u16 subtraction maps every negative value to >= 65280, above any
    // sprite height (8 or 16), so one unsigned compare replaces the i16 casts.
    scanline.wrapping_sub(u16::from(y)) < u16::from(sprite_height)
}

/// Save-state mirror of [`SpriteOverflowEvalMode`]: the tag plus the
/// `CopySprite` countdown (unused for the other modes).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum SpriteEvalModeTag {
    Idle,
    ScanY,
    CopySprite(u8),
    OverflowSearchDelay,
    OverflowSearch,
    Done,
}

/// Save-state mirror of [`SpriteOverflowEval`] in core types.
#[derive(Debug, Clone, Copy)]
pub(crate) struct SpriteOverflowEvalState {
    pub(crate) oam_index: u8,
    pub(crate) byte_index: u8,
    pub(crate) start_index: u8,
    pub(crate) mode: SpriteEvalModeTag,
    pub(crate) pending_sprite_bytes: [u8; 4],
}

/// Save-state mirror of one decoded [`SpriteRow`].
#[derive(Debug, Clone, Copy)]
pub(crate) struct SpriteRowState {
    pub(crate) x: u8,
    pub(crate) attributes: u8,
    pub(crate) low: u8,
    pub(crate) high: u8,
}

/// Full [`SpriteManager`] execution state for save-states (ticket #184).
#[derive(Debug, Clone)]
pub(crate) struct SpriteManagerState {
    pub(crate) overflow_pending: bool,
    pub(crate) eval: SpriteOverflowEvalState,
    pub(crate) current_scanline_oam: Vec<Sprite>,
    pub(crate) next_scanline_oam: Vec<Sprite>,
    pub(crate) current_zero_sprite: Option<Sprite>,
    pub(crate) next_zero_sprite: Option<Sprite>,
    pub(crate) rows: Vec<SpriteRowState>,
    pub(crate) rows_scanline: Option<u8>,
    pub(crate) zero_row_idx: Option<usize>,
    pub(crate) oam_copybuffer: u8,
}

impl SpriteManager {
    /// Capture the full evaluation/render state.
    pub(crate) fn capture_sprite_state(&self) -> SpriteManagerState {
        let mode = match self.sprite_overflow_eval.mode {
            SpriteOverflowEvalMode::Idle => SpriteEvalModeTag::Idle,
            SpriteOverflowEvalMode::ScanY => SpriteEvalModeTag::ScanY,
            SpriteOverflowEvalMode::CopySprite { remaining_bytes } => {
                SpriteEvalModeTag::CopySprite(remaining_bytes)
            }
            SpriteOverflowEvalMode::OverflowSearchDelay => SpriteEvalModeTag::OverflowSearchDelay,
            SpriteOverflowEvalMode::OverflowSearch => SpriteEvalModeTag::OverflowSearch,
            SpriteOverflowEvalMode::Done => SpriteEvalModeTag::Done,
        };
        SpriteManagerState {
            overflow_pending: self.overflow_pending,
            eval: SpriteOverflowEvalState {
                oam_index: self.sprite_overflow_eval.oam_index,
                byte_index: self.sprite_overflow_eval.byte_index,
                start_index: self.sprite_overflow_eval.start_index,
                mode,
                pending_sprite_bytes: self.sprite_overflow_eval.pending_sprite_bytes,
            },
            current_scanline_oam: self.current_scanline_oam.iter().copied().collect(),
            next_scanline_oam: self.next_scanline_oam.iter().copied().collect(),
            current_zero_sprite: self.current_zero_sprite,
            next_zero_sprite: self.next_zero_sprite,
            rows: self
                .rows
                .iter()
                .map(|r| SpriteRowState {
                    x: r.x,
                    attributes: r.attributes.into_bytes()[0],
                    low: r.low,
                    high: r.high,
                })
                .collect(),
            rows_scanline: (self.rows_scanline != u16::MAX).then_some(self.rows_scanline as u8),
            zero_row_idx: (self.zero_row_idx != u8::MAX).then_some(self.zero_row_idx as usize),
            oam_copybuffer: self.oam_copybuffer,
        }
    }

    /// Restore a state previously produced by [`Self::capture_sprite_state`].
    pub(crate) fn restore_sprite_state(&mut self, s: &SpriteManagerState) {
        self.overflow_pending = s.overflow_pending;
        self.sprite_overflow_eval.oam_index = s.eval.oam_index;
        self.sprite_overflow_eval.byte_index = s.eval.byte_index;
        self.sprite_overflow_eval.start_index = s.eval.start_index;
        self.sprite_overflow_eval.mode = match s.eval.mode {
            SpriteEvalModeTag::Idle => SpriteOverflowEvalMode::Idle,
            SpriteEvalModeTag::ScanY => SpriteOverflowEvalMode::ScanY,
            SpriteEvalModeTag::CopySprite(remaining_bytes) => {
                SpriteOverflowEvalMode::CopySprite { remaining_bytes }
            }
            SpriteEvalModeTag::OverflowSearchDelay => SpriteOverflowEvalMode::OverflowSearchDelay,
            SpriteEvalModeTag::OverflowSearch => SpriteOverflowEvalMode::OverflowSearch,
            SpriteEvalModeTag::Done => SpriteOverflowEvalMode::Done,
        };
        self.sprite_overflow_eval.pending_sprite_bytes = s.eval.pending_sprite_bytes;
        self.current_scanline_oam.clear();
        self.current_scanline_oam
            .extend(s.current_scanline_oam.iter().copied());
        self.next_scanline_oam.clear();
        self.next_scanline_oam
            .extend(s.next_scanline_oam.iter().copied());
        self.current_zero_sprite = s.current_zero_sprite;
        self.next_zero_sprite = s.next_zero_sprite;
        self.rows.clear();
        self.rows.extend(s.rows.iter().map(|r| SpriteRow {
            x: r.x,
            attributes: Attribute::from_bytes([r.attributes]),
            low: r.low,
            high: r.high,
        }));
        // Derived, never serialized: rebuild from the restored rows
        // (the array may hold a stale line's entries — zero it first, since
        // rebuild no longer fills).
        self.column_color.fill(0);
        self.rebuild_column_color();
        self.rows_scanline = s.rows_scanline.map_or(u16::MAX, u16::from);
        self.zero_row_idx = s.zero_row_idx.map_or(u8::MAX, |i| i as u8);
        self.zero_row_scanline = match (s.rows_scanline, s.zero_row_idx) {
            (Some(y), Some(_)) => u16::from(y),
            _ => u16::MAX,
        };
        self.oam_copybuffer = s.oam_copybuffer;
    }
}

impl SpriteManager {
    pub(crate) fn new() -> Self {
        Self {
            overflow_pending: false,
            sprite_overflow_eval: SpriteOverflowEval::default(),
            current_scanline_oam: ArrayVec::new(),
            next_scanline_oam: ArrayVec::new(),
            current_zero_sprite: None,
            next_zero_sprite: None,
            rows: ArrayVec::new(),
            rows_scanline: u16::MAX,
            zero_row_idx: u8::MAX,
            zero_row_scanline: u16::MAX,
            column_color: [0; 256],
            oam_copybuffer: 0xFF,
        }
    }

    pub(crate) fn reset(&mut self) {
        self.overflow_pending = false;
        self.sprite_overflow_eval = SpriteOverflowEval::default();
        self.current_scanline_oam.clear();
        self.next_scanline_oam.clear();
        self.current_zero_sprite = None;
        self.next_zero_sprite = None;
        self.invalidate_rows();
        self.oam_copybuffer = 0xFF;
    }

    /// Drop the scanline cached pattern rows: the next pixel request refills
    /// them from the cartridge. Called at dot 0 (secondary-OAM swap), on
    /// $2000 control writes, on PPUDATA writes below the pattern-table
    /// boundary, and on reset.
    pub(crate) fn invalidate_rows(&mut self) {
        // Empty rows cover no columns, so the mask is already zero
        // (rebuild only sets bits per row): skip the 256-byte fill.
        if self.rows.is_empty() {
            self.rows_scanline = u16::MAX;
            self.zero_row_idx = u8::MAX;
            self.zero_row_scanline = u16::MAX;
            return;
        }
        self.rows.clear();
        self.rows_scanline = u16::MAX;
        self.zero_row_idx = u8::MAX;
        self.zero_row_scanline = u16::MAX;
        self.column_color.fill(0);
    }

    /// Update sprite status to ppu status register
    #[inline]
    pub(super) fn update_ctrl_status(&mut self, status: &mut PpuStatus) {
        if self.overflow_pending {
            self.overflow_pending = false;
            status.set_sprite_overflow(true);
        }
    }

    pub(super) fn clear_pending(&mut self) {
        self.overflow_pending = false;
    }

    pub(super) fn swap_secondary_oam(&mut self) {
        self.current_scanline_oam = std::mem::take(&mut self.next_scanline_oam);
        self.current_zero_sprite = self.next_zero_sprite.take();
        // The incoming line has its own pattern rows.
        self.invalidate_rows();
        // A new line starts with an empty copy buffer (clear phase returns
        // $FF); evaluation steps on odd dots 65-256 overwrite it byte by byte.
        self.oam_copybuffer = 0xFF;
    }

    #[inline]
    pub(super) fn is_eval_done(&self) -> bool {
        matches!(self.sprite_overflow_eval.mode, SpriteOverflowEvalMode::Done)
    }

    pub(super) fn begin_sprite_overflow_eval(&mut self, start_index: u8) {
        self.sprite_overflow_eval = SpriteOverflowEval {
            oam_index: 0,
            byte_index: 0,
            start_index,
            mode: SpriteOverflowEvalMode::ScanY,
            pending_sprite_bytes: [0u8; 4],
        };
    }

    #[inline(always)]
    pub(super) fn step_sprite_overflow_eval(&mut self, scanline: u16, ctrl: PpuCtrl, oam: &Oam) {
        self.step_sprite_overflow_eval_steps(scanline, ctrl.sprite_height(), oam, 1);
    }

    /// Advance sprite evaluation by `steps` odd PPU dots (at most 2). The
    /// common ScanY/CopySprite states are dispatched with direct branches;
    /// the remaining modes are outlined so the hot path carries no jump
    /// table on the mode enum.
    #[inline(always)]
    pub(super) fn step_sprite_overflow_eval_steps(
        &mut self,
        scanline: u16,
        sprite_height: u8,
        oam: &Oam,
        steps: u8,
    ) {
        debug_assert!(steps <= 2);
        let mut remaining = steps;
        while remaining > 0 {
            remaining -= 1;
            let mode = self.sprite_overflow_eval.mode;
            if matches!(mode, SpriteOverflowEvalMode::ScanY) {
                if self.sprite_overflow_eval.oam_index >= 64 {
                    self.sprite_overflow_eval.mode = SpriteOverflowEvalMode::Done;
                    continue;
                }

                let y = oam.sprites[self.sprite_overflow_eval.effective_index() as usize].y;
                // Odd-cycle primary-OAM read lands on the internal bus: a $2004
                // read during dots 65-256 observes this copy buffer.
                self.oam_copybuffer = y;
                if sprite_in_range(y, scanline, sprite_height) {
                    self.start_copy_sprite(y);
                } else {
                    self.sprite_overflow_eval.oam_index += 1;
                }
            } else if let SpriteOverflowEvalMode::CopySprite { remaining_bytes } = mode {
                let oam_index = self.sprite_overflow_eval.effective_index();
                let byte_offset = 4 - remaining_bytes;
                let oam_byte = oam.get_byte(oam_index * 4 + byte_offset);
                self.oam_copybuffer = oam_byte;
                self.sprite_overflow_eval.pending_sprite_bytes[(byte_offset as usize) & 0x3] =
                    oam_byte;

                if remaining_bytes > 1 {
                    self.sprite_overflow_eval.mode = SpriteOverflowEvalMode::CopySprite {
                        remaining_bytes: remaining_bytes - 1,
                    };
                } else {
                    self.finish_copied_sprite(oam_index);
                }
            } else {
                self.step_sprite_overflow_eval_rare(scanline, sprite_height, oam);
            }
        }
    }

    #[inline]
    fn start_copy_sprite(&mut self, y: u8) {
        if self.next_scanline_oam.len() >= 8 {
            self.overflow_pending = true;
            self.sprite_overflow_eval.mode = SpriteOverflowEvalMode::Done;
        } else {
            self.sprite_overflow_eval.pending_sprite_bytes[0] = y;
            self.sprite_overflow_eval.mode =
                SpriteOverflowEvalMode::CopySprite { remaining_bytes: 3 };
        }
    }

    #[inline]
    fn finish_copied_sprite(&mut self, oam_index: u8) {
        let sprite =
            bytemuck::cast::<[u8; 4], Sprite>(self.sprite_overflow_eval.pending_sprite_bytes);
        self.next_scanline_oam.push(sprite);
        if oam_index == 0 {
            self.next_zero_sprite = Some(sprite);
        }
        self.sprite_overflow_eval.oam_index += 1;
        self.sprite_overflow_eval.byte_index = 0;
        self.sprite_overflow_eval.mode = if self.next_scanline_oam.len() >= 8 {
            SpriteOverflowEvalMode::OverflowSearchDelay
        } else {
            SpriteOverflowEvalMode::ScanY
        };
    }

    /// Idle/Done/overflow-search arms of the sprite-eval state machine.
    /// Outlined so the hot ScanY/CopySprite path carries no jump table.
    #[cold]
    #[inline(never)]
    fn step_sprite_overflow_eval_rare(&mut self, scanline: u16, sprite_height: u8, oam: &Oam) {
        match self.sprite_overflow_eval.mode {
            SpriteOverflowEvalMode::Idle | SpriteOverflowEvalMode::Done => {}
            SpriteOverflowEvalMode::OverflowSearchDelay => {
                self.sprite_overflow_eval.mode = SpriteOverflowEvalMode::OverflowSearch;
            }
            SpriteOverflowEvalMode::OverflowSearch => {
                if self.sprite_overflow_eval.oam_index >= 64 {
                    self.sprite_overflow_eval.mode = SpriteOverflowEvalMode::Done;
                    return;
                }

                let byte_idx = self.sprite_overflow_eval.effective_index() * 4
                    + self.sprite_overflow_eval.byte_index;
                let y_byte = oam.get_byte(byte_idx);
                self.oam_copybuffer = y_byte;
                if sprite_in_range(y_byte, scanline, sprite_height) {
                    self.overflow_pending = true;
                    self.sprite_overflow_eval.mode = SpriteOverflowEvalMode::Done;
                } else {
                    self.sprite_overflow_eval.oam_index += 1;
                    self.sprite_overflow_eval.byte_index =
                        (self.sprite_overflow_eval.byte_index + 1) & 0x03;
                }
            }
            SpriteOverflowEvalMode::ScanY | SpriteOverflowEvalMode::CopySprite { .. } => {
                unreachable!("hot sprite-eval modes are handled inline")
            }
        }
    }

    /// Read-model for tests: count of evaluated sprites on the live line.
    #[cfg(test)]
    pub(crate) fn secondary_oam_len(&self) -> usize {
        self.current_scanline_oam.len()
    }

    /// Read-model for tests: count of evaluated sprites for the next line.
    #[cfg(test)]
    pub(crate) fn next_scanline_oam_len(&self) -> usize {
        self.next_scanline_oam.len()
    }

    /// Read-model for tests: whether OAM entry 0 survived evaluation.
    #[cfg(test)]
    pub(crate) fn current_zero_sprite(&self) -> Option<Sprite> {
        self.current_zero_sprite
    }

    /// Read-only projection of the evaluation copy buffer for $2004 reads
    /// on dots 65-256 of visible lines (rendering on). Takes `&self` only:
    /// the register layer observes eval traffic without mutating it.
    pub(super) fn copy_buffer(&self) -> u8 {
        self.oam_copybuffer
    }

    /// Read-only projection of secondary OAM (the next-line buffer under
    /// construction) for $2004 reads on dots 257-320. Unwritten slots read
    /// as $FF, matching the hardware clear phase. Takes `&self` only.
    pub(super) fn secondary_byte(&self, index: usize) -> u8 {
        let sprite_idx = index / 4;
        let byte = index % 4;
        if sprite_idx < self.next_scanline_oam.len() {
            let raw: [u8; 4] = bytemuck::cast(self.next_scanline_oam[sprite_idx]);
            raw[byte]
        } else {
            0xFF
        }
    }

    /// Fill the row cache for one scanline, lazily on the first pixel
    /// request. One fill per evaluated Sprite resolves its vertical position
    /// (vertical flip and 8x16 height applied here) and reads the two pattern
    /// planes; afterwards the per-pixel path decodes from the cached planes.
    ///
    /// Contract: `render` is the mapper-visible state for the current dot;
    /// only `fetch` is overridden here (to [`PpuFetchKind::Sprite`]), so the
    /// caller need not pre-set it. Rows are invalidated by `$2000` and
    /// pattern-table writes (`SpriteManager::invalidate_rows`), not by a
    /// scanline change alone.
    #[inline]
    pub(super) fn ensure_rows(
        &mut self,
        ctrl: PpuCtrl,
        cartridge: &Cartridge,
        screen_y: u8,
        mut render: PpuRenderState,
    ) {
        if self.rows_scanline == u16::from(screen_y) {
            return;
        }

        // Ticket #78: sprite fetches carry the Sprite kind so MMC5 picks
        // the sprite CHR bank set in 8x16 mode.
        render.fetch = PpuFetchKind::Sprite;
        self.rows_scanline = u16::from(screen_y);
        self.rows.clear();
        self.zero_row_idx = u8::MAX;
        self.zero_row_scanline = u16::MAX;
        let sprite_height = ctrl.sprite_height();

        for (i, sprite) in self.current_scanline_oam.iter().copied().enumerate() {
            let src_y = sprite_src_y(&sprite, sprite_height, screen_y);
            let tile_position = sprite.tile_position(ctrl);
            let addr = tile_position.resolve_pixel_addr(src_y);
            let (low, high) = cartridge.read_tile_low_high(addr.0, render);

            self.rows.push(SpriteRow {
                x: sprite.x,
                attributes: sprite.attributes,
                low,
                high,
            });

            if self.current_zero_sprite == Some(sprite) {
                self.zero_row_idx = i as u8;
                self.zero_row_scanline = u16::from(screen_y);
            }
        }

        self.rebuild_column_color();
    }

    /// Rebuild [`Self::column_color`] from the current `rows`. Called after
    /// `ensure_rows` fills them and after a save-state restore puts them back.
    ///
    /// Only *opaque* pixels are recorded, not mere 8-pixel coverage: a
    /// transparent sprite edge must not force the per-pixel path (and its
    /// sprite-zero test) for columns where no sprite can output anything.
    /// Rows are written lowest-priority first so the highest-priority row
    /// overwrites last, which is exactly the OAM order the old candidate
    /// walk applied per pixel.
    fn rebuild_column_color(&mut self) {
        // No fill: the array is zero on entry (dot-0/`$2000`/pattern-write
        // invalidations zero it with the rows; restore zeroes it before
        // calling). Overwriting the same columns is idempotent either way.
        debug_assert!(self.column_color.iter().all(|&m| m == 0));
        for i in (0..self.rows.len()).rev() {
            let row = self.rows[i];
            let flip = row.attributes.flip_horizontally();
            let packed = (row.attributes.palette() << 2)
                | (u8::from(row.attributes.behind_background()) << 4);
            // A row at x=250 spans columns 250..=257; the last two fall off
            // the screen and get no entries.
            for dx in 0..8u8 {
                let x = row.x as u16 + dx as u16;
                if x >= 256 {
                    break;
                }
                let src_x = if flip { 7 - dx } else { dx };
                let color_idx =
                    ((row.low >> (7 - src_x)) & 1) | (((row.high >> (7 - src_x)) & 1) << 1);
                if color_idx != 0 {
                    self.column_color[x as usize] = packed | color_idx;
                }
            }
        }
    }

    /// Column pre-check for the pixel path: false only when the rows are
    /// already resolved for `scanline` and no row reaches `screen_x`.
    /// `rows_scanline` is the key: rows and mask are rebuilt and cleared
    /// together, so a stale mask (previous line, post-restore rows) can
    /// never pass — this falls through to the fetch, which rebuilds both.
    /// Pattern writes do not touch X-coverage, so no generation counter
    /// is needed. Unlike a line-emptiness gate (which loses on
    /// sprite-dense lines), this also skips the render-state build on
    /// covered lines' empty majority: coverage caps at 8 sprites x 8
    /// columns by hardware, so most pixels of every line are empty.
    #[inline]
    pub(super) fn column_may_hit(&self, screen_x: u8, scanline: u8) -> bool {
        self.rows_scanline != u16::from(scanline) || self.column_color[screen_x as usize] != 0
    }

    /// Block form of [`Self::column_may_hit`] for a run of three pixels:
    /// true when any column in `screen_x..screen_x + 3` may be covered (or
    /// the rows are not resolved for `scanline`, the conservative answer).
    /// Callers use it to prove the per-pixel sprite path is skippable for
    /// the run.
    #[inline]
    pub(super) fn columns_3_may_hit(&self, screen_x: u8, scanline: u8) -> bool {
        if self.rows_scanline != u16::from(scanline) {
            return true;
        }
        let start = screen_x as usize;
        // Branchless OR instead of `iter().any()`: the masks are
        // data-dependent, so the short-circuit branch mispredicts on most
        // calls, while three loads and two ORs have no branch to miss.
        // SAFETY: the only caller passes the first pixel of a 3-dot group
        // (dot 2..=253 -> screen_x 1..=252), so start + 2 stays in 0..256.
        unsafe {
            (*self.column_color.get_unchecked(start)
                | *self.column_color.get_unchecked(start + 1)
                | *self.column_color.get_unchecked(start + 2))
                != 0
        }
    }

    #[inline]
    pub(super) fn find_sprite_pixel(
        &mut self,
        ctrl: PpuCtrl,
        cartridge: &Cartridge,
        screen_x: u8,
        screen_y: u8,
        render: PpuRenderState,
    ) -> Option<SpritePixel> {
        self.ensure_rows(ctrl, cartridge, screen_y, render);
        let packed = self.column_color[screen_x as usize];
        if packed == 0 {
            return None;
        }
        Some(SpritePixel {
            palette_idx: (packed >> 2) & 0x03,
            color_idx: packed & 0x03,
            behind_bg: packed & 0x10 != 0,
        })
    }

    /// Whether the cached rows carry sprite 0 for `screen_y` at all: the
    /// cheap prefix of [`Self::sprite_zero_pixel_opaque`]. The hit test in
    /// `render_pixel` asks this first, so a scanline without sprite 0 skips
    /// the other six terms of its conjunction. `ensure_rows` sets
    /// `rows_scanline` on the first pixel request of a line whether or not
    /// sprite 0 is in range, so this is false for a whole line exactly when
    /// the row lookup would be.
    #[inline]
    pub(super) fn zero_row_on_scanline(&self, screen_y: u8) -> bool {
        self.zero_row_scanline == u16::from(screen_y)
    }

    /// Sprite-0 hit source pixel: opaque only when OAM entry 0 survived
    /// this scanline's evaluation and its pixel overlaps the beam. Reads the
    /// already-filled cached row of the evaluated zero Sprite and never
    /// fetches from the cartridge itself. When the row cache has not been
    /// filled for this scanline, no pixel request reached the Sprite path,
    /// and the hit cannot fire in that window, so this reports transparent.
    pub(super) fn sprite_zero_pixel_opaque(&self, screen_x: u8, screen_y: u8) -> bool {
        if !self.zero_row_on_scanline(screen_y) {
            return false;
        }
        // `zero_row_on_scanline` above guarantees `zero_row_idx` names a
        // live row of the current cache.
        self.rows[self.zero_row_idx as usize]
            .pixel(screen_x)
            .is_some_and(|pixel| pixel.color_idx != 0)
    }
}

/// One evaluated Sprite decoded pattern row for the current scanline.
/// Vertical flip and 8x16 height are already applied to the plane bytes;
/// horizontal flip stays a per-pixel selection of 7 - rel_x.
#[derive(Copy, Clone, Default)]
struct SpriteRow {
    x: u8,
    attributes: Attribute,
    low: u8,
    high: u8,
}

impl SpriteRow {
    fn pixel(&self, screen_x: u8) -> Option<SpritePixel> {
        let rel_x = screen_x as i16 - self.x as i16;
        if !(0..8).contains(&rel_x) {
            return None;
        }

        let src_x = if self.attributes.flip_horizontally() {
            (7 - rel_x) as u8
        } else {
            rel_x as u8
        };
        let color_idx = ((self.low >> (7 - src_x)) & 1) | (((self.high >> (7 - src_x)) & 1) << 1);

        if color_idx == 0 {
            return None;
        }

        Some(SpritePixel {
            palette_idx: self.attributes.palette(),
            color_idx,
            behind_bg: self.attributes.behind_background(),
        })
    }
}

/// Vertical source row for one Sprite: vertical flip and 8x16 height are
/// applied here, when src_y is resolved, not per pixel.
fn sprite_src_y(sprite: &Sprite, sprite_height: u8, screen_y: u8) -> u8 {
    let top = sprite.y as i16 + 1;
    let sprite_y = screen_y as i16 - top;
    if sprite.attributes.flip_vertically() {
        (sprite_height as i16 - 1 - sprite_y) as u8
    } else {
        sprite_y as u8
    }
}

#[derive(Copy, Clone)]
pub(super) struct SpritePixel {
    pub(crate) palette_idx: u8,
    pub(super) color_idx: u8,
    pub(super) behind_bg: bool,
}

#[cfg(test)]
impl SpriteManager {
    /// Install pattern rows directly, as if `ensure_rows` had just filled them
    /// for `scanline`. Test-only: the mask-equivalence test drives rows that
    /// would be awkward to reach through OAM and CHR.
    pub(crate) fn set_test_rows(&mut self, scanline: u8, rows: &[(u8, u8, u8, u8)]) {
        self.rows.clear();
        for &(x, attributes, low, high) in rows {
            self.rows.push(SpriteRow {
                x,
                attributes: Attribute::from_bytes([attributes]),
                low,
                high,
            });
        }
        self.rows_scanline = u16::from(scanline);
        self.zero_row_idx = u8::MAX;
        self.zero_row_scanline = u16::MAX;
        self.column_color.fill(0);
        self.rebuild_column_color();
    }

    /// The pre-mask lookup: linear scan over every cached row.
    pub(crate) fn scan_rows_pixel(&self, screen_x: u8) -> Option<SpritePixel> {
        self.rows.iter().find_map(|row| row.pixel(screen_x))
    }
}
