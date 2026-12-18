#[derive(Debug, Clone, Copy, PartialEq, Eq, bytemuck::Pod, bytemuck::Zeroable, Default)]
#[repr(transparent)]
pub struct Pixel(pub(crate) [u8; 4]);

impl Pixel {
    pub(crate) const fn new(r: u8, g: u8, b: u8) -> Self {
        Self([r, g, b, 0xff])
    }

    /// The `[R, G, B, A]` bytes of this pixel.
    pub const fn rgba(self) -> [u8; 4] {
        self.0
    }

    #[allow(dead_code)]
    pub(super) fn to_u32(self) -> u32 {
        u32::from_le_bytes(self.0)
    }

    /// Inverse of [`Self::to_u32`]: rebuild a pixel from its
    /// little-endian encoded word.
    #[allow(dead_code)]
    pub(super) fn from_u32(word: u32) -> Self {
        Self(word.to_le_bytes())
    }

    pub(super) fn to_rgb(self) -> (u8, u8, u8) {
        (self.0[0], self.0[1], self.0[2])
    }
}

/// Memory layout of .pal file, contains 64 pixels, each pixel has three bytes (r, g, b)
pub(super) type PalBuf = [u8; 192];

pub struct ColorTheme(pub(crate) Box<[Pixel; 64]>);

impl Default for ColorTheme {
    fn default() -> Self {
        Self::load_from_pal_buf(include_bytes!("./default.pal"))
    }
}

impl ColorTheme {
    pub fn load_from_pal_buf(buf: &PalBuf) -> Self {
        let mut pixels = [Pixel::new(0, 0, 0); 64];
        for (i, chunk) in buf.as_chunks::<3>().0.iter().enumerate() {
            pixels[i] = Pixel::new(chunk[0], chunk[1], chunk[2]);
        }
        Self(Box::new(pixels))
    }

    pub(super) fn color(&self, index: u8) -> Pixel {
        self.0[(index as usize) & 0x3F]
    }
}

pub(super) struct Palette {
    pub(crate) data: [u8; 0x20],
    /// Per-pixel LUTs derived from `data`: `bg_lut[(p << 2) | idx]` and
    /// `spr_lut[(p << 2) | idx]` replay `get_color_index` bit-exactly
    /// (idx 0 maps to `data[0]` for every palette). Refreshed on every
    /// write/restore so the render path pays two loads and no branch.
    bg_lut: [u8; 16],
    spr_lut: [u8; 16],
}

impl Default for Palette {
    /// Power-up palette RAM values as required by blargg's power_up_palette
    /// test ROM (nes-test-roms/blargg_ppu_tests_2005.09.15b): these are the
    /// values his NES powers up with (source/power_up_palette.asm `table:`).
    /// The four mirrored cells ($3F10/$14/$18/$1C) alias $3F00/$04/$08/$0C
    /// through addr_to_index, so only the 28 reachable cells matter; the
    /// table is mirror-consistent, so filling all 32 verbatim is equivalent.
    fn default() -> Self {
        let mut pal = Self {
            data: [
                0x09, 0x01, 0x00, 0x01, 0x00, 0x02, 0x02, 0x0D, //
                0x08, 0x10, 0x08, 0x24, 0x00, 0x00, 0x04, 0x2C, //
                0x09, 0x01, 0x34, 0x03, 0x00, 0x04, 0x00, 0x14, //
                0x08, 0x3A, 0x00, 0x02, 0x00, 0x20, 0x2C, 0x08,
            ],
            bg_lut: [0; 16],
            spr_lut: [0; 16],
        };
        pal.refresh_lut();
        pal
    }
}

const fn addr_to_index(addr: u16) -> u16 {
    let addr = addr & 0x1f;
    if matches!(addr, 0x10 | 0x14 | 0x18 | 0x1c) {
        addr & 0xf
    } else {
        addr
    }
}

impl Palette {
    pub(super) fn read(&self, address: u16) -> u8 {
        self.data[addr_to_index(address) as usize]
    }

    pub(crate) fn refresh_lut(&mut self) {
        let mut bg = [0u8; 16];
        let mut spr = [0u8; 16];
        let mut p = 0usize;
        while p < 4 {
            let mut idx = 0usize;
            while idx < 4 {
                let slot = (p << 2) | idx;
                bg[slot] = if idx == 0 {
                    self.data[0]
                } else {
                    self.data[idx | (p << 2)]
                };
                spr[slot] = if idx == 0 {
                    self.data[0]
                } else {
                    self.data[0x10 | idx | (p << 2)]
                };
                idx += 1;
            }
            p += 1;
        }
        self.bg_lut = bg;
        self.spr_lut = spr;
    }

    pub(super) fn write(&mut self, address: u16, value: u8) {
        self.data[addr_to_index(address) as usize] = value;
        self.refresh_lut();
    }

    pub(super) fn disabled_color_index(&self, address: u16) -> u8 {
        if (address & 0xff00) == 0x3f00 {
            self.read(address)
        } else {
            self.data[0]
        }
    }

    #[inline(always)]
    #[allow(dead_code)]
    pub(super) fn get_background_color_index(&self, palette_idx: u8, idx: u8) -> u8 {
        // SAFETY: both inputs are 2-bit by construction (attribute bits and
        // expanded pattern bits), so the OR-index lands in range with no
        // mask and no panic branch on the per-pixel path.
        unsafe {
            *self
                .bg_lut
                .get_unchecked(((palette_idx << 2) | idx) as usize)
        }
    }

    /// Same `bg_lut` read with the palette index already shifted
    /// (`palette_idx << 2`, as cached in the tile cache at fill
    /// time): the renderer pays one OR per pixel instead of a
    /// shift plus an OR.
    #[inline(always)]
    pub(super) fn get_background_color_index_base(&self, palette_base: u8, idx: u8) -> u8 {
        // SAFETY: `palette_base` is a 2-bit palette index shifted
        // left by two and `idx` is a 2-bit color index by
        // construction, so the OR-index lands in range.
        unsafe { *self.bg_lut.get_unchecked(((palette_base) | idx) as usize) }
    }

    #[inline(always)]
    pub(super) fn get_sprite_color_index(&self, palette_idx: u8, idx: u8) -> u8 {
        // SAFETY: as above.
        unsafe {
            *self
                .spr_lut
                .get_unchecked(((palette_idx << 2) | idx) as usize)
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use test_case::test_case;

    /// Power-up palette RAM must match blargg's NES, as required by the
    /// power_up_palette ROM (nes-test-roms/blargg_ppu_tests_2005.09.15b,
    /// result code 1 = "Palette matches"). Table quoted verbatim from
    /// source/power_up_palette.asm — kept inline (not shared with the impl)
    /// so this test stays an independent source of truth.
    #[test]
    fn power_up_palette_matches_blargg_table() {
        const BLARGG_POWER_UP_PALETTE: [u8; 0x20] = [
            0x09, 0x01, 0x00, 0x01, 0x00, 0x02, 0x02, 0x0D, //
            0x08, 0x10, 0x08, 0x24, 0x00, 0x00, 0x04, 0x2C, //
            0x09, 0x01, 0x34, 0x03, 0x00, 0x04, 0x00, 0x14, //
            0x08, 0x3A, 0x00, 0x02, 0x00, 0x20, 0x2C, 0x08,
        ];
        let p = Palette::default();
        for (i, expected) in BLARGG_POWER_UP_PALETTE.iter().enumerate() {
            assert_eq!(
                p.read(0x3f00 + i as u16),
                *expected,
                "palette ${:02X} at power-up",
                0x3f00 + i as u16
            );
        }
    }
    #[test]
    fn palette_ram_read_write() {
        let mut p = Palette::default();
        for i in 0..0x20 {
            p.write(0x3f00 + i, i as u8);
            assert_eq!(i as u8, p.read(0x3f00 + i));
        }
        for i in 0..0x20 {
            if i % 4 != 0 {
                // exclude mirrored address
                assert_eq!(i as u8, p.read(0x3f00 + i));
            }
        }
    }

    #[test]
    fn palette_ram_get_color() {
        let mut p = Palette::default();
        p.write(0x3f00, 15);
        p.write(0x3f01, 16);
        p.write(0x3f02, 17);
        p.write(0x3f03, 18);
        p.write(0x3f05, 19);
        assert_eq!(15, p.get_background_color_index(0, 0));
        assert_eq!(16, p.get_background_color_index(0, 1));
        assert_eq!(17, p.get_background_color_index(0, 2));
        assert_eq!(18, p.get_background_color_index(0, 3));
        assert_eq!(19, p.get_background_color_index(1, 1));
    }

    #[test_case(0x3f00 => 0)]
    #[test_case(0x3f11 => 0x11)]
    #[test_case(0x3f1f => 0x1f)]
    fn test_addr_to_index(addr: u16) -> u16 {
        addr_to_index(addr)
    }

    #[test]
    fn load_from_pal_buf_all_black() {
        let buf = [0u8; 192];
        let theme = ColorTheme::load_from_pal_buf(&buf);
        for pixel in theme.0.iter() {
            assert_eq!(*pixel, Pixel::new(0, 0, 0));
        }
    }

    #[test]
    fn load_from_pal_buf_specific_colors() {
        let mut buf = [0u8; 192];
        buf[0..3].copy_from_slice(&[255, 0, 0]);
        buf[3..6].copy_from_slice(&[0, 255, 0]);
        buf[6..9].copy_from_slice(&[0, 0, 255]);
        let theme = ColorTheme::load_from_pal_buf(&buf);
        assert_eq!(theme.0[0], Pixel::new(255, 0, 0));
        assert_eq!(theme.0[1], Pixel::new(0, 255, 0));
        assert_eq!(theme.0[2], Pixel::new(0, 0, 255));
    }

    #[test_case(0x3f00, 0x3f10, 0)]
    #[test_case(0x3f04, 0x3f14, 0x04)]
    #[test_case(0x3f08, 0x3f18, 0x08)]
    #[test_case(0x3f0c, 0x3f1c, 0x0c)]
    fn background_sprite_shares_transparent(back_addr: u16, sprite_addr: u16, exp_index: u16) {
        let back = addr_to_index(back_addr);
        let sprite = addr_to_index(sprite_addr);
        assert_eq!(back, exp_index);
        assert_eq!(sprite, exp_index);
    }
}
