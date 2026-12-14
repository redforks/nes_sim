#![allow(dead_code)]
use crate::nes::ppu::registers::PpuCtrl;
use modular_bitfield::prelude::*;

#[derive(Debug, Copy, Clone, Default, PartialEq, Eq, bytemuck::Pod, bytemuck::Zeroable)]
#[repr(C)]
pub(crate) struct Sprite {
    pub(crate) y: u8,
    pub(crate) tile_idx: u8,
    pub(crate) attributes: Attribute,
    pub(crate) x: u8,
}

impl Sprite {
    pub(super) fn tile_position(self, ppu_ctrl: PpuCtrl) -> TilePosition {
        if ppu_ctrl.sprite_size_16() {
            let bank = if self.tile_idx & 1 == 0 {
                PatternBank::First
            } else {
                PatternBank::Second
            };
            TilePosition::Size16(bank, self.tile_idx & 0xFE)
        } else {
            let bank = if ppu_ctrl.sprite_pattern_table() {
                PatternBank::Second
            } else {
                PatternBank::First
            };
            TilePosition::Size8(bank, self.tile_idx)
        }
    }
}

/// Sprite attribute
#[bitfield]
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub(crate) struct Attribute {
    pub(crate) palette: B2,
    #[skip]
    __: B3,
    pub(super) behind_background: bool,
    pub(super) flip_horizontally: bool,
    pub(super) flip_vertically: bool,
}

unsafe impl bytemuck::Zeroable for Attribute {}
unsafe impl bytemuck::Pod for Attribute {}

#[derive(Debug, Copy, Clone, PartialEq, Eq)]
pub(super) enum PatternBank {
    First,
    Second,
}

impl PatternBank {
    /// Returns the start address of vram of this pattern bank
    pub(super) fn start_addr(self) -> u16 {
        match self {
            PatternBank::First => 0,
            PatternBank::Second => 0x1000,
        }
    }
}

/// Sprite tile information: size, bank, and index to the bank
#[derive(Debug, Copy, Clone, PartialEq, Eq)]
pub(super) enum TilePosition {
    Size8(PatternBank, u8),
    Size16(PatternBank, u8),
}

impl TilePosition {
    /// Returns the (plane0_addr, plane1_addr) CHR addresses for the pixel at tile_y.
    pub(super) fn resolve_pixel_addr(self, tile_y: u8) -> TileVRamAddr {
        match self {
            TilePosition::Size8(bank, tile_idx) => {
                let base = bank.start_addr() + tile_idx as u16 * 16 + tile_y as u16;
                TileVRamAddr(base)
            }
            TilePosition::Size16(bank, tile_idx) => {
                let tile_offset = (tile_y / 8) as u16;
                let tile_row = (tile_y % 8) as u16;
                let base = bank.start_addr() + (tile_idx as u16 + tile_offset) * 16 + tile_row;
                TileVRamAddr(base)
            }
        }
    }
}

/// Wrap tile pixel vram/pattern/chr first plane address
#[derive(Debug, Copy, Clone)]
pub(super) struct TileVRamAddr(pub u16);

pub(crate) struct Oam {
    pub(super) sprites: Box<[Sprite; 64]>,
}

impl Default for Oam {
    fn default() -> Self {
        Oam {
            sprites: Box::new([bytemuck::Zeroable::zeroed(); 64]),
        }
    }
}

impl Oam {
    pub(super) fn get_byte(&self, idx: u8) -> u8 {
        self.as_bytes()[idx as usize]
    }

    pub(super) fn set_byte(&mut self, idx: u8, val: u8) {
        self.as_bytes_mut()[idx as usize] = val;
    }

    pub(super) fn as_bytes(&self) -> &[u8; 256] {
        bytemuck::cast_ref(&*self.sprites)
    }

    pub(crate) fn as_bytes_mut(&mut self) -> &mut [u8; 256] {
        bytemuck::cast_mut(&mut *self.sprites)
    }
}

#[cfg(test)]
mod tests;
