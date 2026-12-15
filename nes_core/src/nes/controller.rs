/// nes Controller struct that represent a controller of nes.
pub(super) struct AController {
    strobe: bool,
    /// current button state
    bits: u8,
    /// snapshot of button state frozen when strobe fell; drives reads
    /// until the next falling edge
    locked_bits: u8,
    /// the position of the bit that is currently being read
    bit_position: u8,
    /// Joypad /OE line for this pad: true while /OE stays asserted
    /// across contiguous reads of its register on NES-001 hardware,
    /// clocking the shift register once per contiguous set rather than
    /// once per read.
    pub(crate) oe: bool,
}

#[allow(clippy::new_without_default)]
impl AController {
    pub(crate) fn new() -> AController {
        AController {
            strobe: false,
            bits: 0,
            locked_bits: 0,
            bit_position: 0,
            oe: false,
        }
    }

    fn reset_for_read(&mut self) {
        self.bit_position = 0;
        self.locked_bits = self.bits;
    }

    /// Hard reset (power cycle): the strobe line drops and the shift
    /// register rewinds. Physically held buttons stay held, so `bits`
    /// is preserved — only the sampled/shifted state returns to power-up.
    pub(super) fn reset_hard(&mut self) {
        self.strobe = false;
        self.bit_position = 0;
        self.locked_bits = self.bits;
        self.oe = false;
    }

    fn peek(&self) -> u8 {
        let pressed = if self.strobe {
            self.bits & Button::A as u8 != 0
        } else if self.bit_position < 8 {
            (self.locked_bits >> self.bit_position) & 1 != 0
        } else {
            true
        };

        if pressed { 0x41 } else { 0x40 }
    }

    /// Read the shift register. `oe` is false on the first read of a
    /// contiguous set: the controller sees one shift per contiguous set
    /// of reads, not one per CPU cycle.
    pub(crate) fn read_strobed(&mut self) -> u8 {
        let clock = !self.oe;
        let pressed = if self.strobe {
            self.bits & Button::A as u8 != 0
        } else if self.bit_position < 8 {
            if clock {
                let r = (self.locked_bits >> self.bit_position) & 1 != 0;
                self.bit_position = self.bit_position.saturating_add(1);
                r
            } else {
                // /OE stayed asserted: the controller keeps driving the
                // same shift-register stage it already output.
                (self.locked_bits >> (self.bit_position - 1)) & 1 != 0
            }
        } else {
            true
        };

        if pressed { 0x41 } else { 0x40 }
    }

    pub(super) fn press(&mut self, btn: Button) {
        self.bits |= btn as u8;
    }

    pub(super) fn release(&mut self, btn: Button) {
        self.bits &= !(btn as u8);
    }
}

/// NES Zapper light gun, controller port 2.
///
/// Reads via $4017: bit 4 = trigger (held), bit 3 = light sense
/// (0 = light detected at the current beam position, 1 = none). Light
/// sensing samples the rendered framebuffer through a small aperture around
/// the aim point, gated by where the electron beam has already drawn this
/// frame (ported from tetanes-core `Zapper::light_sense`).
pub(crate) struct Zapper {
    connected: bool,
    x: u16,
    y: u16,
    radius: u16,
    /// Remaining CPU cycles until a pulled trigger reads released, as of
    /// [`Self::sampled_ppu_cycle`].
    trigger_cycles: u32,
    /// PPU dot count when `trigger_cycles` was anchored. The hold is only
    /// observable through `$4017`, so it counts down lazily on read (one
    /// PPU group is one CPU cycle = three dots) instead of decrementing on
    /// every CPU cycle.
    sampled_ppu_cycle: u64,
}

/// A pulled trigger reads held for ~100 ms after the pull (NTSC CPU clock /
/// 10), regardless of how long the button is physically pressed.
pub(crate) const ZAPPER_TRIGGER_RELEASE_DELAY: u32 = 178_977;

const SCREEN_WIDTH: u16 = 256;
const SCREEN_HEIGHT: u16 = 240;

#[allow(clippy::new_without_default)]
impl Zapper {
    pub(crate) fn new() -> Zapper {
        Zapper {
            connected: false,
            x: 0,
            y: 0,
            radius: 3,
            trigger_cycles: 0,
            sampled_ppu_cycle: 0,
        }
    }

    pub(super) fn set_connected(&mut self, connected: bool) {
        self.connected = connected;
    }

    pub(super) fn aim(&mut self, x: u16, y: u16) {
        self.x = x;
        self.y = y;
    }

    /// Hard reset (power cycle): aborts an in-flight trigger hold. The
    /// aim point and connection are physical, so they are preserved.
    pub(super) fn reset_hard(&mut self) {
        self.trigger_cycles = 0;
    }

    /// Remaining trigger hold at `now` (PPU dots), without mutating: the
    /// CPU-cycle countdown restarted at `sampled_ppu_cycle` and one CPU
    /// cycle is exactly three PPU dots.
    fn remaining_at(&self, now: u64) -> u32 {
        let elapsed = (now.wrapping_sub(self.sampled_ppu_cycle) / 3) as u32;
        self.trigger_cycles.saturating_sub(elapsed)
    }

    /// Pull the trigger. A no-op while a previous hold is still in flight:
    /// hardware releases on a fixed timer, not when the button comes up.
    pub(super) fn trigger(&mut self, now: u64) {
        if self.remaining_at(now) == 0 {
            self.trigger_cycles = ZAPPER_TRIGGER_RELEASE_DELAY;
            self.sampled_ppu_cycle = now;
        }
    }

    /// Port-2 bits at the given beam position (`now` in PPU dots).
    /// `brightness(x, y)` reports the R+G+B luminance of the rendered pixel
    /// there.
    pub(super) fn read(
        &self,
        now: u64,
        scanline: u16,
        dot: u16,
        brightness: impl Fn(u16, u16) -> u32,
    ) -> u8 {
        if !self.connected {
            return 0x00;
        }
        let trigger_bit = if self.remaining_at(now) > 0 {
            0x10
        } else {
            0x00
        };
        trigger_bit | self.light_sense(scanline, dot, brightness)
    }

    fn light_sense(&self, scanline: u16, dot: u16, brightness: impl Fn(u16, u16) -> u32) -> u8 {
        let min_y = self.y.saturating_sub(self.radius);
        let max_y = (self.y + self.radius).min(SCREEN_HEIGHT - 1);
        let min_x = self.x.saturating_sub(self.radius);
        let max_x = (self.x + self.radius).min(SCREEN_WIDTH - 1);
        for y in min_y..=max_y {
            // Phosphor persistence: a row senses only once the beam has
            // passed it, and keeps glowing for ~20 scanlines afterwards.
            if scanline < y || scanline - y > 20 {
                continue;
            }
            for x in min_x..=max_x {
                // On the aim row itself, pixels ahead of the beam are not
                // drawn yet.
                if scanline == y && dot <= x {
                    continue;
                }
                if brightness(x, y) >= 85 {
                    return 0x00; // light detected
                }
            }
        }
        0x08 // no light
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Button {
    A = 1,
    B = 0x2,
    Select = 0x4,
    Start = 0x8,
    Up = 0x10,
    Down = 0x20,
    Left = 0x40,
    Right = 0x80,
}

pub(super) struct Controller {
    /// The first controller.
    pub(crate) a: AController,
    /// The second controller.
    pub(crate) b: AController,
    /// The Zapper light gun, read through port 2 ($4017).
    pub(super) zapper: Zapper,
}

#[allow(clippy::new_without_default)]
impl Controller {
    pub(crate) fn new() -> Controller {
        Controller {
            a: AController::new(),
            b: AController::new(),
            zapper: Zapper::new(),
        }
    }

    /// Hard reset (power cycle): both pads and the Zapper return to
    /// power-up shift state. Soft reset leaves controllers untouched.
    pub(super) fn reset_hard(&mut self) {
        self.a.reset_hard();
        self.b.reset_hard();
        self.zapper.reset_hard();
    }
}

/// Save-state mirror of one [`AController`]: the shift-register sampling
/// state. Live held buttons (`bits`) are host-side input, excluded from
/// the save format per the spec; the frozen `locked_bits` drive reads.
#[derive(Debug, Clone, Copy)]
pub(crate) struct PadState {
    pub(crate) strobe: bool,
    pub(crate) locked_bits: u8,
    pub(crate) bit_position: u8,
    pub(crate) oe: bool,
}

/// Full [`Controller`] state for save-states (ticket #184): both pads'
/// sampling state plus the in-flight Zapper trigger countdown. Held button
/// bits, Zapper connection/aim/radius are host-side, excluded.
#[derive(Debug, Clone, Copy)]
pub(crate) struct ControllerState {
    pub(crate) a: PadState,
    pub(crate) b: PadState,
    pub(crate) zapper_trigger_cycles: u32,
}

impl Controller {
    /// Capture the controller sampling state.
    pub(crate) fn capture_controller_state(&self, now: u64) -> ControllerState {
        ControllerState {
            a: PadState {
                strobe: self.a.strobe,
                locked_bits: self.a.locked_bits,
                bit_position: self.a.bit_position,
                oe: self.a.oe,
            },
            b: PadState {
                strobe: self.b.strobe,
                locked_bits: self.b.locked_bits,
                bit_position: self.b.bit_position,
                oe: self.b.oe,
            },
            zapper_trigger_cycles: self.zapper.remaining_at(now),
        }
    }

    /// Restore a state previously produced by
    /// [`Self::capture_controller_state`]. Held buttons and Zapper
    /// aim/connection are left untouched (excluded from the save format).
    pub(crate) fn restore_controller_state(&mut self, s: &ControllerState, now: u64) {
        self.a.strobe = s.a.strobe;
        self.a.locked_bits = s.a.locked_bits;
        self.a.bit_position = s.a.bit_position;
        self.a.oe = s.a.oe;
        self.b.strobe = s.b.strobe;
        self.b.locked_bits = s.b.locked_bits;
        self.b.bit_position = s.b.bit_position;
        self.b.oe = s.b.oe;
        self.zapper.trigger_cycles = s.zapper_trigger_cycles;
        self.zapper.sampled_ppu_cycle = now;
    }
}

impl Controller {
    pub(crate) fn peek(&self, address: u16) -> u8 {
        match address {
            0x4016 => self.a.peek(),
            0x4017 => self.b.peek(),
            _ => 0,
        }
    }

    pub(crate) fn write(&mut self, value: u8) {
        let new_strobe = value & 1 != 0;
        // Only a high-to-low transition freezes button state and
        // rewinds the poll; writes that keep strobe low are no-ops.
        if self.a.strobe && !new_strobe {
            self.a.reset_for_read();
            self.b.reset_for_read();
        }
        self.a.strobe = new_strobe;
        self.b.strobe = new_strobe;
    }
}

#[cfg(test)]
mod tests;
