use crate::SystemClock;
use crate::mcu::Mcu;

pub struct RamMcu<const SIZE: usize> {
    /// Start address of the memory region
    start: u16,
    ram: [u8; SIZE],
}

impl<const SIZE: usize> RamMcu<SIZE> {
    pub fn new(ram: [u8; SIZE]) -> RamMcu<SIZE> {
        RamMcu { start: 0, ram }
    }

    #[allow(dead_code)]
    pub(crate) fn start_from(start: u16, ram: [u8; SIZE]) -> Self {
        RamMcu { start, ram }
    }

    fn to_index(&self, address: u16) -> usize {
        (address - self.start) as usize
    }
}

// impl super::Mcu trait
impl<const SIZE: usize> Mcu for RamMcu<SIZE> {
    fn read(&mut self, address: u16) -> u8 {
        self.ram[self.to_index(address) & (SIZE - 1)]
    }

    fn peek(&self, address: u16) -> u8 {
        self.ram[self.to_index(address) & (SIZE - 1)]
    }

    fn write(&mut self, address: u16, value: u8, _clock: SystemClock) {
        self.ram[self.to_index(address) & (SIZE - 1)] = value;
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn start_from() {
        let mut mcu = RamMcu::start_from(0x8000, [0; 0x8000]);
        mcu.write(0x8000, 0x12, SystemClock::default());
        assert_eq!(mcu.read(0x8000), 0x12);
        mcu.write(0xfffc, 0x12, SystemClock::default());
        assert_eq!(mcu.read(0xfffc), 0x12);

        let mut mcu = RamMcu::new([0; 0x100]);
        mcu.write(0x80, 0x12, SystemClock::default());
        assert_eq!(mcu.read(0x80), 0x12);
    }

    #[test]
    fn test_to_index() {
        let mut mcu = RamMcu::start_from(0x8000, [0; 0x100]);
        // to_index is private, but we can test it indirectly through read/write
        mcu.write(0x8000, 0xAB, SystemClock::default());
        assert_eq!(mcu.read(0x8000), 0xAB);

        mcu.write(0x80FF, 0xCD, SystemClock::default());
        assert_eq!(mcu.read(0x80FF), 0xCD);
    }
}
