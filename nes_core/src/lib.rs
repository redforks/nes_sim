pub mod bk2;
pub mod bus;
// Shared chunked audio-push routine for the live, web, and capture sinks.
pub mod audio_chunk;
pub(crate) mod cpu;
pub(crate) mod dma_bus;
pub(crate) mod hotpath_cpu;
pub mod ines;

pub mod machine;
pub mod mcu;
pub mod mesen;
pub mod movie;
pub mod nes;
pub mod nes_machine;
pub mod snapshot;
pub mod view;
// Test utilities (private, for tests only)
#[cfg(test)]
mod test_utils;

pub(crate) use cpu::*;
pub use cpu::{Cpu, EmptyPlugin, ExecuteResult, Flag, Plugin};

#[derive(Debug, Default, Clone, Copy)]
pub struct SystemClock(u64);

impl SystemClock {
    #[inline]
    pub(crate) fn inc(self) -> SystemClock {
        SystemClock(self.0.wrapping_add(1))
    }

    /// Rebuilds a clock from a saved cycle count (mapper state restore).
    #[inline]
    pub(crate) fn from_cycles(cycles: u64) -> SystemClock {
        SystemClock(cycles)
    }

    #[inline]
    #[allow(dead_code)]
    pub(crate) fn is_apu_clock(self) -> bool {
        self.is_cpu_clock()
        // self.cpu_clock_phase() == CpuClockPhase::Last
    }

    #[inline]
    pub(crate) fn is_cpu_clock(self) -> bool {
        // self.0.is_multiple_of(SYSTEM_CYCLES_PER_CPU_CYCLE)
        (self.0 % SYSTEM_CYCLES_PER_CPU_CYCLE) == 2
    }

    #[inline]
    pub(crate) fn is_even_cpu_cycle(self) -> bool {
        (self.0 / SYSTEM_CYCLES_PER_CPU_CYCLE).is_multiple_of(2)
    }

    /// DMA get phase. Which CPU-cycle parity carries the get phase is a
    /// power-on coin flip on hardware; this emulator pins get to odd CPU
    /// cycles — the alignment blargg's test ROM tables encode
    /// (cpu_interrupts_v2 4-irq_and_dma, sprdma_and_dmc_dma).
    #[inline]
    pub(crate) fn is_apu_get_clock(self) -> bool {
        !self.is_even_cpu_cycle()
    }

    #[inline]
    pub fn cycles(self) -> u64 {
        self.0
    }
}

pub const SYSTEM_CYCLES_PER_PPU_CYCLE: u64 = 1;
const PPU_CYCLES_PER_CPU_CYCLE: u64 = 3;
pub(crate) const SYSTEM_CYCLES_PER_CPU_CYCLE: u64 =
    SYSTEM_CYCLES_PER_PPU_CYCLE * PPU_CYCLES_PER_CPU_CYCLE;
