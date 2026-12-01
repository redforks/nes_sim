use super::{Cpu, Flag, Register, ValueSource};
use crate::bus::Bus;
use crate::cpu::{Alu, Immediate, Mem, ValueSourceTrait, ValueTargetTrait, ZeroPage};
use crate::mcu::Mcu;
use tinyvec::ArrayVec;

/// Pad a micro-op list to the seven-slot sequence buffer.
const fn seq<const N: usize>(items: [Microcode; N]) -> ArrayVec<[Microcode; 7]> {
    let mut buf = [Microcode::Nop; 7];
    let mut i = 0;
    while i < N {
        buf[i] = items[i];
        i += 1;
    }
    match ArrayVec::try_from_array_len(buf, N) {
        Ok(v) => v,
        Err(_) => panic!(),
    }
}

macro_rules! microcode_arr {
    ($($item:expr),* $(,)?) => {
        seq([$($item),*])
    };
}

const fn zero_page_op(op: Microcode) -> ArrayVec<[Microcode; 7]> {
    microcode_arr!(Microcode::ZeroPage, op)
}

const fn zero_page_x_op(op: Microcode) -> ArrayVec<[Microcode; 7]> {
    microcode_arr!(Microcode::ZeroPage, Microcode::ZeroPageIndexedX, op)
}

const fn zero_page_y_op(op: Microcode) -> ArrayVec<[Microcode; 7]> {
    microcode_arr!(Microcode::ZeroPage, Microcode::ZeroPageIndexedY, op)
}

const fn absolute_op(op: Microcode) -> ArrayVec<[Microcode; 7]> {
    microcode_arr!(Microcode::AbsoluteL, Microcode::AbsoluteH, op)
}

const fn absolute_indexed_x_op(
    op: OpAfterAddressing,
    first_clock: CrossPageBehavior,
) -> ArrayVec<[Microcode; 7]> {
    microcode_arr!(
        Microcode::AbsoluteL,
        Microcode::AbsoluteH,
        Microcode::IndexedXWithOp { op, first_clock }
    )
}

const fn absolute_indexed_y_op(
    op: OpAfterAddressing,
    first_clock: CrossPageBehavior,
) -> ArrayVec<[Microcode; 7]> {
    microcode_arr!(
        Microcode::AbsoluteL,
        Microcode::AbsoluteH,
        Microcode::IndexedYWithOp { op, first_clock }
    )
}

const fn indexed_indirect_op(op: Microcode) -> ArrayVec<[Microcode; 7]> {
    microcode_arr!(
        Microcode::ZeroPage,
        Microcode::ZeroPageIndexedX,
        Microcode::IndexedL(ValueSource::ZeroPage),
        Microcode::IndexedH(ValueSource::ZeroPage),
        op
    )
}

const fn indirect_indexed_op(
    op: OpAfterAddressing,
    first_clock: CrossPageBehavior,
) -> ArrayVec<[Microcode; 7]> {
    microcode_arr!(
        Microcode::ZeroPage,
        Microcode::IndexedL(ValueSource::ZeroPage),
        Microcode::IndexedH(ValueSource::ZeroPage),
        Microcode::IndexedYWithOp { op, first_clock }
    )
}

const fn zero_page_rmw_op(op: Microcode) -> ArrayVec<[Microcode; 7]> {
    microcode_arr!(
        Microcode::ZeroPage,
        Microcode::LoadIntoAlu(ValueSource::ZeroPage),
        Microcode::StoreAlu(ValueSource::ZeroPage),
        op
    )
}

const fn zero_page_x_rmw_op(op: Microcode) -> ArrayVec<[Microcode; 7]> {
    microcode_arr!(
        Microcode::ZeroPage,
        Microcode::ZeroPageIndexedX,
        Microcode::LoadIntoAlu(ValueSource::ZeroPage),
        Microcode::StoreAlu(ValueSource::ZeroPage),
        op
    )
}

const fn absolute_rmw_op(op: Microcode) -> ArrayVec<[Microcode; 7]> {
    microcode_arr!(
        Microcode::AbsoluteL,
        Microcode::AbsoluteH,
        Microcode::LoadIntoAlu(ValueSource::Mem),
        Microcode::StoreAlu(ValueSource::Mem),
        op
    )
}

const fn absolute_indexed_x_rmw_op(op: Microcode) -> ArrayVec<[Microcode; 7]> {
    microcode_arr!(
        Microcode::AbsoluteL,
        Microcode::AbsoluteH,
        Microcode::IndexedXWithOp {
            op: OpAfterAddressing::LoadIntoAlu,
            first_clock: CrossPageBehavior::FirstClockAlways
        },
        Microcode::LoadIntoAlu(ValueSource::Mem),
        Microcode::StoreAlu(ValueSource::Mem),
        op
    )
}

const fn absolute_indexed_y_rmw_op(op: Microcode) -> ArrayVec<[Microcode; 7]> {
    microcode_arr!(
        Microcode::AbsoluteL,
        Microcode::AbsoluteH,
        Microcode::IndexedYWithOp {
            op: OpAfterAddressing::LoadIntoAlu,
            first_clock: CrossPageBehavior::FirstClockAlways
        },
        Microcode::LoadIntoAlu(ValueSource::Mem),
        Microcode::StoreAlu(ValueSource::Mem),
        op
    )
}

const fn indexed_indirect_rmw_op(op: Microcode) -> ArrayVec<[Microcode; 7]> {
    microcode_arr!(
        Microcode::ZeroPage,
        Microcode::ZeroPageIndexedX,
        Microcode::IndexedL(ValueSource::ZeroPage),
        Microcode::IndexedH(ValueSource::ZeroPage),
        Microcode::LoadIntoAlu(ValueSource::Mem),
        Microcode::StoreAlu(ValueSource::Mem),
        op
    )
}

const fn indirect_indexed_rmw_op(op: Microcode) -> ArrayVec<[Microcode; 7]> {
    microcode_arr!(
        Microcode::ZeroPage,
        Microcode::IndexedL(ValueSource::ZeroPage),
        Microcode::IndexedH(ValueSource::ZeroPage),
        Microcode::IndexedYWithOp {
            op: OpAfterAddressing::LoadIntoAlu,
            first_clock: CrossPageBehavior::FirstClockAlways
        },
        Microcode::LoadIntoAlu(ValueSource::Mem),
        Microcode::StoreAlu(ValueSource::Mem),
        op
    )
}

const fn absolute_indexed_x_store_a() -> ArrayVec<[Microcode; 7]> {
    microcode_arr!(
        Microcode::AbsoluteL,
        Microcode::AbsoluteH,
        Microcode::IndexedXWithOp {
            op: OpAfterAddressing::StoreA,
            first_clock: CrossPageBehavior::FirstClockAlways
        },
        Microcode::StoreR(ValueSource::Mem, Register::A)
    )
}

const fn absolute_indexed_y_store_a() -> ArrayVec<[Microcode; 7]> {
    microcode_arr!(
        Microcode::AbsoluteL,
        Microcode::AbsoluteH,
        Microcode::IndexedYWithOp {
            op: OpAfterAddressing::StoreA,
            first_clock: CrossPageBehavior::FirstClockAlways
        },
        Microcode::StoreR(ValueSource::Mem, Register::A)
    )
}

const fn indirect_indexed_store_a() -> ArrayVec<[Microcode; 7]> {
    microcode_arr!(
        Microcode::ZeroPage,
        Microcode::IndexedL(ValueSource::ZeroPage),
        Microcode::IndexedH(ValueSource::ZeroPage),
        Microcode::IndexedYWithOp {
            op: OpAfterAddressing::StoreA,
            first_clock: CrossPageBehavior::FirstClockAlways
        },
        Microcode::StoreR(ValueSource::Mem, Register::A)
    )
}

/// Eligibility rule of a hijack site. The two sites' hardware semantics
/// differ observably (blargg cpu_interrupts_v2):
///
///   - `LatchedOnly` — the `PushStatus` site consumes the sampler-latched
///     pending edge; newer un-latched rises on the line do not participate
///     and stay eligible for the later vector-decision site.
///   - `NewestVisible` — the vector-fetch site decides on the newest
///     unconsumed assertion, latched or not: an assertion counts iff its
///     newest unconsumed edge had risen by the site's deadline.
///
/// One NMI-hijack site declared by an [`InterruptWindow`]: the micro-op
/// index that performs the check and the Hijack deadline — an /NMI rise at
/// or before `sequence_start + deadline_dots` is eligible there.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct HijackSite {
    pub op_index: u8,
    pub deadline_dots: u8,
}

/// The interrupt recognition window of one interrupt sequence, declared
/// next to its micro-ops (ADR-0006): the sequence's cycle count, whether
/// its final cycle suppresses the standard end-of-instruction interrupt
/// poll, and its NMI-hijack sites with deadlines in dots from sequence
/// start (the cycle executing micro-op 0).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct InterruptWindow {
    #[cfg(any(debug_assertions, test))]
    pub sequence_cycles: u8,
    pub hijack_sites: &'static [HijackSite],
}

pub struct InterruptSequences;

impl InterruptSequences {
    /// Reset entry, one cycle longer than the generic 6502's seven-cycle
    /// sequence: Mesen2 models the NES/2A03 as taking eight CPU cycles after
    /// reset/power-up before the ROM's code runs. That extra cycle is the
    /// boot-alignment phase the APU frame counter and the CPU/APU divide-by-2
    /// phase are measured from; without it `$4017` effects land on the wrong
    /// cycle and the non-`sync_apu` length-counter probes (imported forum
    /// tests, test_apu_2) disagree with cpu_interrupts_v2 `sync_apu`.
    pub const RESET: [Microcode; 8] = [
        Microcode::Nop,
        Microcode::Nop,
        Microcode::Nop,
        Microcode::Nop,
        Microcode::Nop,
        Microcode::Nop,
        Microcode::LoadResetPcL,
        Microcode::LoadResetPcH,
    ];

    /// Hardware interrupt entry, exactly seven CPU cycles: two dead reads
    /// of PC (T1/T2 — the 6502's internal interrupt-sequence setup; the
    /// bus read happens but the fetched byte is discarded), then three
    /// stack pushes and the two vector fetches. Both dead cycles belong
    /// to the sequence itself; the dispatcher only hands back the
    /// sequence's head (T1).
    pub const NMI: [Microcode; 7] = [
        Microcode::FetchOnly, // T1: dead read of PC
        Microcode::FetchOnly, // T2: dead read of PC
        Microcode::PushStack(PushTarget::Pch),
        Microcode::PushStack(PushTarget::Pcl),
        Microcode::PushStatus { break_flag: false },
        Microcode::LoadNmiPcL,
        Microcode::LoadNmiPcH,
    ];

    pub const IRQ: [Microcode; 7] = [
        Microcode::FetchOnly, // T1: dead read of PC
        Microcode::FetchOnly, // T2: dead read of PC
        Microcode::PushStack(PushTarget::Pch),
        Microcode::PushStack(PushTarget::Pcl),
        Microcode::PushStatus { break_flag: false },
        Microcode::LoadIrqPcL,
        Microcode::LoadIrqPcH,
    ];

    pub const BRK: ArrayVec<[Microcode; 7]> = microcode_arr![
        Microcode::SkipImmediate,
        Microcode::PushStack(PushTarget::Pch),
        Microcode::PushStack(PushTarget::Pcl),
        Microcode::PushStatus { break_flag: true },
        Microcode::LoadIrqPcL,
        Microcode::LoadIrqPcH
    ];

    /// Interrupt recognition windows (ADR-0006), declared next to the
    /// sequences they schedule. Deadlines are dots from sequence start —
    /// the cycle executing micro-op 0 — and values are captured from
    /// blargg-green behavior (cpu_interrupts_v2):
    /// - the vector-fetch site's cutoff is the hardware decision boundary
    ///   (`site_tick − lag`, lags 5/7 pinned by blargg tests 2 and 3);
    /// - the PushStatus site consumes sampler-latched edges only: a rise
    ///   is latched strictly before the take tick iff it rose by
    ///   `site_tick − 5` (2-dot sample lag plus one full cycle, see
    ///   `NmiDetector` sampling).
    pub const NMI_WINDOW: InterruptWindow = InterruptWindow {
        #[cfg(any(debug_assertions, test))]
        sequence_cycles: 7,
        hijack_sites: &[],
    };
    pub const IRQ_WINDOW: InterruptWindow = InterruptWindow {
        #[cfg(any(debug_assertions, test))]
        sequence_cycles: 7,
        hijack_sites: &[
            HijackSite {
                op_index: 4,
                deadline_dots: 7,
            },
            HijackSite {
                op_index: 5,
                deadline_dots: 10,
            },
        ],
    };
    pub const BRK_WINDOW: InterruptWindow = InterruptWindow {
        #[cfg(any(debug_assertions, test))]
        sequence_cycles: 6,
        hijack_sites: &[
            HijackSite {
                op_index: 3,
                deadline_dots: 4,
            },
            HijackSite {
                op_index: 4,
                deadline_dots: 5,
            },
        ],
    };
    pub const RESET_WINDOW: InterruptWindow = InterruptWindow {
        #[cfg(any(debug_assertions, test))]
        sequence_cycles: 8,
        hijack_sites: &[],
    };

    /// The recognition window declared for a fetched opcode's sequence —
    /// only BRK is an interrupt sequence in the opcode table.
    pub const fn window_for_opcode(op: u8) -> Option<&'static InterruptWindow> {
        if op == opcode::BRK {
            Some(&Self::BRK_WINDOW)
        } else {
            None
        }
    }
}

pub(crate) const fn build_opcode_table() -> [ArrayVec<[Microcode; 7]>; 256] {
    use super::Flag::*;
    use AOrMemory::*;
    use Microcode::*;
    use Register::*;
    use opcode::*;

    let mut r = [ArrayVec::from_array_empty([Microcode::Cold(ColdMicrocode::Kill); 7]); 256];
    r[AND_IMMEDIATE as usize] = microcode_arr!(ImmediateWithOp(ImmediateOp::And));
    r[AND_ZERO_PAGE as usize] = zero_page_op(And(ValueSource::ZeroPage));
    r[AND_ZERO_PAGE_X as usize] = zero_page_x_op(And(ValueSource::ZeroPage));
    r[AND_ABSOLUTE as usize] = absolute_op(And(ValueSource::Mem));
    r[AND_ABSOLUTE_INDEXED_X as usize] = absolute_indexed_x_op(
        OpAfterAddressing::And(ValueSource::Mem),
        CrossPageBehavior::FirstClock,
    );
    r[AND_ABSOLUTE_INDEXED_Y as usize] = absolute_indexed_y_op(
        OpAfterAddressing::And(ValueSource::Mem),
        CrossPageBehavior::FirstClock,
    );
    r[AND_INDEXED_INDIRECT as usize] = indexed_indirect_op(And(ValueSource::Mem));
    r[AND_INDIRECT_INDEXED as usize] = indirect_indexed_op(
        OpAfterAddressing::And(ValueSource::Mem),
        CrossPageBehavior::FirstClock,
    );
    r[LDA_IMMEDIATE as usize] = microcode_arr!(LoadR(ValueSource::Immediate, Register::A));
    r[LDA_ZERO_PAGE as usize] = zero_page_op(LoadR(ValueSource::ZeroPage, A));
    r[LDA_ZERO_PAGE_X as usize] = zero_page_x_op(LoadR(ValueSource::ZeroPage, A));
    r[LDA_ABSOLUTE as usize] = absolute_op(LoadR(ValueSource::Mem, A));
    r[LDA_ABSOLUTE_INDEXED_X as usize] =
        absolute_indexed_x_op(OpAfterAddressing::LoadIntoA, CrossPageBehavior::FirstClock);
    r[LDA_ABSOLUTE_INDEXED_Y as usize] =
        absolute_indexed_y_op(OpAfterAddressing::LoadIntoA, CrossPageBehavior::FirstClock);
    r[LDA_INDIRECT_INDEXED as usize] = indexed_indirect_op(LoadR(ValueSource::Mem, A));
    r[LDA_INDIRECT_INDEXED_Y as usize] =
        indirect_indexed_op(OpAfterAddressing::LoadIntoA, CrossPageBehavior::FirstClock);
    r[LDX_IMMEDIATE as usize] = microcode_arr!(LoadR(ValueSource::Immediate, Register::X));
    r[LDX_ZERO_PAGE as usize] = zero_page_op(LoadR(ValueSource::ZeroPage, X));
    r[LDX_ZERO_PAGE_Y as usize] = zero_page_y_op(LoadR(ValueSource::ZeroPage, X));
    r[LDX_ABSOLUTE as usize] = absolute_op(LoadR(ValueSource::Mem, X));
    r[LDX_ABSOLUTE_INDEXED_Y as usize] =
        absolute_indexed_y_op(OpAfterAddressing::LoadIntoX, CrossPageBehavior::FirstClock);
    r[LDY_IMMEDIATE as usize] = microcode_arr!(LoadR(ValueSource::Immediate, Register::Y));
    r[LDY_ZERO_PAGE as usize] = zero_page_op(LoadR(ValueSource::ZeroPage, Y));
    r[LDY_ZERO_PAGE_X as usize] = zero_page_x_op(LoadR(ValueSource::ZeroPage, Y));
    r[LDY_ABSOLUTE as usize] = absolute_op(LoadR(ValueSource::Mem, Y));
    r[LDY_ABSOLUTE_INDEXED_X as usize] =
        absolute_indexed_x_op(OpAfterAddressing::LoadIntoY, CrossPageBehavior::FirstClock);
    r[STA_ZERO_PAGE as usize] = zero_page_op(StoreR(ValueSource::ZeroPage, A));
    r[STA_ZERO_PAGE_X as usize] = zero_page_x_op(StoreR(ValueSource::ZeroPage, A));
    r[STA_ABSOLUTE as usize] = absolute_op(StoreR(ValueSource::Mem, A));
    r[STA_ABSOLUTE_INDEXED_X as usize] = absolute_indexed_x_store_a();
    r[STA_ABSOLUTE_INDEXED_Y as usize] = absolute_indexed_y_store_a();
    r[STA_INDEXED_INDIRECT as usize] = indexed_indirect_op(StoreR(ValueSource::Mem, A));
    r[STA_INDIRECT_INDEXED_Y as usize] = indirect_indexed_store_a();
    r[STX_ZERO_PAGE as usize] = zero_page_op(StoreR(ValueSource::ZeroPage, X));
    r[STX_ZERO_PAGE_Y as usize] = zero_page_y_op(StoreR(ValueSource::ZeroPage, X));
    r[STX_ABSOLUTE as usize] = absolute_op(StoreR(ValueSource::Mem, X));
    r[STY_ZERO_PAGE as usize] = zero_page_op(StoreR(ValueSource::ZeroPage, Y));
    r[STY_ZERO_PAGE_X as usize] = zero_page_x_op(StoreR(ValueSource::ZeroPage, Y));
    r[STY_ABSOLUTE as usize] = absolute_op(StoreR(ValueSource::Mem, Y));
    r[BIT_ZERO_PAGE as usize] = zero_page_op(Bit(ValueSource::ZeroPage));
    r[BIT_ABSOLUTE as usize] = absolute_op(Bit(ValueSource::Mem));
    r[ADC_IMMEDIATE as usize] = microcode_arr!(ImmediateWithOp(ImmediateOp::Adc));
    r[ADC_ZERO_PAGE as usize] = zero_page_op(Adc(ValueSource::ZeroPage));
    r[ADC_ZERO_PAGE_X as usize] = zero_page_x_op(Adc(ValueSource::ZeroPage));
    r[ADC_ABSOLUTE as usize] = absolute_op(Adc(ValueSource::Mem));
    r[ADC_ABSOLUTE_INDEXED_X as usize] =
        absolute_indexed_x_op(OpAfterAddressing::Adc, CrossPageBehavior::FirstClock);
    r[ADC_ABSOLUTE_INDEXED_Y as usize] =
        absolute_indexed_y_op(OpAfterAddressing::Adc, CrossPageBehavior::FirstClock);
    r[ADC_INDEXED_INDIRECT as usize] = indexed_indirect_op(Adc(ValueSource::Mem));
    r[ADC_INDIRECT_INDEXED as usize] =
        indirect_indexed_op(OpAfterAddressing::Adc, CrossPageBehavior::FirstClock);
    r[ASL_ACCUMULATOR as usize] = microcode_arr!(Asl(Accumulator, ValueSource::Mem));
    r[ASL_ZERO_PAGE as usize] = zero_page_rmw_op(Asl(Memory, ValueSource::ZeroPage));
    r[ASL_ZERO_PAGE_X as usize] = zero_page_x_rmw_op(Asl(Memory, ValueSource::ZeroPage));
    r[ASL_ABSOLUTE as usize] = absolute_rmw_op(Asl(Memory, ValueSource::Mem));
    r[ASL_ABSOLUTE_INDEXED_X as usize] = absolute_indexed_x_rmw_op(Asl(Memory, ValueSource::Mem));
    r[LSR_ACCUMULATOR as usize] = microcode_arr!(Lsr(Accumulator, ValueSource::Mem));
    r[LSR_ZERO_PAGE as usize] = zero_page_rmw_op(Lsr(Memory, ValueSource::ZeroPage));
    r[LSR_ZERO_PAGE_X as usize] = zero_page_x_rmw_op(Lsr(Memory, ValueSource::ZeroPage));
    r[LSR_ABSOLUTE as usize] = absolute_rmw_op(Lsr(Memory, ValueSource::Mem));
    r[LSR_ABSOLUTE_INDEXED_X as usize] = absolute_indexed_x_rmw_op(Lsr(Memory, ValueSource::Mem));
    r[ROL_ACCUMULATOR as usize] = microcode_arr!(Rol(Accumulator, ValueSource::Mem));
    r[ROL_ZERO_PAGE as usize] = zero_page_rmw_op(Rol(Memory, ValueSource::ZeroPage));
    r[ROL_ZERO_PAGE_X as usize] = zero_page_x_rmw_op(Rol(Memory, ValueSource::ZeroPage));
    r[ROL_ABSOLUTE as usize] = absolute_rmw_op(Rol(Memory, ValueSource::Mem));
    r[ROL_ABSOLUTE_INDEXED_X as usize] = absolute_indexed_x_rmw_op(Rol(Memory, ValueSource::Mem));
    r[ROR_ACCUMULATOR as usize] = microcode_arr!(Ror(Accumulator, ValueSource::Mem));
    r[ROR_ZERO_PAGE as usize] = zero_page_rmw_op(Ror(Memory, ValueSource::ZeroPage));
    r[ROR_ZERO_PAGE_X as usize] = zero_page_x_rmw_op(Ror(Memory, ValueSource::ZeroPage));
    r[ROR_ABSOLUTE as usize] = absolute_rmw_op(Ror(Memory, ValueSource::Mem));
    r[ROR_ABSOLUTE_INDEXED_X as usize] = absolute_indexed_x_rmw_op(Ror(Memory, ValueSource::Mem));
    r[BCC as usize] = microcode_arr!(BranchRelative(BranchTest::IfCarryClear));
    r[BCS as usize] = microcode_arr!(BranchRelative(BranchTest::IfCarrySet));
    r[BEQ as usize] = microcode_arr!(BranchRelative(BranchTest::IfZeroSet));
    r[BMI as usize] = microcode_arr!(BranchRelative(BranchTest::IfNegativeSet));
    r[BNE as usize] = microcode_arr!(BranchRelative(BranchTest::IfZeroClear));
    r[BPL as usize] = microcode_arr!(BranchRelative(BranchTest::IfNegativeClear));
    r[BVC as usize] = microcode_arr!(BranchRelative(BranchTest::IfOverflowClear));
    r[BVS as usize] = microcode_arr!(BranchRelative(BranchTest::IfOverflowSet));
    r[PHA as usize] = microcode_arr!(Nop, PushStack(PushTarget::A));
    r[PLA as usize] = microcode_arr!(Nop, PopStack, UpdateAFromAlu);
    r[PHP as usize] = microcode_arr!(Nop, PushStatus { break_flag: true });
    r[PLP as usize] = microcode_arr!(Nop, DummyStackRead, Plp);
    r[JMP_ABSOLUTE as usize] = microcode_arr!(AbsoluteL, LoadPcAbsoluteH);
    // The indirect JMP pointer is a program-chosen address, not an
    // addressing-mode guarantee, so it keeps the generic pointer read.
    r[JMP_INDIRECT as usize] = microcode_arr!(
        AbsoluteL,
        AbsoluteH,
        IndexedL(ValueSource::Mem),
        IndexedHAndJump
    );
    r[JSR as usize] = microcode_arr!(
        AbsoluteL,
        Nop,
        PushStack(PushTarget::Pch),
        PushStack(PushTarget::Pcl),
        LoadPcAbsoluteH
    );
    r[RTS as usize] = microcode_arr!(SkipImmediate, DummyStackRead, PopPcL, PopPcH, IncPc);
    r[RTI as usize] = microcode_arr!(SkipImmediate, DummyStackRead, Plp, PopPcL, PopPcH);
    r[CLC as usize] = microcode_arr!(ClearFlag(Carry));
    r[SEC as usize] = microcode_arr!(SetFlag(Carry));
    r[CLD as usize] = microcode_arr!(ClearFlag(Decimal));
    r[SED as usize] = microcode_arr!(SetFlag(Decimal));
    r[CLI as usize] = microcode_arr!(ClearFlag(InterruptDisabled));
    r[SEI as usize] = microcode_arr!(SetFlag(InterruptDisabled));
    r[CLV as usize] = microcode_arr!(ClearFlag(Overflow));
    r[NOP as usize] = microcode_arr!(Nop);
    r[NOP1 as usize] = microcode_arr!(Nop);
    r[NOP2 as usize] = microcode_arr!(Nop);
    r[NOP3 as usize] = microcode_arr!(Nop);
    r[NOP4 as usize] = microcode_arr!(Nop);
    r[NOP5 as usize] = microcode_arr!(Nop);
    r[NOP6 as usize] = microcode_arr!(Nop);
    r[NOP_IMMEDIATE1 as usize] = microcode_arr!(SkipImmediate);
    r[NOP_IMMEDIATE2 as usize] = microcode_arr!(SkipImmediate);
    r[NOP_IMMEDIATE3 as usize] = microcode_arr!(SkipImmediate);
    r[NOP_IMMEDIATE4 as usize] = microcode_arr!(SkipImmediate);
    r[NOP_IMMEDIATE5 as usize] = microcode_arr!(SkipImmediate);
    r[NOP_ZERO_PAGE1 as usize] = microcode_arr!(
        Microcode::ZeroPage,
        Microcode::LoadIntoAlu(ValueSource::ZeroPage)
    );
    r[NOP_ZERO_PAGE2 as usize] = microcode_arr!(
        Microcode::ZeroPage,
        Microcode::LoadIntoAlu(ValueSource::ZeroPage)
    );
    r[NOP_ZERO_PAGE3 as usize] = microcode_arr!(
        Microcode::ZeroPage,
        Microcode::LoadIntoAlu(ValueSource::ZeroPage)
    );
    r[NOP_ZERO_PAGE_X1 as usize] = zero_page_x_op(Microcode::LoadIntoAlu(ValueSource::ZeroPage));
    r[NOP_ZERO_PAGE_X2 as usize] = zero_page_x_op(Microcode::LoadIntoAlu(ValueSource::ZeroPage));
    r[NOP_ZERO_PAGE_X3 as usize] = zero_page_x_op(Microcode::LoadIntoAlu(ValueSource::ZeroPage));
    r[NOP_ZERO_PAGE_X4 as usize] = zero_page_x_op(Microcode::LoadIntoAlu(ValueSource::ZeroPage));
    r[NOP_ZERO_PAGE_X5 as usize] = zero_page_x_op(Microcode::LoadIntoAlu(ValueSource::ZeroPage));
    r[NOP_ZERO_PAGE_X6 as usize] = zero_page_x_op(Microcode::LoadIntoAlu(ValueSource::ZeroPage));
    r[NOP_ABSOLUTE as usize] = absolute_op(Microcode::LoadIntoAlu(ValueSource::Mem));
    r[NOP_ABSOLUTE_INDEXED_X1 as usize] =
        absolute_indexed_x_op(OpAfterAddressing::Nop, CrossPageBehavior::FirstClock);
    r[NOP_ABSOLUTE_INDEXED_X2 as usize] =
        absolute_indexed_x_op(OpAfterAddressing::Nop, CrossPageBehavior::FirstClock);
    r[NOP_ABSOLUTE_INDEXED_X3 as usize] =
        absolute_indexed_x_op(OpAfterAddressing::Nop, CrossPageBehavior::FirstClock);
    r[NOP_ABSOLUTE_INDEXED_X4 as usize] =
        absolute_indexed_x_op(OpAfterAddressing::Nop, CrossPageBehavior::FirstClock);
    r[NOP_ABSOLUTE_INDEXED_X5 as usize] =
        absolute_indexed_x_op(OpAfterAddressing::Nop, CrossPageBehavior::FirstClock);
    r[NOP_ABSOLUTE_INDEXED_X6 as usize] =
        absolute_indexed_x_op(OpAfterAddressing::Nop, CrossPageBehavior::FirstClock);
    r[KIL1 as usize] = microcode_arr!(Cold(ColdMicrocode::Kill));
    r[KIL2 as usize] = microcode_arr!(Cold(ColdMicrocode::Kill));
    r[KIL3 as usize] = microcode_arr!(Cold(ColdMicrocode::Kill));
    r[KIL4 as usize] = microcode_arr!(Cold(ColdMicrocode::Kill));
    r[KIL5 as usize] = microcode_arr!(Cold(ColdMicrocode::Kill));
    r[KIL6 as usize] = microcode_arr!(Cold(ColdMicrocode::Kill));
    r[KIL7 as usize] = microcode_arr!(Cold(ColdMicrocode::Kill));
    r[KIL8 as usize] = microcode_arr!(Cold(ColdMicrocode::Kill));
    r[KIL9 as usize] = microcode_arr!(Cold(ColdMicrocode::Kill));
    r[KIL10 as usize] = microcode_arr!(Cold(ColdMicrocode::Kill));
    r[KIL11 as usize] = microcode_arr!(Cold(ColdMicrocode::Kill));
    r[KIL12 as usize] = microcode_arr!(Cold(ColdMicrocode::Kill));
    r[BRK as usize] = InterruptSequences::BRK;
    r[SBC_IMMEDIATE as usize] = microcode_arr!(ImmediateWithOp(ImmediateOp::Sbc));
    r[USBC as usize] = microcode_arr!(ImmediateWithOp(ImmediateOp::Sbc));
    r[SBC_ZERO_PAGE as usize] = microcode_arr!(ZeroPage, Sbc(ValueSource::ZeroPage));
    r[SBC_ZERO_PAGE_X as usize] = zero_page_x_op(Sbc(ValueSource::ZeroPage));
    r[SBC_ABSOLUTE as usize] = absolute_op(Sbc(ValueSource::Mem));
    r[SBC_ABSOLUTE_INDEXED_X as usize] = microcode_arr!(
        AbsoluteL,
        AbsoluteH,
        IndexedXWithOp {
            op: OpAfterAddressing::Sbc,
            first_clock: CrossPageBehavior::FirstClock
        }
    );
    r[SBC_ABSOLUTE_INDEXED_Y as usize] = microcode_arr!(
        AbsoluteL,
        AbsoluteH,
        IndexedYWithOp {
            op: OpAfterAddressing::Sbc,
            first_clock: CrossPageBehavior::FirstClock
        }
    );
    r[SBC_INDEXED_INDIRECT as usize] = indexed_indirect_op(Sbc(ValueSource::Mem));
    r[SBC_INDIRECT_INDEXED as usize] =
        indirect_indexed_op(OpAfterAddressing::Sbc, CrossPageBehavior::FirstClock);
    r[CMP_IMMEDIATE as usize] = microcode_arr!(ImmediateWithOp(ImmediateOp::Cmp));
    r[CMP_ZERO_PAGE as usize] = microcode_arr!(ZeroPage, Cmp(ValueSource::ZeroPage));
    r[CMP_ZERO_PAGE_X as usize] = zero_page_x_op(Cmp(ValueSource::ZeroPage));
    r[CMP_ABSOLUTE as usize] = absolute_op(Cmp(ValueSource::Mem));
    r[CMP_ABSOLUTE_INDEXED_X as usize] = microcode_arr!(
        AbsoluteL,
        AbsoluteH,
        IndexedXWithOp {
            op: OpAfterAddressing::Cmp,
            first_clock: CrossPageBehavior::FirstClock
        }
    );
    r[CMP_ABSOLUTE_INDEXED_Y as usize] = microcode_arr!(
        AbsoluteL,
        AbsoluteH,
        IndexedYWithOp {
            op: OpAfterAddressing::Cmp,
            first_clock: CrossPageBehavior::FirstClock
        }
    );
    r[CMP_INDEXED_INDIRECT as usize] = microcode_arr!(
        ZeroPage,
        ZeroPageIndexedX,
        IndexedL(ValueSource::ZeroPage),
        IndexedH(ValueSource::ZeroPage),
        Cmp(ValueSource::Mem)
    );
    r[CMP_INDIRECT_INDEXED as usize] =
        indirect_indexed_op(OpAfterAddressing::Cmp, CrossPageBehavior::FirstClock);
    r[CPX_IMMEDIATE as usize] = microcode_arr!(ImmediateWithOp(ImmediateOp::Cpx));
    r[CPX_ZERO_PAGE as usize] = microcode_arr!(ZeroPage, Cpx(ValueSource::ZeroPage));
    r[CPX_ABSOLUTE as usize] = absolute_op(Cpx(ValueSource::Mem));
    r[CPY_IMMEDIATE as usize] = microcode_arr!(ImmediateWithOp(ImmediateOp::Cpy));
    r[CPY_ZERO_PAGE as usize] = microcode_arr!(ZeroPage, Cpy(ValueSource::ZeroPage));
    r[CPY_ABSOLUTE as usize] = absolute_op(Cpy(ValueSource::Mem));
    r[TAX as usize] = microcode_arr!(Transfer(TransferDirection::AtoX));
    r[TXA as usize] = microcode_arr!(Transfer(TransferDirection::XtoA));
    r[TAY as usize] = microcode_arr!(Transfer(TransferDirection::AtoY));
    r[TYA as usize] = microcode_arr!(Transfer(TransferDirection::YtoA));
    r[TSX as usize] = microcode_arr!(Transfer(TransferDirection::SPtoX));
    r[TXS as usize] = microcode_arr!(Transfer(TransferDirection::XtoSP));
    r[INX as usize] = microcode_arr!(IncDec(IncDecTarget::IncrementX, ValueSource::Mem));
    r[INY as usize] = microcode_arr!(IncDec(IncDecTarget::IncrementY, ValueSource::Mem));
    r[DEX as usize] = microcode_arr!(IncDec(IncDecTarget::DecrementX, ValueSource::Mem));
    r[DEY as usize] = microcode_arr!(IncDec(IncDecTarget::DecrementY, ValueSource::Mem));
    r[ORA_IMMEDIATE as usize] = microcode_arr!(ImmediateWithOp(ImmediateOp::Ora));
    r[ORA_ZERO_PAGE as usize] = microcode_arr!(ZeroPage, Ora(ValueSource::ZeroPage));
    r[ORA_ZERO_PAGE_X as usize] = zero_page_x_op(Ora(ValueSource::ZeroPage));
    r[ORA_ABSOLUTE as usize] = absolute_op(Ora(ValueSource::Mem));
    r[ORA_ABSOLUTE_INDEXED_X as usize] = microcode_arr!(
        AbsoluteL,
        AbsoluteH,
        IndexedXWithOp {
            op: OpAfterAddressing::Ora,
            first_clock: CrossPageBehavior::FirstClock
        }
    );
    r[ORA_ABSOLUTE_INDEXED_Y as usize] = microcode_arr!(
        AbsoluteL,
        AbsoluteH,
        IndexedYWithOp {
            op: OpAfterAddressing::Ora,
            first_clock: CrossPageBehavior::FirstClock
        }
    );
    r[ORA_INDEXED_INDIRECT as usize] = indexed_indirect_op(Ora(ValueSource::Mem));
    r[ORA_INDIRECT_INDEXED as usize] =
        indirect_indexed_op(OpAfterAddressing::Ora, CrossPageBehavior::FirstClock);
    r[EOR_IMMEDIATE as usize] = microcode_arr!(ImmediateWithOp(ImmediateOp::Eor));
    r[EOR_ZERO_PAGE as usize] = microcode_arr!(ZeroPage, Eor(ValueSource::ZeroPage));
    r[EOR_ZERO_PAGE_X as usize] = zero_page_x_op(Eor(ValueSource::ZeroPage));
    r[EOR_ABSOLUTE as usize] = absolute_op(Eor(ValueSource::Mem));
    r[EOR_ABSOLUTE_INDEXED_X as usize] = microcode_arr!(
        AbsoluteL,
        AbsoluteH,
        IndexedXWithOp {
            op: OpAfterAddressing::Eor,
            first_clock: CrossPageBehavior::FirstClock
        }
    );
    r[EOR_ABSOLUTE_INDEXED_Y as usize] = microcode_arr!(
        AbsoluteL,
        AbsoluteH,
        IndexedYWithOp {
            op: OpAfterAddressing::Eor,
            first_clock: CrossPageBehavior::FirstClock
        }
    );
    r[EOR_INDEXED_INDIRECT as usize] = indexed_indirect_op(Eor(ValueSource::Mem));
    r[EOR_INDIRECT_INDEXED as usize] =
        indirect_indexed_op(OpAfterAddressing::Eor, CrossPageBehavior::FirstClock);
    r[ALR as usize] = microcode_arr!(Cold(ColdMicrocode::AlrImmediate));
    r[ANE as usize] = microcode_arr!(Cold(ColdMicrocode::AneImmediate));
    r[ANC as usize] = microcode_arr!(Cold(ColdMicrocode::AncImmediate));
    r[ANC1 as usize] = microcode_arr!(Cold(ColdMicrocode::AncImmediate));
    r[ANC2 as usize] = microcode_arr!(Cold(ColdMicrocode::AncImmediate));
    r[ARR as usize] = microcode_arr!(Cold(ColdMicrocode::ArrImmediate));
    r[AXS as usize] = microcode_arr!(Cold(ColdMicrocode::AxsImmediate));
    // LAX immediate should be a two-cycle instruction: FetchAndDecode + LaxImmediate
    // Make the immediate microcode a single micro-op (LaxImmediate) so total cycles = 2
    r[LAX_IMMEDIATE as usize] = microcode_arr!(Cold(ColdMicrocode::LaxImmediate));
    r[LAX_ZERO_PAGE as usize] =
        microcode_arr!(ZeroPage, Cold(ColdMicrocode::Lax(ValueSource::ZeroPage)));
    r[LAX_ZERO_PAGE_Y as usize] = zero_page_y_op(Cold(ColdMicrocode::Lax(ValueSource::ZeroPage)));
    r[LAX_ABSOLUTE as usize] = absolute_op(Cold(ColdMicrocode::Lax(ValueSource::Mem)));
    r[LAX_ABSOLUTE_INDEXED_Y as usize] = microcode_arr!(
        AbsoluteL,
        AbsoluteH,
        IndexedYWithOp {
            op: OpAfterAddressing::Lax,
            first_clock: CrossPageBehavior::FirstClock
        }
    );
    r[LAS_ABSOLUTE_INDEXED_Y as usize] = microcode_arr!(
        AbsoluteL,
        AbsoluteH,
        IndexedYWithOp {
            op: OpAfterAddressing::Las,
            first_clock: CrossPageBehavior::FirstClock
        }
    );
    r[LAX_INDEXED_INDIRECT as usize] =
        indexed_indirect_op(Cold(ColdMicrocode::Lax(ValueSource::Mem)));
    r[LAX_INDIRECT_INDEXED as usize] =
        indirect_indexed_op(OpAfterAddressing::Lax, CrossPageBehavior::FirstClock);
    r[SAX_ZERO_PAGE as usize] =
        microcode_arr!(ZeroPage, Cold(ColdMicrocode::Sax(ValueSource::ZeroPage)));
    r[SAX_ZERO_PAGE_Y as usize] = zero_page_y_op(Cold(ColdMicrocode::Sax(ValueSource::ZeroPage)));
    r[SAX_ABSOLUTE as usize] = absolute_op(Cold(ColdMicrocode::Sax(ValueSource::Mem)));
    r[SAX_INDEXED_INDIRECT as usize] =
        indexed_indirect_op(Cold(ColdMicrocode::Sax(ValueSource::Mem)));
    r[DCP_ZERO_PAGE as usize] = zero_page_rmw_op(Cold(ColdMicrocode::Dcp(ValueSource::ZeroPage)));
    r[DCP_ZERO_PAGE_X as usize] =
        zero_page_x_rmw_op(Cold(ColdMicrocode::Dcp(ValueSource::ZeroPage)));
    r[DCP_ABSOLUTE as usize] = absolute_rmw_op(Cold(ColdMicrocode::Dcp(ValueSource::Mem)));
    r[DCP_ABSOLUTE_INDEXED_X as usize] =
        absolute_indexed_x_rmw_op(Cold(ColdMicrocode::Dcp(ValueSource::Mem)));
    r[DCP_ABSOLUTE_INDEXED_Y as usize] =
        absolute_indexed_y_rmw_op(Cold(ColdMicrocode::Dcp(ValueSource::Mem)));
    r[DCP_INDEXED_INDIRECT as usize] =
        indexed_indirect_rmw_op(Cold(ColdMicrocode::Dcp(ValueSource::Mem)));
    r[DCP_INDIRECT_INDEXED as usize] =
        indirect_indexed_rmw_op(Cold(ColdMicrocode::Dcp(ValueSource::Mem)));
    r[DEC_ZERO_PAGE as usize] =
        zero_page_rmw_op(IncDec(IncDecTarget::DecrementAlu, ValueSource::ZeroPage));
    r[DEC_ZERO_PAGE_X as usize] =
        zero_page_x_rmw_op(IncDec(IncDecTarget::DecrementAlu, ValueSource::ZeroPage));
    r[DEC_ABSOLUTE as usize] =
        absolute_rmw_op(IncDec(IncDecTarget::DecrementAlu, ValueSource::Mem));
    r[DEC_ABSOLUTE_INDEXED_X as usize] =
        absolute_indexed_x_rmw_op(IncDec(IncDecTarget::DecrementAlu, ValueSource::Mem));
    r[INC_ZERO_PAGE as usize] =
        zero_page_rmw_op(IncDec(IncDecTarget::IncrementAlu, ValueSource::ZeroPage));
    r[INC_ZERO_PAGE_X as usize] =
        zero_page_x_rmw_op(IncDec(IncDecTarget::IncrementAlu, ValueSource::ZeroPage));
    r[INC_ABSOLUTE as usize] =
        absolute_rmw_op(IncDec(IncDecTarget::IncrementAlu, ValueSource::Mem));
    r[INC_ABSOLUTE_INDEXED_X as usize] =
        absolute_indexed_x_rmw_op(IncDec(IncDecTarget::IncrementAlu, ValueSource::Mem));
    r[ISC_ZERO_PAGE as usize] = zero_page_rmw_op(Cold(ColdMicrocode::Isc(ValueSource::ZeroPage)));
    r[ISC_ZERO_PAGE_X as usize] =
        zero_page_x_rmw_op(Cold(ColdMicrocode::Isc(ValueSource::ZeroPage)));
    r[ISC_ABSOLUTE as usize] = absolute_rmw_op(Cold(ColdMicrocode::Isc(ValueSource::Mem)));
    r[ISC_ABSOLUTE_INDEXED_X as usize] =
        absolute_indexed_x_rmw_op(Cold(ColdMicrocode::Isc(ValueSource::Mem)));
    r[ISC_ABSOLUTE_INDEXED_Y as usize] =
        absolute_indexed_y_rmw_op(Cold(ColdMicrocode::Isc(ValueSource::Mem)));
    r[ISC_INDEXED_INDIRECT as usize] =
        indexed_indirect_rmw_op(Cold(ColdMicrocode::Isc(ValueSource::Mem)));
    r[ISC_INDIRECT_INDEXED as usize] =
        indirect_indexed_rmw_op(Cold(ColdMicrocode::Isc(ValueSource::Mem)));
    r[RRA_ZERO_PAGE as usize] = zero_page_rmw_op(Cold(ColdMicrocode::Rra(ValueSource::ZeroPage)));
    r[RRA_ZERO_PAGE_X as usize] =
        zero_page_x_rmw_op(Cold(ColdMicrocode::Rra(ValueSource::ZeroPage)));
    r[RRA_ABSOLUTE as usize] = absolute_rmw_op(Cold(ColdMicrocode::Rra(ValueSource::Mem)));
    r[RRA_ABSOLUTE_INDEXED_X as usize] =
        absolute_indexed_x_rmw_op(Cold(ColdMicrocode::Rra(ValueSource::Mem)));
    r[RRA_ABSOLUTE_INDEXED_Y as usize] =
        absolute_indexed_y_rmw_op(Cold(ColdMicrocode::Rra(ValueSource::Mem)));
    r[RRA_INDEXED_INDIRECT as usize] =
        indexed_indirect_rmw_op(Cold(ColdMicrocode::Rra(ValueSource::Mem)));
    r[RRA_INDIRECT_INDEXED as usize] =
        indirect_indexed_rmw_op(Cold(ColdMicrocode::Rra(ValueSource::Mem)));
    r[RLA_ZERO_PAGE as usize] = zero_page_rmw_op(Cold(ColdMicrocode::Rla(ValueSource::ZeroPage)));
    r[RLA_ZERO_PAGE_X as usize] =
        zero_page_x_rmw_op(Cold(ColdMicrocode::Rla(ValueSource::ZeroPage)));
    r[RLA_ABSOLUTE as usize] = absolute_rmw_op(Cold(ColdMicrocode::Rla(ValueSource::Mem)));
    r[RLA_ABSOLUTE_INDEXED_X as usize] =
        absolute_indexed_x_rmw_op(Cold(ColdMicrocode::Rla(ValueSource::Mem)));
    r[RLA_ABSOLUTE_INDEXED_Y as usize] =
        absolute_indexed_y_rmw_op(Cold(ColdMicrocode::Rla(ValueSource::Mem)));
    r[RLA_INDEXED_INDIRECT as usize] =
        indexed_indirect_rmw_op(Cold(ColdMicrocode::Rla(ValueSource::Mem)));
    r[RLA_INDIRECT_INDEXED as usize] =
        indirect_indexed_rmw_op(Cold(ColdMicrocode::Rla(ValueSource::Mem)));
    r[SLO_ZERO_PAGE as usize] = zero_page_rmw_op(Cold(ColdMicrocode::Slo(ValueSource::ZeroPage)));
    r[SLO_ZERO_PAGE_X as usize] =
        zero_page_x_rmw_op(Cold(ColdMicrocode::Slo(ValueSource::ZeroPage)));
    r[SLO_ABSOLUTE as usize] = absolute_rmw_op(Cold(ColdMicrocode::Slo(ValueSource::Mem)));
    r[SLO_ABSOLUTE_INDEXED_X as usize] =
        absolute_indexed_x_rmw_op(Cold(ColdMicrocode::Slo(ValueSource::Mem)));
    r[SLO_ABSOLUTE_INDEXED_Y as usize] =
        absolute_indexed_y_rmw_op(Cold(ColdMicrocode::Slo(ValueSource::Mem)));
    r[SLO_INDEXED_INDIRECT as usize] =
        indexed_indirect_rmw_op(Cold(ColdMicrocode::Slo(ValueSource::Mem)));
    r[SLO_INDIRECT_INDEXED as usize] =
        indirect_indexed_rmw_op(Cold(ColdMicrocode::Slo(ValueSource::Mem)));
    r[SRE_ZERO_PAGE as usize] = zero_page_rmw_op(Cold(ColdMicrocode::Sre(ValueSource::ZeroPage)));
    r[SRE_ZERO_PAGE_X as usize] =
        zero_page_x_rmw_op(Cold(ColdMicrocode::Sre(ValueSource::ZeroPage)));
    r[SRE_ABSOLUTE as usize] = absolute_rmw_op(Cold(ColdMicrocode::Sre(ValueSource::Mem)));
    r[SRE_ABSOLUTE_INDEXED_X as usize] =
        absolute_indexed_x_rmw_op(Cold(ColdMicrocode::Sre(ValueSource::Mem)));
    r[SRE_ABSOLUTE_INDEXED_Y as usize] =
        absolute_indexed_y_rmw_op(Cold(ColdMicrocode::Sre(ValueSource::Mem)));
    r[SRE_INDEXED_INDIRECT as usize] =
        indexed_indirect_rmw_op(Cold(ColdMicrocode::Sre(ValueSource::Mem)));
    r[SRE_INDIRECT_INDEXED as usize] =
        indirect_indexed_rmw_op(Cold(ColdMicrocode::Sre(ValueSource::Mem)));
    r[SHX_ABSOLUTE_INDEXED_Y as usize] = microcode_arr!(
        AbsoluteL,
        AbsoluteH,
        IndexedYWithOp {
            op: OpAfterAddressing::Shx,
            first_clock: CrossPageBehavior::FirstClockAlways
        },
        Cold(ColdMicrocode::Shx)
    );
    r[SHA_ABSOLUTE_INDEXED_Y as usize] = microcode_arr!(
        AbsoluteL,
        AbsoluteH,
        IndexedYWithOp {
            op: OpAfterAddressing::Sha,
            first_clock: CrossPageBehavior::FirstClockAlways
        },
        Cold(ColdMicrocode::Sha)
    );
    r[SHY_ABSOLUTE_INDEXED_X as usize] = microcode_arr!(
        AbsoluteL,
        AbsoluteH,
        IndexedXWithOp {
            op: OpAfterAddressing::Shy,
            first_clock: CrossPageBehavior::FirstClockAlways
        },
        Cold(ColdMicrocode::Shy)
    );
    r[TAS_ABSOLUTE_INDEXED_Y as usize] = microcode_arr!(
        AbsoluteL,
        AbsoluteH,
        IndexedYWithOp {
            op: OpAfterAddressing::Tas,
            first_clock: CrossPageBehavior::FirstClockAlways
        },
        Cold(ColdMicrocode::Tas)
    );
    r[SHA_INDIRECT_INDEXED_Y as usize] = microcode_arr!(
        ZeroPage,
        IndexedL(ValueSource::ZeroPage),
        IndexedH(ValueSource::ZeroPage),
        IndexedYWithOp {
            op: OpAfterAddressing::Sha,
            first_clock: CrossPageBehavior::FirstClockAlways
        },
        Cold(ColdMicrocode::Sha)
    );
    r
}

#[derive(Debug, Copy, Clone, PartialEq, Eq)]
pub enum OpAfterAddressing {
    And(ValueSource),
    /// Read byte from address_latch into register A,
    LoadIntoA,
    LoadIntoX,
    LoadIntoY,
    LoadIntoAlu,
    StoreA,
    Ora,
    Eor,
    Lax,
    Las,
    Sbc,
    Adc,
    Cmp,
    Shx,
    Shy,
    Sha,
    Tas,
    Nop,
}

impl OpAfterAddressing {
    const fn to_microcode(self) -> Microcode {
        match self {
            OpAfterAddressing::And(s) => Microcode::And(s),
            OpAfterAddressing::LoadIntoA => Microcode::LoadR(ValueSource::Mem, Register::A),
            OpAfterAddressing::LoadIntoX => Microcode::LoadR(ValueSource::Mem, Register::X),
            OpAfterAddressing::LoadIntoY => Microcode::LoadR(ValueSource::Mem, Register::Y),
            OpAfterAddressing::LoadIntoAlu => Microcode::LoadIntoAlu(ValueSource::Mem),
            OpAfterAddressing::StoreA => Microcode::StoreR(ValueSource::Mem, Register::A),
            OpAfterAddressing::Ora => Microcode::Ora(ValueSource::Mem),
            OpAfterAddressing::Eor => Microcode::Eor(ValueSource::Mem),
            OpAfterAddressing::Lax => Microcode::cold(ColdMicrocode::Lax(ValueSource::Mem)),
            OpAfterAddressing::Las => Microcode::cold(ColdMicrocode::Las),
            OpAfterAddressing::Sbc => Microcode::Sbc(ValueSource::Mem),
            OpAfterAddressing::Adc => Microcode::Adc(ValueSource::Mem),
            OpAfterAddressing::Shx => Microcode::cold(ColdMicrocode::Shx),
            OpAfterAddressing::Shy => Microcode::cold(ColdMicrocode::Shy),
            // Unofficial NOP abs,X: the with-op cycle reads and discards,
            // exactly like every other read op on this path.
            OpAfterAddressing::Nop => Microcode::LoadIntoAlu(ValueSource::Mem),
            OpAfterAddressing::Sha => Microcode::cold(ColdMicrocode::Sha),
            OpAfterAddressing::Tas => Microcode::cold(ColdMicrocode::Tas),
            OpAfterAddressing::Cmp => Microcode::Cmp(ValueSource::Mem),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ImmediateOp {
    Adc,
    And,
    Sbc,
    Cmp,
    Cpx,
    Cpy,
    Ora,
    Eor,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum TransferDirection {
    AtoX,
    XtoA,
    AtoY,
    YtoA,
    SPtoX,
    XtoSP,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum IncDecTarget {
    IncrementX,
    IncrementY,
    DecrementX,
    DecrementY,
    IncrementAlu,
    DecrementAlu,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum AOrMemory {
    Accumulator,
    Memory,
}

#[derive(Debug, Clone, Copy)]
pub enum ShiftRotateOp {
    Asl,
    Lsr,
    Rol,
    Ror,
}

impl ImmediateOp {
    pub fn exec<M: Mcu>(self, cpu: &mut Cpu, bus: &mut Bus<M>) {
        match self {
            ImmediateOp::Adc => cpu.adc::<Alu, _>(bus),
            ImmediateOp::And => cpu.and::<Alu, _>(bus),
            ImmediateOp::Sbc => cpu.sbc::<Alu, _>(bus),
            ImmediateOp::Cmp => cpu.cmp::<Alu, _>(bus),
            ImmediateOp::Cpx => cpu.cpx::<Alu, _>(bus),
            ImmediateOp::Cpy => cpu.cpy::<Alu, _>(bus),
            ImmediateOp::Ora => cpu.ora::<Alu, _>(bus),
            ImmediateOp::Eor => cpu.eor::<Alu, _>(bus),
        }
    }
}

#[derive(Debug, Clone, Copy)]
pub enum CrossPageBehavior {
    /// If not cross paged, will not push the op microcode into cpu
    FirstClock,
    /// No matter cross paged or not, always execute the first clock dummy read
    FirstClockAlways,
}

/// Rarely-used micro-ops (undocumented/illegal opcodes: SHx, LAS, LAX,
/// SAX, RMW combos, immediate combos). Boxed behind `Microcode::Cold`
/// so the hot `Microcode` match stays small.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, strum_macros::Display)]
pub enum ColdMicrocode {
    /// Store SHX result at memory ab
    Shx,
    /// Store SHY result at memory ab
    Shy,
    /// Store SHA result at memory ab
    Sha,
    /// Store TAS result at memory ab
    Tas,
    /// Undocumented ANE/XAA: (A OR CONST) AND X AND oper -> A
    /// Implemented deterministically as A := X & oper
    AneImmediate,
    /// LAX immediate: load immediate into A and X in a single micro-op (two cycles total with Fetch)
    LaxImmediate,
    /// Execute LAS/LAR semantics
    Las,
    AlrImmediate,
    AncImmediate,
    ArrImmediate,
    AxsImmediate,
    /// Fetch a byte from memory, then load it into A and X. The payload is
    /// the read route: the builders pass `ZeroPage` for `$zp`/`$zp,Y` and
    /// `Mem` for absolute, absolute-indexed and pointer-target modes.
    Lax(ValueSource),
    /// The undocumented RMW and `SAX` micro-ops. The payload is the write
    /// route of the modified value: the builders pass `ZeroPage` for `$zp`
    /// modes and `Mem` for absolute, absolute-indexed and pointer-target
    /// modes, so the real write after the read-modify-write takes
    /// `Mcu::write_zero_page` or the generic path accordingly.
    Sax(ValueSource),
    Rla(ValueSource),
    Dcp(ValueSource),
    Isc(ValueSource),
    Rra(ValueSource),
    Slo(ValueSource),
    Sre(ValueSource),
    /// Cpu will trapped infinitely if execute this microcode, used to impl illegal instructions that will lock up the CPU
    /// Only reset can restore the CPU from this state
    #[default]
    Kill,
}

/// Each Microcode instruction executed by the CPU in a single cycle
#[derive(Debug, Clone, Copy, strum_macros::Display)]
pub enum Microcode {
    /// Take a byte from instruction data stream, set cpu abl field
    AbsoluteL,
    /// Set pc to address_latch | absolute << 8
    LoadPcAbsoluteH,
    // addressing microcodes
    /// Take a byte from instruction data stream, set cpu address_bus field by read from memory use zero page addressing
    ZeroPage,
    /// Increment/decrement a register or the ALU latch. The second field is
    /// the write route of the ALU result: the builders pass `ZeroPage` for
    /// `$zp` modes and `Mem` for absolute and pointer-target modes. The
    /// register forms never touch memory and carry `Mem`.
    IncDec(IncDecTarget, ValueSource),
    /// Read offset value from instruction data stream,
    /// If BranchTest is true, pc += offset, push one Noc if not cross page, push two Noc if cross page
    BranchRelative(BranchTest),
    /// Load byte into alu at memory ab, through the payload's route:
    /// `ZeroPage` for `$zp` modes, `Mem` otherwise.
    LoadIntoAlu(ValueSource),
    /// Store cpu alu register into memory at cpu.ab, through the payload's
    /// route: `ZeroPage` for `$zp` modes, `Mem` otherwise.
    StoreAlu(ValueSource),
    /// Load register with value from memory
    LoadR(ValueSource, Register),
    /// Store register value to memory
    StoreR(ValueSource, Register),
    /// Take a byte from instruction data stream, set cpu abh field
    AbsoluteH,
    SkipDetectInterrupt,
    /// Take immediate value from instruction data stream and save into alu, then perform the operation.
    ImmediateWithOp(ImmediateOp),
    IndexedXWithOp {
        op: OpAfterAddressing,
        /// if cross paged, push this Microcode with `first_clock` to be false
        first_clock: CrossPageBehavior,
    },
    /// Fetch a byte from memory, then add to accumulator with carry
    Adc(ValueSource),
    PushStack(PushTarget),
    /// address_latch += Y, doing and operation with register A
    IndexedYWithOp {
        op: OpAfterAddressing,
        /// if cross paged, push this Microcode with `first_clock` to be false
        first_clock: CrossPageBehavior,
    },
    /// True no-op: burns one cycle with no bus activity. Covers implied-op
    /// padding, stack-op padding, JSR cycle 3, the taken-branch fixup
    /// cycle, and the interrupt/RESET dead cycles. Historically a dummy
    /// PC fetch; now a real Nop, so it classifies as `Internal` and saves
    /// the memory operation.
    Nop,
    /// Stack-page dummy read at $0100 | SP (the RTS/RTI/PLP pre-increment
    /// cycle): hardware reads and discards without changing SP.
    DummyStackRead,
    /// Pop low byte of PC from stack
    PopPcL,
    /// Pop high byte of PC from stack
    PopPcH,
    /// Read immediate value from instruction data stream, but do not use it
    SkipImmediate,
    IncPc,
    Transfer(TransferDirection),
    /// Impl ZeroPageIndexedX addressing, work after ZeroPage, set abl = (abl + x) % 256, set abh = 00
    ZeroPageIndexedX,
    ZeroPageIndexedY,
    /// Load the low byte of the address latch through the payload's route:
    /// `ZeroPage` reads the `(zp,X)`/`(zp),Y` pointer through
    /// `Mcu::read_zero_page`; `Mem` reads it through the generic path, which
    /// is what `JMP ($xxxx)` needs (its pointer is a program-chosen absolute
    /// address with no zero-page guarantee).
    IndexedL(ValueSource),
    /// Shift/rotate one byte. The first field selects the accumulator (no
    /// bus access) or memory at the address latch. The second is the write
    /// route of the result: the builders pass `ZeroPage` for `$zp`/`$zp,X`
    /// and `Mem` for absolute and pointer-target modes; the accumulator
    /// form carries `Mem` because it never reaches memory.
    Lsr(AOrMemory, ValueSource),
    /// Load the high byte of the address latch, at the incremented (no
    /// carry) low byte, through the payload's route — the same contract as
    /// [`Microcode::IndexedL`].
    IndexedH(ValueSource),
    ClearFlag(Flag),
    /// Shift/rotate one byte. The first field selects the accumulator (no
    /// bus access) or memory at the address latch. The second is the write
    /// route of the result: the builders pass `ZeroPage` for `$zp`/`$zp,X`
    /// and `Mem` for absolute and pointer-target modes; the accumulator
    /// form carries `Mem` because it never reaches memory.
    Asl(AOrMemory, ValueSource),
    /// Fetch a byte from memory, then or with accumulator
    Ora(ValueSource),
    /// Fetch a byte from memory, then subtract with carry from accumulator
    Sbc(ValueSource),
    /// Set register A to alu
    UpdateAFromAlu,
    /// pop stack into alu
    PopStack,
    /// Taken-branch page-cross fixup cycle: hardware re-reads the
    /// (old PCH | new PBL) address while fixing the high byte.
    DummyReadAt(u16),
    /// Fetch a byte from memory, then compare with accumulator
    Cmp(ValueSource),
    /// Shift/rotate one byte. The first field selects the accumulator (no
    /// bus access) or memory at the address latch. The second is the write
    /// route of the result: the builders pass `ZeroPage` for `$zp`/`$zp,X`
    /// and `Mem` for absolute and pointer-target modes; the accumulator
    /// form carries `Mem` because it never reaches memory.
    Rol(AOrMemory, ValueSource),
    SetFlag(Flag),
    /// Fetch a byte from memory, then and with accumulator
    And(ValueSource),
    /// Fetch a byte from memory, then xor with accumulator
    Eor(ValueSource),
    /// `JMP ($xxxx)`: load the address latch through the pointer's high
    /// byte and jump to it. Both pointer bytes use the `Mem` route by
    /// design — the pointer is a program-chosen absolute address, not an
    /// addressing-mode guarantee, so a legal `JMP ($00FF)` must not be
    /// re-routed through the zero-page fast path.
    IndexedHAndJump,
    /// Shift/rotate one byte. The first field selects the accumulator (no
    /// bus access) or memory at the address latch. The second is the write
    /// route of the result: the builders pass `ZeroPage` for `$zp`/`$zp,X`
    /// and `Mem` for absolute and pointer-target modes; the accumulator
    /// form carries `Mem` because it never reaches memory.
    Ror(AOrMemory, ValueSource),
    /// Fetch byte at the pc address, but do nothing, pc not increase
    FetchOnly,
    /// Pop cpu status register from stack, used to return from interrupt handler, and PLP
    Plp,
    LoadNmiPcH,
    LoadNmiPcL,
    /// Push cpu status register into stack. When executed inside an
    /// interrupt sequence whose window declares a LatchedOnly hijack site
    /// at this index, the NMI-hijack check runs before the push (see
    /// `Cpu::push_status`).
    PushStatus {
        /// break flag of status to set
        break_flag: bool,
    },
    /// Test bits in accumulator against ALU value
    Bit(ValueSource),
    /// Fetch a byte from memory, then compare with x register
    Cpx(ValueSource),
    /// Fetch a byte from memory, then compare with y register
    Cpy(ValueSource),
    LoadResetPcL,
    LoadResetPcH,
    /// Fetch the interrupt vector low byte ($FFFE, or $FFFA when an NMI
    /// assertion hijacks the vector; see `Cpu::load_irq_pcl`). The
    /// sequence's window declares this site's hijack deadline.
    LoadIrqPcL,
    LoadIrqPcH,
    // Declaration order follows the measured busy-frame profile
    // (smb + contra + galaxian fixtures, ~3.7M execs): hottest first.
    // `FetchAndDecode` stays head as the entry point (dispatched, never
    // exec-counted); the unobserved tail (`Bit`/`Cpx`/`Cpy`, reset/IRQ
    // vectors, `Cold` box) closes the enum.
    /// Fetch and decode next op code
    FetchAndDecode,
    /// Rarely-used (undocumented) micro-ops, see `ColdMicrocode`.
    Cold(ColdMicrocode),
}

impl Microcode {
    /// Wrap a rarely-used micro-op. Lowercase to match the requested
    /// `Microcode::cold(ColdMicrocode)` construction site.
    #[inline]
    pub const fn cold(c: ColdMicrocode) -> Self {
        Self::Cold(c)
    }
}

impl Default for Microcode {
    #[inline]
    fn default() -> Self {
        Self::Cold(ColdMicrocode::Kill)
    }
}

impl From<ColdMicrocode> for Microcode {
    #[inline]
    fn from(c: ColdMicrocode) -> Self {
        Self::Cold(c)
    }
}

#[derive(Debug, Clone, Copy, Eq, PartialEq)]
#[allow(clippy::enum_variant_names)]
pub enum BranchTest {
    IfCarryClear,
    IfCarrySet,
    IfZeroSet,
    IfZeroClear,
    IfNegativeSet,
    IfNegativeClear,
    IfOverflowSet,
    IfOverflowClear,
}

impl BranchTest {
    fn test(self, cpu: &Cpu) -> bool {
        match self {
            BranchTest::IfCarryClear => !cpu.flag(Flag::Carry),
            BranchTest::IfCarrySet => cpu.flag(Flag::Carry),
            BranchTest::IfZeroSet => cpu.flag(Flag::Zero),
            BranchTest::IfZeroClear => !cpu.flag(Flag::Zero),
            BranchTest::IfNegativeSet => cpu.flag(Flag::Negative),
            BranchTest::IfNegativeClear => !cpu.flag(Flag::Negative),
            BranchTest::IfOverflowSet => cpu.flag(Flag::Overflow),
            BranchTest::IfOverflowClear => !cpu.flag(Flag::Overflow),
        }
    }
}

/// Represents the opcode of a CPU instruction, the first byte of an instruction
///
/// The `Opcode` enum type was removed; these are defined as a module containing
/// module-level constants so callers can continue to use `Opcode::NAME` paths.
pub(crate) mod opcode {
    // Load and Save instructions

    pub const LDA_IMMEDIATE: u8 = 0xA9;
    pub const LDA_ZERO_PAGE: u8 = 0xA5;
    pub const LDA_ZERO_PAGE_X: u8 = 0xB5;
    pub const LDA_ABSOLUTE: u8 = 0xAD;
    pub const LDA_ABSOLUTE_INDEXED_X: u8 = 0xBD;
    pub const LDA_ABSOLUTE_INDEXED_Y: u8 = 0xB9;
    pub const LDA_INDIRECT_INDEXED: u8 = 0xA1;
    pub const LDA_INDIRECT_INDEXED_Y: u8 = 0xB1;

    pub const LDX_IMMEDIATE: u8 = 0xA2;
    pub const LDX_ZERO_PAGE: u8 = 0xA6;
    pub const LDX_ZERO_PAGE_Y: u8 = 0xB6;
    pub const LDX_ABSOLUTE: u8 = 0xAE;
    pub const LDX_ABSOLUTE_INDEXED_Y: u8 = 0xBE;

    pub const LDY_IMMEDIATE: u8 = 0xA0;
    pub const LDY_ZERO_PAGE: u8 = 0xA4;
    pub const LDY_ZERO_PAGE_X: u8 = 0xB4;
    pub const LDY_ABSOLUTE: u8 = 0xAC;
    pub const LDY_ABSOLUTE_INDEXED_X: u8 = 0xBC;

    pub const STA_ZERO_PAGE: u8 = 0x85;
    pub const STA_ZERO_PAGE_X: u8 = 0x95;
    pub const STA_ABSOLUTE: u8 = 0x8D;
    pub const STA_ABSOLUTE_INDEXED_X: u8 = 0x9D;
    pub const STA_ABSOLUTE_INDEXED_Y: u8 = 0x99;
    pub const STA_INDEXED_INDIRECT: u8 = 0x81;
    pub const STA_INDIRECT_INDEXED_Y: u8 = 0x91;

    pub const STX_ZERO_PAGE: u8 = 0x86;
    pub const STX_ZERO_PAGE_Y: u8 = 0x96;
    pub const STX_ABSOLUTE: u8 = 0x8E;

    pub const STY_ZERO_PAGE: u8 = 0x84;
    pub const STY_ZERO_PAGE_X: u8 = 0x94;
    pub const STY_ABSOLUTE: u8 = 0x8C;

    // Arithmetic instructions

    pub const ADC_IMMEDIATE: u8 = 0x69;
    pub const ADC_ZERO_PAGE: u8 = 0x65;
    pub const ADC_ZERO_PAGE_X: u8 = 0x75;
    pub const ADC_ABSOLUTE: u8 = 0x6D;
    pub const ADC_ABSOLUTE_INDEXED_X: u8 = 0x7D;
    pub const ADC_ABSOLUTE_INDEXED_Y: u8 = 0x79;
    pub const ADC_INDEXED_INDIRECT: u8 = 0x61;
    pub const ADC_INDIRECT_INDEXED: u8 = 0x71;

    pub const SBC_IMMEDIATE: u8 = 0xE9;
    pub const SBC_ZERO_PAGE: u8 = 0xE5;
    pub const SBC_ZERO_PAGE_X: u8 = 0xF5;
    pub const SBC_ABSOLUTE: u8 = 0xED;
    pub const SBC_ABSOLUTE_INDEXED_X: u8 = 0xFD;
    pub const SBC_ABSOLUTE_INDEXED_Y: u8 = 0xF9;
    pub const SBC_INDEXED_INDIRECT: u8 = 0xE1;
    pub const SBC_INDIRECT_INDEXED: u8 = 0xF1;

    pub const CMP_IMMEDIATE: u8 = 0xC9;
    pub const CMP_ZERO_PAGE: u8 = 0xC5;
    pub const CMP_ZERO_PAGE_X: u8 = 0xD5;
    pub const CMP_ABSOLUTE: u8 = 0xCD;
    pub const CMP_ABSOLUTE_INDEXED_X: u8 = 0xDD;
    pub const CMP_ABSOLUTE_INDEXED_Y: u8 = 0xD9;
    pub const CMP_INDEXED_INDIRECT: u8 = 0xC1;
    pub const CMP_INDIRECT_INDEXED: u8 = 0xD1;

    pub const CPX_IMMEDIATE: u8 = 0xE0;
    pub const CPX_ZERO_PAGE: u8 = 0xE4;
    pub const CPX_ABSOLUTE: u8 = 0xEC;

    pub const CPY_IMMEDIATE: u8 = 0xC0;
    pub const CPY_ZERO_PAGE: u8 = 0xC4;
    pub const CPY_ABSOLUTE: u8 = 0xCC;

    // Shift and Rotate instructions

    pub const ASL_ACCUMULATOR: u8 = 0x0A;
    pub const ASL_ZERO_PAGE: u8 = 0x06;
    pub const ASL_ZERO_PAGE_X: u8 = 0x16;
    pub const ASL_ABSOLUTE: u8 = 0x0E;
    pub const ASL_ABSOLUTE_INDEXED_X: u8 = 0x1E;

    pub const LSR_ACCUMULATOR: u8 = 0x4A;
    pub const LSR_ZERO_PAGE: u8 = 0x46;
    pub const LSR_ZERO_PAGE_X: u8 = 0x56;
    pub const LSR_ABSOLUTE: u8 = 0x4E;
    pub const LSR_ABSOLUTE_INDEXED_X: u8 = 0x5E;

    pub const ROL_ACCUMULATOR: u8 = 0x2A;
    pub const ROL_ZERO_PAGE: u8 = 0x26;
    pub const ROL_ZERO_PAGE_X: u8 = 0x36;
    pub const ROL_ABSOLUTE: u8 = 0x2E;
    pub const ROL_ABSOLUTE_INDEXED_X: u8 = 0x3E;

    pub const ROR_ACCUMULATOR: u8 = 0x6A;
    pub const ROR_ZERO_PAGE: u8 = 0x66;
    pub const ROR_ZERO_PAGE_X: u8 = 0x76;
    pub const ROR_ABSOLUTE: u8 = 0x6E;
    pub const ROR_ABSOLUTE_INDEXED_X: u8 = 0x7E;

    // Logic instructions

    pub const AND_IMMEDIATE: u8 = 0x29;
    pub const AND_ZERO_PAGE: u8 = 0x25;
    pub const AND_ZERO_PAGE_X: u8 = 0x35;
    pub const AND_ABSOLUTE: u8 = 0x2D;
    pub const AND_ABSOLUTE_INDEXED_X: u8 = 0x3D;
    pub const AND_ABSOLUTE_INDEXED_Y: u8 = 0x39;
    pub const AND_INDEXED_INDIRECT: u8 = 0x21;
    pub const AND_INDIRECT_INDEXED: u8 = 0x31;

    pub const ORA_IMMEDIATE: u8 = 0x09;
    pub const ORA_ZERO_PAGE: u8 = 0x05;
    pub const ORA_ZERO_PAGE_X: u8 = 0x15;
    pub const ORA_ABSOLUTE: u8 = 0x0D;
    pub const ORA_ABSOLUTE_INDEXED_X: u8 = 0x1D;
    pub const ORA_ABSOLUTE_INDEXED_Y: u8 = 0x19;
    pub const ORA_INDEXED_INDIRECT: u8 = 0x01;
    pub const ORA_INDIRECT_INDEXED: u8 = 0x11;

    pub const EOR_IMMEDIATE: u8 = 0x49;
    pub const EOR_ZERO_PAGE: u8 = 0x45;
    pub const EOR_ZERO_PAGE_X: u8 = 0x55;
    pub const EOR_ABSOLUTE: u8 = 0x4D;
    pub const EOR_ABSOLUTE_INDEXED_X: u8 = 0x5D;
    pub const EOR_ABSOLUTE_INDEXED_Y: u8 = 0x59;
    pub const EOR_INDEXED_INDIRECT: u8 = 0x41;
    pub const EOR_INDIRECT_INDEXED: u8 = 0x51;

    pub const BIT_ZERO_PAGE: u8 = 0x24;
    pub const BIT_ABSOLUTE: u8 = 0x2C;

    // Branch instructions

    pub const BCC: u8 = 0x90;
    pub const BCS: u8 = 0xB0;
    pub const BNE: u8 = 0xD0;
    pub const BEQ: u8 = 0xF0;
    pub const BPL: u8 = 0x10;
    pub const BMI: u8 = 0x30;
    pub const BVC: u8 = 0x50;
    pub const BVS: u8 = 0x70;

    // Transfer Instructions

    pub const TAX: u8 = 0xAA;
    pub const TXA: u8 = 0x8A;
    pub const TAY: u8 = 0xA8;
    pub const TYA: u8 = 0x98;
    pub const TSX: u8 = 0xBA;
    pub const TXS: u8 = 0x9A;
    pub const INX: u8 = 0xE8;
    pub const INY: u8 = 0xC8;
    pub const DEX: u8 = 0xCA;
    pub const DEY: u8 = 0x88;

    // Stack Instructions

    pub const PHA: u8 = 0x48;
    pub const PLA: u8 = 0x68;
    pub const PHP: u8 = 0x08;
    pub const PLP: u8 = 0x28;

    // Subroutine and Jump Instructions

    pub const JMP_ABSOLUTE: u8 = 0x4C;
    pub const JMP_INDIRECT: u8 = 0x6C;
    pub const JSR: u8 = 0x20;
    pub const RTS: u8 = 0x60;
    pub const RTI: u8 = 0x40;

    // Set and Clear Instructions
    pub const CLC: u8 = 0x18;
    pub const SEC: u8 = 0x38;
    pub const CLD: u8 = 0xD8;
    pub const SED: u8 = 0xF8;
    pub const CLI: u8 = 0x58;
    pub const SEI: u8 = 0x78;
    pub const CLV: u8 = 0xB8;

    // Miscellaneous Instructions
    pub const NOP: u8 = 0xEA;
    pub const BRK: u8 = 0x00;

    // Undocumented/Illegal Instructions

    //   Combined instructions

    pub const ALR: u8 = 0x4B;
    /// Undocumented ANE / XAA immediate
    pub const ANE: u8 = 0x8B;
    pub const ANC1: u8 = 0x0B;
    pub const ANC: u8 = 0x2B;
    pub const ANC2: u8 = 0x2B;
    pub const ARR: u8 = 0x6B;
    pub const AXS: u8 = 0xCB;
    pub const LAX_IMMEDIATE: u8 = 0xAB;

    pub const LAX_ZERO_PAGE: u8 = 0xA7;
    pub const LAX_ZERO_PAGE_Y: u8 = 0xB7;
    pub const LAX_ABSOLUTE: u8 = 0xAF;
    pub const LAX_ABSOLUTE_INDEXED_Y: u8 = 0xBF;
    pub const LAX_INDEXED_INDIRECT: u8 = 0xA3;
    pub const LAX_INDIRECT_INDEXED: u8 = 0xB3;

    pub const LAS_ABSOLUTE_INDEXED_Y: u8 = 0xBB;

    pub const SAX_ZERO_PAGE: u8 = 0x87;
    pub const SAX_ZERO_PAGE_Y: u8 = 0x97;
    pub const SAX_ABSOLUTE: u8 = 0x8F;
    pub const SAX_INDEXED_INDIRECT: u8 = 0x83;

    //   Read-modify-write instructions
    pub const DCP_ZERO_PAGE: u8 = 0xC7;
    pub const DCP_ZERO_PAGE_X: u8 = 0xD7;
    pub const DCP_ABSOLUTE: u8 = 0xCF;
    pub const DCP_ABSOLUTE_INDEXED_X: u8 = 0xDF;
    pub const DCP_ABSOLUTE_INDEXED_Y: u8 = 0xDB;
    pub const DCP_INDEXED_INDIRECT: u8 = 0xC3;
    pub const DCP_INDIRECT_INDEXED: u8 = 0xD3;

    pub const DEC_ZERO_PAGE: u8 = 0xC6;
    pub const DEC_ZERO_PAGE_X: u8 = 0xD6;
    pub const DEC_ABSOLUTE: u8 = 0xCE;
    pub const DEC_ABSOLUTE_INDEXED_X: u8 = 0xDE;

    pub const INC_ZERO_PAGE: u8 = 0xE6;
    pub const INC_ZERO_PAGE_X: u8 = 0xF6;
    pub const INC_ABSOLUTE: u8 = 0xEE;
    pub const INC_ABSOLUTE_INDEXED_X: u8 = 0xFE;

    pub const ISC_ZERO_PAGE: u8 = 0xE7;
    pub const ISC_ZERO_PAGE_X: u8 = 0xF7;
    pub const ISC_ABSOLUTE: u8 = 0xEF;
    pub const ISC_ABSOLUTE_INDEXED_X: u8 = 0xFF;
    pub const ISC_ABSOLUTE_INDEXED_Y: u8 = 0xFB;
    pub const ISC_INDEXED_INDIRECT: u8 = 0xE3;
    pub const ISC_INDIRECT_INDEXED: u8 = 0xF3;

    pub const RRA_ZERO_PAGE: u8 = 0x67;
    pub const RRA_ZERO_PAGE_X: u8 = 0x77;
    pub const RRA_ABSOLUTE: u8 = 0x6F;
    pub const RRA_ABSOLUTE_INDEXED_X: u8 = 0x7F;
    pub const RRA_ABSOLUTE_INDEXED_Y: u8 = 0x7B;
    pub const RRA_INDEXED_INDIRECT: u8 = 0x63;
    pub const RRA_INDIRECT_INDEXED: u8 = 0x73;

    pub const RLA_ZERO_PAGE: u8 = 0x27;
    pub const RLA_ZERO_PAGE_X: u8 = 0x37;
    pub const RLA_ABSOLUTE: u8 = 0x2F;
    pub const RLA_ABSOLUTE_INDEXED_X: u8 = 0x3F;
    pub const RLA_ABSOLUTE_INDEXED_Y: u8 = 0x3B;
    pub const RLA_INDEXED_INDIRECT: u8 = 0x23;
    pub const RLA_INDIRECT_INDEXED: u8 = 0x33;

    pub const SLO_ZERO_PAGE: u8 = 0x07;
    pub const SLO_ZERO_PAGE_X: u8 = 0x17;
    pub const SLO_ABSOLUTE: u8 = 0x0F;
    pub const SLO_ABSOLUTE_INDEXED_X: u8 = 0x1F;
    pub const SLO_ABSOLUTE_INDEXED_Y: u8 = 0x1B;
    pub const SLO_INDEXED_INDIRECT: u8 = 0x03;
    pub const SLO_INDIRECT_INDEXED: u8 = 0x13;

    pub const SRE_ZERO_PAGE: u8 = 0x47;
    pub const SRE_ZERO_PAGE_X: u8 = 0x57;
    pub const SRE_ABSOLUTE: u8 = 0x4F;
    pub const SRE_ABSOLUTE_INDEXED_X: u8 = 0x5F;
    pub const SRE_ABSOLUTE_INDEXED_Y: u8 = 0x5B;
    pub const SRE_INDEXED_INDIRECT: u8 = 0x43;
    pub const SRE_INDIRECT_INDEXED: u8 = 0x53;

    pub const SHX_ABSOLUTE_INDEXED_Y: u8 = 0x9E;
    pub const SHA_ABSOLUTE_INDEXED_Y: u8 = 0x9F;
    pub const SHY_ABSOLUTE_INDEXED_X: u8 = 0x9C;
    pub const SHA_INDIRECT_INDEXED_Y: u8 = 0x93;
    pub const TAS_ABSOLUTE_INDEXED_Y: u8 = 0x9B;

    // duplicated opcodes
    pub const USBC: u8 = 0xEB;
    pub const NOP1: u8 = 0x1A;
    pub const NOP2: u8 = 0x3A;
    pub const NOP3: u8 = 0x5A;
    pub const NOP4: u8 = 0x7A;
    pub const NOP5: u8 = 0xDA;
    pub const NOP6: u8 = 0xFA;
    pub const NOP_IMMEDIATE1: u8 = 0x80;
    pub const NOP_IMMEDIATE2: u8 = 0x82;
    pub const NOP_IMMEDIATE3: u8 = 0x89;
    pub const NOP_IMMEDIATE4: u8 = 0xC2;
    pub const NOP_IMMEDIATE5: u8 = 0xE2;
    pub const NOP_ZERO_PAGE1: u8 = 0x04;
    pub const NOP_ZERO_PAGE2: u8 = 0x44;
    pub const NOP_ZERO_PAGE3: u8 = 0x64;
    pub const NOP_ZERO_PAGE_X1: u8 = 0x14;
    pub const NOP_ZERO_PAGE_X2: u8 = 0x34;
    pub const NOP_ZERO_PAGE_X3: u8 = 0x54;
    pub const NOP_ZERO_PAGE_X4: u8 = 0x74;
    pub const NOP_ZERO_PAGE_X5: u8 = 0xD4;
    pub const NOP_ZERO_PAGE_X6: u8 = 0xF4;
    pub const NOP_ABSOLUTE: u8 = 0x0C;
    pub const NOP_ABSOLUTE_INDEXED_X1: u8 = 0x1C;
    pub const NOP_ABSOLUTE_INDEXED_X2: u8 = 0x3C;
    pub const NOP_ABSOLUTE_INDEXED_X3: u8 = 0x5C;
    pub const NOP_ABSOLUTE_INDEXED_X4: u8 = 0x7C;
    pub const NOP_ABSOLUTE_INDEXED_X5: u8 = 0xDC;
    pub const NOP_ABSOLUTE_INDEXED_X6: u8 = 0xFC;

    pub const KIL1: u8 = 0x02;
    pub const KIL2: u8 = 0x12;
    pub const KIL3: u8 = 0x22;
    pub const KIL4: u8 = 0x32;
    pub const KIL5: u8 = 0x42;
    pub const KIL6: u8 = 0x52;
    pub const KIL7: u8 = 0x62;
    pub const KIL8: u8 = 0x72;
    pub const KIL9: u8 = 0x92;
    pub const KIL10: u8 = 0xB2;
    pub const KIL11: u8 = 0xD2;
    pub const KIL12: u8 = 0xF2;
}

#[derive(Copy, Clone, PartialEq, Eq, Debug)]
pub enum PushTarget {
    A,
    Pcl,
    Pch,
}

#[inline]
pub(super) fn fetch_and_decode<M: Mcu>(cpu: &mut Cpu, bus: &mut Bus<M>) {
    const OPCODE_TABLE: [ArrayVec<[Microcode; 7]>; 256] = build_opcode_table();

    let opcode = cpu.inc_read_byte(bus);
    cpu.push_microcodes(&OPCODE_TABLE[opcode as usize]);
    if let Some(window) = InterruptSequences::window_for_opcode(opcode) {
        cpu.arm_interrupt_window(window, super::InterruptWindowTag::Brk, None);
    }
}

impl ColdMicrocode {
    /// Second phase for rarely-used micro-ops.
    #[cold]
    pub fn exec<M: Mcu>(self, cpu: &mut Cpu, bus: &mut Bus<M>) {
        match self {
            Self::Shx => cpu.shx(bus),
            Self::Shy => cpu.shy(bus),
            Self::Sha => cpu.sha(bus),
            Self::Tas => cpu.tas(bus),
            Self::AlrImmediate => {
                cpu.alu = cpu.inc_read_byte(bus);
                cpu.alr();
            }
            Self::AncImmediate => {
                cpu.alu = cpu.inc_read_byte(bus);
                cpu.anc();
            }
            Self::ArrImmediate => {
                cpu.alu = cpu.inc_read_byte(bus);
                cpu.arr();
            }
            Self::AxsImmediate => {
                cpu.alu = cpu.inc_read_byte(bus);
                cpu.axs();
            }
            Self::AneImmediate => {
                let t = cpu.inc_read_byte(bus);
                cpu.set_register(Register::A, cpu.x & t);
            }
            Self::LaxImmediate => {
                let t = cpu.inc_read_byte(bus);
                cpu.a = t;
                cpu.x = t;
                cpu.update_zero_negative_flags(t);
            }
            Self::Las => {
                cpu.load_alu::<Mem, _>(bus);
                let v = cpu.alu & cpu.sp;
                cpu.a = v;
                cpu.x = v;
                cpu.sp = v;
                cpu.update_zero_negative_flags(v);
            }
            Self::Lax(ValueSource::ZeroPage) => cpu.lax::<ZeroPage, _>(bus),
            Self::Lax(ValueSource::Mem) => cpu.lax::<Mem, _>(bus),
            Self::Lax(ValueSource::Immediate) => unreachable!(),
            Self::Sax(src) => cpu.sax(bus, src),
            Self::Rla(src) => cpu.rla(bus, src),
            Self::Dcp(src) => cpu.dcp(bus, src),
            Self::Isc(src) => cpu.isc(bus, src),
            Self::Rra(src) => cpu.rra(bus, src),
            Self::Slo(src) => cpu.slo(bus, src),
            Self::Sre(src) => cpu.sre(bus, src),
            Self::Kill => cpu.halt(),
        }
    }
}

impl Microcode {
    /// perform second phase of this Microcode
    /// Inlined: the single hottest call in the frame loop (one per CPU tick).
    #[inline(always)]
    pub fn exec<M: Mcu>(self, cpu: &mut Cpu, bus: &mut Bus<M>) {
        // Hot path: top-2 `exec` variants on the busy-frame fixtures
        // cover ~32% of execs combined. Hoist before `match` to skip dispatch.
        if matches!(self, Self::AbsoluteL) {
            let low = cpu.inc_read_byte(bus);
            cpu.set_abl(low);
            return;
        }
        if matches!(self, Self::LoadPcAbsoluteH) {
            load_pc_absolute_h(cpu, bus);
            return;
        }
        match self {
            Self::FetchOnly => cpu.read_pc_byte(bus),
            Self::LoadR(ValueSource::Immediate, r) => load_r::<Immediate, _>(cpu, bus, r),
            Self::LoadR(ValueSource::ZeroPage, r) => load_r::<ZeroPage, _>(cpu, bus, r),
            Self::LoadR(ValueSource::Mem, r) => load_r::<Mem, _>(cpu, bus, r),
            Self::StoreR(ValueSource::ZeroPage, Register::A) => ZeroPage::write(cpu, bus, cpu.a),
            Self::StoreR(ValueSource::ZeroPage, Register::X) => ZeroPage::write(cpu, bus, cpu.x),
            Self::StoreR(ValueSource::ZeroPage, Register::Y) => ZeroPage::write(cpu, bus, cpu.y),
            Self::StoreR(ValueSource::Mem, Register::A) => Mem::write(cpu, bus, cpu.a),
            Self::StoreR(ValueSource::Mem, Register::X) => Mem::write(cpu, bus, cpu.x),
            Self::StoreR(ValueSource::Mem, Register::Y) => Mem::write(cpu, bus, cpu.y),
            Self::ZeroPage => {
                let addr = cpu.inc_read_byte(bus);
                cpu.ab.set(addr as u16);
            }
            Self::ZeroPageIndexedX => cpu.zero_page_indexed(bus, cpu.x),
            Self::ZeroPageIndexedY => cpu.zero_page_indexed(bus, cpu.y),
            Self::AbsoluteH => {
                let high = cpu.inc_read_byte(bus);
                cpu.set_abh(high);
            }

            Self::Adc(ValueSource::ZeroPage) => cpu.adc::<ZeroPage, _>(bus),
            Self::Adc(ValueSource::Mem) => cpu.adc::<Mem, _>(bus),
            Self::Sbc(ValueSource::ZeroPage) => cpu.sbc::<ZeroPage, _>(bus),
            Self::Sbc(ValueSource::Mem) => cpu.sbc::<Mem, _>(bus),
            Self::Cmp(ValueSource::ZeroPage) => cpu.cmp::<ZeroPage, _>(bus),
            Self::Cmp(ValueSource::Mem) => cpu.cmp::<Mem, _>(bus),
            Self::Cpx(ValueSource::ZeroPage) => cpu.cpx::<ZeroPage, _>(bus),
            Self::Cpx(ValueSource::Mem) => cpu.cpx::<Mem, _>(bus),
            Self::Cpy(ValueSource::ZeroPage) => cpu.cpy::<ZeroPage, _>(bus),
            Self::Cpy(ValueSource::Mem) => cpu.cpy::<Mem, _>(bus),
            Self::Ora(ValueSource::ZeroPage) => cpu.ora::<ZeroPage, _>(bus),
            Self::Ora(ValueSource::Mem) => cpu.ora::<Mem, _>(bus),
            Self::Eor(ValueSource::ZeroPage) => cpu.eor::<ZeroPage, _>(bus),
            Self::Eor(ValueSource::Mem) => cpu.eor::<Mem, _>(bus),
            Self::And(ValueSource::Immediate) => cpu.and::<Immediate, _>(bus),
            Self::And(ValueSource::ZeroPage) => cpu.and::<ZeroPage, _>(bus),
            Self::And(ValueSource::Mem) => cpu.and::<Mem, _>(bus),
            Self::IndexedXWithOp {
                op,
                first_clock: CrossPageBehavior::FirstClock,
            } => Self::absolute_indexed_with_op_first_clock(cpu, bus, op, cpu.x),
            Self::IndexedXWithOp {
                op: _,
                first_clock: CrossPageBehavior::FirstClockAlways,
            } => Self::absolute_indexed_with_op_always_first_clock(cpu, bus, cpu.x),
            Self::IndexedYWithOp {
                op,
                first_clock: CrossPageBehavior::FirstClock,
            } => Self::absolute_indexed_with_op_first_clock(cpu, bus, op, cpu.y),
            Self::IndexedYWithOp {
                op: _,
                first_clock: CrossPageBehavior::FirstClockAlways,
            } => Self::absolute_indexed_with_op_always_first_clock(cpu, bus, cpu.y),
            Self::Bit(ValueSource::ZeroPage) => cpu.bit::<ZeroPage, _>(bus),
            Self::Bit(ValueSource::Mem) => cpu.bit::<Mem, _>(bus),
            Self::StoreAlu(ValueSource::ZeroPage) => {
                Self::write_alu(cpu, bus, ValueSource::ZeroPage)
            }
            Self::StoreAlu(ValueSource::Mem) => Self::write_alu(cpu, bus, ValueSource::Mem),
            Self::SkipImmediate => {
                cpu.inc_read_byte(bus);
            }
            Self::IndexedL(ValueSource::ZeroPage) => cpu.indexed_l::<ZeroPage, _>(bus),
            Self::IndexedL(ValueSource::Mem) => cpu.indexed_l::<Mem, _>(bus),
            Self::IndexedH(ValueSource::ZeroPage) => cpu.indexed_h::<ZeroPage, _>(bus),
            Self::IndexedH(ValueSource::Mem) => cpu.indexed_h::<Mem, _>(bus),
            Self::Nop => {
                // True no-op: no bus activity (internal cycle).
            }
            Self::DummyReadAt(addr) => {
                cpu.read_byte(bus, addr);
            }
            Self::DummyStackRead => {
                let _ = bus.mcu_mut().read_stack_page(cpu.sp);
            }
            Self::Asl(target, src) => Self::shift_rotate(cpu, bus, target, ShiftRotateOp::Asl, src),
            Self::Lsr(target, src) => Self::shift_rotate(cpu, bus, target, ShiftRotateOp::Lsr, src),
            Self::Rol(target, src) => Self::shift_rotate(cpu, bus, target, ShiftRotateOp::Rol, src),
            Self::Ror(target, src) => Self::shift_rotate(cpu, bus, target, ShiftRotateOp::Ror, src),

            Self::IndexedHAndJump => {
                cpu.indexed_h::<Mem, _>(bus);
                cpu.set_pc_to_ab()
            }

            Self::SetFlag(flag) => {
                cpu.set_flag(flag, true);
            }
            Self::ClearFlag(flag) => {
                cpu.set_flag(flag, false);
            }

            Self::Transfer(TransferDirection::AtoX) => Self::transfer(cpu, TransferDirection::AtoX),
            Self::Transfer(TransferDirection::XtoA) => Self::transfer(cpu, TransferDirection::XtoA),
            Self::Transfer(TransferDirection::AtoY) => Self::transfer(cpu, TransferDirection::AtoY),
            Self::Transfer(TransferDirection::YtoA) => Self::transfer(cpu, TransferDirection::YtoA),
            Self::Transfer(TransferDirection::SPtoX) => {
                Self::transfer(cpu, TransferDirection::SPtoX)
            }
            Self::Transfer(TransferDirection::XtoSP) => {
                Self::transfer(cpu, TransferDirection::XtoSP)
            }
            Self::IncDec(IncDecTarget::IncrementX, ValueSource::Immediate) => {
                Self::inc_dec(cpu, bus, IncDecTarget::IncrementX, ValueSource::Immediate)
            }
            Self::IncDec(IncDecTarget::IncrementY, ValueSource::Immediate) => {
                Self::inc_dec(cpu, bus, IncDecTarget::IncrementY, ValueSource::Immediate)
            }
            Self::IncDec(IncDecTarget::IncrementAlu, ValueSource::Immediate) => {
                Self::inc_dec(cpu, bus, IncDecTarget::IncrementAlu, ValueSource::Immediate)
            }
            Self::IncDec(IncDecTarget::DecrementX, ValueSource::Immediate) => {
                Self::inc_dec(cpu, bus, IncDecTarget::DecrementX, ValueSource::Immediate)
            }
            Self::IncDec(IncDecTarget::DecrementY, ValueSource::Immediate) => {
                Self::inc_dec(cpu, bus, IncDecTarget::DecrementY, ValueSource::Immediate)
            }
            Self::IncDec(IncDecTarget::DecrementAlu, ValueSource::Immediate) => {
                Self::inc_dec(cpu, bus, IncDecTarget::DecrementAlu, ValueSource::Immediate)
            }
            Self::IncDec(IncDecTarget::IncrementX, ValueSource::ZeroPage) => {
                Self::inc_dec(cpu, bus, IncDecTarget::IncrementX, ValueSource::ZeroPage)
            }
            Self::IncDec(IncDecTarget::IncrementY, ValueSource::ZeroPage) => {
                Self::inc_dec(cpu, bus, IncDecTarget::IncrementY, ValueSource::ZeroPage)
            }
            Self::IncDec(IncDecTarget::IncrementAlu, ValueSource::ZeroPage) => {
                Self::inc_dec(cpu, bus, IncDecTarget::IncrementAlu, ValueSource::ZeroPage)
            }
            Self::IncDec(IncDecTarget::DecrementX, ValueSource::ZeroPage) => {
                Self::inc_dec(cpu, bus, IncDecTarget::DecrementX, ValueSource::ZeroPage)
            }
            Self::IncDec(IncDecTarget::DecrementY, ValueSource::ZeroPage) => {
                Self::inc_dec(cpu, bus, IncDecTarget::DecrementY, ValueSource::ZeroPage)
            }
            Self::IncDec(IncDecTarget::DecrementAlu, ValueSource::ZeroPage) => {
                Self::inc_dec(cpu, bus, IncDecTarget::DecrementAlu, ValueSource::ZeroPage)
            }
            Self::IncDec(IncDecTarget::IncrementX, ValueSource::Mem) => {
                Self::inc_dec(cpu, bus, IncDecTarget::IncrementX, ValueSource::Mem)
            }
            Self::IncDec(IncDecTarget::IncrementY, ValueSource::Mem) => {
                Self::inc_dec(cpu, bus, IncDecTarget::IncrementY, ValueSource::Mem)
            }
            Self::IncDec(IncDecTarget::IncrementAlu, ValueSource::Mem) => {
                Self::inc_dec(cpu, bus, IncDecTarget::IncrementAlu, ValueSource::Mem)
            }
            Self::IncDec(IncDecTarget::DecrementX, ValueSource::Mem) => {
                Self::inc_dec(cpu, bus, IncDecTarget::DecrementX, ValueSource::Mem)
            }
            Self::IncDec(IncDecTarget::DecrementY, ValueSource::Mem) => {
                Self::inc_dec(cpu, bus, IncDecTarget::DecrementY, ValueSource::Mem)
            }
            Self::IncDec(IncDecTarget::DecrementAlu, ValueSource::Mem) => {
                Self::inc_dec(cpu, bus, IncDecTarget::DecrementAlu, ValueSource::Mem)
            }

            Self::BranchRelative(BranchTest::IfCarryClear) => {
                Self::branch_relative(cpu, bus, BranchTest::IfCarryClear.test(cpu))
            }
            Self::BranchRelative(BranchTest::IfCarrySet) => {
                Self::branch_relative(cpu, bus, BranchTest::IfCarrySet.test(cpu))
            }
            Self::BranchRelative(BranchTest::IfZeroSet) => {
                Self::branch_relative(cpu, bus, BranchTest::IfZeroSet.test(cpu))
            }
            Self::BranchRelative(BranchTest::IfZeroClear) => {
                Self::branch_relative(cpu, bus, BranchTest::IfZeroClear.test(cpu))
            }
            Self::BranchRelative(BranchTest::IfNegativeSet) => {
                Self::branch_relative(cpu, bus, BranchTest::IfNegativeSet.test(cpu))
            }
            Self::BranchRelative(BranchTest::IfNegativeClear) => {
                Self::branch_relative(cpu, bus, BranchTest::IfNegativeClear.test(cpu))
            }
            Self::BranchRelative(BranchTest::IfOverflowSet) => {
                Self::branch_relative(cpu, bus, BranchTest::IfOverflowSet.test(cpu))
            }
            Self::BranchRelative(BranchTest::IfOverflowClear) => {
                Self::branch_relative(cpu, bus, BranchTest::IfOverflowClear.test(cpu))
            }

            Self::LoadIrqPcH => cpu.load_irq_pch(bus),
            Self::LoadNmiPcL => cpu.load_nmi_pcl(bus),
            Self::LoadNmiPcH => cpu.load_nmi_pch(bus),
            Self::LoadIrqPcL => cpu.load_irq_pcl(bus),
            Self::PushStatus { break_flag: true } => cpu.push_status(bus, true),
            Self::PushStatus { break_flag: false } => cpu.push_status(bus, false),
            Self::Plp => cpu.plp(bus),
            Self::PopPcL => {
                let low = cpu.pop_stack(bus);
                cpu.pc.set_low(low);
            }
            Self::PopPcH => {
                let high = cpu.pop_stack(bus);
                cpu.pc.set_high(high);
            }
            Self::IncPc => cpu.pc += 1,
            Self::PushStack(target) => match target {
                PushTarget::A => cpu.push_stack(bus, cpu.a),
                PushTarget::Pcl => cpu.push_stack(bus, cpu.pc.low()),
                PushTarget::Pch => cpu.push_stack(bus, cpu.pc.high()),
            },
            Self::PopStack => cpu.alu = cpu.pop_stack(bus),
            Self::UpdateAFromAlu => cpu.set_register(Register::A, cpu.alu),

            Self::LoadResetPcL => cpu.load_vector_low(bus, 0xFFFC, false),
            Self::LoadResetPcH => cpu.load_vector_high(bus, 0xFFFD),

            Self::LoadIntoAlu(ValueSource::ZeroPage) => {
                cpu.load_alu::<ZeroPage, _>(bus);
            }
            Self::LoadIntoAlu(ValueSource::Mem) => {
                cpu.load_alu::<Mem, _>(bus);
            }
            Self::ImmediateWithOp(op) => Self::immediate_with_op(cpu, bus, op),
            Self::SkipDetectInterrupt => cpu.request_detect_interrupt = Some(false),
            Self::Cold(c) => c.exec(cpu, bus),
            Self::StoreAlu(_)
            | Self::Bit(_)
            | Self::LoadIntoAlu(_)
            | Self::StoreR(_, _)
            | Self::Adc(_)
            | Self::Sbc(_)
            | Self::Cmp(_)
            | Self::Cpx(_)
            | Self::Cpy(_)
            | Self::Ora(_)
            | Self::Eor(_)
            | Self::IndexedL(ValueSource::Immediate)
            | Self::IndexedH(ValueSource::Immediate)
            // follow two handled above for speed, but should never be reached in the wild
            | Self::AbsoluteL
            | Self::LoadPcAbsoluteH
            | Self::FetchAndDecode // always directly called
            => unreachable!(),
        }
    }

    fn branch_relative<M: Mcu>(cpu: &mut Cpu, bus: &mut Bus<M>, branch_test_result: bool) {
        let offset = cpu.inc_read_byte(bus);
        cpu.request_detect_interrupt = Some(true);
        if branch_test_result {
            let old_pch = cpu.pch();
            cpu.pc.wrapping_add((offset as i8) as u16);
            if old_pch != cpu.pch() {
                // Taken with page cross: cycle 3 re-reads PC (already final
                // in this model), cycle 4 drives the page-fault emulation
                // address (old PCH | new PBL) while PCH is fixed.
                cpu.retain_cycle();
                cpu.push_microcode(Microcode::DummyReadAt(
                    ((old_pch as u16) << 8) | cpu.pc.low() as u16,
                ));
            } else {
                cpu.push_microcode(Microcode::SkipDetectInterrupt);
            }
        }
    }

    fn absolute_indexed_with_op_always_first_clock<M: Mcu>(
        cpu: &mut Cpu,
        bus: &mut Bus<M>,
        idx: u8,
    ) {
        let abh = cpu.abh();
        cpu.ab.wrapping_add(idx as u16);

        let dummy_addr = (u16::from(abh) << 8) | u16::from(cpu.abl());
        cpu.read_byte(bus, dummy_addr);
    }

    fn absolute_indexed_with_op_first_clock<M: Mcu>(
        cpu: &mut Cpu,
        bus: &mut Bus<M>,
        op: OpAfterAddressing,
        idx: u8,
    ) {
        let abh = cpu.abh();
        cpu.ab.wrapping_add(idx as u16);

        if abh != cpu.abh() {
            let dummy_addr = (u16::from(abh) << 8) | u16::from(cpu.abl());
            cpu.read_byte(bus, dummy_addr);
            cpu.push_microcode(op.to_microcode());
        } else {
            op.to_microcode().exec(cpu, bus);
        }
    }

    fn immediate_with_op<M: Mcu>(cpu: &mut Cpu, bus: &mut Bus<M>, op: ImmediateOp) {
        cpu.alu = cpu.inc_read_byte(bus);
        op.exec(cpu, bus);
    }

    #[inline(always)]
    fn transfer(cpu: &mut Cpu, direction: TransferDirection) {
        match direction {
            TransferDirection::AtoX => cpu.set_register(Register::X, cpu.a),
            TransferDirection::XtoA => cpu.set_register(Register::A, cpu.x),
            TransferDirection::AtoY => cpu.set_register(Register::Y, cpu.a),
            TransferDirection::YtoA => cpu.set_register(Register::A, cpu.y),
            TransferDirection::SPtoX => cpu.set_register(Register::X, cpu.sp),
            TransferDirection::XtoSP => {
                cpu.sp = cpu.x;
            }
        }
    }

    /// Writes the ALU latch through the write route carried by the
    /// micro-op — the one place an ALU result reaches memory. The zero-page
    /// RMW sequences are built with `ValueSource::ZeroPage`, so the second,
    /// real write of an `INC`/`DEC`/shift/rotate at `$zp` skips the bus
    /// address-range match exactly as the read and the dummy write already
    /// do. Everything else — absolute, absolute-indexed, and the register
    /// forms, which never reach here — writes through the generic path.
    fn write_alu<M: Mcu>(cpu: &mut Cpu, bus: &mut Bus<M>, src: ValueSource) {
        cpu.write_value(bus, src, cpu.alu);
    }

    fn inc_dec<M: Mcu>(cpu: &mut Cpu, bus: &mut Bus<M>, target: IncDecTarget, src: ValueSource) {
        match target {
            IncDecTarget::IncrementX => {
                Self::inc_dec_register(cpu, Register::X, cpu.x.wrapping_add(1))
            }
            IncDecTarget::IncrementY => {
                Self::inc_dec_register(cpu, Register::Y, cpu.y.wrapping_add(1))
            }
            IncDecTarget::DecrementX => {
                Self::inc_dec_register(cpu, Register::X, cpu.x.wrapping_sub(1))
            }
            IncDecTarget::DecrementY => {
                Self::inc_dec_register(cpu, Register::Y, cpu.y.wrapping_sub(1))
            }
            IncDecTarget::IncrementAlu => {
                cpu.alu = cpu.alu.wrapping_add(1);
                Self::write_alu(cpu, bus, src);
                cpu.update_zero_negative_flags(cpu.alu);
            }
            IncDecTarget::DecrementAlu => {
                cpu.alu = cpu.alu.wrapping_sub(1);
                Self::write_alu(cpu, bus, src);
                cpu.update_zero_negative_flags(cpu.alu);
            }
        }
    }

    /// Write an index register and mirror the new value into the ALU latch.
    #[inline]
    fn inc_dec_register(cpu: &mut Cpu, register: Register, value: u8) {
        cpu.set_register(register, value);
        cpu.alu = value;
    }

    fn shift_rotate<M: Mcu>(
        cpu: &mut Cpu,
        bus: &mut Bus<M>,
        target: AOrMemory,
        op: ShiftRotateOp,
        src: ValueSource,
    ) {
        fn calc(cpu: &mut Cpu, op: ShiftRotateOp) {
            match op {
                ShiftRotateOp::Asl => {
                    cpu.set_flag(Flag::Carry, cpu.alu & 0x80 != 0);
                    cpu.alu <<= 1;
                }
                ShiftRotateOp::Lsr => {
                    cpu.set_flag(Flag::Carry, cpu.alu & 0x01 != 0);
                    cpu.alu >>= 1;
                }
                ShiftRotateOp::Rol => {
                    let carry = cpu.alu & 0x80 != 0;
                    cpu.alu = (cpu.alu << 1) | (cpu.flag(Flag::Carry) as u8);
                    cpu.set_flag(Flag::Carry, carry);
                }
                ShiftRotateOp::Ror => {
                    let carry = cpu.alu & 0x01 != 0;
                    cpu.alu = (cpu.alu >> 1) | ((cpu.flag(Flag::Carry) as u8) << 7);
                    cpu.set_flag(Flag::Carry, carry);
                }
            }

            cpu.update_zero_negative_flags(cpu.alu);
        }

        match target {
            AOrMemory::Accumulator => {
                cpu.alu = cpu.a;
                calc(cpu, op);
                cpu.a = cpu.alu;
            }
            AOrMemory::Memory => {
                calc(cpu, op);
                Self::write_alu(cpu, bus, src);
            }
        }
    }
}

fn load_r<S: ValueSourceTrait, M: Mcu>(cpu: &mut Cpu, bus: &mut Bus<M>, r: Register) {
    let value = S::value(cpu, bus);
    cpu.set_register(r, value);
}

fn load_pc_absolute_h<M: Mcu>(cpu: &mut Cpu, bus: &mut Bus<M>) {
    let high = cpu.inc_read_byte(bus);
    cpu.pc.set_high(high);
    cpu.pc.set_low(cpu.ab.low());
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Golden captured 2026-08-28 from the blargg-green pre-refactor table
    /// (ADR-0006): for each opcode, the CPU cycle — counting the fetch as
    /// cycle 1 — whose tick performs the standard end-of-instruction
    /// interrupt poll (`1 + sequence length`). 0 marks a suppressed poll:
    /// BRK recognizes through its declared hijack sites instead.
    const GOLDEN_POLL_CYCLE: [u8; 256] = [
        0, 6, 2, 8, 3, 3, 5, 5, 3, 2, 2, 2, 4, 4, 6, 6, 2, 5, 2, 8, 4, 4, 6, 6, 2, 4, 2, 7, 4, 4,
        7, 7, 6, 6, 2, 8, 3, 3, 5, 5, 4, 2, 2, 2, 4, 4, 6, 6, 2, 5, 2, 8, 4, 4, 6, 6, 2, 4, 2, 7,
        4, 4, 7, 7, 6, 6, 2, 8, 3, 3, 5, 5, 3, 2, 2, 2, 3, 4, 6, 6, 2, 5, 2, 8, 4, 4, 6, 6, 2, 4,
        2, 7, 4, 4, 7, 7, 6, 6, 2, 8, 3, 3, 5, 5, 4, 2, 2, 2, 5, 4, 6, 6, 2, 5, 2, 8, 4, 4, 6, 6,
        2, 4, 2, 7, 4, 4, 7, 7, 2, 6, 2, 6, 3, 3, 3, 3, 2, 2, 2, 2, 4, 4, 4, 4, 2, 6, 2, 6, 4, 4,
        4, 4, 2, 5, 2, 5, 5, 5, 5, 5, 2, 6, 2, 6, 3, 3, 3, 3, 2, 2, 2, 2, 4, 4, 4, 4, 2, 5, 2, 5,
        4, 4, 4, 4, 2, 4, 2, 4, 4, 4, 4, 4, 2, 6, 2, 8, 3, 3, 5, 5, 2, 2, 2, 2, 4, 4, 6, 6, 2, 5,
        2, 8, 4, 4, 6, 6, 2, 4, 2, 7, 4, 4, 7, 7, 2, 6, 2, 8, 3, 3, 5, 5, 2, 2, 2, 2, 4, 4, 6, 6,
        2, 5, 2, 8, 4, 4, 6, 6, 2, 4, 2, 7, 4, 4, 7, 7,
    ];

    #[test]
    fn per_opcode_poll_cycle_matches_golden() {
        let table = build_opcode_table();
        for (op, &expected) in GOLDEN_POLL_CYCLE.iter().enumerate() {
            let suppressed = InterruptSequences::window_for_opcode(op as u8).is_some();
            let actual = if suppressed {
                0
            } else {
                table[op].len() as u8 + 1
            };
            assert_eq!(actual, expected, "opcode {op:#04x} poll cycle drifted");
        }
    }

    #[test]
    fn branch_opcodes_poll_through_the_shifted_mechanism() {
        // The taken-branch poll shift — poll on the branch's second cycle;
        // final poll suppressed without a page cross — stays a runtime
        // mechanism (ADR-0006) whose observable timing is pinned by
        // `just branch_timing_tests`. This walk pins which opcodes carry
        // the mechanism; the golden's 2 for branches is the shared
        // final-cycle rule (fetch + branch cycle), not the shift itself.
        const BRANCHES: [u8; 8] = [0x10, 0x30, 0x50, 0x70, 0x90, 0xB0, 0xD0, 0xF0];
        let table = build_opcode_table();
        for op in BRANCHES {
            assert!(
                matches!(table[op as usize][0], Microcode::BranchRelative(_)),
                "{op:#04x} must open with the branch micro-op"
            );
            assert_eq!(GOLDEN_POLL_CYCLE[op as usize], 2, "{op:#04x}");
        }
        for (op, seq) in table.iter().enumerate() {
            let is_branch = matches!(seq[0], Microcode::BranchRelative(_));
            assert_eq!(
                is_branch,
                BRANCHES.contains(&(op as u8)),
                "{op:#04x} branch-mechanism membership drifted"
            );
        }
    }

    /// Golden captured 2026-08-28 from the blargg-green behavior
    /// (`nmi_hijacks_brk_only_through_its_third_cycle` pins the BRK
    /// boundary at dot granularity; the IRQ values ride the same
    /// conversion and the cpu_interrupts_v2 ROM gate). Deadlines are dots
    /// from sequence start — the cycle executing micro-op 0.
    #[test]
    fn interrupt_windows_match_golden() {
        let brk = InterruptSequences::BRK_WINDOW;
        assert_eq!(brk.sequence_cycles, 6);
        assert_eq!(
            brk.hijack_sites,
            &[
                HijackSite {
                    op_index: 3,
                    deadline_dots: 4,
                },
                HijackSite {
                    op_index: 4,
                    deadline_dots: 5,
                },
            ]
        );

        let irq = InterruptSequences::IRQ_WINDOW;
        assert_eq!(irq.sequence_cycles, 7);
        assert_eq!(
            irq.hijack_sites,
            &[
                HijackSite {
                    op_index: 4,
                    deadline_dots: 7,
                },
                HijackSite {
                    op_index: 5,
                    deadline_dots: 10,
                },
            ]
        );

        assert_eq!(InterruptSequences::NMI_WINDOW.sequence_cycles, 7);
        assert_eq!(InterruptSequences::RESET_WINDOW.sequence_cycles, 8);
        for window in [
            &InterruptSequences::NMI_WINDOW,
            &InterruptSequences::RESET_WINDOW,
        ] {
            assert_eq!(window.hijack_sites, &[]);
        }
    }

    #[test]
    fn interrupt_windows_are_consistent_with_sequences() {
        let brk = InterruptSequences::BRK;
        let windows: [(&[Microcode], &InterruptWindow); 4] = [
            (
                &InterruptSequences::RESET,
                &InterruptSequences::RESET_WINDOW,
            ),
            (&InterruptSequences::NMI, &InterruptSequences::NMI_WINDOW),
            (&InterruptSequences::IRQ, &InterruptSequences::IRQ_WINDOW),
            (brk.as_slice(), &InterruptSequences::BRK_WINDOW),
        ];
        for (ops, window) in windows {
            assert_eq!(usize::from(window.sequence_cycles), ops.len());
            for site in window.hijack_sites {
                let op = &ops[site.op_index as usize];
                if matches!(op, Microcode::PushStatus { .. }) {
                    // Latched-only cutoff = site tick − 5: a rise is
                    // latched strictly before the take tick iff it
                    // rose by then (2-dot sample lag plus the one full
                    // cycle between the last sampler tick and the
                    // take), see `NmiDetector` sampling.
                    assert_eq!(
                        u64::from(site.deadline_dots),
                        3 * u64::from(site.op_index) - 5
                    );
                } else {
                    assert!(matches!(op, Microcode::LoadIrqPcL));
                }
            }
            // Structural invariant: every suppressing sequence ends with a
            // vector-fetch op. (Runtime suppression now reads the armed
            // window, not op identity.)
            assert!(matches!(
                ops.last().unwrap(),
                Microcode::LoadResetPcH | Microcode::LoadNmiPcH | Microcode::LoadIrqPcH
            ));
        }
    }
}
