//! Runtime-gated APU channel trace for the APU Monitor (spec #272).
//!
//! See ADR 0042 for the trace contract and `Apu` for the enable/disable API.

/// Samples each channel ring holds: 4096 at the default APU rate is ~93 ms
/// (longer at lower rates, shorter at higher ones).
pub const TRACE_CAPACITY: usize = 4096;

/// A raw APU channel level the trace tap can record, before the mixer.
///
/// Expansion audio is deliberately absent: the trace is APU-only.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ApuTraceChannel {
    /// Pulse 1 output (0-15: envelope gated by duty, length and sweep).
    Pulse1,
    /// Pulse 2 output (0-15: envelope gated by duty, length and sweep).
    Pulse2,
    /// Triangle output (0-15: stepped sequencer gated by length and linear counter).
    Triangle,
    /// Noise output (0-15: envelope gated by the LFSR bit and length).
    Noise,
    /// DMC output (0-127: the 7-bit DAC level).
    Dmc,
}

/// Static display facts for one traceable channel.
struct ChannelInfo {
    name: &'static str,
    max_level: u8,
    /// Text form of the raw level range, for graph labels.
    level_range: &'static str,
}

/// Indexed by the enum's discriminant; [`ApuTraceChannel::ALL`] is in the
/// same order.
const CHANNEL_INFO: [ChannelInfo; ApuTraceChannel::COUNT] = [
    ChannelInfo {
        name: "Pulse 1",
        max_level: 15,
        level_range: "0-15",
    },
    ChannelInfo {
        name: "Pulse 2",
        max_level: 15,
        level_range: "0-15",
    },
    ChannelInfo {
        name: "Triangle",
        max_level: 15,
        level_range: "0-15",
    },
    ChannelInfo {
        name: "Noise",
        max_level: 15,
        level_range: "0-15",
    },
    ChannelInfo {
        name: "DMC",
        max_level: 127,
        level_range: "0-127",
    },
];

impl ApuTraceChannel {
    /// Every channel the tap records, in display order.
    pub const ALL: [Self; 5] = [
        Self::Pulse1,
        Self::Pulse2,
        Self::Triangle,
        Self::Noise,
        Self::Dmc,
    ];

    /// Number of traceable channels.
    pub const COUNT: usize = Self::ALL.len();

    /// Short channel name for labels.
    pub fn name(self) -> &'static str {
        self.info().name
    }

    /// Highest raw level this channel can output (its label's upper bound).
    pub fn max_level(self) -> u8 {
        self.info().max_level
    }

    /// The raw level range as label text (e.g. `"0-15"`), allocation-free.
    pub fn level_range(self) -> &'static str {
        self.info().level_range
    }

    fn info(self) -> &'static ChannelInfo {
        &CHANNEL_INFO[self.index()]
    }

    fn index(self) -> usize {
        self as usize
    }
}

/// Fixed-capacity ring of raw channel levels.
///
/// Reads expose the oldest and newest slices in chronological order: the
/// oldest part first, then the part after the wrap. Empty slices before the
/// ring fills.
pub struct TraceRing {
    data: Box<[u8]>,
    /// Next slot to overwrite; the oldest sample once the ring is full.
    write: usize,
    /// Samples recorded so far, capped at the capacity.
    len: usize,
}

impl TraceRing {
    pub(crate) fn new() -> Self {
        Self {
            data: vec![0; TRACE_CAPACITY].into_boxed_slice(),
            write: 0,
            len: 0,
        }
    }

    pub(crate) fn push(&mut self, value: u8) {
        self.data[self.write] = value;
        self.write = (self.write + 1) % TRACE_CAPACITY;
        self.len = (self.len + 1).min(TRACE_CAPACITY);
    }

    /// The recorded samples as two chronological slices (oldest part,
    /// then the part after the wrap).
    pub fn slices(&self) -> (&[u8], &[u8]) {
        if self.len < TRACE_CAPACITY {
            (&self.data[..self.len], &[])
        } else {
            (&self.data[self.write..], &self.data[..self.write])
        }
    }

    /// Samples currently held (at most [`TRACE_CAPACITY`]).
    pub fn len(&self) -> usize {
        self.len
    }

    pub fn is_empty(&self) -> bool {
        self.len == 0
    }

    pub(crate) fn clear(&mut self) {
        self.write = 0;
        self.len = 0;
    }
}

/// The per-channel rings behind one enabled trace.
pub struct ApuTrace {
    rings: [TraceRing; ApuTraceChannel::COUNT],
    /// While frozen, `record` keeps the rings untouched so the held moment
    /// stays visible. Unfreezing resumes writing into the same rings.
    frozen: bool,
}

impl ApuTrace {
    pub(super) fn new() -> Self {
        Self {
            rings: std::array::from_fn(|_| TraceRing::new()),
            frozen: false,
        }
    }

    /// The ring for `channel`.
    pub fn channel(&self, channel: ApuTraceChannel) -> &TraceRing {
        &self.rings[channel.index()]
    }

    /// Whether acquisition is paused (APU Monitor Freeze).
    pub fn is_frozen(&self) -> bool {
        self.frozen
    }

    /// Pause or resume acquisition. Unfreezing resumes into the same rings;
    /// nothing is cleared either way.
    pub fn set_frozen(&mut self, frozen: bool) {
        self.frozen = frozen;
    }

    pub(super) fn record(&mut self, channel: ApuTraceChannel, value: u8) {
        if self.frozen {
            return;
        }
        self.rings[channel.index()].push(value);
    }

    pub(super) fn clear(&mut self) {
        for ring in &mut self.rings {
            ring.clear();
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn ring_clears_to_empty() {
        let mut ring = TraceRing::new();
        ring.push(1);
        ring.clear();
        assert!(ring.is_empty());
        assert_eq!(ring.slices(), (&[][..], &[][..]));
    }

    #[test]
    fn freezing_pauses_recording_and_unfreezing_resumes_in_place() {
        let mut trace = ApuTrace::new();
        trace.record(ApuTraceChannel::Pulse1, 3);
        trace.set_frozen(true);
        assert!(trace.is_frozen());
        trace.record(ApuTraceChannel::Pulse1, 4);
        let ring = trace.channel(ApuTraceChannel::Pulse1);
        assert_eq!(ring.len(), 1, "frozen acquisition records nothing");
        assert_eq!(ring.slices(), (&[3][..], &[][..]), "held samples stay");

        trace.set_frozen(false);
        trace.record(ApuTraceChannel::Pulse1, 5);
        let ring = trace.channel(ApuTraceChannel::Pulse1);
        assert_eq!(ring.len(), 2, "unfreezing resumes into the same ring");
        assert_eq!(ring.slices(), (&[3, 5][..], &[][..]));
    }

    #[test]
    fn channels_cover_the_display_set() {
        for channel in ApuTraceChannel::ALL {
            assert!(!channel.name().is_empty());
            assert!(channel.max_level() > 0);
        }
    }

    #[test]
    fn the_display_set_is_the_five_apu_channels() {
        assert_eq!(ApuTraceChannel::COUNT, 5);
        assert_eq!(
            ApuTraceChannel::ALL,
            [
                ApuTraceChannel::Pulse1,
                ApuTraceChannel::Pulse2,
                ApuTraceChannel::Triangle,
                ApuTraceChannel::Noise,
                ApuTraceChannel::Dmc,
            ]
        );
        for (index, channel) in ApuTraceChannel::ALL.into_iter().enumerate() {
            assert_eq!(channel.index(), index, "{channel:?} keeps display order");
            let max = channel.max_level();
            if channel == ApuTraceChannel::Dmc {
                assert_eq!(max, 127, "DMC is a 7-bit DAC level");
            } else {
                assert_eq!(max, 15, "{channel:?} is a 4-bit level");
            }
            assert_eq!(
                channel.level_range(),
                format!("0-{max}"),
                "{channel:?} label range matches its maximum"
            );
        }
    }
}
