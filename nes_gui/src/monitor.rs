//! APU Monitor window state (spec #272), kept independent of `egui` so it
//! is unit-testable.
//!
//! See ADR 0042 for the monitor contract: the core owns the channel trace,
//! this module owns the window state and the mixed-output ring.

use nes_core::nes::apu::TRACE_CAPACITY;

/// Fixed-capacity ring of mixed `f32` samples.
pub struct MixedRing {
    data: Box<[f32]>,
    write: usize,
    len: usize,
}

impl MixedRing {
    fn new() -> Self {
        Self {
            data: vec![0.0; TRACE_CAPACITY].into_boxed_slice(),
            write: 0,
            len: 0,
        }
    }

    /// Append every sample of one frame; no allocation after construction.
    pub fn push_slice(&mut self, samples: &[f32]) {
        for &sample in samples {
            self.data[self.write] = sample;
            self.write = (self.write + 1) % TRACE_CAPACITY;
            self.len = (self.len + 1).min(TRACE_CAPACITY);
        }
    }

    /// Oldest part first, then the part after the wrap.
    pub fn slices(&self) -> (&[f32], &[f32]) {
        if self.len < TRACE_CAPACITY {
            (&self.data[..self.len], &[])
        } else {
            (&self.data[self.write..], &self.data[..self.write])
        }
    }

    pub fn len(&self) -> usize {
        self.len
    }

    /// Signed extremes over every sample currently held, oldest first.
    /// `None` when the ring is empty, so an empty readout never fakes a
    /// zero pair. Measures the whole ring, not decimated pixel columns.
    pub fn extremes(&self) -> Option<MinMax<f32>> {
        let (oldest, newest) = self.slices();
        let mut samples = oldest.iter().chain(newest).copied();
        let first = samples.next()?;
        let mut pair = MinMax {
            min: first,
            max: first,
        };
        for sample in samples {
            if sample < pair.min {
                pair.min = sample;
            }
            if sample > pair.max {
                pair.max = sample;
            }
        }
        Some(pair)
    }

    fn clear(&mut self) {
        self.write = 0;
        self.len = 0;
    }
}

/// The Config > APU Monitor... window state: open flag, freeze flag plus
/// the mixed ring.
///
/// Runtime-only (never persisted). Opening or closing clears the mixed
/// history and starts unfrozen, matching the core tap's enable/disable so
/// the graphs stay time-aligned; closing the window also drops the core
/// trace.
#[derive(Default)]
pub struct ApuMonitor {
    open: bool,
    frozen: bool,
    mixed: MixedRing,
}

impl ApuMonitor {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn is_open(&self) -> bool {
        self.open
    }

    /// Open or close the monitor, clearing history on a real transition.
    /// Every transition starts unfrozen, so reopening never inherits a
    /// held picture.
    pub fn set_open(&mut self, open: bool) {
        if self.open != open {
            self.open = open;
            self.frozen = false;
            self.mixed.clear();
        }
    }

    /// Whether acquisition is paused.
    pub fn is_frozen(&self) -> bool {
        self.frozen
    }

    /// Pause or resume acquisition of the mixed ring. Unfreezing resumes
    /// into the same ring; nothing is cleared either way.
    pub fn set_frozen(&mut self, frozen: bool) {
        self.frozen = frozen;
    }

    /// Drop the mixed history without changing the open state (ROM load,
    /// hard reset).
    pub fn clear_history(&mut self) {
        self.mixed.clear();
    }

    /// Feed one frame's mixed samples while the monitor is open and not
    /// frozen.
    pub fn push_mixed(&mut self, samples: &[f32]) {
        if self.open && !self.frozen {
            self.mixed.push_slice(samples);
        }
    }

    pub fn mixed(&self) -> &MixedRing {
        &self.mixed
    }
}

impl Default for MixedRing {
    fn default() -> Self {
        Self::new()
    }
}

/// The extremes one pixel column covers.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct MinMax<T> {
    pub min: T,
    pub max: T,
}

/// Render the mixed-output readout: signed three-decimal extremes, or
/// dashes while the ring is empty.
pub fn format_extremes(pair: Option<MinMax<f32>>) -> String {
    match pair {
        Some(pair) => format!("Min {:+.3}  Max {:+.3}", pair.min, pair.max),
        None => "Min --  Max --".to_owned(),
    }
}

/// Reduce a two-slice trace to one min/max pair per pixel column.
///
/// The graph width bounds the output: once the history is longer than the
/// graph, exactly `columns` pairs are produced, each scanning its own slice
/// of the trace, so every sample is still read exactly once. A shorter
/// history produces one pair per sample instead, so
/// early frames still draw every sample. Every sample lands in exactly one
/// column, so an isolated single-sample spike always reaches its column's
/// `min`/`max` pair. The returned iterator borrows the slices and allocates
/// nothing.
pub fn decimate<'a, T: Copy + PartialOrd>(
    oldest: &'a [T],
    newest: &'a [T],
    columns: usize,
) -> Decimated<'a, T> {
    let total = oldest.len() + newest.len();
    Decimated {
        oldest,
        newest,
        total,
        columns: columns.min(total),
        next: 0,
    }
}

/// Iterator returned by [`decimate`], yielding one [`MinMax`] per column.
pub struct Decimated<'a, T> {
    oldest: &'a [T],
    newest: &'a [T],
    total: usize,
    columns: usize,
    next: usize,
}

impl<T: Copy> Decimated<'_, T> {
    fn sample(&self, index: usize) -> T {
        if index < self.oldest.len() {
            self.oldest[index]
        } else {
            self.newest[index - self.oldest.len()]
        }
    }
}

impl<T: Copy + PartialOrd> Iterator for Decimated<'_, T> {
    type Item = MinMax<T>;

    fn next(&mut self) -> Option<Self::Item> {
        if self.next >= self.columns {
            return None;
        }
        // Integer partition: every sample index belongs to exactly one
        // column, and no column is empty because columns <= total.
        let start = self.next * self.total / self.columns;
        let end = (self.next + 1) * self.total / self.columns;
        self.next += 1;

        let first = self.sample(start);
        let mut pair = MinMax {
            min: first,
            max: first,
        };
        for index in start + 1..end {
            let value = self.sample(index);
            if value < pair.min {
                pair.min = value;
            }
            if value > pair.max {
                pair.max = value;
            }
        }
        Some(pair)
    }

    fn size_hint(&self) -> (usize, Option<usize>) {
        let remaining = self.columns - self.next;
        (remaining, Some(remaining))
    }
}

impl<T: Copy + PartialOrd> ExactSizeIterator for Decimated<'_, T> {}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn mixed_ring_wraps_in_order() {
        let mut ring = MixedRing::new();
        let pushed = TRACE_CAPACITY as u32 + 10;
        let samples: Vec<f32> = (0..pushed).map(|i| i as f32).collect();
        ring.push_slice(&samples);

        let (oldest, newest) = ring.slices();
        let values: Vec<f32> = oldest.iter().chain(newest).copied().collect();
        let expected: Vec<f32> = (10..pushed).map(|i| i as f32).collect();
        assert_eq!(values.len(), TRACE_CAPACITY);
        assert_eq!(values, expected, "oldest first across the wrap");
    }

    #[test]
    fn mixed_ring_is_chronological_before_it_fills() {
        let mut ring = MixedRing::new();
        ring.push_slice(&[0.25, -0.5, 1.0]);

        let (oldest, newest) = ring.slices();
        assert_eq!(oldest, &[0.25, -0.5, 1.0]);
        assert!(newest.is_empty());
    }

    #[test]
    fn opening_and_closing_clear_the_mixed_history() {
        let mut monitor = ApuMonitor::new();
        assert!(!monitor.is_open());

        monitor.push_mixed(&[1.0]);
        assert_eq!(monitor.mixed().len(), 0, "closed monitor records nothing");

        monitor.set_open(true);
        monitor.push_mixed(&[1.0, 2.0]);
        assert_eq!(monitor.mixed().len(), 2);

        monitor.set_open(false);
        assert_eq!(monitor.mixed().len(), 0, "closing clears history");

        monitor.set_open(true);
        assert_eq!(monitor.mixed().len(), 0, "reopening starts fresh");
    }

    #[test]
    fn staying_open_keeps_the_history() {
        let mut monitor = ApuMonitor::new();
        monitor.set_open(true);
        monitor.push_mixed(&[1.0]);
        monitor.set_open(true);
        assert_eq!(monitor.mixed().len(), 1);
    }

    #[test]
    fn decimation_returns_one_pair_per_column() {
        let samples: Vec<u8> = (0..10).collect();
        let pairs: Vec<MinMax<u8>> = decimate(&samples, &[], 3).collect();
        assert_eq!(pairs.len(), 3);
        assert_eq!((pairs[0].min, pairs[0].max), (0, 2));
        assert_eq!((pairs[1].min, pairs[1].max), (3, 5));
        assert_eq!((pairs[2].min, pairs[2].max), (6, 9));
    }

    #[test]
    fn decimation_output_is_bounded_by_column_count() {
        let samples = vec![7u8; 4096];
        let count = decimate(&samples, &[], 100).count();
        assert_eq!(count, 100, "4096 samples reduce to the graph width");
    }

    #[test]
    fn isolated_spike_survives_in_its_column() {
        let mut samples = vec![0u8; 4096];
        samples[2000] = 15;
        // Column 48 covers 2000 when 4096 samples map to 100 columns.
        let pairs: Vec<MinMax<u8>> = decimate(&samples, &[], 100).collect();
        assert_eq!((pairs[48].min, pairs[48].max), (0, 15));
        assert!(
            pairs
                .iter()
                .enumerate()
                .all(|(column, pair)| column == 48 || pair.max == 0),
            "the spike appears in exactly one column"
        );
    }

    #[test]
    fn short_history_gives_one_pair_per_sample() {
        let pairs: Vec<MinMax<u8>> = decimate(&[5, 9, 1], &[], 10).collect();
        assert_eq!(pairs.len(), 3);
        assert_eq!(
            pairs.iter().map(|p| (p.min, p.max)).collect::<Vec<_>>(),
            [(5, 5), (9, 9), (1, 1)]
        );
    }

    #[test]
    fn decimation_reads_oldest_then_newest() {
        let pairs: Vec<MinMax<u8>> = decimate(&[1, 2], &[3, 4], 2).collect();
        assert_eq!(
            pairs.iter().map(|p| (p.min, p.max)).collect::<Vec<_>>(),
            [(1, 2), (3, 4)]
        );
    }

    #[test]
    fn decimation_handles_mixed_negative_samples() {
        let pairs: Vec<MinMax<f32>> = decimate(&[0.5, -1.0, 0.25], &[-0.25], 2).collect();
        assert_eq!(pairs.len(), 2);
        assert_eq!((pairs[0].min, pairs[0].max), (-1.0, 0.5));
        assert_eq!((pairs[1].min, pairs[1].max), (-0.25, 0.25));
    }

    #[test]
    fn decimation_of_nothing_is_empty() {
        assert_eq!(decimate::<u8>(&[], &[], 10).count(), 0);
        assert_eq!(decimate(&[1u8, 2], &[], 0).count(), 0);
    }

    #[test]
    fn mixed_extremes_of_a_short_ring() {
        let mut ring = MixedRing::new();
        ring.push_slice(&[0.25, -0.5, 1.0]);

        assert_eq!(
            ring.extremes(),
            Some(MinMax {
                min: -0.5,
                max: 1.0
            })
        );
    }

    #[test]
    fn mixed_extremes_span_the_wrap() {
        let mut ring = MixedRing::new();
        let mut first = vec![0.0f32; TRACE_CAPACITY];
        first[0] = 100.0; // overwritten by the extra samples below
        first[10] = -50.0; // stays in the oldest slice
        ring.push_slice(&first);
        let extra = 10; // not a multiple of the capacity, so write stays non-zero
        let mut second = vec![0.0f32; extra];
        second[5] = 50.0; // lands in the newest slice
        ring.push_slice(&second);

        assert_ne!(ring.write, 0, "the ring wrapped past capacity");
        let (oldest, newest) = ring.slices();
        assert!(
            !oldest.is_empty() && !newest.is_empty(),
            "both slices are live"
        );
        assert_eq!(
            ring.extremes(),
            Some(MinMax {
                min: -50.0,
                max: 50.0
            }),
            "the extremes span both slices and the wrapped-out spike no longer counts"
        );
    }

    #[test]
    fn empty_ring_has_no_extremes_and_renders_dashes() {
        let ring = MixedRing::new();

        assert_eq!(ring.extremes(), None);
        assert_eq!(format_extremes(None), "Min --  Max --");
    }

    #[test]
    fn extremes_are_formatted_signed_with_three_decimals() {
        let pair = MinMax {
            min: -0.62,
            max: 0.812,
        };

        assert_eq!(format_extremes(Some(pair)), "Min -0.620  Max +0.812");
    }

    #[test]
    fn frozen_monitor_holds_its_extremes() {
        let mut monitor = ApuMonitor::new();
        monitor.set_open(true);
        monitor.push_mixed(&[1.0, -1.0]);
        monitor.set_frozen(true);
        monitor.push_mixed(&[5.0, -5.0]);

        assert_eq!(
            monitor.mixed().extremes(),
            Some(MinMax {
                min: -1.0,
                max: 1.0
            }),
            "a frozen ring keeps the picture it held"
        );
    }

    #[test]
    fn clearing_history_resets_extremes() {
        let mut monitor = ApuMonitor::new();
        monitor.set_open(true);
        monitor.push_mixed(&[1.0, -1.0]);

        monitor.clear_history();

        assert_eq!(monitor.mixed().extremes(), None);
    }

    #[test]
    fn freeze_pauses_the_mixed_ring_and_unfreeze_resumes_in_place() {
        let mut monitor = ApuMonitor::new();
        monitor.set_open(true);
        monitor.push_mixed(&[1.0, 2.0]);

        monitor.set_frozen(true);
        assert!(monitor.is_frozen());
        monitor.push_mixed(&[3.0]);
        assert_eq!(
            monitor.mixed().len(),
            2,
            "frozen acquisition records nothing"
        );
        assert_eq!(monitor.mixed().slices(), (&[1.0, 2.0][..], &[][..]));

        monitor.set_frozen(false);
        monitor.push_mixed(&[3.0]);
        assert_eq!(monitor.mixed().len(), 3, "unfreezing resumes in place");
        assert_eq!(monitor.mixed().slices(), (&[1.0, 2.0, 3.0][..], &[][..]));
    }

    #[test]
    fn reopening_starts_unfrozen_and_empty() {
        let mut monitor = ApuMonitor::new();
        monitor.set_open(true);
        monitor.push_mixed(&[1.0]);
        monitor.set_frozen(true);

        monitor.set_open(false);
        assert!(!monitor.is_frozen(), "closing releases the held picture");
        monitor.set_open(true);
        assert!(!monitor.is_frozen(), "reopening starts unfrozen");
        assert_eq!(monitor.mixed().len(), 0, "reopening starts empty");
    }
}
