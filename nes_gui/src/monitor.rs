//! APU Monitor state, kept independent of `egui` so it is unit-testable.
//!
//! The core APU owns the channel trace; the GUI owns this window state and a
//! separate rolling ring for the mixed output it already receives per frame.
//! Both use the same two-chronological-slice read shape, so the six graphs
//! can share one time window without copying.

/// Samples the GUI's mixed ring holds: the same ~93 ms window as the core
/// channel rings at the fixed APU rate.
pub const MIXED_CAPACITY: usize = 4096;

/// Fixed-capacity ring of mixed `f32` samples.
pub struct MixedRing {
    data: Box<[f32]>,
    write: usize,
    len: usize,
}

#[allow(dead_code)] // Fed now; the mixed graph in ticket #275 reads it.
impl MixedRing {
    fn new() -> Self {
        Self {
            data: vec![0.0; MIXED_CAPACITY].into_boxed_slice(),
            write: 0,
            len: 0,
        }
    }

    /// Append every sample of one frame; no allocation after construction.
    pub fn push_slice(&mut self, samples: &[f32]) {
        for &sample in samples {
            self.data[self.write] = sample;
            self.write = (self.write + 1) % MIXED_CAPACITY;
            self.len = (self.len + 1).min(MIXED_CAPACITY);
        }
    }

    /// Oldest part first, then the part after the wrap.
    pub fn slices(&self) -> (&[f32], &[f32]) {
        if self.len < MIXED_CAPACITY {
            (&self.data[..self.len], &[])
        } else {
            (&self.data[self.write..], &self.data[..self.write])
        }
    }

    pub fn len(&self) -> usize {
        self.len
    }

    pub fn is_empty(&self) -> bool {
        self.len == 0
    }

    fn clear(&mut self) {
        self.write = 0;
        self.len = 0;
    }
}

/// The Config > APU Monitor... window state: open flag plus the mixed ring.
///
/// Runtime-only (never persisted). Opening or closing clears the mixed
/// history, matching the core tap's enable/disable so the graphs stay
/// time-aligned; closing the window also drops the core trace.
#[derive(Default)]
pub struct ApuMonitor {
    open: bool,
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
    pub fn set_open(&mut self, open: bool) {
        if self.open != open {
            self.open = open;
            self.mixed.clear();
        }
    }

    /// Drop the mixed history without changing the open state (ROM load,
    /// hard reset).
    pub fn clear_history(&mut self) {
        self.mixed.clear();
    }

    /// Feed one frame's mixed samples while the monitor is open.
    pub fn push_mixed(&mut self, samples: &[f32]) {
        if self.open {
            self.mixed.push_slice(samples);
        }
    }

    #[allow(dead_code)] // Read by the mixed graph in ticket #275.
    pub fn mixed(&self) -> &MixedRing {
        &self.mixed
    }
}

impl Default for MixedRing {
    fn default() -> Self {
        Self::new()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn mixed_ring_wraps_in_order() {
        let mut ring = MixedRing::new();
        let pushed = MIXED_CAPACITY as u32 + 10;
        let samples: Vec<f32> = (0..pushed).map(|i| i as f32).collect();
        ring.push_slice(&samples);

        let (oldest, newest) = ring.slices();
        let values: Vec<f32> = oldest.iter().chain(newest).copied().collect();
        let expected: Vec<f32> = (10..pushed).map(|i| i as f32).collect();
        assert_eq!(values.len(), MIXED_CAPACITY);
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
        assert!(monitor.mixed().is_empty(), "closed monitor records nothing");

        monitor.set_open(true);
        monitor.push_mixed(&[1.0, 2.0]);
        assert_eq!(monitor.mixed().len(), 2);

        monitor.set_open(false);
        assert!(monitor.mixed().is_empty(), "closing clears history");

        monitor.set_open(true);
        assert!(monitor.mixed().is_empty(), "reopening starts fresh");
    }

    #[test]
    fn staying_open_keeps_the_history() {
        let mut monitor = ApuMonitor::new();
        monitor.set_open(true);
        monitor.push_mixed(&[1.0]);
        monitor.set_open(true);
        assert_eq!(monitor.mixed().len(), 1);
    }
}
