//! Idle inhibition: keep the display awake while gameplay runs.
//!
//! The guard holds at most one OS assertion. It is driven once per pass from
//! the same conditions that decide whether emulation keeps running, so a
//! paused, rewinding, halted or minimized app releases the display again.

use std::panic::{AssertUnwindSafe, catch_unwind};

use log::warn;

/// Whether a pass with these states should keep the display awake.
pub(crate) fn should_inhibit(
    running: bool,
    config_open: bool,
    rewind_active: bool,
    minimized: bool,
    paused: bool,
) -> bool {
    running && !config_open && !rewind_active && !minimized && !paused
}

/// The OS side of one assertion. Tests implement this with a recording fake.
pub(crate) trait IdleInhibitor {
    /// The held assertion; dropping it releases the OS request.
    type Assertion;

    /// Take the assertion, or report why the OS refused.
    fn acquire(&mut self) -> Result<Self::Assertion, String>;

    /// Give the assertion back. Releases are best effort: a failing OS call
    /// must never take the game down.
    fn release(&mut self, assertion: Self::Assertion);
}

/// The real backend: a `keepawake` assertion over the display and the
/// system's idle timer.
#[derive(Default)]
pub(crate) struct SystemInhibitor;

impl IdleInhibitor for SystemInhibitor {
    type Assertion = keepawake::KeepAwake;

    fn acquire(&mut self) -> Result<Self::Assertion, String> {
        keepawake::Builder::default()
            .display(true)
            .idle(true)
            .reason("NES gameplay")
            .app_name("nes_gui")
            .app_reverse_domain("io.github.redforks.nes_gui")
            .create()
            .map_err(|error| error.to_string())
    }

    fn release(&mut self, assertion: Self::Assertion) {
        // keepawake's Drop unwraps its release call on Linux: a session bus
        // that is already gone must not panic the app during shutdown.
        let _ = catch_unwind(AssertUnwindSafe(move || drop(assertion)));
    }
}

/// Holds one assertion exactly while [`should_inhibit`] stays true.
pub(crate) struct IdleGuard<I: IdleInhibitor = SystemInhibitor> {
    inhibitor: I,
    held: Option<I::Assertion>,
    /// An acquire failed: stay quiet until the next off-to-on transition.
    failed: bool,
}

impl<I: IdleInhibitor> IdleGuard<I> {
    pub(crate) fn new(inhibitor: I) -> Self {
        Self {
            inhibitor,
            held: None,
            failed: false,
        }
    }

    /// Drive the assertion toward `wanted`: acquire on the off-to-on
    /// transition, release on the on-to-off one. A failed acquire is logged
    /// once and not retried until the next transition.
    pub(crate) fn sync(&mut self, wanted: bool) {
        if !wanted {
            if let Some(assertion) = self.held.take() {
                self.inhibitor.release(assertion);
            }
            self.failed = false;
            return;
        }
        if self.held.is_some() || self.failed {
            return;
        }
        match self.inhibitor.acquire() {
            Ok(assertion) => self.held = Some(assertion),
            Err(error) => {
                self.failed = true;
                warn!("idle inhibition unavailable: {error}");
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use std::cell::RefCell;
    use std::rc::Rc;

    use super::*;

    #[derive(Default)]
    struct Record {
        acquires: usize,
        releases: usize,
    }

    struct FakeInhibitor {
        record: Rc<RefCell<Record>>,
        refuse: bool,
    }

    struct FakeAssertion {
        record: Rc<RefCell<Record>>,
    }

    impl IdleInhibitor for FakeInhibitor {
        type Assertion = FakeAssertion;

        fn acquire(&mut self) -> Result<Self::Assertion, String> {
            self.record.borrow_mut().acquires += 1;
            if self.refuse {
                return Err("no session bus".to_owned());
            }
            Ok(FakeAssertion {
                record: Rc::clone(&self.record),
            })
        }

        fn release(&mut self, assertion: Self::Assertion) {
            assertion.record.borrow_mut().releases += 1;
        }
    }

    fn fake(refuse: bool) -> (IdleGuard<FakeInhibitor>, Rc<RefCell<Record>>) {
        let record = Rc::new(RefCell::new(Record::default()));
        let inhibitor = FakeInhibitor {
            record: Rc::clone(&record),
            refuse,
        };
        (IdleGuard::new(inhibitor), record)
    }

    #[test]
    fn inhibition_needs_running_visible_gameplay() {
        assert!(should_inhibit(true, false, false, false, false));
        for (running, config_open, rewind_active, minimized, paused) in [
            (false, false, false, false, false),
            (true, true, false, false, false),
            (true, false, true, false, false),
            (true, false, false, true, false),
            (true, false, false, false, true),
        ] {
            assert!(
                !should_inhibit(running, config_open, rewind_active, minimized, paused),
                "running={running} config={config_open} rewind={rewind_active} minimized={minimized} paused={paused}"
            );
        }
    }

    #[test]
    fn one_acquire_per_on_transition_and_one_release_per_off_transition() {
        let (mut guard, record) = fake(false);

        guard.sync(true);
        guard.sync(true);
        assert_eq!(record.borrow().acquires, 1);
        assert_eq!(record.borrow().releases, 0);

        guard.sync(false);
        guard.sync(false);
        assert_eq!(record.borrow().releases, 1);

        guard.sync(true);
        assert_eq!(record.borrow().acquires, 2);
    }

    #[test]
    fn a_refused_acquire_is_not_retried_until_the_next_transition() {
        let (mut guard, record) = fake(true);

        guard.sync(true);
        guard.sync(true);
        assert_eq!(record.borrow().acquires, 1);

        guard.sync(false);
        guard.sync(true);
        assert_eq!(record.borrow().acquires, 2);
    }
}
