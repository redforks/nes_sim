//! The single owner of gameplay input freeze transitions.
//!
//! Pause, Rewind Mode, a blocking config window, Home View and focus
//! loss each used to stop emulation and suspend or clear input through
//! their own sequence, with mirrored per-source flags and a per-frame
//! pass repairing mismatches after the fact. This module replaces that
//! bookkeeping: callers send typed enter/leave requests per suspension
//! source (plus [`InputFreeze::clear_terminal`] for halt, unload, load,
//! reset and successful state replacement), the owner decides whether
//! the transition is accepted, and every live/frozen question is
//! derived from the active-source set instead of mirrored flags.
//!
//! The owner decides *when* suspend, preserve, reconcile or clear
//! happens; the operations themselves stay with their owners (the
//! keyboard/gamepad adapters, the Turbo resolver, Playback Speed, the
//! audio sink and the frame pacer), applied by `lib.rs` in the one
//! established order when a transition is accepted. Binding
//! resolution, PadPins, Turbo source counting and Zapper aim math do
//! not live here.

use std::collections::BTreeSet;

/// One suspension source that can freeze gameplay input.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub(crate) enum FreezeSource {
    /// The user Pause (Control menu or the PauseResume hotkey).
    Pause,
    /// Modal Rewind Mode.
    Rewind,
    /// A blocking Input/Hotkeys (or other modal config) window.
    BlockingConfig,
    /// Home View over a running machine.
    Home,
    /// Window focus loss. A clearing source, not a stepping freeze:
    /// emulation continues unfocused, but every hold is forgotten.
    FocusLoss,
}

impl FreezeSource {
    /// Sources that freeze emulation itself. [`FreezeSource::FocusLoss`]
    /// is excluded on purpose: an unfocused window keeps running, its
    /// input was simply cleared when the loss was entered.
    fn freezes_emulation(self) -> bool {
        !matches!(self, FreezeSource::FocusLoss)
    }

    /// Sources whose entry releases every machine button and preserves
    /// the suspended holds for a re-press on exit. Leaving one arms
    /// the pending keyboard re-press.
    fn preserves_holds(self) -> bool {
        matches!(self, FreezeSource::Pause | FreezeSource::Rewind)
    }
}

/// Whether an [`InputFreeze::enter`] request took effect.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum EnterOutcome {
    /// The source was newly activated; the caller applies the entry
    /// sequence exactly once.
    Entered,
    /// The source was already active; no entry sequence runs again.
    AlreadyActive,
    /// The combination is refused (Pause during Rewind Mode, Rewind
    /// during Pause, Home during Rewind Mode) with no side effect.
    Refused,
}

/// Whether a [`InputFreeze::leave`] request took effect.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum LeaveOutcome {
    /// The source was active and is now removed.
    Left,
    /// The source was not active; nothing changed.
    WasNotActive,
}

/// The derived freeze state: the set of active suspension sources,
/// whether a keyboard re-press is owed, and whether Home View owns
/// the active user pause.
#[derive(Debug, Default)]
pub(crate) struct InputFreeze {
    active: BTreeSet<FreezeSource>,
    /// A Pause/Rewind exit owes one re-press pass over the keyboard
    /// holds suspended at entry (`HeldKeys::resume` decides which are
    /// still physically down). Armed by leaving a preserving source,
    /// disarmed by a clearing source's entry or a terminal clear, and
    /// consumed by the first live pass.
    pending_key_resume: bool,
    /// Captured when Home View is entered: whether no user pause was
    /// active then, i.e. the pause Home caused is Home's to lift.
    /// A pre-existing user pause is never Home's to resume.
    home_owns_pause: bool,
}

impl InputFreeze {
    /// Request entry of `source`. Accepted combinations activate the
    /// source and return [`EnterOutcome::Entered`] so the caller runs
    /// the entry sequence once; a repeat request is
    /// [`EnterOutcome::AlreadyActive`]. Entering a clearing source
    /// (blocking config, focus loss) disarms any pending re-press:
    /// its clear forgets the suspended holds the re-press would use.
    pub(crate) fn enter(&mut self, source: FreezeSource) -> EnterOutcome {
        if self.active.contains(&source) {
            return EnterOutcome::AlreadyActive;
        }
        let refused = match source {
            FreezeSource::Pause => self.active.contains(&FreezeSource::Rewind),
            FreezeSource::Rewind => self.active.contains(&FreezeSource::Pause),
            FreezeSource::Home => self.active.contains(&FreezeSource::Rewind),
            FreezeSource::BlockingConfig | FreezeSource::FocusLoss => false,
        };
        if refused {
            return EnterOutcome::Refused;
        }
        if source == FreezeSource::Home {
            self.home_owns_pause = !self.active.contains(&FreezeSource::Pause);
        }
        if matches!(
            source,
            FreezeSource::BlockingConfig | FreezeSource::FocusLoss
        ) {
            self.pending_key_resume = false;
        }
        self.active.insert(source);
        EnterOutcome::Entered
    }

    /// Request exit of `source`. Leaving a preserving source (Pause,
    /// Rewind) arms the pending keyboard re-press; the caller applies
    /// the exit sequence (restore, pacing re-arm, Zapper reapply)
    /// only on [`LeaveOutcome::Left`].
    pub(crate) fn leave(&mut self, source: FreezeSource) -> LeaveOutcome {
        if !self.active.remove(&source) {
            return LeaveOutcome::WasNotActive;
        }
        if source.preserves_holds() {
            self.pending_key_resume = true;
        }
        if source == FreezeSource::Home {
            self.home_owns_pause = false;
        }
        LeaveOutcome::Left
    }

    /// Leave Home View, returning whether it owned the pause it
    /// caused (and therefore whether closing may lift that pause).
    pub(crate) fn leave_home(&mut self) -> bool {
        let owned = self.home_owns_pause;
        self.leave(FreezeSource::Home);
        owned
    }

    /// Terminal clear for halt, unload, load, reset-adjacent machine
    /// replacement and successful state replacement: every source
    /// ends, nothing is queued, and no re-press is owed to the next
    /// machine. Callers clear the held/Turbo/Speed state itself.
    pub(crate) fn clear_terminal(&mut self) {
        self.active.clear();
        self.pending_key_resume = false;
        self.home_owns_pause = false;
    }

    /// Whether `source` is currently active.
    pub(crate) fn contains(&self, source: FreezeSource) -> bool {
        self.active.contains(&source)
    }

    /// The one derived frozen state: any emulation-freezing source is
    /// active. Focus loss alone never freezes emulation.
    pub(crate) fn is_frozen(&self) -> bool {
        self.active.iter().any(|source| source.freezes_emulation())
    }

    /// Gameplay input is live exactly when nothing freezes it. (The
    /// Zapper gate additionally requires focus, a running machine,
    /// the Zapper owning Port 2 and no pointer over the GUI; focus
    /// loss is that gate's own condition, not a freeze source's
    /// stepping effect.)
    pub(crate) fn is_live(&self) -> bool {
        !self.is_frozen()
    }

    /// Whether a keyboard re-press pass is owed (see
    /// [`Self::pending_key_resume`]).
    pub(crate) fn pending_key_resume(&self) -> bool {
        self.pending_key_resume
    }

    /// Consume the pending re-press: returns whether one was owed and
    /// disarms it, so the resume runs at most once per freeze exit.
    pub(crate) fn take_pending_key_resume(&mut self) -> bool {
        std::mem::take(&mut self.pending_key_resume)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn frozen_state_is_derived_from_the_active_set() {
        let mut freeze = InputFreeze::default();
        assert!(freeze.is_live());
        assert_eq!(freeze.enter(FreezeSource::Pause), EnterOutcome::Entered);
        assert!(freeze.is_frozen());
        assert!(!freeze.is_live());
        assert_eq!(freeze.leave(FreezeSource::Pause), LeaveOutcome::Left);
        assert!(freeze.is_live());
    }

    #[test]
    fn focus_loss_alone_never_freezes_emulation() {
        let mut freeze = InputFreeze::default();
        assert_eq!(freeze.enter(FreezeSource::FocusLoss), EnterOutcome::Entered);
        assert!(freeze.contains(FreezeSource::FocusLoss));
        assert!(freeze.is_live(), "an unfocused window keeps running");
        assert_eq!(freeze.leave(FreezeSource::FocusLoss), LeaveOutcome::Left);
        assert!(freeze.is_live());
    }

    #[test]
    fn entering_an_active_source_again_changes_nothing() {
        let mut freeze = InputFreeze::default();
        assert_eq!(freeze.enter(FreezeSource::Rewind), EnterOutcome::Entered);
        assert_eq!(
            freeze.enter(FreezeSource::Rewind),
            EnterOutcome::AlreadyActive
        );
        assert!(freeze.is_frozen());
    }

    #[test]
    fn pause_and_rewind_refuse_each_other_without_side_effects() {
        let mut freeze = InputFreeze::default();
        assert_eq!(freeze.enter(FreezeSource::Rewind), EnterOutcome::Entered);
        assert_eq!(freeze.enter(FreezeSource::Pause), EnterOutcome::Refused);
        assert!(!freeze.contains(FreezeSource::Pause));
        assert!(freeze.is_frozen(), "the rewind freeze survives the refusal");

        let mut freeze = InputFreeze::default();
        assert_eq!(freeze.enter(FreezeSource::Pause), EnterOutcome::Entered);
        assert_eq!(freeze.enter(FreezeSource::Rewind), EnterOutcome::Refused);
        assert!(!freeze.contains(FreezeSource::Rewind));
        assert!(freeze.is_frozen());
    }

    #[test]
    fn home_is_refused_while_rewinding() {
        let mut freeze = InputFreeze::default();
        assert_eq!(freeze.enter(FreezeSource::Rewind), EnterOutcome::Entered);
        assert_eq!(freeze.enter(FreezeSource::Home), EnterOutcome::Refused);
        assert!(!freeze.contains(FreezeSource::Home));
    }

    #[test]
    fn leaving_a_preserving_source_arms_the_repress_once() {
        let mut freeze = InputFreeze::default();
        assert_eq!(freeze.enter(FreezeSource::Pause), EnterOutcome::Entered);
        assert!(!freeze.pending_key_resume());
        assert_eq!(freeze.leave(FreezeSource::Pause), LeaveOutcome::Left);
        assert!(freeze.pending_key_resume());
        assert!(freeze.take_pending_key_resume());
        assert!(!freeze.take_pending_key_resume(), "consumed exactly once");
        // Leaving an inactive source arms nothing.
        assert_eq!(
            freeze.leave(FreezeSource::Pause),
            LeaveOutcome::WasNotActive
        );
        assert!(!freeze.pending_key_resume());
    }

    #[test]
    fn leaving_home_config_or_focus_arms_no_repress() {
        let mut freeze = InputFreeze::default();
        for source in [
            FreezeSource::Home,
            FreezeSource::BlockingConfig,
            FreezeSource::FocusLoss,
        ] {
            assert_eq!(freeze.enter(source), EnterOutcome::Entered, "{source:?}");
            assert_eq!(freeze.leave(source), LeaveOutcome::Left, "{source:?}");
            assert!(!freeze.pending_key_resume(), "{source:?} arms nothing");
        }
    }

    #[test]
    fn a_clearing_entry_disarms_a_pending_repress() {
        let mut freeze = InputFreeze::default();
        assert_eq!(freeze.enter(FreezeSource::Rewind), EnterOutcome::Entered);
        assert_eq!(freeze.leave(FreezeSource::Rewind), LeaveOutcome::Left);
        assert!(freeze.pending_key_resume());
        assert_eq!(
            freeze.enter(FreezeSource::BlockingConfig),
            EnterOutcome::Entered
        );
        assert!(
            !freeze.pending_key_resume(),
            "config's clear forgets the suspended holds"
        );
    }

    #[test]
    fn terminal_clear_ends_every_source_and_queues_nothing() {
        let mut freeze = InputFreeze::default();
        assert_eq!(freeze.enter(FreezeSource::Pause), EnterOutcome::Entered);
        assert_eq!(freeze.enter(FreezeSource::Home), EnterOutcome::Entered);
        assert_eq!(freeze.enter(FreezeSource::FocusLoss), EnterOutcome::Entered);
        freeze.clear_terminal();
        assert!(freeze.is_live());
        assert!(!freeze.contains(FreezeSource::Pause));
        assert!(!freeze.contains(FreezeSource::Home));
        assert!(!freeze.contains(FreezeSource::FocusLoss));
        assert!(!freeze.pending_key_resume());
        assert!(!freeze.leave_home(), "a terminal clear forgets ownership");
    }

    #[test]
    fn home_owns_only_the_pause_it_caused() {
        // Running machine: Home entering captures ownership.
        let mut freeze = InputFreeze::default();
        assert_eq!(freeze.enter(FreezeSource::Home), EnterOutcome::Entered);
        assert!(freeze.leave_home(), "closing may lift its pause");
        assert!(!freeze.leave_home(), "ownership is consumed by leaving");

        // Pre-existing user pause: Home owns nothing.
        let mut freeze = InputFreeze::default();
        assert_eq!(freeze.enter(FreezeSource::Pause), EnterOutcome::Entered);
        assert_eq!(freeze.enter(FreezeSource::Home), EnterOutcome::Entered);
        assert!(!freeze.leave_home(), "the user pause stays the user's");
        assert!(
            freeze.contains(FreezeSource::Pause),
            "leaving Home never lifts a pause it did not cause"
        );
    }

    #[test]
    fn overlapping_sources_stay_frozen_until_the_last_leaves() {
        let mut freeze = InputFreeze::default();
        assert_eq!(freeze.enter(FreezeSource::Pause), EnterOutcome::Entered);
        assert_eq!(
            freeze.enter(FreezeSource::BlockingConfig),
            EnterOutcome::Entered
        );
        assert_eq!(
            freeze.leave(FreezeSource::BlockingConfig),
            LeaveOutcome::Left
        );
        assert!(
            freeze.is_frozen(),
            "closing config never resumes a user pause"
        );
        assert_eq!(freeze.leave(FreezeSource::Pause), LeaveOutcome::Left);
        assert!(freeze.is_live());
    }
}
