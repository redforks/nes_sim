# GUI Idle Inhibition During Gameplay

## Context

`nes_gui` plays through eframe 0.38 / winit 0.30, and neither exposes an
idle-inhibition command. A gamepad game, or a keyboard game during a long
cutscene, never touches the OS idle timer: the screensaver or display blanking
can hide the picture, and the machine can idle-sleep mid-level.

Each platform has its own mechanism: on Linux `org.freedesktop.ScreenSaver`
inhibition plus a logind `"idle"` inhibitor lock, on Windows
`SetThreadExecutionState(ES_DISPLAY_REQUIRED | ES_SYSTEM_REQUIRED)`, and on
macOS an `IOPMAssertion` with `PreventUserIdleDisplaySleep` and
`PreventUserIdleSystemSleep`. The assertion must be released whenever play
stops (user Pause, config window, Rewind Mode, halt, minimize) and on app exit.

`keepawake` 0.6.1 implements exactly these calls with RAII release. Its Linux
backend uses zbus 5, already in the dependency tree through eframe's accesskit
stack. Its Linux `Drop` unwraps the release D-Bus call, so a session bus that is
already gone could panic during shutdown.

## Decision

- **One dependency in `nes_gui` only.** `keepawake = "0.6.1"` is added to
  `nes_gui/Cargo.toml`; `nes_core` and the other crates are untouched.
  `SystemInhibitor` in `nes_gui/src/idle.rs` builds a display-plus-idle
  assertion with reason `"NES gameplay"`, app name `"nes_gui"` and reverse
  domain `"io.github.redforks.nes_gui"`. Its release wraps the drop in
  `catch_unwind` so keepawake's unwrap cannot take the app down.

- **One assertion, driven by one predicate.** `IdleGuard` holds at most one
  assertion and `sync(wanted)` acquires on the off-to-on transition and
  releases on the on-to-off one. The only policy is
  `should_inhibit(running, config_open, rewind_active, minimized, paused)`,
  where `running` is `LoadState::wants_repaint()` (a machine is loaded and
  not halted) and `paused` is the user Pause: while paused no frames are
  produced, so the assertion is released like for the other stop conditions
  above. There is no persisted setting: inhibition during play is always
  wanted.

- **Synced in both `ui` and `logic`.** The end of `App::ui` catches halt,
  config-window and Rewind Mode transitions: a halt requests no further pass,
  so a logic-only sync would leave the assertion held forever. `App::logic`
  catches the minimized case: eframe runs no `ui` pass while the window is
  hidden or minimized, but still runs logic for a requested repaint. Minimized
  state comes from `frame.winit_window().is_minimized()`, not egui's
  `ViewportInfo`, whose minimized field is only refreshed at init on macOS.

- **Failure is best effort and quiet.** A refused OS call is logged once at
  `warn` and not retried until the predicate goes false and true again. It
  never stops the game.

- **Test the policy, not the OS.** Unit tests cover the predicate truth table,
  one acquire per on-transition and one release per off-transition through a
  recording fake inhibitor, and a refused acquire not being retried. CI has no
  session bus, so no test takes a real assertion.

## Consequences

- The `nescli` wgpu window is not covered; it is a separate front end and can
  adopt the same module later.
- Inhibition is best effort: a compositor or OS policy may ignore or deny it.
- The dependency adds target-specific crates: zbus on Linux (already
  transitive), `windows` on Windows and `objc2-io-kit` on macOS.
- While minimized, the assertion is released within one pacing interval, on
  the logic pass that observes the minimize.
- A dead session bus at shutdown is contained instead of panicking.
