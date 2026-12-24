# Hold Turbo Mode beside the Latch default

## Status

accepted; supersedes the hold-rejection clause of [0037](0037-turbo-latches-and-frame-quantized-autofire.md)

## Context

ADR 0037 made Turbo a per-**Pad Port** latch for NES A and B: a fresh Turbo
press toggles autofire until the binding is pressed again or the corresponding
normal button is pressed. ADR 0037 considered and rejected holding a modifier
(Turbo + A) because the requested behavior was a locked toggle that stays on
after release. Direct hold — holding the Turbo binding **alone** — was not
considered there.

Some players expect arcade-style hold-to-fire instead: autofire runs only
while the Turbo input is physically held, and releasing it stops immediately,
with no unattended autofire after a brief squeeze (#356). Per-port choice
matters: two players sharing one session may want different behavior.

## Decision

- **Per-Pad-Port Turbo Mode, Latch by default.** Each port's **Input Mapping**
  carries a Turbo Mode (`Latch` or `Hold`) governing both its keyboard and
  gamepad Turbo A/B bindings. There is no per-device or per-slot mode. Latch is
  the default everywhere, including settings files that store no mode, so
  existing players see no behavior change until they opt in. The mode persists
  per port in the shared GUI settings; runtime turbo state never persists.
- **Hold is direct, not a modifier.** In Hold mode, holding a Turbo A/B
  binding alone autofires the assigned NES button; no normal A/B press is
  required to enter turbo. Releasing every bound source for that slot exits
  turbo. This is the variant ADR 0037 did not consider; its rejection of
  modifier semantics (Turbo + A) stands — nothing here implements a modifier.
- **Rate, resolver and lifecycle are unchanged from ADR 0037.** Autofire stays
  frame-quantized at three emulated frames ON and three OFF, starting in the
  ON phase on fresh engagement. The per-frame resolver is unchanged in shape:
  `resolved = normal held OR turbo phase ON`, emitting an edge only on change.
  One slot's keyboard and gamepad sources OR together through engage/disengage
  source counting: the first source to engage starts the phase, a second
  source joining does not restart it, and turbo stays engaged until both
  release. The clear points (config window, focus loss, pad loss, halt, ROM
  load) end Hold turbo exactly as they end latches, and Rewind Mode and a
  user Pause preserve an active Hold's state and phase as they preserve
  latches — including clearing a port whose pad is lost during Rewind or
  during a user Pause. A binding still physically
  held across a config pause does not engage until it is released and pressed
  again. Only the normal-input interaction differs by mode: in Latch mode a
  normal press clears the latch and a Turbo press while normal A/B is held is
  ignored; in Hold mode a normal press simply ORs into the resolver and never
  cancels a held turbo, so a physically held button is never released by turbo
  state.
- **No status indicator for Hold.** The status-bar Turbo suffix continues to
  show active Latch turbo only, exactly as today. Hold state is already
  physically evident to the player holding it, and an unattended latch is the
  state that needs announcing.
- **Scope stays A/B.** Turbo applies only to NES A and B, with the existing
  slots, defaults (gamepad left/right triggers; keyboard unbound) and conflict
  namespace. Selecting a mode beside the bindings it governs — a Turbo Mode
  selector in each controller's Turbo section of the Input window, persisted
  immediately like other bindings — changes no binding. Switching a port's
  mode clears that port's active turbo state. No emulation-core change: turbo
  still resolves into ordinary controller edges in the front end.
- **Glossary.** Turbo is the umbrella term for A/B autofire under a per-port
  Turbo Mode; Latch and Hold are the two modes.

## Considered Options

- **Replace the latch with Hold.** Rejected: the latch is the established
  default and suits players who want unattended autofire. Hold is added
  beside it as an opt-in, per port.
- **Modifier semantics (hold Turbo + normal button).** Rejected again, as in
  ADR 0037: it requires a second simultaneous input and does not give the
  trigger itself the fire role players asked for. Direct hold alone provides
  that.
- **Per-device or per-slot mode.** Rejected: one mode per Pad Port covering
  keyboard and gamepad A/B is the whole decision; splitting it further would
  multiply settings without a player-visible need.
- **A status-bar or overlay indicator for Hold.** Rejected: the holding hand
  is the indicator. The suffix exists to announce unattended latches.
- **Analog trigger thresholds or a configurable rate.** Rejected as out of
  scope: bindings remain digital, and the 3-frames/3-frames frame-quantized
  rate is shared by both modes.

## Consequences

- The Input Mapping settings gain an optional per-port `turbo_mode`; an
  absent or unrecognized value loads as Latch, and unrelated loader behavior
  is unchanged. The Input window gains a per-controller Turbo Mode selector
  with English and Simplified Chinese strings.
- The resolver gains mode-aware engage/disengage hold state alongside the
  latch, and the device layers (gamepad poll, keyboard routing) translate
  physical level changes into engage/disengage edges for Hold while keeping
  press toggles for Latch. OS key repeats never restart the phase; the
  modified-key gate for keyboard Turbo presses is preserved in both modes.
- ADR 0037 remains in place; only its rejection of hold-based turbo is
  superseded, annotated in place. Its rate, resolver, persistence-of-bindings
  and lifecycle decisions stand for both modes.
- Tests extend the existing seams: resolver edge sequences for Hold (direct
  autofire, release exit, normal-press OR-masking, phase restart on
  re-engagement, dual-source no-restart), gamepad poll and keyboard routing
  level/resync behavior, settings round-trips, and the Latch-only status
  suffix. No movie/session format or other front end changes.
