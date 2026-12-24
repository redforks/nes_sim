# Turbo latches and frame-quantized autofire

> The rejection of hold-based turbo below is superseded by [ADR 0055](0055-hold-turbo-mode.md), which adds direct Hold (hold the Turbo binding alone; no modifier) as an opt-in per-Pad-Port Turbo Mode beside the Latch default. The rest stands.

## Context

The Eframe Front End (`nes_gui`) has a per-port **Input Mapping** with a keyboard and a gamepad **Binding** for every NES button (ADR 0035), plus **Pad Pins** (ADR 0036). Players want a **Turbo** key for NES A and B on both **Pad Ports**: a toggle that makes the button fire repeatedly instead of being held.

Two properties of the existing design constrain the answer:

- The NES controller stores one bit per button (`press` sets it, `release` clears it). Turbo edges and normal edges cannot be forwarded independently: a turbo release would clear a normal press that is still held.
- The front end steps zero to three emulated frames per repaint (`FramePacer`), so a wall-clock turbo timer would not line up with the frames it is supposed to affect, and it would keep running while emulation is paused.

The user's rule was explicit: the turbo state locks after the turbo button is pushed, and it is released by pushing that button again or by pushing the corresponding normal button.

## Decision

- Turbo is a dedicated latch per **Pad Port** and per button A/B. Each port profile persists two turbo slots, each holding an optional keyboard key and an optional gamepad button. Gamepad defaults are `LeftTrigger` for Turbo A and `RightTrigger` for Turbo B on both ports; keyboard turbo defaults to unbound. `input.json` moves to schema version 3; version 1 and 2 files migrate with these defaults.
- A fresh turbo press toggles the latch (OS key repeats are ignored). Latching starts the ON phase immediately. A turbo press while the corresponding normal button is held is ignored. The latch alternates three emulated frames ON and three OFF, a 50% duty at ten state changes per second on NTSC.
- The front end resolves A/B once per emulated frame: `resolved = normal held OR turbo phase ON`. It emits a controller edge only when the resolved state changes, so turbo can never clear a normal press and normal input can never strand a turbo release. Other six buttons keep the existing edge path.
- Normal A/B presses are counted rather than stored as one flag, because keyboard and gamepad can both drive the same NES button. A normal press clears that port/button's turbo latch.
- Turbo bindings share the normal bindings' conflict namespace: keyboard globally across ports and cells, gamepad within one port. Captures refuse a taken input; loading sanitizes duplicates with normal cells first, then Turbo A and Turbo B. `Escape` stays reserved for capture cancel.
- The Input window gets a separate Turbo section per controller with Turbo A and Turbo B rows, each with keyboard and gamepad cells.
- Latches clear when the Input window opens or closes, on ROM load, halt, window focus loss and pad loss. Clearing emits a release only when no normal input still holds the button.
- The status bar appends a `| Turbo: P1 A, P2 B` suffix while any latch is active, in port then A/B order, reflecting the latch rather than the current phase.

## Considered Options

- **Hold a modifier (Turbo + A) instead of latching.** Rejected: the user asked for a locked toggle released by a second press, and a modifier cannot stay locked after release. (Superseded in part by [ADR 0055](0055-hold-turbo-mode.md): direct hold — the Turbo binding alone, still no modifier — was later added as the opt-in Hold mode; the modifier variant itself remains rejected.)
- **One Turbo key per port for whichever button was pressed last.** Rejected: two buttons need independent latches, and "the corresponding normal button" only makes sense per button.
- **Wall-clock 100 ms timer.** Rejected: it desynchronizes from emulated frames, keeps firing while paused, and makes tests time-dependent. Frame counting is deterministic and pauses with the machine.
- **Ten full ON/OFF cycles per second.** Rejected interpretation: it doubles the requested rate; ten state changes per second is the plain reading of "toggle ten times in a second".
- **Forward turbo edges beside normal edges.** Rejected: the shared controller bits make a turbo release erase a held normal press.
- **Keyboard-only turbo.** Rejected: gamepads are first-class in this front end, and triggers are the natural turbo buttons.
- **Append turbo cells to the A/B rows.** Rejected: four cells per row is unreadable; a separate Turbo section keeps the existing rows unchanged.
- **Show the current phase in the status bar.** Rejected: a 10 Hz flicker is noise; the latch state is what the player needs to see.

## Consequences

- `input.json` is version 3; older files still load through migration.
- Turbo is runtime state only, never persisted: a restart starts with no latch.
- The resolver adds per-port A/B normal-hold counts and phase counters to the front end; the pure part lives in `nes_gui/src/input.rs` and is unit-tested.
- The Input window clears latches, so the status indicator is the only live turbo surface.
- Rewind Mode preserves latches across its pause (ADR 0049), and a user Pause preserves them the same way. Every other clear point still applies.
- A hand-edited file with the same key as a normal and a turbo cell keeps the normal cell; the turbo cell loads unbound.
