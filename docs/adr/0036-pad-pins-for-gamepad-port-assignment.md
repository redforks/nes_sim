# Pad Pins for gamepad-to-port assignment

## Context

ADR 0035 and the input-mapping work for #258 assigned gamepads to NES controller ports strictly by connection order: the first connected pad drove Controller 1 and the second Controller 2, with hotplug filling the first free slot. That is predictable for two identical pads plugged in a known order, but it gives the user no way to correct the order, no way to keep a particular pad on a particular port across reconnects, and no explanation when a pad lands on the wrong controller.

`gilrs` 0.11 exposes `Gamepad::uuid() -> [u8; 16]`, a stable per-device identity, and `Gamepad::name()`, a human-readable label that is not unique (two identical controllers share it). `GamepadId` is an opaque index and is not stable across reconnects. ADR 0035 explicitly rejected pinning a pad to a port by name or UUID; this ADR reverses that rejection now that the assignment UI exists and the user has asked for the choice.

## Decision

- Add a **Pad Pin** per **Pad Port**: an optional persisted `{ uuid, name }` assignment. The UUID is the identity. The name is only the label shown while the pad is absent.
- Both ports default to Automatic, which preserves connection-order assignment. `input.json` moves to schema version 2; a version 1 file migrates with Automatic pins and keeps its bindings.
- A pinned port is reserved for its pad. When the pad is absent, the port stays empty and the input window says `Waiting for <name>`; other connected pads fill only the remaining ports in connection order.
- When a pinned pad connects, it takes its port even if it connected later than another pad, and a pad already on another port is moved after releasing every NES button it held.
- One physical pad may be pinned to at most one port. The loader sanitizes a hand-edited duplicate (first port wins, the second becomes Automatic) and the dropdown refuses the second assignment with an inline message.
- The Input window gets one `Pad:` dropdown per controller: `Automatic`, each connected pad, and the current pin's label. Changing it persists immediately.
- Keyboard behavior is unchanged: a keyboard is a shared device with per-port bindings, not a pinned device. The same key still cannot drive two controllers.

## Considered Options

- **Pin by pad name.** Rejected: two identical controllers report the same name, so the pin would be ambiguous.
- **Pin by `GamepadId` or connection order.** Rejected: neither survives a reconnect.
- **Fall back to connection order while the pinned pad is absent.** Rejected: the port would churn, and the pinned pad would displace whichever pad had been using it on every reconnect.
- **Allow one pad to drive both ports.** Rejected: one physical pad would feed two NES controllers, which no player intends.
- **Clear a pin automatically after a disconnect.** Rejected: a pin exists to survive disconnects.

## Consequences

- `input.json` is version 2; version 1 files keep working through migration.
- A pinned port can sit empty while another pad is connected, by design; the status line names the awaited pad.
- Reassigning or losing a pad releases its held NES buttons, so no button sticks.
- The assignment policy is pure and unit-tested in `nes_gui/src/input.rs`; the `gilrs` adapter remains manually smoke-tested.
- ADR 0035's rejection of pinning is superseded, but its other decisions (unconditional `gilrs`, per-port mapping, JSON persistence) still hold.
