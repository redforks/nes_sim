# Present mode follows pacing in the wgpu sink

## Status

accepted

## Context

The wgpu presenter configured its surface once with `PresentMode::Fifo`. FIFO
queues presented frames and pops one per vertical blank, which is exactly what
throttled playback wants: smooth, no tearing. But the shared frame driver also
runs unthrottled (`--no-throttle`, auto fast-forward, idle skip). There the
emulator produces frames faster than the display refreshes, and FIFO caps the
whole loop at the monitor's refresh rate, so fast-forward speed is the display
Hz rather than emulation speed.

The presenter could not react to this: the pacing decision belongs to
`FrameDriver` (it returns `Pacing { throttle, deadline }`), and the winit front
end applied it only as `ControlFlow::WaitUntil`/`Poll`.

## Decision

- The pacing decision is passed into the presenter (`WgpuApp::present_frame`
  forwards `Pacing::throttle`).
- `Presenter::set_pacing` selects `PresentMode::Immediate` while unthrottled
  and `PresentMode::Fifo` while throttled, and reconfigures the surface only
  when the mode actually changes.
- Immediate support is checked once against the surface capabilities at
  creation. Without it the sink stays on FIFO, which every surface supports.
- The selected mode lives in the `SurfaceConfiguration`, so resize keeps it; a
  presenter recreated after suspension starts on FIFO and re-applies pacing on
  the next frame.

## Considered Options

- **Always FIFO.** Rejected: it caps fast-forward at the display refresh.
- **Mailbox when unthrottled.** Rejected: on many compositors mailbox still
  waits for a vertical blank, so it buys less than it appears to; Immediate is
  the mode that actually removes the cap.
- **Always Immediate.** Rejected: normal playback would tear for no benefit.
- **`AutoNoVsync`.** Rejected: it hides the choice in the backend and may
  still resolve to FIFO; explicit Immediate with a checked fallback is
  predictable.

## Consequences

- Unthrottled playback presents as fast as the surface accepts, and may tear
  while the user asked for no throttle. Throttled playback is unchanged (vsync,
  no tearing).
- One surface reconfigure happens on each throttle transition, never per
  frame.
- Immediate availability varies by platform and driver; the FIFO fallback keeps
  behavior correct everywhere.
