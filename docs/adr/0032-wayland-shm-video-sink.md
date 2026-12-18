# Wayland shm video sink reusing winit's window

## Context

`--video-out wgpu` already runs natively on Wayland (winit owns the window and wgpu presents into it), so `--video-out wayland` is not a workaround for missing Wayland support. It exists to present the logical 1x 256x240 frame through `wl_shm` and let the compositor perform the `--zoom` scaling with `wp_viewporter`, instead of baking an Nx frame or letting wgpu draw a scaled quad. winit still owns the window, the event loop and keyboard input, as it does for the wgpu sink.

Two Wayland rules constrain the design:

1. A `wl_surface` may have only one `wp_viewport`. winit already creates one whenever the compositor offers fractional scaling, and keeps its destination at the logical window size.
2. A subsurface cannot be used for this: winit never attaches a buffer to its toplevel for app-drawn windows, so the parent may never be mapped.

## Decision

`--video-out wayland` is a new `VideoOut` value behind a default-on `wayland` Cargo feature (Linux-target-gated dependencies on `wayland-client`, `wayland-protocols`, `rustix` and `memmap2`). `nescli/src/window_app.rs` holds the shared winit `ApplicationHandler` and a `WindowPresenter` seam; `nescli/src/wgpu/app.rs` and `nescli/src/wayland/app.rs` are thin sink adapters, and the key translation moved to `nescli/src/input.rs` so both sinks share it.

The Wayland presenter (`nescli/src/wayland/presenter.rs`) wraps winit's existing `wl_display` and `wl_surface` through a foreign-display backend, keeps two 256x240 shm buffers (XRGB8888 preferred, ARGB8888 fallback), and attaches each 1x RGBA frame with full-buffer damage. Buffer reuse follows `wl_buffer.release`; when both buffers are compositor-held the frame is dropped rather than blocking emulation. It reuses winit's `wp_viewport` when the compositor advertises `wp_fractional_scale_manager_v1`, and creates its own viewport only when winit has none. The window stays fixed at `256*N x 240*N`; `--zoom` sets both the window and the compositor destination. Without the feature or a Wayland session, the run fails before window creation with a hint.

## Considered Options

- **Use softbuffer for shm presentation.** Rejected: softbuffer sizes its buffers to the window and exposes no viewport, so it cannot deliver a 1x buffer scaled by the compositor; it would still need the same foreign-display wrap plus a second viewport owner.
- **Create our own `wp_viewport` unconditionally.** Rejected: protocol error when winit already has one (`wp_viewport for this surface already exists`).
- **Native Wayland front end (sctk) instead of winit.** Rejected: it duplicates seat/keyboard handling and the winit key translation the wgpu sink already uses, and the user asked for winit input.
- **Subsurface for our 1x buffer.** Rejected: the parent toplevel may never be mapped without a buffer from winit.
- **Host-bake Nx frames (the `NesRender` recording path).** Rejected: the point is compositor scaling, and it would spend CPU on an upscale the compositor can do.

## Consequences

- Zoom sharpness is the compositor's choice. Sway at integer scale uses nearest filtering (observed in a 4x screenshot: every 4x4 block uniform); a compositor with linear filtering will blur.
- The sink depends on winit's viewport ownership heuristic. If winit stops creating a viewport for fractional scaling, the fallback path already covers it, but the heuristic must be revisited on a winit upgrade.
- Presentation is manually smoke-tested under sway (window maps, 4x nearest blocks, movie mode exits cleanly); buffer packing, destination math and format choice are unit-tested.
- The shared winit front end is now the single place for window/key/close/pacing behavior; a third windowed sink only supplies a `WindowPresenter`.
