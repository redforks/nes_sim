# Remove the SDL front end

## Status

accepted

## Context

`nescli` carried two complete window/audio stacks: SDL2 (`sdl` feature, default `--video-out sdl`, default `--audio-out sdl`) and wgpu/winit. SDL2 is a C library, so cross-compiling `nescli` (the Raspberry Pi target) required an aarch64 SDL2 sysroot and pkg-config setup. The wgpu and cpal sinks already cover the window and live-audio use cases, and the SDL path doubled the front-end surface (event pump, key mapping, presenter, audio queue) that had to stay in policy parity with the shared frame driver.

## Decision

- Remove the `sdl2` dependency, the `sdl` Cargo feature, and all SDL-only code.
- `--video-out` loses `sdl`; `--video-out wgpu` becomes the default. `--audio-out` loses `sdl`; `--audio-out cpal` becomes the default. Both keep the runtime rebuild hint when their feature is absent.
- Default features become `["wgpu", "cpal"]`; the checked matrix is none / wgpu / cpal / wgpu+cpal.
- The window-free pieces of the old `nescli/src/sdl/` tree move to top-level modules: `presentation.rs` (dimensions, upscale, overlay table), `render.rs` (`NesRender`), `video.rs` (`WindowSpec`, `VideoOut`) and `run_loop.rs` (the windowless driver loop). The SDL event pump, key translator, presenter and audio queue are deleted.
- The Pi cross-compile recipe drops the SDL2 library check. It still defaults to headless, with `cpal`/`wgpu` opt-in (each carries its own C dependencies: ALSA for cpal, X11/Wayland/GLES for wgpu).

## Considered Options

- **Keep SDL behind a non-default feature.** Rejected: the code, docs and parity tests stay, and the cross-compile setup stays in the tree for a path nobody builds.
- **Keep `sdl` as a CLI value that errors at runtime.** Rejected: dead aliases keep SDL in the help text and domain language; clap's invalid-value error is clearer.
- **Make the defaults feature-dependent (fall back to `none`).** Rejected: a silent fallback hides that the requested sink is unavailable; the existing runtime hint is explicit, and headless builds already had to pass sinks explicitly.

## Consequences

- Windowed runs always need the `wgpu` feature; live audio always needs `cpal`.
- SDL video and SDL audio output are gone: a system without a working wgpu backend loses the windowed path.
- ADRs 0027 (wgpu sink and shared driver) and 0028 (cpal sink) remain valid except for their SDL-specific parts, superseded here.
