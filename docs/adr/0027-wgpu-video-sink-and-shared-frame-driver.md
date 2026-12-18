# wgpu video sink in a winit-owned window, and the shared frame driver

## Status

accepted; the SDL video sink and SDL-audio references are superseded by [0029](0029-remove-sdl-front-end.md)

## Context

`nescli run` had one windowed video sink: SDL2. SDL owned the window, the event pump and keyboard input, so a user with a working GPU stack but no usable SDL video could not run in a window, and there was no way to choose a GPU-backed window. Spec #240 adds `--video-out wgpu`.

Two design questions fell out of that:

1. **Who owns the main thread and the window?** winit's `EventLoop` must live on the main thread, `run_app` takes `&mut self` and does not return until the loop exits, and a wgpu `Surface` is created from a live window. The window cannot exist before the event loop resumes.
2. **Where does per-frame policy live?** The unified loop in `nescli/src/sdl/event_loop.rs` already carried movie source advancement, reset precedence, controller latching, fast-forward/idle skip, `ExecuteResult` handling, trim-after, extra-frames countdown, key-repeat gating and the throttle decision. A second winit loop that copied it would silently drift: a fix to trim or movie filtering in one sink would not reach the other.

`wgpu` and `winit` are optional dependencies behind a default-on `wgpu` feature, alongside `sdl`.

## Decision

### winit owns the main thread and the window

- `--video-out wgpu` runs `nescli::wgpu::run_wgpu_loop` (`nescli/src/wgpu/app.rs`, now a thin adapter over the shared winit front end in `nescli/src/window_app.rs`, ADR 0032). It creates the `EventLoop` and calls `event_loop.run_app`, so winit owns the main thread for the life of the run.
- The window is created in `resumed` (never earlier), at `WindowSpec` size `256*N x 240*N` from `--zoom`, with the interactive or playback title. `Presenter::new(window)` (`nescli/src/wgpu/presenter.rs`) then creates the wgpu instance, surface, adapter, device, queue and pipeline on that same thread.
- The surface is configured at creation and reconfigured on `WindowEvent::Resized`; the destination quad is refreshed from the new surface size. The quad always covers the whole window (no letterboxing).
- Every frame uploads the logical 1x 256x240 RGBA frame into one reused texture and draws one full-window quad with a nearest sampler. `PresentMode::Fifo` is kept, and a non-sRGB surface format is preferred so PPU bytes reach the display unchanged, matching the SDL path.
- Window close pushes `Action::Quit` (always honored, including movie mode), while Escape/F4 push `Action::KeyboardQuit { repeat, announce }`; the driver applies the keyboard-quit gate and prints the F4 message once. Movie mode filters every action except window close, so the wgpu path stays as deterministic as the SDL one.
- Under wgpu video, SDL is initialized only for audio when `--audio-out sdl` (`SdlSubsystems`); its video subsystem and event pump are never created, and `--audio-out none` skips SDL entirely. `--gamepad-overlay` remains record-only: it composites into `--output`, never into either window.

### The frame driver is extracted from the loop

- `FrameDriver` (`nescli/src/frame_driver.rs`) owns the per-frame policy and contains no SDL or winit types: apply queued actions, movie source advancement, reset precedence (`hard_reset` > `soft_reset`, plus `ShouldReset`), controller latch, fast-forward/idle skip, `ExecuteResult`, trim-after, extra-frames countdown, key-repeat gating and the throttle decision.
- Both front ends translate native events into one `Action` vocabulary (`Quit` for window/OS close, `KeyboardQuit { repeat, announce }`, `SoftReset`, `SaveState`, `LoadState`, `PressButton`, `ReleaseButton`); the driver applies them. Movie-mode filtering and hotkey repeat gating are written once in the driver: `action_allowed` keeps movie playback to window close only and drops repeated `KeyboardQuit`, and `state_hotkey_arms_action` gates F5/F7 repeats. Each front end still owns its native key translation and the first-press-only rule for controller keys; the shared `PadKey` table (`nescli/src/pad_key.rs`) backs both native pad mappings so they cannot drift.
- Pacing is returned as a decision (`Pacing { throttle, deadline }`), not performed by the driver: the SDL front end sleeps with `spin_sleep` to the deadline, while the winit front end maps it to `ControlFlow::WaitUntil` or `ControlFlow::Poll`. This is what lets a blocking sleeper and a non-blocking event loop share one policy.
- `nescli/src/sdl/event_loop.rs` keeps only SDL event translation, the sleeper and the shutdown-flag check; `nescli/src/wgpu/app.rs` keeps only the wgpu presenter adapter, while winit event translation lives in `nescli/src/window_app.rs` (ADR 0032).

## Considered Options

- **Two independent loops (copy the SDL loop into the winit app).** Rejected: movie decoding, reset precedence, trim/countdown and throttle policy would exist twice and drift; the policy tests would be duplicated or cover one sink only.
- **Drive winit from inside the SDL loop.** Rejected: winit's event loop must own the calling thread and `run_app` does not return until exit, so it cannot be nested inside another loop.
- **Run winit on a secondary thread.** Rejected: winit requires the event loop on the main thread (window creation is main-thread-only on macOS), and the wgpu surface is tied to the window's thread.
- **Let the driver sleep or poll itself.** Rejected: winit must not block the event loop in a sleep, so the front end has to apply the decision (`spin_sleep` for SDL, `ControlFlow` for winit). Returning `Pacing` keeps the driver testable without a clock or a window.
- **Keep hotkey/movie filtering in each front end.** Rejected: policy belongs beside the driver that applies the actions, leaving front ends as pure translation.
- **Draw the overlay into the wgpu window too.** Rejected: `--gamepad-overlay` is record-only by contract, and the wgpu window shows the clean frame like the SDL and terminal screens.
- **Use winit's default features.** Rejected: the defaults pull `sctk-adwaita`, whose `owned_ttf_parser` requirement is yanked and cannot resolve offline; winit is built with `default-features = false` and only `x11`, `wayland`, `rwh_06`.
- **Migrate the SDL sink to winit as well.** Out of scope: SDL keeps its window, event pump and audio queue unchanged.

## Consequences

- The frame policy (movie, reset, trim, fast-forward, hotkeys, throttle) exists once and is unit-tested once, without a window or GPU.
- Each front end stays small: SDL event translation plus `spin_sleep`; winit event translation plus `ControlFlow`.
- `--video-out wgpu` works with `--audio-out none` in a build without SDL (`--no-default-features --features wgpu`), while `--audio-out sdl` still initializes SDL audio only.
- The wgpu path is only manually smoke-tested (window, one ROM, one movie with `--output`, one `--audio-out none` run); geometry, key translation and driver policy are the CI-covered seams.
- The winit main-thread ownership is a hard constraint on future embedding: the wgpu sink cannot be nested inside another event loop.
- A resize reconfigures the surface and keeps the full-window quad; the picture always fills the window.
