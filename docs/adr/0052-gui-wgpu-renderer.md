# GUI renderer: eframe wgpu

## Context

`nes_gui` drew the NES frame as an egui `Image` under eframe's `glow`
(OpenGL) renderer. The Video Filter (ADR 0053) needs a custom shader pass over
the frame with the final display size and NES-pixel geometry. egui's paint
callbacks (`egui_wgpu::CallbackTrait`) exist only on the wgpu backend, and
WGSL is the shader language the effort settled on, so the renderer had to
change.

eframe 0.38.1 pulls egui-wgpu 0.38.1, which requires wgpu 30.0.2, while the
workspace pinned wgpu 31.0.1 for `nescli`'s windowed sink. Cargo would have
built two wgpu versions and two sets of wgpu types.

## Decision

- **Hard switch, no dual backend.** Remove `glow` from the `nes_gui` eframe
  features, enable eframe's `wgpu` feature (keeping its default features), and
  delete the glow renderer. There is no transition period with both backends
  compiled.

- **One wgpu in the workspace: 30.0.2.** The workspace pin moves from 31.0.1 to
  30.0.2 to match egui-wgpu 0.38.1, and `nescli` migrates with it. The only
  source change the migration needed was deleting
  `texture_binding_view_dimension` from the frame texture descriptor in
  `nescli/src/wgpu/presenter.rs`; no feature, shader or MSRV change. A single
  `wgpu` entry in `Cargo.lock` is the acceptance.

- **The frame callback owns its GPU texture.** `egui_wgpu::CallbackTrait::paint`
  never sees the `Renderer`, so the 256x240 `Rgba8Unorm` frame texture, nearest
  sampler, bind group and pipelines live in `Renderer::callback_resources`
  (`FrameGpu`). The UI pass uploads the latest RGBA frame before painting the
  callback, so the same pass samples the current frame. Sampling an egui
  `TextureHandle` instead was rejected: a full `TextureHandle::set` allocates a
  new texture every frame (the bind group would lag one frame), and egui's
  texture bind-group layout is private.

- **The egui texture stays for the fallback.** `LoadState::Running` keeps its
  `TextureHandle` upload; it is the `Image::from_texture` path used when the
  callback is unavailable.

- **Fallback is shader-level only.** Pipeline creation runs inside a wgpu
  validation error scope. If wgpu rejects the shader, the app logs once and
  keeps drawing the plain egui image; there is no glow fallback. Failing to
  create the wgpu device at all is a startup error, not a fallback.

- **Colour handling stays gamma-space.** egui textures and the NES frame are
  gamma-encoded `Rgba8Unorm`. The callback samples nearest with `REPLACE`
  blend and writes the bytes through on non-sRGB targets; for an sRGB target it
  decodes to linear so the hardware re-encodes to the same bytes.

- **Parity checklist.** Before the switch is accepted, these must render as
  before: frame area; Rewind preview and overlay; status/failure overlays;
  fullscreen enter/exit; Fit and fixed Window Zoom; menu bar and the floating
  fullscreen menu; every settings window (Input, Hotkeys, Rewind, Font,
  Audio, Language, Palette, Zoom, APU Monitor); CJK font fallback; live APU
  monitor; idle inhibition. Audio and pacing are smoke-tested as well.

- **Performance bar.** At 4K fullscreen with the filter on, hold 60 fps with
  no dropped frames; the filter pass costs at most 2 ms of GPU time on the
  development machine, measured against filter off.

- **MSAA stays off.** eframe's default `NativeOptions` has no multisampling,
  so the callback pipelines use one sample. Enabling MSAA later must update
  their sample count too.

## Consequences

- `nes_gui` no longer depends on `egui_glow`; eframe now pulls egui-wgpu and
  wgpu, and `nescli` shares the same wgpu version.
- GPU resources are owned by the renderer's callback resources and dropped
  with it, not by the app struct.
- The app's frame path has two branches (callback, plain image), which the
  Video Filter tests cover.
- `pollster` is a direct dependency of `nes_gui` to await the error scope at
  pipeline creation.

## Alternatives

- **Keep glow and write the filter as a GLSL shader.** Rejected: the effort
  settled on WGSL and egui's paint callbacks are only implemented for wgpu.
- **Keep both backends during a transition.** Rejected: two render paths to
  test for no user-facing value.
- **Two wgpu versions in the workspace.** Rejected: duplicate builds and
  incompatible wgpu types between crates.
- **Draw the callback at the NES texture's native size and let egui scale the
  result.** Rejected: the filter needs final-display-resolution geometry for
  its scanlines and aperture mask.
