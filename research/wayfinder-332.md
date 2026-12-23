# Research note: #332 egui-wgpu paint callbacks, texture access, colour space

## Repo state (important scoping fact)
`nes_gui` builds eframe 0.38.1 with `default-features = false` and the **glow** renderer, not wgpu: `/home/forks/nes/nes_sim/Cargo.toml:82-92`. With no `wgpu` feature, `Frame::wgpu_render_state()` returns `None` (`eframe-0.38.1/src/epi.rs:997-999`) and eframe does not re-export `egui_wgpu` (`eframe-0.38.1/src/lib.rs:162`). A wgpu paint callback therefore requires either adding eframe's `wgpu` feature (`eframe-0.38.1/Cargo.toml:104-111`) or depending on `egui-wgpu` directly. Version fact: egui-wgpu 0.38.1 requires wgpu 30.0.2 (`~/.cargo/registry/src/*/egui-wgpu-0.38.1/Cargo.toml`), while the workspace currently pins wgpu 31.0.1 for `nescli` (`Cargo.toml:47-53`). The map settles on downgrading the workspace pin to 30.0.2.

Current frame path: 256×240 RGBA (`FRAME_WIDTH`/`FRAME_HEIGHT`, `nes_gui/src/lib.rs:75-77`), uploaded with `TextureHandle::set(ColorImage::from_rgba_unmultiplied(...), TextureOptions::NEAREST)` (`nes_gui/src/lib.rs:317-320`); texture created via `ctx.load_texture("nes_frame", ..., TextureOptions::NEAREST)` (`:1824-1828`). `frame_rect` (`:338-355`) computes the on-screen rect in points (Fit or fixed N physical px per NES pixel).

## CallbackTrait lifecycle
`egui-wgpu-0.38.1/src/renderer.rs:88-121`:
```rust
fn prepare(&self, device: &wgpu::Device, queue: &wgpu::Queue,
    screen_descriptor: &ScreenDescriptor, egui_encoder: &mut wgpu::CommandEncoder,
    callback_resources: &mut CallbackResources) -> Vec<wgpu::CommandBuffer>;
fn finish_prepare(&self, device: &wgpu::Device, queue: &wgpu::Queue,
    egui_encoder: &mut wgpu::CommandEncoder,
    callback_resources: &mut CallbackResources) -> Vec<wgpu::CommandBuffer>;
fn paint(&self, info: PaintCallbackInfo,
    render_pass: &mut wgpu::RenderPass<'static>,
    callback_resources: &CallbackResources);
```
- `Callback(Box<dyn CallbackTrait>)` (`:29`); build with `Callback::new_paint_callback(rect, callback)` (`:33-42`) and add it as a shape: `ui.painter().add(egui_wgpu::Callback::new_paint_callback(rect, cb))`.
- `CallbackResources` is `type_map::concurrent::TypeMap` on native (`:16`), `type_map::TypeMap` on wasm without `fragile-send-sync-non-atomic-wasm` (`:22`).
- **Ownership:** `Renderer.callback_resources` is a public field (`:270`), and `Renderer` lives in `RenderState.renderer: Arc<RwLock<Renderer>>` (`egui-wgpu-0.38.1/src/lib.rs:129`). It persists for the whole renderer lifetime, not per frame. `prepare`/`finish_prepare` get `&mut`; `paint` gets `&`.
- **Ordering:** in `egui-wgpu/src/winit.rs:870-894` texture deltas are applied, then `Renderer::update_buffers` runs every `prepare` (`renderer.rs:1168-1181`) then every `finish_prepare` (`:1184-1190`), then the pass, then `Renderer::render` calls `paint` (`:683`). All returned command buffers are submitted together. `prepare` order follows shape submission; `finish_prepare` always after all `prepare`.

## Viewport, geometry, uniforms
- `render` builds `PaintCallbackInfo { viewport: callback.rect, clip_rect, pixels_per_point, screen_size_px }` (`renderer.rs:653-658`), sets the scissor from `clip_rect` (`:618`), then `set_viewport(viewport_px.left_px, top_px, width_px, height_px, 0, 1)` (`:665-673`) before `paint`. After a callback `needs_reset = true`, so egui restores its own pipeline.
- `PaintCallbackInfo::viewport_in_pixels()` → `ViewportInPixels { left_px, top_px, from_bottom_px, width_px, height_px }` (`epaint-0.38.1/src/shapes/paint_callback.rs:45-49`, `epaint-0.38.1/src/viewport.rs:5-22`).
- **Caveat:** `prepare` does *not* get the callback rect or `PaintCallbackInfo`; it only gets `ScreenDescriptor { size_in_pixels, pixels_per_point }` (`renderer.rs:125-137`). Per-callback geometry (rect, zoom, pp) must be captured in the callback struct when created during `App::update`, and written to a uniform buffer in `prepare` (it has `queue`): `queue.write_buffer(&buf, 0, bytemuck::bytes_of(&u))`.
- Suggested uniform (16-byte aligned): `viewport_px: [f32;2]`, `pixels_per_point: f32`, `frame_px: [f32;2]` (256,240), `display_px: [f32;2]`, pad. The vertex stage can emit a fullscreen triangle from `@builtin(vertex_index)` and derive UV from `position.xy / display_px * frame_px`; nearest sampling plus integer scale keeps NES pixels square and crisp.

## Getting the wgpu texture / bind group for a TextureHandle
- `TextureHandle::id() -> TextureId` (`epaint-0.38.1/src/texture_handle.rs:66-68`); `TextureId::Managed(u64) | User(u64)` (`epaint-0.38.1/src/lib.rs:106-118`).
- `Renderer::texture(&self, id: &TextureId) -> Option<&Texture>` (`renderer.rs:861-863`), where
  `Texture { texture: Option<wgpu::Texture>, bind_group: wgpu::BindGroup, options: Option<TextureOptions> }` (`:162-173`).
- From the app: `frame.wgpu_render_state()` gives `RenderState { device, queue, target_format, renderer, .. }` (`egui-wgpu/src/lib.rs:105-129`), then `render_state.renderer.read().texture(&handle.id())`.
- `register_native_texture(device, &TextureView, FilterMode) -> TextureId` (`renderer.rs:870-889`) and `register_native_texture_with_sampler_options` (`:920`) let you register your own texture view; the map entry then has `texture: None` but a usable `bind_group`.
- **Cannot look it up in `paint`:** `paint` only receives `&CallbackResources`, never `&Renderer`. Capture the `bind_group` (it is `Clone` in wgpu 30.0.2: `wgpu-30.0.2/src/api/bind_group.rs:11-12`) or texture view during `update()` and stash it in `callback_resources` or the callback struct.
- **Staleness risk:** a full `TextureHandle::set` is `ImageDelta::full` (`pos: None`), and `Renderer::update_texture` allocates a *new* `wgpu::Texture` each time (`renderer.rs:773-795`). Since `App::update` runs before that upload, a bind group captured there samples the previous frame. `set_partial` (`pos: Some`) reuses the texture and, with unchanged options, the bind group (`:738-762`).
- Reusing egui's bind group requires your group-1 layout to match its private `texture_bind_group_layout`: binding 0 `texture_2d<f32>`, 1 `sampler`, 2 `uniform vec4<u32>` (`src/egui.wgsl:98-118`). That layout is not exposed; creating your own bind group from the texture view + your own sampler is simpler.

## Colour space
- egui textures are `wgpu::TextureFormat::Rgba8Unorm` (`renderer.rs:790`) — **not** sRGB; bytes are gamma-encoded (egui `Color32` is premultiplied gamma).
- The target is `RenderState.target_format` from `preferred_framebuffer_format` (`egui-wgpu/src/lib.rs:454`), which prefers `Rgba8Unorm`/`Bgra8Unorm` (non-sRGB). egui picks `fs_main_gamma_framebuffer` for non-sRGB targets and only converts linear↔gamma for sRGB targets (`renderer.rs:438-445`; `src/egui.wgsl:174-201`).
- **Faithful passthrough:** sample `Rgba8Unorm`, nearest, clamp; write the same gamma values to a non-sRGB target with `BlendState::REPLACE` (frame alpha is 255, so avoid egui's premultiplied alpha blend). Do not use `Rgba8UnormSrgb` and do not linearize. If `target_format.is_srgb()`, convert gamma→linear before output (or write through an sRGB view) or colours will be wrong.

## Resource creation / teardown
- Create pipeline, sampler, uniform buffer and bind group lazily in `prepare` when `callback_resources.get::<NesGpu>()` is `None`, then `insert` (`type-map-0.5.1/src/lib.rs:131-176`). Don't recreate per frame.
- Pipeline must match the pass: colour format `target_format`, `multisample.count = NativeOptions.multisampling.max(1)` (`RendererOptions.msaa_samples`, `renderer.rs:186`; eframe sets it at `eframe-0.38.1/src/native/wgpu_integration.rs:241-249`; default 0 → 1), and `depth_stencil` only if `NativeOptions.depth_buffer/stencil_buffer` are set (default none).
- `paint` must set its own pipeline/bind groups/buffers; the egui pipeline state is not valid inside a callback.
- Teardown: `callback_resources.remove::<NesGpu>()` drops the wgpu handles. egui-managed textures are freed when the last `TextureHandle` drops (`texture_handle.rs:25-32` → `Renderer::free_texture`, `renderer.rs:851-855`).

## Recommendation
1. Confirm scope with #328/#335: this requires switching `nes_gui` to eframe's wgpu backend (or adding a wgpu viewport), since it is glow today.
2. Prefer owning the 256×240 `Rgba8Unorm` NES texture inside `CallbackResources` and `queue.write_texture` in `prepare`, rather than sampling an egui `TextureHandle`. It avoids the one-frame bind-group staleness and the private bind-group layout. Use the `TextureHandle` route only with `set_partial`, or accept the lag.
3. Keep the whole path gamma-space (`Rgba8Unorm` in and out, nearest, `REPLACE` blend), and derive geometry uniforms from `frame_rect` + `PaintCallbackInfo`/`ScreenDescriptor` as described above.
