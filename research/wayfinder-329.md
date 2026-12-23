# Research note: wgpu 31.0.1 → 30.0.2 downgrade impact on `nescli` (ticket #329)

## Bottom line

**A straight pin is viable. Exactly one source line breaks.** No shim is needed. I verified this in a throwaway copy (`/tmp/wgpu30check`, repo untouched): after changing the workspace pin and deleting one field initializer, `cargo check --workspace --all-features --offline` passes with wgpu 30.0.2 only.

## Current state

- Workspace pin: `Cargo.toml:48` → `wgpu = { version = "31.0.1", default-features = false, features = ["std", "vulkan", "wgsl"] }`.
- `nescli/Cargo.toml`: `wgpu = { workspace = true, optional = true }`, behind the default-on `wgpu` feature (also pulls `winit`).
- All wgpu use is in `nescli/src/wgpu/presenter.rs` (408 lines) plus the thin adapter `nescli/src/wgpu/app.rs`; `geometry.rs` is pure math with no wgpu types.
- `Cargo.lock` currently contains **two** wgpu stacks:
  - `wgpu 30.0.2` at `Cargo.lock:5340`, pulled by `egui-wgpu 0.38.1` (`Cargo.lock:1403`).
  - `wgpu 31.0.1` at `Cargo.lock:5368`, pulled by `nescli` (`Cargo.lock:2983`).
- `cargo tree -i wgpu@30.0.2` prints nothing in the default build (egui-wgpu is only in the lock, not the default feature tree), but the duplicate lock entries and duplicated `wgpu-core`/`wgpu-hal`/`wgpu-types`/`naga` builds are real whenever egui-wgpu is enabled.

## Concrete differences 31.0.1 → 30.0.2

### API (source)

Only one incompatibility against the code in `presenter.rs`:

- `wgpu-types-31.0.1/src/texture.rs:640` adds `TextureDescriptor::texture_binding_view_dimension: Option<TextureViewDimension>`; it does not exist in 30.0.2. `nescli/src/wgpu/presenter.rs:145` sets it to `None`. The field only matters on devices without `ARBITRARY_BINDING_VIEW_DIMENSIONS`; 30.0.2 infers the binding view dimension from the texture dimension/layer count, which is `D2` for this 2D frame texture. Removing the line has no behavioral effect here.

Everything else used by the presenter exists in both versions with identical field sets: `SurfaceConfiguration` (incl. `color_space`), `TextureViewDescriptor`, `SamplerDescriptor`, `MipmapFilterMode`, `BindGroupLayoutEntry`, `Extent3d`, `Origin3d`, `TexelCopyBufferLayout`, `TexelCopyTextureInfo`, `BufferDescriptor`, `RequestAdapterOptions` (incl. `apply_limit_buckets`), `DeviceDescriptor`, `RenderPipelineDescriptor` (incl. `multiview_mask`), `PipelineLayoutDescriptor` (incl. `immediate_size`), `RenderPassDescriptor`, `RenderPassColorAttachment` (incl. `depth_slice`), `CurrentSurfaceTexture`, and `Queue::present`.

### Features

No manifest feature change is required. Both versions provide `std`, `vulkan`, and `wgsl`, and the same three are enabled. 30.0.2 has an extra `parking_lot` feature that 31.0.1 removed; it is **not** enabled because the workspace sets `default-features = false` (in 30.0.2 `parking_lot` is part of the defaults). 31.0.1's `std` additionally enables `concurrent-queue/std` and `wgpu-sync/std`; 30.0.2's `std` has no equivalent extra deps.

### Dependency graph

- 30.0.2: `wgpu-core 30.0.2`, `wgpu-hal 30.0.2`, `wgpu-types 30.0.2`, `naga 30.0.2`, `wgpu-naga-bridge 30.0.2`, `wgpu-core-deps-windows-linux-android 30.0.2`.
- 31.0.1: same crates at 31.0.1 plus `wgpu-sync`, `concurrent-queue`, and the split `wgpu-core-deps-linux-android-bsd` / `wgpu-core-deps-windows`.
- After the downgrade the lock has a single wgpu version: `grep -c 'wgpu 31' Cargo.lock` is `0`, and `wgpu-sync` disappears. `wgpu 30.0.2` and `egui-wgpu`'s requirement unify.

### Shader

No change. `SHADER` (`presenter.rs:47-77`) is plain WGSL (`texture_2d<f32>`, `sampler`, `textureSample`, one vertex/fragment entry point). Both naga 30.0.2 and 31.0.1 accept it; there is no use of anything added in 31.

### MSRV

Identical: `rust-version = "1.87.0"` for both `wgpu` versions and `"1.87"` for both `wgpu-types`. `nescli` uses edition 2024 (needs 1.85); the toolchain here is rustc 1.100.1. No MSRV impact.

## Open risks

- 30.0.2 is the older major line; if 31.0.1 carried a bug fix relevant to Vulkan/Wayland presentation, the downgrade would lose it. Nothing in this presenter depends on 31-only behavior, and 30.0.2 is the version egui-wgpu 0.38.1 already targets, so it is a tested combination.
- The wgpu presenter path is only manually smoke-tested per `docs/adr/0027-wgpu-video-sink-and-shared-frame-driver.md:52`; CI covers geometry/key translation but not the GPU path. A windowed run is still required after the change.
- `Cargo.toml:83` comments "the workspace already pins wgpu 31 for nescli" and would become stale.

## Recommended migration order

1. `Cargo.toml:48`: change `31.0.1` → `30.0.2`; update the comment at `Cargo.toml:83` to say wgpu 30.
2. `nescli/src/wgpu/presenter.rs:145`: delete `texture_binding_view_dimension: None,`.
3. Re-resolve with `cargo update -p wgpu@31.0.1 --precise 30.0.2` (or just let `cargo check` rewrite the lock), then confirm `cargo tree -i wgpu` shows one version and `cargo tree -d` no longer lists a wgpu duplicate.
4. Run `just check` (fmt, clippy, unit + integration tests, feature matrix).
5. Manually run `nescli run --video-out wgpu` with a ROM and a movie/`--output` smoke case, per ADR 0027.
6. Commit only `Cargo.toml`, `Cargo.lock`, the one-line presenter change, and any doc comment update.

No compatibility shim, feature-flag change, or shader edit is warranted.
