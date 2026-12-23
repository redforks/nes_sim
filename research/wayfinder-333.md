# Research note: headless wgpu testing for the Video Filter (#333)

## Answer

Yes, the WGSL Video Filter can be exercised headlessly, with no window and no surface: create a wgpu adapter/device, render the filter into an offscreen texture, copy it to a mapped buffer, and compare pixels. The practical split is:

- **Always in CI (`just check`)**: pure CPU logic plus WGSL parse/validation through `naga` (no GPU needed).
- **Opt-in GPU test**: one headless render/readback test behind `#[ignore]` and a dedicated `just` recipe, using a software Vulkan adapter (lavapipe) in CI.
- **Still manual**: final visual acceptance of the filter's look. Golden images pin what was accepted, not whether it looks right.

## What I verified locally

I built a throwaway probe in `/tmp` against **wgpu 30.0.2** (the version `egui-wgpu` 0.38.1 requires; `Cargo.lock:1388`, `Cargo.lock:5340`). On this Arch Linux machine (Mesa 26.3.2, NVIDIA + `vulkan-radeon` ICDs, `/dev/dri` present) a headless device worked:

- `wgpu::Instance::new(wgpu::InstanceDescriptor::new_without_display_handle())` (`wgpu-types-30.0.2/src/instance.rs:67`; `Instance::new` takes the descriptor **by value** in 30).
- `instance.request_adapter(&wgpu::RequestAdapterOptions::default())` with `compatible_surface: None`.
- `adapter.request_device(&wgpu::DeviceDescriptor { .. })` (30 takes only the descriptor).
- Render a fullscreen triangle into a 64x64 `Rgba8Unorm` texture, `copy_texture_to_buffer`, `map_async(Read)`, `device.poll(wgpu::PollType::wait_indefinitely())`, read back.

Adapter selected: `"AMD Ryzen 7 9700X 8-Core Processor (RADV RAPHAEL_MENDOCINO)"`, backend Vulkan, `device_type=IntegratedGpu`. Readback pixels matched the shader gradient exactly. In wgpu 30, `buffer.slice(..).get_mapped_range()` returns a `Result` (the current `nescli` code is written against 31).

**No software adapter is installed here**: `force_fallback_adapter: true` failed with `NotFound { ... no_fallback_backends: Backends(VULKAN) ... }`. This matters because a CI runner has no GPU. I also tried the GL backend: it found an adapter but `request_device` returned `RequestDeviceError { inner: Core(Device(Lost)) }`, so GL/llvmpipe is not the reliable CI path. Vulkan + lavapipe is.

## Adapter availability and CI

- **This environment**: real Vulkan GPUs work headlessly. Lavapipe is absent (`/usr/share/vulkan/icd.d` has only `nvidia_icd.json` and `radeon_icd.json`; Arch package would be `vulkan-swrast`).
- **CI**: a runner needs a Vulkan loader plus lavapipe. On Ubuntu: `mesa-vulkan-drivers libvulkan1` (provides `lvp_icd.x86_64.json` and `libvulkan_lvp.so`); on Arch: `vulkan-swrast`. Then `VK_ICD_FILENAMES=/usr/share/vulkan/icd.d/lvp_icd.x86_64.json`. wgpu treats lavapipe as a normal CPU Vulkan device; `RequestAdapterOptions::default()` finds it.
- The repo has **no in-tree CI workflow**. The gate is `just check` (`justfile:51`), which runs fmt, clippy, `cargo test --lib --workspace` (`justfile:24`), integration tests, and the `nescli` feature matrix. Putting an adapter-dependent test into `--lib` would break every machine without a Vulkan ICD.

## Existing test patterns

- `nescli/src/wgpu/geometry.rs:49` (`geometry`) with pure tests at `:90` is the model: all UV/quad arithmetic is testable without GPU or window.
- `nescli/src/wgpu/presenter.rs:398` tests only `present_mode_follows_pacing` (`:403`); the surface/device path is not tested. ADR 0027 records this explicitly (`docs/adr/0027-wgpu-video-sink-and-shared-frame-driver.md:52`): "The wgpu path is only manually smoke-tested … geometry, key translation and driver policy are the CI-covered seams."
- `nes_gui/src/lib.rs:317` (`set_frame_texture`) and `:2388` (`Image::from_texture`) are the current frame path; `nes_gui` has no `tests/` directory, only `#[cfg(test)] mod tests` at `nes_gui/src/lib.rs:3749`.

## Recommended test shape

**1. Always-on, no GPU (cheap).** In `nes_gui/src/video_filter.rs`:

```rust
pub(crate) const FILTER_WGSL: &str = include_str!("video_filter.wgsl");

#[cfg(test)]
mod tests {
    #[test]
    fn wgsl_parses_and_validates() {
        let module = naga::front::wgsl::parse_str(FILTER_WGSL).expect("WGSL parses");
        naga::valid::Validator::new(
            naga::valid::ValidationFlags::all(),
            naga::valid::Capabilities::all(),
        )
        .validate(&module)
        .expect("WGSL validates");
    }
}
```

`naga = { version = "30.0.2", features = ["wgsl-in"] }` as a dev-dependency (API: `naga-30.0.2/src/front/wgsl/mod.rs:86`, `naga-30.0.2/src/valid/mod.rs:372,733`). Also unit-test the CPU-side pieces the same way `geometry.rs` does: UV → NES-pixel geometry at 1x/2x/3x display sizes, filter catalog/parameter table, and the fallback decision (shader unavailable → plain frame).

**2. Opt-in GPU readback test.** Same `video_filter.rs` test module, `#[ignore]`:

```rust
#[test]
#[ignore = "needs a wgpu adapter; run with: just video-filter-gpu-test"]
fn scanline_filter_darkens_odd_rows() {
    // block_on: noop-waker helper, as in nescli/src/wgpu/presenter.rs:33
    let instance = wgpu::Instance::new(/* Vulkan-capable descriptor */);
    let adapter = block_on(instance.request_adapter(&wgpu::RequestAdapterOptions::default()))
        .expect("adapter (lavapipe in CI)");
    let (device, queue) = block_on(adapter.request_device(&wgpu::DeviceDescriptor {
        label: Some("video filter test"), ..Default::default()
    })).expect("device");
    // Source: 4x2 RGBA frame with two distinct NES pixels per row.
    // Target: 8x4 Rgba8Unorm, RENDER_ATTACHMENT | COPY_SRC.
    // Render the filter pass, then copy_texture_to_buffer (bytes_per_row = 8*4).
    // map_async(Read), device.poll(PollType::wait_indefinitely()), compare rows.
}
```

Assert invariants first (even/odd scanline relationship, aperture-mask column pattern, alpha preserved, passthrough identity within tolerance), not exact bytes. Then add golden comparison. A `just video-filter-gpu-test` recipe runs `cargo test -p nes_gui --lib -- --ignored` with the lavapipe ICD; it fails loudly when no adapter exists rather than silently skipping.

## Golden images

- Location: `testdata/video_filter/` at the repo root, matching the existing root fixture convention (`testdata/bk2/` is included from `nes_core/src/bk2/tests.rs:11-13`). Add a `README.md` documenting how each was produced. `nes_gui` can `include_bytes!("../../testdata/video_filter/...")`.
- Format: PNG via the workspace `image` crate (`Cargo.toml:20`, png feature), so a diff is visually inspectable; raw bytes are opaque.
- Maintenance: a `just update-video-filter-goldens` recipe that re-renders with `UPDATE_GOLDENS=1`; review the PNG diff in the commit. Compare with a small per-channel tolerance (e.g. ≤2) because shader float rounding differs across GPUs; exact match only if the test is pinned to lavapipe.

## Cost

- Pure CPU tests: hours, negligible runtime (same style as today).
- `naga` validation: ~1 hour; adds only a dev-dependency compile.
- GPU harness + first golden: roughly 1–2 days, including lavapipe CI setup, tolerance tuning, regeneration recipe, and documentation. Ongoing cost is re-baselining whenever the filter's look changes, plus occasional driver-dependent flakes.
- Manual visual check remains regardless; goldens cannot judge aesthetics.

## Risks

- wgpu 30 vs 31 API differences in the planned downgrade: the current 31 presenter sets `texture_binding_view_dimension`, which wgpu 30 does not have; `multiview_mask: Option<NonZeroU32>` exists on both versions' `RenderPipelineDescriptor` and `RenderPassDescriptor`, so it stays.
- No CI config exists in the repo, so "CI" means whatever external runner invokes `just check`; lavapipe must be installed there.
- `wgpu`'s `noop` backend feature can create a device but executes nothing, so it cannot substitute for lavapipe in pixel tests.

**Recommendation**: do the no-GPU tests as part of the normal gate, keep the GPU golden/readback test opt-in with lavapipe, and retain manual verification for the filter's visual acceptance.
