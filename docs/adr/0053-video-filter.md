# Video Filter

> The single-pass decision and the canonical-2x virtual grid are superseded by [ADR 0058](0058-video-filter-native-scales.md). The rest stands.

## Context

`nes_gui` has two independent presentation choices already: the Video Palette
maps NES colour indices to RGB (ADR 0047), and Window Zoom scales the 1x frame
(ADR 0051). A CRT-like look is neither: it is an effect applied over the
palette-applied frame at display time. It needs final-display-resolution
geometry to place scanlines and a phosphor mask, and it must never change
emulation or a save state.

## Decision

- **Vocabulary.** **Video Filter** is the effect; **Filter Selection** is the
  persisted choice, mirroring Palette Selection. Avoid "shader",
  "post-process" alone, and "filter setting" for the saved text.

- **One named filter at a time, never a chain.** The catalog is `off`,
  `scanlines`, `crt-lite`, `crt-arcade`, `lcd-grid`, `scale2x`, `hq2x`,
  `xbr`, `2xsai` and `super-eagle`, with stable kebab-case IDs. New filters
  are new IDs.

- **Schema: one flat string.** `[video] filter` in the shared
  `settings.toml`, beside `[video] zoom`, default `"off"`. No parameters:
  `[video.filters.<id>]` is reserved for a knob a later prototype proves worth
  exposing.

- **Saved-value handling.** An unknown ID falls back to `off`, logs once at
  debug, and is kept on disk without a rewrite, so a hand edit or a newer
  build's choice survives. A malformed `[video]` value falls back to `off`
  with the shared Store warning. A save merges, keeping `zoom` and unknown
  keys.

- **Menu only.** Config > Video Filter, after Zoom, with a radio entry per
  filter. Translation keys are `menu.config.video_filter` and
  `menu.config.video_filter.<id>`. No hotkey in this effort.

- **Applied to every frame in the frame area.** Live frames and Rewind
  previews (including the preview left by a commit or cancel) all draw through
  the same frame path, so the filter covers all of them. Overlays are drawn
  after the frame and are never filtered.

- **Drawn at final display resolution over the 1x texture.** The frame texture
  stays 256x240; the callback viewport is the frame rect in physical pixels.
  NES-pixel geometry is derived per fragment from `uv * 256x240` and
  `fwidth`, never from a separately passed scale.

- **Scale fades.** A scanline needs at least ~2 device pixels per NES row and
  a triad at least ~3 per NES column; below that the effect fades to the plain
  frame. At fixed 1x the filter is exactly a no-op.

- **The CRT-lite recipe** (settled by the #336 prototype, variant B):
  - `pos = uv * vec2(256, 240)`, `size = 1 / fwidth(pos)` in device pixels per
    NES pixel.
  - Scanline: `scan = 1 - 0.5 * (2 * (fract(pos.y) - 0.5))^2`.
  - Aperture triad: `k = floor(fract(pos.x) * 3)`;
    `mask = 1 - 0.35 * vec3(k == 0, k == 1, k == 2)` (one channel dimmed per
    column).
  - `fade_y = clamp(size.y - 1, 0, 1)`,
    `fade_x = clamp((size.x - 1) / 2, 0, 1)`;
    output `c.rgb * mix(1, scan, fade_y) * mix(vec3(1), mask, fade_x)`.
  - Gamma-space in and out, nearest sampling, `REPLACE` blend.

- **The other filter recipes** reuse that geometry and those fades:
  - `scanlines`: the CRT-lite scanline term alone, no aperture mask.
  - `crt-arcade`: the CRT-lite scanline and mask, plus barrel warp
    `warped = (centred * (1 + 0.08 * geometry_fade * dot(centred, centred))) * 0.5 + 0.5`
    and vignette `1 - 0.35 * geometry_fade * dot(centred, centred)`, where
    `geometry_fade = clamp(min(size.x, size.y) - 1, 0, 1)`; outside the warped
    frame is black. The warp and vignette fade with NES-pixel size, so 1x
    stays a no-op.
  - `lcd-grid`: a grid per NES pixel from
    `edge = min(min(fract(pos.x), 1 - fract(pos.x)), min(fract(pos.y), 1 - fract(pos.y)))`
    with `grid = smoothstep(0, 0.22, edge)`, plus a three-column RGB tint
    `1 - 0.20 * vec3(k == 0, k == 1, k == 2)`; both fade with NES-pixel size.

- **The pixel-art upscalers.** Five algorithms join the same catalog:
  `scale2x` (Scale2x/EPX), `hq2x` (HQ2x), `xbr` (xBR), `2xsai` (2xSaI) and
  `super-eagle` (Super Eagle). They are Video Filters like the CRT/LCD
  effects, not a separate persisted concept. Each is **single-pass**: one
  fragment shader at final display resolution over the existing 1x frame
  texture, and the frame texture, nearest sampler, bind group and callback
  stay unchanged - no intermediate 2x/4x render target and no second pass.
  A selection is still one named filter, never a chain, so an upscaler
  cannot be combined with a CRT mask in this effort.
  - **Canonical 2x virtual grid.** With `pos = uv * vec2(256, 240)` and
    `size = 1 / fwidth(pos)`, a fragment maps to `cell = floor(pos)`,
    `sub = floor(pos * 2) - cell * 2` (each axis 0 or 1) and
    `fade = clamp(min(size.x, size.y) - 1, 0, 1)`. The algorithm reads the
    3x3 (or larger) source neighbourhood with nearest sampling; `sub` only
    selects among the four 2x2 outputs, never a fractional position. Above
    2x display scale the 2x result is magnified by the same nearest lookup.
  - **Scale fade.** The upscaled colour is mixed with the plain nearest
    sample by `fade`: at fixed 1x (`fade == 0`) the output is exactly the
    nearest frame, and at two or more device pixels per NES pixel
    (`fade == 1`) the full algorithm runs. Between them it fades, so the
    transition is stable and there is no sudden shimmer.
  - **sRGB twin entry points.** Every upscaler has a linear-target and an
    sRGB-target entry point (`fs_scale2x` / `fs_scale2x_srgb`, and likewise
    for the others), following the existing pattern: the algorithm runs in
    gamma space and the sRGB path decodes only at the final write.

- **Failure is visible, not fatal.** If the filter pipeline cannot be created,
  the app logs once and draws the plain frame; the Filter Selection is kept.

- **Licensing and shader provenance.** `nes_gui` is `GPL-3.0-or-later` and
  ships its own `LICENSE`. A filter algorithm is adapted only from a
  GPL-3-compatible reference (GPL-3.0, LGPL-2.1-or-later, or a permissive
  MIT-style license); GPL-2.0-only and unlicensed sources are excluded. Every
  adapted shader records its source URL, commit and license in a comment near
  the algorithm.

## Consequences

- The filter is presentation only: it never reaches `nes_core`, a save state
  or the Rewind Buffer.
- At high density the aperture mask can moiré on fine line patterns; the fades
  and the fixed global scale keep it stable while scrolling, and the golden
  test pins the accepted look.
- The frame is uploaded twice (egui texture for the fallback, owned texture
  for the callback): 245 KB per pass, negligible next to emulation.
- The opt-in GPU test pins one 64x64 golden per filter (including `off`) and
  prints a 4K pass timing; timings vary with adapter and clocks, so they are
  recorded, not asserted.
- **Measured 4K pass timings** (2026-12-23, `video_filter_4k_timing`: a
  3840x2160 `Rgba8Unorm` target, one warm-up pass then five passes, debug
  test profile, milliseconds per pass):
  `off` 0.69, `scanlines` 0.75, `crt-lite` 1.45, `crt-arcade` 2.71,
  `lcd-grid` 2.14, `scale2x` 2.94, `super-eagle` 8.92, `hq2x` 7.52,
  `xbr` 17.65, `2xsai` 7.83. Environment: AMD Ryzen 7 9700X with its
  integrated Radeon GPU (RADV, Mesa 26.3.2) on Vulkan. Adapter, driver,
  clocks and build profile all move these numbers, so they record the scale
  of each filter rather than a budget.

## Alternatives

- **A filter chain or multi-pass effects.** Rejected for now: one named filter
  is the catalog, and the recipe fits one pass.
- **True NTSC composite decoding from the PPU signal.** Out of scope: it needs
  a `nes_core` PPU change and is not a presentation effect.
- **User-supplied or free-form shaders.** Out of scope.
- **Parameters in the schema now.** Rejected: the prototype needed none; a
  nested table is reserved instead.
- **Sharing the filter with `nescli`, `nes_web` or terminal sinks.** Out of
  scope for this effort.
