# Video Filter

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
  `scanlines`, `crt-lite`, `crt-arcade` and `lcd-grid`, with stable kebab-case
  IDs. New filters are new IDs.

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
- The opt-in GPU test pins one 64x64 golden per filter and prints a 4K pass
  timing; timings vary with adapter and clocks, so they are recorded, not
  asserted.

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
