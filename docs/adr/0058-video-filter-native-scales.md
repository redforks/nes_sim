# Video Filter native scales and pass structure

## Status

accepted; supersedes in part [ADR 0053](0053-video-filter.md). Only ADR 0053's
single-pass decision and its canonical-2x virtual grid are superseded; the
rest of ADR 0053 stands (vocabulary, one flat `[video] filter` string with
default `off` and unknown-ID fallback kept on disk, menu-only presentation,
final-display-resolution drawing over the 1x texture, per-filter fades, and
the golden/timing test regime).

## Context

ADR 0053 fixed the Nx virtual grid at N=2 for every pixel-art upscaler and
recorded one named filter at a time in a single pass. Spec #382 extends the
catalog with native 3x and 4x upscalers and with upscalers that run as
short chains of passes. A 2x-only grid cannot express a native 3x filter:
its outputs are chosen from a 3x3 block, and its fade must reach the full
algorithm exactly at the native scale, not at 2x. Likewise a single-pass
rule cannot express the genuinely multi-pass reference algorithms
(Super xBR, ScaleFX, xBR-Hybrid).

## Decision

- **Per-filter native scale.** Each upscaler declares a native scale N:
  2 for Scale2x, HQ2x, xBR-lv3, Super xBR, xBR-Hybrid, 2xSaI, Super 2xSaI
  and Super Eagle; 3 for Scale3x, HQ3x and ScaleFX; 4 for Scale4x and
  HQ4x; and 1 for `off` and the non-upscaler effects (they have no Nx grid
  and never use the Nx fade). The declaration is
  `VideoFilter::native_scale` in `nes_gui`, which is test-only: production
  entry points hardcode the same N in WGSL (`virtual_grid_n(uv, N)` for
  single-pass filters, and the literal `2.0`/`3.0` in the chain final
  stages), and the golden/fade tests pin the declaration to those
  hardcoded values by rendering at the declared scale.
- **Generalized virtual grid.** The frame shader's grid is
  `virtual_grid_n(uv, N)`: the cell is `floor(pos)`, the sub-position is
  `floor(pos * N) - cell * N` per axis (0..N-1), and the fade is
  `clamp((min(size.x, size.y) - 1) / (N - 1), 0, 1)`, so the full algorithm
  applies exactly at display scale N and above, and not at all at 1x.
  At N=2 every expression reduces to ADR 0053's grid, and the existing
  goldens are byte-unchanged.
- **Chains execute (stage 2).** ADR 0053's ban on chains is lifted for the
  multi-pass reference algorithms: Super xBR, ScaleFX and xBR-Hybrid run
  as genuine render-target chains (`CHAINS` in
  `nes_gui/src/frame_gpu.rs`). Chains execute where the GPU device and
  queue are available -- in `show_frame`, before the paint callback is
  queued, since the callback itself only receives a borrowed render pass.
  Each pass runs into its own native-size intermediate (512x480 for the
  2x chains, 256x240 for ScaleFX's metric passes); later passes sample
  the previous intermediate or another pass's intermediate / the original
  frame, as the reference preset requires (per-pass primary/secondary
  input selection). Intermediates use the format the reference preset
  uses (`Rgba16Float` for ScaleFX passes 0-1, whose values are metrics,
  `Rgba8Unorm` elsewhere); intermediate values stay gamma-encoded, and
  only the final stage's `_srgb` twin decodes. The final stage runs at
  display resolution and mixes the last intermediate with the plain frame
  by the same fade formula, `clamp((min(size) - 1) / (N - 1), 0, 1)`, so a
  chain filter is the exact plain frame at fixed 1x and fades in at
  fractional Fit scales. Single-pass filters keep the existing
  single-pass pipeline seam (`PIPELINES`); a filter is in exactly one of
  `PIPELINES` / `CHAINS`.
- **Golden scale.** The golden test renders each filter at
  `max(3, N)`, so 2x filters keep their existing 3x goldens and a native
  3x (or 4x) filter is pinned at its full native output.

## Scale3x provenance and license basis

The Scale3x equations in `frame.wgsl` are adapted from
libretro/glsl-shaders `scalenx/shaders/scale3x.glsl` at commit
`69d34290a8bb300764b7fcf4171c820874c6e09a`
(<https://github.com/libretro/glsl-shaders>), Andrea Mazzoleni, whose file
header states "License: GNU-GPL" without a version numeral, as also
expressed by the EPX rules in libretro/RetroArch
`gfx/video_filters/epx.c` and `scale2x.c` at commit
`6a1cd6a33ed1a1a3707e7231d3cc7bf10b1e29d6`
(<https://github.com/libretro/RetroArch>), GPL-3.0-or-later. The RetroArch
GPL-3.0-or-later expression is the GPL-3-compatible basis for the adaptation
in this GPL-3.0-or-later crate (ADR 0053's license gate). The glsl-shaders
file's unversioned "GNU-GPL" header is recorded here and in the shader
comment as a caveat: we do not rely on it alone.

## Super xBR provenance and license basis

The Super xBR passes in `frame.wgsl` are adapted from
libretro/glsl-shaders `xbr/shaders/super-xbr/super-xbr-pass0.glsl`,
`super-xbr-pass1.glsl` and `super-xbr-pass2.glsl` (Hyllian, 2015) at
commit `69d34290a8bb300764b7fcf4171c820874c6e09a`
(<https://github.com/libretro/glsl-shaders>), MIT-style license (the
full MIT text is in each reference file; GPL-3-compatible under ADR
0053's gate). The chain is the reference `super-xbr-3p-smoother`
preset (pass0, pass1, pass2) minus its final jinc pass: the jinc
variant (`custom-jinc2-sharper.glsl`) is GPL-2.0-or-later and is
omitted, the display-resolution final stage taking its place (ticket
#388). `super-xbr-pass0b.glsl`, which starts the second round of the
6p preset, is algorithmically identical to pass0.

**Deviation from spec #382's parenthetical, on preset evidence.** Spec
#382 names the Super xBR chain "(pass0/pass0b/pass1/pass2)". No preset at
the pinned commit has that sequence: the presets containing pass0b are
the 6p variants, whose full sequence is pass0 -> pass1 -> pass2 ->
pass0b -> pass1 -> pass2 -> jinc (two rounds; `MODE` 2.0 in 6p-adaptive,
1.0 in 6p-small-details, default otherwise), and pass0b is identical to
pass0 except that its `#pragma parameter` block is removed (verified by
diff: those seven lines are the only difference). Adopting pass0b would
therefore mean adopting the whole 6p two-round refinement -- a second
pass0-style edge derivation from the pass2-smoothed 512x480 output,
followed by a second pass1/pass2 pair -- which is a different look from
the 3p-smoother preset, has no preset with the literal
pass0/pass0b/pass1/pass2 order, and sits against #382's out-of-scope bar
on reapplication combinations. The shipped chain is instead the
license-clean preset whose structure survives omitting its only
non-MIT pass: 3p-smoother (pass0, pass1, pass2; all MIT-style, verified
in each file header) minus jinc (`custom-jinc2-sharper.glsl`,
GPL-2.0-or-later), with the display-resolution final stage taking
jinc's place. That is the chain the Python pass-isolated cross-check
(see Golden verification) validated; the record here matches the code.

## ScaleFX provenance and license basis

The ScaleFX passes in `frame.wgsl` are adapted from
libretro/glsl-shaders `scalefx/shaders/scalefx-pass0.glsl` through
`scalefx-pass4.glsl` (Sp00kyFox, 2016/2017) at commit
`69d34290a8bb300764b7fcf4171c820874c6e09a`
(<https://github.com/libretro/glsl-shaders>), MIT-style license (the
full MIT text is in each reference file; GPL-3-compatible under ADR
0053's gate). The chain is the reference `scalefx` preset: pass0
(edge-distance metrics), pass1 (corner strengths; parameters
`SFX_CLR` 0.5 and `SFX_SAA` 1.0 at their defaults), pass2 (junction
resolution, reading pass1 strengths and pass0 metrics), pass3
(subpixel tags; `SFX_SCN` 1.0), and pass4 as the display-resolution
final stage (3x subpixel selection over the original frame, mixed
by the native-scale fade). Passes 0-3 run at the native 256x240
size with `Rgba16Float` intermediates for pass0/pass1 outputs (the
preset's float framebuffers) and `Rgba8Unorm` for pass2/pass3; the
hybrid pass4 (Reverse-AA) is a separate preset and is not used
(ticket #389).

## xBR-Hybrid provenance and license basis

The xBR-Hybrid passes in `frame.wgsl` are adapted from
libretro/glsl-shaders
`xbr/shaders/xbr-hybrid/2xbr-hybrid-v5-gamma.glsl` (Hyllian/Jararaca
2011/2012, plus the ReverseAA part by Christoph Feck 2012) at commit
`69d34290a8bb300764b7fcf4171c820874c6e09a`
(<https://github.com/libretro/glsl-shaders>), applied twice exactly as
the reference `xbr-hybrid.glslp` preset does (source-relative 2x, then
512x480 -> 512x480; the stock final pass is replaced by the
display-resolution final stage). The xBR part is GPL-2.0-or-later and
the ReverseAA part is BSD-3-Clause (both texts are in the reference
file). GPL-2.0-or-later is combinable into this GPL-3.0-or-later crate
-- the same basis on which the existing 2xSaI adaptation already rests
-- so the filter passes ADR 0053's gate on that documented basis
(ticket #390). The reference's gamma wrap (`pow(c, 2.4)` in,
`pow(c, 1/2.2)` out) is stripped to identity, on this preset proof: the
pinned `xbr-hybrid.glslp` has `shaders = 3` with shader0 and shader1
both `2xbr-hybrid-v5-gamma.glsl` (shader2 is the stock blit our final
stage replaces), so the preset applies the wrap exactly twice, once per
application -- each application wraps its blend result
(`GAMMA_IN(res)`, `GAMMA_IN(pix)`, mix, `GAMMA_OUT(res)`). On a flat
colour the wrap is not identity because the exponents mismatch: one
application maps `c` to `c^(2.4/2.2)`, so two applications map it to
`c^((2.4/2.2)^2)` (approx. `c^1.19`); verified numerically, the flat
colour (128, 64, 200) becomes (112, 49, 191) over the two applications.
Under the house encoding that darkening is an artefact, not reference
look: intermediates are `Rgba8Unorm` holding gamma-encoded values, the
plain frame sampled by the final stage is gamma-encoded, and only the
final stage's sRGB twin decodes (once) -- restoring the wrap would make
the chain output's encoding differ from the plain frame it is mixed
with and would darken every flat area, which every other Video Filter
leaves exact. The ReverseAA/quadrant math runs on the encoded samples
before the reference wrap, so stripping changes only the blend's colour
space (to the encoded space the house xBR-lv3 core already blends in),
not the algorithm's decisions. The reasoning is recorded in full at
the shader section.

## Golden verification

Each new filter's 64x64 golden was visually checked before acceptance
against the reference look; a blindly generated golden would pin any
adaptation bug as correct. The eight new goldens (`scale3x`, `scale4x`,
`hq3x`, `hq4x`, `super-xbr`, `xbr-hybrid`, `scalefx`, `super-2xsai`) were
re-checked for this ADR by converting every golden to PNG
(nearest-neighbour enlarged) and viewing it alongside the `off` golden
and its family neighbours (`scale2x`, `hq2x`, `xbr` [xBR-lv3], `2xsai`,
`super-eagle`):

- `scale3x`: sharp square blocks matching `off`/`scale2x` on this crop
  (EPX preserves corners) -- the discriminating evidence is the
  hand-derived corner block, not the crop. Independent cross-check:
  corner test plus a Python EPX port agree.
- `scale4x`: smooth diagonal gradient with no block squares, as
  EPX-applied-twice should look. Cross-check: corner test plus the
  Python EPX port agree.
- `hq3x` / `hq4x`: interpolated gradients distinct from the blocky
  neighbours, with the HQ family's cell-centre dots; 4x is finer than
  3x. Cross-checks: hand-derived corner blocks (patterns 239/47);
  compiled-C diffs against the reference show only few-pixel threshold
  flips; and the generator scripts (`nes_gui/tools/hq3x_table.py`,
  `hq4x_table.py`, sharing `hq_table_common.py`) regenerate the embedded
  WGSL tables byte-identically from hqx @
  `a1c7d415f4bb7b947c4c2e47faf220b0148f4bac`.
- `super-xbr`: softer, anti-ringed blocks than the xBR-lv3 neighbour,
  no sharp stair specks. Cross-check: a Python port validated
  pass-isolated (per-pass mean absolute difference approx. 0.3-0.4 on
  a 0-255 scale).
- `xbr-hybrid`: between xBR-lv3 and Super xBR -- smoothed edges with
  flat colours retained (the gamma strip above keeps flats exact).
  Cross-check: a Python port of the reference (mean absolute difference
  0.074, max 6).
- `scalefx`: fine 3x smoothing with flats retained, closer than its
  neighbours to the underlying gradient. Cross-check: a Python port
  (max difference 7).
- `super-2xsai`: softened block boundaries in the 2xSaI/Super Eagle
  family style. Cross-check: a Python port of the RetroArch C filter
  (max difference 1).

No golden was regenerated for this verification; the pre-existing
filters' goldens are byte-unchanged.

## Measured 4K timing (per-frame totals for chain filters)

Recorded, not asserted (same opt-in `video_filter_4k_timing` test and
environment basis as ADR 0053: AMD Ryzen 7 9700X integrated Radeon, RADV,
Mesa 26.3.2, Vulkan; debug test profile). Single-pass figures are
milliseconds per 4K pass; chain figures (`super-xbr`, `scalefx`,
`xbr-hybrid`) are milliseconds per presented frame -- the timing loop
includes each chain's native-resolution passes and only its final stage
runs at 4K -- not milliseconds per pass. `scale3x`
4.863 ms (2026-12-24, single-filter run). `scale4x` 12.456 ms
(2026-12-24, fresh timing-test run; three consecutive runs that day ranged
12.456-12.840 ms). `hq3x` 8.422 ms (2026-12-24, timing-test run). `hq4x`
9.449 ms (2026-12-24, fresh timing-test run; three consecutive runs that
day ranged 9.448-9.524 ms).
`super-2xsai` 13.351 ms
(2026-12-24, fresh timing-test run; three consecutive runs that day ranged
13.351-14.141 ms). `super-xbr` 1.908 ms (2026-12-24, fresh
timing-test run; a repeat measured 1.845 ms. The timing loop
includes its native-resolution chain passes, only the final stage
runs at 4K). `scalefx` 3.822 ms (2026-12-24, fresh
timing-test run; a repeat measured 3.814 ms. The timing loop
includes its four native-resolution chain passes, only the final
stage runs at 4K). For scale only, the same run
measured `scale2x` 2.997 ms and `xbr` 16.338 ms, consistent with ADR 0053's
recorded values on this machine. `xbr-hybrid` 1.989 ms (2026-12-24, fresh
timing-test run; the timing loop includes its two native-resolution chain
passes, only the final stage runs at 4K).
