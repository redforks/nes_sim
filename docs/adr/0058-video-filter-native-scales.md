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
catalog with native 3x and 4x upscalers (Scale3x lands first, #383) and, in
its second stage, allows some effects to run as short chains of passes.
A 2x-only grid cannot express a native 3x filter: its outputs are chosen
from a 3x3 block, and its fade must reach the full algorithm exactly at the
native scale, not at 2x.

## Decision

- **Per-filter native scale.** Each upscaler declares a native scale N
  (`VideoFilter::native_scale` in `nes_gui`): 2 for the existing upscalers,
  3 for Scale3x and HQ3x, 4 for Scale4x and HQ4x, and 1 for `off` and the non-upscaler
  effects (they have no Nx grid and never use the Nx fade).
- **Generalized virtual grid.** The frame shader's grid is
  `virtual_grid_n(uv, N)`: the cell is `floor(pos)`, the sub-position is
  `floor(pos * N) - cell * N` per axis (0..N-1), and the fade is
  `clamp((min(size.x, size.y) - 1) / (N - 1), 0, 1)`, so the full algorithm
  applies exactly at display scale N and above, and not at all at 1x.
  At N=2 every expression reduces to ADR 0053's grid, and the existing
  goldens are byte-unchanged.
- **Single-pass superseded (stage 2).** ADR 0053's ban on chains is lifted
  for the short multi-pass compositions planned in the second stage of
  spec #382 (#388-#390). Stage-1 filters, Scale3x included, remain
  single-pass pipelines behind the existing pipeline-spec seam; no chain
  machinery lands with this ADR.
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
`pow(c, 1/2.2)` out) is stripped to identity: an independent Python
port shows the 2.4/2.2 mismatch compounds over the preset's two
applications and darkens flat colours (128, 64, 200) -> (112, 49, 191),
whereas the house pipeline keeps the frame gamma-encoded until the
final stage's sRGB twin decodes it, as the xBR-lv3 and Super xBR cores
already do. The reasoning is recorded in full at the shader section.

## Measured 4K pass timing

Recorded, not asserted (same opt-in `video_filter_4k_timing` test and
environment basis as ADR 0053: AMD Ryzen 7 9700X integrated Radeon, RADV,
Mesa 26.3.2, Vulkan; debug test profile, milliseconds per pass): `scale3x`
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
