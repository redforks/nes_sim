// Frame presentation into the callback's viewport: a passthrough blit, plus
// the Video Filter catalog (scanlines, CRT-lite, CRT-arcade, LCD grid and the
// pixel-art upscalers: Scale2x, Scale3x, Scale4x, ScaleFX, HQ2x, HQ3x, xBR,
// Super xBR, xBR-Hybrid, 2xSaI, Super 2xSaI and Super Eagle).
//
// The frame texture holds gamma-encoded bytes (egui textures and the NES RGBA
// frame are both `Rgba8Unorm`), so the non-sRGB path copies them verbatim and
// the sRGB path decodes to linear, letting the target's hardware encoding
// restore the original bytes. Nearest sampling keeps NES pixels crisp.

struct VertexOutput {
    @builtin(position) position: vec4<f32>,
    @location(0) uv: vec2<f32>,
};

// One oversized triangle covering the viewport, so no vertex buffer is needed.
const TRIANGLE: array<vec2<f32>, 3> = array<vec2<f32>, 3>(
    vec2<f32>(-1.0, -1.0),
    vec2<f32>(3.0, -1.0),
    vec2<f32>(-1.0, 3.0),
);

@vertex
fn vs_main(@builtin(vertex_index) index: u32) -> VertexOutput {
    let corner = TRIANGLE[index];
    var out: VertexOutput;
    out.position = vec4<f32>(corner, 0.0, 1.0);
    // Clip space y points up, texture v points down.
    out.uv = vec2<f32>((corner.x + 1.0) * 0.5, (1.0 - corner.y) * 0.5);
    return out;
}

@group(0) @binding(0) var frame_texture: texture_2d<f32>;
@group(0) @binding(1) var frame_sampler: sampler;
// Second input for multi-pass chain passes and the chain final stage:
// binding 0 is the pass's primary input (the previous intermediate, or the
// frame for pass 0), binding 2 is its secondary input (the original frame
// for Super xBR pass1 and its final stage; ScaleFX pass0's metrics for
// pass2, and ScaleFX's tags for its final stage). Single-pass entries do not use
// it and keep the two-binding layout (see `frame_gpu.rs`).
@group(0) @binding(2) var secondary_texture: texture_2d<f32>;

@fragment
fn fs_main(in: VertexOutput) -> @location(0) vec4<f32> {
    return textureSample(frame_texture, frame_sampler, in.uv);
}

// The exact sRGB electro-optical transfer function, for an sRGB target whose
// hardware re-encodes what the fragment writes.
fn srgb_to_linear(c: vec3<f32>) -> vec3<f32> {
    let low = c / 12.92;
    let high = pow((c + 0.055) / 1.055, vec3<f32>(2.4));
    return select(high, low, c <= vec3<f32>(0.04045));
}

@fragment
fn fs_main_srgb(in: VertexOutput) -> @location(0) vec4<f32> {
    let c = textureSample(frame_texture, frame_sampler, in.uv);
    return vec4<f32>(srgb_to_linear(c.rgb), c.a);
}

// The NES visible frame in pixels: filter geometry is derived in this space.
const FRAME_PX: vec2<f32> = vec2<f32>(256.0, 240.0);

/// Device pixels per NES pixel at this fragment, from the derivatives of the
/// final-resolution UV.
fn nes_px_size(uv: vec2<f32>) -> vec2<f32> {
    return max(vec2<f32>(1.0) / fwidth(uv * FRAME_PX), vec2<f32>(0.0001));
}

// ---- Shared Nx virtual grid for the pixel-art upscalers ----

/// The Nx virtual grid for one fragment, shared by every upscaler.
///
/// An upscaler is evaluated as if the NES frame had been scaled to
/// (256*N)x(240*N): each source pixel becomes an NxN block whose outputs
/// may differ. At display scales above N the chosen output is simply
/// magnified by the same nearest lookup, so one grid serves every scale.
/// N=2 is the canonical 2x grid the original upscalers use.
struct VirtualGrid {
    /// The NES source pixel under this fragment.
    cell: vec2<f32>,
    /// Which NxN output pixel inside `cell`: each axis is 0 to N-1.
    sub: vec2<f32>,
    /// Upscaler weight: 0 at one device pixel per NES pixel, 1 at N or
    /// more. It fades the algorithm in as NES pixels grow, so a fixed 1x
    /// window shows exactly the nearest frame and a fractional Fit scale
    /// blends between the two instead of shimmering.
    fade: f32,
};

fn virtual_grid_n(uv: vec2<f32>, n: f32) -> VirtualGrid {
    let pos = uv * FRAME_PX;
    let size = nes_px_size(uv);
    let cell = floor(pos);
    let sub = floor(pos * n) - cell * n;
    let fade = clamp((min(size.x, size.y) - 1.0) / (n - 1.0), 0.0, 1.0);
    return VirtualGrid(cell, sub, fade);
}

/// The canonical 2x virtual grid. For N=2 the fade formula above is
/// identical to `clamp(min(size) - 1, 0, 1)` and `pos * 2.0` is unchanged,
/// so every existing 2x filter renders exactly as before.
fn virtual_grid(uv: vec2<f32>) -> VirtualGrid {
    return virtual_grid_n(uv, 2.0);
}

/// Nearest NES texel, addressed by integer NES-pixel coordinates. The sampler
/// is clamp-to-edge, so out-of-frame neighbours behave like the C references.
fn nes_texel(cell: vec2<f32>) -> vec3<f32> {
    return textureSample(frame_texture, frame_sampler, (cell + vec2<f32>(0.5)) / FRAME_PX).rgb;
}

// ---- Screen effects: scanlines, CRT and LCD ----

/// The parabolic beam scanline for one NES row.
fn scanline(pos: vec2<f32>) -> f32 {
    let row = fract(pos.y) - 0.5;
    return 1.0 - 0.5 * (2.0 * row) * (2.0 * row);
}

/// The three-column RGB aperture triad: one channel per NES pixel column.
fn aperture_triad(k: f32) -> vec3<f32> {
    return vec3<f32>(
        select(0.0, 1.0, k == 0.0),
        select(0.0, 1.0, k == 1.0),
        select(0.0, 1.0, k == 2.0),
    );
}

/// CRT-lite (prototype #336, variant B): a parabolic beam scanline per NES
/// row plus a three-column RGB aperture triad, each faded out when one NES
/// pixel is too small on screen to carry it.
fn crt_lite(uv: vec2<f32>, c: vec3<f32>) -> vec3<f32> {
    let pos = uv * FRAME_PX;
    let size = nes_px_size(uv);
    let scan = scanline(pos);
    let mask = vec3<f32>(1.0) - 0.35 * aperture_triad(floor(fract(pos.x) * 3.0));
    let fade_y = clamp(size.y - 1.0, 0.0, 1.0);
    let fade_x = clamp((size.x - 1.0) / 2.0, 0.0, 1.0);
    return c * mix(1.0, scan, fade_y) * mix(vec3<f32>(1.0), mask, fade_x);
}

@fragment
fn fs_crt_lite(in: VertexOutput) -> @location(0) vec4<f32> {
    let c = textureSample(frame_texture, frame_sampler, in.uv);
    return vec4<f32>(crt_lite(in.uv, c.rgb), c.a);
}

@fragment
fn fs_crt_lite_srgb(in: VertexOutput) -> @location(0) vec4<f32> {
    let c = textureSample(frame_texture, frame_sampler, in.uv);
    return vec4<f32>(srgb_to_linear(crt_lite(in.uv, c.rgb)), c.a);
}

/// Scanlines only: the CRT-lite beam shape without the aperture mask.
fn scanlines(uv: vec2<f32>, c: vec3<f32>) -> vec3<f32> {
    let pos = uv * FRAME_PX;
    let size = nes_px_size(uv);
    let fade_y = clamp(size.y - 1.0, 0.0, 1.0);
    return c * mix(1.0, scanline(pos), fade_y);
}

@fragment
fn fs_scanlines(in: VertexOutput) -> @location(0) vec4<f32> {
    let c = textureSample(frame_texture, frame_sampler, in.uv);
    return vec4<f32>(scanlines(in.uv, c.rgb), c.a);
}

@fragment
fn fs_scanlines_srgb(in: VertexOutput) -> @location(0) vec4<f32> {
    let c = textureSample(frame_texture, frame_sampler, in.uv);
    return vec4<f32>(srgb_to_linear(scanlines(in.uv, c.rgb)), c.a);
}

/// CRT-arcade: barrel curvature, scanlines, aperture triad and a vignette.
fn crt_arcade(uv: vec2<f32>) -> vec4<f32> {
    let base_size = nes_px_size(uv);
    let geometry_fade = clamp(min(base_size.x, base_size.y) - 1.0, 0.0, 1.0);
    let centered = uv * 2.0 - 1.0;
    let warped = (centered * (1.0 + 0.08 * geometry_fade * dot(centered, centered))) * 0.5 + 0.5;
    let inside = select(
        0.0,
        1.0,
        all(warped >= vec2<f32>(0.0)) && all(warped <= vec2<f32>(1.0)),
    );
    let suv = clamp(warped, vec2<f32>(0.0), vec2<f32>(1.0));
    let c = textureSample(frame_texture, frame_sampler, suv);
    let pos = suv * FRAME_PX;
    let size = nes_px_size(suv);
    let scan = scanline(pos);
    let mask = vec3<f32>(1.0) - 0.35 * aperture_triad(floor(fract(pos.x) * 3.0));
    let fade_y = clamp(size.y - 1.0, 0.0, 1.0);
    let fade_x = clamp((size.x - 1.0) / 2.0, 0.0, 1.0);
    let vignette = 1.0 - 0.35 * geometry_fade * dot(centered, centered);
    return vec4<f32>(
        c.rgb
            * mix(1.0, scan, fade_y)
            * mix(vec3<f32>(1.0), mask, fade_x)
            * vignette
            * inside,
        c.a,
    );
}

@fragment
fn fs_crt_arcade(in: VertexOutput) -> @location(0) vec4<f32> {
    return crt_arcade(in.uv);
}

@fragment
fn fs_crt_arcade_srgb(in: VertexOutput) -> @location(0) vec4<f32> {
    let c = crt_arcade(in.uv);
    return vec4<f32>(srgb_to_linear(c.rgb), c.a);
}

/// LCD grid: a dark gap between NES pixels and a soft RGB subpixel tint.
fn lcd_grid(uv: vec2<f32>, c: vec3<f32>) -> vec3<f32> {
    let pos = uv * FRAME_PX;
    let size = nes_px_size(uv);
    let cell = fract(pos);
    let edge = min(min(cell.x, 1.0 - cell.x), min(cell.y, 1.0 - cell.y));
    let grid = smoothstep(0.0, 0.22, edge);
    let fade = clamp(min(size.x, size.y) - 1.0, 0.0, 1.0);
    let sub = vec3<f32>(1.0) - 0.20 * aperture_triad(floor(cell.x * 3.0));
    return c * mix(1.0, grid, fade) * mix(vec3<f32>(1.0), sub, fade);
}

@fragment
fn fs_lcd_grid(in: VertexOutput) -> @location(0) vec4<f32> {
    let c = textureSample(frame_texture, frame_sampler, in.uv);
    return vec4<f32>(lcd_grid(in.uv, c.rgb), c.a);
}

@fragment
fn fs_lcd_grid_srgb(in: VertexOutput) -> @location(0) vec4<f32> {
    let c = textureSample(frame_texture, frame_sampler, in.uv);
    return vec4<f32>(srgb_to_linear(lcd_grid(in.uv, c.rgb)), c.a);
}

// ---- Pixel-art upscalers ----

/// Scale2x/EPX on the 2x virtual grid: smooth diagonal edges while keeping
/// the pixel-art shape. For each source pixel E with 4-neighbours
/// B (up), D (left), F (right), H (down), when B != H and D != F, the four
/// 2x2 outputs are
///   E0 (top-left)     = D if D == B else E
///   E1 (top-right)    = F if B == F else E
///   E2 (bottom-left)  = D if D == H else E
///   E3 (bottom-right) = F if H == F else E
/// and all four are E otherwise. `sub` picks one of them; it never
/// interpolates fractional positions. `scale2x` is this evaluation on
/// the 2x virtual grid; Scale4x reuses it as its first EPX stage.
///
/// Adapted from libretro/RetroArch `gfx/video_filters/scale2x.c` and
/// `epx.c` at commit 6a1cd6a33ed1a1a3707e7231d3cc7bf10b1e29d6
/// (https://github.com/libretro/RetroArch), GPL-3.0. Algorithm by Andrea
/// Mazzoleni, http://scale2x.sourceforge.net/.
fn epx_at(cell: vec2<f32>, sub: vec2<f32>) -> vec3<f32> {
    let e = nes_texel(cell);
    let b = nes_texel(cell + vec2<f32>(0.0, -1.0));
    let d = nes_texel(cell + vec2<f32>(-1.0, 0.0));
    let f = nes_texel(cell + vec2<f32>(1.0, 0.0));
    let h = nes_texel(cell + vec2<f32>(0.0, 1.0));
    let diagonal = any(b != h) && any(d != f);
    let top_left = select(e, d, diagonal && all(d == b));
    let top_right = select(e, f, diagonal && all(b == f));
    let bottom_left = select(e, d, diagonal && all(d == h));
    let bottom_right = select(e, f, diagonal && all(h == f));
    let top = select(top_right, top_left, sub.x == 0.0);
    let bottom = select(bottom_right, bottom_left, sub.x == 0.0);
    return select(bottom, top, sub.y == 0.0);
}

fn scale2x(grid: VirtualGrid) -> vec3<f32> {
    return epx_at(grid.cell, grid.sub);
}

@fragment
fn fs_scale2x(in: VertexOutput) -> @location(0) vec4<f32> {
    let nearest = textureSample(frame_texture, frame_sampler, in.uv);
    let grid = virtual_grid(in.uv);
    return vec4<f32>(mix(nearest.rgb, scale2x(grid), grid.fade), nearest.a);
}

@fragment
fn fs_scale2x_srgb(in: VertexOutput) -> @location(0) vec4<f32> {
    let nearest = textureSample(frame_texture, frame_sampler, in.uv);
    let grid = virtual_grid(in.uv);
    return vec4<f32>(srgb_to_linear(mix(nearest.rgb, scale2x(grid), grid.fade)), nearest.a);
}

// ---- Scale3x ----

/// Scale3x on the 3x virtual grid: the 3x form of the Scale2x/EPX rules.
/// For each source pixel E with diagonal neighbours A/G (left column),
/// B/H (middle column) and C/I (right column), and edge neighbours D (left)
/// and F (right), when B != H and D != F the nine 3x3 outputs are
///   E0 (top-left)     = B if D == B else E
///   E1 (top-mid)      = B if (D == B and E != C) or (B == F and E != A) else E
///   E2 (top-right)    = B if B == F else E
///   E3 (mid-left)     = D if (D == B and E != G) or (H == D and E != A) else E
///   E4 (centre)       = E
///   E5 (mid-right)    = F if (B == F and E != I) or (H == F and E != C) else E
///   E6 (bottom-left)  = H if H == D else E
///   E7 (bottom-mid)   = H if (H == D and E != I) or (H == F and E != G) else E
///   E8 (bottom-right) = H if H == F else E
/// and all nine are E otherwise. `grid.sub` (each axis 0, 1 or 2) picks one
/// of them; it never interpolates fractional positions.
///
/// Adapted from libretro/glsl-shaders `scalenx/shaders/scale3x.glsl` at
/// commit 69d34290a8bb300764b7fcf4171c820874c6e09a
/// (https://github.com/libretro/glsl-shaders), Andrea Mazzoleni (header:
/// "License: GNU-GPL", no version numeral), as also expressed by the EPX
/// rules in libretro/RetroArch `gfx/video_filters/epx.c` and `scale2x.c` at
/// commit 6a1cd6a33ed1a1a3707e7231d3cc7bf10b1e29d6
/// (https://github.com/libretro/RetroArch), GPL-3.0-or-later. The RetroArch
/// GPL-3.0-or-later expression is the GPL-3-compatible basis for this
/// adaptation in this GPL-3.0-or-later crate (see ADR 0058).
fn scale3x(grid: VirtualGrid) -> vec3<f32> {
    let a = nes_texel(grid.cell + vec2<f32>(-1.0, -1.0));
    let b = nes_texel(grid.cell + vec2<f32>(0.0, -1.0));
    let c = nes_texel(grid.cell + vec2<f32>(1.0, -1.0));
    let d = nes_texel(grid.cell + vec2<f32>(-1.0, 0.0));
    let e = nes_texel(grid.cell);
    let f = nes_texel(grid.cell + vec2<f32>(1.0, 0.0));
    let g = nes_texel(grid.cell + vec2<f32>(-1.0, 1.0));
    let h = nes_texel(grid.cell + vec2<f32>(0.0, 1.0));
    let i = nes_texel(grid.cell + vec2<f32>(1.0, 1.0));
    let diagonal = any(b != h) && any(d != f);
    let e0 = select(e, b, diagonal && all(b == d));
    let e1 = select(
        e,
        b,
        diagonal
            && ((all(b == d) && any(e != c)) || (all(b == f) && any(e != a))),
    );
    let e2 = select(e, b, diagonal && all(b == f));
    let e3 = select(
        e,
        d,
        diagonal
            && ((all(b == d) && any(e != g)) || (all(h == d) && any(e != a))),
    );
    let e5 = select(
        e,
        f,
        diagonal
            && ((all(b == f) && any(e != i)) || (all(h == f) && any(e != c))),
    );
    let e6 = select(e, h, diagonal && all(h == d));
    let e7 = select(
        e,
        h,
        diagonal
            && ((all(h == d) && any(e != i)) || (all(h == f) && any(e != g))),
    );
    let e8 = select(e, h, diagonal && all(h == f));
    let top = select(select(e2, e1, grid.sub.x == 1.0), e0, grid.sub.x == 0.0);
    let middle = select(select(e5, e, grid.sub.x == 1.0), e3, grid.sub.x == 0.0);
    let bottom = select(select(e8, e7, grid.sub.x == 1.0), e6, grid.sub.x == 0.0);
    let picked = select(select(bottom, middle, grid.sub.y == 1.0), top, grid.sub.y == 0.0);
    return select(e, picked, diagonal);
}

@fragment
fn fs_scale3x(in: VertexOutput) -> @location(0) vec4<f32> {
    let nearest = textureSample(frame_texture, frame_sampler, in.uv);
    let grid = virtual_grid_n(in.uv, 3.0);
    return vec4<f32>(mix(nearest.rgb, scale3x(grid), grid.fade), nearest.a);
}

@fragment
fn fs_scale3x_srgb(in: VertexOutput) -> @location(0) vec4<f32> {
    let nearest = textureSample(frame_texture, frame_sampler, in.uv);
    let grid = virtual_grid_n(in.uv, 3.0);
    return vec4<f32>(srgb_to_linear(mix(nearest.rgb, scale3x(grid), grid.fade)), nearest.a);
}

// ---- Scale4x ----

/// Scale4x on the 4x virtual grid: EPX (Scale2x) applied twice, as two
/// fused EPX stages in this one shader with no intermediate texture.
/// Stage 1 is `epx_at`: each source pixel becomes a 2x2 block. Stage 2
/// applies the same EPX rules on that 2x image: for a 4x output whose
/// stage-2 cell is `cell * 2 + sub / 2` (per axis, `sub` 0..3) and whose
/// stage-2 sub-position is `sub % 2`, its B/D/E/F/H neighbours are stage-1
/// pixels (`scale4x_stage1_at`), each clamped into the 512x480 stage-1
/// image exactly as a clamp-to-edge intermediate texture would clamp
/// them, so the fused result is applying EPX twice.
///
/// Adapted from libretro/RetroArch `gfx/video_filters/epx.c` at commit
/// 6a1cd6a33ed1a1a3707e7231d3cc7bf10b1e29d6
/// (https://github.com/libretro/RetroArch), GPL-3.0-or-later. Algorithm by
/// Andrea Mazzoleni, http://scale2x.sourceforge.net/. Scale4x is EPX
/// applied twice (#382): no separate upstream scale4x source is needed.
fn scale4x_stage1_at(c2: vec2<f32>) -> vec3<f32> {
    let clamped = clamp(c2, vec2<f32>(0.0), vec2<f32>(511.0, 479.0));
    let cell = floor(clamped * 0.5);
    let sub = clamped - cell * 2.0;
    return epx_at(cell, sub);
}

fn scale4x(grid: VirtualGrid) -> vec3<f32> {
    let half = floor(grid.sub * 0.5);
    let s2cell = grid.cell * 2.0 + half;
    let s2sub = grid.sub - half * 2.0;
    let e = scale4x_stage1_at(s2cell);
    let b = scale4x_stage1_at(s2cell + vec2<f32>(0.0, -1.0));
    let d = scale4x_stage1_at(s2cell + vec2<f32>(-1.0, 0.0));
    let f = scale4x_stage1_at(s2cell + vec2<f32>(1.0, 0.0));
    let h = scale4x_stage1_at(s2cell + vec2<f32>(0.0, 1.0));
    let diagonal = any(b != h) && any(d != f);
    let top_left = select(e, d, diagonal && all(d == b));
    let top_right = select(e, f, diagonal && all(b == f));
    let bottom_left = select(e, d, diagonal && all(d == h));
    let bottom_right = select(e, f, diagonal && all(h == f));
    let top = select(top_right, top_left, s2sub.x == 0.0);
    let bottom = select(bottom_right, bottom_left, s2sub.x == 0.0);
    return select(bottom, top, s2sub.y == 0.0);
}

@fragment
fn fs_scale4x(in: VertexOutput) -> @location(0) vec4<f32> {
    let nearest = textureSample(frame_texture, frame_sampler, in.uv);
    let grid = virtual_grid_n(in.uv, 4.0);
    return vec4<f32>(mix(nearest.rgb, scale4x(grid), grid.fade), nearest.a);
}

@fragment
fn fs_scale4x_srgb(in: VertexOutput) -> @location(0) vec4<f32> {
    let nearest = textureSample(frame_texture, frame_sampler, in.uv);
    let grid = virtual_grid_n(in.uv, 4.0);
    return vec4<f32>(srgb_to_linear(mix(nearest.rgb, scale4x(grid), grid.fade)), nearest.a);
}

// ---- Super Eagle ----

/// The RGB565 key of a colour: Super Eagle's decision tree compares pixels
/// for equality the way the 16-bit C reference does, while the output keeps
/// the full float colour.
fn super_eagle_key(c: vec3<f32>) -> u32 {
    let r = u32(clamp(c.r, 0.0, 1.0) * 255.0 + 0.5) >> 3u;
    let g = u32(clamp(c.g, 0.0, 1.0) * 255.0 + 0.5) >> 2u;
    let b = u32(clamp(c.b, 0.0, 1.0) * 255.0 + 0.5) >> 3u;
    return (r << 11u) | (g << 5u) | b;
}

/// The reference's two-pixel average, in float: `(A + B) / 2`.
fn super_eagle_interp(a: vec3<f32>, b: vec3<f32>) -> vec3<f32> {
    return (a + b) * 0.5;
}

/// The reference's four-pixel average, in float: `(A + B + C + D) / 4`.
fn super_eagle_interp2(a: vec3<f32>, b: vec3<f32>, c: vec3<f32>, d: vec3<f32>) -> vec3<f32> {
    return (a + b + c + d) * 0.25;
}

/// The reference's tie-break term:
/// `(A != C || A != D) - (B != C || B != D)` as -1, 0 or 1.
fn super_eagle_result(a: u32, b: u32, c: u32, d: u32) -> i32 {
    let positive = select(0, 1, a != c || a != d);
    let negative = select(0, 1, b != c || b != d);
    return positive - negative;
}

/// Super Eagle on the 2x virtual grid: an edge-directed 2x2 upscaler that
/// interpolates across diagonals. For each source pixel the C reference
/// examines a 3x3 neighbourhood plus the two pixels to the right and the two
/// rows below, deciding each of the four 2x2 outputs from equality tests.
///
/// Adapted from libretro/RetroArch `gfx/video_filters/supereagle.c` at
/// commit 6a1cd6a33ed1a1a3707e7231d3cc7bf10b1e29d6
/// (https://github.com/libretro/RetroArch), GPL-3.0. Original algorithm by
/// Dirk Stevens.
fn super_eagle(grid: VirtualGrid) -> vec3<f32> {
    // The neighbourhood the reference reads, in its own names: the centre
    // (color5), the row above (B1, B2), the row itself (4, 6, S2), the row
    // below (1, 2, 3, S1) and the row below that (A1, A2).
    let c5 = nes_texel(grid.cell);
    let cB1 = nes_texel(grid.cell + vec2<f32>(0.0, -1.0));
    let cB2 = nes_texel(grid.cell + vec2<f32>(1.0, -1.0));
    let c4 = nes_texel(grid.cell + vec2<f32>(-1.0, 0.0));
    let c6 = nes_texel(grid.cell + vec2<f32>(1.0, 0.0));
    let cS2 = nes_texel(grid.cell + vec2<f32>(2.0, 0.0));
    let c1 = nes_texel(grid.cell + vec2<f32>(-1.0, 1.0));
    let c2 = nes_texel(grid.cell + vec2<f32>(0.0, 1.0));
    let c3 = nes_texel(grid.cell + vec2<f32>(1.0, 1.0));
    let cS1 = nes_texel(grid.cell + vec2<f32>(2.0, 1.0));
    let cA1 = nes_texel(grid.cell + vec2<f32>(0.0, 2.0));
    let cA2 = nes_texel(grid.cell + vec2<f32>(1.0, 2.0));

    let k5 = super_eagle_key(c5);
    let kB1 = super_eagle_key(cB1);
    let kB2 = super_eagle_key(cB2);
    let k4 = super_eagle_key(c4);
    let k6 = super_eagle_key(c6);
    let kS2 = super_eagle_key(cS2);
    let k1 = super_eagle_key(c1);
    let k2 = super_eagle_key(c2);
    let k3 = super_eagle_key(c3);
    let kS1 = super_eagle_key(cS1);
    let kA1 = super_eagle_key(cA1);
    let kA2 = super_eagle_key(cA2);

    var p1a: vec3<f32>;
    var p1b: vec3<f32>;
    var p2a: vec3<f32>;
    var p2b: vec3<f32>;

    if k2 == k6 && k5 != k3 {
        p1b = c2;
        p2a = c2;
        if k1 == k2 || k6 == kB2 {
            p1a = super_eagle_interp(c2, super_eagle_interp(c2, c5));
        } else {
            p1a = super_eagle_interp(c5, c6);
        }
        if k6 == kS2 || k2 == kA1 {
            p2b = super_eagle_interp(c2, super_eagle_interp(c2, c3));
        } else {
            p2b = super_eagle_interp(c2, c3);
        }
    } else if k5 == k3 && k2 != k6 {
        p2b = c5;
        p1a = c5;
        if kB1 == k5 || k3 == kS1 {
            p1b = super_eagle_interp(c5, super_eagle_interp(c5, c6));
        } else {
            p1b = super_eagle_interp(c5, c6);
        }
        if k3 == kA2 || k4 == k5 {
            p2a = super_eagle_interp(c5, super_eagle_interp(c5, c2));
        } else {
            p2a = super_eagle_interp(c2, c3);
        }
    } else if k5 == k3 && k2 == k6 {
        if k5 == k6 {
            p1a = c5;
            p1b = c5;
            p2a = c5;
            p2b = c5;
        } else {
            var r = 0;
            r += super_eagle_result(k6, k5, k1, kA1);
            r += super_eagle_result(k6, k5, k4, kB1);
            r += super_eagle_result(k6, k5, kA2, kS1);
            r += super_eagle_result(k6, k5, kB2, kS2);
            if r > 0 {
                p1b = c2;
                p2a = c2;
                p1a = super_eagle_interp(c5, c6);
                p2b = super_eagle_interp(c5, c6);
            } else if r < 0 {
                p2b = c5;
                p1a = c5;
                p1b = super_eagle_interp(c5, c6);
                p2a = super_eagle_interp(c5, c6);
            } else {
                p2b = c5;
                p1a = c5;
                p1b = c2;
                p2a = c2;
            }
        }
    } else {
        p2b = super_eagle_interp(c2, c6);
        p1a = super_eagle_interp(c2, c6);
        p2b = super_eagle_interp2(c3, c3, c3, p2b);
        p1a = super_eagle_interp2(c5, c5, c5, p1a);
        p2a = super_eagle_interp(c5, c3);
        p1b = super_eagle_interp(c5, c3);
        p2a = super_eagle_interp2(c2, c2, c2, p2a);
        p1b = super_eagle_interp2(c6, c6, c6, p1b);
    }

    let top = select(p1b, p1a, grid.sub.x == 0.0);
    let bottom = select(p2b, p2a, grid.sub.x == 0.0);
    return select(bottom, top, grid.sub.y == 0.0);
}

// ---- 2xSaI ----

// 2xSaI on the 2x virtual grid. The classic decision tree compares whole
// packed pixels: the reference runs on RGB565, so two colours are "equal"
// here when they agree after truncation to 5-6-5 bits, which keeps every
// branch on the same side as the 16-bit original. Blends run in float with
// the reference weights.
//
// Adapted from libretro/RetroArch `gfx/video_filters/2xsai.c` at commit
// 6a1cd6a33ed1a1a3707e7231d3cc7bf10b1e29d6
// (https://github.com/libretro/RetroArch), GPL-3.0. Original algorithm by
// Derek Liauw Kie Fa (Kreed), who released 2xSaI under GPL-2.0-or-later.
//
// Neighbourhood map (A is the source pixel under the fragment):
//   I E F J
//   G A B K
//   H C D L
//   M N O P
// The four outputs are A (top-left), product (top-right), product1
// (bottom-left) and product2 (bottom-right); `grid.sub` picks one.

/// The RGB565 comparison key of a colour: 5 red bits, 6 green, 5 blue.
fn sai_key(c: vec3<f32>) -> vec3<u32> {
    let u = vec3<u32>(round(clamp(c, vec3<f32>(0.0), vec3<f32>(1.0)) * 255.0));
    return vec3<u32>(u.r >> 3u, u.g >> 2u, u.b >> 3u);
}

/// Pixel equality at the reference's 16-bit precision.
fn sai_eq(a: vec3<f32>, b: vec3<f32>) -> bool {
    return all(sai_key(a) == sai_key(b));
}

fn sai_ne(a: vec3<f32>, b: vec3<f32>) -> bool {
    return !sai_eq(a, b);
}

/// Blend_1 / `twoxsai_interpolate_rgb565`: the two-pixel average.
fn sai_blend1(a: vec3<f32>, b: vec3<f32>) -> vec3<f32> {
    return (a + b) * 0.5;
}

/// Blend_2 / `twoxsai_interpolate2_rgb565`: the four-pixel average.
fn sai_blend2(a: vec3<f32>, b: vec3<f32>, c: vec3<f32>, d: vec3<f32>) -> vec3<f32> {
    return (a + b + c + d) * 0.25;
}

/// `twoxsai_result`: one per pair that disagrees, minus one per pair that
/// agrees, so the caller can pick a side from the sign.
fn sai_result(a: vec3<f32>, b: vec3<f32>, c: vec3<f32>, d: vec3<f32>) -> i32 {
    let first = select(0, 1, sai_ne(a, c) || sai_ne(a, d));
    let second = select(0, 1, sai_ne(b, c) || sai_ne(b, d));
    return first - second;
}

fn twoxsai(grid: VirtualGrid) -> vec3<f32> {
    let cell = grid.cell;
    let a = nes_texel(cell);
    let b = nes_texel(cell + vec2<f32>(1.0, 0.0));
    let c = nes_texel(cell + vec2<f32>(0.0, 1.0));
    let d = nes_texel(cell + vec2<f32>(1.0, 1.0));
    let e = nes_texel(cell + vec2<f32>(0.0, -1.0));
    let f = nes_texel(cell + vec2<f32>(1.0, -1.0));
    let g = nes_texel(cell + vec2<f32>(-1.0, 0.0));
    let h = nes_texel(cell + vec2<f32>(-1.0, 1.0));
    let i = nes_texel(cell + vec2<f32>(-1.0, -1.0));
    let j = nes_texel(cell + vec2<f32>(2.0, -1.0));
    let k = nes_texel(cell + vec2<f32>(2.0, 0.0));
    let l = nes_texel(cell + vec2<f32>(2.0, 1.0));
    let m = nes_texel(cell + vec2<f32>(-1.0, 2.0));
    let n = nes_texel(cell + vec2<f32>(0.0, 2.0));
    let o = nes_texel(cell + vec2<f32>(1.0, 2.0));

    var product = a;
    var product1 = a;
    var product2 = a;

    if (sai_eq(a, d) && sai_ne(b, c)) {
        if ((sai_eq(a, e) && sai_eq(b, l))
            || (sai_eq(a, c) && sai_eq(a, f) && sai_ne(b, e) && sai_eq(b, j))) {
            product = a;
        } else {
            product = sai_blend1(a, b);
        }
        if ((sai_eq(a, g) && sai_eq(c, o))
            || (sai_eq(a, b) && sai_eq(a, h) && sai_ne(g, c) && sai_eq(c, m))) {
            product1 = a;
        } else {
            product1 = sai_blend1(a, c);
        }
        product2 = a;
    } else if (sai_eq(b, c) && sai_ne(a, d)) {
        if ((sai_eq(b, f) && sai_eq(a, h))
            || (sai_eq(b, e) && sai_eq(b, d) && sai_ne(a, f) && sai_eq(a, i))) {
            product = b;
        } else {
            product = sai_blend1(a, b);
        }
        if ((sai_eq(c, h) && sai_eq(a, f))
            || (sai_eq(c, g) && sai_eq(c, d) && sai_ne(a, h) && sai_eq(a, i))) {
            product1 = c;
        } else {
            product1 = sai_blend1(a, c);
        }
        product2 = b;
    } else if (sai_eq(a, d) && sai_eq(b, c)) {
        if (sai_eq(a, b)) {
            product = a;
            product1 = a;
            product2 = a;
        } else {
            var r = 0;
            product1 = sai_blend1(a, c);
            product = sai_blend1(a, b);
            r += sai_result(a, b, g, e);
            r += sai_result(b, a, k, f);
            r += sai_result(b, a, h, n);
            r += sai_result(a, b, l, o);
            if (r > 0) {
                product2 = a;
            } else if (r < 0) {
                product2 = b;
            } else {
                product2 = sai_blend2(a, b, c, d);
            }
        }
    } else {
        product2 = sai_blend2(a, b, c, d);
        if (sai_eq(a, c) && sai_eq(a, f) && sai_ne(b, e) && sai_eq(b, j)) {
            product = a;
        } else if (sai_eq(b, e) && sai_eq(b, d) && sai_ne(a, f) && sai_eq(a, i)) {
            product = b;
        } else {
            product = sai_blend1(a, b);
        }
        if (sai_eq(a, b) && sai_eq(a, h) && sai_ne(g, c) && sai_eq(c, m)) {
            product1 = a;
        } else if (sai_eq(c, g) && sai_eq(c, d) && sai_ne(a, h) && sai_eq(a, i)) {
            product1 = c;
        } else {
            product1 = sai_blend1(a, c);
        }
    }

    let top = select(product, a, grid.sub.x == 0.0);
    let bottom = select(product2, product1, grid.sub.x == 0.0);
    return select(bottom, top, grid.sub.y == 0.0);
}

@fragment
fn fs_super_eagle(in: VertexOutput) -> @location(0) vec4<f32> {
    let nearest = textureSample(frame_texture, frame_sampler, in.uv);
    let grid = virtual_grid(in.uv);
    return vec4<f32>(mix(nearest.rgb, super_eagle(grid), grid.fade), nearest.a);
}

@fragment
fn fs_super_eagle_srgb(in: VertexOutput) -> @location(0) vec4<f32> {
    let nearest = textureSample(frame_texture, frame_sampler, in.uv);
    let grid = virtual_grid(in.uv);
    return vec4<f32>(srgb_to_linear(mix(nearest.rgb, super_eagle(grid), grid.fade)), nearest.a);
}

@fragment
fn fs_2xsai(in: VertexOutput) -> @location(0) vec4<f32> {
    let nearest = textureSample(frame_texture, frame_sampler, in.uv);
    let grid = virtual_grid(in.uv);
    return vec4<f32>(mix(nearest.rgb, twoxsai(grid), grid.fade), nearest.a);
}

@fragment
fn fs_2xsai_srgb(in: VertexOutput) -> @location(0) vec4<f32> {
    let nearest = textureSample(frame_texture, frame_sampler, in.uv);
    let grid = virtual_grid(in.uv);
    return vec4<f32>(srgb_to_linear(mix(nearest.rgb, twoxsai(grid), grid.fade)), nearest.a);
}

// ---- Super 2xSaI ----

/// Equality of two precomputed RGB565 keys (see `sai_key`): computing each
/// colour's key once keeps Super 2xSaI's many comparisons off the colour
/// path, as Super Eagle's packed keys do.
fn sai_keys_eq(a: vec3<u32>, b: vec3<u32>) -> bool {
    return all(a == b);
}

fn sai_keys_ne(a: vec3<u32>, b: vec3<u32>) -> bool {
    return !sai_keys_eq(a, b);
}

/// `sai_result` on precomputed keys.
fn sai_result_keys(a: vec3<u32>, b: vec3<u32>, c: vec3<u32>, d: vec3<u32>) -> i32 {
    let first = select(0, 1, sai_keys_ne(a, c) || sai_keys_ne(a, d));
    let second = select(0, 1, sai_keys_ne(b, c) || sai_keys_ne(b, d));
    return first - second;
}

/// Super 2xSaI on the 2x virtual grid: the Super variant beside 2xSaI, with
/// blended diagonals chosen by a tie-break vote over the wider
/// neighbourhood. Equality and blends reuse the RGB565 helpers above;
/// `interpolate`/`interpolate2` become the float two-/four-pixel averages,
/// as for 2xSaI and Super Eagle.
///
/// Adapted from libretro/RetroArch `gfx/video_filters/super2xsai.c` at
/// commit 6a1cd6a33ed1a1a3707e7231d3cc7bf10b1e29d6
/// (https://github.com/libretro/RetroArch), GPL-3.0-or-later. Copyright
/// (C) 2010-2014 Hans-Kristian Arntzen and Daniel De Matteis.
///
/// Neighbourhood map (color5 is the source pixel under the fragment):
///   B0 B1 B2 B3
///   4  5  6 S2
///   1  2  3 S1
///   A0 A1 A2 A3
/// The four outputs are product1a (top-left), product1b (top-right),
/// product2a (bottom-left) and product2b (bottom-right); `grid.sub` picks one.
fn super_2xsai(grid: VirtualGrid) -> vec3<f32> {
    let cell = grid.cell;
    let cB0 = nes_texel(cell + vec2<f32>(-1.0, -1.0));
    let cB1 = nes_texel(cell + vec2<f32>(0.0, -1.0));
    let cB2 = nes_texel(cell + vec2<f32>(1.0, -1.0));
    let cB3 = nes_texel(cell + vec2<f32>(2.0, -1.0));
    let c4 = nes_texel(cell + vec2<f32>(-1.0, 0.0));
    let c5 = nes_texel(cell);
    let c6 = nes_texel(cell + vec2<f32>(1.0, 0.0));
    let cS2 = nes_texel(cell + vec2<f32>(2.0, 0.0));
    let c1 = nes_texel(cell + vec2<f32>(-1.0, 1.0));
    let c2 = nes_texel(cell + vec2<f32>(0.0, 1.0));
    let c3 = nes_texel(cell + vec2<f32>(1.0, 1.0));
    let cS1 = nes_texel(cell + vec2<f32>(2.0, 1.0));
    let cA0 = nes_texel(cell + vec2<f32>(-1.0, 2.0));
    let cA1 = nes_texel(cell + vec2<f32>(0.0, 2.0));
    let cA2 = nes_texel(cell + vec2<f32>(1.0, 2.0));
    let cA3 = nes_texel(cell + vec2<f32>(2.0, 2.0));

    let kB0 = sai_key(cB0);
    let kB1 = sai_key(cB1);
    let kB2 = sai_key(cB2);
    let kB3 = sai_key(cB3);
    let k4 = sai_key(c4);
    let k5 = sai_key(c5);
    let k6 = sai_key(c6);
    let kS2 = sai_key(cS2);
    let k1 = sai_key(c1);
    let k2 = sai_key(c2);
    let k3 = sai_key(c3);
    let kS1 = sai_key(cS1);
    let kA0 = sai_key(cA0);
    let kA1 = sai_key(cA1);
    let kA2 = sai_key(cA2);
    let kA3 = sai_key(cA3);

    var p1a: vec3<f32>;
    var p1b: vec3<f32>;
    var p2a: vec3<f32>;
    var p2b: vec3<f32>;

    if sai_keys_eq(k2, k6) && sai_keys_ne(k5, k3) {
        p1b = c2;
        p2b = c2;
    } else if sai_keys_eq(k5, k3) && sai_keys_ne(k2, k6) {
        p1b = c5;
        p2b = c5;
    } else if sai_keys_eq(k5, k3) && sai_keys_eq(k2, k6) {
        var r = 0;
        r += sai_result_keys(k6, k5, k1, kA1);
        r += sai_result_keys(k6, k5, k4, kB1);
        r += sai_result_keys(k6, k5, kA2, kS1);
        r += sai_result_keys(k6, k5, kB2, kS2);
        if r > 0 {
            p1b = c6;
            p2b = c6;
        } else if r < 0 {
            p1b = c5;
            p2b = c5;
        } else {
            p1b = sai_blend1(c5, c6);
            p2b = sai_blend1(c5, c6);
        }
    } else {
        if sai_keys_eq(k6, k3) && sai_keys_eq(k3, kA1) && sai_keys_ne(k2, kA2) && sai_keys_ne(k3, kA0) {
            p2b = sai_blend2(c3, c3, c3, c2);
        } else if (sai_keys_eq(k5, k2) && sai_keys_eq(k2, kA2)) && (sai_keys_ne(kA1, k3) && sai_keys_ne(k2, kA3)) {
            p2b = sai_blend2(c2, c2, c2, c3);
        } else {
            p2b = sai_blend1(c2, c3);
        }
        if sai_keys_eq(k6, k3) && sai_keys_eq(k6, kB1) && sai_keys_ne(k5, kB2) && sai_keys_ne(k6, kB0) {
            p1b = sai_blend2(c6, c6, c6, c5);
        } else if sai_keys_eq(k5, k2) && sai_keys_eq(k5, kB2) && sai_keys_ne(kB1, k6) && sai_keys_ne(k5, kB3) {
            p1b = sai_blend2(c6, c5, c5, c5);
        } else {
            p1b = sai_blend1(c5, c6);
        }
    }

    if sai_keys_eq(k5, k3) && sai_keys_ne(k2, k6) && sai_keys_eq(k4, k5) && sai_keys_ne(k5, kA2) {
        p2a = sai_blend1(c2, c5);
    } else if sai_keys_eq(k5, k1) && sai_keys_eq(k6, k5) && sai_keys_ne(k4, k2) && sai_keys_ne(k5, kA0) {
        p2a = sai_blend1(c2, c5);
    } else {
        p2a = c2;
    }

    if sai_keys_eq(k2, k6) && sai_keys_ne(k5, k3) && sai_keys_eq(k1, k2) && sai_keys_ne(k2, kB2) {
        p1a = sai_blend1(c2, c5);
    } else if sai_keys_eq(k4, k2) && sai_keys_eq(k3, k2) && sai_keys_ne(k1, k5) && sai_keys_ne(k2, kB0) {
        p1a = sai_blend1(c2, c5);
    } else {
        p1a = c5;
    }

    let top = select(p1b, p1a, grid.sub.x == 0.0);
    let bottom = select(p2b, p2a, grid.sub.x == 0.0);
    return select(bottom, top, grid.sub.y == 0.0);
}

@fragment
fn fs_super_2xsai(in: VertexOutput) -> @location(0) vec4<f32> {
    let nearest = textureSample(frame_texture, frame_sampler, in.uv);
    let grid = virtual_grid(in.uv);
    return vec4<f32>(mix(nearest.rgb, super_2xsai(grid), grid.fade), nearest.a);
}

@fragment
fn fs_super_2xsai_srgb(in: VertexOutput) -> @location(0) vec4<f32> {
    let nearest = textureSample(frame_texture, frame_sampler, in.uv);
    let grid = virtual_grid(in.uv);
    return vec4<f32>(srgb_to_linear(mix(nearest.rgb, super_2xsai(grid), grid.fade)), nearest.a);
}

// ---- HQ2x ----

/// HQ2x on the 2x virtual grid: classify the 3x3 neighbourhood, then pick one
/// of twelve hqx interpolation codes per output quadrant. For each source
/// pixel E (w[5]) the eight neighbours are
///   w[1] NW  w[2] N  w[3] NE
///   w[4] W            w[6] E
///   w[7] SW  w[8] S  w[9] SE
/// A neighbour sets its pattern bit when it differs from E in YUV, and the
/// pattern indexes a per-quadrant table of interpolation codes (the C switch
/// encoded as data).
///
/// Adapted from grom358/hqx `src/hq2x.c` and `src/common.h` at commit
/// a1c7d415f4bb7b947c4c2e47faf220b0148f4bac
/// (https://github.com/grom358/hqx), LGPL-2.1-or-later, which is compatible
/// with this crate's GPL-3.0-or-later. Algorithm by Maxim Stepin.
/// HQ2X_WEIGHTS is generated from the C switch by
/// `nes_gui/tools/hq2x_table.py`; that script documents the entry layout.
// BEGIN HQ2X_WEIGHTS (generated by nes_gui/tools/hq2x_table.py)
const HQ2X_WEIGHTS: array<u32, 1024> = array<u32, 1024>(
    0x1414u, 0x1414u, 0x1414u, 0x1414u, 0x1414u, 0x1414u, 0x1414u, 0x1414u,
    0x1616u, 0x1515u, 0x1414u, 0x1414u, 0x0B0Bu, 0x1515u, 0x1414u, 0x1414u,
    0x1414u, 0x1414u, 0x1414u, 0x1414u, 0x1414u, 0x1414u, 0x1414u, 0x1414u,
    0x1616u, 0x0C0Cu, 0x1414u, 0x1414u, 0x0B0Bu, 0x0C0Cu, 0x1414u, 0x1414u,
    0x1515u, 0x1414u, 0x1616u, 0x1414u, 0x0C0Cu, 0x1414u, 0x1616u, 0x1414u,
    0x40A14u, 0x1515u, 0x1616u, 0x1414u, 0x40014u, 0x1515u, 0x1616u, 0x1414u,
    0x1515u, 0x1414u, 0x1616u, 0x1414u, 0x0C0Cu, 0x1414u, 0x1616u, 0x1414u,
    0x40A5Au, 0x40C3Du, 0x1616u, 0x1414u, 0x4005Au, 0x40C3Du, 0x1616u, 0x1414u,
    0x1414u, 0x1616u, 0x1414u, 0x1515u, 0x1414u, 0x1616u, 0x1414u, 0x1515u,
    0x1616u, 0x10A14u, 0x1414u, 0x1515u, 0x10B3Cu, 0x10A5Au, 0x1414u, 0x1515u,
    0x1414u, 0x0B0Bu, 0x1414u, 0x1515u, 0x1414u, 0x0B0Bu, 0x1414u, 0x1515u,
    0x1616u, 0x10014u, 0x1414u, 0x1515u, 0x10B3Cu, 0x1005Au, 0x1414u, 0x1515u,
    0x1515u, 0x1616u, 0x1616u, 0x1515u, 0x0C0Cu, 0x1616u, 0x1616u, 0x1515u,
    0x40014u, 0x10014u, 0x1616u, 0x1515u, 0x40014u, 0x0A0Au, 0x1616u, 0x1515u,
    0x1515u, 0x0B0Bu, 0x1616u, 0x1515u, 0x0C0Cu, 0x0B0Bu, 0x1616u, 0x1515u,
    0x0A0Au, 0x10014u, 0x1616u, 0x1515u, 0x40014u, 0x10014u, 0x1616u, 0x1515u,
    0x1414u, 0x1414u, 0x1414u, 0x1414u, 0x1414u, 0x1414u, 0x1414u, 0x1414u,
    0x1616u, 0x1515u, 0x1414u, 0x1414u, 0x0B0Bu, 0x1515u, 0x1414u, 0x1414u,
    0x1414u, 0x1414u, 0x1414u, 0x1414u, 0x1414u, 0x1414u, 0x1414u, 0x1414u,
    0x1616u, 0x0C0Cu, 0x1414u, 0x1414u, 0x0B0Bu, 0x0C0Cu, 0x1414u, 0x1414u,
    0x1515u, 0x1414u, 0x0B0Bu, 0x1414u, 0x0C0Cu, 0x1414u, 0x0B0Bu, 0x1414u,
    0x40A5Au, 0x1515u, 0x40B3Cu, 0x1414u, 0x4005Au, 0x1515u, 0x40B3Cu, 0x1414u,
    0x1515u, 0x1414u, 0x0B0Bu, 0x1414u, 0x0C0Cu, 0x1414u, 0x0B0Bu, 0x1414u,
    0x40A46u, 0x0C0Cu, 0x0B0Bu, 0x1414u, 0x40064u, 0x0C0Cu, 0x0B0Bu, 0x1414u,
    0x1414u, 0x1616u, 0x1414u, 0x1515u, 0x1414u, 0x1616u, 0x1414u, 0x1515u,
    0x1616u, 0x10A14u, 0x1414u, 0x1515u, 0x10B3Cu, 0x10A5Au, 0x1414u, 0x1515u,
    0x1414u, 0x0B0Bu, 0x1414u, 0x1515u, 0x1414u, 0x0B0Bu, 0x1414u, 0x1515u,
    0x1616u, 0x10014u, 0x1414u, 0x1515u, 0x10B3Cu, 0x1005Au, 0x1414u, 0x1515u,
    0x1515u, 0x1616u, 0x0B0Bu, 0x1515u, 0x0C0Cu, 0x1616u, 0x0B0Bu, 0x1515u,
    0x40A46u, 0x10A46u, 0x0B0Bu, 0x1515u, 0x40014u, 0x10A46u, 0x0B0Bu, 0x1515u,
    0x1515u, 0x0B0Bu, 0x0B0Bu, 0x1515u, 0x0C0Cu, 0x0B0Bu, 0x0B0Bu, 0x1515u,
    0x0A0Au, 0x10014u, 0x0B0Bu, 0x1515u, 0x40064u, 0x10014u, 0x0B0Bu, 0x1515u,
    0x1414u, 0x1414u, 0x1515u, 0x1616u, 0x1414u, 0x1414u, 0x1515u, 0x1616u,
    0x1616u, 0x1515u, 0x1515u, 0x1616u, 0x0B0Bu, 0x1515u, 0x1515u, 0x1616u,
    0x1414u, 0x1414u, 0x1515u, 0x1616u, 0x1414u, 0x1414u, 0x1515u, 0x1616u,
    0x1616u, 0x0C0Cu, 0x1515u, 0x1616u, 0x0B0Bu, 0x0C0Cu, 0x1515u, 0x1616u,
    0x1515u, 0x1414u, 0x30A14u, 0x1616u, 0x30C3Du, 0x1414u, 0x30A5Au, 0x1616u,
    0x40014u, 0x1515u, 0x30014u, 0x1616u, 0x40014u, 0x1515u, 0x0A0Au, 0x1616u,
    0x1515u, 0x1414u, 0x30A14u, 0x1616u, 0x30C3Du, 0x1414u, 0x30A5Au, 0x1616u,
    0x40A46u, 0x0C0Cu, 0x30A46u, 0x1616u, 0x40014u, 0x0C0Cu, 0x30A46u, 0x1616u,
    0x1414u, 0x1616u, 0x1515u, 0x20A14u, 0x1414u, 0x1616u, 0x1515u, 0x20A14u,
    0x1616u, 0x10014u, 0x1515u, 0x20014u, 0x0B0Bu, 0x10A46u, 0x1515u, 0x20A46u,
    0x1414u, 0x20B3Cu, 0x1515u, 0x20A5Au, 0x1414u, 0x20B3Cu, 0x1515u, 0x20A5Au,
    0x1616u, 0x10014u, 0x1515u, 0x0A0Au, 0x0B0Bu, 0x10014u, 0x1515u, 0x20A46u,
    0x1515u, 0x1616u, 0x30014u, 0x20014u, 0x0C0Cu, 0x1616u, 0x30A46u, 0x20A46u,
    0x40A46u, 0x10A46u, 0x30A46u, 0x20A46u, 0x40014u, 0x10A46u, 0x30A46u, 0x20A46u,
    0x1515u, 0x0B0Bu, 0x30A46u, 0x20A46u, 0x0C0Cu, 0x0B0Bu, 0x30A46u, 0x20A46u,
    0x40A46u, 0x10014u, 0x30A46u, 0x20A46u, 0x40014u, 0x10014u, 0x0A0Au, 0x0A0Au,
    0x1414u, 0x1414u, 0x0C0Cu, 0x1616u, 0x1414u, 0x1414u, 0x0C0Cu, 0x1616u,
    0x1616u, 0x1515u, 0x0C0Cu, 0x1616u, 0x0B0Bu, 0x1515u, 0x0C0Cu, 0x1616u,
    0x1414u, 0x1414u, 0x0C0Cu, 0x1616u, 0x1414u, 0x1414u, 0x0C0Cu, 0x1616u,
    0x1616u, 0x0C0Cu, 0x0C0Cu, 0x1616u, 0x0B0Bu, 0x0C0Cu, 0x0C0Cu, 0x1616u,
    0x1515u, 0x1414u, 0x30014u, 0x1616u, 0x30C3Du, 0x1414u, 0x3005Au, 0x1616u,
    0x0A0Au, 0x1515u, 0x30014u, 0x1616u, 0x40014u, 0x1515u, 0x30014u, 0x1616u,
    0x1515u, 0x1414u, 0x30014u, 0x1616u, 0x30C3Du, 0x1414u, 0x3005Au, 0x1616u,
    0x0A0Au, 0x0C0Cu, 0x30014u, 0x1616u, 0x40064u, 0x0C0Cu, 0x30014u, 0x1616u,
    0x1414u, 0x1616u, 0x20C3Du, 0x20A5Au, 0x1414u, 0x1616u, 0x20C3Du, 0x20A5Au,
    0x1616u, 0x10A46u, 0x0C0Cu, 0x20A46u, 0x0B0Bu, 0x10A46u, 0x0C0Cu, 0x20A46u,
    0x1414u, 0x0B0Bu, 0x0C0Cu, 0x20A46u, 0x1414u, 0x0B0Bu, 0x0C0Cu, 0x20A46u,
    0x1616u, 0x10014u, 0x0C0Cu, 0x0A0Au, 0x10B3Cu, 0x1005Au, 0x0C0Cu, 0x0A0Au,
    0x1515u, 0x1616u, 0x30014u, 0x0A0Au, 0x0C0Cu, 0x1616u, 0x30014u, 0x20A46u,
    0x40A46u, 0x10A46u, 0x30014u, 0x20A46u, 0x40014u, 0x0A0Au, 0x30014u, 0x0A0Au,
    0x1515u, 0x0B0Bu, 0x30014u, 0x0A0Au, 0x30C3Du, 0x0B0Bu, 0x3005Au, 0x0A0Au,
    0x0A0Au, 0x10014u, 0x30014u, 0x0A0Au, 0x40064u, 0x10014u, 0x30014u, 0x0A0Au,
    0x1414u, 0x1414u, 0x1414u, 0x1414u, 0x1414u, 0x1414u, 0x1414u, 0x1414u,
    0x1616u, 0x1515u, 0x1414u, 0x1414u, 0x0B0Bu, 0x1515u, 0x1414u, 0x1414u,
    0x1414u, 0x1414u, 0x1414u, 0x1414u, 0x1414u, 0x1414u, 0x1414u, 0x1414u,
    0x1616u, 0x0C0Cu, 0x1414u, 0x1414u, 0x0B0Bu, 0x0C0Cu, 0x1414u, 0x1414u,
    0x1515u, 0x1414u, 0x1616u, 0x1414u, 0x0C0Cu, 0x1414u, 0x1616u, 0x1414u,
    0x40A14u, 0x1515u, 0x1616u, 0x1414u, 0x40014u, 0x1515u, 0x1616u, 0x1414u,
    0x1515u, 0x1414u, 0x1616u, 0x1414u, 0x0C0Cu, 0x1414u, 0x1616u, 0x1414u,
    0x40A5Au, 0x40C3Du, 0x1616u, 0x1414u, 0x4005Au, 0x40C3Du, 0x1616u, 0x1414u,
    0x1414u, 0x1616u, 0x1414u, 0x0C0Cu, 0x1414u, 0x1616u, 0x1414u, 0x0C0Cu,
    0x1616u, 0x10A5Au, 0x1414u, 0x10C3Du, 0x0B0Bu, 0x10A46u, 0x1414u, 0x0C0Cu,
    0x1414u, 0x0B0Bu, 0x1414u, 0x0C0Cu, 0x1414u, 0x0B0Bu, 0x1414u, 0x0C0Cu,
    0x1616u, 0x1005Au, 0x1414u, 0x10C3Du, 0x0B0Bu, 0x10064u, 0x1414u, 0x0C0Cu,
    0x1515u, 0x1616u, 0x1616u, 0x0C0Cu, 0x0C0Cu, 0x1616u, 0x1616u, 0x0C0Cu,
    0x40A46u, 0x10A46u, 0x1616u, 0x0C0Cu, 0x40014u, 0x0A0Au, 0x1616u, 0x0C0Cu,
    0x1515u, 0x0B0Bu, 0x1616u, 0x0C0Cu, 0x0C0Cu, 0x0B0Bu, 0x1616u, 0x0C0Cu,
    0x40A46u, 0x10014u, 0x1616u, 0x0C0Cu, 0x40014u, 0x10064u, 0x1616u, 0x0C0Cu,
    0x1414u, 0x1414u, 0x1414u, 0x1414u, 0x1414u, 0x1414u, 0x1414u, 0x1414u,
    0x1616u, 0x1515u, 0x1414u, 0x1414u, 0x0B0Bu, 0x1515u, 0x1414u, 0x1414u,
    0x1414u, 0x1414u, 0x1414u, 0x1414u, 0x1414u, 0x1414u, 0x1414u, 0x1414u,
    0x1616u, 0x0C0Cu, 0x1414u, 0x1414u, 0x0B0Bu, 0x0C0Cu, 0x1414u, 0x1414u,
    0x1515u, 0x1414u, 0x0B0Bu, 0x1414u, 0x0C0Cu, 0x1414u, 0x0B0Bu, 0x1414u,
    0x40A5Au, 0x1515u, 0x40B3Cu, 0x1414u, 0x4005Au, 0x1515u, 0x40B3Cu, 0x1414u,
    0x1515u, 0x1414u, 0x0B0Bu, 0x1414u, 0x0C0Cu, 0x1414u, 0x0B0Bu, 0x1414u,
    0x40A46u, 0x0C0Cu, 0x0B0Bu, 0x1414u, 0x40064u, 0x0C0Cu, 0x0B0Bu, 0x1414u,
    0x1414u, 0x1616u, 0x1414u, 0x0C0Cu, 0x1414u, 0x1616u, 0x1414u, 0x0C0Cu,
    0x1616u, 0x10A5Au, 0x1414u, 0x10C3Du, 0x0B0Bu, 0x10A46u, 0x1414u, 0x0C0Cu,
    0x1414u, 0x0B0Bu, 0x1414u, 0x0C0Cu, 0x1414u, 0x0B0Bu, 0x1414u, 0x0C0Cu,
    0x1616u, 0x1005Au, 0x1414u, 0x10C3Du, 0x0B0Bu, 0x10064u, 0x1414u, 0x0C0Cu,
    0x1515u, 0x1616u, 0x0B0Bu, 0x0C0Cu, 0x0C0Cu, 0x1616u, 0x0B0Bu, 0x0C0Cu,
    0x40A46u, 0x10A46u, 0x0B0Bu, 0x0C0Cu, 0x4005Au, 0x0A0Au, 0x40B3Cu, 0x0C0Cu,
    0x1515u, 0x0B0Bu, 0x0B0Bu, 0x0C0Cu, 0x0C0Cu, 0x0B0Bu, 0x0B0Bu, 0x0C0Cu,
    0x0A0Au, 0x1005Au, 0x0B0Bu, 0x10C3Du, 0x40064u, 0x10064u, 0x0B0Bu, 0x0C0Cu,
    0x1414u, 0x1414u, 0x1515u, 0x0B0Bu, 0x1414u, 0x1414u, 0x1515u, 0x0B0Bu,
    0x1616u, 0x1515u, 0x1515u, 0x0B0Bu, 0x0B0Bu, 0x1515u, 0x1515u, 0x0B0Bu,
    0x1414u, 0x1414u, 0x1515u, 0x0B0Bu, 0x1414u, 0x1414u, 0x1515u, 0x0B0Bu,
    0x1616u, 0x0C0Cu, 0x1515u, 0x0B0Bu, 0x0B0Bu, 0x0C0Cu, 0x1515u, 0x0B0Bu,
    0x1515u, 0x1414u, 0x30A5Au, 0x30B3Cu, 0x0C0Cu, 0x1414u, 0x30A46u, 0x0B0Bu,
    0x40A46u, 0x1515u, 0x30A46u, 0x0B0Bu, 0x40014u, 0x1515u, 0x0A0Au, 0x0B0Bu,
    0x1515u, 0x1414u, 0x30A5Au, 0x30B3Cu, 0x0C0Cu, 0x1414u, 0x30A46u, 0x0B0Bu,
    0x40A46u, 0x0C0Cu, 0x30A46u, 0x0B0Bu, 0x4005Au, 0x40C3Du, 0x0A0Au, 0x0B0Bu,
    0x1414u, 0x1616u, 0x1515u, 0x20014u, 0x1414u, 0x1616u, 0x1515u, 0x20014u,
    0x1616u, 0x0A0Au, 0x1515u, 0x20014u, 0x0B0Bu, 0x0A0Au, 0x1515u, 0x20014u,
    0x1414u, 0x20B3Cu, 0x1515u, 0x2005Au, 0x1414u, 0x20B3Cu, 0x1515u, 0x2005Au,
    0x1616u, 0x10014u, 0x1515u, 0x20014u, 0x0B0Bu, 0x10064u, 0x1515u, 0x20014u,
    0x1515u, 0x1616u, 0x0A0Au, 0x20014u, 0x0C0Cu, 0x1616u, 0x0A0Au, 0x20014u,
    0x40A46u, 0x10A46u, 0x30A46u, 0x20014u, 0x40014u, 0x0A0Au, 0x0A0Au, 0x20014u,
    0x1515u, 0x0B0Bu, 0x30A46u, 0x20014u, 0x0C0Cu, 0x20B3Cu, 0x0A0Au, 0x2005Au,
    0x0A0Au, 0x10014u, 0x0A0Au, 0x20014u, 0x40014u, 0x10064u, 0x0A0Au, 0x20014u,
    0x1414u, 0x1414u, 0x0C0Cu, 0x0B0Bu, 0x1414u, 0x1414u, 0x0C0Cu, 0x0B0Bu,
    0x1616u, 0x1515u, 0x0C0Cu, 0x0B0Bu, 0x0B0Bu, 0x1515u, 0x0C0Cu, 0x0B0Bu,
    0x1414u, 0x1414u, 0x0C0Cu, 0x0B0Bu, 0x1414u, 0x1414u, 0x0C0Cu, 0x0B0Bu,
    0x1616u, 0x0C0Cu, 0x0C0Cu, 0x0B0Bu, 0x0B0Bu, 0x0C0Cu, 0x0C0Cu, 0x0B0Bu,
    0x1515u, 0x1414u, 0x3005Au, 0x30B3Cu, 0x0C0Cu, 0x1414u, 0x30064u, 0x0B0Bu,
    0x40A46u, 0x1515u, 0x30014u, 0x0B0Bu, 0x40014u, 0x1515u, 0x30064u, 0x0B0Bu,
    0x1515u, 0x1414u, 0x3005Au, 0x30B3Cu, 0x0C0Cu, 0x1414u, 0x30064u, 0x0B0Bu,
    0x0A0Au, 0x0C0Cu, 0x3005Au, 0x30B3Cu, 0x40064u, 0x0C0Cu, 0x30064u, 0x0B0Bu,
    0x1414u, 0x1616u, 0x20C3Du, 0x2005Au, 0x1414u, 0x1616u, 0x20C3Du, 0x2005Au,
    0x1616u, 0x10A46u, 0x0C0Cu, 0x20014u, 0x0B0Bu, 0x0A0Au, 0x20C3Du, 0x2005Au,
    0x1414u, 0x0B0Bu, 0x0C0Cu, 0x20064u, 0x1414u, 0x0B0Bu, 0x0C0Cu, 0x20064u,
    0x1616u, 0x10014u, 0x0C0Cu, 0x20064u, 0x0B0Bu, 0x10064u, 0x0C0Cu, 0x20064u,
    0x1515u, 0x1616u, 0x30014u, 0x20014u, 0x0C0Cu, 0x1616u, 0x30064u, 0x20014u,
    0x0A0Au, 0x0A0Au, 0x30014u, 0x20014u, 0x40014u, 0x0A0Au, 0x30064u, 0x20014u,
    0x1515u, 0x0B0Bu, 0x30014u, 0x20064u, 0x0C0Cu, 0x0B0Bu, 0x30064u, 0x20064u,
    0x0A0Au, 0x10014u, 0x30014u, 0x20064u, 0x40064u, 0x10064u, 0x30064u, 0x20064u,
);
// END HQ2X_WEIGHTS


/// The YUV triple HQ2x compares neighbours in.
fn hq2x_yuv(c: vec3<f32>) -> vec3<f32> {
    return vec3<f32>(
        0.299 * c.r + 0.587 * c.g + 0.114 * c.b,
        -0.169 * c.r - 0.331 * c.g + 0.5 * c.b,
        0.5 * c.r - 0.419 * c.g - 0.081 * c.b,
    );
}

/// The C `yuv_diff`: a neighbour differs when any YUV component passes its
/// threshold (48, 7 and 6 in 8-bit units).
fn hq2x_diff(a: vec3<f32>, b: vec3<f32>) -> bool {
    let d = abs(hq2x_yuv(a) - hq2x_yuv(b));
    return d.x > 48.0 / 255.0 || d.y > 7.0 / 255.0 || d.z > 6.0 / 255.0;
}

/// The three neighbour roles n1, n2, n3 of one quadrant. They are the
/// arguments of that quadrant's PIXELxy macros in the C:
///   00: n1=NW n2=W  n3=N      01: n1=NE n2=N  n3=E
///   10: n1=SW n2=S  n3=W      11: n1=SE n2=E  n3=S
fn hq2x_roles(w: array<vec3<f32>, 10>, quadrant: u32) -> array<vec3<f32>, 3> {
    switch quadrant {
        case 0u: {
            return array<vec3<f32>, 3>(w[1], w[4], w[2]);
        }
        case 1u: {
            return array<vec3<f32>, 3>(w[3], w[2], w[6]);
        }
        case 2u: {
            return array<vec3<f32>, 3>(w[7], w[8], w[4]);
        }
        default: {
            return array<vec3<f32>, 3>(w[9], w[6], w[8]);
        }
    }
}

/// One of the four conditions the C switch branches on.
fn hq2x_condition(condition: u32, w: array<vec3<f32>, 10>) -> bool {
    switch condition {
        case 1u: {
            return hq2x_diff(w[2], w[6]);
        }
        case 2u: {
            return hq2x_diff(w[6], w[8]);
        }
        case 3u: {
            return hq2x_diff(w[8], w[4]);
        }
        case 4u: {
            return hq2x_diff(w[4], w[2]);
        }
        default: {
            return false;
        }
    }
}

/// The twelve hqx interpolation codes, with E the centre and n the quadrant's
/// three neighbour roles (3E+n)/4, (2E+a+b)/4, (5E+2a+b)/8, (6E+a+b)/8,
/// (2E+3a+3b)/8 and (14E+a+b)/16.
fn hq2x_interp(code: u32, e: vec3<f32>, n: array<vec3<f32>, 3>) -> vec3<f32> {
    switch code {
        case 10u: {
            return (3.0 * e + n[0]) / 4.0;
        }
        case 11u: {
            return (3.0 * e + n[1]) / 4.0;
        }
        case 12u: {
            return (3.0 * e + n[2]) / 4.0;
        }
        case 20u: {
            return (2.0 * e + n[1] + n[2]) / 4.0;
        }
        case 21u: {
            return (2.0 * e + n[0] + n[2]) / 4.0;
        }
        case 22u: {
            return (2.0 * e + n[0] + n[1]) / 4.0;
        }
        case 60u: {
            return (5.0 * e + 2.0 * n[2] + n[1]) / 8.0;
        }
        case 61u: {
            return (5.0 * e + 2.0 * n[1] + n[2]) / 8.0;
        }
        case 70u: {
            return (6.0 * e + n[1] + n[2]) / 8.0;
        }
        case 90u: {
            return (2.0 * e + 3.0 * n[1] + 3.0 * n[2]) / 8.0;
        }
        case 100u: {
            return (14.0 * e + n[1] + n[2]) / 16.0;
        }
        default: {
            return e;
        }
    }
}

/// One 2x2 output pixel: decode its table entry, then interpolate.
fn hq2x_quadrant(pattern: u32, quadrant: u32, w: array<vec3<f32>, 10>) -> vec3<f32> {
    let entry = HQ2X_WEIGHTS[pattern * 4u + quadrant];
    let code_false = entry & 0xFFu;
    let code_true = (entry >> 8u) & 0xFFu;
    let condition = (entry >> 16u) & 0x3u;
    let n = hq2x_roles(w, quadrant);
    let code = select(code_false, code_true, hq2x_condition(condition, w));
    return hq2x_interp(code, w[5], n);
}

fn hq2x(grid: VirtualGrid) -> vec3<f32> {
    var w: array<vec3<f32>, 10>;
    w[1] = nes_texel(grid.cell + vec2<f32>(-1.0, -1.0));
    w[2] = nes_texel(grid.cell + vec2<f32>(0.0, -1.0));
    w[3] = nes_texel(grid.cell + vec2<f32>(1.0, -1.0));
    w[4] = nes_texel(grid.cell + vec2<f32>(-1.0, 0.0));
    w[5] = nes_texel(grid.cell);
    w[6] = nes_texel(grid.cell + vec2<f32>(1.0, 0.0));
    w[7] = nes_texel(grid.cell + vec2<f32>(-1.0, 1.0));
    w[8] = nes_texel(grid.cell + vec2<f32>(0.0, 1.0));
    w[9] = nes_texel(grid.cell + vec2<f32>(1.0, 1.0));
    let e = w[5];
    var pattern = 0u;
    if (hq2x_diff(w[1], e)) {
        pattern = pattern | 1u;
    }
    if (hq2x_diff(w[2], e)) {
        pattern = pattern | 2u;
    }
    if (hq2x_diff(w[3], e)) {
        pattern = pattern | 4u;
    }
    if (hq2x_diff(w[4], e)) {
        pattern = pattern | 8u;
    }
    if (hq2x_diff(w[6], e)) {
        pattern = pattern | 16u;
    }
    if (hq2x_diff(w[7], e)) {
        pattern = pattern | 32u;
    }
    if (hq2x_diff(w[8], e)) {
        pattern = pattern | 64u;
    }
    if (hq2x_diff(w[9], e)) {
        pattern = pattern | 128u;
    }
    let quadrant = u32(grid.sub.y) * 2u + u32(grid.sub.x);
    return hq2x_quadrant(pattern, quadrant, w);
}

@fragment
fn fs_hq2x(in: VertexOutput) -> @location(0) vec4<f32> {
    let nearest = textureSample(frame_texture, frame_sampler, in.uv);
    let grid = virtual_grid(in.uv);
    return vec4<f32>(mix(nearest.rgb, hq2x(grid), grid.fade), nearest.a);
}

@fragment
fn fs_hq2x_srgb(in: VertexOutput) -> @location(0) vec4<f32> {
    let nearest = textureSample(frame_texture, frame_sampler, in.uv);
    let grid = virtual_grid(in.uv);
    return vec4<f32>(srgb_to_linear(mix(nearest.rgb, hq2x(grid), grid.fade)), nearest.a);
}


// ---- HQ3x ----

/// HQ3x on the 3x virtual grid: classify the 3x3 neighbourhood, then pick
/// one interpolation per output position of the 3x3 block. For each source
/// pixel E (w[5]) the neighbours are laid out as in HQ2x above, and a
/// neighbour sets its pattern bit when it differs from E in YUV (the same
/// `hq2x_diff` thresholds and condition pairs as HQ2x). The pattern indexes
/// a per-position table of interpolation ops (the C switch encoded as data).
///
/// Adapted from grom358/hqx `src/hq3x.c` and `src/common.h` at commit
/// a1c7d415f4bb7b947c4c2e47faf220b0148f4bac
/// (https://github.com/grom358/hqx), LGPL-2.1-or-later, which is compatible
/// with this crate's GPL-3.0-or-later. Algorithm by Maxim Stepin.
/// HQ3X_WEIGHTS is generated from the C switch by
/// `nes_gui/tools/hq3x_table.py`; that script documents the entry layout
/// and derives each op from the C macro definitions.
// BEGIN HQ3X_WEIGHTS (generated by nes_gui/tools/hq3x_table.py)
const HQ3X_WEIGHTS: array<u32, 2304> = array<u32, 2304>(
    0x0404u, 0x0707u, 0x0404u, 0x0707u, 0x0000u, 0x0707u, 0x0404u, 0x0707u, 0x0404u,
    0x0404u, 0x0707u, 0x0404u, 0x0707u, 0x0000u, 0x0707u, 0x0404u, 0x0707u, 0x0404u,
    0x0101u, 0x0000u, 0x0101u, 0x0707u, 0x0000u, 0x0707u, 0x0404u, 0x0707u, 0x0404u,
    0x0303u, 0x0000u, 0x0101u, 0x0707u, 0x0000u, 0x0707u, 0x0404u, 0x0707u, 0x0404u,
    0x0404u, 0x0707u, 0x0404u, 0x0707u, 0x0000u, 0x0707u, 0x0404u, 0x0707u, 0x0404u,
    0x0404u, 0x0707u, 0x0404u, 0x0707u, 0x0000u, 0x0707u, 0x0404u, 0x0707u, 0x0404u,
    0x0101u, 0x0000u, 0x0303u, 0x0707u, 0x0000u, 0x0707u, 0x0404u, 0x0707u, 0x0404u,
    0x0303u, 0x0000u, 0x0303u, 0x0707u, 0x0000u, 0x0707u, 0x0404u, 0x0707u, 0x0404u,
    0x0101u, 0x0707u, 0x0404u, 0x0000u, 0x0000u, 0x0707u, 0x0101u, 0x0707u, 0x0404u,
    0x0202u, 0x0707u, 0x0404u, 0x0000u, 0x0000u, 0x0707u, 0x0101u, 0x0707u, 0x0404u,
    0x40105u, 0x40008u, 0x0101u, 0x40008u, 0x0000u, 0x0707u, 0x0101u, 0x0707u, 0x0404u,
    0x40005u, 0x40008u, 0x0101u, 0x40008u, 0x0000u, 0x0707u, 0x0101u, 0x0707u, 0x0404u,
    0x0101u, 0x0707u, 0x0404u, 0x0000u, 0x0000u, 0x0707u, 0x0101u, 0x0707u, 0x0404u,
    0x0202u, 0x0707u, 0x0404u, 0x0000u, 0x0000u, 0x0707u, 0x0101u, 0x0707u, 0x0404u,
    0x40106u, 0x40009u, 0x40304u, 0x40007u, 0x0000u, 0x0707u, 0x0101u, 0x0707u, 0x0404u,
    0x40006u, 0x40009u, 0x40304u, 0x40007u, 0x0000u, 0x0707u, 0x0101u, 0x0707u, 0x0404u,
    0x0404u, 0x0707u, 0x0101u, 0x0707u, 0x0000u, 0x0000u, 0x0404u, 0x0707u, 0x0101u,
    0x0404u, 0x0707u, 0x0101u, 0x0707u, 0x0000u, 0x0000u, 0x0404u, 0x0707u, 0x0101u,
    0x0101u, 0x10008u, 0x10105u, 0x0707u, 0x0000u, 0x10008u, 0x0404u, 0x0707u, 0x0101u,
    0x10304u, 0x10009u, 0x10106u, 0x0707u, 0x0000u, 0x10007u, 0x0404u, 0x0707u, 0x0101u,
    0x0404u, 0x0707u, 0x0202u, 0x0707u, 0x0000u, 0x0000u, 0x0404u, 0x0707u, 0x0101u,
    0x0404u, 0x0707u, 0x0202u, 0x0707u, 0x0000u, 0x0000u, 0x0404u, 0x0707u, 0x0101u,
    0x0101u, 0x10008u, 0x10005u, 0x0707u, 0x0000u, 0x10008u, 0x0404u, 0x0707u, 0x0101u,
    0x10304u, 0x10009u, 0x10006u, 0x0707u, 0x0000u, 0x10007u, 0x0404u, 0x0707u, 0x0101u,
    0x0101u, 0x0707u, 0x0101u, 0x0000u, 0x0000u, 0x0000u, 0x0101u, 0x0707u, 0x0101u,
    0x0202u, 0x0707u, 0x0101u, 0x0000u, 0x0000u, 0x0000u, 0x0101u, 0x0707u, 0x0101u,
    0x40005u, 0x0000u, 0x10005u, 0x40008u, 0x0000u, 0x10008u, 0x0101u, 0x0707u, 0x0101u,
    0x40005u, 0x40008u, 0x0101u, 0x40008u, 0x0000u, 0x0000u, 0x0101u, 0x0707u, 0x0101u,
    0x0101u, 0x0707u, 0x0202u, 0x0000u, 0x0000u, 0x0000u, 0x0101u, 0x0707u, 0x0101u,
    0x0202u, 0x0707u, 0x0202u, 0x0000u, 0x0000u, 0x0000u, 0x0101u, 0x0707u, 0x0101u,
    0x0101u, 0x10008u, 0x10005u, 0x0000u, 0x0000u, 0x10008u, 0x0101u, 0x0707u, 0x0101u,
    0x40005u, 0x0000u, 0x10005u, 0x40008u, 0x0000u, 0x10008u, 0x0101u, 0x0707u, 0x0101u,
    0x0404u, 0x0707u, 0x0404u, 0x0707u, 0x0000u, 0x0707u, 0x0404u, 0x0707u, 0x0404u,
    0x0404u, 0x0707u, 0x0404u, 0x0707u, 0x0000u, 0x0707u, 0x0404u, 0x0707u, 0x0404u,
    0x0101u, 0x0000u, 0x0101u, 0x0707u, 0x0000u, 0x0707u, 0x0404u, 0x0707u, 0x0404u,
    0x0303u, 0x0000u, 0x0101u, 0x0707u, 0x0000u, 0x0707u, 0x0404u, 0x0707u, 0x0404u,
    0x0404u, 0x0707u, 0x0404u, 0x0707u, 0x0000u, 0x0707u, 0x0404u, 0x0707u, 0x0404u,
    0x0404u, 0x0707u, 0x0404u, 0x0707u, 0x0000u, 0x0707u, 0x0404u, 0x0707u, 0x0404u,
    0x0101u, 0x0000u, 0x0303u, 0x0707u, 0x0000u, 0x0707u, 0x0404u, 0x0707u, 0x0404u,
    0x0303u, 0x0000u, 0x0303u, 0x0707u, 0x0000u, 0x0707u, 0x0404u, 0x0707u, 0x0404u,
    0x0101u, 0x0707u, 0x0404u, 0x0000u, 0x0000u, 0x0707u, 0x0202u, 0x0707u, 0x0404u,
    0x0202u, 0x0707u, 0x0404u, 0x0000u, 0x0000u, 0x0707u, 0x0202u, 0x0707u, 0x0404u,
    0x40106u, 0x40007u, 0x0101u, 0x40009u, 0x0000u, 0x0707u, 0x40204u, 0x0707u, 0x0404u,
    0x40006u, 0x40007u, 0x0101u, 0x40009u, 0x0000u, 0x0707u, 0x40204u, 0x0707u, 0x0404u,
    0x0101u, 0x0707u, 0x0404u, 0x0000u, 0x0000u, 0x0707u, 0x0202u, 0x0707u, 0x0404u,
    0x0202u, 0x0707u, 0x0404u, 0x0000u, 0x0000u, 0x0707u, 0x0202u, 0x0707u, 0x0404u,
    0x40104u, 0x0000u, 0x0303u, 0x0000u, 0x0000u, 0x0707u, 0x0202u, 0x0707u, 0x0404u,
    0x40004u, 0x0000u, 0x0303u, 0x0000u, 0x0000u, 0x0707u, 0x0202u, 0x0707u, 0x0404u,
    0x0404u, 0x0707u, 0x0101u, 0x0707u, 0x0000u, 0x0000u, 0x0404u, 0x0707u, 0x0101u,
    0x0404u, 0x0707u, 0x0101u, 0x0707u, 0x0000u, 0x0000u, 0x0404u, 0x0707u, 0x0101u,
    0x0101u, 0x10008u, 0x10105u, 0x0707u, 0x0000u, 0x10008u, 0x0404u, 0x0707u, 0x0101u,
    0x10304u, 0x10009u, 0x10106u, 0x0707u, 0x0000u, 0x10007u, 0x0404u, 0x0707u, 0x0101u,
    0x0404u, 0x0707u, 0x0202u, 0x0707u, 0x0000u, 0x0000u, 0x0404u, 0x0707u, 0x0101u,
    0x0404u, 0x0707u, 0x0202u, 0x0707u, 0x0000u, 0x0000u, 0x0404u, 0x0707u, 0x0101u,
    0x0101u, 0x10008u, 0x10005u, 0x0707u, 0x0000u, 0x10008u, 0x0404u, 0x0707u, 0x0101u,
    0x10304u, 0x10009u, 0x10006u, 0x0707u, 0x0000u, 0x10007u, 0x0404u, 0x0707u, 0x0101u,
    0x0101u, 0x0707u, 0x0101u, 0x0000u, 0x0000u, 0x0000u, 0x0202u, 0x0707u, 0x0101u,
    0x0202u, 0x0707u, 0x0101u, 0x0000u, 0x0000u, 0x0000u, 0x0202u, 0x0707u, 0x0101u,
    0x40104u, 0x0000u, 0x10104u, 0x0000u, 0x0000u, 0x0000u, 0x0202u, 0x0707u, 0x0101u,
    0x40005u, 0x40008u, 0x10104u, 0x40008u, 0x0000u, 0x0000u, 0x0202u, 0x0707u, 0x0101u,
    0x0101u, 0x0707u, 0x0202u, 0x0000u, 0x0000u, 0x0000u, 0x0202u, 0x0707u, 0x0101u,
    0x0202u, 0x0707u, 0x0202u, 0x0000u, 0x0000u, 0x0000u, 0x0202u, 0x0707u, 0x0101u,
    0x0101u, 0x10008u, 0x10005u, 0x0000u, 0x0000u, 0x10008u, 0x0202u, 0x0707u, 0x0101u,
    0x40004u, 0x0000u, 0x10005u, 0x0000u, 0x0000u, 0x10008u, 0x0202u, 0x0707u, 0x0101u,
    0x0404u, 0x0707u, 0x0404u, 0x0707u, 0x0000u, 0x0707u, 0x0101u, 0x0000u, 0x0101u,
    0x0404u, 0x0707u, 0x0404u, 0x0707u, 0x0000u, 0x0707u, 0x0101u, 0x0000u, 0x0101u,
    0x0101u, 0x0000u, 0x0101u, 0x0707u, 0x0000u, 0x0707u, 0x0101u, 0x0000u, 0x0101u,
    0x0303u, 0x0000u, 0x0101u, 0x0707u, 0x0000u, 0x0707u, 0x0101u, 0x0000u, 0x0101u,
    0x0404u, 0x0707u, 0x0404u, 0x0707u, 0x0000u, 0x0707u, 0x0101u, 0x0000u, 0x0101u,
    0x0404u, 0x0707u, 0x0404u, 0x0707u, 0x0000u, 0x0707u, 0x0101u, 0x0000u, 0x0101u,
    0x0101u, 0x0000u, 0x0303u, 0x0707u, 0x0000u, 0x0707u, 0x0101u, 0x0000u, 0x0101u,
    0x0303u, 0x0000u, 0x0303u, 0x0707u, 0x0000u, 0x0707u, 0x0101u, 0x0000u, 0x0101u,
    0x0101u, 0x0707u, 0x0404u, 0x30008u, 0x0000u, 0x0707u, 0x30105u, 0x30008u, 0x0101u,
    0x30204u, 0x0707u, 0x0404u, 0x30009u, 0x0000u, 0x0707u, 0x30106u, 0x30007u, 0x0101u,
    0x40005u, 0x40008u, 0x0101u, 0x0000u, 0x0000u, 0x0707u, 0x30005u, 0x30008u, 0x0101u,
    0x40005u, 0x40008u, 0x0101u, 0x40008u, 0x0000u, 0x0707u, 0x0101u, 0x0000u, 0x0101u,
    0x0101u, 0x0707u, 0x0404u, 0x30008u, 0x0000u, 0x0707u, 0x30105u, 0x30008u, 0x0101u,
    0x30204u, 0x0707u, 0x0404u, 0x30009u, 0x0000u, 0x0707u, 0x30106u, 0x30007u, 0x0101u,
    0x40104u, 0x0000u, 0x0303u, 0x0000u, 0x0000u, 0x0707u, 0x30104u, 0x0000u, 0x0101u,
    0x40005u, 0x40008u, 0x0303u, 0x40008u, 0x0000u, 0x0707u, 0x30104u, 0x0000u, 0x0101u,
    0x0404u, 0x0707u, 0x0101u, 0x0707u, 0x0000u, 0x20008u, 0x0101u, 0x20008u, 0x20105u,
    0x0404u, 0x0707u, 0x0101u, 0x0707u, 0x0000u, 0x20008u, 0x0101u, 0x20008u, 0x20105u,
    0x0101u, 0x10008u, 0x10005u, 0x0707u, 0x0000u, 0x0000u, 0x0101u, 0x20008u, 0x20005u,
    0x0303u, 0x0000u, 0x10104u, 0x0707u, 0x0000u, 0x0000u, 0x0101u, 0x0000u, 0x20104u,
    0x0404u, 0x0707u, 0x20204u, 0x0707u, 0x0000u, 0x20009u, 0x0101u, 0x20007u, 0x20106u,
    0x0404u, 0x0707u, 0x20204u, 0x0707u, 0x0000u, 0x20009u, 0x0101u, 0x20007u, 0x20106u,
    0x0101u, 0x10008u, 0x10005u, 0x0707u, 0x0000u, 0x10008u, 0x0101u, 0x0000u, 0x0101u,
    0x0303u, 0x10008u, 0x10005u, 0x0707u, 0x0000u, 0x10008u, 0x0101u, 0x0000u, 0x20104u,
    0x0101u, 0x0707u, 0x0101u, 0x30008u, 0x0000u, 0x20008u, 0x30005u, 0x0000u, 0x20005u,
    0x0202u, 0x0707u, 0x0101u, 0x0000u, 0x0000u, 0x0000u, 0x30104u, 0x0000u, 0x20104u,
    0x40104u, 0x0000u, 0x10104u, 0x0000u, 0x0000u, 0x0000u, 0x30104u, 0x0000u, 0x20104u,
    0x40005u, 0x40008u, 0x10104u, 0x40008u, 0x0000u, 0x0000u, 0x30104u, 0x0000u, 0x20104u,
    0x0101u, 0x0707u, 0x0202u, 0x0000u, 0x0000u, 0x0000u, 0x30104u, 0x0000u, 0x20104u,
    0x0202u, 0x0707u, 0x0202u, 0x0000u, 0x0000u, 0x0000u, 0x30104u, 0x0000u, 0x20104u,
    0x40104u, 0x10008u, 0x10005u, 0x0000u, 0x0000u, 0x10008u, 0x30104u, 0x0000u, 0x20104u,
    0x40005u, 0x0000u, 0x10005u, 0x40008u, 0x0000u, 0x10008u, 0x0101u, 0x0000u, 0x0101u,
    0x0404u, 0x0707u, 0x0404u, 0x0707u, 0x0000u, 0x0707u, 0x0303u, 0x0000u, 0x0101u,
    0x0404u, 0x0707u, 0x0404u, 0x0707u, 0x0000u, 0x0707u, 0x0303u, 0x0000u, 0x0101u,
    0x0101u, 0x0000u, 0x0101u, 0x0707u, 0x0000u, 0x0707u, 0x0303u, 0x0000u, 0x0101u,
    0x0303u, 0x0000u, 0x0101u, 0x0707u, 0x0000u, 0x0707u, 0x0303u, 0x0000u, 0x0101u,
    0x0404u, 0x0707u, 0x0404u, 0x0707u, 0x0000u, 0x0707u, 0x0303u, 0x0000u, 0x0101u,
    0x0404u, 0x0707u, 0x0404u, 0x0707u, 0x0000u, 0x0707u, 0x0303u, 0x0000u, 0x0101u,
    0x0101u, 0x0000u, 0x0303u, 0x0707u, 0x0000u, 0x0707u, 0x0303u, 0x0000u, 0x0101u,
    0x0303u, 0x0000u, 0x0303u, 0x0707u, 0x0000u, 0x0707u, 0x0303u, 0x0000u, 0x0101u,
    0x0101u, 0x0707u, 0x0404u, 0x30008u, 0x0000u, 0x0707u, 0x30005u, 0x30008u, 0x0101u,
    0x30204u, 0x0707u, 0x0404u, 0x30009u, 0x0000u, 0x0707u, 0x30006u, 0x30007u, 0x0101u,
    0x0101u, 0x0000u, 0x0101u, 0x30008u, 0x0000u, 0x0707u, 0x30005u, 0x30008u, 0x0101u,
    0x40005u, 0x40008u, 0x0101u, 0x0000u, 0x0000u, 0x0707u, 0x30005u, 0x30008u, 0x0101u,
    0x0101u, 0x0707u, 0x0404u, 0x30008u, 0x0000u, 0x0707u, 0x30005u, 0x30008u, 0x0101u,
    0x30204u, 0x0707u, 0x0404u, 0x30009u, 0x0000u, 0x0707u, 0x30006u, 0x30007u, 0x0101u,
    0x0101u, 0x0000u, 0x0303u, 0x30008u, 0x0000u, 0x0707u, 0x30005u, 0x30008u, 0x0101u,
    0x40004u, 0x0000u, 0x0303u, 0x0000u, 0x0000u, 0x0707u, 0x30005u, 0x30008u, 0x0101u,
    0x0404u, 0x0707u, 0x0101u, 0x0707u, 0x0000u, 0x20007u, 0x20304u, 0x20009u, 0x20106u,
    0x0404u, 0x0707u, 0x0101u, 0x0707u, 0x0000u, 0x20007u, 0x20304u, 0x20009u, 0x20106u,
    0x0101u, 0x0000u, 0x10104u, 0x0707u, 0x0000u, 0x0000u, 0x0303u, 0x0000u, 0x20104u,
    0x0303u, 0x0000u, 0x10104u, 0x0707u, 0x0000u, 0x0000u, 0x0303u, 0x0000u, 0x20104u,
    0x0404u, 0x0707u, 0x0202u, 0x0707u, 0x0000u, 0x0000u, 0x0303u, 0x0000u, 0x20104u,
    0x0404u, 0x0707u, 0x0202u, 0x0707u, 0x0000u, 0x0000u, 0x0303u, 0x0000u, 0x20104u,
    0x0101u, 0x10008u, 0x10005u, 0x0707u, 0x0000u, 0x10008u, 0x0303u, 0x0000u, 0x0101u,
    0x10304u, 0x10009u, 0x10006u, 0x0707u, 0x0000u, 0x10007u, 0x0303u, 0x0000u, 0x0101u,
    0x0101u, 0x0707u, 0x0101u, 0x30008u, 0x0000u, 0x0000u, 0x30005u, 0x30008u, 0x0101u,
    0x0202u, 0x0707u, 0x0101u, 0x30008u, 0x0000u, 0x0000u, 0x30005u, 0x30008u, 0x20104u,
    0x40104u, 0x0000u, 0x10104u, 0x30008u, 0x0000u, 0x0000u, 0x30005u, 0x30008u, 0x20104u,
    0x40005u, 0x40008u, 0x0101u, 0x0000u, 0x0000u, 0x0000u, 0x30005u, 0x30008u, 0x0101u,
    0x0101u, 0x0707u, 0x0202u, 0x30008u, 0x0000u, 0x0000u, 0x30005u, 0x30008u, 0x0101u,
    0x30204u, 0x0707u, 0x0202u, 0x30009u, 0x0000u, 0x0000u, 0x30006u, 0x30007u, 0x0101u,
    0x0101u, 0x10008u, 0x10005u, 0x30008u, 0x0000u, 0x10008u, 0x30005u, 0x30008u, 0x0101u,
    0x40004u, 0x40008u, 0x10005u, 0x40008u, 0x0000u, 0x10008u, 0x30005u, 0x30008u, 0x0101u,
    0x0404u, 0x0707u, 0x0404u, 0x0707u, 0x0000u, 0x0707u, 0x0404u, 0x0707u, 0x0404u,
    0x0404u, 0x0707u, 0x0404u, 0x0707u, 0x0000u, 0x0707u, 0x0404u, 0x0707u, 0x0404u,
    0x0101u, 0x0000u, 0x0101u, 0x0707u, 0x0000u, 0x0707u, 0x0404u, 0x0707u, 0x0404u,
    0x0303u, 0x0000u, 0x0101u, 0x0707u, 0x0000u, 0x0707u, 0x0404u, 0x0707u, 0x0404u,
    0x0404u, 0x0707u, 0x0404u, 0x0707u, 0x0000u, 0x0707u, 0x0404u, 0x0707u, 0x0404u,
    0x0404u, 0x0707u, 0x0404u, 0x0707u, 0x0000u, 0x0707u, 0x0404u, 0x0707u, 0x0404u,
    0x0101u, 0x0000u, 0x0303u, 0x0707u, 0x0000u, 0x0707u, 0x0404u, 0x0707u, 0x0404u,
    0x0303u, 0x0000u, 0x0303u, 0x0707u, 0x0000u, 0x0707u, 0x0404u, 0x0707u, 0x0404u,
    0x0101u, 0x0707u, 0x0404u, 0x0000u, 0x0000u, 0x0707u, 0x0101u, 0x0707u, 0x0404u,
    0x0202u, 0x0707u, 0x0404u, 0x0000u, 0x0000u, 0x0707u, 0x0101u, 0x0707u, 0x0404u,
    0x40105u, 0x40008u, 0x0101u, 0x40008u, 0x0000u, 0x0707u, 0x0101u, 0x0707u, 0x0404u,
    0x40005u, 0x40008u, 0x0101u, 0x40008u, 0x0000u, 0x0707u, 0x0101u, 0x0707u, 0x0404u,
    0x0101u, 0x0707u, 0x0404u, 0x0000u, 0x0000u, 0x0707u, 0x0101u, 0x0707u, 0x0404u,
    0x0202u, 0x0707u, 0x0404u, 0x0000u, 0x0000u, 0x0707u, 0x0101u, 0x0707u, 0x0404u,
    0x40106u, 0x40009u, 0x40304u, 0x40007u, 0x0000u, 0x0707u, 0x0101u, 0x0707u, 0x0404u,
    0x40006u, 0x40009u, 0x40304u, 0x40007u, 0x0000u, 0x0707u, 0x0101u, 0x0707u, 0x0404u,
    0x0404u, 0x0707u, 0x0101u, 0x0707u, 0x0000u, 0x0000u, 0x0404u, 0x0707u, 0x0202u,
    0x0404u, 0x0707u, 0x0101u, 0x0707u, 0x0000u, 0x0000u, 0x0404u, 0x0707u, 0x0202u,
    0x0101u, 0x10007u, 0x10106u, 0x0707u, 0x0000u, 0x10009u, 0x0404u, 0x0707u, 0x10204u,
    0x0303u, 0x0000u, 0x10104u, 0x0707u, 0x0000u, 0x0000u, 0x0404u, 0x0707u, 0x0202u,
    0x0404u, 0x0707u, 0x0202u, 0x0707u, 0x0000u, 0x0000u, 0x0404u, 0x0707u, 0x0202u,
    0x0404u, 0x0707u, 0x0202u, 0x0707u, 0x0000u, 0x0000u, 0x0404u, 0x0707u, 0x0202u,
    0x0101u, 0x10007u, 0x10006u, 0x0707u, 0x0000u, 0x10009u, 0x0404u, 0x0707u, 0x10204u,
    0x0303u, 0x0000u, 0x10004u, 0x0707u, 0x0000u, 0x0000u, 0x0404u, 0x0707u, 0x0202u,
    0x0101u, 0x0707u, 0x0101u, 0x0000u, 0x0000u, 0x0000u, 0x0101u, 0x0707u, 0x0202u,
    0x0202u, 0x0707u, 0x0101u, 0x0000u, 0x0000u, 0x0000u, 0x0101u, 0x0707u, 0x0202u,
    0x40104u, 0x0000u, 0x10104u, 0x0000u, 0x0000u, 0x0000u, 0x0101u, 0x0707u, 0x0202u,
    0x40005u, 0x40008u, 0x0101u, 0x40008u, 0x0000u, 0x0000u, 0x0101u, 0x0707u, 0x0202u,
    0x0101u, 0x0707u, 0x0202u, 0x0000u, 0x0000u, 0x0000u, 0x0101u, 0x0707u, 0x0202u,
    0x0202u, 0x0707u, 0x0202u, 0x0000u, 0x0000u, 0x0000u, 0x0101u, 0x0707u, 0x0202u,
    0x40104u, 0x10008u, 0x10005u, 0x0000u, 0x0000u, 0x10008u, 0x0101u, 0x0707u, 0x0202u,
    0x40005u, 0x0000u, 0x10004u, 0x40008u, 0x0000u, 0x0000u, 0x0101u, 0x0707u, 0x0202u,
    0x0404u, 0x0707u, 0x0404u, 0x0707u, 0x0000u, 0x0707u, 0x0404u, 0x0707u, 0x0404u,
    0x0404u, 0x0707u, 0x0404u, 0x0707u, 0x0000u, 0x0707u, 0x0404u, 0x0707u, 0x0404u,
    0x0101u, 0x0000u, 0x0101u, 0x0707u, 0x0000u, 0x0707u, 0x0404u, 0x0707u, 0x0404u,
    0x0303u, 0x0000u, 0x0101u, 0x0707u, 0x0000u, 0x0707u, 0x0404u, 0x0707u, 0x0404u,
    0x0404u, 0x0707u, 0x0404u, 0x0707u, 0x0000u, 0x0707u, 0x0404u, 0x0707u, 0x0404u,
    0x0404u, 0x0707u, 0x0404u, 0x0707u, 0x0000u, 0x0707u, 0x0404u, 0x0707u, 0x0404u,
    0x0101u, 0x0000u, 0x0303u, 0x0707u, 0x0000u, 0x0707u, 0x0404u, 0x0707u, 0x0404u,
    0x0303u, 0x0000u, 0x0303u, 0x0707u, 0x0000u, 0x0707u, 0x0404u, 0x0707u, 0x0404u,
    0x0101u, 0x0707u, 0x0404u, 0x0000u, 0x0000u, 0x0707u, 0x0202u, 0x0707u, 0x0404u,
    0x0202u, 0x0707u, 0x0404u, 0x0000u, 0x0000u, 0x0707u, 0x0202u, 0x0707u, 0x0404u,
    0x40106u, 0x40007u, 0x0101u, 0x40009u, 0x0000u, 0x0707u, 0x40204u, 0x0707u, 0x0404u,
    0x40006u, 0x40007u, 0x0101u, 0x40009u, 0x0000u, 0x0707u, 0x40204u, 0x0707u, 0x0404u,
    0x0101u, 0x0707u, 0x0404u, 0x0000u, 0x0000u, 0x0707u, 0x0202u, 0x0707u, 0x0404u,
    0x0202u, 0x0707u, 0x0404u, 0x0000u, 0x0000u, 0x0707u, 0x0202u, 0x0707u, 0x0404u,
    0x40104u, 0x0000u, 0x0303u, 0x0000u, 0x0000u, 0x0707u, 0x0202u, 0x0707u, 0x0404u,
    0x40004u, 0x0000u, 0x0303u, 0x0000u, 0x0000u, 0x0707u, 0x0202u, 0x0707u, 0x0404u,
    0x0404u, 0x0707u, 0x0101u, 0x0707u, 0x0000u, 0x0000u, 0x0404u, 0x0707u, 0x0202u,
    0x0404u, 0x0707u, 0x0101u, 0x0707u, 0x0000u, 0x0000u, 0x0404u, 0x0707u, 0x0202u,
    0x0101u, 0x10007u, 0x10106u, 0x0707u, 0x0000u, 0x10009u, 0x0404u, 0x0707u, 0x10204u,
    0x0303u, 0x0000u, 0x10104u, 0x0707u, 0x0000u, 0x0000u, 0x0404u, 0x0707u, 0x0202u,
    0x0404u, 0x0707u, 0x0202u, 0x0707u, 0x0000u, 0x0000u, 0x0404u, 0x0707u, 0x0202u,
    0x0404u, 0x0707u, 0x0202u, 0x0707u, 0x0000u, 0x0000u, 0x0404u, 0x0707u, 0x0202u,
    0x0101u, 0x10007u, 0x10006u, 0x0707u, 0x0000u, 0x10009u, 0x0404u, 0x0707u, 0x10204u,
    0x0303u, 0x0000u, 0x10004u, 0x0707u, 0x0000u, 0x0000u, 0x0404u, 0x0707u, 0x0202u,
    0x0101u, 0x0707u, 0x0101u, 0x0000u, 0x0000u, 0x0000u, 0x0202u, 0x0707u, 0x0202u,
    0x0202u, 0x0707u, 0x0101u, 0x0000u, 0x0000u, 0x0000u, 0x0202u, 0x0707u, 0x0202u,
    0x40104u, 0x0000u, 0x10104u, 0x0000u, 0x0000u, 0x0000u, 0x0202u, 0x0707u, 0x0202u,
    0x40006u, 0x40007u, 0x0101u, 0x40009u, 0x0000u, 0x0000u, 0x40204u, 0x0707u, 0x0202u,
    0x0101u, 0x0707u, 0x0202u, 0x0000u, 0x0000u, 0x0000u, 0x0202u, 0x0707u, 0x0202u,
    0x0202u, 0x0707u, 0x0202u, 0x0000u, 0x0000u, 0x0000u, 0x0202u, 0x0707u, 0x0202u,
    0x0101u, 0x10007u, 0x10006u, 0x0000u, 0x0000u, 0x10009u, 0x0202u, 0x0707u, 0x10204u,
    0x40004u, 0x0000u, 0x10004u, 0x0000u, 0x0000u, 0x0000u, 0x0202u, 0x0707u, 0x0202u,
    0x0404u, 0x0707u, 0x0404u, 0x0707u, 0x0000u, 0x0707u, 0x0101u, 0x0000u, 0x0303u,
    0x0404u, 0x0707u, 0x0404u, 0x0707u, 0x0000u, 0x0707u, 0x0101u, 0x0000u, 0x0303u,
    0x0101u, 0x0000u, 0x0101u, 0x0707u, 0x0000u, 0x0707u, 0x0101u, 0x0000u, 0x0303u,
    0x0303u, 0x0000u, 0x0101u, 0x0707u, 0x0000u, 0x0707u, 0x0101u, 0x0000u, 0x0303u,
    0x0404u, 0x0707u, 0x0404u, 0x0707u, 0x0000u, 0x0707u, 0x0101u, 0x0000u, 0x0303u,
    0x0404u, 0x0707u, 0x0404u, 0x0707u, 0x0000u, 0x0707u, 0x0101u, 0x0000u, 0x0303u,
    0x0101u, 0x0000u, 0x0303u, 0x0707u, 0x0000u, 0x0707u, 0x0101u, 0x0000u, 0x0303u,
    0x0303u, 0x0000u, 0x0303u, 0x0707u, 0x0000u, 0x0707u, 0x0101u, 0x0000u, 0x0303u,
    0x0101u, 0x0707u, 0x0404u, 0x30007u, 0x0000u, 0x0707u, 0x30106u, 0x30009u, 0x30304u,
    0x0202u, 0x0707u, 0x0404u, 0x0000u, 0x0000u, 0x0707u, 0x30104u, 0x0000u, 0x0303u,
    0x40104u, 0x0000u, 0x0101u, 0x0000u, 0x0000u, 0x0707u, 0x30104u, 0x0000u, 0x0303u,
    0x40005u, 0x40008u, 0x0101u, 0x40008u, 0x0000u, 0x0707u, 0x0101u, 0x0000u, 0x0303u,
    0x0101u, 0x0707u, 0x0404u, 0x30007u, 0x0000u, 0x0707u, 0x30106u, 0x30009u, 0x30304u,
    0x0202u, 0x0707u, 0x0404u, 0x0000u, 0x0000u, 0x0707u, 0x30104u, 0x0000u, 0x0303u,
    0x40104u, 0x0000u, 0x0303u, 0x0000u, 0x0000u, 0x0707u, 0x30104u, 0x0000u, 0x0303u,
    0x40006u, 0x40009u, 0x40304u, 0x40007u, 0x0000u, 0x0707u, 0x0101u, 0x0000u, 0x0303u,
    0x0404u, 0x0707u, 0x0101u, 0x0707u, 0x0000u, 0x20008u, 0x0101u, 0x20008u, 0x20005u,
    0x0404u, 0x0707u, 0x0101u, 0x0707u, 0x0000u, 0x20008u, 0x0101u, 0x20008u, 0x20005u,
    0x0101u, 0x0000u, 0x0101u, 0x0707u, 0x0000u, 0x20008u, 0x0101u, 0x20008u, 0x20005u,
    0x0303u, 0x0000u, 0x0101u, 0x0707u, 0x0000u, 0x20008u, 0x0101u, 0x20008u, 0x20005u,
    0x0404u, 0x0707u, 0x20204u, 0x0707u, 0x0000u, 0x20009u, 0x0101u, 0x20007u, 0x20006u,
    0x0404u, 0x0707u, 0x20204u, 0x0707u, 0x0000u, 0x20009u, 0x0101u, 0x20007u, 0x20006u,
    0x0101u, 0x10008u, 0x10005u, 0x0707u, 0x0000u, 0x0000u, 0x0101u, 0x20008u, 0x20005u,
    0x0303u, 0x0000u, 0x10004u, 0x0707u, 0x0000u, 0x0000u, 0x0101u, 0x20008u, 0x20005u,
    0x0101u, 0x0707u, 0x0101u, 0x0000u, 0x0000u, 0x20008u, 0x0101u, 0x20008u, 0x20005u,
    0x0202u, 0x0707u, 0x0101u, 0x0000u, 0x0000u, 0x20008u, 0x0101u, 0x20008u, 0x20005u,
    0x40104u, 0x0000u, 0x10104u, 0x0000u, 0x0000u, 0x20008u, 0x30104u, 0x20008u, 0x20005u,
    0x40005u, 0x40008u, 0x0101u, 0x40008u, 0x0000u, 0x20008u, 0x0101u, 0x20008u, 0x20005u,
    0x0101u, 0x0707u, 0x0202u, 0x0000u, 0x0000u, 0x20008u, 0x30104u, 0x20008u, 0x20005u,
    0x0202u, 0x0707u, 0x20204u, 0x0000u, 0x0000u, 0x20009u, 0x0101u, 0x20007u, 0x20006u,
    0x0101u, 0x10008u, 0x10005u, 0x0000u, 0x0000u, 0x0000u, 0x0101u, 0x20008u, 0x20005u,
    0x40005u, 0x10008u, 0x10004u, 0x40008u, 0x0000u, 0x10008u, 0x0101u, 0x20008u, 0x20005u,
    0x0404u, 0x0707u, 0x0404u, 0x0707u, 0x0000u, 0x0707u, 0x0303u, 0x0000u, 0x0303u,
    0x0404u, 0x0707u, 0x0404u, 0x0707u, 0x0000u, 0x0707u, 0x0303u, 0x0000u, 0x0303u,
    0x0101u, 0x0000u, 0x0101u, 0x0707u, 0x0000u, 0x0707u, 0x0303u, 0x0000u, 0x0303u,
    0x0303u, 0x0000u, 0x0101u, 0x0707u, 0x0000u, 0x0707u, 0x0303u, 0x0000u, 0x0303u,
    0x0404u, 0x0707u, 0x0404u, 0x0707u, 0x0000u, 0x0707u, 0x0303u, 0x0000u, 0x0303u,
    0x0404u, 0x0707u, 0x0404u, 0x0707u, 0x0000u, 0x0707u, 0x0303u, 0x0000u, 0x0303u,
    0x0101u, 0x0000u, 0x0303u, 0x0707u, 0x0000u, 0x0707u, 0x0303u, 0x0000u, 0x0303u,
    0x0303u, 0x0000u, 0x0303u, 0x0707u, 0x0000u, 0x0707u, 0x0303u, 0x0000u, 0x0303u,
    0x0101u, 0x0707u, 0x0404u, 0x30007u, 0x0000u, 0x0707u, 0x30006u, 0x30009u, 0x30304u,
    0x0202u, 0x0707u, 0x0404u, 0x0000u, 0x0000u, 0x0707u, 0x30004u, 0x0000u, 0x0303u,
    0x40104u, 0x0000u, 0x0101u, 0x30008u, 0x0000u, 0x0707u, 0x30005u, 0x30008u, 0x0303u,
    0x40005u, 0x40008u, 0x0101u, 0x0000u, 0x0000u, 0x0707u, 0x30004u, 0x0000u, 0x0303u,
    0x0101u, 0x0707u, 0x0404u, 0x30007u, 0x0000u, 0x0707u, 0x30006u, 0x30009u, 0x30304u,
    0x0202u, 0x0707u, 0x0404u, 0x0000u, 0x0000u, 0x0707u, 0x30004u, 0x0000u, 0x0303u,
    0x0101u, 0x0000u, 0x0303u, 0x30007u, 0x0000u, 0x0707u, 0x30006u, 0x30009u, 0x30304u,
    0x40004u, 0x0000u, 0x0303u, 0x0000u, 0x0000u, 0x0707u, 0x30004u, 0x0000u, 0x0303u,
    0x0404u, 0x0707u, 0x0101u, 0x0707u, 0x0000u, 0x20007u, 0x20304u, 0x20009u, 0x20006u,
    0x0404u, 0x0707u, 0x0101u, 0x0707u, 0x0000u, 0x20007u, 0x20304u, 0x20009u, 0x20006u,
    0x0101u, 0x0000u, 0x10104u, 0x0707u, 0x0000u, 0x20008u, 0x0303u, 0x20008u, 0x20005u,
    0x0303u, 0x0000u, 0x0101u, 0x0707u, 0x0000u, 0x20007u, 0x20304u, 0x20009u, 0x20006u,
    0x0404u, 0x0707u, 0x0202u, 0x0707u, 0x0000u, 0x0000u, 0x0303u, 0x0000u, 0x20004u,
    0x0404u, 0x0707u, 0x0202u, 0x0707u, 0x0000u, 0x0000u, 0x0303u, 0x0000u, 0x20004u,
    0x0101u, 0x10008u, 0x10005u, 0x0707u, 0x0000u, 0x0000u, 0x0303u, 0x0000u, 0x20004u,
    0x0303u, 0x0000u, 0x10004u, 0x0707u, 0x0000u, 0x0000u, 0x0303u, 0x0000u, 0x20004u,
    0x0101u, 0x0707u, 0x0101u, 0x30008u, 0x0000u, 0x20008u, 0x30005u, 0x0000u, 0x20005u,
    0x0202u, 0x0707u, 0x0101u, 0x0000u, 0x0000u, 0x20008u, 0x30004u, 0x0000u, 0x20005u,
    0x0101u, 0x0000u, 0x0101u, 0x30008u, 0x0000u, 0x20008u, 0x30005u, 0x0000u, 0x20005u,
    0x40005u, 0x40008u, 0x0101u, 0x30008u, 0x0000u, 0x20008u, 0x30004u, 0x30008u, 0x20005u,
    0x0101u, 0x0707u, 0x0202u, 0x30008u, 0x0000u, 0x0000u, 0x30005u, 0x0000u, 0x20004u,
    0x0202u, 0x0707u, 0x0202u, 0x0000u, 0x0000u, 0x0000u, 0x30004u, 0x0000u, 0x20004u,
    0x0101u, 0x10008u, 0x10005u, 0x30008u, 0x0000u, 0x20008u, 0x30005u, 0x20008u, 0x20004u,
    0x40004u, 0x0000u, 0x10004u, 0x0000u, 0x0000u, 0x0000u, 0x30004u, 0x0000u, 0x20004u,
);
// END HQ3X_WEIGHTS


/// The three neighbour roles n[0], n[1], n[2] of one output position. For a
/// corner they are (diag, edgeA, edgeB): the diagonal neighbour and the two
/// orthogonal neighbours (up/down first, then left/right). For an edge-mid
/// output all three are its sole neighbour, of which only n[0] is used, and
/// for the centre all three are E (only op 0 is ever used there).
///   00: n=(NW,N,W)  01: n=(N,N,N)   02: n=(NE,N,E)
///   10: n=(W,W,W)   11: centre      12: n=(E,E,E)
///   20: n=(SW,S,W)  21: n=(S,S,S)   22: n=(SE,S,E)
fn hq3x_roles(w: array<vec3<f32>, 10>, position: u32) -> array<vec3<f32>, 3> {
    switch position {
        case 0u: {
            return array<vec3<f32>, 3>(w[1], w[2], w[4]);
        }
        case 1u: {
            return array<vec3<f32>, 3>(w[2], w[2], w[2]);
        }
        case 2u: {
            return array<vec3<f32>, 3>(w[3], w[2], w[6]);
        }
        case 3u: {
            return array<vec3<f32>, 3>(w[4], w[4], w[4]);
        }
        case 4u: {
            return array<vec3<f32>, 3>(w[5], w[5], w[5]);
        }
        case 5u: {
            return array<vec3<f32>, 3>(w[6], w[6], w[6]);
        }
        case 6u: {
            return array<vec3<f32>, 3>(w[7], w[8], w[4]);
        }
        case 7u: {
            return array<vec3<f32>, 3>(w[8], w[8], w[8]);
        }
        default: {
            return array<vec3<f32>, 3>(w[9], w[8], w[6]);
        }
    }
}

/// The nine interpolation ops, with E the centre and n the position's
/// neighbour roles above: ops 1-6 are the corner macros, ops 7-9 the
/// edge-mid macros, and op 0 is the plain centre assignment.
fn hq3x_interp(code: u32, e: vec3<f32>, n: array<vec3<f32>, 3>) -> vec3<f32> {
    switch code {
        case 1u: {
            return (3.0 * e + n[0]) / 4.0;
        }
        case 2u: {
            return (3.0 * e + n[1]) / 4.0;
        }
        case 3u: {
            return (3.0 * e + n[2]) / 4.0;
        }
        case 4u: {
            return (2.0 * e + n[1] + n[2]) / 4.0;
        }
        case 5u: {
            return (2.0 * e + 7.0 * n[1] + 7.0 * n[2]) / 16.0;
        }
        case 6u: {
            return (n[1] + n[2]) / 2.0;
        }
        case 7u: {
            return (3.0 * e + n[0]) / 4.0;
        }
        case 8u: {
            return (7.0 * e + n[0]) / 8.0;
        }
        case 9u: {
            return (3.0 * n[0] + e) / 4.0;
        }
        default: {
            return e;
        }
    }
}

/// One 3x3 output pixel: decode its table entry, then interpolate. The
/// condition ids and the YUV difference test are HQ2x's, shared above.
fn hq3x_position(pattern: u32, position: u32, w: array<vec3<f32>, 10>) -> vec3<f32> {
    let entry = HQ3X_WEIGHTS[pattern * 9u + position];
    let code_false = entry & 0xFFu;
    let code_true = (entry >> 8u) & 0xFFu;
    let condition = (entry >> 16u) & 0x3u;
    let n = hq3x_roles(w, position);
    let code = select(code_false, code_true, hq2x_condition(condition, w));
    return hq3x_interp(code, w[5], n);
}

fn hq3x(grid: VirtualGrid) -> vec3<f32> {
    var w: array<vec3<f32>, 10>;
    w[1] = nes_texel(grid.cell + vec2<f32>(-1.0, -1.0));
    w[2] = nes_texel(grid.cell + vec2<f32>(0.0, -1.0));
    w[3] = nes_texel(grid.cell + vec2<f32>(1.0, -1.0));
    w[4] = nes_texel(grid.cell + vec2<f32>(-1.0, 0.0));
    w[5] = nes_texel(grid.cell);
    w[6] = nes_texel(grid.cell + vec2<f32>(1.0, 0.0));
    w[7] = nes_texel(grid.cell + vec2<f32>(-1.0, 1.0));
    w[8] = nes_texel(grid.cell + vec2<f32>(0.0, 1.0));
    w[9] = nes_texel(grid.cell + vec2<f32>(1.0, 1.0));
    let e = w[5];
    var pattern = 0u;
    if (hq2x_diff(w[1], e)) {
        pattern = pattern | 1u;
    }
    if (hq2x_diff(w[2], e)) {
        pattern = pattern | 2u;
    }
    if (hq2x_diff(w[3], e)) {
        pattern = pattern | 4u;
    }
    if (hq2x_diff(w[4], e)) {
        pattern = pattern | 8u;
    }
    if (hq2x_diff(w[6], e)) {
        pattern = pattern | 16u;
    }
    if (hq2x_diff(w[7], e)) {
        pattern = pattern | 32u;
    }
    if (hq2x_diff(w[8], e)) {
        pattern = pattern | 64u;
    }
    if (hq2x_diff(w[9], e)) {
        pattern = pattern | 128u;
    }
    let position = u32(grid.sub.y) * 3u + u32(grid.sub.x);
    return hq3x_position(pattern, position, w);
}

@fragment
fn fs_hq3x(in: VertexOutput) -> @location(0) vec4<f32> {
    let nearest = textureSample(frame_texture, frame_sampler, in.uv);
    let grid = virtual_grid_n(in.uv, 3.0);
    return vec4<f32>(mix(nearest.rgb, hq3x(grid), grid.fade), nearest.a);
}

@fragment
fn fs_hq3x_srgb(in: VertexOutput) -> @location(0) vec4<f32> {
    let nearest = textureSample(frame_texture, frame_sampler, in.uv);
    let grid = virtual_grid_n(in.uv, 3.0);
    return vec4<f32>(srgb_to_linear(mix(nearest.rgb, hq3x(grid), grid.fade)), nearest.a);
}

// ---- HQ4x ----

/// HQ4x on the 4x virtual grid: classify the 3x3 neighbourhood, then pick
/// one interpolation per output position of the 4x4 block. For each source
/// pixel E (w[5]) the neighbours are laid out as in HQ2x above, and a
/// neighbour sets its pattern bit when it differs from E in YUV (the same
/// `hq2x_diff` thresholds and condition pairs as HQ2x). The pattern indexes
/// a per-position table of packed interpolation ops (the C switch encoded
/// as data; each op names an Interp formula and the slots of its
/// arguments in the position's quadrant slot array).
///
/// Adapted from grom358/hqx `src/hq4x.c` and `src/common.h` at commit
/// a1c7d415f4bb7b947c4c2e47faf220b0148f4bac
/// (https://github.com/grom358/hqx), LGPL-2.1-or-later, which is compatible
/// with this crate's GPL-3.0-or-later. Algorithm by Maxim Stepin.
/// HQ4X_WEIGHTS is generated from the C switch by
/// `nes_gui/tools/hq4x_table.py`; that script documents the entry layout
/// and derives each op from the C macro definitions.
// BEGIN HQ4X_WEIGHTS (generated by nes_gui/tools/hq4x_table.py)
const HQ4X_WEIGHTS: array<u32, 4096> = array<u32, 4096>(
    0x382382u, 0x386386u, 0x386386u, 0x382382u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x382382u, 0x386386u, 0x386386u, 0x382382u,
    0x382382u, 0x386386u, 0x386386u, 0x382382u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x382382u, 0x386386u, 0x386386u, 0x382382u,
    0x048048u, 0x041041u, 0x041041u, 0x048048u, 0x1C61C6u, 0x043043u, 0x043043u, 0x1C61C6u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x382382u, 0x386386u, 0x386386u, 0x382382u,
    0x0C80C8u, 0x0C30C3u, 0x041041u, 0x048048u, 0x0C80C8u, 0x0C30C3u, 0x043043u, 0x1C61C6u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x382382u, 0x386386u, 0x386386u, 0x382382u,
    0x382382u, 0x386386u, 0x386386u, 0x382382u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x382382u, 0x386386u, 0x386386u, 0x382382u,
    0x382382u, 0x386386u, 0x386386u, 0x382382u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x382382u, 0x386386u, 0x386386u, 0x382382u,
    0x048048u, 0x041041u, 0x0C30C3u, 0x0C80C8u, 0x1C61C6u, 0x043043u, 0x0C30C3u, 0x0C80C8u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x382382u, 0x386386u, 0x386386u, 0x382382u,
    0x0C80C8u, 0x0C30C3u, 0x0C30C3u, 0x0C80C8u, 0x0C80C8u, 0x0C30C3u, 0x0C30C3u, 0x0C80C8u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x382382u, 0x386386u, 0x386386u, 0x382382u,
    0x048048u, 0x186186u, 0x386386u, 0x382382u, 0x041041u, 0x043043u, 0x2C72C7u, 0x2C62C6u, 0x041041u, 0x043043u, 0x2C72C7u, 0x2C62C6u, 0x048048u, 0x186186u, 0x386386u, 0x382382u,
    0x088088u, 0x088088u, 0x386386u, 0x382382u, 0x083083u, 0x083083u, 0x2C72C7u, 0x2C62C6u, 0x041041u, 0x043043u, 0x2C72C7u, 0x2C62C6u, 0x048048u, 0x186186u, 0x386386u, 0x382382u,
    0x40480E5u, 0x4041025u, 0x041041u, 0x048048u, 0x4041035u, 0x4043000u, 0x043043u, 0x1C61C6u, 0x041041u, 0x043043u, 0x2C72C7u, 0x2C62C6u, 0x048048u, 0x186186u, 0x386386u, 0x382382u,
    0x40000E5u, 0x4000025u, 0x041041u, 0x048048u, 0x4000035u, 0x000000u, 0x043043u, 0x1C61C6u, 0x041041u, 0x043043u, 0x2C72C7u, 0x2C62C6u, 0x048048u, 0x186186u, 0x386386u, 0x382382u,
    0x048048u, 0x186186u, 0x386386u, 0x382382u, 0x041041u, 0x043043u, 0x2C72C7u, 0x2C62C6u, 0x041041u, 0x043043u, 0x2C72C7u, 0x2C62C6u, 0x048048u, 0x186186u, 0x386386u, 0x382382u,
    0x088088u, 0x088088u, 0x386386u, 0x382382u, 0x083083u, 0x083083u, 0x2C72C7u, 0x2C62C6u, 0x041041u, 0x043043u, 0x2C72C7u, 0x2C62C6u, 0x048048u, 0x186186u, 0x386386u, 0x382382u,
    0x40480E5u, 0x40410E8u, 0x40C3021u, 0x40C8081u, 0x4041232u, 0x40432C7u, 0x0C30C3u, 0x0C80C8u, 0x041041u, 0x043043u, 0x2C72C7u, 0x2C62C6u, 0x048048u, 0x186186u, 0x386386u, 0x382382u,
    0x40000E5u, 0x40000E8u, 0x40C3021u, 0x40C8081u, 0x4000232u, 0x40002C7u, 0x0C30C3u, 0x0C80C8u, 0x041041u, 0x043043u, 0x2C72C7u, 0x2C62C6u, 0x048048u, 0x186186u, 0x386386u, 0x382382u,
    0x382382u, 0x386386u, 0x186186u, 0x048048u, 0x2C62C6u, 0x2C72C7u, 0x043043u, 0x041041u, 0x2C62C6u, 0x2C72C7u, 0x043043u, 0x041041u, 0x382382u, 0x386386u, 0x186186u, 0x048048u,
    0x382382u, 0x386386u, 0x186186u, 0x048048u, 0x2C62C6u, 0x2C72C7u, 0x043043u, 0x041041u, 0x2C62C6u, 0x2C72C7u, 0x043043u, 0x041041u, 0x382382u, 0x386386u, 0x186186u, 0x048048u,
    0x048048u, 0x041041u, 0x1041025u, 0x10480E5u, 0x1C61C6u, 0x043043u, 0x1043000u, 0x1041035u, 0x2C62C6u, 0x2C72C7u, 0x043043u, 0x041041u, 0x382382u, 0x386386u, 0x186186u, 0x048048u,
    0x10C8081u, 0x10C3021u, 0x10410E8u, 0x10480E5u, 0x0C80C8u, 0x0C30C3u, 0x10432C7u, 0x1041232u, 0x2C62C6u, 0x2C72C7u, 0x043043u, 0x041041u, 0x382382u, 0x386386u, 0x186186u, 0x048048u,
    0x382382u, 0x386386u, 0x088088u, 0x088088u, 0x2C62C6u, 0x2C72C7u, 0x083083u, 0x083083u, 0x2C62C6u, 0x2C72C7u, 0x043043u, 0x041041u, 0x382382u, 0x386386u, 0x186186u, 0x048048u,
    0x382382u, 0x386386u, 0x088088u, 0x088088u, 0x2C62C6u, 0x2C72C7u, 0x083083u, 0x083083u, 0x2C62C6u, 0x2C72C7u, 0x043043u, 0x041041u, 0x382382u, 0x386386u, 0x186186u, 0x048048u,
    0x048048u, 0x041041u, 0x1000025u, 0x10000E5u, 0x1C61C6u, 0x043043u, 0x000000u, 0x1000035u, 0x2C62C6u, 0x2C72C7u, 0x043043u, 0x041041u, 0x382382u, 0x386386u, 0x186186u, 0x048048u,
    0x10C8081u, 0x10C3021u, 0x10000E8u, 0x10000E5u, 0x0C80C8u, 0x0C30C3u, 0x10002C7u, 0x1000232u, 0x2C62C6u, 0x2C72C7u, 0x043043u, 0x041041u, 0x382382u, 0x386386u, 0x186186u, 0x048048u,
    0x048048u, 0x186186u, 0x186186u, 0x048048u, 0x041041u, 0x043043u, 0x043043u, 0x041041u, 0x041041u, 0x043043u, 0x043043u, 0x041041u, 0x048048u, 0x186186u, 0x186186u, 0x048048u,
    0x088088u, 0x088088u, 0x186186u, 0x048048u, 0x083083u, 0x083083u, 0x043043u, 0x041041u, 0x041041u, 0x043043u, 0x043043u, 0x041041u, 0x048048u, 0x186186u, 0x186186u, 0x048048u,
    0x40000E5u, 0x4000025u, 0x1000025u, 0x10000E5u, 0x4000035u, 0x000000u, 0x000000u, 0x1000035u, 0x041041u, 0x043043u, 0x043043u, 0x041041u, 0x048048u, 0x186186u, 0x186186u, 0x048048u,
    0x40000E5u, 0x4000025u, 0x041041u, 0x048048u, 0x4000035u, 0x000000u, 0x043043u, 0x041041u, 0x041041u, 0x043043u, 0x043043u, 0x041041u, 0x048048u, 0x186186u, 0x186186u, 0x048048u,
    0x048048u, 0x186186u, 0x088088u, 0x088088u, 0x041041u, 0x043043u, 0x083083u, 0x083083u, 0x041041u, 0x043043u, 0x043043u, 0x041041u, 0x048048u, 0x186186u, 0x186186u, 0x048048u,
    0x088088u, 0x088088u, 0x088088u, 0x088088u, 0x083083u, 0x083083u, 0x083083u, 0x083083u, 0x041041u, 0x043043u, 0x043043u, 0x041041u, 0x048048u, 0x186186u, 0x186186u, 0x048048u,
    0x048048u, 0x041041u, 0x1000025u, 0x10000E5u, 0x041041u, 0x043043u, 0x000000u, 0x1000035u, 0x041041u, 0x043043u, 0x043043u, 0x041041u, 0x048048u, 0x186186u, 0x186186u, 0x048048u,
    0x40000E5u, 0x4000025u, 0x1000025u, 0x10000E5u, 0x4000035u, 0x000000u, 0x000000u, 0x1000035u, 0x041041u, 0x043043u, 0x043043u, 0x041041u, 0x048048u, 0x186186u, 0x186186u, 0x048048u,
    0x382382u, 0x386386u, 0x386386u, 0x382382u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x382382u, 0x386386u, 0x386386u, 0x382382u,
    0x382382u, 0x386386u, 0x386386u, 0x382382u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x382382u, 0x386386u, 0x386386u, 0x382382u,
    0x048048u, 0x041041u, 0x041041u, 0x048048u, 0x1C61C6u, 0x043043u, 0x043043u, 0x1C61C6u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x382382u, 0x386386u, 0x386386u, 0x382382u,
    0x0C80C8u, 0x0C30C3u, 0x041041u, 0x048048u, 0x0C80C8u, 0x0C30C3u, 0x043043u, 0x1C61C6u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x382382u, 0x386386u, 0x386386u, 0x382382u,
    0x382382u, 0x386386u, 0x386386u, 0x382382u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x382382u, 0x386386u, 0x386386u, 0x382382u,
    0x382382u, 0x386386u, 0x386386u, 0x382382u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x382382u, 0x386386u, 0x386386u, 0x382382u,
    0x048048u, 0x041041u, 0x0C30C3u, 0x0C80C8u, 0x1C61C6u, 0x043043u, 0x0C30C3u, 0x0C80C8u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x382382u, 0x386386u, 0x386386u, 0x382382u,
    0x0C80C8u, 0x0C30C3u, 0x0C30C3u, 0x0C80C8u, 0x0C80C8u, 0x0C30C3u, 0x0C30C3u, 0x0C80C8u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x382382u, 0x386386u, 0x386386u, 0x382382u,
    0x048048u, 0x186186u, 0x386386u, 0x382382u, 0x041041u, 0x043043u, 0x2C72C7u, 0x2C62C6u, 0x083083u, 0x083083u, 0x2C72C7u, 0x2C62C6u, 0x088088u, 0x088088u, 0x386386u, 0x382382u,
    0x088088u, 0x088088u, 0x386386u, 0x382382u, 0x083083u, 0x083083u, 0x2C72C7u, 0x2C62C6u, 0x083083u, 0x083083u, 0x2C72C7u, 0x2C62C6u, 0x088088u, 0x088088u, 0x386386u, 0x382382u,
    0x40480E5u, 0x4041322u, 0x041041u, 0x048048u, 0x40410B8u, 0x40432C7u, 0x043043u, 0x1C61C6u, 0x4083031u, 0x083083u, 0x2C72C7u, 0x2C62C6u, 0x40880C1u, 0x088088u, 0x386386u, 0x382382u,
    0x40000E5u, 0x4000322u, 0x041041u, 0x048048u, 0x40000B8u, 0x40002C7u, 0x043043u, 0x1C61C6u, 0x4083031u, 0x083083u, 0x2C72C7u, 0x2C62C6u, 0x40880C1u, 0x088088u, 0x386386u, 0x382382u,
    0x048048u, 0x186186u, 0x386386u, 0x382382u, 0x041041u, 0x043043u, 0x2C72C7u, 0x2C62C6u, 0x083083u, 0x083083u, 0x2C72C7u, 0x2C62C6u, 0x088088u, 0x088088u, 0x386386u, 0x382382u,
    0x088088u, 0x088088u, 0x386386u, 0x382382u, 0x083083u, 0x083083u, 0x2C72C7u, 0x2C62C6u, 0x083083u, 0x083083u, 0x2C72C7u, 0x2C62C6u, 0x088088u, 0x088088u, 0x386386u, 0x382382u,
    0x4048382u, 0x4041081u, 0x0C30C3u, 0x0C80C8u, 0x40410C1u, 0x4043000u, 0x0C30C3u, 0x0C80C8u, 0x083083u, 0x083083u, 0x2C72C7u, 0x2C62C6u, 0x088088u, 0x088088u, 0x386386u, 0x382382u,
    0x4000382u, 0x000000u, 0x0C30C3u, 0x0C80C8u, 0x000000u, 0x000000u, 0x0C30C3u, 0x0C80C8u, 0x083083u, 0x083083u, 0x2C72C7u, 0x2C62C6u, 0x088088u, 0x088088u, 0x386386u, 0x382382u,
    0x382382u, 0x386386u, 0x186186u, 0x048048u, 0x2C62C6u, 0x2C72C7u, 0x043043u, 0x041041u, 0x2C62C6u, 0x2C72C7u, 0x043043u, 0x041041u, 0x382382u, 0x386386u, 0x186186u, 0x048048u,
    0x382382u, 0x386386u, 0x186186u, 0x048048u, 0x2C62C6u, 0x2C72C7u, 0x043043u, 0x041041u, 0x2C62C6u, 0x2C72C7u, 0x043043u, 0x041041u, 0x382382u, 0x386386u, 0x186186u, 0x048048u,
    0x048048u, 0x041041u, 0x1041025u, 0x10480E5u, 0x1C61C6u, 0x043043u, 0x1043000u, 0x1041035u, 0x2C62C6u, 0x2C72C7u, 0x043043u, 0x041041u, 0x382382u, 0x386386u, 0x186186u, 0x048048u,
    0x10C8081u, 0x10C3021u, 0x10410E8u, 0x10480E5u, 0x0C80C8u, 0x0C30C3u, 0x10432C7u, 0x1041232u, 0x2C62C6u, 0x2C72C7u, 0x043043u, 0x041041u, 0x382382u, 0x386386u, 0x186186u, 0x048048u,
    0x382382u, 0x386386u, 0x088088u, 0x088088u, 0x2C62C6u, 0x2C72C7u, 0x083083u, 0x083083u, 0x2C62C6u, 0x2C72C7u, 0x043043u, 0x041041u, 0x382382u, 0x386386u, 0x186186u, 0x048048u,
    0x382382u, 0x386386u, 0x088088u, 0x088088u, 0x2C62C6u, 0x2C72C7u, 0x083083u, 0x083083u, 0x2C62C6u, 0x2C72C7u, 0x043043u, 0x041041u, 0x382382u, 0x386386u, 0x186186u, 0x048048u,
    0x048048u, 0x041041u, 0x1000025u, 0x10000E5u, 0x1C61C6u, 0x043043u, 0x000000u, 0x1000035u, 0x2C62C6u, 0x2C72C7u, 0x043043u, 0x041041u, 0x382382u, 0x386386u, 0x186186u, 0x048048u,
    0x10C8081u, 0x10C3021u, 0x10000E8u, 0x10000E5u, 0x0C80C8u, 0x0C30C3u, 0x10002C7u, 0x1000232u, 0x2C62C6u, 0x2C72C7u, 0x043043u, 0x041041u, 0x382382u, 0x386386u, 0x186186u, 0x048048u,
    0x048048u, 0x186186u, 0x186186u, 0x048048u, 0x041041u, 0x043043u, 0x043043u, 0x041041u, 0x083083u, 0x083083u, 0x043043u, 0x041041u, 0x088088u, 0x088088u, 0x186186u, 0x048048u,
    0x088088u, 0x088088u, 0x186186u, 0x048048u, 0x083083u, 0x083083u, 0x043043u, 0x041041u, 0x083083u, 0x083083u, 0x043043u, 0x041041u, 0x088088u, 0x088088u, 0x186186u, 0x048048u,
    0x4048382u, 0x4041081u, 0x1041081u, 0x1048382u, 0x40410C1u, 0x4043000u, 0x1043000u, 0x10410C1u, 0x083083u, 0x083083u, 0x043043u, 0x041041u, 0x088088u, 0x088088u, 0x186186u, 0x048048u,
    0x40000E5u, 0x4000025u, 0x1041081u, 0x1048382u, 0x4000035u, 0x000000u, 0x1043000u, 0x10410C1u, 0x083083u, 0x083083u, 0x043043u, 0x041041u, 0x088088u, 0x088088u, 0x186186u, 0x048048u,
    0x048048u, 0x186186u, 0x088088u, 0x088088u, 0x041041u, 0x043043u, 0x083083u, 0x083083u, 0x083083u, 0x083083u, 0x043043u, 0x041041u, 0x088088u, 0x088088u, 0x186186u, 0x048048u,
    0x088088u, 0x088088u, 0x088088u, 0x088088u, 0x083083u, 0x083083u, 0x083083u, 0x083083u, 0x083083u, 0x083083u, 0x043043u, 0x041041u, 0x088088u, 0x088088u, 0x186186u, 0x048048u,
    0x048048u, 0x041041u, 0x1000025u, 0x10000E5u, 0x041041u, 0x043043u, 0x000000u, 0x1000035u, 0x083083u, 0x083083u, 0x043043u, 0x041041u, 0x088088u, 0x088088u, 0x186186u, 0x048048u,
    0x4000382u, 0x000000u, 0x1000025u, 0x10000E5u, 0x000000u, 0x000000u, 0x000000u, 0x1000035u, 0x083083u, 0x083083u, 0x043043u, 0x041041u, 0x088088u, 0x088088u, 0x186186u, 0x048048u,
    0x382382u, 0x386386u, 0x386386u, 0x382382u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x1C61C6u, 0x043043u, 0x043043u, 0x1C61C6u, 0x048048u, 0x041041u, 0x041041u, 0x048048u,
    0x382382u, 0x386386u, 0x386386u, 0x382382u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x1C61C6u, 0x043043u, 0x043043u, 0x1C61C6u, 0x048048u, 0x041041u, 0x041041u, 0x048048u,
    0x048048u, 0x041041u, 0x041041u, 0x048048u, 0x1C61C6u, 0x043043u, 0x043043u, 0x1C61C6u, 0x1C61C6u, 0x043043u, 0x043043u, 0x1C61C6u, 0x048048u, 0x041041u, 0x041041u, 0x048048u,
    0x0C80C8u, 0x0C30C3u, 0x041041u, 0x048048u, 0x0C80C8u, 0x0C30C3u, 0x043043u, 0x1C61C6u, 0x1C61C6u, 0x043043u, 0x043043u, 0x1C61C6u, 0x048048u, 0x041041u, 0x041041u, 0x048048u,
    0x382382u, 0x386386u, 0x386386u, 0x382382u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x1C61C6u, 0x043043u, 0x043043u, 0x1C61C6u, 0x048048u, 0x041041u, 0x041041u, 0x048048u,
    0x382382u, 0x386386u, 0x386386u, 0x382382u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x1C61C6u, 0x043043u, 0x043043u, 0x1C61C6u, 0x048048u, 0x041041u, 0x041041u, 0x048048u,
    0x048048u, 0x041041u, 0x0C30C3u, 0x0C80C8u, 0x1C61C6u, 0x043043u, 0x0C30C3u, 0x0C80C8u, 0x1C61C6u, 0x043043u, 0x043043u, 0x1C61C6u, 0x048048u, 0x041041u, 0x041041u, 0x048048u,
    0x0C80C8u, 0x0C30C3u, 0x0C30C3u, 0x0C80C8u, 0x0C80C8u, 0x0C30C3u, 0x0C30C3u, 0x0C80C8u, 0x1C61C6u, 0x043043u, 0x043043u, 0x1C61C6u, 0x048048u, 0x041041u, 0x041041u, 0x048048u,
    0x048048u, 0x186186u, 0x386386u, 0x382382u, 0x041041u, 0x043043u, 0x2C72C7u, 0x2C62C6u, 0x3041035u, 0x3043000u, 0x043043u, 0x1C61C6u, 0x30480E5u, 0x3041025u, 0x041041u, 0x048048u,
    0x30880C1u, 0x088088u, 0x386386u, 0x382382u, 0x3083031u, 0x083083u, 0x2C72C7u, 0x2C62C6u, 0x30410B8u, 0x30432C7u, 0x043043u, 0x1C61C6u, 0x30480E5u, 0x3041322u, 0x041041u, 0x048048u,
    0x40000E5u, 0x4000025u, 0x041041u, 0x048048u, 0x4000035u, 0x000000u, 0x043043u, 0x1C61C6u, 0x3000035u, 0x000000u, 0x043043u, 0x1C61C6u, 0x30000E5u, 0x3000025u, 0x041041u, 0x048048u,
    0x40000E5u, 0x4000025u, 0x041041u, 0x048048u, 0x4000035u, 0x000000u, 0x043043u, 0x1C61C6u, 0x041041u, 0x043043u, 0x043043u, 0x1C61C6u, 0x048048u, 0x041041u, 0x041041u, 0x048048u,
    0x048048u, 0x186186u, 0x386386u, 0x382382u, 0x041041u, 0x043043u, 0x2C72C7u, 0x2C62C6u, 0x3041035u, 0x3043000u, 0x043043u, 0x1C61C6u, 0x30480E5u, 0x3041025u, 0x041041u, 0x048048u,
    0x30880C1u, 0x088088u, 0x386386u, 0x382382u, 0x3083031u, 0x083083u, 0x2C72C7u, 0x2C62C6u, 0x30410B8u, 0x30432C7u, 0x043043u, 0x1C61C6u, 0x30480E5u, 0x3041322u, 0x041041u, 0x048048u,
    0x4048382u, 0x4041081u, 0x0C30C3u, 0x0C80C8u, 0x40410C1u, 0x4043000u, 0x0C30C3u, 0x0C80C8u, 0x30410C1u, 0x3043000u, 0x043043u, 0x1C61C6u, 0x3048382u, 0x3041081u, 0x041041u, 0x048048u,
    0x40000E5u, 0x4000025u, 0x0C30C3u, 0x0C80C8u, 0x4000035u, 0x000000u, 0x0C30C3u, 0x0C80C8u, 0x30410C1u, 0x3043000u, 0x043043u, 0x1C61C6u, 0x3048382u, 0x3041081u, 0x041041u, 0x048048u,
    0x382382u, 0x386386u, 0x186186u, 0x048048u, 0x2C62C6u, 0x2C72C7u, 0x043043u, 0x041041u, 0x1C61C6u, 0x043043u, 0x2043000u, 0x2041035u, 0x048048u, 0x041041u, 0x2041025u, 0x20480E5u,
    0x382382u, 0x386386u, 0x186186u, 0x048048u, 0x2C62C6u, 0x2C72C7u, 0x043043u, 0x041041u, 0x1C61C6u, 0x043043u, 0x2043000u, 0x2041035u, 0x048048u, 0x041041u, 0x2041025u, 0x20480E5u,
    0x048048u, 0x041041u, 0x1000025u, 0x10000E5u, 0x1C61C6u, 0x043043u, 0x000000u, 0x1000035u, 0x1C61C6u, 0x043043u, 0x000000u, 0x2000035u, 0x048048u, 0x041041u, 0x2000025u, 0x20000E5u,
    0x0C80C8u, 0x0C30C3u, 0x1041081u, 0x1048382u, 0x0C80C8u, 0x0C30C3u, 0x1043000u, 0x10410C1u, 0x1C61C6u, 0x043043u, 0x2043000u, 0x20410C1u, 0x048048u, 0x041041u, 0x2041081u, 0x2048382u,
    0x382382u, 0x386386u, 0x088088u, 0x20880C1u, 0x2C62C6u, 0x2C72C7u, 0x083083u, 0x2083031u, 0x1C61C6u, 0x043043u, 0x20432C7u, 0x20410B8u, 0x048048u, 0x041041u, 0x2041322u, 0x20480E5u,
    0x382382u, 0x386386u, 0x088088u, 0x20880C1u, 0x2C62C6u, 0x2C72C7u, 0x083083u, 0x2083031u, 0x1C61C6u, 0x043043u, 0x20432C7u, 0x20410B8u, 0x048048u, 0x041041u, 0x2041322u, 0x20480E5u,
    0x048048u, 0x041041u, 0x1000025u, 0x10000E5u, 0x1C61C6u, 0x043043u, 0x000000u, 0x1000035u, 0x1C61C6u, 0x043043u, 0x043043u, 0x041041u, 0x048048u, 0x041041u, 0x041041u, 0x048048u,
    0x0C80C8u, 0x0C30C3u, 0x1000025u, 0x10000E5u, 0x0C80C8u, 0x0C30C3u, 0x000000u, 0x1000035u, 0x1C61C6u, 0x043043u, 0x2043000u, 0x20410C1u, 0x048048u, 0x041041u, 0x2041081u, 0x2048382u,
    0x048048u, 0x186186u, 0x186186u, 0x048048u, 0x041041u, 0x043043u, 0x043043u, 0x041041u, 0x3000035u, 0x000000u, 0x000000u, 0x2000035u, 0x30000E5u, 0x3000025u, 0x2000025u, 0x20000E5u,
    0x088088u, 0x088088u, 0x186186u, 0x048048u, 0x083083u, 0x083083u, 0x043043u, 0x041041u, 0x30410C1u, 0x3043000u, 0x2043000u, 0x20410C1u, 0x3048382u, 0x3041081u, 0x2041081u, 0x2048382u,
    0x4048382u, 0x4041081u, 0x1041081u, 0x1048382u, 0x40410C1u, 0x4043000u, 0x1043000u, 0x10410C1u, 0x30410C1u, 0x3043000u, 0x2043000u, 0x20410C1u, 0x3048382u, 0x3041081u, 0x2041081u, 0x2048382u,
    0x40000E5u, 0x4000025u, 0x1041081u, 0x1048382u, 0x4000035u, 0x000000u, 0x1043000u, 0x10410C1u, 0x30410C1u, 0x3043000u, 0x2043000u, 0x20410C1u, 0x3048382u, 0x3041081u, 0x2041081u, 0x2048382u,
    0x048048u, 0x186186u, 0x088088u, 0x088088u, 0x041041u, 0x043043u, 0x083083u, 0x083083u, 0x30410C1u, 0x3043000u, 0x2043000u, 0x20410C1u, 0x3048382u, 0x3041081u, 0x2041081u, 0x2048382u,
    0x088088u, 0x088088u, 0x088088u, 0x088088u, 0x083083u, 0x083083u, 0x083083u, 0x083083u, 0x30410C1u, 0x3043000u, 0x2043000u, 0x20410C1u, 0x3048382u, 0x3041081u, 0x2041081u, 0x2048382u,
    0x4048382u, 0x4041081u, 0x1000025u, 0x10000E5u, 0x40410C1u, 0x4043000u, 0x000000u, 0x1000035u, 0x30410C1u, 0x3043000u, 0x2043000u, 0x20410C1u, 0x3048382u, 0x3041081u, 0x2041081u, 0x2048382u,
    0x40000E5u, 0x4000025u, 0x1000025u, 0x10000E5u, 0x4000035u, 0x000000u, 0x000000u, 0x1000035u, 0x041041u, 0x043043u, 0x043043u, 0x041041u, 0x048048u, 0x041041u, 0x041041u, 0x048048u,
    0x382382u, 0x386386u, 0x386386u, 0x382382u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x0C80C8u, 0x0C30C3u, 0x043043u, 0x1C61C6u, 0x0C80C8u, 0x0C30C3u, 0x041041u, 0x048048u,
    0x382382u, 0x386386u, 0x386386u, 0x382382u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x0C80C8u, 0x0C30C3u, 0x043043u, 0x1C61C6u, 0x0C80C8u, 0x0C30C3u, 0x041041u, 0x048048u,
    0x048048u, 0x041041u, 0x041041u, 0x048048u, 0x1C61C6u, 0x043043u, 0x043043u, 0x1C61C6u, 0x0C80C8u, 0x0C30C3u, 0x043043u, 0x1C61C6u, 0x0C80C8u, 0x0C30C3u, 0x041041u, 0x048048u,
    0x0C80C8u, 0x0C30C3u, 0x041041u, 0x048048u, 0x0C80C8u, 0x0C30C3u, 0x043043u, 0x1C61C6u, 0x0C80C8u, 0x0C30C3u, 0x043043u, 0x1C61C6u, 0x0C80C8u, 0x0C30C3u, 0x041041u, 0x048048u,
    0x382382u, 0x386386u, 0x386386u, 0x382382u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x0C80C8u, 0x0C30C3u, 0x043043u, 0x1C61C6u, 0x0C80C8u, 0x0C30C3u, 0x041041u, 0x048048u,
    0x382382u, 0x386386u, 0x386386u, 0x382382u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x0C80C8u, 0x0C30C3u, 0x043043u, 0x1C61C6u, 0x0C80C8u, 0x0C30C3u, 0x041041u, 0x048048u,
    0x048048u, 0x041041u, 0x0C30C3u, 0x0C80C8u, 0x1C61C6u, 0x043043u, 0x0C30C3u, 0x0C80C8u, 0x0C80C8u, 0x0C30C3u, 0x043043u, 0x1C61C6u, 0x0C80C8u, 0x0C30C3u, 0x041041u, 0x048048u,
    0x0C80C8u, 0x0C30C3u, 0x0C30C3u, 0x0C80C8u, 0x0C80C8u, 0x0C30C3u, 0x0C30C3u, 0x0C80C8u, 0x0C80C8u, 0x0C30C3u, 0x043043u, 0x1C61C6u, 0x0C80C8u, 0x0C30C3u, 0x041041u, 0x048048u,
    0x048048u, 0x186186u, 0x386386u, 0x382382u, 0x041041u, 0x043043u, 0x2C72C7u, 0x2C62C6u, 0x3000035u, 0x000000u, 0x043043u, 0x1C61C6u, 0x30000E5u, 0x3000025u, 0x041041u, 0x048048u,
    0x30880C1u, 0x088088u, 0x386386u, 0x382382u, 0x3083031u, 0x083083u, 0x2C72C7u, 0x2C62C6u, 0x30000B8u, 0x30002C7u, 0x043043u, 0x1C61C6u, 0x30000E5u, 0x3000322u, 0x041041u, 0x048048u,
    0x048048u, 0x041041u, 0x041041u, 0x048048u, 0x041041u, 0x043043u, 0x043043u, 0x1C61C6u, 0x3000035u, 0x000000u, 0x043043u, 0x1C61C6u, 0x30000E5u, 0x3000025u, 0x041041u, 0x048048u,
    0x40000E5u, 0x4000025u, 0x041041u, 0x048048u, 0x4000035u, 0x000000u, 0x043043u, 0x1C61C6u, 0x3000035u, 0x000000u, 0x043043u, 0x1C61C6u, 0x30000E5u, 0x3000025u, 0x041041u, 0x048048u,
    0x048048u, 0x186186u, 0x386386u, 0x382382u, 0x041041u, 0x043043u, 0x2C72C7u, 0x2C62C6u, 0x3000035u, 0x000000u, 0x043043u, 0x1C61C6u, 0x30000E5u, 0x3000025u, 0x041041u, 0x048048u,
    0x30880C1u, 0x088088u, 0x386386u, 0x382382u, 0x3083031u, 0x083083u, 0x2C72C7u, 0x2C62C6u, 0x30000B8u, 0x30002C7u, 0x043043u, 0x1C61C6u, 0x30000E5u, 0x3000322u, 0x041041u, 0x048048u,
    0x048048u, 0x041041u, 0x0C30C3u, 0x0C80C8u, 0x041041u, 0x043043u, 0x0C30C3u, 0x0C80C8u, 0x3000035u, 0x000000u, 0x043043u, 0x1C61C6u, 0x30000E5u, 0x3000025u, 0x041041u, 0x048048u,
    0x4000382u, 0x000000u, 0x0C30C3u, 0x0C80C8u, 0x000000u, 0x000000u, 0x0C30C3u, 0x0C80C8u, 0x3000035u, 0x000000u, 0x043043u, 0x1C61C6u, 0x30000E5u, 0x3000025u, 0x041041u, 0x048048u,
    0x382382u, 0x386386u, 0x186186u, 0x048048u, 0x2C62C6u, 0x2C72C7u, 0x043043u, 0x041041u, 0x0C80C8u, 0x0C30C3u, 0x20432C7u, 0x2041232u, 0x20C8081u, 0x20C3021u, 0x20410E8u, 0x20480E5u,
    0x382382u, 0x386386u, 0x186186u, 0x048048u, 0x2C62C6u, 0x2C72C7u, 0x043043u, 0x041041u, 0x0C80C8u, 0x0C30C3u, 0x20432C7u, 0x2041232u, 0x20C8081u, 0x20C3021u, 0x20410E8u, 0x20480E5u,
    0x048048u, 0x041041u, 0x1041081u, 0x1048382u, 0x1C61C6u, 0x043043u, 0x1043000u, 0x10410C1u, 0x0C80C8u, 0x0C30C3u, 0x2043000u, 0x20410C1u, 0x0C80C8u, 0x0C30C3u, 0x2041081u, 0x2048382u,
    0x0C80C8u, 0x0C30C3u, 0x1041081u, 0x1048382u, 0x0C80C8u, 0x0C30C3u, 0x1043000u, 0x10410C1u, 0x0C80C8u, 0x0C30C3u, 0x2043000u, 0x20410C1u, 0x0C80C8u, 0x0C30C3u, 0x2041081u, 0x2048382u,
    0x382382u, 0x386386u, 0x088088u, 0x088088u, 0x2C62C6u, 0x2C72C7u, 0x083083u, 0x083083u, 0x0C80C8u, 0x0C30C3u, 0x2043000u, 0x20410C1u, 0x0C80C8u, 0x0C30C3u, 0x2041081u, 0x2048382u,
    0x382382u, 0x386386u, 0x088088u, 0x088088u, 0x2C62C6u, 0x2C72C7u, 0x083083u, 0x083083u, 0x0C80C8u, 0x0C30C3u, 0x2043000u, 0x20410C1u, 0x0C80C8u, 0x0C30C3u, 0x2041081u, 0x2048382u,
    0x048048u, 0x041041u, 0x1000025u, 0x10000E5u, 0x1C61C6u, 0x043043u, 0x000000u, 0x1000035u, 0x0C80C8u, 0x0C30C3u, 0x043043u, 0x041041u, 0x0C80C8u, 0x0C30C3u, 0x041041u, 0x048048u,
    0x10C8081u, 0x10C3021u, 0x10000E8u, 0x10000E5u, 0x0C80C8u, 0x0C30C3u, 0x10002C7u, 0x1000232u, 0x0C80C8u, 0x0C30C3u, 0x043043u, 0x041041u, 0x0C80C8u, 0x0C30C3u, 0x041041u, 0x048048u,
    0x048048u, 0x186186u, 0x186186u, 0x048048u, 0x041041u, 0x043043u, 0x043043u, 0x041041u, 0x3000035u, 0x000000u, 0x043043u, 0x041041u, 0x30000E5u, 0x3000025u, 0x041041u, 0x048048u,
    0x088088u, 0x088088u, 0x186186u, 0x048048u, 0x083083u, 0x083083u, 0x043043u, 0x041041u, 0x3000035u, 0x000000u, 0x2043000u, 0x20410C1u, 0x30000E5u, 0x3000025u, 0x2041081u, 0x2048382u,
    0x4048382u, 0x4041081u, 0x1041081u, 0x1048382u, 0x40410C1u, 0x4043000u, 0x1043000u, 0x10410C1u, 0x3000035u, 0x000000u, 0x2043000u, 0x20410C1u, 0x30000E5u, 0x3000025u, 0x2041081u, 0x2048382u,
    0x40000E5u, 0x4000025u, 0x041041u, 0x048048u, 0x4000035u, 0x000000u, 0x043043u, 0x041041u, 0x3000035u, 0x000000u, 0x043043u, 0x041041u, 0x30000E5u, 0x3000025u, 0x041041u, 0x048048u,
    0x048048u, 0x186186u, 0x088088u, 0x088088u, 0x041041u, 0x043043u, 0x083083u, 0x083083u, 0x3000035u, 0x000000u, 0x043043u, 0x041041u, 0x30000E5u, 0x3000025u, 0x041041u, 0x048048u,
    0x30880C1u, 0x088088u, 0x088088u, 0x088088u, 0x3083031u, 0x083083u, 0x083083u, 0x083083u, 0x30000B8u, 0x30002C7u, 0x043043u, 0x041041u, 0x30000E5u, 0x3000322u, 0x041041u, 0x048048u,
    0x048048u, 0x041041u, 0x1000025u, 0x10000E5u, 0x041041u, 0x043043u, 0x000000u, 0x1000035u, 0x3000035u, 0x000000u, 0x043043u, 0x041041u, 0x30000E5u, 0x3000025u, 0x041041u, 0x048048u,
    0x4000382u, 0x000000u, 0x1000025u, 0x10000E5u, 0x000000u, 0x000000u, 0x000000u, 0x1000035u, 0x3000035u, 0x000000u, 0x043043u, 0x041041u, 0x30000E5u, 0x3000025u, 0x041041u, 0x048048u,
    0x382382u, 0x386386u, 0x386386u, 0x382382u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x382382u, 0x386386u, 0x386386u, 0x382382u,
    0x382382u, 0x386386u, 0x386386u, 0x382382u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x382382u, 0x386386u, 0x386386u, 0x382382u,
    0x048048u, 0x041041u, 0x041041u, 0x048048u, 0x1C61C6u, 0x043043u, 0x043043u, 0x1C61C6u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x382382u, 0x386386u, 0x386386u, 0x382382u,
    0x0C80C8u, 0x0C30C3u, 0x041041u, 0x048048u, 0x0C80C8u, 0x0C30C3u, 0x043043u, 0x1C61C6u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x382382u, 0x386386u, 0x386386u, 0x382382u,
    0x382382u, 0x386386u, 0x386386u, 0x382382u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x382382u, 0x386386u, 0x386386u, 0x382382u,
    0x382382u, 0x386386u, 0x386386u, 0x382382u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x382382u, 0x386386u, 0x386386u, 0x382382u,
    0x048048u, 0x041041u, 0x0C30C3u, 0x0C80C8u, 0x1C61C6u, 0x043043u, 0x0C30C3u, 0x0C80C8u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x382382u, 0x386386u, 0x386386u, 0x382382u,
    0x0C80C8u, 0x0C30C3u, 0x0C30C3u, 0x0C80C8u, 0x0C80C8u, 0x0C30C3u, 0x0C30C3u, 0x0C80C8u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x382382u, 0x386386u, 0x386386u, 0x382382u,
    0x048048u, 0x186186u, 0x386386u, 0x382382u, 0x041041u, 0x043043u, 0x2C72C7u, 0x2C62C6u, 0x041041u, 0x043043u, 0x2C72C7u, 0x2C62C6u, 0x048048u, 0x186186u, 0x386386u, 0x382382u,
    0x088088u, 0x088088u, 0x386386u, 0x382382u, 0x083083u, 0x083083u, 0x2C72C7u, 0x2C62C6u, 0x041041u, 0x043043u, 0x2C72C7u, 0x2C62C6u, 0x048048u, 0x186186u, 0x386386u, 0x382382u,
    0x40480E5u, 0x4041025u, 0x041041u, 0x048048u, 0x4041035u, 0x4043000u, 0x043043u, 0x1C61C6u, 0x041041u, 0x043043u, 0x2C72C7u, 0x2C62C6u, 0x048048u, 0x186186u, 0x386386u, 0x382382u,
    0x40000E5u, 0x4000025u, 0x041041u, 0x048048u, 0x4000035u, 0x000000u, 0x043043u, 0x1C61C6u, 0x041041u, 0x043043u, 0x2C72C7u, 0x2C62C6u, 0x048048u, 0x186186u, 0x386386u, 0x382382u,
    0x048048u, 0x186186u, 0x386386u, 0x382382u, 0x041041u, 0x043043u, 0x2C72C7u, 0x2C62C6u, 0x041041u, 0x043043u, 0x2C72C7u, 0x2C62C6u, 0x048048u, 0x186186u, 0x386386u, 0x382382u,
    0x088088u, 0x088088u, 0x386386u, 0x382382u, 0x083083u, 0x083083u, 0x2C72C7u, 0x2C62C6u, 0x041041u, 0x043043u, 0x2C72C7u, 0x2C62C6u, 0x048048u, 0x186186u, 0x386386u, 0x382382u,
    0x40480E5u, 0x40410E8u, 0x40C3021u, 0x40C8081u, 0x4041232u, 0x40432C7u, 0x0C30C3u, 0x0C80C8u, 0x041041u, 0x043043u, 0x2C72C7u, 0x2C62C6u, 0x048048u, 0x186186u, 0x386386u, 0x382382u,
    0x40000E5u, 0x40000E8u, 0x40C3021u, 0x40C8081u, 0x4000232u, 0x40002C7u, 0x0C30C3u, 0x0C80C8u, 0x041041u, 0x043043u, 0x2C72C7u, 0x2C62C6u, 0x048048u, 0x186186u, 0x386386u, 0x382382u,
    0x382382u, 0x386386u, 0x186186u, 0x048048u, 0x2C62C6u, 0x2C72C7u, 0x043043u, 0x041041u, 0x2C62C6u, 0x2C72C7u, 0x083083u, 0x083083u, 0x382382u, 0x386386u, 0x088088u, 0x088088u,
    0x382382u, 0x386386u, 0x186186u, 0x048048u, 0x2C62C6u, 0x2C72C7u, 0x043043u, 0x041041u, 0x2C62C6u, 0x2C72C7u, 0x083083u, 0x083083u, 0x382382u, 0x386386u, 0x088088u, 0x088088u,
    0x048048u, 0x041041u, 0x1041322u, 0x10480E5u, 0x1C61C6u, 0x043043u, 0x10432C7u, 0x10410B8u, 0x2C62C6u, 0x2C72C7u, 0x083083u, 0x1083031u, 0x382382u, 0x386386u, 0x088088u, 0x10880C1u,
    0x0C80C8u, 0x0C30C3u, 0x1041081u, 0x1048382u, 0x0C80C8u, 0x0C30C3u, 0x1043000u, 0x10410C1u, 0x2C62C6u, 0x2C72C7u, 0x083083u, 0x083083u, 0x382382u, 0x386386u, 0x088088u, 0x088088u,
    0x382382u, 0x386386u, 0x088088u, 0x088088u, 0x2C62C6u, 0x2C72C7u, 0x083083u, 0x083083u, 0x2C62C6u, 0x2C72C7u, 0x083083u, 0x083083u, 0x382382u, 0x386386u, 0x088088u, 0x088088u,
    0x382382u, 0x386386u, 0x088088u, 0x088088u, 0x2C62C6u, 0x2C72C7u, 0x083083u, 0x083083u, 0x2C62C6u, 0x2C72C7u, 0x083083u, 0x083083u, 0x382382u, 0x386386u, 0x088088u, 0x088088u,
    0x048048u, 0x041041u, 0x1000322u, 0x10000E5u, 0x1C61C6u, 0x043043u, 0x10002C7u, 0x10000B8u, 0x2C62C6u, 0x2C72C7u, 0x083083u, 0x1083031u, 0x382382u, 0x386386u, 0x088088u, 0x10880C1u,
    0x0C80C8u, 0x0C30C3u, 0x000000u, 0x1000382u, 0x0C80C8u, 0x0C30C3u, 0x000000u, 0x000000u, 0x2C62C6u, 0x2C72C7u, 0x083083u, 0x083083u, 0x382382u, 0x386386u, 0x088088u, 0x088088u,
    0x048048u, 0x186186u, 0x186186u, 0x048048u, 0x041041u, 0x043043u, 0x043043u, 0x041041u, 0x041041u, 0x043043u, 0x083083u, 0x083083u, 0x048048u, 0x186186u, 0x088088u, 0x088088u,
    0x088088u, 0x088088u, 0x186186u, 0x048048u, 0x083083u, 0x083083u, 0x043043u, 0x041041u, 0x041041u, 0x043043u, 0x083083u, 0x083083u, 0x048048u, 0x186186u, 0x088088u, 0x088088u,
    0x4048382u, 0x4041081u, 0x1041081u, 0x1048382u, 0x40410C1u, 0x4043000u, 0x1043000u, 0x10410C1u, 0x041041u, 0x043043u, 0x083083u, 0x083083u, 0x048048u, 0x186186u, 0x088088u, 0x088088u,
    0x40000E5u, 0x4000025u, 0x041041u, 0x048048u, 0x4000035u, 0x000000u, 0x043043u, 0x041041u, 0x041041u, 0x043043u, 0x083083u, 0x083083u, 0x048048u, 0x186186u, 0x088088u, 0x088088u,
    0x048048u, 0x186186u, 0x088088u, 0x088088u, 0x041041u, 0x043043u, 0x083083u, 0x083083u, 0x041041u, 0x043043u, 0x083083u, 0x083083u, 0x048048u, 0x186186u, 0x088088u, 0x088088u,
    0x088088u, 0x088088u, 0x088088u, 0x088088u, 0x083083u, 0x083083u, 0x083083u, 0x083083u, 0x041041u, 0x043043u, 0x083083u, 0x083083u, 0x048048u, 0x186186u, 0x088088u, 0x088088u,
    0x4048382u, 0x4041081u, 0x1000025u, 0x10000E5u, 0x40410C1u, 0x4043000u, 0x000000u, 0x1000035u, 0x041041u, 0x043043u, 0x083083u, 0x083083u, 0x048048u, 0x186186u, 0x088088u, 0x088088u,
    0x40000E5u, 0x4000025u, 0x000000u, 0x1000382u, 0x4000035u, 0x000000u, 0x000000u, 0x000000u, 0x041041u, 0x043043u, 0x083083u, 0x083083u, 0x048048u, 0x186186u, 0x088088u, 0x088088u,
    0x382382u, 0x386386u, 0x386386u, 0x382382u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x382382u, 0x386386u, 0x386386u, 0x382382u,
    0x382382u, 0x386386u, 0x386386u, 0x382382u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x382382u, 0x386386u, 0x386386u, 0x382382u,
    0x048048u, 0x041041u, 0x041041u, 0x048048u, 0x1C61C6u, 0x043043u, 0x043043u, 0x1C61C6u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x382382u, 0x386386u, 0x386386u, 0x382382u,
    0x0C80C8u, 0x0C30C3u, 0x041041u, 0x048048u, 0x0C80C8u, 0x0C30C3u, 0x043043u, 0x1C61C6u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x382382u, 0x386386u, 0x386386u, 0x382382u,
    0x382382u, 0x386386u, 0x386386u, 0x382382u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x382382u, 0x386386u, 0x386386u, 0x382382u,
    0x382382u, 0x386386u, 0x386386u, 0x382382u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x382382u, 0x386386u, 0x386386u, 0x382382u,
    0x048048u, 0x041041u, 0x0C30C3u, 0x0C80C8u, 0x1C61C6u, 0x043043u, 0x0C30C3u, 0x0C80C8u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x382382u, 0x386386u, 0x386386u, 0x382382u,
    0x0C80C8u, 0x0C30C3u, 0x0C30C3u, 0x0C80C8u, 0x0C80C8u, 0x0C30C3u, 0x0C30C3u, 0x0C80C8u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x382382u, 0x386386u, 0x386386u, 0x382382u,
    0x048048u, 0x186186u, 0x386386u, 0x382382u, 0x041041u, 0x043043u, 0x2C72C7u, 0x2C62C6u, 0x083083u, 0x083083u, 0x2C72C7u, 0x2C62C6u, 0x088088u, 0x088088u, 0x386386u, 0x382382u,
    0x088088u, 0x088088u, 0x386386u, 0x382382u, 0x083083u, 0x083083u, 0x2C72C7u, 0x2C62C6u, 0x083083u, 0x083083u, 0x2C72C7u, 0x2C62C6u, 0x088088u, 0x088088u, 0x386386u, 0x382382u,
    0x40480E5u, 0x4041322u, 0x041041u, 0x048048u, 0x40410B8u, 0x40432C7u, 0x043043u, 0x1C61C6u, 0x4083031u, 0x083083u, 0x2C72C7u, 0x2C62C6u, 0x40880C1u, 0x088088u, 0x386386u, 0x382382u,
    0x40000E5u, 0x4000322u, 0x041041u, 0x048048u, 0x40000B8u, 0x40002C7u, 0x043043u, 0x1C61C6u, 0x4083031u, 0x083083u, 0x2C72C7u, 0x2C62C6u, 0x40880C1u, 0x088088u, 0x386386u, 0x382382u,
    0x048048u, 0x186186u, 0x386386u, 0x382382u, 0x041041u, 0x043043u, 0x2C72C7u, 0x2C62C6u, 0x083083u, 0x083083u, 0x2C72C7u, 0x2C62C6u, 0x088088u, 0x088088u, 0x386386u, 0x382382u,
    0x088088u, 0x088088u, 0x386386u, 0x382382u, 0x083083u, 0x083083u, 0x2C72C7u, 0x2C62C6u, 0x083083u, 0x083083u, 0x2C72C7u, 0x2C62C6u, 0x088088u, 0x088088u, 0x386386u, 0x382382u,
    0x4048382u, 0x4041081u, 0x0C30C3u, 0x0C80C8u, 0x40410C1u, 0x4043000u, 0x0C30C3u, 0x0C80C8u, 0x083083u, 0x083083u, 0x2C72C7u, 0x2C62C6u, 0x088088u, 0x088088u, 0x386386u, 0x382382u,
    0x4000382u, 0x000000u, 0x0C30C3u, 0x0C80C8u, 0x000000u, 0x000000u, 0x0C30C3u, 0x0C80C8u, 0x083083u, 0x083083u, 0x2C72C7u, 0x2C62C6u, 0x088088u, 0x088088u, 0x386386u, 0x382382u,
    0x382382u, 0x386386u, 0x186186u, 0x048048u, 0x2C62C6u, 0x2C72C7u, 0x043043u, 0x041041u, 0x2C62C6u, 0x2C72C7u, 0x083083u, 0x083083u, 0x382382u, 0x386386u, 0x088088u, 0x088088u,
    0x382382u, 0x386386u, 0x186186u, 0x048048u, 0x2C62C6u, 0x2C72C7u, 0x043043u, 0x041041u, 0x2C62C6u, 0x2C72C7u, 0x083083u, 0x083083u, 0x382382u, 0x386386u, 0x088088u, 0x088088u,
    0x048048u, 0x041041u, 0x1041322u, 0x10480E5u, 0x1C61C6u, 0x043043u, 0x10432C7u, 0x10410B8u, 0x2C62C6u, 0x2C72C7u, 0x083083u, 0x1083031u, 0x382382u, 0x386386u, 0x088088u, 0x10880C1u,
    0x0C80C8u, 0x0C30C3u, 0x1041081u, 0x1048382u, 0x0C80C8u, 0x0C30C3u, 0x1043000u, 0x10410C1u, 0x2C62C6u, 0x2C72C7u, 0x083083u, 0x083083u, 0x382382u, 0x386386u, 0x088088u, 0x088088u,
    0x382382u, 0x386386u, 0x088088u, 0x088088u, 0x2C62C6u, 0x2C72C7u, 0x083083u, 0x083083u, 0x2C62C6u, 0x2C72C7u, 0x083083u, 0x083083u, 0x382382u, 0x386386u, 0x088088u, 0x088088u,
    0x382382u, 0x386386u, 0x088088u, 0x088088u, 0x2C62C6u, 0x2C72C7u, 0x083083u, 0x083083u, 0x2C62C6u, 0x2C72C7u, 0x083083u, 0x083083u, 0x382382u, 0x386386u, 0x088088u, 0x088088u,
    0x048048u, 0x041041u, 0x1000322u, 0x10000E5u, 0x1C61C6u, 0x043043u, 0x10002C7u, 0x10000B8u, 0x2C62C6u, 0x2C72C7u, 0x083083u, 0x1083031u, 0x382382u, 0x386386u, 0x088088u, 0x10880C1u,
    0x0C80C8u, 0x0C30C3u, 0x000000u, 0x1000382u, 0x0C80C8u, 0x0C30C3u, 0x000000u, 0x000000u, 0x2C62C6u, 0x2C72C7u, 0x083083u, 0x083083u, 0x382382u, 0x386386u, 0x088088u, 0x088088u,
    0x048048u, 0x186186u, 0x186186u, 0x048048u, 0x041041u, 0x043043u, 0x043043u, 0x041041u, 0x083083u, 0x083083u, 0x083083u, 0x083083u, 0x088088u, 0x088088u, 0x088088u, 0x088088u,
    0x088088u, 0x088088u, 0x186186u, 0x048048u, 0x083083u, 0x083083u, 0x043043u, 0x041041u, 0x083083u, 0x083083u, 0x083083u, 0x083083u, 0x088088u, 0x088088u, 0x088088u, 0x088088u,
    0x4048382u, 0x4041081u, 0x1041081u, 0x1048382u, 0x40410C1u, 0x4043000u, 0x1043000u, 0x10410C1u, 0x083083u, 0x083083u, 0x083083u, 0x083083u, 0x088088u, 0x088088u, 0x088088u, 0x088088u,
    0x40000E5u, 0x4000322u, 0x041041u, 0x048048u, 0x40000B8u, 0x40002C7u, 0x043043u, 0x041041u, 0x4083031u, 0x083083u, 0x083083u, 0x083083u, 0x40880C1u, 0x088088u, 0x088088u, 0x088088u,
    0x048048u, 0x186186u, 0x088088u, 0x088088u, 0x041041u, 0x043043u, 0x083083u, 0x083083u, 0x083083u, 0x083083u, 0x083083u, 0x083083u, 0x088088u, 0x088088u, 0x088088u, 0x088088u,
    0x088088u, 0x088088u, 0x088088u, 0x088088u, 0x083083u, 0x083083u, 0x083083u, 0x083083u, 0x083083u, 0x083083u, 0x083083u, 0x083083u, 0x088088u, 0x088088u, 0x088088u, 0x088088u,
    0x048048u, 0x041041u, 0x1000322u, 0x10000E5u, 0x041041u, 0x043043u, 0x10002C7u, 0x10000B8u, 0x083083u, 0x083083u, 0x083083u, 0x1083031u, 0x088088u, 0x088088u, 0x088088u, 0x10880C1u,
    0x4000382u, 0x000000u, 0x000000u, 0x1000382u, 0x000000u, 0x000000u, 0x000000u, 0x000000u, 0x083083u, 0x083083u, 0x083083u, 0x083083u, 0x088088u, 0x088088u, 0x088088u, 0x088088u,
    0x382382u, 0x386386u, 0x386386u, 0x382382u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x1C61C6u, 0x043043u, 0x0C30C3u, 0x0C80C8u, 0x048048u, 0x041041u, 0x0C30C3u, 0x0C80C8u,
    0x382382u, 0x386386u, 0x386386u, 0x382382u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x1C61C6u, 0x043043u, 0x0C30C3u, 0x0C80C8u, 0x048048u, 0x041041u, 0x0C30C3u, 0x0C80C8u,
    0x048048u, 0x041041u, 0x041041u, 0x048048u, 0x1C61C6u, 0x043043u, 0x043043u, 0x1C61C6u, 0x1C61C6u, 0x043043u, 0x0C30C3u, 0x0C80C8u, 0x048048u, 0x041041u, 0x0C30C3u, 0x0C80C8u,
    0x0C80C8u, 0x0C30C3u, 0x041041u, 0x048048u, 0x0C80C8u, 0x0C30C3u, 0x043043u, 0x1C61C6u, 0x1C61C6u, 0x043043u, 0x0C30C3u, 0x0C80C8u, 0x048048u, 0x041041u, 0x0C30C3u, 0x0C80C8u,
    0x382382u, 0x386386u, 0x386386u, 0x382382u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x1C61C6u, 0x043043u, 0x0C30C3u, 0x0C80C8u, 0x048048u, 0x041041u, 0x0C30C3u, 0x0C80C8u,
    0x382382u, 0x386386u, 0x386386u, 0x382382u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x1C61C6u, 0x043043u, 0x0C30C3u, 0x0C80C8u, 0x048048u, 0x041041u, 0x0C30C3u, 0x0C80C8u,
    0x048048u, 0x041041u, 0x0C30C3u, 0x0C80C8u, 0x1C61C6u, 0x043043u, 0x0C30C3u, 0x0C80C8u, 0x1C61C6u, 0x043043u, 0x0C30C3u, 0x0C80C8u, 0x048048u, 0x041041u, 0x0C30C3u, 0x0C80C8u,
    0x0C80C8u, 0x0C30C3u, 0x0C30C3u, 0x0C80C8u, 0x0C80C8u, 0x0C30C3u, 0x0C30C3u, 0x0C80C8u, 0x1C61C6u, 0x043043u, 0x0C30C3u, 0x0C80C8u, 0x048048u, 0x041041u, 0x0C30C3u, 0x0C80C8u,
    0x048048u, 0x186186u, 0x386386u, 0x382382u, 0x041041u, 0x043043u, 0x2C72C7u, 0x2C62C6u, 0x3041232u, 0x30432C7u, 0x0C30C3u, 0x0C80C8u, 0x30480E5u, 0x30410E8u, 0x30C3021u, 0x30C8081u,
    0x088088u, 0x088088u, 0x386386u, 0x382382u, 0x083083u, 0x083083u, 0x2C72C7u, 0x2C62C6u, 0x30410C1u, 0x3043000u, 0x0C30C3u, 0x0C80C8u, 0x3048382u, 0x3041081u, 0x0C30C3u, 0x0C80C8u,
    0x4048382u, 0x4041081u, 0x041041u, 0x048048u, 0x40410C1u, 0x4043000u, 0x043043u, 0x1C61C6u, 0x30410C1u, 0x3043000u, 0x0C30C3u, 0x0C80C8u, 0x3048382u, 0x3041081u, 0x0C30C3u, 0x0C80C8u,
    0x40000E5u, 0x4000025u, 0x041041u, 0x048048u, 0x4000035u, 0x000000u, 0x043043u, 0x1C61C6u, 0x041041u, 0x043043u, 0x0C30C3u, 0x0C80C8u, 0x048048u, 0x041041u, 0x0C30C3u, 0x0C80C8u,
    0x048048u, 0x186186u, 0x386386u, 0x382382u, 0x041041u, 0x043043u, 0x2C72C7u, 0x2C62C6u, 0x3041232u, 0x30432C7u, 0x0C30C3u, 0x0C80C8u, 0x30480E5u, 0x30410E8u, 0x30C3021u, 0x30C8081u,
    0x088088u, 0x088088u, 0x386386u, 0x382382u, 0x083083u, 0x083083u, 0x2C72C7u, 0x2C62C6u, 0x30410C1u, 0x3043000u, 0x0C30C3u, 0x0C80C8u, 0x3048382u, 0x3041081u, 0x0C30C3u, 0x0C80C8u,
    0x4048382u, 0x4041081u, 0x0C30C3u, 0x0C80C8u, 0x40410C1u, 0x4043000u, 0x0C30C3u, 0x0C80C8u, 0x30410C1u, 0x3043000u, 0x0C30C3u, 0x0C80C8u, 0x3048382u, 0x3041081u, 0x0C30C3u, 0x0C80C8u,
    0x40000E5u, 0x40000E8u, 0x40C3021u, 0x40C8081u, 0x4000232u, 0x40002C7u, 0x0C30C3u, 0x0C80C8u, 0x041041u, 0x043043u, 0x0C30C3u, 0x0C80C8u, 0x048048u, 0x041041u, 0x0C30C3u, 0x0C80C8u,
    0x382382u, 0x386386u, 0x186186u, 0x048048u, 0x2C62C6u, 0x2C72C7u, 0x043043u, 0x041041u, 0x1C61C6u, 0x043043u, 0x000000u, 0x2000035u, 0x048048u, 0x041041u, 0x2000025u, 0x20000E5u,
    0x382382u, 0x386386u, 0x186186u, 0x048048u, 0x2C62C6u, 0x2C72C7u, 0x043043u, 0x041041u, 0x1C61C6u, 0x043043u, 0x000000u, 0x2000035u, 0x048048u, 0x041041u, 0x2000025u, 0x20000E5u,
    0x048048u, 0x041041u, 0x041041u, 0x048048u, 0x1C61C6u, 0x043043u, 0x043043u, 0x041041u, 0x1C61C6u, 0x043043u, 0x000000u, 0x2000035u, 0x048048u, 0x041041u, 0x2000025u, 0x20000E5u,
    0x0C80C8u, 0x0C30C3u, 0x041041u, 0x048048u, 0x0C80C8u, 0x0C30C3u, 0x043043u, 0x041041u, 0x1C61C6u, 0x043043u, 0x000000u, 0x2000035u, 0x048048u, 0x041041u, 0x2000025u, 0x20000E5u,
    0x382382u, 0x386386u, 0x088088u, 0x20880C1u, 0x2C62C6u, 0x2C72C7u, 0x083083u, 0x2083031u, 0x1C61C6u, 0x043043u, 0x20002C7u, 0x20000B8u, 0x048048u, 0x041041u, 0x2000322u, 0x20000E5u,
    0x382382u, 0x386386u, 0x088088u, 0x20880C1u, 0x2C62C6u, 0x2C72C7u, 0x083083u, 0x2083031u, 0x1C61C6u, 0x043043u, 0x20002C7u, 0x20000B8u, 0x048048u, 0x041041u, 0x2000322u, 0x20000E5u,
    0x048048u, 0x041041u, 0x1000025u, 0x10000E5u, 0x1C61C6u, 0x043043u, 0x000000u, 0x1000035u, 0x1C61C6u, 0x043043u, 0x000000u, 0x2000035u, 0x048048u, 0x041041u, 0x2000025u, 0x20000E5u,
    0x0C80C8u, 0x0C30C3u, 0x000000u, 0x1000382u, 0x0C80C8u, 0x0C30C3u, 0x000000u, 0x000000u, 0x1C61C6u, 0x043043u, 0x000000u, 0x2000035u, 0x048048u, 0x041041u, 0x2000025u, 0x20000E5u,
    0x048048u, 0x186186u, 0x186186u, 0x048048u, 0x041041u, 0x043043u, 0x043043u, 0x041041u, 0x041041u, 0x043043u, 0x000000u, 0x2000035u, 0x048048u, 0x041041u, 0x2000025u, 0x20000E5u,
    0x088088u, 0x088088u, 0x186186u, 0x048048u, 0x083083u, 0x083083u, 0x043043u, 0x041041u, 0x041041u, 0x043043u, 0x000000u, 0x2000035u, 0x048048u, 0x041041u, 0x2000025u, 0x20000E5u,
    0x4048382u, 0x4041081u, 0x1041081u, 0x1048382u, 0x40410C1u, 0x4043000u, 0x1043000u, 0x10410C1u, 0x30410C1u, 0x3043000u, 0x000000u, 0x2000035u, 0x3048382u, 0x3041081u, 0x2000025u, 0x20000E5u,
    0x40000E5u, 0x4000025u, 0x041041u, 0x048048u, 0x4000035u, 0x000000u, 0x043043u, 0x041041u, 0x041041u, 0x043043u, 0x000000u, 0x2000035u, 0x048048u, 0x041041u, 0x2000025u, 0x20000E5u,
    0x048048u, 0x186186u, 0x088088u, 0x088088u, 0x041041u, 0x043043u, 0x083083u, 0x083083u, 0x30410C1u, 0x3043000u, 0x000000u, 0x2000035u, 0x3048382u, 0x3041081u, 0x2000025u, 0x20000E5u,
    0x088088u, 0x088088u, 0x088088u, 0x20880C1u, 0x083083u, 0x083083u, 0x083083u, 0x2083031u, 0x041041u, 0x043043u, 0x20002C7u, 0x20000B8u, 0x048048u, 0x041041u, 0x2000322u, 0x20000E5u,
    0x048048u, 0x041041u, 0x1000025u, 0x10000E5u, 0x041041u, 0x043043u, 0x000000u, 0x1000035u, 0x041041u, 0x043043u, 0x000000u, 0x2000035u, 0x048048u, 0x041041u, 0x2000025u, 0x20000E5u,
    0x40000E5u, 0x4000025u, 0x000000u, 0x1000382u, 0x4000035u, 0x000000u, 0x000000u, 0x000000u, 0x041041u, 0x043043u, 0x000000u, 0x2000035u, 0x048048u, 0x041041u, 0x2000025u, 0x20000E5u,
    0x382382u, 0x386386u, 0x386386u, 0x382382u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x0C80C8u, 0x0C30C3u, 0x0C30C3u, 0x0C80C8u, 0x0C80C8u, 0x0C30C3u, 0x0C30C3u, 0x0C80C8u,
    0x382382u, 0x386386u, 0x386386u, 0x382382u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x0C80C8u, 0x0C30C3u, 0x0C30C3u, 0x0C80C8u, 0x0C80C8u, 0x0C30C3u, 0x0C30C3u, 0x0C80C8u,
    0x048048u, 0x041041u, 0x041041u, 0x048048u, 0x1C61C6u, 0x043043u, 0x043043u, 0x1C61C6u, 0x0C80C8u, 0x0C30C3u, 0x0C30C3u, 0x0C80C8u, 0x0C80C8u, 0x0C30C3u, 0x0C30C3u, 0x0C80C8u,
    0x0C80C8u, 0x0C30C3u, 0x041041u, 0x048048u, 0x0C80C8u, 0x0C30C3u, 0x043043u, 0x1C61C6u, 0x0C80C8u, 0x0C30C3u, 0x0C30C3u, 0x0C80C8u, 0x0C80C8u, 0x0C30C3u, 0x0C30C3u, 0x0C80C8u,
    0x382382u, 0x386386u, 0x386386u, 0x382382u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x0C80C8u, 0x0C30C3u, 0x0C30C3u, 0x0C80C8u, 0x0C80C8u, 0x0C30C3u, 0x0C30C3u, 0x0C80C8u,
    0x382382u, 0x386386u, 0x386386u, 0x382382u, 0x2C62C6u, 0x2C72C7u, 0x2C72C7u, 0x2C62C6u, 0x0C80C8u, 0x0C30C3u, 0x0C30C3u, 0x0C80C8u, 0x0C80C8u, 0x0C30C3u, 0x0C30C3u, 0x0C80C8u,
    0x048048u, 0x041041u, 0x0C30C3u, 0x0C80C8u, 0x1C61C6u, 0x043043u, 0x0C30C3u, 0x0C80C8u, 0x0C80C8u, 0x0C30C3u, 0x0C30C3u, 0x0C80C8u, 0x0C80C8u, 0x0C30C3u, 0x0C30C3u, 0x0C80C8u,
    0x0C80C8u, 0x0C30C3u, 0x0C30C3u, 0x0C80C8u, 0x0C80C8u, 0x0C30C3u, 0x0C30C3u, 0x0C80C8u, 0x0C80C8u, 0x0C30C3u, 0x0C30C3u, 0x0C80C8u, 0x0C80C8u, 0x0C30C3u, 0x0C30C3u, 0x0C80C8u,
    0x048048u, 0x186186u, 0x386386u, 0x382382u, 0x041041u, 0x043043u, 0x2C72C7u, 0x2C62C6u, 0x3000232u, 0x30002C7u, 0x0C30C3u, 0x0C80C8u, 0x30000E5u, 0x30000E8u, 0x30C3021u, 0x30C8081u,
    0x088088u, 0x088088u, 0x386386u, 0x382382u, 0x083083u, 0x083083u, 0x2C72C7u, 0x2C62C6u, 0x000000u, 0x000000u, 0x0C30C3u, 0x0C80C8u, 0x3000382u, 0x000000u, 0x0C30C3u, 0x0C80C8u,
    0x4048382u, 0x4041081u, 0x041041u, 0x048048u, 0x40410C1u, 0x4043000u, 0x043043u, 0x1C61C6u, 0x3000035u, 0x000000u, 0x0C30C3u, 0x0C80C8u, 0x30000E5u, 0x3000025u, 0x0C30C3u, 0x0C80C8u,
    0x40000E5u, 0x4000025u, 0x041041u, 0x048048u, 0x4000035u, 0x000000u, 0x043043u, 0x1C61C6u, 0x000000u, 0x000000u, 0x0C30C3u, 0x0C80C8u, 0x3000382u, 0x000000u, 0x0C30C3u, 0x0C80C8u,
    0x048048u, 0x186186u, 0x386386u, 0x382382u, 0x041041u, 0x043043u, 0x2C72C7u, 0x2C62C6u, 0x3000232u, 0x30002C7u, 0x0C30C3u, 0x0C80C8u, 0x30000E5u, 0x30000E8u, 0x30C3021u, 0x30C8081u,
    0x088088u, 0x088088u, 0x386386u, 0x382382u, 0x083083u, 0x083083u, 0x2C72C7u, 0x2C62C6u, 0x000000u, 0x000000u, 0x0C30C3u, 0x0C80C8u, 0x3000382u, 0x000000u, 0x0C30C3u, 0x0C80C8u,
    0x048048u, 0x041041u, 0x0C30C3u, 0x0C80C8u, 0x041041u, 0x043043u, 0x0C30C3u, 0x0C80C8u, 0x3000232u, 0x30002C7u, 0x0C30C3u, 0x0C80C8u, 0x30000E5u, 0x30000E8u, 0x30C3021u, 0x30C8081u,
    0x4000382u, 0x000000u, 0x0C30C3u, 0x0C80C8u, 0x000000u, 0x000000u, 0x0C30C3u, 0x0C80C8u, 0x000000u, 0x000000u, 0x0C30C3u, 0x0C80C8u, 0x3000382u, 0x000000u, 0x0C30C3u, 0x0C80C8u,
    0x382382u, 0x386386u, 0x186186u, 0x048048u, 0x2C62C6u, 0x2C72C7u, 0x043043u, 0x041041u, 0x0C80C8u, 0x0C30C3u, 0x20002C7u, 0x2000232u, 0x20C8081u, 0x20C3021u, 0x20000E8u, 0x20000E5u,
    0x382382u, 0x386386u, 0x186186u, 0x048048u, 0x2C62C6u, 0x2C72C7u, 0x043043u, 0x041041u, 0x0C80C8u, 0x0C30C3u, 0x20002C7u, 0x2000232u, 0x20C8081u, 0x20C3021u, 0x20000E8u, 0x20000E5u,
    0x048048u, 0x041041u, 0x1041081u, 0x1048382u, 0x1C61C6u, 0x043043u, 0x1043000u, 0x10410C1u, 0x0C80C8u, 0x0C30C3u, 0x000000u, 0x2000035u, 0x0C80C8u, 0x0C30C3u, 0x2000025u, 0x20000E5u,
    0x0C80C8u, 0x0C30C3u, 0x041041u, 0x048048u, 0x0C80C8u, 0x0C30C3u, 0x043043u, 0x041041u, 0x0C80C8u, 0x0C30C3u, 0x20002C7u, 0x2000232u, 0x20C8081u, 0x20C3021u, 0x20000E8u, 0x20000E5u,
    0x382382u, 0x386386u, 0x088088u, 0x088088u, 0x2C62C6u, 0x2C72C7u, 0x083083u, 0x083083u, 0x0C80C8u, 0x0C30C3u, 0x000000u, 0x000000u, 0x0C80C8u, 0x0C30C3u, 0x000000u, 0x2000382u,
    0x382382u, 0x386386u, 0x088088u, 0x088088u, 0x2C62C6u, 0x2C72C7u, 0x083083u, 0x083083u, 0x0C80C8u, 0x0C30C3u, 0x000000u, 0x000000u, 0x0C80C8u, 0x0C30C3u, 0x000000u, 0x2000382u,
    0x048048u, 0x041041u, 0x1000025u, 0x10000E5u, 0x1C61C6u, 0x043043u, 0x000000u, 0x1000035u, 0x0C80C8u, 0x0C30C3u, 0x000000u, 0x000000u, 0x0C80C8u, 0x0C30C3u, 0x000000u, 0x2000382u,
    0x0C80C8u, 0x0C30C3u, 0x000000u, 0x1000382u, 0x0C80C8u, 0x0C30C3u, 0x000000u, 0x000000u, 0x0C80C8u, 0x0C30C3u, 0x000000u, 0x000000u, 0x0C80C8u, 0x0C30C3u, 0x000000u, 0x2000382u,
    0x048048u, 0x186186u, 0x186186u, 0x048048u, 0x041041u, 0x043043u, 0x043043u, 0x041041u, 0x3000035u, 0x000000u, 0x000000u, 0x2000035u, 0x30000E5u, 0x3000025u, 0x2000025u, 0x20000E5u,
    0x088088u, 0x088088u, 0x186186u, 0x048048u, 0x083083u, 0x083083u, 0x043043u, 0x041041u, 0x000000u, 0x000000u, 0x000000u, 0x2000035u, 0x3000382u, 0x000000u, 0x2000025u, 0x20000E5u,
    0x048048u, 0x041041u, 0x041041u, 0x048048u, 0x041041u, 0x043043u, 0x043043u, 0x041041u, 0x3000035u, 0x000000u, 0x000000u, 0x2000035u, 0x30000E5u, 0x3000025u, 0x2000025u, 0x20000E5u,
    0x40000E5u, 0x4000025u, 0x041041u, 0x048048u, 0x4000035u, 0x000000u, 0x043043u, 0x041041u, 0x000000u, 0x000000u, 0x000000u, 0x2000035u, 0x3000382u, 0x000000u, 0x2000025u, 0x20000E5u,
    0x048048u, 0x186186u, 0x088088u, 0x088088u, 0x041041u, 0x043043u, 0x083083u, 0x083083u, 0x3000035u, 0x000000u, 0x000000u, 0x000000u, 0x30000E5u, 0x3000025u, 0x000000u, 0x2000382u,
    0x088088u, 0x088088u, 0x088088u, 0x088088u, 0x083083u, 0x083083u, 0x083083u, 0x083083u, 0x000000u, 0x000000u, 0x000000u, 0x000000u, 0x3000382u, 0x000000u, 0x000000u, 0x2000382u,
    0x048048u, 0x041041u, 0x1000025u, 0x10000E5u, 0x041041u, 0x043043u, 0x000000u, 0x1000035u, 0x3000035u, 0x000000u, 0x000000u, 0x000000u, 0x30000E5u, 0x3000025u, 0x000000u, 0x2000382u,
    0x4000382u, 0x000000u, 0x000000u, 0x1000382u, 0x000000u, 0x000000u, 0x000000u, 0x000000u, 0x000000u, 0x000000u, 0x000000u, 0x000000u, 0x3000382u, 0x000000u, 0x000000u, 0x2000382u,
);
// END HQ4X_WEIGHTS


/// The four slots s[0..3] of one output position: (E, diag, edgeA, edgeB),
/// where diag is the quadrant's diagonal neighbour and edgeA/edgeB its
/// up/down and left/right neighbours. Quadrant of a position is its 2x2
/// block of the 4x4 output block:
///   NW (00,01,10,11): (w5, w1, w2, w4)   NE (02,03,12,13): (w5, w3, w2, w6)
///   SW (20,21,30,31): (w5, w7, w8, w4)   SE (22,23,32,33): (w5, w9, w8, w6)
fn hq4x_roles(w: array<vec3<f32>, 10>, position: u32) -> array<vec3<f32>, 4> {
    let row = position / 4u;
    let col = position % 4u;
    var quadrant = 0u;
    if (row >= 2u) {
        quadrant = quadrant + 2u;
    }
    if (col >= 2u) {
        quadrant = quadrant + 1u;
    }
    switch quadrant {
        case 0u: {
            return array<vec3<f32>, 4>(w[5], w[1], w[2], w[4]);
        }
        case 1u: {
            return array<vec3<f32>, 4>(w[5], w[3], w[2], w[6]);
        }
        case 2u: {
            return array<vec3<f32>, 4>(w[5], w[7], w[8], w[4]);
        }
        default: {
            return array<vec3<f32>, 4>(w[5], w[9], w[8], w[6]);
        }
    }
}

/// One packed op: bits 0..3 the Interp number from `common.h`, bits 4..5,
/// 6..7 and 8..9 the slots of its first, second and third arguments in
/// `s`. The formulas are `common.h`'s: Interp1 (3a+b)/4, Interp2
/// (2a+b+c)/4, Interp3 (7a+b)/8, Interp4 (2a+7b+7c)/16, Interp5 (a+b)/2,
/// Interp6 (5a+2b+c)/8, Interp7 (6a+b+c)/8, Interp8 (5a+3b)/8, Interp9
/// (2a+3b+3c)/8 and Interp10 (14a+b+c)/16; op 0 (and any unknown number)
/// is the plain centre assignment s[0] = E.
fn hq4x_interp(op: u32, s: array<vec3<f32>, 4>) -> vec3<f32> {
    let a = s[(op >> 4u) & 3u];
    let b = s[(op >> 6u) & 3u];
    let c = s[(op >> 8u) & 3u];
    switch op & 0xFu {
        case 1u: {
            return (3.0 * a + b) / 4.0;
        }
        case 2u: {
            return (2.0 * a + b + c) / 4.0;
        }
        case 3u: {
            return (7.0 * a + b) / 8.0;
        }
        case 4u: {
            return (2.0 * a + 7.0 * b + 7.0 * c) / 16.0;
        }
        case 5u: {
            return (a + b) / 2.0;
        }
        case 6u: {
            return (5.0 * a + 2.0 * b + c) / 8.0;
        }
        case 7u: {
            return (6.0 * a + b + c) / 8.0;
        }
        case 8u: {
            return (5.0 * a + 3.0 * b) / 8.0;
        }
        case 9u: {
            return (2.0 * a + 3.0 * b + 3.0 * c) / 8.0;
        }
        case 10u: {
            return (14.0 * a + b + c) / 16.0;
        }
        default: {
            return s[0];
        }
    }
}

/// One 4x4 output pixel: decode its table entry, then interpolate. The
/// condition ids and the YUV difference test are HQ2x's, shared above.
fn hq4x_position(pattern: u32, position: u32, w: array<vec3<f32>, 10>) -> vec3<f32> {
    let entry = HQ4X_WEIGHTS[pattern * 16u + position];
    let op_false = entry & 0xFFFu;
    let op_true = (entry >> 12u) & 0xFFFu;
    let condition = (entry >> 24u) & 0x7u;
    let s = hq4x_roles(w, position);
    let op = select(op_false, op_true, hq2x_condition(condition, w));
    return hq4x_interp(op, s);
}

fn hq4x(grid: VirtualGrid) -> vec3<f32> {
    var w: array<vec3<f32>, 10>;
    w[1] = nes_texel(grid.cell + vec2<f32>(-1.0, -1.0));
    w[2] = nes_texel(grid.cell + vec2<f32>(0.0, -1.0));
    w[3] = nes_texel(grid.cell + vec2<f32>(1.0, -1.0));
    w[4] = nes_texel(grid.cell + vec2<f32>(-1.0, 0.0));
    w[5] = nes_texel(grid.cell);
    w[6] = nes_texel(grid.cell + vec2<f32>(1.0, 0.0));
    w[7] = nes_texel(grid.cell + vec2<f32>(-1.0, 1.0));
    w[8] = nes_texel(grid.cell + vec2<f32>(0.0, 1.0));
    w[9] = nes_texel(grid.cell + vec2<f32>(1.0, 1.0));
    let e = w[5];
    var pattern = 0u;
    if (hq2x_diff(w[1], e)) {
        pattern = pattern | 1u;
    }
    if (hq2x_diff(w[2], e)) {
        pattern = pattern | 2u;
    }
    if (hq2x_diff(w[3], e)) {
        pattern = pattern | 4u;
    }
    if (hq2x_diff(w[4], e)) {
        pattern = pattern | 8u;
    }
    if (hq2x_diff(w[6], e)) {
        pattern = pattern | 16u;
    }
    if (hq2x_diff(w[7], e)) {
        pattern = pattern | 32u;
    }
    if (hq2x_diff(w[8], e)) {
        pattern = pattern | 64u;
    }
    if (hq2x_diff(w[9], e)) {
        pattern = pattern | 128u;
    }
    let position = u32(grid.sub.y) * 4u + u32(grid.sub.x);
    return hq4x_position(pattern, position, w);
}

@fragment
fn fs_hq4x(in: VertexOutput) -> @location(0) vec4<f32> {
    let nearest = textureSample(frame_texture, frame_sampler, in.uv);
    let grid = virtual_grid_n(in.uv, 4.0);
    return vec4<f32>(mix(nearest.rgb, hq4x(grid), grid.fade), nearest.a);
}

@fragment
fn fs_hq4x_srgb(in: VertexOutput) -> @location(0) vec4<f32> {
    let nearest = textureSample(frame_texture, frame_sampler, in.uv);
    let grid = virtual_grid_n(in.uv, 4.0);
    return vec4<f32>(srgb_to_linear(mix(nearest.rgb, hq4x(grid), grid.fade)), nearest.a);
}

// ---- xBR ----

// xBR-lv3 on the 2x virtual grid.
//
// Adapted from libretro/glsl-shaders `xbr/shaders/xbr-lv3.glsl` at commit
// 69d34290a8bb300764b7fcf4171c820874c6e09a
// (https://github.com/libretro/glsl-shaders), "Hyllian's xBR-lv3 Shader",
// Copyright (C) 2011-2015 Hyllian - sergiogdb@gmail.com, MIT-style license
// (permission notice in the original file header), GPL-compatible.
//
// Ported onto the virtual grid: the continuous `fp` is snapped to the centre
// of the selected 2x quadrant, neighbours are addressed as integer NES texels
// (clamp-to-edge replaces the original edge handling), the `mat4x3`/transpose
// luma vectors become componentwise dot products against the Y row, and the
// GLSL `bvec4`/`and`/`or`/`not` helpers become explicit WGSL functions. The
// final pix1/pix2 selection and blend are the original's. `corner_type`
// defaults to 3 in the original, so only that rule is ported.
//
// 5x5 neighbourhood, same names as the original:
//      A1 B1 C1
//  A0  A  B  C  C4
//  D0  D  E  F  F4
//  G0  G  H  I  I4
//      G5 H5 I5

const XBR_Y_WEIGHT: f32 = 48.0;
const XBR_EQ_THRESHOLD: f32 = 10.0;
const XBR_EQ_THRESHOLD2: f32 = 2.0;
const XBR_LV2_COEFFICIENT: f32 = 2.0;
const XBR_DELTA: vec4<f32> = vec4<f32>(0.4);

/// The Y row of the original YUV matrix.
fn xbr_luma(c: vec3<f32>) -> f32 {
    return dot(c, vec3<f32>(0.299, 0.587, 0.114));
}

/// The original's `transpose(mat4x3(a, b, c, d)) * (XBR_Y_WEIGHT * yuv[0])`:
/// one weighted luminance per component.
fn xbr_yvec(a: vec3<f32>, b: vec3<f32>, c: vec3<f32>, d: vec3<f32>) -> vec4<f32> {
    return XBR_Y_WEIGHT * vec4<f32>(xbr_luma(a), xbr_luma(b), xbr_luma(c), xbr_luma(d));
}

fn xbr_df(a: vec4<f32>, b: vec4<f32>) -> vec4<f32> {
    return abs(a - b);
}

fn xbr_c_df(c1: vec3<f32>, c2: vec3<f32>) -> f32 {
    let d = abs(c1 - c2);
    return d.r + d.g + d.b;
}

fn xbr_eq(a: vec4<f32>, b: vec4<f32>) -> vec4<bool> {
    return xbr_df(a, b) < vec4<f32>(XBR_EQ_THRESHOLD);
}

fn xbr_eq2(a: vec4<f32>, b: vec4<f32>) -> vec4<bool> {
    return xbr_df(a, b) < vec4<f32>(XBR_EQ_THRESHOLD2);
}

fn xbr_and(a: vec4<bool>, b: vec4<bool>) -> vec4<bool> {
    return vec4<bool>(a.x && b.x, a.y && b.y, a.z && b.z, a.w && b.w);
}

fn xbr_or(a: vec4<bool>, b: vec4<bool>) -> vec4<bool> {
    return vec4<bool>(a.x || b.x, a.y || b.y, a.z || b.z, a.w || b.w);
}

fn xbr_not(a: vec4<bool>) -> vec4<bool> {
    return vec4<bool>(!a.x, !a.y, !a.z, !a.w);
}

fn xbr_weighted_distance(
    a: vec4<f32>,
    b: vec4<f32>,
    c: vec4<f32>,
    d: vec4<f32>,
    e: vec4<f32>,
    f: vec4<f32>,
    g: vec4<f32>,
    h: vec4<f32>,
) -> vec4<f32> {
    return xbr_df(a, b) + xbr_df(a, c) + xbr_df(d, e) + xbr_df(d, f) + 4.0 * xbr_df(g, h);
}

fn xbr(grid: VirtualGrid) -> vec3<f32> {
    // Snapped to the 2x quadrant centre: the virtual grid is the contract, so
    // there is no continuous sub-pixel position.
    let fp = (grid.sub + vec2<f32>(0.5)) * 0.5;

    let a1 = nes_texel(grid.cell + vec2<f32>(-1.0, -2.0));
    let b1 = nes_texel(grid.cell + vec2<f32>(0.0, -2.0));
    let c1 = nes_texel(grid.cell + vec2<f32>(1.0, -2.0));

    let a = nes_texel(grid.cell + vec2<f32>(-1.0, -1.0));
    let b = nes_texel(grid.cell + vec2<f32>(0.0, -1.0));
    let c = nes_texel(grid.cell + vec2<f32>(1.0, -1.0));

    let d = nes_texel(grid.cell + vec2<f32>(-1.0, 0.0));
    let e = nes_texel(grid.cell);
    let f = nes_texel(grid.cell + vec2<f32>(1.0, 0.0));

    let g = nes_texel(grid.cell + vec2<f32>(-1.0, 1.0));
    let h = nes_texel(grid.cell + vec2<f32>(0.0, 1.0));
    let i = nes_texel(grid.cell + vec2<f32>(1.0, 1.0));

    let g5 = nes_texel(grid.cell + vec2<f32>(-1.0, 2.0));
    let h5 = nes_texel(grid.cell + vec2<f32>(0.0, 2.0));
    let i5 = nes_texel(grid.cell + vec2<f32>(1.0, 2.0));

    let a0 = nes_texel(grid.cell + vec2<f32>(-2.0, -1.0));
    let d0 = nes_texel(grid.cell + vec2<f32>(-2.0, 0.0));
    let g0 = nes_texel(grid.cell + vec2<f32>(-2.0, 1.0));

    let c4 = nes_texel(grid.cell + vec2<f32>(2.0, -1.0));
    let f4 = nes_texel(grid.cell + vec2<f32>(2.0, 0.0));
    let i4 = nes_texel(grid.cell + vec2<f32>(2.0, 1.0));

    let bv = xbr_yvec(b, d, h, f);
    let cv = xbr_yvec(c, a, g, i);
    let ev = xbr_yvec(e, e, e, e);
    let dv = bv.yzwx;
    let fv = bv.wxyz;
    let gv = cv.zwxy;
    let hv = bv.zwxy;
    let iv = cv.wxyz;

    let i4v = xbr_yvec(i4, c1, a0, g5);
    let i5v = xbr_yvec(i5, c4, a1, g0);
    let h5v = xbr_yvec(h5, f4, b1, d0);
    let f4v = h5v.yzwx;

    let c1v = i4v.yzwx;
    let g0v = i5v.wxyz;
    let b1v = h5v.zwxy;
    let d0v = h5v.wxyz;

    let ao = vec4<f32>(1.0, -1.0, -1.0, 1.0);
    let bo = vec4<f32>(1.0, 1.0, -1.0, -1.0);
    let co = vec4<f32>(1.5, 0.5, -0.5, 0.5);
    let ax = vec4<f32>(1.0, -1.0, -1.0, 1.0);
    let bx = vec4<f32>(0.5, 2.0, -0.5, -2.0);
    let cx = vec4<f32>(1.0, 1.0, -0.5, 0.0);
    let ay = vec4<f32>(1.0, -1.0, -1.0, 1.0);
    let by = vec4<f32>(2.0, 0.5, -2.0, -0.5);
    let cy = vec4<f32>(2.0, 0.0, -1.0, 0.5);

    let az = vec4<f32>(6.0, -2.0, -6.0, 2.0);
    let bz = vec4<f32>(2.0, 6.0, -2.0, -6.0);
    let cz = vec4<f32>(5.0, 3.0, -3.0, -1.0);
    let aw = vec4<f32>(2.0, -6.0, -2.0, 6.0);
    let bw = vec4<f32>(6.0, 2.0, -6.0, -2.0);
    let cw = vec4<f32>(5.0, -1.0, -3.0, 3.0);

    let fx = ao * fp.y + bo * fp.x;
    let fx_left = ax * fp.y + bx * fp.x;
    let fx_up = ay * fp.y + by * fp.x;
    let fx3_left = az * fp.y + bz * fp.x;
    let fx3_up = aw * fp.y + bw * fp.x;

    // corner_type 3 (the original's default/else branch).
    let interp_restriction_lv1 = xbr_and(
        xbr_and(ev != fv, ev != hv),
        xbr_or(
            xbr_or(
                xbr_and(xbr_not(xbr_eq(fv, bv)), xbr_not(xbr_eq(fv, cv))),
                xbr_and(xbr_not(xbr_eq(hv, dv)), xbr_not(xbr_eq(hv, gv))),
            ),
            xbr_or(
                xbr_and(
                    xbr_eq(ev, iv),
                    xbr_or(
                        xbr_and(xbr_not(xbr_eq(fv, f4v)), xbr_not(xbr_eq(fv, i4v))),
                        xbr_and(xbr_not(xbr_eq(hv, h5v)), xbr_not(xbr_eq(hv, i5v))),
                    ),
                ),
                xbr_or(xbr_eq(ev, gv), xbr_eq(ev, cv)),
            ),
        ),
    );

    let interp_restriction_lv2_left = xbr_and(ev != gv, dv != gv);
    let interp_restriction_lv2_up = xbr_and(ev != cv, bv != cv);
    let interp_restriction_lv3_left = xbr_and(xbr_eq2(gv, g0v), xbr_not(xbr_eq2(d0v, g0v)));
    let interp_restriction_lv3_up = xbr_and(xbr_eq2(cv, c1v), xbr_not(xbr_eq2(b1v, c1v)));

    let fx45 = smoothstep(co - XBR_DELTA, co + XBR_DELTA, fx);
    let fx30 = smoothstep(cx - XBR_DELTA, cx + XBR_DELTA, fx_left);
    let fx60 = smoothstep(cy - XBR_DELTA, cy + XBR_DELTA, fx_up);
    let fx15 = smoothstep(cz - XBR_DELTA, cz + XBR_DELTA, fx3_left);
    let fx75 = smoothstep(cw - XBR_DELTA, cw + XBR_DELTA, fx3_up);

    let edr = xbr_and(
        xbr_weighted_distance(ev, cv, gv, iv, h5v, f4v, hv, fv)
            < xbr_weighted_distance(hv, dv, i5v, fv, i4v, bv, ev, iv),
        interp_restriction_lv1,
    );
    let edr_left = xbr_and(
        XBR_LV2_COEFFICIENT * xbr_df(fv, gv) <= xbr_df(hv, cv),
        interp_restriction_lv2_left,
    );
    let edr_up = xbr_and(
        xbr_df(fv, gv) >= XBR_LV2_COEFFICIENT * xbr_df(hv, cv),
        interp_restriction_lv2_up,
    );
    let edr3_left = interp_restriction_lv3_left;
    let edr3_up = interp_restriction_lv3_up;

    let zero = vec4<f32>(0.0);
    let nc45 = xbr_and(edr, fx45 != zero);
    let nc30 = xbr_and(edr, xbr_and(edr_left, fx30 != zero));
    let nc60 = xbr_and(edr, xbr_and(edr_up, fx60 != zero));
    let nc15 = xbr_and(xbr_and(edr, edr_left), xbr_and(edr3_left, fx15 != zero));
    let nc75 = xbr_and(xbr_and(edr, edr_up), xbr_and(edr3_up, fx75 != zero));

    let px = xbr_df(ev, fv) <= xbr_df(ev, hv);

    let nc = vec4<bool>(
        nc75.x || nc15.x || nc30.x || nc60.x || nc45.x,
        nc75.y || nc15.y || nc30.y || nc60.y || nc45.y,
        nc75.z || nc15.z || nc30.z || nc60.z || nc45.z,
        nc75.w || nc15.w || nc30.w || nc60.w || nc45.w,
    );

    let final45 = select(zero, fx45, nc45);
    let final30 = select(zero, fx30, nc30);
    let final60 = select(zero, fx60, nc60);
    let final15 = select(zero, fx15, nc15);
    let final75 = select(zero, fx75, nc75);

    let maximo = max(max(max(final15, final75), max(final30, final60)), final45);

    // If no quadrant fires, both blends stay 0 and the result is E.
    var pix1 = e;
    var blend1 = 0.0;
    if nc.x {
        pix1 = select(h, f, px.x);
        blend1 = maximo.x;
    } else if nc.y {
        pix1 = select(f, b, px.y);
        blend1 = maximo.y;
    } else if nc.z {
        pix1 = select(b, d, px.z);
        blend1 = maximo.z;
    } else if nc.w {
        pix1 = select(d, h, px.w);
        blend1 = maximo.w;
    }

    var pix2 = e;
    var blend2 = 0.0;
    if nc.w {
        pix2 = select(d, h, px.w);
        blend2 = maximo.w;
    } else if nc.z {
        pix2 = select(b, d, px.z);
        blend2 = maximo.z;
    } else if nc.y {
        pix2 = select(f, b, px.y);
        blend2 = maximo.y;
    } else if nc.x {
        pix2 = select(h, f, px.x);
        blend2 = maximo.x;
    }

    let res1 = mix(e, pix1, blend1);
    let res2 = mix(e, pix2, blend2);
    return mix(res1, res2, step(xbr_c_df(e, res1), xbr_c_df(e, res2)));
}

@fragment
fn fs_xbr(in: VertexOutput) -> @location(0) vec4<f32> {
    let nearest = textureSample(frame_texture, frame_sampler, in.uv);
    let grid = virtual_grid(in.uv);
    return vec4<f32>(mix(nearest.rgb, xbr(grid), grid.fade), nearest.a);
}

@fragment
fn fs_xbr_srgb(in: VertexOutput) -> @location(0) vec4<f32> {
    let nearest = textureSample(frame_texture, frame_sampler, in.uv);
    let grid = virtual_grid(in.uv);
    return vec4<f32>(srgb_to_linear(mix(nearest.rgb, xbr(grid), grid.fade)), nearest.a);
}

// ---- Super xBR (multi-pass render-target chain, native 2x) ----
//
// Adapted from libretro/glsl-shaders `xbr/shaders/super-xbr/
// super-xbr-pass0.glsl`, `super-xbr-pass1.glsl` and `super-xbr-pass2.glsl`
// (Hyllian, 2015) at commit
// 69d34290a8bb300764b7fcf4171c820874c6e09a
// (https://github.com/libretro/glsl-shaders), MIT-style license (full MIT
// text in each reference file; GPL-3-compatible, see ADR 0053/0058).
//
// Preset resolution (pass0/pass0b question): no preset at this commit is
// literally pass0/pass0b/pass1/pass2 (see ADR 0058's deviation note); the
// reference presets are
// `super-xbr-3p-smoother.glslp` (pass0 -> pass1 -> pass2 -> jinc) and
// `super-xbr-6p.glslp` (the same three passes twice, the second round
// starting with pass0b). `super-xbr-pass0b.glsl` is algorithmically
// identical to pass0 (a diff shows only the `#pragma parameter` block
// removed); it exists only to start the second round of the 6p preset.
// This chain is the 3p-smoother preset minus its final jinc pass:
// pass0 (1x) -> pass1 (2x) -> pass2 (2x size), because the display-
// resolution final stage below replaces jinc (the jinc variant,
// `custom-jinc2-sharper.glsl`, is GPL-2.0-or-later and is omitted per
// ADR 0058 / spec #382). Parameters are the reference defaults, fixed at
// compile time: XBR_EDGE_STR 0.6, XBR_WEIGHT 1.0, XBR_ANTI_RINGING 1.0,
// MODE 0.0 (Normal). ANTI_RINGING 1.0 makes the anti-ringing term
// vanish, so the clamp below is exactly to min/max of (E, F, H, I).
// The reference vertex shaders scale TEX0 by 1.0001, and so do the tap
// helpers and the final stage below: inside the passes every tap sits
// at least 0.25 texel from a boundary (centres in pass0/pass2,
// quarter-texel positions in pass1), but the display-resolution final
// stage can land exactly on an intermediate texel boundary (whenever
// the display:intermediate ratio is a rational like 3:2, one display
// column in three), where the +0.01% scale keeps the sample on the
// texel the exact UV addresses instead of the one below it.
//
// Neighbourhood layout (the reference comment diagram):
//   P0 B  C  P1
//   D  E  F  F4
//   G  H  I  I4
//   P2 H5 I5 P3

fn sxbr_df(a: f32, b: f32) -> f32 {
    return abs(a - b);
}

fn sxbr_d_wd(
    wp1: f32, wp2: f32, wp3: f32, wp4: f32, wp5: f32, wp6: f32,
    b0: f32, b1: f32, c0: f32, c1: f32, c2: f32, d0: f32, d1: f32, d2: f32, d3: f32,
    e1: f32, e2: f32, e3: f32, f2: f32, f3: f32,
) -> f32 {
    return wp1 * (sxbr_df(c1, c2) + sxbr_df(c1, c0) + sxbr_df(e2, e1) + sxbr_df(e2, e3))
        + wp2 * (sxbr_df(d2, d3) + sxbr_df(d0, d1))
        + wp3 * (sxbr_df(d1, d3) + sxbr_df(d0, d2))
        + wp4 * sxbr_df(d1, d2)
        + wp5 * (sxbr_df(c0, c2) + sxbr_df(e1, e3))
        + wp6 * (sxbr_df(b0, b1) + sxbr_df(f2, f3));
}

fn sxbr_hv_wd(
    wp1: f32, wp2: f32, wp3: f32, wp4: f32, wp5: f32, wp6: f32,
    i1: f32, i2: f32, i3: f32, i4: f32, e1: f32, e2: f32, e3: f32, e4: f32,
) -> f32 {
    return wp4 * (sxbr_df(i1, i2) + sxbr_df(i3, i4))
        + wp1 * (sxbr_df(i1, e1) + sxbr_df(i2, e2) + sxbr_df(i3, e3) + sxbr_df(i4, e4))
        + wp3 * (sxbr_df(i1, e2) + sxbr_df(i3, e4) + sxbr_df(e1, i2) + sxbr_df(e3, i4));
}

struct SXbrNeigh {
    p0: vec3<f32>,
    p1: vec3<f32>,
    p2: vec3<f32>,
    p3: vec3<f32>,
    b: vec3<f32>,
    c: vec3<f32>,
    d: vec3<f32>,
    e: vec3<f32>,
    f: vec3<f32>,
    g: vec3<f32>,
    h: vec3<f32>,
    i: vec3<f32>,
    f4: vec3<f32>,
    i4: vec3<f32>,
    h5: vec3<f32>,
    i5: vec3<f32>,
}

/// The shared Super xBR core (MODE Normal): the three passes differ only
/// in their pass-specific weights and in how their neighbourhood taps are
/// sampled, so they share this verbatim port of the reference body.
fn sxbr_core(
    n: SXbrNeigh,
    wp1: f32, wp2: f32, wp3: f32, wp4: f32, wp5: f32, wp6: f32,
    weight1: f32, weight2: f32,
) -> vec3<f32> {
    let y = vec3<f32>(0.2126, 0.7152, 0.0722);
    let b = dot(n.b, y);
    let c = dot(n.c, y);
    let d = dot(n.d, y);
    let e = dot(n.e, y);
    let f = dot(n.f, y);
    let g = dot(n.g, y);
    let h = dot(n.h, y);
    let i = dot(n.i, y);
    let i4 = dot(n.i4, y);
    let p0 = dot(n.p0, y);
    let i5 = dot(n.i5, y);
    let p1 = dot(n.p1, y);
    let h5 = dot(n.h5, y);
    let p2 = dot(n.p2, y);
    let f4 = dot(n.f4, y);
    let p3 = dot(n.p3, y);

    let d_edge = sxbr_d_wd(wp1, wp2, wp3, wp4, wp5, wp6, d, b, g, e, c, p2, h, f, p1, h5, i, f4, i5, i4)
        - sxbr_d_wd(wp1, wp2, wp3, wp4, wp5, wp6, c, f4, b, f, i4, p0, e, i, p3, d, h, i5, g, h5);
    let hv_edge = sxbr_hv_wd(wp1, wp2, wp3, wp4, wp5, wp6, f, i, e, h, c, i5, b, h5)
        - sxbr_hv_wd(wp1, wp2, wp3, wp4, wp5, wp6, e, f, h, i, d, f4, g, i4);

    let edge_strength = smoothstep(0.0, 0.6 + 0.000001, abs(d_edge));

    let w1 = vec4<f32>(-weight1, weight1 + 0.5, weight1 + 0.5, -weight1);
    let w2 = vec4<f32>(-weight2, weight2 + 0.25, weight2 + 0.25, -weight2);
    // `mul(w, M)` in the reference is `M * w`: columns dotted with w.
    let c3 = w2.x * (n.d + n.g) + w2.y * (n.e + n.h) + w2.z * (n.f + n.i) + w2.w * (n.f4 + n.i4);
    let c4 = w2.x * (n.c + n.b) + w2.y * (n.f + n.e) + w2.z * (n.i + n.h) + w2.w * (n.i5 + n.h5);
    let c1 = w1.x * n.p2 + w1.y * n.h + w1.z * n.f + w1.w * n.p1;
    let c2 = w1.x * n.p0 + w1.y * n.e + w1.z * n.i + w1.w * n.p3;

    var color = mix(mix(c1, c2, step(0.0, d_edge)), mix(c3, c4, step(0.0, hv_edge)), 1.0 - edge_strength);
    // Anti-ringing at level 1.0: see the section header.
    let min_sample = min(n.e, min(n.f, min(n.h, n.i)));
    let max_sample = max(n.e, max(n.f, max(n.h, n.i)));
    color = clamp(color, min_sample, max_sample);
    return color;
}

/// The reference vertex shaders' TEX0 scale (see the section header).
const SXBR_UV_SCALE: f32 = 1.0001;

/// Neighbourhood tap on the primary input (binding 0).
fn sxbr_tap_primary(uv: vec2<f32>, o: vec2<f32>) -> vec3<f32> {
    return textureSample(frame_texture, frame_sampler, uv * SXBR_UV_SCALE + o).rgb;
}

/// Neighbourhood tap on the secondary input (binding 2).
fn sxbr_tap_secondary(uv: vec2<f32>, o: vec2<f32>) -> vec3<f32> {
    return textureSample(secondary_texture, frame_sampler, uv * SXBR_UV_SCALE + o).rgb;
}

/// Pass 0: 256x240 frame -> 256x240 edge/weight-conditioned colours.
/// Normal weights: wp (2, 1, -1, 4, -1, 1), weight1 0.129633,
/// weight2 0.087534. Taps are the reference vertex offsets at 256x240.
@fragment
fn fs_super_xbr_pass0(in: VertexOutput) -> @location(0) vec4<f32> {
    let uv = in.uv;
    let dx = 1.0 / 256.0;
    let dy = 1.0 / 240.0;
    let n = SXbrNeigh(
        sxbr_tap_primary(uv, vec2<f32>(-dx, -dy)), sxbr_tap_primary(uv, vec2<f32>(2.0 * dx, -dy)), sxbr_tap_primary(uv, vec2<f32>(-dx, 2.0 * dy)), sxbr_tap_primary(uv, vec2<f32>(2.0 * dx, 2.0 * dy)),
        sxbr_tap_primary(uv, vec2<f32>(0.0, -dy)), sxbr_tap_primary(uv, vec2<f32>(dx, -dy)), sxbr_tap_primary(uv, vec2<f32>(-dx, 0.0)), sxbr_tap_primary(uv, vec2<f32>(0.0, 0.0)),
        sxbr_tap_primary(uv, vec2<f32>(dx, 0.0)), sxbr_tap_primary(uv, vec2<f32>(-dx, dy)), sxbr_tap_primary(uv, vec2<f32>(0.0, dy)), sxbr_tap_primary(uv, vec2<f32>(dx, dy)),
        sxbr_tap_primary(uv, vec2<f32>(2.0 * dx, 0.0)), sxbr_tap_primary(uv, vec2<f32>(2.0 * dx, dy)), sxbr_tap_primary(uv, vec2<f32>(0.0, 2.0 * dy)), sxbr_tap_primary(uv, vec2<f32>(dx, 2.0 * dy)),
    );
    let color = sxbr_core(n, 2.0, 1.0, -1.0, 4.0, -1.0, 1.0, 1.29633 / 10.0, 1.75068 / 10.0 / 2.0);
    return vec4<f32>(color, 1.0);
}

/// Pass 1: pass0 output (binding 0, 256x240) plus the original frame
/// (binding 2, 256x240) -> 512x480. Normal weights: wp (8, 0, 0, 0, 0, 0),
/// weight1 0.175068, weight2 0.0648165. The reference's wrong-grid skip
/// is kept verbatim: `fp = fract(uv * SourceSize)` picks Source vs
/// Original there, and the g1/g2 half-texel taps elsewhere.
@fragment
fn fs_super_xbr_pass1(in: VertexOutput) -> @location(0) vec4<f32> {
    let uv = in.uv;
    let fp = fract(uv * vec2<f32>(256.0, 240.0));
    let dir = fp - vec2<f32>(0.5, 0.5);
    if dir.x * dir.y > 0.0 {
        if fp.x > 0.5 {
            return textureSample(frame_texture, frame_sampler, uv * SXBR_UV_SCALE);
        }
        return textureSample(secondary_texture, frame_sampler, uv * SXBR_UV_SCALE);
    }
    let g1 = select(vec2<f32>(0.0, 0.5 / 240.0), vec2<f32>(0.5 / 256.0, 0.0), fp.x > 0.5);
    let g2 = select(vec2<f32>(0.5 / 256.0, 0.0), vec2<f32>(0.0, 0.5 / 240.0), fp.x > 0.5);
    let n = SXbrNeigh(
        sxbr_tap_secondary(uv, -3.0 * g1), sxbr_tap_primary(uv, -3.0 * g2), sxbr_tap_primary(uv, 3.0 * g2), sxbr_tap_secondary(uv, 3.0 * g1),
        sxbr_tap_primary(uv, -2.0 * g1 - g2), sxbr_tap_secondary(uv, -g1 - 2.0 * g2), sxbr_tap_primary(uv, -2.0 * g1 + g2), sxbr_tap_secondary(uv, -g1),
        sxbr_tap_primary(uv, -g2), sxbr_tap_secondary(uv, -g1 + 2.0 * g2), sxbr_tap_primary(uv, g2), sxbr_tap_secondary(uv, g1),
        sxbr_tap_secondary(uv, g1 - 2.0 * g2), sxbr_tap_primary(uv, 2.0 * g1 - g2), sxbr_tap_secondary(uv, g1 + 2.0 * g2), sxbr_tap_primary(uv, 2.0 * g1 + g2),
    );
    let color = sxbr_core(n, 8.0, 0.0, 0.0, 0.0, 0.0, 0.0, 1.75068 / 10.0, 1.29633 / 10.0 / 2.0);
    return vec4<f32>(color, 1.0);
}

/// Pass 2: pass1 output (binding 0, 512x480) -> 512x480 smoothing.
/// Normal weights: wp (1, 0, 2, 3, -2, 1), weight1 0.129633,
/// weight2 0.087534. Taps are the reference vertex offsets at 512x480
/// (E sits one texel up-left of the output pixel, as upstream).
@fragment
fn fs_super_xbr_pass2(in: VertexOutput) -> @location(0) vec4<f32> {
    let uv = in.uv;
    let dx = 1.0 / 512.0;
    let dy = 1.0 / 480.0;
    let n = SXbrNeigh(
        sxbr_tap_primary(uv, vec2<f32>(-2.0 * dx, -2.0 * dy)), sxbr_tap_primary(uv, vec2<f32>(dx, -2.0 * dy)), sxbr_tap_primary(uv, vec2<f32>(-2.0 * dx, dy)), sxbr_tap_primary(uv, vec2<f32>(dx, dy)),
        sxbr_tap_primary(uv, vec2<f32>(-dx, -2.0 * dy)), sxbr_tap_primary(uv, vec2<f32>(0.0, -2.0 * dy)), sxbr_tap_primary(uv, vec2<f32>(-2.0 * dx, -dy)), sxbr_tap_primary(uv, vec2<f32>(-dx, -dy)),
        sxbr_tap_primary(uv, vec2<f32>(0.0, -dy)), sxbr_tap_primary(uv, vec2<f32>(-2.0 * dx, 0.0)), sxbr_tap_primary(uv, vec2<f32>(-dx, 0.0)), sxbr_tap_primary(uv, vec2<f32>(0.0, 0.0)),
        sxbr_tap_primary(uv, vec2<f32>(dx, -dy)), sxbr_tap_primary(uv, vec2<f32>(dx, 0.0)), sxbr_tap_primary(uv, vec2<f32>(-dx, dy)), sxbr_tap_primary(uv, vec2<f32>(0.0, dy)),
    );
    let color = sxbr_core(n, 1.0, 0.0, 2.0, 3.0, -2.0, 1.0, 1.29633 / 10.0, 1.75068 / 10.0 / 2.0);
    return vec4<f32>(color, 1.0);
}

/// Chain final stage at display resolution: binding 0 is the plain frame,
/// binding 2 the last intermediate. Mixed by the N=2 fade, so fixed 1x is
/// exactly the plain frame and fractional Fit scales fade in.
fn super_xbr_final(in: VertexOutput) -> vec4<f32> {
    let plain = textureSample(frame_texture, frame_sampler, in.uv * SXBR_UV_SCALE);
    let chained = textureSample(secondary_texture, frame_sampler, in.uv * SXBR_UV_SCALE);
    let fade = virtual_grid_n(in.uv, 2.0).fade;
    return vec4<f32>(mix(plain.rgb, chained.rgb, fade), plain.a);
}

@fragment
fn fs_super_xbr_final(in: VertexOutput) -> @location(0) vec4<f32> {
    return super_xbr_final(in);
}

@fragment
fn fs_super_xbr_final_srgb(in: VertexOutput) -> @location(0) vec4<f32> {
    let c = super_xbr_final(in);
    return vec4<f32>(srgb_to_linear(c.rgb), c.a);
}

// ---- ScaleFX (five-pass chain, native 3x) ----
//
// Adapted from libretro/RetroArch `glsl-shaders` at commit
// 69d34290a8bb300764b7fcf4171c820874c6e09a
// (https://github.com/libretro/glsl-shaders), preset
// `scalefx/scalefx.glslp` and shaders `scalefx/shaders/scalefx-pass0.glsl`
// through `scalefx-pass4.glsl`. Licence: MIT-style (permissive) — each
// reference pass header reads "Copyright (c) 2016 Sp00kyFox" followed by
// the MIT permission text. The hybrid pass4 (Reverse-AA, `SFX_RAA`) is
// a different preset and is not used. Parameters are the reference
// defaults, fixed at compile time: SFX_CLR 0.5, SFX_SAA 1.0 (pass1),
// SFX_SCN 1.0 (pass3); the plain pass4 has no parameters.
//
// Chain shape (see `SCALEFX_CHAIN` in `frame_gpu.rs`): passes 0-3 run
// at the native 256x240 size; only the final stage (reference pass4)
// expands, to display resolution, where the Nx fade (N=3) mixes it
// with the plain frame. Passes 0-1 write Rgba16Float intermediates
// (the preset's float framebuffers); passes 2-3 write Rgba8Unorm.
// Binding roles differ per pass: pass2's primary is pass1 (strengths)
// and its secondary is pass0 (metrics); in the final stage binding 0
// is the plain frame and binding 2 the pass3 tags (the reference
// swaps these: its Source is the tags and its original-frame input
// supplies the selected neighbour colours).
//
// Neighbourhood layout (the reference comment diagram):
//   A B C
//   D E F
//   G H I
// Pass taps address texels by integer cell offset (the sampler is
// nearest and clamp-to-edge), so no GLSL textureOffset distinction
// survives the port.

/// Neighbourhood tap on the primary input (binding 0), at an integer
/// texel offset from `cell` in the 256x240 pass space.
fn sfx_tap_p(cell: vec2<f32>, off: vec2<f32>) -> vec4<f32> {
    return textureSample(frame_texture, frame_sampler, (cell + off + vec2<f32>(0.5)) / FRAME_PX);
}

/// Neighbourhood tap on the secondary input (binding 2).
fn sfx_tap_s(cell: vec2<f32>, off: vec2<f32>) -> vec4<f32> {
    return textureSample(secondary_texture, frame_sampler, (cell + off + vec2<f32>(0.5)) / FRAME_PX);
}

/// Redmean colour distance (reference pass0, compuphase metric).
fn sfx_dist(a: vec3<f32>, b: vec3<f32>) -> f32 {
    let r = 0.5 * (a.r + b.r);
    let d = a - b;
    let c = vec3<f32>(2.0 + r, 4.0, 3.0 - r);
    return sqrt(dot(c * d, d)) / 3.0;
}

/// Pass 0: frame -> metric distances dist(E,A/B/C/F) per pixel.
@fragment
fn fs_scalefx_pass0(in: VertexOutput) -> @location(0) vec4<f32> {
    let cell = floor(in.uv * FRAME_PX);
    let e = sfx_tap_p(cell, vec2<f32>(0.0, 0.0)).rgb;
    return vec4<f32>(
        sfx_dist(e, sfx_tap_p(cell, vec2<f32>(-1.0, -1.0)).rgb),
        sfx_dist(e, sfx_tap_p(cell, vec2<f32>(0.0, -1.0)).rgb),
        sfx_dist(e, sfx_tap_p(cell, vec2<f32>(1.0, -1.0)).rgb),
        sfx_dist(e, sfx_tap_p(cell, vec2<f32>(1.0, 0.0)).rgb),
    );
}

/// Pass 1 corner strength. SFX_SAA is 1.0, so the reference's
/// `(SFX_SAA == 1. || 2.*d < a.x + a.y)` guard is always true and the
/// strength is unconditional.
fn sfx_str(d: f32, a: vec2<f32>, b: vec2<f32>) -> f32 {
    let diff = a.x - a.y;
    let wght1 = max(0.5 - d, 0.0) / 0.5;
    let wght2 = clamp((1.0 - d) + select(-diff, diff, min(a.x, b.x) + a.x > min(a.y, b.y) + a.y), 0.0, 1.0);
    return wght1 * wght2 * (a.x * a.y);
}

/// Pass 1: pass0 metrics -> strengths of the four corner candidates
/// (x = top-left, y = top-right, z = bottom-right, w = bottom-left,
/// as in the reference's grid/pattern comment).
@fragment
fn fs_scalefx_pass1(in: VertexOutput) -> @location(0) vec4<f32> {
    let cell = floor(in.uv * FRAME_PX);
    let a = sfx_tap_p(cell, vec2<f32>(-1.0, -1.0));
    let b = sfx_tap_p(cell, vec2<f32>(0.0, -1.0));
    let d = sfx_tap_p(cell, vec2<f32>(-1.0, 0.0));
    let e = sfx_tap_p(cell, vec2<f32>(0.0, 0.0));
    let f = sfx_tap_p(cell, vec2<f32>(1.0, 0.0));
    let g = sfx_tap_p(cell, vec2<f32>(-1.0, 1.0));
    let h = sfx_tap_p(cell, vec2<f32>(0.0, 1.0));
    let i = sfx_tap_p(cell, vec2<f32>(1.0, 1.0));
    return vec4<f32>(
        sfx_str(d.z, vec2<f32>(d.w, e.y), vec2<f32>(a.w, d.y)),
        sfx_str(f.x, vec2<f32>(e.w, e.y), vec2<f32>(b.w, f.y)),
        sfx_str(h.z, vec2<f32>(e.w, h.y), vec2<f32>(h.w, i.y)),
        sfx_str(h.x, vec2<f32>(d.w, h.y), vec2<f32>(g.w, g.y)),
    );
}

// The reference pass2 comparison macros, translated literally:
// GLSL `step(edge, x)` and WGSL `step(y, x)` agree, so LE(x,y) is
// `x < y`, GE(x,y) is `y < x`, LEQ(x,y) is `x <= y`, GEQ(x,y) is
// `x >= y` — keep the literals, do not "fix" the naming.
fn sfx_le4(x: vec4<f32>, y: vec4<f32>) -> vec4<f32> { return vec4<f32>(1.0) - step(y, x); }
fn sfx_ge4(x: vec4<f32>, y: vec4<f32>) -> vec4<f32> { return vec4<f32>(1.0) - step(x, y); }
fn sfx_leq4(x: vec4<f32>, y: vec4<f32>) -> vec4<f32> { return step(x, y); }
fn sfx_ge1(x: f32, y: f32) -> f32 { return 1.0 - step(x, y); }

/// Corner dominance at a junction (reference `dom`).
fn sfx_dom(x: vec3<f32>, y: vec3<f32>, z: vec3<f32>, w: vec3<f32>) -> vec4<f32> {
    return 2.0 * vec4<f32>(x.y, y.y, z.y, w.y) - (vec4<f32>(x.x, y.x, z.x, w.x) + vec4<f32>(x.z, y.z, z.z, w.z));
}

/// Junction clearance gate (reference `clear`).
fn sfx_clear(crn: vec2<f32>, a: vec2<f32>, b: vec2<f32>) -> f32 {
    return select(0.0, 1.0, crn.x >= max(min(a.x, a.y), min(b.x, b.y)) && crn.y >= max(min(a.x, b.y), min(b.x, a.y)));
}

/// Pass 2: pass1 strengths (primary) + pass0 metrics (secondary) ->
/// packed flags `(res + 2*hori + 4*vert + 8*or) / 15`.
@fragment
fn fs_scalefx_pass2(in: VertexOutput) -> @location(0) vec4<f32> {
    let cell = floor(in.uv * FRAME_PX);
    // Strength data (primary = pass1 output).
    let a_s = sfx_tap_p(cell, vec2<f32>(-1.0, -1.0));
    let b_s = sfx_tap_p(cell, vec2<f32>(0.0, -1.0));
    let c_s = sfx_tap_p(cell, vec2<f32>(1.0, -1.0));
    let d_s = sfx_tap_p(cell, vec2<f32>(-1.0, 0.0));
    let e_s = sfx_tap_p(cell, vec2<f32>(0.0, 0.0));
    let f_s = sfx_tap_p(cell, vec2<f32>(1.0, 0.0));
    let g_s = sfx_tap_p(cell, vec2<f32>(-1.0, 1.0));
    let h_s = sfx_tap_p(cell, vec2<f32>(0.0, 1.0));
    let i_s = sfx_tap_p(cell, vec2<f32>(1.0, 1.0));
    // Metric data (secondary = pass0 output).
    let a = sfx_tap_s(cell, vec2<f32>(-1.0, -1.0));
    let b = sfx_tap_s(cell, vec2<f32>(0.0, -1.0));
    let d = sfx_tap_s(cell, vec2<f32>(-1.0, 0.0));
    let e = sfx_tap_s(cell, vec2<f32>(0.0, 0.0));
    let f = sfx_tap_s(cell, vec2<f32>(1.0, 0.0));
    let g = sfx_tap_s(cell, vec2<f32>(-1.0, 1.0));
    let h = sfx_tap_s(cell, vec2<f32>(0.0, 1.0));
    let i = sfx_tap_s(cell, vec2<f32>(1.0, 1.0));

    let jsx = vec4<f32>(a_s.z, b_s.w, e_s.x, d_s.y);
    let jdx = sfx_dom(a_s.yzw, b_s.zwx, e_s.wxy, d_s.xyz);
    let jsy = vec4<f32>(b_s.z, c_s.w, f_s.x, e_s.y);
    let jdy = sfx_dom(b_s.yzw, c_s.zwx, f_s.wxy, e_s.xyz);
    let jsz = vec4<f32>(e_s.z, f_s.w, i_s.x, h_s.y);
    let jdz = sfx_dom(e_s.yzw, f_s.zwx, i_s.wxy, h_s.xyz);
    let jsw = vec4<f32>(d_s.z, e_s.w, h_s.x, g_s.y);
    let jdw = sfx_dom(d_s.yzw, e_s.zwx, h_s.wxy, g_s.xyz);

    let zero4 = vec4<f32>(0.0);
    let jx = min(sfx_ge4(jdx, zero4) * (sfx_leq4(jdx.yzwx, zero4) * sfx_leq4(jdx.wxyz, zero4) + sfx_ge4(jdx + jdx.zwxy, jdx.yzwx + jdx.wxyz)), vec4<f32>(1.0));
    let jy = min(sfx_ge4(jdy, zero4) * (sfx_leq4(jdy.yzwx, zero4) * sfx_leq4(jdy.wxyz, zero4) + sfx_ge4(jdy + jdy.zwxy, jdy.yzwx + jdy.wxyz)), vec4<f32>(1.0));
    let jz = min(sfx_ge4(jdz, zero4) * (sfx_leq4(jdz.yzwx, zero4) * sfx_leq4(jdz.wxyz, zero4) + sfx_ge4(jdz + jdz.zwxy, jdz.yzwx + jdz.wxyz)), vec4<f32>(1.0));
    let jw = min(sfx_ge4(jdw, zero4) * (sfx_leq4(jdw.yzwx, zero4) * sfx_leq4(jdw.wxyz, zero4) + sfx_ge4(jdw + jdw.zwxy, jdw.yzwx + jdw.wxyz)), vec4<f32>(1.0));

    var res = vec4<f32>(0.0);
    res.x = min(jx.z + (1.0 - jx.y) * (1.0 - jx.w) * sfx_ge1(jsx.z, 0.0) * (jx.x + sfx_ge1(jsx.x + jsx.z, jsx.y + jsx.w)), 1.0);
    res.y = min(jy.w + (1.0 - jy.z) * (1.0 - jy.x) * sfx_ge1(jsy.w, 0.0) * (jy.y + sfx_ge1(jsy.y + jsy.w, jsy.x + jsy.z)), 1.0);
    res.z = min(jz.x + (1.0 - jz.w) * (1.0 - jz.y) * sfx_ge1(jsz.x, 0.0) * (jz.z + sfx_ge1(jsz.x + jsz.z, jsz.y + jsz.w)), 1.0);
    res.w = min(jw.y + (1.0 - jw.x) * (1.0 - jw.z) * sfx_ge1(jsw.y, 0.0) * (jw.w + sfx_ge1(jsw.y + jsw.w, jsw.x + jsw.z)), 1.0);
    // Single pixel & end of line detection.
    res = min(res * (vec4<f32>(jx.z, jy.w, jz.x, jw.y) + (vec4<f32>(1.0) - res.wxyz * res.yzwx)), vec4<f32>(1.0));

    var clr = vec4<f32>(0.0);
    clr.x = sfx_clear(vec2<f32>(d.z, e.x), vec2<f32>(d.w, e.y), vec2<f32>(a.w, d.y));
    clr.y = sfx_clear(vec2<f32>(f.x, e.z), vec2<f32>(e.w, e.y), vec2<f32>(b.w, f.y));
    clr.z = sfx_clear(vec2<f32>(h.z, i.x), vec2<f32>(e.w, h.y), vec2<f32>(h.w, i.y));
    clr.w = sfx_clear(vec2<f32>(h.x, g.z), vec2<f32>(d.w, h.y), vec2<f32>(g.w, g.y));
    let hh = vec4<f32>(min(d.w, a.w), min(e.w, b.w), min(e.w, h.w), min(d.w, g.w));
    let vv = vec4<f32>(min(e.y, d.y), min(e.y, f.y), min(h.y, i.y), min(h.y, g.y));
    let orv = sfx_ge4(hh + vec4<f32>(d.w, e.w, e.w, d.w), vv + vec4<f32>(e.y, e.y, h.y, h.y));
    let hori = sfx_le4(hh, vv) * clr;
    let vert = sfx_ge4(hh, vv) * clr;
    return (res + 2.0 * hori + 4.0 * vert + 8.0 * orv) / 15.0;
}

// Pass3 flag extraction (reference `loadCorn`/`loadHori`/`loadVert`/
// `loadOr`): each returns a 0/1 vec4 for one packed flag group. The
// GLSL `mod(x, 2.)` is `x - 2*floor(x/2)` for these non-negative x.
fn sfx_load_corn(x: vec4<f32>) -> vec4<f32> {
    let m = x * 15.0 + 0.5;
    return floor(m - 2.0 * floor(m / 2.0));
}
fn sfx_load_hori(x: vec4<f32>) -> vec4<f32> {
    let m = x * 7.5 + 0.25;
    return floor(m - 2.0 * floor(m / 2.0));
}
fn sfx_load_vert(x: vec4<f32>) -> vec4<f32> {
    let m = x * 3.75 + 0.125;
    return floor(m - 2.0 * floor(m / 2.0));
}
fn sfx_load_or(x: vec4<f32>) -> vec4<f32> {
    let m = x * 1.875 + 0.0625;
    return floor(m - 2.0 * floor(m / 2.0));
}

fn sfx_pick(cond: bool, val: f32, fallback: f32) -> f32 {
    return select(fallback, val, cond);
}

/// Pass 3: packed flags -> subpixel tags `(crn + 9*mid) / 80`, where
/// each corner/mid tag 0..8 selects the source pixel (0 = E itself,
/// 1 = D, 2 = D0, 3 = F, 4 = F0, 5 = B, 6 = B0, 7 = H, 8 = H0) the
/// final stage outputs for that subpixel. Flags are 0/1 floats, so
/// the reference `&&`/`||`/`!` chains become products/sums/targeted
/// comparisons; SFX_SCN is 1.0, which makes every lvl1 disjunction
/// `(... || SFX_SCN == 1.)` true, so lvl1* is just its corner flag.
@fragment
fn fs_scalefx_pass3(in: VertexOutput) -> @location(0) vec4<f32> {
    let cell = floor(in.uv * FRAME_PX);
    let e = sfx_tap_p(cell, vec2<f32>(0.0, 0.0));
    let d = sfx_tap_p(cell, vec2<f32>(-1.0, 0.0));
    let d0 = sfx_tap_p(cell, vec2<f32>(-2.0, 0.0));
    let d1 = sfx_tap_p(cell, vec2<f32>(-3.0, 0.0));
    let f = sfx_tap_p(cell, vec2<f32>(1.0, 0.0));
    let f0 = sfx_tap_p(cell, vec2<f32>(2.0, 0.0));
    let f1 = sfx_tap_p(cell, vec2<f32>(3.0, 0.0));
    let b = sfx_tap_p(cell, vec2<f32>(0.0, -1.0));
    let b0 = sfx_tap_p(cell, vec2<f32>(0.0, -2.0));
    let b1 = sfx_tap_p(cell, vec2<f32>(0.0, -3.0));
    let h = sfx_tap_p(cell, vec2<f32>(0.0, 1.0));
    let h0 = sfx_tap_p(cell, vec2<f32>(0.0, 2.0));
    let h1 = sfx_tap_p(cell, vec2<f32>(0.0, 3.0));

    let ec = sfx_load_corn(e); let eh = sfx_load_hori(e); let ev = sfx_load_vert(e); let eo = sfx_load_or(e);
    let dc = sfx_load_corn(d); let dh = sfx_load_hori(d); let do_ = sfx_load_or(d);
    let d0c = sfx_load_corn(d0); let d0h = sfx_load_hori(d0); let d1h = sfx_load_hori(d1);
    let fc = sfx_load_corn(f); let fh = sfx_load_hori(f); let fo = sfx_load_or(f);
    let f0c = sfx_load_corn(f0); let f0h = sfx_load_hori(f0); let f1h = sfx_load_hori(f1);
    let bc = sfx_load_corn(b); let bv = sfx_load_vert(b); let bo = sfx_load_or(b);
    let b0c = sfx_load_corn(b0); let b0v = sfx_load_vert(b0); let b1v = sfx_load_vert(b1);
    let hc = sfx_load_corn(h); let hv = sfx_load_vert(h); let ho = sfx_load_or(h);
    let h0c = sfx_load_corn(h0); let h0v = sfx_load_vert(h0); let h1v = sfx_load_vert(h1);

    // lvl1 corners (SFX_SCN == 1: see the section note above).
    let lvl1x = ec.x; let lvl1y = ec.y; let lvl1z = ec.z; let lvl1w = ec.w;
    // lvl2 mids.
    let lvl2x = vec2<f32>(ec.x * eh.y * dc.z, ec.y * eh.x * fc.w);
    let lvl2y = vec2<f32>(ec.y * ev.z * bc.w, ec.z * ev.y * hc.x);
    let lvl2z = vec2<f32>(ec.w * eh.z * dc.y, ec.z * eh.w * fc.x);
    let lvl2w = vec2<f32>(ec.x * ev.w * bc.z, ec.w * ev.x * hc.y);
    // lvl3 corners.
    let lvl3x = vec2<f32>(lvl2x.y * dh.y * dh.x * fh.z, lvl2w.y * bv.w * bv.x * hv.z);
    let lvl3y = vec2<f32>(lvl2x.x * fh.x * fh.y * dh.w, lvl2y.y * bv.z * bv.y * hv.w);
    let lvl3z = vec2<f32>(lvl2z.x * fh.w * fh.z * dh.x, lvl2y.x * hv.y * hv.z * bv.x);
    let lvl3w = vec2<f32>(lvl2z.y * dh.z * dh.w * fh.y, lvl2w.x * hv.x * hv.w * bv.y);
    // lvl4 corners.
    let lvl4x = vec2<f32>(dc.x * dh.y * eh.x * eh.y * fh.x * fh.y * d0c.z * d0h.w, bc.x * bv.w * ev.x * ev.w * hv.x * hv.w * b0c.z * b0v.y);
    let lvl4y = vec2<f32>(fc.y * fh.x * eh.y * eh.x * dh.y * dh.x * f0c.w * f0h.z, bc.y * bv.z * ev.y * ev.z * hv.y * hv.z * b0c.w * b0v.x);
    let lvl4z = vec2<f32>(fc.z * fh.w * eh.z * eh.w * dh.z * dh.w * f0c.x * f0h.y, hc.z * hv.y * ev.z * ev.y * bv.z * bv.y * h0c.x * h0v.w);
    let lvl4w = vec2<f32>(dc.w * dh.z * eh.w * eh.z * fh.w * fh.z * d0c.y * d0h.x, hc.w * hv.x * ev.w * ev.x * bv.w * bv.x * h0c.y * h0v.z);
    // lvl5 mids.
    let lvl5x = vec2<f32>(lvl4x.x * f0h.x * f0h.y * d1h.z * d1h.w, lvl4y.x * d0h.y * d0h.x * f1h.w * f1h.z);
    let lvl5y = vec2<f32>(lvl4y.y * h0v.y * h0v.z * b1v.w * b1v.x, lvl4z.y * b0v.z * b0v.y * h1v.x * h1v.w);
    let lvl5z = vec2<f32>(lvl4w.x * f0h.w * f0h.z * d1h.y * d1h.x, lvl4z.x * d0h.z * d0h.w * f1h.x * f1h.y);
    let lvl5w = vec2<f32>(lvl4x.y * h0v.x * h0v.w * b1v.z * b1v.y, lvl4w.y * b0v.w * b0v.x * h1v.y * h1v.z);
    // lvl6 corners.
    let lvl6x = vec2<f32>(lvl5x.y * d1h.y * d1h.x, lvl5w.y * b1v.w * b1v.x);
    let lvl6y = vec2<f32>(lvl5x.x * f1h.x * f1h.y, lvl5y.y * b1v.z * b1v.y);
    let lvl6z = vec2<f32>(lvl5z.x * f1h.w * f1h.z, lvl5y.x * h1v.y * h1v.z);
    let lvl6w = vec2<f32>(lvl5z.y * d1h.z * d1h.w, lvl5w.x * h1v.x * h1v.w);

    // Corner tags: the reference ternary cascades, applied in
    // reverse priority order (later picks win).
    var crn_x = sfx_pick(lvl6x.y > 0.5, 8.0, 0.0);
    crn_x = sfx_pick(lvl6x.x > 0.5, 4.0, crn_x);
    crn_x = sfx_pick(lvl4x.y > 0.5, 6.0, crn_x);
    crn_x = sfx_pick(lvl4x.x > 0.5, 2.0, crn_x);
    crn_x = sfx_pick(lvl3x.y > 0.5, 7.0, crn_x);
    crn_x = sfx_pick(lvl3x.x > 0.5, 3.0, crn_x);
    crn_x = sfx_pick(lvl1x > 0.5 || (lvl3x.y > 0.5 && eo.w < 0.5) || (lvl4x.y > 0.5 && bo.x < 0.5) || (lvl6x.y > 0.5 && ho.w < 0.5), 1.0, crn_x);
    crn_x = sfx_pick((lvl1x > 0.5 && eo.x > 0.5) || (lvl3x.x > 0.5 && eo.y > 0.5) || (lvl4x.x > 0.5 && do_.x > 0.5) || (lvl6x.x > 0.5 && fo.y > 0.5), 5.0, crn_x);

    var crn_y = sfx_pick(lvl6y.y > 0.5, 8.0, 0.0);
    crn_y = sfx_pick(lvl6y.x > 0.5, 2.0, crn_y);
    crn_y = sfx_pick(lvl4y.y > 0.5, 6.0, crn_y);
    crn_y = sfx_pick(lvl4y.x > 0.5, 4.0, crn_y);
    crn_y = sfx_pick(lvl3y.y > 0.5, 7.0, crn_y);
    crn_y = sfx_pick(lvl3y.x > 0.5, 1.0, crn_y);
    crn_y = sfx_pick(lvl1y > 0.5 || (lvl3y.y > 0.5 && eo.z < 0.5) || (lvl4y.y > 0.5 && bo.y < 0.5) || (lvl6y.y > 0.5 && ho.z < 0.5), 3.0, crn_y);
    crn_y = sfx_pick((lvl1y > 0.5 && eo.y > 0.5) || (lvl3y.x > 0.5 && eo.x > 0.5) || (lvl4y.x > 0.5 && fo.y > 0.5) || (lvl6y.x > 0.5 && do_.x > 0.5), 5.0, crn_y);

    var crn_z = sfx_pick(lvl6z.y > 0.5, 6.0, 0.0);
    crn_z = sfx_pick(lvl6z.x > 0.5, 2.0, crn_z);
    crn_z = sfx_pick(lvl4z.y > 0.5, 8.0, crn_z);
    crn_z = sfx_pick(lvl4z.x > 0.5, 4.0, crn_z);
    crn_z = sfx_pick(lvl3z.y > 0.5, 5.0, crn_z);
    crn_z = sfx_pick(lvl3z.x > 0.5, 1.0, crn_z);
    crn_z = sfx_pick(lvl1z > 0.5 || (lvl3z.y > 0.5 && eo.y < 0.5) || (lvl4z.y > 0.5 && ho.z < 0.5) || (lvl6z.y > 0.5 && bo.y < 0.5), 3.0, crn_z);
    crn_z = sfx_pick((lvl1z > 0.5 && eo.z > 0.5) || (lvl3z.x > 0.5 && eo.w > 0.5) || (lvl4z.x > 0.5 && fo.z > 0.5) || (lvl6z.x > 0.5 && do_.w > 0.5), 7.0, crn_z);

    var crn_w = sfx_pick(lvl6w.y > 0.5, 6.0, 0.0);
    crn_w = sfx_pick(lvl6w.x > 0.5, 4.0, crn_w);
    crn_w = sfx_pick(lvl4w.y > 0.5, 8.0, crn_w);
    crn_w = sfx_pick(lvl4w.x > 0.5, 2.0, crn_w);
    crn_w = sfx_pick(lvl3w.y > 0.5, 5.0, crn_w);
    crn_w = sfx_pick(lvl3w.x > 0.5, 3.0, crn_w);
    crn_w = sfx_pick(lvl1w > 0.5 || (lvl3w.y > 0.5 && eo.x < 0.5) || (lvl4w.y > 0.5 && ho.w < 0.5) || (lvl6w.y > 0.5 && bo.x < 0.5), 1.0, crn_w);
    crn_w = sfx_pick((lvl1w > 0.5 && eo.w > 0.5) || (lvl3w.x > 0.5 && eo.z > 0.5) || (lvl4w.x > 0.5 && do_.w > 0.5) || (lvl6w.x > 0.5 && fo.z > 0.5), 7.0, crn_w);

    // Mid tags, lowest priority special cases first.
    var mid_x = 0.0;
    if (ec.x > 0.5 && dc.z > 0.5 && ec.y > 0.5 && fc.w > 0.5) {
        if (eo.x > 0.5) { mid_x = select(3.0, 5.0, eo.y > 0.5); } else { mid_x = 1.0; }
    }
    mid_x = sfx_pick(lvl5x.y > 0.5, 4.0, mid_x);
    mid_x = sfx_pick(lvl5x.x > 0.5, 2.0, mid_x);
    mid_x = sfx_pick(lvl2x.y > 0.5, 3.0, mid_x);
    mid_x = sfx_pick(lvl2x.x > 0.5, 1.0, mid_x);
    mid_x = sfx_pick((lvl2x.x > 0.5 && eo.x > 0.5) || (lvl2x.y > 0.5 && eo.y > 0.5) || (lvl5x.x > 0.5 && do_.x > 0.5) || (lvl5x.y > 0.5 && fo.y > 0.5), 5.0, mid_x);

    var mid_y = 0.0;
    if (ec.y > 0.5 && bc.w > 0.5 && ec.z > 0.5 && hc.x > 0.5) {
        if (eo.y < 0.5) { mid_y = select(7.0, 3.0, eo.z < 0.5); } else { mid_y = 5.0; }
    }
    mid_y = sfx_pick(lvl5y.y > 0.5, 8.0, mid_y);
    mid_y = sfx_pick(lvl5y.x > 0.5, 6.0, mid_y);
    mid_y = sfx_pick(lvl2y.y > 0.5, 7.0, mid_y);
    mid_y = sfx_pick(lvl2y.x > 0.5, 5.0, mid_y);
    mid_y = sfx_pick((lvl2y.x > 0.5 && eo.y < 0.5) || (lvl2y.y > 0.5 && eo.z < 0.5) || (lvl5y.x > 0.5 && bo.y < 0.5) || (lvl5y.y > 0.5 && ho.z < 0.5), 3.0, mid_y);

    var mid_z = 0.0;
    if (ec.z > 0.5 && fc.x > 0.5 && ec.w > 0.5 && dc.y > 0.5) {
        if (eo.z > 0.5) { mid_z = select(1.0, 7.0, eo.w > 0.5); } else { mid_z = 3.0; }
    }
    mid_z = sfx_pick(lvl5z.y > 0.5, 4.0, mid_z);
    mid_z = sfx_pick(lvl5z.x > 0.5, 2.0, mid_z);
    mid_z = sfx_pick(lvl2z.y > 0.5, 3.0, mid_z);
    mid_z = sfx_pick(lvl2z.x > 0.5, 1.0, mid_z);
    mid_z = sfx_pick((lvl2z.x > 0.5 && eo.w > 0.5) || (lvl2z.y > 0.5 && eo.z > 0.5) || (lvl5z.x > 0.5 && do_.w > 0.5) || (lvl5z.y > 0.5 && fo.z > 0.5), 7.0, mid_z);

    var mid_w = 0.0;
    if (ec.w > 0.5 && hc.y > 0.5 && ec.x > 0.5 && bc.z > 0.5) {
        if (eo.w < 0.5) { mid_w = select(5.0, 1.0, eo.x < 0.5); } else { mid_w = 7.0; }
    }
    mid_w = sfx_pick(lvl5w.y > 0.5, 8.0, mid_w);
    mid_w = sfx_pick(lvl5w.x > 0.5, 6.0, mid_w);
    mid_w = sfx_pick(lvl2w.y > 0.5, 7.0, mid_w);
    mid_w = sfx_pick(lvl2w.x > 0.5, 5.0, mid_w);
    mid_w = sfx_pick((lvl2w.x > 0.5 && eo.x < 0.5) || (lvl2w.y > 0.5 && eo.w < 0.5) || (lvl5w.x > 0.5 && bo.x < 0.5) || (lvl5w.y > 0.5 && ho.w < 0.5), 1.0, mid_w);

    let crn = vec4<f32>(crn_x, crn_y, crn_z, crn_w);
    let mid = vec4<f32>(mid_x, mid_y, mid_z, mid_w);
    return (crn + 9.0 * mid) / 80.0;
}

/// Final-stage tag extraction (reference pass4 `loadCrn`/`loadMid`).
fn sfx_load_crn(x: vec4<f32>) -> vec4<f32> {
    let m = x * 80.0 + 0.5;
    return floor(m - 9.0 * floor(m / 9.0));
}
fn sfx_load_mid(x: vec4<f32>) -> vec4<f32> {
    let m = x * 8.888888 + 0.055555;
    return floor(m - 9.0 * floor(m / 9.0));
}

/// Chain final stage (reference pass4) at display resolution:
/// binding 0 is the plain frame, binding 2 the pass3 tags. The tag
/// for this fragment's 3x subpixel selects a neighbour texel of the
/// plain frame (0 = own cell). Mixed by the N=3 fade, so fixed 1x is
/// exactly the plain frame and fractional Fit scales fade in.
fn scalefx_final(in: VertexOutput) -> vec4<f32> {
    let grid = virtual_grid_n(in.uv, 3.0);
    let plain = nes_texel(grid.cell);
    let tags = textureSample(secondary_texture, frame_sampler, (grid.cell + vec2<f32>(0.5)) / FRAME_PX);
    let crn = sfx_load_crn(tags);
    let mid = sfx_load_mid(tags);
    var sp = 0.0;
    if (grid.sub.y < 0.5) {
        if (grid.sub.x < 0.5) { sp = crn.x; } else if (grid.sub.x < 1.5) { sp = mid.x; } else { sp = crn.y; }
    } else if (grid.sub.y < 1.5) {
        if (grid.sub.x < 0.5) { sp = mid.w; } else if (grid.sub.x > 1.5) { sp = mid.y; }
    } else {
        if (grid.sub.x < 0.5) { sp = crn.w; } else if (grid.sub.x < 1.5) { sp = mid.z; } else { sp = crn.z; }
    }
    var off = vec2<f32>(0.0, 0.0);
    if (sp == 1.0) { off = vec2<f32>(-1.0, 0.0); }
    else if (sp == 2.0) { off = vec2<f32>(-2.0, 0.0); }
    else if (sp == 3.0) { off = vec2<f32>(1.0, 0.0); }
    else if (sp == 4.0) { off = vec2<f32>(2.0, 0.0); }
    else if (sp == 5.0) { off = vec2<f32>(0.0, -1.0); }
    else if (sp == 6.0) { off = vec2<f32>(0.0, -2.0); }
    else if (sp == 7.0) { off = vec2<f32>(0.0, 1.0); }
    else if (sp == 8.0) { off = vec2<f32>(0.0, 2.0); }
    let col = nes_texel(grid.cell + off);
    return vec4<f32>(mix(plain, col, grid.fade), 1.0);
}

@fragment
fn fs_scalefx_final(in: VertexOutput) -> @location(0) vec4<f32> {
    return scalefx_final(in);
}

@fragment
fn fs_scalefx_final_srgb(in: VertexOutput) -> @location(0) vec4<f32> {
    let c = scalefx_final(in);
    return vec4<f32>(srgb_to_linear(c.rgb), c.a);
}

// ---- xBR-Hybrid (multi-pass render-target chain, native 2x) ----
//
// Adapted from libretro/glsl-shaders `xbr/shaders/xbr-hybrid/
// 2xbr-hybrid-v5-gamma.glsl` ("Hyllian's 2xBR v3.8c+ReverseAA (squared)
// Shader", Hyllian/Jararaca 2011/2012, plus its ReverseAA part by
// Christoph Feck 2012) at commit
// 69d34290a8bb300764b7fcf4171c820874c6e09a
// (https://github.com/libretro/glsl-shaders).
// Licence: the xBR part is GPL-2.0-or-later ("version 2 ... or (at your
// option) any later version" in the file header); the ReverseAA part is
// BSD-3-Clause (full text in the reference file). GPL-2.0-or-later is
// combinable into this GPL-3.0-or-later crate -- the same basis the 2xSaI
// adaptation already rests on -- so the filter passes ADR 0053's gate as
// documented in ADR 0058.
//
// Preset resolution: `xbr/xbr-hybrid.glslp` applies this one shader twice
// with source-relative scale 2.0, then a stock display blit. Source-
// relative means relative to the original frame, so the second
// application does not compound to 4x: pass0 256x240 -> 512x480, pass1
// 512x480 -> 512x480 (its taps are texels of the 512 intermediate). Our
// chain is those two applications; the display-resolution final stage
// below replaces stock. The reference has no `#pragma parameter`:
// all constants are in-shader and ported verbatim. The reference vertex
// shader scales TEX0 by 1.0004, and the taps and `fp` below use that
// scaled coordinate (cf. Super xBR's 1.0001 above).
//
// Gamma decision (#390): the reference wraps its final blend in
// GAMMA_IN (`pow(c, 2.4)`) / GAMMA_OUT (`pow(c, 1/2.2)`), once per
// application, and the pinned `xbr-hybrid.glslp` (`shaders = 3`, shader0
// and shader1 both this file, shader2 the stock blit) applies it exactly
// twice. That wrap is stripped to identity here (only the clamp remains):
// on a flat colour one application maps `c` to `c^(2.4/2.2)`, two to
// `c^((2.4/2.2)^2)` (approx. `c^1.19`; verified (128, 64, 200) ->
// (112, 49, 191)), so restoring it under the house encoding -- `Rgba8Unorm`
// intermediates and a plain gamma-encoded frame mixed by the final stage,
// decoded once by its `_srgb` twin -- would darken every flat area and
// make the chain output's encoding differ from the plain frame it mixes
// with, which no other Video Filter does. See ADR 0058's proof. The house
// pipeline keeps the frame gamma-encoded until the final `_srgb` twin
// decodes -- as the xBR-lv3 and Super xBR cores do -- and the ReverseAA
// math itself runs on the encoded samples in the reference, before its
// gamma wrap, so stripping changes only the blend's colour space. The
// 2.4/2.2 mismatch is not identity on flat areas (each application maps
// `c` to `c^(2.4/2.2)` when no quadrant fires), and the preset applies
// the shader twice: an independent Python port of the reference maps
// the flat colour (128, 64, 200) to (112, 49, 191) over the two passes,
// while every other filter leaves flat areas exact. Blending in the
// encoded space matches the house xBR-lv3 core instead. See ADR 0058.
//
// Neighbourhood layout (the reference comment diagram):
//      A1 B1 C1
//  A0  A  B  C  C4
//  D0  D  E  F  F4
//  G0  G  H  I  I4
//      G5 H5 I5

const XBRH_EQ_THRESHOLD: f32 = 15.0;
const XBRH_EQ2_THRESHOLD: f32 = 2.0;
const XBRH_EQ3_THRESHOLD: f32 = 5.0;
const XBRH_COEF: f32 = 2.0;
const XBRH_DELTA: vec4<f32> = vec4<f32>(0.5);
const XBRH_SHARPNESS: f32 = 0.65;

/// The reference vertex shader's TEX0 scale.
const XBRH_UV_SCALE: f32 = 1.0004;

fn xbrh_eq(a: vec4<f32>, b: vec4<f32>) -> vec4<bool> {
    return xbr_df(a, b) < vec4<f32>(XBRH_EQ_THRESHOLD);
}

fn xbrh_eq2(a: vec4<f32>, b: vec4<f32>) -> vec4<bool> {
    return xbr_df(a, b) < vec4<f32>(XBRH_EQ2_THRESHOLD);
}

fn xbrh_eq3(a: vec4<f32>, b: vec4<f32>) -> vec4<bool> {
    return xbr_df(a, b) < vec4<f32>(XBRH_EQ3_THRESHOLD);
}

struct XbrHybridNeigh {
    a1: vec3<f32>,
    b1: vec3<f32>,
    c1: vec3<f32>,
    a: vec3<f32>,
    b: vec3<f32>,
    c: vec3<f32>,
    d: vec3<f32>,
    e: vec3<f32>,
    f: vec3<f32>,
    g: vec3<f32>,
    h: vec3<f32>,
    i: vec3<f32>,
    g5: vec3<f32>,
    h5: vec3<f32>,
    i5: vec3<f32>,
    a0: vec3<f32>,
    d0: vec3<f32>,
    g0: vec3<f32>,
    c4: vec3<f32>,
    f4: vec3<f32>,
    i4: vec3<f32>,
}

/// One ReverseAA stage from the reference: `t` is clamped by the
/// sharpness-scaled neighbouring deltas and by `s`'s distance to the
/// nearest rail, then applied along the axis `fp_comp` selects (the
/// vertical stage uses `fp.y`, the horizontal `fp.x`).
fn xbrh_reverse_aa(
    s_in: vec3<f32>,
    n1: vec3<f32>,
    n2: vec3<f32>,
    n3: vec3<f32>,
    n4: vec3<f32>,
    fp_comp: f32,
) -> vec3<f32> {
    let aa = n2 - n1;
    let bb = s_in - n2;
    let cc = n3 - s_in;
    let dd = n4 - n3;
    var t = (7.0 * (bb + cc) - 3.0 * (aa + dd)) / 16.0;
    var m = select(2.0 * (vec3<f32>(1.0) - s_in), 2.0 * s_in, s_in < vec3<f32>(0.5));
    m = min(m, XBRH_SHARPNESS * abs(bb));
    m = min(m, XBRH_SHARPNESS * abs(cc));
    t = clamp(t, -m, m);
    return (2.0 * fp_comp - 1.0) * t + s_in;
}

/// The shared xBR-Hybrid core: Hyllian's 2xBR v3.8c quadrant rules plus
/// the ReverseAA result `s0`. `fp` is the continuous position inside
/// the source texel (the chain passes are not on a virtual grid, so
/// pass1's `fp` sits near each 512 texel's centre). The quadrant
/// priority x > y > z > w and the `yes`/`s0` selection are the
/// reference's, verbatim (no gamma wrap; see the section header).
fn xbr_hybrid_core(n: XbrHybridNeigh, fp: vec2<f32>) -> vec3<f32> {
    let bv = xbr_yvec(n.b, n.d, n.h, n.f);
    let cv = xbr_yvec(n.c, n.a, n.g, n.i);
    let ev = xbr_yvec(n.e, n.e, n.e, n.e);
    let dv = bv.yzwx;
    let fv = bv.wxyz;
    let gv = cv.zwxy;
    let hv = bv.zwxy;
    let iv = cv.wxyz;

    let i4v = xbr_yvec(n.i4, n.c1, n.a0, n.g5);
    let i5v = xbr_yvec(n.i5, n.c4, n.a1, n.g0);
    let h5v = xbr_yvec(n.h5, n.f4, n.b1, n.d0);
    let f4v = h5v.yzwx;

    let ao = vec4<f32>(1.0, -1.0, -1.0, 1.0);
    let bo = vec4<f32>(1.0, 1.0, -1.0, -1.0);
    let co = vec4<f32>(1.5, 0.5, -0.5, 0.5);
    let ax = vec4<f32>(1.0, -1.0, -1.0, 1.0);
    let bx = vec4<f32>(0.5, 2.0, -0.5, -2.0);
    let cx = vec4<f32>(1.0, 1.0, -0.5, 0.0);
    let ay = vec4<f32>(1.0, -1.0, -1.0, 1.0);
    let by = vec4<f32>(2.0, 0.5, -2.0, -0.5);
    let cy = vec4<f32>(2.0, 0.0, -1.0, 0.5);

    let fx = ao * fp.y + bo * fp.x;
    let fx_left = ax * fp.y + bx * fp.x;
    let fx_up = ay * fp.y + by * fp.x;

    let block1 = xbr_and(xbr_not(xbrh_eq(hv, h5v)), xbr_not(xbrh_eq(hv, i5v)));
    let block2 = xbr_and(xbr_not(xbrh_eq(fv, f4v)), xbr_not(xbrh_eq(fv, i4v)));
    let block3 = xbr_and(xbr_not(xbrh_eq(hv, dv)), xbr_not(xbrh_eq(hv, gv)));
    let block4 = xbr_and(xbr_not(xbrh_eq(fv, bv)), xbr_not(xbrh_eq(fv, cv)));
    let block5 = xbr_and(xbrh_eq(ev, iv), xbr_or(block2, block1));
    let block_comp = xbr_or(
        block4,
        xbr_or(block3, xbr_or(block5, xbr_or(xbrh_eq(ev, gv), xbrh_eq(ev, cv)))),
    );

    let interp_restriction_lv1 = xbr_and(xbr_and(ev != fv, ev != hv), block_comp);
    let interp_restriction_lv2_left = xbr_and(ev != gv, dv != gv);
    let interp_restriction_lv2_up = xbr_and(ev != cv, bv != cv);

    let fx45 = smoothstep(co - XBRH_DELTA, co + XBRH_DELTA, fx);
    let fx30 = smoothstep(cx - XBRH_DELTA, cx + XBRH_DELTA, fx_left);
    let fx60 = smoothstep(cy - XBRH_DELTA, cy + XBRH_DELTA, fx_up);

    let edr = xbr_and(
        xbr_weighted_distance(ev, cv, gv, iv, h5v, f4v, hv, fv) + vec4<f32>(3.5)
            < xbr_weighted_distance(hv, dv, i5v, fv, i4v, bv, ev, iv),
        interp_restriction_lv1,
    );
    let edr_left = xbr_and(
        XBRH_COEF * xbr_df(fv, gv) <= xbr_df(hv, cv),
        interp_restriction_lv2_left,
    );
    let edr_up = xbr_and(
        xbr_df(fv, gv) >= XBRH_COEF * xbr_df(hv, cv),
        interp_restriction_lv2_up,
    );

    let zero = vec4<f32>(0.0);
    let nc45 = xbr_and(edr, fx45 != zero);
    let nc30 = xbr_and(edr, xbr_and(edr_left, fx30 != zero));
    let nc60 = xbr_and(edr, xbr_and(edr_up, fx60 != zero));

    let px = xbr_df(ev, fv) <= xbr_df(ev, hv);

    // ReverseAA: vertical stage (B1..H5 through E along fp.y), then the
    // horizontal stage on its result (D0..F4 along fp.x).
    let s1 = xbrh_reverse_aa(n.e, n.b1, n.b, n.h, n.h5, fp.y);
    let s0 = xbrh_reverse_aa(s1, n.d0, n.d, n.f, n.f4, fp.x);

    let nc = vec4<bool>(
        nc30.x || nc60.x || nc45.x,
        nc30.y || nc60.y || nc45.y,
        nc30.z || nc60.z || nc45.z,
        nc30.w || nc60.w || nc45.w,
    );

    let r1 = select(ev, fv, edr);
    let yeseq3 = all(xbrh_eq3(r1, ev));

    var res = n.e;
    if yeseq3 {
        res = s0;
    }
    var pix = res;

    // `mix(f, h, px)` in the reference: component picks h where px holds.
    let yes = xbr_and(vec4<bool>(yeseq3), xbrh_eq2(ev, select(fv, hv, px)));

    let final45 = select(zero, fx45, nc45);
    let final30 = select(zero, fx30, nc30);
    let final60 = select(zero, fx60, nc60);
    let maximo = max(max(final30, final60), final45);

    var blend = 0.0;
    if nc.x {
        pix = select(n.h, n.f, px.x);
        blend = maximo.x;
        if yes.x {
            pix = s0;
            res = s0;
        } else {
            res = n.e;
        }
    } else if nc.y {
        pix = select(n.f, n.b, px.y);
        blend = maximo.y;
        if yes.y {
            pix = s0;
            res = s0;
        } else {
            res = n.e;
        }
    } else if nc.z {
        pix = select(n.b, n.d, px.z);
        blend = maximo.z;
        if yes.z {
            pix = s0;
            res = s0;
        } else {
            res = n.e;
        }
    } else if nc.w {
        pix = select(n.d, n.h, px.w);
        blend = maximo.w;
        if yes.w {
            pix = s0;
            res = s0;
        } else {
            res = n.e;
        }
    }

    return clamp(mix(res, pix, blend), vec3<f32>(0.0), vec3<f32>(1.0));
}

/// Neighbourhood tap on the primary input (binding 0), at an already
/// UV-scaled coordinate.
fn xbrh_tap(uv: vec2<f32>, o: vec2<f32>) -> vec3<f32> {
    return textureSample(frame_texture, frame_sampler, uv + o).rgb;
}

/// One application of the hybrid shader over `src`-sized input texels:
/// `fp` and the taps follow the reference vertex offsets at that size.
fn xbr_hybrid_at(in: VertexOutput, src: vec2<f32>) -> vec3<f32> {
    let uv = in.uv * XBRH_UV_SCALE;
    let fp = fract(uv * src);
    let dx = 1.0 / src.x;
    let dy = 1.0 / src.y;
    let n = XbrHybridNeigh(
        xbrh_tap(uv, vec2<f32>(-dx, -2.0 * dy)), xbrh_tap(uv, vec2<f32>(0.0, -2.0 * dy)), xbrh_tap(uv, vec2<f32>(dx, -2.0 * dy)),
        xbrh_tap(uv, vec2<f32>(-dx, -dy)), xbrh_tap(uv, vec2<f32>(0.0, -dy)), xbrh_tap(uv, vec2<f32>(dx, -dy)),
        xbrh_tap(uv, vec2<f32>(-dx, 0.0)), xbrh_tap(uv, vec2<f32>(0.0, 0.0)), xbrh_tap(uv, vec2<f32>(dx, 0.0)),
        xbrh_tap(uv, vec2<f32>(-dx, dy)), xbrh_tap(uv, vec2<f32>(0.0, dy)), xbrh_tap(uv, vec2<f32>(dx, dy)),
        xbrh_tap(uv, vec2<f32>(-dx, 2.0 * dy)), xbrh_tap(uv, vec2<f32>(0.0, 2.0 * dy)), xbrh_tap(uv, vec2<f32>(dx, 2.0 * dy)),
        xbrh_tap(uv, vec2<f32>(-2.0 * dx, -dy)), xbrh_tap(uv, vec2<f32>(-2.0 * dx, 0.0)), xbrh_tap(uv, vec2<f32>(-2.0 * dx, dy)),
        xbrh_tap(uv, vec2<f32>(2.0 * dx, -dy)), xbrh_tap(uv, vec2<f32>(2.0 * dx, 0.0)), xbrh_tap(uv, vec2<f32>(2.0 * dx, dy)),
    );
    return xbr_hybrid_core(n, fp);
}

/// Pass 0: 256x240 frame -> 512x480.
@fragment
fn fs_xbr_hybrid_pass0(in: VertexOutput) -> @location(0) vec4<f32> {
    return vec4<f32>(xbr_hybrid_at(in, vec2<f32>(256.0, 240.0)), 1.0);
}

/// Pass 1: pass0 output (binding 0, 512x480) -> 512x480 (source-relative
/// 2x: the second application runs at the intermediate's texel size).
@fragment
fn fs_xbr_hybrid_pass1(in: VertexOutput) -> @location(0) vec4<f32> {
    return vec4<f32>(xbr_hybrid_at(in, vec2<f32>(512.0, 480.0)), 1.0);
}

/// Chain final stage at display resolution: binding 0 is the plain frame,
/// binding 2 the last intermediate. Mixed by the N=2 fade, so fixed 1x is
/// exactly the plain frame and fractional Fit scales fade in. Sampled at
/// the reference 1.0004 UV scale (see Super xBR's final-stage note).
fn xbr_hybrid_final(in: VertexOutput) -> vec4<f32> {
    let plain = textureSample(frame_texture, frame_sampler, in.uv * XBRH_UV_SCALE);
    let chained = textureSample(secondary_texture, frame_sampler, in.uv * XBRH_UV_SCALE);
    let fade = virtual_grid_n(in.uv, 2.0).fade;
    return vec4<f32>(mix(plain.rgb, chained.rgb, fade), plain.a);
}

@fragment
fn fs_xbr_hybrid_final(in: VertexOutput) -> @location(0) vec4<f32> {
    return xbr_hybrid_final(in);
}

@fragment
fn fs_xbr_hybrid_final_srgb(in: VertexOutput) -> @location(0) vec4<f32> {
    let c = xbr_hybrid_final(in);
    return vec4<f32>(srgb_to_linear(c.rgb), c.a);
}
