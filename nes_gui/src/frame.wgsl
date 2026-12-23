// Frame presentation into the callback's viewport: a passthrough blit, plus
// the Video Filter catalog (scanlines, CRT-lite, CRT-arcade, LCD grid and the
// pixel-art upscalers, starting with Scale2x).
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

/// The canonical 2x virtual grid for one fragment, shared by every upscaler.
///
/// An upscaler is evaluated as if the NES frame had been doubled to 512x480:
/// each source pixel becomes a 2x2 block whose four outputs may differ. At
/// display scales above 2x the chosen 2x output is simply magnified by the
/// same nearest lookup, so one grid serves every scale.
struct VirtualGrid {
    /// The NES source pixel under this fragment.
    cell: vec2<f32>,
    /// Which 2x2 output pixel inside `cell`: each axis is 0 or 1.
    sub: vec2<f32>,
    /// Upscaler weight: 0 at one device pixel per NES pixel, 1 at two or
    /// more. It fades the algorithm in as NES pixels grow, so a fixed 1x
    /// window shows exactly the nearest frame and a fractional Fit scale
    /// blends between the two instead of shimmering.
    fade: f32,
};

fn virtual_grid(uv: vec2<f32>) -> VirtualGrid {
    let pos = uv * FRAME_PX;
    let size = nes_px_size(uv);
    let cell = floor(pos);
    let sub = floor(pos * 2.0) - cell * 2.0;
    return VirtualGrid(cell, sub, clamp(min(size.x, size.y) - 1.0, 0.0, 1.0));
}

/// Nearest NES texel, addressed by integer NES-pixel coordinates. The sampler
/// is clamp-to-edge, so out-of-frame neighbours behave like the C references.
fn nes_texel(cell: vec2<f32>) -> vec3<f32> {
    return textureSample(frame_texture, frame_sampler, (cell + vec2<f32>(0.5)) / FRAME_PX).rgb;
}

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

/// Scale2x/EPX on the 2x virtual grid: smooth diagonal edges while keeping
/// the pixel-art shape. For each source pixel E with 4-neighbours
/// B (up), D (left), F (right), H (down), when B != H and D != F, the four
/// 2x2 outputs are
///   E0 (top-left)     = D if D == B else E
///   E1 (top-right)    = F if B == F else E
///   E2 (bottom-left)  = D if D == H else E
///   E3 (bottom-right) = F if H == F else E
/// and all four are E otherwise. `grid.sub` picks one of them; it never
/// interpolates fractional positions.
///
/// Adapted from libretro/RetroArch `gfx/video_filters/scale2x.c` and
/// `epx.c` at commit 6a1cd6a33ed1a1a3707e7231d3cc7bf10b1e29d6
/// (https://github.com/libretro/RetroArch), GPL-3.0. Algorithm by Andrea
/// Mazzoleni, http://scale2x.sourceforge.net/.
fn scale2x(grid: VirtualGrid) -> vec3<f32> {
    let e = nes_texel(grid.cell);
    let b = nes_texel(grid.cell + vec2<f32>(0.0, -1.0));
    let d = nes_texel(grid.cell + vec2<f32>(-1.0, 0.0));
    let f = nes_texel(grid.cell + vec2<f32>(1.0, 0.0));
    let h = nes_texel(grid.cell + vec2<f32>(0.0, 1.0));
    let diagonal = any(b != h) && any(d != f);
    let top_left = select(e, d, diagonal && all(d == b));
    let top_right = select(e, f, diagonal && all(b == f));
    let bottom_left = select(e, d, diagonal && all(d == h));
    let bottom_right = select(e, f, diagonal && all(h == f));
    let top = select(top_right, top_left, grid.sub.x == 0.0);
    let bottom = select(bottom_right, bottom_left, grid.sub.x == 0.0);
    return select(bottom, top, grid.sub.y == 0.0);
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
