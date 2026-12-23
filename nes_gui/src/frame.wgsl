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
