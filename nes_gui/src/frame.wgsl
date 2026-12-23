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
