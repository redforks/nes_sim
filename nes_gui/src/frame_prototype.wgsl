// PROTOTYPE (#336): three CRT-lite looks over the 256x240 NES frame.
// Throwaway: the winner's recipe is folded into the real filter shader.
//
// All effects work in NES-pixel space (uv * 256x240) and fade out when one NES
// pixel is too small on screen to carry a beam or a phosphor triad.

struct VertexOutput {
    @builtin(position) position: vec4<f32>,
    @location(0) uv: vec2<f32>,
};

const TRIANGLE: array<vec2<f32>, 3> = array<vec2<f32>, 3>(
    vec2<f32>(-1.0, -1.0),
    vec2<f32>(3.0, -1.0),
    vec2<f32>(-1.0, 3.0),
);

const FRAME: vec2<f32> = vec2<f32>(256.0, 240.0);

@vertex
fn vs_main(@builtin(vertex_index) index: u32) -> VertexOutput {
    let corner = TRIANGLE[index];
    var out: VertexOutput;
    out.position = vec4<f32>(corner, 0.0, 1.0);
    out.uv = vec2<f32>((corner.x + 1.0) * 0.5, (1.0 - corner.y) * 0.5);
    return out;
}

@group(0) @binding(0) var frame_texture: texture_2d<f32>;
@group(0) @binding(1) var frame_sampler: sampler;

/// Device pixels per NES pixel at this fragment.
fn nes_px_size(uv: vec2<f32>) -> vec2<f32> {
    return max(vec2<f32>(1.0) / fwidth(uv * FRAME), vec2<f32>(0.0001));
}

/// A: soft beam scanlines only. Parabolic profile per NES row.
@fragment
fn fs_a(in: VertexOutput) -> @location(0) vec4<f32> {
    let pos = in.uv * FRAME;
    let size = nes_px_size(in.uv);
    let c = textureSample(frame_texture, frame_sampler, in.uv);
    let row = fract(pos.y) - 0.5;
    let profile = 1.0 - 0.45 * (2.0 * row) * (2.0 * row);
    let fade = clamp(size.y - 1.0, 0.0, 1.0);
    return vec4<f32>(c.rgb * mix(1.0, profile, fade), c.a);
}

/// B: aperture-grille triad plus scanlines.
@fragment
fn fs_b(in: VertexOutput) -> @location(0) vec4<f32> {
    let pos = in.uv * FRAME;
    let size = nes_px_size(in.uv);
    let c = textureSample(frame_texture, frame_sampler, in.uv);
    let row = fract(pos.y) - 0.5;
    let scan = 1.0 - 0.5 * (2.0 * row) * (2.0 * row);
    let k = floor(fract(pos.x) * 3.0);
    let m = vec3<f32>(1.0)
        - 0.35
            * vec3<f32>(
                select(0.0, 1.0, k == 0.0),
                select(0.0, 1.0, k == 1.0),
                select(0.0, 1.0, k == 2.0),
            );
    let fade_y = clamp(size.y - 1.0, 0.0, 1.0);
    // A triad needs at least three device pixels per NES pixel column.
    let fade_x = clamp((size.x - 1.0) / 2.0, 0.0, 1.0);
    let scale = vec3<f32>(mix(1.0, scan, fade_y)) * mix(vec3<f32>(1.0), m, fade_x);
    return vec4<f32>(c.rgb * scale, c.a);
}

/// C: phosphor glow (one-pass horizontal smear), warm grade, light scanlines.
@fragment
fn fs_c(in: VertexOutput) -> @location(0) vec4<f32> {
    let pos = in.uv * FRAME;
    let size = nes_px_size(in.uv);
    let texel = vec2<f32>(1.0 / FRAME.x, 0.0);
    let c = textureSample(frame_texture, frame_sampler, in.uv);
    let left = textureSample(frame_texture, frame_sampler, in.uv - texel);
    let right = textureSample(frame_texture, frame_sampler, in.uv + texel);
    let glow = (left.rgb + right.rgb) * 0.5;
    var rgb = c.rgb + 0.18 * glow;
    rgb = pow(rgb, vec3<f32>(0.92)) * vec3<f32>(1.04, 1.0, 0.95);
    let row = fract(pos.y) - 0.5;
    let scan = 1.0 - 0.25 * (2.0 * row) * (2.0 * row);
    let fade = clamp(size.y - 1.0, 0.0, 1.0);
    return vec4<f32>(
        clamp(rgb, vec3<f32>(0.0), vec3<f32>(1.0)) * mix(1.0, scan, fade),
        c.a,
    );
}
