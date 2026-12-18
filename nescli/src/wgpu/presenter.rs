//! wgpu adapter for the pure presentation geometry.
//!
//! Owns the surface, device, queue and the reused frame resources: a 256x240
//! RGBA texture (host-flushed frames), and for GPU palette conversion a
//! 256x240 `R8Uint` index texture, a 64x256 palette texture and the segment
//! storage buffer. Each presented frame uploads the logical 1x picture and
//! draws one full-window quad with a nearest sampler: no letterboxing, no
//! per-frame texture or buffer creation. The surface is configured on creation
//! and reconfigured on resize. Present mode follows pacing: FIFO (vsync) while
//! throttled, IMMEDIATE while unthrottled so fast-forward is not capped at the
//! display refresh. The segment upload is skipped when a frame's segments match
//! the last uploaded set.

use super::geometry::{FRAME_HEIGHT, FRAME_WIDTH, geometry};
use ::wgpu::{
    BindGroup, BindGroupEntry, BindGroupLayout, BindGroupLayoutEntry, BindingResource, BindingType,
    Buffer, BufferBinding, BufferBindingType, BufferDescriptor, BufferUsages, ColorTargetState,
    ColorWrites, CommandEncoderDescriptor, CompositeAlphaMode, CurrentSurfaceTexture, Device,
    Extent3d, FragmentState, LoadOp, MultisampleState, Operations, Origin3d,
    PipelineLayoutDescriptor, PresentMode, PrimitiveState, Queue, RenderPassColorAttachment,
    RenderPassDescriptor, RenderPipeline, RenderPipelineDescriptor, SamplerBindingType,
    SamplerDescriptor, ShaderModule, ShaderModuleDescriptor, ShaderSource, ShaderStages, StoreOp,
    Surface, SurfaceColorSpace, SurfaceConfiguration, TexelCopyBufferLayout, TexelCopyTextureInfo,
    Texture, TextureAspect, TextureDescriptor, TextureDimension, TextureFormat, TextureSampleType,
    TextureUsages, TextureViewDescriptor, TextureViewDimension, VertexAttribute,
    VertexBufferLayout, VertexState, VertexStepMode,
};
use nes_core::nes::ppu::{ColorSplit, FrameSegments, Pixel, Ppu};
use std::{future::Future, sync::Arc, task::Waker};
use winit::{dpi::PhysicalSize, window::Window};

/// Block on a wgpu future. Native wgpu futures complete without a real
/// executor waking them, so polling with a no-op waker is sufficient.
fn block_on<F: Future>(future: F) -> F::Output {
    let mut future = std::pin::pin!(future);
    let mut context = std::task::Context::from_waker(Waker::noop());
    loop {
        if let std::task::Poll::Ready(value) = future.as_mut().poll(&mut context) {
            return value;
        }
        std::thread::yield_now();
    }
}

/// Shared vertex stage: both fragment shaders consume the same quad
/// interface, so the vertex module is created once and bound to each pipeline.
const VERTEX_SHADER: &str = r#"
struct VertexIn {
    @location(0) position: vec2<f32>,
    @location(1) tex_coord: vec2<f32>,
};

struct VertexOut {
    @builtin(position) position: vec4<f32>,
    @location(0) tex_coord: vec2<f32>,
};

@vertex
fn vs(in: VertexIn) -> VertexOut {
    var out: VertexOut;
    out.position = vec4<f32>(in.position, 0.0, 1.0);
    out.tex_coord = in.tex_coord;
    return out;
}
"#;

/// RGBA fragment stage for host-flushed frames.
const RGBA_SHADER: &str = r#"
struct VertexOut {
    @builtin(position) position: vec4<f32>,
    @location(0) tex_coord: vec2<f32>,
};

@group(0) @binding(0) var frame_texture: texture_2d<f32>;
@group(0) @binding(1) var frame_sampler: sampler;

@fragment
fn fs(in: VertexOut) -> @location(0) vec4<f32> {
    return textureSample(frame_texture, frame_sampler, in.tex_coord);
}
"#;

/// Palette-index fragment stage: the PPU handed over its raw palette indices
/// (it deferred the host flush), so the shader reconstructs each pixel's color
/// from a 64x256 palette table and the frame's mid-frame color segments. Row
/// `m` of the table is the final-color LUT for PPUMASK byte `m`; a split says
/// "from this linear beam index on, use mask `prior`".
const INDEX_SHADER: &str = r#"
struct VertexOut {
    @builtin(position) position: vec4<f32>,
    @location(0) tex_coord: vec2<f32>,
};

struct Split {
    index: u32,
    mask: u32,
};

struct SegmentData {
    count: u32,
    final_mask: u32,
    splits: array<Split>,
};

@group(0) @binding(0) var index_texture: texture_2d<u32>;
@group(0) @binding(1) var palette_texture: texture_2d<f32>;
@group(0) @binding(2) var<storage, read> segments: SegmentData;

/// WGSL mirror of `FrameSegments::mask_at`: the first split above this pixel
/// supplies its mask, else the latched final mask.
fn segment_mask(linear: u32) -> u32 {
    var mask = segments.final_mask;
    for (var i = 0u; i < segments.count; i += 1u) {
        let split = segments.splits[i];
        if (linear < split.index) {
            mask = split.mask;
            break;
        }
    }
    return mask;
}

@fragment
fn fs(in: VertexOut) -> @location(0) vec4<f32> {
    let uv = clamp(in.tex_coord, vec2<f32>(0.0), vec2<f32>(1.0));
    // Logical 1x pixel under this fragment (the quad covers the whole window).
    let coord = min(
        vec2<i32>(floor(uv * vec2<f32>(256.0, 240.0))),
        vec2<i32>(255, 239),
    );
    let palette_index = textureLoad(index_texture, coord, 0).r;
    let linear = u32(coord.y) * 256u + u32(coord.x);
    return textureLoad(
        palette_texture,
        vec2<i32>(i32(palette_index & 0x3Fu), i32(segment_mask(linear))),
        0,
    );
}
"#;

/// Palette texture width: the 64 entries of one final-color LUT.
const PALETTE_WIDTH: u32 = 64;
/// Palette texture height: one LUT row per 8-bit PPUMASK value.
const PALETTE_ROWS: u32 = 256;
/// Segment header words: split count plus the final segment's mask.
const SEGMENT_HEADER_WORDS: u64 = 2;
/// Words per split record: linear beam index plus mask.
const SEGMENT_SPLIT_WORDS: u64 = 2;
/// Split capacity: one split can be recorded per CPU write to $2001 and a
/// frame is ~29,781 CPU cycles, so the 61,440 visible pixels are a safe bound.
const SEGMENT_CAPACITY: u64 = (FRAME_WIDTH * FRAME_HEIGHT) as u64;
const SEGMENT_BUFFER_SIZE: u64 =
    (SEGMENT_HEADER_WORDS + SEGMENT_CAPACITY * SEGMENT_SPLIT_WORDS) * 4;
const SEGMENT_HEADER_BYTES: usize = (SEGMENT_HEADER_WORDS * 4) as usize;
const SEGMENT_SPLIT_BYTES: usize = (SEGMENT_SPLIT_WORDS * 4) as usize;

/// Header of the segment storage buffer, matching `SegmentData` in
/// [`INDEX_SHADER`].
#[derive(Clone, Copy)]
struct SegmentHeader {
    count: u32,
    final_mask: u32,
}

impl SegmentHeader {
    fn write_into(self, dst: &mut [u8]) {
        debug_assert_eq!(dst.len(), SEGMENT_HEADER_BYTES);
        for (word, chunk) in [self.count, self.final_mask]
            .into_iter()
            .zip(dst.as_chunks_mut::<4>().0)
        {
            *chunk = word.to_le_bytes();
        }
    }
}

/// Reused staging bytes for the segment storage buffer. Owns the packing so
/// call sites never patch header offsets by hand, and remembers the last
/// encoded segments so an unchanged frame does no encoding and no upload.
#[derive(Default)]
struct SegmentBuffer {
    bytes: Vec<u8>,
    uploaded_splits: Vec<ColorSplit>,
    uploaded_final_mask: Option<u8>,
}

impl SegmentBuffer {
    /// Encode `segments` and report whether they differ from the last encoded
    /// set, i.e. whether the storage buffer needs an upload. The first call
    /// always differs: the buffer has never been written.
    fn encode_if_changed(&mut self, segments: FrameSegments<'_>) -> bool {
        let unchanged = self.uploaded_final_mask == Some(segments.final_mask())
            && segments.splits().eq(self.uploaded_splits.iter().copied());
        if unchanged {
            return false;
        }
        self.bytes.clear();
        self.bytes.resize(SEGMENT_HEADER_BYTES, 0);
        for split in segments.splits() {
            self.bytes
                .extend_from_slice(&u32::from(split.index()).to_le_bytes());
            self.bytes
                .extend_from_slice(&u32::from(split.mask()).to_le_bytes());
        }
        let count = ((self.bytes.len() - SEGMENT_HEADER_BYTES) / SEGMENT_SPLIT_BYTES) as u32;
        SegmentHeader {
            count,
            final_mask: u32::from(segments.final_mask()),
        }
        .write_into(&mut self.bytes[..SEGMENT_HEADER_BYTES]);
        self.uploaded_splits.clear();
        self.uploaded_splits.extend(segments.splits());
        self.uploaded_final_mask = Some(segments.final_mask());
        true
    }

    fn as_bytes(&self) -> &[u8] {
        &self.bytes
    }
}

/// Which fragment pipeline draws the quad.
#[derive(Clone, Copy)]
enum FrameMode {
    Rgba,
    PaletteIndices,
}

/// One wgpu surface plus the reusable pipelines and frame textures.
pub struct Presenter {
    surface: Surface<'static>,
    device: Device,
    queue: Queue,
    config: SurfaceConfiguration,
    pipeline: RenderPipeline,
    bind_group: BindGroup,
    texture: Texture,
    index_pipeline: RenderPipeline,
    index_bind_group: BindGroup,
    index_texture: Texture,
    palette_texture: Texture,
    segment_buffer: Buffer,
    segment_upload: SegmentBuffer,
    /// The surface can present without waiting for vsync, so an unthrottled
    /// run may use [`PresentMode::Immediate`].
    immediate_supported: bool,
    vertex_buffer: ::wgpu::Buffer,
    size: (u32, u32),
}

impl Presenter {
    /// Create the window surface, adapter, device and pipeline. Called from
    /// winit's `resumed`, where the window exists and the main thread owns it.
    pub fn new(window: Arc<Window>) -> Result<Self, String> {
        let instance = ::wgpu::Instance::default();
        let surface = instance
            .create_surface(window.clone())
            .map_err(|e| format!("failed to create wgpu surface: {e}"))?;
        let adapter = block_on(instance.request_adapter(&::wgpu::RequestAdapterOptions {
            power_preference: ::wgpu::PowerPreference::default(),
            force_fallback_adapter: false,
            compatible_surface: Some(&surface),
            apply_limit_buckets: false,
        }))
        .map_err(|e| format!("failed to find a wgpu adapter: {e}"))?;
        let (device, queue) = block_on(adapter.request_device(&::wgpu::DeviceDescriptor {
            label: Some("nescli wgpu device"),
            ..Default::default()
        }))
        .map_err(|e| format!("failed to create wgpu device: {e}"))?;

        let size = window.inner_size();
        let (width, height) = (size.width.max(1), size.height.max(1));
        let capabilities = surface.get_capabilities(&adapter);
        let immediate_supported = capabilities.present_modes.contains(&PresentMode::Immediate);
        if capabilities.formats.is_empty() {
            return Err("wgpu surface reports no supported formats".to_owned());
        }
        // Prefer a non-sRGB surface so the PPU's RGBA bytes reach the display
        // unchanged. An sRGB-only surface is still usable, with the format's
        // encode applied.
        let format = capabilities
            .formats
            .iter()
            .copied()
            .find(|format| !is_srgb(*format))
            .unwrap_or(capabilities.formats[0]);
        let config = SurfaceConfiguration {
            usage: TextureUsages::RENDER_ATTACHMENT,
            format,
            color_space: SurfaceColorSpace::Auto,
            width,
            height,
            present_mode: PresentMode::Fifo,
            desired_maximum_frame_latency: 2,
            alpha_mode: CompositeAlphaMode::Auto,
            view_formats: vec![],
        };
        surface.configure(&device, &config);

        let texture = device.create_texture(&TextureDescriptor {
            label: Some("nes frame texture"),
            size: Extent3d {
                width: FRAME_WIDTH,
                height: FRAME_HEIGHT,
                depth_or_array_layers: 1,
            },
            mip_level_count: 1,
            sample_count: 1,
            dimension: TextureDimension::D2,
            format: TextureFormat::Rgba8Unorm,
            usage: TextureUsages::TEXTURE_BINDING | TextureUsages::COPY_DST,
            view_formats: &[],
            texture_binding_view_dimension: None,
        });
        let view = texture.create_view(&TextureViewDescriptor::default());
        let sampler = device.create_sampler(&SamplerDescriptor {
            label: Some("nes nearest sampler"),
            mag_filter: ::wgpu::FilterMode::Nearest,
            min_filter: ::wgpu::FilterMode::Nearest,
            mipmap_filter: ::wgpu::MipmapFilterMode::Nearest,
            lod_min_clamp: 0.0,
            lod_max_clamp: 0.0,
            ..Default::default()
        });
        let bind_group_layout =
            device.create_bind_group_layout(&::wgpu::BindGroupLayoutDescriptor {
                label: Some("nes frame bind group layout"),
                entries: &[
                    BindGroupLayoutEntry {
                        binding: 0,
                        visibility: ShaderStages::FRAGMENT,
                        ty: BindingType::Texture {
                            sample_type: TextureSampleType::Float { filterable: true },
                            view_dimension: TextureViewDimension::D2,
                            multisampled: false,
                        },
                        count: None,
                    },
                    BindGroupLayoutEntry {
                        binding: 1,
                        visibility: ShaderStages::FRAGMENT,
                        ty: BindingType::Sampler(SamplerBindingType::Filtering),
                        count: None,
                    },
                ],
            });
        let bind_group = device.create_bind_group(&::wgpu::BindGroupDescriptor {
            label: Some("nes frame bind group"),
            layout: &bind_group_layout,
            entries: &[
                BindGroupEntry {
                    binding: 0,
                    resource: BindingResource::TextureView(&view),
                },
                BindGroupEntry {
                    binding: 1,
                    resource: BindingResource::Sampler(&sampler),
                },
            ],
        });

        let vertex_shader = device.create_shader_module(ShaderModuleDescriptor {
            label: Some("nes quad vertex shader"),
            source: ShaderSource::Wgsl(VERTEX_SHADER.into()),
        });
        let rgba_shader = device.create_shader_module(ShaderModuleDescriptor {
            label: Some("nes frame shader"),
            source: ShaderSource::Wgsl(RGBA_SHADER.into()),
        });
        let pipeline = create_frame_pipeline(
            &device,
            &bind_group_layout,
            &vertex_shader,
            &rgba_shader,
            format,
        );

        // Palette-index path: the PPU's 1x index plane, a 64x256 final-color
        // table, and the frame's color-split segments.
        let index_texture = device.create_texture(&TextureDescriptor {
            label: Some("nes palette index texture"),
            size: Extent3d {
                width: FRAME_WIDTH,
                height: FRAME_HEIGHT,
                depth_or_array_layers: 1,
            },
            mip_level_count: 1,
            sample_count: 1,
            dimension: TextureDimension::D2,
            format: TextureFormat::R8Uint,
            usage: TextureUsages::TEXTURE_BINDING | TextureUsages::COPY_DST,
            view_formats: &[],
            texture_binding_view_dimension: None,
        });
        let palette_texture = device.create_texture(&TextureDescriptor {
            label: Some("nes palette texture"),
            size: Extent3d {
                width: PALETTE_WIDTH,
                height: PALETTE_ROWS,
                depth_or_array_layers: 1,
            },
            mip_level_count: 1,
            sample_count: 1,
            dimension: TextureDimension::D2,
            format: TextureFormat::Rgba8Unorm,
            usage: TextureUsages::TEXTURE_BINDING | TextureUsages::COPY_DST,
            view_formats: &[],
            texture_binding_view_dimension: None,
        });
        let segment_buffer = device.create_buffer(&BufferDescriptor {
            label: Some("nes color segment buffer"),
            size: SEGMENT_BUFFER_SIZE,
            usage: BufferUsages::STORAGE | BufferUsages::COPY_DST,
            mapped_at_creation: false,
        });
        let index_bind_group_layout =
            device.create_bind_group_layout(&::wgpu::BindGroupLayoutDescriptor {
                label: Some("nes palette index bind group layout"),
                entries: &[
                    BindGroupLayoutEntry {
                        binding: 0,
                        visibility: ShaderStages::FRAGMENT,
                        ty: BindingType::Texture {
                            sample_type: TextureSampleType::Uint,
                            view_dimension: TextureViewDimension::D2,
                            multisampled: false,
                        },
                        count: None,
                    },
                    BindGroupLayoutEntry {
                        binding: 1,
                        visibility: ShaderStages::FRAGMENT,
                        ty: BindingType::Texture {
                            sample_type: TextureSampleType::Float { filterable: true },
                            view_dimension: TextureViewDimension::D2,
                            multisampled: false,
                        },
                        count: None,
                    },
                    BindGroupLayoutEntry {
                        binding: 2,
                        visibility: ShaderStages::FRAGMENT,
                        ty: BindingType::Buffer {
                            ty: BufferBindingType::Storage { read_only: true },
                            has_dynamic_offset: false,
                            min_binding_size: None,
                        },
                        count: None,
                    },
                ],
            });
        let index_view = index_texture.create_view(&TextureViewDescriptor::default());
        let palette_view = palette_texture.create_view(&TextureViewDescriptor::default());
        let index_bind_group = device.create_bind_group(&::wgpu::BindGroupDescriptor {
            label: Some("nes palette index bind group"),
            layout: &index_bind_group_layout,
            entries: &[
                BindGroupEntry {
                    binding: 0,
                    resource: BindingResource::TextureView(&index_view),
                },
                BindGroupEntry {
                    binding: 1,
                    resource: BindingResource::TextureView(&palette_view),
                },
                BindGroupEntry {
                    binding: 2,
                    resource: BindingResource::Buffer(BufferBinding {
                        buffer: &segment_buffer,
                        offset: 0,
                        size: None,
                    }),
                },
            ],
        });
        let index_shader = device.create_shader_module(ShaderModuleDescriptor {
            label: Some("nes palette index shader"),
            source: ShaderSource::Wgsl(INDEX_SHADER.into()),
        });
        let index_pipeline = create_frame_pipeline(
            &device,
            &index_bind_group_layout,
            &vertex_shader,
            &index_shader,
            format,
        );

        let vertex_buffer = device.create_buffer(&BufferDescriptor {
            label: Some("nes quad vertex buffer"),
            size: 6 * 16,
            usage: BufferUsages::VERTEX | BufferUsages::COPY_DST,
            mapped_at_creation: false,
        });
        let presenter = Self {
            surface,
            device,
            queue,
            config,
            pipeline,
            bind_group,
            texture,
            index_pipeline,
            index_bind_group,
            index_texture,
            palette_texture,
            segment_buffer,
            segment_upload: SegmentBuffer::default(),
            immediate_supported,
            vertex_buffer,
            size: (width, height),
        };
        presenter.write_quad();
        Ok(presenter)
    }

    /// Reconfigure the surface for a new window size and refresh the quad.
    /// The destination stays the whole window, so only the surface changes.
    pub fn resize(&mut self, size: PhysicalSize<u32>) {
        let (width, height) = (size.width.max(1), size.height.max(1));
        if self.size == (width, height) {
            return;
        }
        self.size = (width, height);
        self.config.width = width;
        self.config.height = height;
        self.surface.configure(&self.device, &self.config);
        self.write_quad();
    }

    fn write_quad(&self) {
        let geometry = geometry(self.size);
        let mut bytes = Vec::with_capacity(6 * 16);
        for vertex in geometry.quad {
            for value in vertex.position.iter().chain(vertex.tex_coord.iter()) {
                bytes.extend_from_slice(&value.to_le_bytes());
            }
        }
        self.queue.write_buffer(&self.vertex_buffer, 0, &bytes);
    }

    /// Upload one logical 1x RGBA frame and draw it over the whole window.
    pub fn present(&mut self, frame: &[u8]) {
        debug_assert_eq!(
            frame.len(),
            (FRAME_WIDTH * FRAME_HEIGHT * 4) as usize,
            "frame must be the logical 1x RGBA picture"
        );
        self.queue.write_texture(
            TexelCopyTextureInfo {
                texture: &self.texture,
                mip_level: 0,
                origin: Origin3d::ZERO,
                aspect: TextureAspect::All,
            },
            frame,
            TexelCopyBufferLayout {
                offset: 0,
                bytes_per_row: Some(FRAME_WIDTH * 4),
                rows_per_image: Some(FRAME_HEIGHT),
            },
            Extent3d {
                width: FRAME_WIDTH,
                height: FRAME_HEIGHT,
                depth_or_array_layers: 1,
            },
        );

        self.draw(FrameMode::Rgba);
    }

    /// Upload the 64x256 palette table (one 64-entry row per PPUMASK byte;
    /// see [`palette_table`]) once per presenter.
    pub fn upload_palette(&self, table: &[Pixel]) {
        debug_assert_eq!(
            table.len(),
            (PALETTE_WIDTH * PALETTE_ROWS) as usize,
            "palette table must hold one 64-entry RGBA row per mask byte"
        );
        let bytes: Vec<u8> = table.iter().flat_map(|pixel| pixel.rgba()).collect();
        self.queue.write_texture(
            TexelCopyTextureInfo {
                texture: &self.palette_texture,
                mip_level: 0,
                origin: Origin3d::ZERO,
                aspect: TextureAspect::All,
            },
            &bytes,
            TexelCopyBufferLayout {
                offset: 0,
                bytes_per_row: Some(PALETTE_WIDTH * 4),
                rows_per_image: Some(PALETTE_ROWS),
            },
            Extent3d {
                width: PALETTE_WIDTH,
                height: PALETTE_ROWS,
                depth_or_array_layers: 1,
            },
        );
    }

    /// Upload one frame's palette indices plus its color segments and resolve
    /// them in the fragment shader (the PPU deferred its VBL flush).
    pub fn present_indices(&mut self, indices: &[u8], segments: FrameSegments<'_>) {
        debug_assert_eq!(
            indices.len(),
            (FRAME_WIDTH * FRAME_HEIGHT) as usize,
            "indices must cover the logical 1x frame"
        );
        self.queue.write_texture(
            TexelCopyTextureInfo {
                texture: &self.index_texture,
                mip_level: 0,
                origin: Origin3d::ZERO,
                aspect: TextureAspect::All,
            },
            indices,
            TexelCopyBufferLayout {
                offset: 0,
                bytes_per_row: Some(FRAME_WIDTH),
                rows_per_image: Some(FRAME_HEIGHT),
            },
            Extent3d {
                width: FRAME_WIDTH,
                height: FRAME_HEIGHT,
                depth_or_array_layers: 1,
            },
        );

        if self.segment_upload.encode_if_changed(segments) {
            debug_assert!(
                self.segment_upload.as_bytes().len() as u64 <= SEGMENT_BUFFER_SIZE,
                "color splits exceed the segment buffer capacity"
            );
            self.queue
                .write_buffer(&self.segment_buffer, 0, self.segment_upload.as_bytes());
        }

        self.draw(FrameMode::PaletteIndices);
    }

    /// Match presentation to pacing: FIFO while throttled (vsync, no
    /// tearing), IMMEDIATE while unthrottled when the surface supports it, so
    /// fast-forward is not capped at the display refresh. Reconfigures only
    /// on a change.
    pub fn set_pacing(&mut self, throttled: bool) {
        let mode = present_mode(throttled, self.immediate_supported);
        if self.config.present_mode == mode {
            return;
        }
        self.config.present_mode = mode;
        self.surface.configure(&self.device, &self.config);
    }

    /// Draw the full-window quad with the selected fragment pipeline.
    fn draw(&mut self, mode: FrameMode) {
        let surface_texture = match self.surface.get_current_texture() {
            CurrentSurfaceTexture::Success(texture)
            | CurrentSurfaceTexture::Suboptimal(texture) => texture,
            CurrentSurfaceTexture::Outdated | CurrentSurfaceTexture::Lost => {
                self.surface.configure(&self.device, &self.config);
                return;
            }
            CurrentSurfaceTexture::Timeout
            | CurrentSurfaceTexture::Occluded
            | CurrentSurfaceTexture::Validation => return,
        };
        let view = surface_texture
            .texture
            .create_view(&TextureViewDescriptor::default());
        let mut encoder = self
            .device
            .create_command_encoder(&CommandEncoderDescriptor {
                label: Some("nes frame encoder"),
            });
        let (pipeline, bind_group) = match mode {
            FrameMode::Rgba => (&self.pipeline, &self.bind_group),
            FrameMode::PaletteIndices => (&self.index_pipeline, &self.index_bind_group),
        };
        {
            let mut pass = encoder.begin_render_pass(&RenderPassDescriptor {
                label: Some("nes frame pass"),
                color_attachments: &[Some(RenderPassColorAttachment {
                    view: &view,
                    depth_slice: None,
                    resolve_target: None,
                    ops: Operations {
                        load: LoadOp::Clear(::wgpu::Color::BLACK),
                        store: StoreOp::Store,
                    },
                })],
                depth_stencil_attachment: None,
                timestamp_writes: None,
                occlusion_query_set: None,
                multiview_mask: None,
            });
            pass.set_pipeline(pipeline);
            pass.set_bind_group(0, bind_group, &[]);
            pass.set_vertex_buffer(0, self.vertex_buffer.slice(..));
            pass.draw(0..6, 0..1);
        }
        self.queue.submit(Some(encoder.finish()));
        self.queue.present(surface_texture);
    }
}

/// Build the one-quad render pipeline over a bind group layout, a shared
/// vertex shader and the fragment shader for this pipeline.
fn create_frame_pipeline(
    device: &Device,
    bind_group_layout: &BindGroupLayout,
    vertex_shader: &ShaderModule,
    fragment_shader: &ShaderModule,
    format: TextureFormat,
) -> RenderPipeline {
    let pipeline_layout = device.create_pipeline_layout(&PipelineLayoutDescriptor {
        label: Some("nes frame pipeline layout"),
        bind_group_layouts: &[Some(bind_group_layout)],
        immediate_size: 0,
    });
    device.create_render_pipeline(&RenderPipelineDescriptor {
        label: Some("nes frame pipeline"),
        layout: Some(&pipeline_layout),
        vertex: VertexState {
            module: vertex_shader,
            entry_point: Some("vs"),
            compilation_options: Default::default(),
            buffers: &[Some(VertexBufferLayout {
                array_stride: 16,
                step_mode: VertexStepMode::Vertex,
                attributes: &[
                    VertexAttribute {
                        format: ::wgpu::VertexFormat::Float32x2,
                        offset: 0,
                        shader_location: 0,
                    },
                    VertexAttribute {
                        format: ::wgpu::VertexFormat::Float32x2,
                        offset: 8,
                        shader_location: 1,
                    },
                ],
            })],
        },
        primitive: PrimitiveState::default(),
        depth_stencil: None,
        multisample: MultisampleState::default(),
        fragment: Some(FragmentState {
            module: fragment_shader,
            entry_point: Some("fs"),
            compilation_options: Default::default(),
            targets: &[Some(ColorTargetState {
                format,
                blend: None,
                write_mask: ColorWrites::ALL,
            })],
        }),
        multiview_mask: None,
        cache: None,
    })
}

/// Resolve the PPU's 256 possible PPUMASK configurations into one palette
/// texture row each, so the index shader only needs the mask byte as a row.
pub(super) fn palette_table(ppu: &Ppu) -> Vec<Pixel> {
    let mut table = vec![Pixel::default(); (PALETTE_WIDTH * PALETTE_ROWS) as usize];
    for (mask, row) in table
        .as_chunks_mut::<{ PALETTE_WIDTH as usize }>()
        .0
        .iter_mut()
        .enumerate()
    {
        *row = ppu.final_color_lut(mask as u8);
    }
    table
}

/// The present mode for a pacing decision: FIFO keeps vsync for throttled
/// playback, IMMEDIATE removes the refresh cap while unthrottled. FIFO is the
/// fallback because every surface supports it.
fn present_mode(throttled: bool, immediate_supported: bool) -> PresentMode {
    if !throttled && immediate_supported {
        PresentMode::Immediate
    } else {
        PresentMode::Fifo
    }
}

/// True for surface formats whose writes are sRGB-encoded. The presenter
/// prefers a non-sRGB format when the surface offers one.
fn is_srgb(format: TextureFormat) -> bool {
    matches!(
        format,
        TextureFormat::Bgra8UnormSrgb | TextureFormat::Rgba8UnormSrgb
    )
}

#[cfg(test)]
mod tests {
    use super::*;
    use nes_core::nes::ppu::{ColorSegment, ColorSplit};

    /// Every shader module parses and passes naga validation (the same front
    /// end wgpu uses), so a WGSL typo fails the host test suite instead of the
    /// window.
    #[test]
    fn shaders_parse_and_validate() {
        for source in [VERTEX_SHADER, RGBA_SHADER, INDEX_SHADER] {
            let module = ::wgpu::naga::front::wgsl::parse_str(source)
                .unwrap_or_else(|error| panic!("shader must parse: {error}"));
            let mut validator = ::wgpu::naga::valid::Validator::new(
                ::wgpu::naga::valid::ValidationFlags::all(),
                ::wgpu::naga::valid::Capabilities::all(),
            );
            validator
                .validate(&module)
                .unwrap_or_else(|error| panic!("shader must validate: {error}"));
        }
    }

    /// A split closes the segment below it with its mask; the final segment
    /// uses the latched PPUMASK. `FrameSegments` is the host definition the
    /// WGSL `segment_mask` mirrors.
    #[test]
    fn segment_mask_matches_the_host_flush_segments() {
        // Two mid-frame writes: A below 100, B at 100..200, final C after.
        let splits = [ColorSplit::new(100, 0x0A), ColorSplit::new(200, 0x0B)];
        let segments = FrameSegments::new(&splits, 0x0C);
        let frame_pixels = (FRAME_WIDTH * FRAME_HEIGHT) as usize;
        assert_eq!(
            segments.segments().collect::<Vec<_>>(),
            vec![
                ColorSegment::new(0, 100, 0x0A),
                ColorSegment::new(100, 200, 0x0B),
                ColorSegment::new(200, frame_pixels, 0x0C),
            ]
        );
        assert_eq!(segments.mask_at(0), 0x0A);
        assert_eq!(segments.mask_at(99), 0x0A);
        assert_eq!(segments.mask_at(100), 0x0B);
        assert_eq!(segments.mask_at(199), 0x0B);
        assert_eq!(segments.mask_at(200), 0x0C);
        assert_eq!(segments.mask_at(61_439), 0x0C);
    }

    /// No splits: every pixel uses the final mask row.
    #[test]
    fn segment_mask_without_splits_is_the_final_mask() {
        let segments = FrameSegments::new(&[], 0x1E);
        assert_eq!(segments.mask_at(0), 0x1E);
        assert_eq!(segments.mask_at(61_439), 0x1E);
    }

    /// The segment upload runs only when the splits or the final mask change;
    /// the first frame always uploads because the buffer is unwritten.
    #[test]
    fn segment_upload_skips_unchanged_segments() {
        let mut upload = SegmentBuffer::default();
        let splits = [ColorSplit::new(100, 0x0A)];
        assert!(upload.encode_if_changed(FrameSegments::new(&splits, 0x1E)));
        assert!(!upload.encode_if_changed(FrameSegments::new(&splits, 0x1E)));
        // Final mask changed.
        assert!(upload.encode_if_changed(FrameSegments::new(&splits, 0x1F)));
        // Splits changed (one removed).
        assert!(upload.encode_if_changed(FrameSegments::new(&[], 0x1F)));
        assert!(!upload.encode_if_changed(FrameSegments::new(&[], 0x1F)));
        // A different split at the same mask.
        let other = [ColorSplit::new(200, 0x0B)];
        assert!(upload.encode_if_changed(FrameSegments::new(&other, 0x1F)));
    }

    /// The staging bytes are the shader's `SegmentData` layout: count, final
    /// mask, then one index/mask word pair per split.
    #[test]
    fn segment_upload_packs_header_and_splits() {
        let mut upload = SegmentBuffer::default();
        let splits = [ColorSplit::new(100, 0x0A), ColorSplit::new(200, 0x0B)];
        assert!(upload.encode_if_changed(FrameSegments::new(&splits, 0x0C)));
        let words: Vec<u32> = upload
            .as_bytes()
            .as_chunks::<4>()
            .0
            .iter()
            .map(|chunk| u32::from_le_bytes(*chunk))
            .collect();
        assert_eq!(words, [2, 0x0C, 100, 0x0A, 200, 0x0B]);
    }

    /// Presentation follows pacing and degrades to vsync without Immediate.
    #[test]
    fn present_mode_follows_pacing() {
        assert_eq!(present_mode(true, true), PresentMode::Fifo);
        assert_eq!(present_mode(false, true), PresentMode::Immediate);
        assert_eq!(present_mode(false, false), PresentMode::Fifo);
    }
}
