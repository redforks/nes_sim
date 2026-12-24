//! GPU resources for the NES frame: the owned wgpu texture and one render
//! pipeline per Video Filter, painted through egui-wgpu's callback resources.

use eframe::egui;
use eframe::{egui_wgpu, wgpu};

use crate::video_filter::VideoFilter;
use crate::{FRAME_HEIGHT, FRAME_WIDTH};

/// True for target formats whose writes are sRGB-encoded: the fragment shader
/// then decodes the gamma frame to linear and the hardware re-encodes it.
pub(crate) fn is_srgb(format: wgpu::TextureFormat) -> bool {
    matches!(
        format,
        wgpu::TextureFormat::Bgra8UnormSrgb | wgpu::TextureFormat::Rgba8UnormSrgb
    )
}

/// Every single-pass Video Filter pipeline: filter, pipeline label, shader
/// entry point (without the `_srgb` suffix added for sRGB target formats).
/// Adding a single-pass filter is one row here plus its entry point in
/// `frame.wgsl`. Multi-pass chain filters live in [`CHAINS`] instead:
/// their final stage is created there and [`FrameGpu::pipeline_for`]
/// resolves to it, so paint and the test harness treat every filter alike.
const PIPELINES: [(VideoFilter, &str, &str); 15] = [
    (
        VideoFilter::Off,
        "nes frame passthrough pipeline",
        "fs_main",
    ),
    (
        VideoFilter::CrtLite,
        "nes frame CRT-lite pipeline",
        "fs_crt_lite",
    ),
    (
        VideoFilter::Scanlines,
        "nes frame scanlines pipeline",
        "fs_scanlines",
    ),
    (
        VideoFilter::CrtArcade,
        "nes frame CRT-arcade pipeline",
        "fs_crt_arcade",
    ),
    (
        VideoFilter::LcdGrid,
        "nes frame LCD-grid pipeline",
        "fs_lcd_grid",
    ),
    (
        VideoFilter::Scale2x,
        "nes frame Scale2x pipeline",
        "fs_scale2x",
    ),
    (
        VideoFilter::Scale3x,
        "nes frame Scale3x pipeline",
        "fs_scale3x",
    ),
    (
        VideoFilter::Scale4x,
        "nes frame Scale4x pipeline",
        "fs_scale4x",
    ),
    (
        VideoFilter::SuperEagle,
        "nes frame Super Eagle pipeline",
        "fs_super_eagle",
    ),
    (VideoFilter::Hq2x, "nes frame HQ2x pipeline", "fs_hq2x"),
    (VideoFilter::Hq3x, "nes frame HQ3x pipeline", "fs_hq3x"),
    (VideoFilter::Hq4x, "nes frame HQ4x pipeline", "fs_hq4x"),
    (VideoFilter::Xbr, "nes frame xBR pipeline", "fs_xbr"),
    (VideoFilter::TwoXSai, "nes frame 2xSaI pipeline", "fs_2xsai"),
    (
        VideoFilter::SuperTwoXSai,
        "nes frame Super 2xSaI pipeline",
        "fs_super_2xsai",
    ),
];

/// Where a chain pass reads its primary input (binding 0) from.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum PassSource {
    /// The uploaded NES frame texture.
    Frame,
    /// The previous pass's intermediate texture.
    Previous,
}

/// Where a chain pass (or the final stage) reads its secondary input
/// (binding 2) from. `None` binds the frame texture as a dummy: passes
/// that never sample binding 2 still need a valid entry in the shared
/// three-binding chain layout.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum SecondarySource {
    None,
    /// The uploaded NES frame texture (the original, unfiltered frame).
    Frame,
    /// Another pass's intermediate texture, by pass index.
    Pass(usize),
}

/// One pass of a multi-pass chain: a fullscreen pass over the previous
/// intermediate (or the frame), writing its own intermediate texture at
/// its native size.
pub(crate) struct ChainPassSpec {
    pub(crate) label: &'static str,
    /// Shader entry point, used verbatim: chain passes never get an
    /// `_srgb` twin (their intermediate textures are never sRGB formats).
    pub(crate) entry_point: &'static str,
    /// Format of this pass's intermediate texture (and its pipeline's
    /// render target). Additive field for #389 ScaleFX (merger note:
    /// #390 may touch this struct too): Super xBR passes are all
    /// `Rgba8Unorm` (the pre-#389 hardcoded behaviour); ScaleFX passes
    /// 0-1 are `Rgba16Float` per its reference preset's
    /// `float_framebuffer` flags, passes 2-3 `Rgba8Unorm`.
    pub(crate) format: wgpu::TextureFormat,
    pub(crate) width: u32,
    pub(crate) height: u32,
    pub(crate) primary: PassSource,
    pub(crate) secondary: SecondarySource,
}

/// A multi-pass Video Filter: passes executed in order into native-size
/// intermediates, then a final stage at display resolution mixing the
/// last intermediate with the plain frame by the native-scale fade.
/// Data-driven so later chain filters (#389 ScaleFX, #390 xBR-Hybrid)
/// are additive: one more spec plus its shader entries.
pub(crate) struct ChainSpec {
    pub(crate) filter: VideoFilter,
    pub(crate) passes: &'static [ChainPassSpec],
    pub(crate) final_label: &'static str,
    /// Final entry point without `_srgb` (added for sRGB targets, whose
    /// format the final stage renders to).
    pub(crate) final_entry_point: &'static str,
    pub(crate) final_secondary: SecondarySource,
}

/// Super xBR chain (spec #382, ticket #388): pass0 (frame -> 256x240),
/// pass1 (pass0 out as primary + original frame as secondary -> 512x480),
/// pass2 (pass1 out -> 512x480), then the display-resolution final stage
/// (plain frame primary, pass2 out as secondary). The reference preset's
/// jinc pass is omitted; see the Super xBR section in `frame.wgsl`.
const SUPER_XBR_CHAIN: ChainSpec = ChainSpec {
    filter: VideoFilter::SuperXbr,
    passes: &[
        ChainPassSpec {
            label: "nes frame Super xBR pass0 pipeline",
            entry_point: "fs_super_xbr_pass0",
            format: wgpu::TextureFormat::Rgba8Unorm,
            width: FRAME_WIDTH as u32,
            height: FRAME_HEIGHT as u32,
            primary: PassSource::Frame,
            secondary: SecondarySource::None,
        },
        ChainPassSpec {
            label: "nes frame Super xBR pass1 pipeline",
            entry_point: "fs_super_xbr_pass1",
            format: wgpu::TextureFormat::Rgba8Unorm,
            width: FRAME_WIDTH as u32 * 2,
            height: FRAME_HEIGHT as u32 * 2,
            primary: PassSource::Previous,
            secondary: SecondarySource::Frame,
        },
        ChainPassSpec {
            label: "nes frame Super xBR pass2 pipeline",
            entry_point: "fs_super_xbr_pass2",
            format: wgpu::TextureFormat::Rgba8Unorm,
            width: FRAME_WIDTH as u32 * 2,
            height: FRAME_HEIGHT as u32 * 2,
            primary: PassSource::Previous,
            secondary: SecondarySource::None,
        },
    ],
    final_label: "nes frame Super xBR final pipeline",
    final_entry_point: "fs_super_xbr_final",
    final_secondary: SecondarySource::Pass(2),
};

/// ScaleFX chain (spec #382, ticket #389): the reference preset's
/// five passes with the fifth (3x output) as the display-resolution
/// final stage. Passes 0-3 run at the native 256x240 intermediate
/// size (only the final stage expands, to display resolution):
/// pass0 (frame -> float metrics), pass1 (metrics -> float corner
/// strengths), pass2 (strengths primary + pass0 metrics secondary ->
/// packed corner/edge/orientation flags), pass3 (flags -> subpixel
/// tags), then the final stage (pass3 tags as secondary; the frame
/// primary supplies the neighbour colours the tags select, per the
/// reference `PassPrev5Texture` = original frame). Pass formats:
/// float, float, unorm, unorm (see `ChainPassSpec::format`).
const SCALEFX_CHAIN: ChainSpec = ChainSpec {
    filter: VideoFilter::ScaleFx,
    passes: &[
        ChainPassSpec {
            label: "nes frame ScaleFX pass0 pipeline",
            entry_point: "fs_scalefx_pass0",
            format: wgpu::TextureFormat::Rgba16Float,
            width: FRAME_WIDTH as u32,
            height: FRAME_HEIGHT as u32,
            primary: PassSource::Frame,
            secondary: SecondarySource::None,
        },
        ChainPassSpec {
            label: "nes frame ScaleFX pass1 pipeline",
            entry_point: "fs_scalefx_pass1",
            format: wgpu::TextureFormat::Rgba16Float,
            width: FRAME_WIDTH as u32,
            height: FRAME_HEIGHT as u32,
            primary: PassSource::Previous,
            secondary: SecondarySource::None,
        },
        ChainPassSpec {
            label: "nes frame ScaleFX pass2 pipeline",
            entry_point: "fs_scalefx_pass2",
            format: wgpu::TextureFormat::Rgba8Unorm,
            width: FRAME_WIDTH as u32,
            height: FRAME_HEIGHT as u32,
            primary: PassSource::Previous,
            secondary: SecondarySource::Pass(0),
        },
        ChainPassSpec {
            label: "nes frame ScaleFX pass3 pipeline",
            entry_point: "fs_scalefx_pass3",
            format: wgpu::TextureFormat::Rgba8Unorm,
            width: FRAME_WIDTH as u32,
            height: FRAME_HEIGHT as u32,
            primary: PassSource::Previous,
            secondary: SecondarySource::None,
        },
    ],
    final_label: "nes frame ScaleFX final pipeline",
    final_entry_point: "fs_scalefx_final",
    final_secondary: SecondarySource::Pass(3),
};

/// xBR-Hybrid chain (spec #382, ticket #390): the reference preset applies
/// `2xbr-hybrid-v5-gamma.glsl` twice, source-relative: pass0 (frame ->
/// 512x480), pass1 (pass0 out -> 512x480, same size -- it does not compound
/// to 4x), then the display-resolution final stage (plain frame primary,
/// pass1 out as secondary). Both intermediates are `Rgba8Unorm` (the
/// `format` field #389 added to `ChainPassSpec`, set explicitly here).
const XBR_HYBRID_CHAIN: ChainSpec = ChainSpec {
    filter: VideoFilter::XbrHybrid,
    passes: &[
        ChainPassSpec {
            label: "nes frame xBR-Hybrid pass0 pipeline",
            entry_point: "fs_xbr_hybrid_pass0",
            format: wgpu::TextureFormat::Rgba8Unorm,
            width: FRAME_WIDTH as u32 * 2,
            height: FRAME_HEIGHT as u32 * 2,
            primary: PassSource::Frame,
            secondary: SecondarySource::None,
        },
        ChainPassSpec {
            label: "nes frame xBR-Hybrid pass1 pipeline",
            entry_point: "fs_xbr_hybrid_pass1",
            format: wgpu::TextureFormat::Rgba8Unorm,
            width: FRAME_WIDTH as u32 * 2,
            height: FRAME_HEIGHT as u32 * 2,
            primary: PassSource::Previous,
            secondary: SecondarySource::None,
        },
    ],
    final_label: "nes frame xBR-Hybrid final pipeline",
    final_entry_point: "fs_xbr_hybrid_final",
    final_secondary: SecondarySource::Pass(1),
};

/// Every chain Video Filter. A filter appears here xor in [`PIPELINES`].
const CHAINS: [&ChainSpec; 3] = [&SUPER_XBR_CHAIN, &SCALEFX_CHAIN, &XBR_HYBRID_CHAIN];

/// The chain spec for one Filter Selection, if it is a chain filter.
pub(crate) fn chain_spec_for(filter: VideoFilter) -> Option<&'static ChainSpec> {
    CHAINS.iter().find(|spec| spec.filter == filter).copied()
}

/// The texture view a secondary source resolves to (`None`/`Frame` bind
/// the plain frame texture: as the dummy entry passes that never sample
/// binding 2 need, and as the original frame pass1 needs).
fn resolve_secondary<'a>(
    source: SecondarySource,
    frame: &'a wgpu::TextureView,
    intermediates: &'a [wgpu::TextureView],
) -> &'a wgpu::TextureView {
    match source {
        SecondarySource::None | SecondarySource::Frame => frame,
        SecondarySource::Pass(index) => &intermediates[index],
    }
}

/// Runtime resources for one chain filter: pass and final pipelines, the
/// per-pass bind groups (resolved once from the spec), and the
/// intermediate textures each pass renders into.
struct ChainRuntime {
    spec: &'static ChainSpec,
    pass_pipelines: Vec<wgpu::RenderPipeline>,
    pass_bind_groups: Vec<wgpu::BindGroup>,
    final_pipeline: wgpu::RenderPipeline,
    final_bind_group: wgpu::BindGroup,
    intermediate_views: Vec<wgpu::TextureView>,
    // Kept alive for the views/bind groups above.
    _intermediates: Vec<wgpu::Texture>,
}

/// The GPU resources for the NES frame, owned by egui-wgpu's callback
/// resources because [`egui_wgpu::CallbackTrait::paint`] never sees the
/// `Renderer`.
pub(crate) struct FrameGpu {
    texture: wgpu::Texture,
    bind_group: wgpu::BindGroup,
    pipelines: Vec<(VideoFilter, wgpu::RenderPipeline)>,
    chains: Vec<ChainRuntime>,
}

impl FrameGpu {
    /// Build every filter pipeline for the window's target format, or `None`
    /// when wgpu rejects them: the caller then keeps the plain egui image. The
    /// single sample matches eframe's default `NativeOptions` (no MSAA).
    pub(crate) fn new(device: &wgpu::Device, target_format: wgpu::TextureFormat) -> Option<Self> {
        Self::from_shader(device, target_format, include_str!("frame.wgsl"))
    }

    /// [`Self::new`] with the shader injected, so a test can force a failure.
    pub(crate) fn from_shader(
        device: &wgpu::Device,
        target_format: wgpu::TextureFormat,
        source: &str,
    ) -> Option<Self> {
        // A validation error is reported to the error scope instead of
        // panicking, so a broken shader degrades to the plain frame.
        let error_scope = device.push_error_scope(wgpu::ErrorFilter::Validation);
        let shader = device.create_shader_module(wgpu::ShaderModuleDescriptor {
            label: Some("nes frame shader"),
            source: wgpu::ShaderSource::Wgsl(source.into()),
        });
        let bind_group_layout = device.create_bind_group_layout(&wgpu::BindGroupLayoutDescriptor {
            label: Some("nes frame bind group layout"),
            entries: &[
                wgpu::BindGroupLayoutEntry {
                    binding: 0,
                    visibility: wgpu::ShaderStages::FRAGMENT,
                    ty: wgpu::BindingType::Texture {
                        sample_type: wgpu::TextureSampleType::Float { filterable: true },
                        view_dimension: wgpu::TextureViewDimension::D2,
                        multisampled: false,
                    },
                    count: None,
                },
                wgpu::BindGroupLayoutEntry {
                    binding: 1,
                    visibility: wgpu::ShaderStages::FRAGMENT,
                    ty: wgpu::BindingType::Sampler(wgpu::SamplerBindingType::Filtering),
                    count: None,
                },
            ],
        });
        let texture = device.create_texture(&wgpu::TextureDescriptor {
            label: Some("nes frame texture"),
            size: wgpu::Extent3d {
                width: FRAME_WIDTH as u32,
                height: FRAME_HEIGHT as u32,
                depth_or_array_layers: 1,
            },
            mip_level_count: 1,
            sample_count: 1,
            dimension: wgpu::TextureDimension::D2,
            format: wgpu::TextureFormat::Rgba8Unorm,
            usage: wgpu::TextureUsages::TEXTURE_BINDING | wgpu::TextureUsages::COPY_DST,
            view_formats: &[],
        });
        let view = texture.create_view(&wgpu::TextureViewDescriptor::default());
        let sampler = device.create_sampler(&wgpu::SamplerDescriptor {
            label: Some("nes frame nearest sampler"),
            mag_filter: wgpu::FilterMode::Nearest,
            min_filter: wgpu::FilterMode::Nearest,
            mipmap_filter: wgpu::MipmapFilterMode::Nearest,
            ..Default::default()
        });
        let bind_group = device.create_bind_group(&wgpu::BindGroupDescriptor {
            label: Some("nes frame bind group"),
            layout: &bind_group_layout,
            entries: &[
                wgpu::BindGroupEntry {
                    binding: 0,
                    resource: wgpu::BindingResource::TextureView(&view),
                },
                wgpu::BindGroupEntry {
                    binding: 1,
                    resource: wgpu::BindingResource::Sampler(&sampler),
                },
            ],
        });
        let pipeline_layout = device.create_pipeline_layout(&wgpu::PipelineLayoutDescriptor {
            label: Some("nes frame pipeline layout"),
            bind_group_layouts: &[Some(&bind_group_layout)],
            immediate_size: 0,
        });
        let srgb = is_srgb(target_format);
        let pipelines = PIPELINES
            .iter()
            .map(|&(filter, label, entry_point)| {
                let entry_point = if srgb {
                    format!("{entry_point}_srgb")
                } else {
                    entry_point.to_owned()
                };
                (
                    filter,
                    Self::pipeline(
                        device,
                        &shader,
                        &pipeline_layout,
                        target_format,
                        label,
                        &entry_point,
                    ),
                )
            })
            .collect();
        // Chain resources share the same error scope (and thus the same
        // log-once plain-frame fallback in `Self::new`'s caller) as the
        // single-pass pipelines. The chain layout adds binding 2, the
        // secondary texture; chain passes render to their spec'd
        // intermediate formats (never sRGB) so they never need `_srgb`
        // twins, while the final stage renders to the window target.
        let chain_bind_group_layout =
            device.create_bind_group_layout(&wgpu::BindGroupLayoutDescriptor {
                label: Some("nes frame chain bind group layout"),
                entries: &[
                    wgpu::BindGroupLayoutEntry {
                        binding: 0,
                        visibility: wgpu::ShaderStages::FRAGMENT,
                        ty: wgpu::BindingType::Texture {
                            sample_type: wgpu::TextureSampleType::Float { filterable: true },
                            view_dimension: wgpu::TextureViewDimension::D2,
                            multisampled: false,
                        },
                        count: None,
                    },
                    wgpu::BindGroupLayoutEntry {
                        binding: 1,
                        visibility: wgpu::ShaderStages::FRAGMENT,
                        ty: wgpu::BindingType::Sampler(wgpu::SamplerBindingType::Filtering),
                        count: None,
                    },
                    wgpu::BindGroupLayoutEntry {
                        binding: 2,
                        visibility: wgpu::ShaderStages::FRAGMENT,
                        ty: wgpu::BindingType::Texture {
                            sample_type: wgpu::TextureSampleType::Float { filterable: true },
                            view_dimension: wgpu::TextureViewDimension::D2,
                            multisampled: false,
                        },
                        count: None,
                    },
                ],
            });
        let chain_pipeline_layout =
            device.create_pipeline_layout(&wgpu::PipelineLayoutDescriptor {
                label: Some("nes frame chain pipeline layout"),
                bind_group_layouts: &[Some(&chain_bind_group_layout)],
                immediate_size: 0,
            });
        let chain_bind_group =
            |primary: &wgpu::TextureView, secondary: &wgpu::TextureView| -> wgpu::BindGroup {
                device.create_bind_group(&wgpu::BindGroupDescriptor {
                    label: Some("nes frame chain bind group"),
                    layout: &chain_bind_group_layout,
                    entries: &[
                        wgpu::BindGroupEntry {
                            binding: 0,
                            resource: wgpu::BindingResource::TextureView(primary),
                        },
                        wgpu::BindGroupEntry {
                            binding: 1,
                            resource: wgpu::BindingResource::Sampler(&sampler),
                        },
                        wgpu::BindGroupEntry {
                            binding: 2,
                            resource: wgpu::BindingResource::TextureView(secondary),
                        },
                    ],
                })
            };
        let chains = CHAINS
            .iter()
            .map(|spec| {
                let intermediates: Vec<wgpu::Texture> = spec
                    .passes
                    .iter()
                    .map(|pass| {
                        device.create_texture(&wgpu::TextureDescriptor {
                            label: Some(pass.label),
                            size: wgpu::Extent3d {
                                width: pass.width,
                                height: pass.height,
                                depth_or_array_layers: 1,
                            },
                            mip_level_count: 1,
                            sample_count: 1,
                            dimension: wgpu::TextureDimension::D2,
                            format: pass.format,
                            usage: wgpu::TextureUsages::RENDER_ATTACHMENT
                                | wgpu::TextureUsages::TEXTURE_BINDING,
                            view_formats: &[],
                        })
                    })
                    .collect();
                let intermediate_views: Vec<wgpu::TextureView> = intermediates
                    .iter()
                    .map(|texture| texture.create_view(&wgpu::TextureViewDescriptor::default()))
                    .collect();
                let pass_pipelines = spec
                    .passes
                    .iter()
                    .map(|pass| {
                        Self::pipeline(
                            device,
                            &shader,
                            &chain_pipeline_layout,
                            pass.format,
                            pass.label,
                            pass.entry_point,
                        )
                    })
                    .collect();
                let pass_bind_groups = spec
                    .passes
                    .iter()
                    .enumerate()
                    .map(|(index, pass)| {
                        let primary = match pass.primary {
                            PassSource::Frame => &view,
                            PassSource::Previous => &intermediate_views[index - 1],
                        };
                        let secondary =
                            resolve_secondary(pass.secondary, &view, &intermediate_views);
                        chain_bind_group(primary, secondary)
                    })
                    .collect();
                let final_entry_point = if srgb {
                    format!("{}_srgb", spec.final_entry_point)
                } else {
                    spec.final_entry_point.to_owned()
                };
                let final_pipeline = Self::pipeline(
                    device,
                    &shader,
                    &chain_pipeline_layout,
                    target_format,
                    spec.final_label,
                    &final_entry_point,
                );
                let final_secondary =
                    resolve_secondary(spec.final_secondary, &view, &intermediate_views);
                let final_bind_group = chain_bind_group(&view, final_secondary);
                ChainRuntime {
                    spec,
                    pass_pipelines,
                    pass_bind_groups,
                    final_pipeline,
                    final_bind_group,
                    intermediate_views,
                    _intermediates: intermediates,
                }
            })
            .collect();
        if let Some(error) = pollster::block_on(error_scope.pop()) {
            log::warn!("Video Filter pipeline unavailable ({error}); using the plain frame");
            return None;
        }
        Some(Self {
            texture,
            bind_group,
            pipelines,
            chains,
        })
    }

    /// The runtime resources for one chain filter, if it is a chain.
    fn chain_runtime(&self, filter: VideoFilter) -> Option<&ChainRuntime> {
        self.chains.iter().find(|chain| chain.spec.filter == filter)
    }

    /// Whether this Filter Selection runs as a multi-pass chain.
    pub(crate) fn has_chain(&self, filter: VideoFilter) -> bool {
        chain_spec_for(filter).is_some() && self.chain_runtime(filter).is_some()
    }

    /// The display-resolution pipeline for one Filter Selection: a chain
    /// filter's final stage, otherwise its single-pass pipeline.
    pub(crate) fn pipeline_for(&self, filter: VideoFilter) -> &wgpu::RenderPipeline {
        if let Some(chain) = self.chain_runtime(filter) {
            return &chain.final_pipeline;
        }
        self.pipelines
            .iter()
            .find(|(built, _)| *built == filter)
            .map(|(_, pipeline)| pipeline)
            .expect("every filter has a pipeline")
    }

    /// The bind group for one Filter Selection at display resolution: a
    /// chain filter's final-stage group (plain frame + last intermediate),
    /// otherwise the shared single-pass group.
    pub(crate) fn bind_group_for(&self, filter: VideoFilter) -> &wgpu::BindGroup {
        if let Some(chain) = self.chain_runtime(filter) {
            return &chain.final_bind_group;
        }
        &self.bind_group
    }

    /// Execute a chain filter's passes into their native-size
    /// intermediates. Must run (on the queue) before the paint callback
    /// draws the final stage, which samples the last intermediate: the
    /// callback itself has no device or queue. A filter with no chain is
    /// a no-op. Returns whether a chain ran.
    pub(crate) fn execute_chain(
        &self,
        device: &wgpu::Device,
        queue: &wgpu::Queue,
        filter: VideoFilter,
    ) -> bool {
        let Some(chain) = self.chain_runtime(filter) else {
            return false;
        };
        let mut encoder = device.create_command_encoder(&wgpu::CommandEncoderDescriptor::default());
        for (index, pass) in chain.spec.passes.iter().enumerate() {
            let mut render_pass = encoder.begin_render_pass(&wgpu::RenderPassDescriptor {
                label: Some(pass.label),
                color_attachments: &[Some(wgpu::RenderPassColorAttachment {
                    view: &chain.intermediate_views[index],
                    resolve_target: None,
                    ops: wgpu::Operations {
                        load: wgpu::LoadOp::Clear(wgpu::Color::TRANSPARENT),
                        store: wgpu::StoreOp::Store,
                    },
                    depth_slice: None,
                })],
                depth_stencil_attachment: None,
                timestamp_writes: None,
                occlusion_query_set: None,
                multiview_mask: None,
            });
            render_pass.set_pipeline(&chain.pass_pipelines[index]);
            render_pass.set_bind_group(0, &chain.pass_bind_groups[index], &[]);
            render_pass.draw(0..3, 0..1);
        }
        queue.submit([encoder.finish()]);
        true
    }

    /// One fullscreen-triangle pipeline over the shared frame bind group.
    pub(crate) fn pipeline(
        device: &wgpu::Device,
        shader: &wgpu::ShaderModule,
        pipeline_layout: &wgpu::PipelineLayout,
        target_format: wgpu::TextureFormat,
        label: &str,
        entry_point: &str,
    ) -> wgpu::RenderPipeline {
        device.create_render_pipeline(&wgpu::RenderPipelineDescriptor {
            label: Some(label),
            layout: Some(pipeline_layout),
            vertex: wgpu::VertexState {
                module: shader,
                entry_point: Some("vs_main"),
                compilation_options: wgpu::PipelineCompilationOptions::default(),
                buffers: &[],
            },
            primitive: wgpu::PrimitiveState {
                topology: wgpu::PrimitiveTopology::TriangleList,
                ..Default::default()
            },
            depth_stencil: None,
            multisample: wgpu::MultisampleState::default(),
            fragment: Some(wgpu::FragmentState {
                module: shader,
                entry_point: Some(entry_point),
                compilation_options: wgpu::PipelineCompilationOptions::default(),
                targets: &[Some(wgpu::ColorTargetState {
                    format: target_format,
                    blend: Some(wgpu::BlendState::REPLACE),
                    write_mask: wgpu::ColorWrites::ALL,
                })],
            }),
            multiview_mask: None,
            cache: None,
        })
    }

    /// Copy the latest RGBA frame into the owned texture. Called in the UI pass
    /// before the callback is painted, so this same pass samples it.
    pub(crate) fn upload(&self, queue: &wgpu::Queue, rgba: &[u8]) {
        queue.write_texture(
            wgpu::TexelCopyTextureInfo {
                texture: &self.texture,
                mip_level: 0,
                origin: wgpu::Origin3d::ZERO,
                aspect: wgpu::TextureAspect::All,
            },
            rgba,
            wgpu::TexelCopyBufferLayout {
                offset: 0,
                bytes_per_row: Some((FRAME_WIDTH * 4) as u32),
                rows_per_image: Some(FRAME_HEIGHT as u32),
            },
            wgpu::Extent3d {
                width: FRAME_WIDTH as u32,
                height: FRAME_HEIGHT as u32,
                depth_or_array_layers: 1,
            },
        );
    }
}

/// The frame paint callback: draw the owned frame texture over its rect with
/// the selected Video Filter. It carries no geometry: egui sets the viewport
/// to the callback rect.
pub(crate) struct FrameCallback {
    pub(crate) filter: VideoFilter,
}

impl egui_wgpu::CallbackTrait for FrameCallback {
    fn paint(
        &self,
        _info: egui::PaintCallbackInfo,
        render_pass: &mut wgpu::RenderPass<'static>,
        callback_resources: &egui_wgpu::CallbackResources,
    ) {
        let Some(gpu) = callback_resources.get::<FrameGpu>() else {
            return;
        };
        render_pass.set_pipeline(gpu.pipeline_for(self.filter));
        render_pass.set_bind_group(0, gpu.bind_group_for(self.filter), &[]);
        render_pass.draw(0..3, 0..1);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn every_filter_has_exactly_one_pipeline_spec() {
        // Single-pass filters own one `PIPELINES` row; chain filters own
        // one `CHAINS` spec (whose final stage is their pipeline) instead.
        for filter in VideoFilter::ALL {
            let single = PIPELINES
                .iter()
                .filter(|(built, _, _)| *built == filter)
                .count();
            let chain = CHAINS.iter().filter(|spec| spec.filter == filter).count();
            assert_eq!(single + chain, 1, "filter {filter:?}");
        }
    }

    #[test]
    fn chain_specs_are_well_formed() {
        // The data-driven seam later chain filters (#389/#390) reuse: a
        // pass may only read the previous intermediate as its primary
        // input (pass 0 reads the frame), secondary pass references must
        // point at an existing pass, and the final secondary must name
        // the last pass.
        for spec in CHAINS {
            assert!(!spec.passes.is_empty(), "chain for {:?}", spec.filter);
            for (index, pass) in spec.passes.iter().enumerate() {
                if index == 0 {
                    assert_eq!(pass.primary, PassSource::Frame);
                }
                if let SecondarySource::Pass(other) = pass.secondary {
                    assert!(other < spec.passes.len(), "pass {index} secondary");
                }
            }
            assert_eq!(
                spec.final_secondary,
                SecondarySource::Pass(spec.passes.len() - 1)
            );
        }
    }
}
