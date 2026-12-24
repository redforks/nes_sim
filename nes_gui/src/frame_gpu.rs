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

/// Every Video Filter pipeline: filter, pipeline label, shader entry point
/// (without the `_srgb` suffix added for sRGB target formats). Adding a
/// filter is one row here plus its entry point in `frame.wgsl`.
const PIPELINES: [(VideoFilter, &str, &str); 14] = [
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
    (VideoFilter::Xbr, "nes frame xBR pipeline", "fs_xbr"),
    (VideoFilter::TwoXSai, "nes frame 2xSaI pipeline", "fs_2xsai"),
    (
        VideoFilter::SuperTwoXSai,
        "nes frame Super 2xSaI pipeline",
        "fs_super_2xsai",
    ),
];

/// The GPU resources for the NES frame, owned by egui-wgpu's callback
/// resources because [`egui_wgpu::CallbackTrait::paint`] never sees the
/// `Renderer`.
pub(crate) struct FrameGpu {
    texture: wgpu::Texture,
    bind_group: wgpu::BindGroup,
    pipelines: Vec<(VideoFilter, wgpu::RenderPipeline)>,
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
        if let Some(error) = pollster::block_on(error_scope.pop()) {
            log::warn!("Video Filter pipeline unavailable ({error}); using the plain frame");
            return None;
        }
        Some(Self {
            texture,
            bind_group,
            pipelines,
        })
    }

    /// The bind group over the shared frame texture and sampler.
    #[cfg(test)]
    pub(crate) fn bind_group(&self) -> &wgpu::BindGroup {
        &self.bind_group
    }

    /// The pipeline for one Filter Selection.
    pub(crate) fn pipeline_for(&self, filter: VideoFilter) -> &wgpu::RenderPipeline {
        self.pipelines
            .iter()
            .find(|(built, _)| *built == filter)
            .map(|(_, pipeline)| pipeline)
            .expect("every filter has a pipeline")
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
        render_pass.set_bind_group(0, &gpu.bind_group, &[]);
        render_pass.draw(0..3, 0..1);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn every_filter_has_exactly_one_pipeline_spec() {
        assert_eq!(PIPELINES.len(), VideoFilter::ALL.len());
        for filter in VideoFilter::ALL {
            assert_eq!(
                PIPELINES
                    .iter()
                    .filter(|(built, _, _)| *built == filter)
                    .count(),
                1,
                "filter {filter:?}"
            );
        }
    }
}
