//! Pure presentation geometry for the wgpu sink.
//!
//! The NES picture is uploaded once as a logical 1x 256x240 RGBA texture and
//! drawn as one full-window quad with nearest sampling: the destination is
//! always the whole surface, so there is no letterboxing. This module owns the
//! arithmetic (window size from `--zoom`, texture/source dimensions, quad NDC
//! positions and UVs) so it can be tested without a GPU or a window.

use nes_core::nes::ppu::{VISIBLE_HEIGHT, VISIBLE_WIDTH};

/// Logical frame width in pixels: the PPU's visible width.
pub const FRAME_WIDTH: u32 = VISIBLE_WIDTH as u32;
/// Logical frame height in pixels: the PPU's visible height.
pub const FRAME_HEIGHT: u32 = VISIBLE_HEIGHT as u32;

/// One quad vertex: clip-space position plus texture coordinate.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct Vertex {
    pub position: [f32; 2],
    pub tex_coord: [f32; 2],
}

/// Everything the presenter needs to draw one frame: the fixed texture size,
/// the full source rectangle, the whole-surface destination, and the quad.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct PresentationGeometry {
    /// Uploaded texture dimensions (always the logical 1x frame).
    pub texture_size: (u32, u32),
    /// Source rectangle in texture pixels `(x, y, width, height)`.
    pub source: (f32, f32, f32, f32),
    /// Destination rectangle in surface pixels `(x, y, width, height)`.
    pub destination: (f32, f32, f32, f32),
    /// Two triangles covering `destination`, in draw order.
    pub quad: [Vertex; 6],
}

fn ndc_x(px: f32, width: u32) -> f32 {
    px / width as f32 * 2.0 - 1.0
}

fn ndc_y(py: f32, height: u32) -> f32 {
    1.0 - py / height as f32 * 2.0
}

/// Plan one full-window presentation for a surface of `surface` pixels.
///
/// A zero-sized surface (minimized window) is clamped to 1x1 so the caller
/// never configures a zero-sized swapchain.
pub fn geometry(surface: (u32, u32)) -> PresentationGeometry {
    let width = surface.0.max(1);
    let height = surface.1.max(1);
    let destination = (0.0, 0.0, width as f32, height as f32);
    let x0 = ndc_x(destination.0, width);
    let x1 = ndc_x(destination.0 + destination.2, width);
    // Top of the picture is the top of the window, which is +1 in clip space.
    let y0 = ndc_y(destination.1, height);
    let y1 = ndc_y(destination.1 + destination.3, height);
    let top_left = Vertex {
        position: [x0, y0],
        tex_coord: [0.0, 0.0],
    };
    let bottom_left = Vertex {
        position: [x0, y1],
        tex_coord: [0.0, 1.0],
    };
    let top_right = Vertex {
        position: [x1, y0],
        tex_coord: [1.0, 0.0],
    };
    let bottom_right = Vertex {
        position: [x1, y1],
        tex_coord: [1.0, 1.0],
    };
    PresentationGeometry {
        texture_size: (FRAME_WIDTH, FRAME_HEIGHT),
        source: (0.0, 0.0, FRAME_WIDTH as f32, FRAME_HEIGHT as f32),
        destination,
        quad: [
            top_left,
            bottom_left,
            top_right,
            top_right,
            bottom_left,
            bottom_right,
        ],
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn every_zoom_window_is_drawn_full_window_over_the_logical_frame() {
        // `--zoom N` still opens a `256*N x 240*N` window (WindowSpec), and the
        // wgpu geometry always maps the whole 1x texture onto that surface.
        let expected = [
            (1, 256, 240),
            (2, 512, 480),
            (3, 768, 720),
            (4, 1024, 960),
            (5, 1280, 1200),
            (6, 1536, 1440),
            (7, 1792, 1680),
            (8, 2048, 1920),
        ];
        for (zoom, width, height) in expected {
            let geometry = geometry((width, height));
            assert_eq!(
                geometry.destination,
                (0.0, 0.0, width as f32, height as f32),
                "zoom {zoom}"
            );
            assert_eq!(geometry.texture_size, (256, 240), "zoom {zoom}");
        }
    }

    #[test]
    fn texture_is_always_the_logical_frame_and_source_is_the_whole_texture() {
        for surface in [(256, 240), (512, 480), (1920, 1080), (1, 1)] {
            let geometry = geometry(surface);
            assert_eq!(geometry.texture_size, (256, 240), "surface {surface:?}");
            assert_eq!(geometry.source, (0.0, 0.0, 256.0, 240.0));
        }
    }

    #[test]
    fn destination_is_the_whole_surface_at_every_size() {
        for surface in [(1, 1), (256, 240), (512, 480), (1280, 720), (2048, 1920)] {
            let geometry = geometry(surface);
            assert_eq!(
                geometry.destination,
                (0.0, 0.0, surface.0 as f32, surface.1 as f32),
                "surface {surface:?}"
            );
        }
    }

    #[test]
    fn quad_covers_the_full_clip_space_with_top_down_texture_coordinates() {
        let geometry = geometry((512, 480));
        let expected = [
            Vertex {
                position: [-1.0, 1.0],
                tex_coord: [0.0, 0.0],
            },
            Vertex {
                position: [-1.0, -1.0],
                tex_coord: [0.0, 1.0],
            },
            Vertex {
                position: [1.0, 1.0],
                tex_coord: [1.0, 0.0],
            },
            Vertex {
                position: [1.0, 1.0],
                tex_coord: [1.0, 0.0],
            },
            Vertex {
                position: [-1.0, -1.0],
                tex_coord: [0.0, 1.0],
            },
            Vertex {
                position: [1.0, -1.0],
                tex_coord: [1.0, 1.0],
            },
        ];
        assert_eq!(geometry.quad, expected);
    }

    #[test]
    fn zero_sized_surface_is_clamped_to_one_pixel() {
        let geometry = geometry((0, 0));
        assert_eq!(geometry.destination, (0.0, 0.0, 1.0, 1.0));
    }
}
