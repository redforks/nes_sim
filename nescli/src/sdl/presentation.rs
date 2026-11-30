//! Pure presentation planning: what one frame puts on screen.
//!
//! [`plan`] is SDL-free and unit-testable without a window. It turns a rendered
//! frame, the overlay placements the caller wants shown, and the destination
//! (window) size into a [`FramePresentation`]: the frame bytes and dimensions,
//! the destination rectangle (the whole window), and the overlay placements
//! scaled from logical 1x coordinates into destination pixels. The SDL adapter
//! (`FramePresenter`) owns the reused frame texture and performs the upload and
//! the scaled copy.

use nes_core::nes::ppu::{TOTAL_PIXELS, VISIBLE_HEIGHT, VISIBLE_WIDTH};

/// A destination rectangle `(x, y, width, height)` in destination pixels.
pub type DstRect = (i32, i32, u32, u32);

/// One overlay icon placement.
///
/// `icon` indexes the overlay icon table; `dst` is in the frame's logical
/// 1x 256x240 coordinate space. [`plan`] scales it to destination pixels.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct OverlayPlacement {
    pub icon: usize,
    pub dst: DstRect,
}

/// Raw RGBA pixels for one overlay icon (the sprite-sheet crop).
///
/// The SDL adapter turns each of these into one texture the first time the
/// icon is needed and reuses it for the life of the canvas.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct OverlayIcon {
    pub bytes: Vec<u8>,
    pub width: u32,
    pub height: u32,
}

/// Everything one frame puts on screen, ready for the SDL adapter.
#[derive(Debug, Clone, PartialEq, Eq)]
#[cfg_attr(not(feature = "sdl"), allow(dead_code))]
pub struct FramePresentation<'a> {
    /// Raw RGBA bytes of the frame (`width * height * 4`).
    pub bytes: &'a [u8],
    /// Frame width in pixels (Zoom Factor applied).
    pub width: u32,
    /// Frame height in pixels (Zoom Factor applied).
    pub height: u32,
    /// Destination rectangle: the whole window.
    pub dst: DstRect,
    /// Overlay icons scaled to destination pixels, in draw order.
    pub overlays: Vec<OverlayPlacement>,
}

/// Compute the presentation for one frame.
///
/// The frame is scaled by SDL, so the destination rect is the whole window and
/// no pixel replication happens here. Overlay placements are given in logical
/// 1x 256x240 coordinates and are scaled by the destination size, independent
/// of the frame's Zoom Factor `N`.
#[cfg_attr(not(feature = "sdl"), allow(dead_code))]
pub fn plan<'a>(
    frame_bytes: &'a [u8],
    overlays: &'a [OverlayPlacement],
    dst_size: (u32, u32),
) -> FramePresentation<'a> {
    let scale_x = dst_size.0 as f64 / VISIBLE_WIDTH as f64;
    let scale_y = dst_size.1 as f64 / VISIBLE_HEIGHT as f64;
    let scaled_overlays = overlays
        .iter()
        .map(|p| OverlayPlacement {
            icon: p.icon,
            dst: (
                (p.dst.0 as f64 * scale_x).round() as i32,
                (p.dst.1 as f64 * scale_y).round() as i32,
                (p.dst.2 as f64 * scale_x).round() as u32,
                (p.dst.3 as f64 * scale_y).round() as u32,
            ),
        })
        .collect();
    FramePresentation {
        bytes: frame_bytes,
        width: VISIBLE_WIDTH as u32,
        height: VISIBLE_HEIGHT as u32,
        dst: (0, 0, dst_size.0, dst_size.1),
        overlays: scaled_overlays,
    }
}

/// Frame dims at zoom N: 256*N x 240*N.
///
/// Host-side upscale target (`Window Zoom`): the PPU stays 1x, SDL scales
/// the 1x frame with one nearest copy while recording/terminal upscale
/// host-side into this Nx scratch frame.
pub fn record_dims(zoom: u8) -> (usize, usize) {
    (
        VISIBLE_WIDTH as usize * zoom as usize,
        VISIBLE_HEIGHT as usize * zoom as usize,
    )
}

/// Expand 1x frame into Nx scratch, each pixel to NxN block.
#[inline]
pub fn upscale_into(src: &[u8], dst: &mut [u8], zoom: u8) {
    debug_assert_eq!(src.len(), TOTAL_PIXELS as usize * 4);
    let (rw, rh) = record_dims(zoom);
    debug_assert_eq!(dst.len(), rw * rh * 4);
    let src_stride = VISIBLE_WIDTH as usize * 4;
    let dst_stride = rw * 4;
    let z = zoom as usize;
    if z == 1 {
        dst.copy_from_slice(src);
        return;
    }
    // Fast paths: widen each 4-byte pixel to one 8-byte (z=2) or one
    // 16-byte (z=4) unaligned store via raw pointers, so the horizontal
    // pass issues no bounds checks and (for z=4) half the stores of a
    // dual-u64 loop. Pointers advance incrementally (no per-pixel
    // multiply) and 4 (z=2) / 2 (z=4) pixels are handled per iteration
    // to cut loop-branch overhead; 256 is divisible by 4 so the
    // remainder loop folds away. Vertical replication then uses bulk
    // `copy_nonoverlapping` row copies (doubling for z=4: 2 copies
    // instead of 3).
    if z == 2 || z == 4 {
        // SAFETY: debug_asserts above guarantee `src`/`dst` lengths;
        // all offsets below stay inside those lengths, source and
        // destination rows never overlap, and all accesses use
        // `read_unaligned`/`write_unaligned` so no alignment is assumed.
        unsafe {
            let mut srow = src.as_ptr();
            let mut drow = dst.as_mut_ptr();
            const W: usize = VISIBLE_WIDTH as usize;
            const H: usize = VISIBLE_HEIGHT as usize;
            debug_assert_eq!(W % 4, 0);
            if z == 2 {
                let dstep = 2 * dst_stride;
                for _ in 0..H {
                    let mut s = srow;
                    let mut d = drow;
                    for _ in 0..W / 4 {
                        let p0 = (s as *const u32).read_unaligned();
                        (d as *mut u64).write_unaligned((p0 as u64) | ((p0 as u64) << 32));
                        let p1 = (s.add(4) as *const u32).read_unaligned();
                        (d.add(8) as *mut u64).write_unaligned((p1 as u64) | ((p1 as u64) << 32));
                        let p2 = (s.add(8) as *const u32).read_unaligned();
                        (d.add(16) as *mut u64).write_unaligned((p2 as u64) | ((p2 as u64) << 32));
                        let p3 = (s.add(12) as *const u32).read_unaligned();
                        (d.add(24) as *mut u64).write_unaligned((p3 as u64) | ((p3 as u64) << 32));
                        s = s.add(16);
                        d = d.add(32);
                    }
                    for _ in 0..W % 4 {
                        let px = (s as *const u32).read_unaligned();
                        (d as *mut u64).write_unaligned((px as u64) | ((px as u64) << 32));
                        s = s.add(4);
                        d = d.add(8);
                    }
                    std::ptr::copy_nonoverlapping(drow, drow.add(dst_stride), dst_stride);
                    srow = srow.add(src_stride);
                    drow = drow.add(dstep);
                }
            } else {
                let dstep = 4 * dst_stride;
                for _ in 0..H {
                    let mut s = srow;
                    let mut d = drow;
                    for _ in 0..W / 2 {
                        let p0 = (s as *const u32).read_unaligned() as u128;
                        (d as *mut u128).write_unaligned(p0 | (p0 << 32) | (p0 << 64) | (p0 << 96));
                        let p1 = (s.add(4) as *const u32).read_unaligned() as u128;
                        (d.add(16) as *mut u128)
                            .write_unaligned(p1 | (p1 << 32) | (p1 << 64) | (p1 << 96));
                        s = s.add(8);
                        d = d.add(32);
                    }
                    for _ in 0..W % 2 {
                        let px = (s as *const u32).read_unaligned() as u128;
                        (d as *mut u128).write_unaligned(px | (px << 32) | (px << 64) | (px << 96));
                        s = s.add(4);
                        d = d.add(16);
                    }
                    std::ptr::copy_nonoverlapping(drow, drow.add(dst_stride), dst_stride);
                    std::ptr::copy_nonoverlapping(drow, drow.add(2 * dst_stride), 2 * dst_stride);
                    srow = srow.add(src_stride);
                    drow = drow.add(dstep);
                }
            }
        }
        return;
    }
    for y in 0..VISIBLE_HEIGHT as usize {
        let src_row = y * src_stride;
        let dst_row0 = y * z * dst_stride;
        // Expand horizontally once into the first destination row ...
        for x in 0..VISIBLE_WIDTH as usize {
            let pixel = &src[src_row + x * 4..][..4];
            let base = dst_row0 + x * z * 4;
            for dx in 0..z {
                dst[base + dx * 4..][..4].copy_from_slice(pixel);
            }
        }
        // ... then replicate that row vertically with bulk copies.
        for dy in 1..z {
            dst.copy_within(dst_row0..dst_row0 + dst_stride, dst_row0 + dy * dst_stride);
        }
    }
}

/// Shared blank-frame fixture for the presentation tests: one
/// transparent-black 256x240 RGBA frame, so dimension changes touch one
/// line. (Matches the PPU reset fill: transparent black, all zero bytes.)
#[cfg(test)]
pub(crate) fn blank_frame() -> Vec<u8> {
    use nes_core::nes::ppu::TOTAL_PIXELS;

    vec![0u8; TOTAL_PIXELS as usize * 4]
}

#[cfg(test)]
mod tests {
    use nes_core::nes::ppu::TOTAL_PIXELS;

    use super::*;

    /// The shared fixture: one transparent-black frame, so dimension
    /// changes touch one line.
    #[test]
    fn blank_frame_is_a_transparent_black_frame() {
        let frame = blank_frame();
        assert_eq!(frame.len(), TOTAL_PIXELS as usize * 4);
        assert!(frame.iter().all(|&b| b == 0));
    }

    #[test]
    fn one_x_frame_bytes_and_dimensions() {
        let mut frame = blank_frame();
        frame[0..4].copy_from_slice(&[1, 2, 3, 255]);
        let p = plan(&frame, &[], (512, 480));
        assert_eq!(p.width, 256);
        assert_eq!(p.height, 240);
        assert_eq!(p.bytes.len(), 256 * 240 * 4);
        assert_eq!(p.bytes[0..4], [1, 2, 3, 255]);
    }

    #[test]
    fn presentation_bytes_are_the_frame_bytes() {
        let mut frame = blank_frame();
        let idx = (2 + 3 * 256) * 4;
        frame[idx..idx + 4].copy_from_slice(&[9, 8, 7, 255]);
        let p = plan(&frame, &[], (1024, 960));
        assert_eq!(p.bytes, frame.as_slice());
    }

    #[test]
    fn destination_rect_is_the_whole_window() {
        let frame = blank_frame();
        let p = plan(&frame, &[], (1024, 960));
        assert_eq!(p.dst, (0, 0, 1024, 960));
    }

    #[test]
    fn no_overlays_makes_an_empty_list() {
        let frame = blank_frame();
        let p = plan(&frame, &[], (512, 480));
        assert!(p.overlays.is_empty());
    }

    #[test]
    fn overlays_scale_from_logical_to_destination() {
        let frame = blank_frame();
        let overlays = [
            OverlayPlacement {
                icon: 3,
                dst: (205, 222, 16, 16),
            },
            OverlayPlacement {
                icon: 0,
                dst: (238, 222, 16, 16),
            },
            OverlayPlacement {
                icon: 1,
                dst: (222, 222, 16, 16),
            },
        ];
        let p = plan(&frame, &overlays, (1024, 960));
        assert_eq!(
            p.overlays[0],
            OverlayPlacement {
                icon: 3,
                dst: (820, 888, 64, 64)
            }
        );
        assert_eq!(
            p.overlays[1],
            OverlayPlacement {
                icon: 0,
                dst: (952, 888, 64, 64)
            }
        );
        assert_eq!(
            p.overlays[2],
            OverlayPlacement {
                icon: 1,
                dst: (888, 888, 64, 64)
            }
        );
    }

    #[test]
    fn overlays_scale_at_two_x_window() {
        let frame = blank_frame();
        let overlays = [OverlayPlacement {
            icon: 5,
            dst: (205, 222, 16, 16),
        }];
        let p = plan(&frame, &overlays, (512, 480));
        assert_eq!(p.overlays[0].dst, (410, 444, 32, 32));
    }

    #[test]
    fn overlays_keep_draw_order() {
        let frame = blank_frame();
        let overlays = [
            OverlayPlacement {
                icon: 7,
                dst: (10, 10, 8, 8),
            },
            OverlayPlacement {
                icon: 11,
                dst: (20, 20, 8, 8),
            },
        ];
        let p = plan(&frame, &overlays, (1024, 960));
        assert_eq!(p.overlays[0].icon, 7);
        assert_eq!(p.overlays[1].icon, 11);
    }
}
