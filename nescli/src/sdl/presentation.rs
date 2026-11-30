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
    let z = zoom as usize;
    if z == 1 {
        dst.copy_from_slice(src);
        return;
    }
    if z == 2 {
        upscale_z2(src, dst);
        return;
    }
    if z == 4 {
        upscale_z4(src, dst);
        return;
    }
    let src_stride = VISIBLE_WIDTH as usize * 4;
    let dst_stride = rw * 4;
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

/// z=2 dispatch: AVX2 (8px/iter) when present, else SSE2 (8px/iter as
/// 2x128-bit) on x86_64; NEON on aarch64; u64 scalar elsewhere.
fn upscale_z2(src: &[u8], dst: &mut [u8]) {
    #[cfg(target_arch = "x86_64")]
    {
        // SAFETY: `upscale_into` debug-asserts exact 1x/2x lengths, so
        // the row pointers below stay in-bounds and rows never overlap.
        unsafe {
            if std::is_x86_feature_detected!("avx2") {
                upscale_z2_avx2(src.as_ptr(), dst.as_mut_ptr());
            } else {
                upscale_z2_sse2(src.as_ptr(), dst.as_mut_ptr());
            }
        }
    }
    #[cfg(target_arch = "aarch64")]
    {
        // SAFETY: same lengths as above; NEON is mandatory on aarch64.
        unsafe {
            upscale_z2_neon(src.as_ptr(), dst.as_mut_ptr());
        }
        return;
    }
    #[cfg(not(any(target_arch = "x86_64", target_arch = "aarch64")))]
    {
        // SAFETY: same lengths as above.
        unsafe {
            upscale_z2_scalar(src.as_ptr(), dst.as_mut_ptr());
        }
    }
}

/// z=4 dispatch: SSE2 on x86_64 (AVX2 lane shuffles buy nothing here),
/// NEON on aarch64, u128 scalar elsewhere.
fn upscale_z4(src: &[u8], dst: &mut [u8]) {
    #[cfg(target_arch = "x86_64")]
    {
        // SAFETY: `upscale_into` debug-asserts exact 1x/4x lengths.
        unsafe {
            upscale_z4_sse2(src.as_ptr(), dst.as_mut_ptr());
        }
    }
    #[cfg(target_arch = "aarch64")]
    {
        // SAFETY: same lengths; NEON mandatory on aarch64.
        unsafe {
            upscale_z4_neon(src.as_ptr(), dst.as_mut_ptr());
        }
        return;
    }
    #[cfg(not(any(target_arch = "x86_64", target_arch = "aarch64")))]
    {
        // SAFETY: same lengths.
        unsafe {
            upscale_z4_scalar(src.as_ptr(), dst.as_mut_ptr());
        }
    }
}

/// Scalar z=2 fallback: one u64 store replicates one pixel.
/// Used on non-x86/non-ARM targets; x86/ARM use SIMD below.
#[allow(dead_code)]
unsafe fn upscale_z2_scalar(src: *const u8, dst: *mut u8) {
    unsafe {
        const W: usize = VISIBLE_WIDTH as usize;
        const H: usize = VISIBLE_HEIGHT as usize;
        const SRC_STRIDE: usize = W * 4;
        const DST_STRIDE: usize = W * 2 * 4;
        const DSTEP: usize = 2 * DST_STRIDE;
        let mut srow = src;
        let mut drow = dst;
        for _ in 0..H {
            let mut s = srow;
            let mut d = drow;
            for _ in 0..W {
                let px = (s as *const u32).read_unaligned();
                (d as *mut u64).write_unaligned((px as u64) | ((px as u64) << 32));
                s = s.add(4);
                d = d.add(8);
            }
            std::ptr::copy_nonoverlapping(drow, drow.add(DST_STRIDE), DST_STRIDE);
            srow = srow.add(SRC_STRIDE);
            drow = drow.add(DSTEP);
        }
    }
}

/// Scalar z=4 fallback: one u128 store replicates one pixel.
#[allow(dead_code)]
unsafe fn upscale_z4_scalar(src: *const u8, dst: *mut u8) {
    unsafe {
        const W: usize = VISIBLE_WIDTH as usize;
        const H: usize = VISIBLE_HEIGHT as usize;
        const SRC_STRIDE: usize = W * 4;
        const DST_STRIDE: usize = W * 4 * 4;
        const DSTEP: usize = 4 * DST_STRIDE;
        let mut srow = src;
        let mut drow = dst;
        for _ in 0..H {
            let mut s = srow;
            let mut d = drow;
            for _ in 0..W {
                let px = (s as *const u32).read_unaligned() as u128;
                (d as *mut u128).write_unaligned(px | (px << 32) | (px << 64) | (px << 96));
                s = s.add(4);
                d = d.add(16);
            }
            std::ptr::copy_nonoverlapping(drow, drow.add(DST_STRIDE), DST_STRIDE);
            std::ptr::copy_nonoverlapping(drow, drow.add(2 * DST_STRIDE), 2 * DST_STRIDE);
            srow = srow.add(SRC_STRIDE);
            drow = drow.add(DSTEP);
        }
    }
}

/// x86_64 z=2 SSE2: 8 source pixels per iteration as 2x128-bit groups.
/// One 16B load fans out via `punpckldq`/`punpckhdq` into two 16B
/// stores, so 8px costs 2 loads + 4 stores.
#[cfg(target_arch = "x86_64")]
unsafe fn upscale_z2_sse2(src: *const u8, dst: *mut u8) {
    unsafe {
        use std::arch::x86_64::*;
        const W: usize = VISIBLE_WIDTH as usize;
        const H: usize = VISIBLE_HEIGHT as usize;
        const SRC_STRIDE: usize = W * 4;
        const DST_STRIDE: usize = W * 2 * 4;
        const DSTEP: usize = 2 * DST_STRIDE;
        // SAFETY: caller guarantees full 1x/2x rows; all offsets below
        // stay in-bounds, rows never overlap, unaligned ops need no
        // alignment. W=256 is divisible by 8 so the tail folds away.
        let mut srow = src;
        let mut drow = dst;
        for _ in 0..H {
            let mut s = srow;
            let mut d = drow;
            for _ in 0..W / 8 {
                let v0 = _mm_loadu_si128(s as *const __m128i);
                let v1 = _mm_loadu_si128(s.add(16) as *const __m128i);
                _mm_storeu_si128(d as *mut __m128i, _mm_unpacklo_epi32(v0, v0));
                _mm_storeu_si128(d.add(16) as *mut __m128i, _mm_unpackhi_epi32(v0, v0));
                _mm_storeu_si128(d.add(32) as *mut __m128i, _mm_unpacklo_epi32(v1, v1));
                _mm_storeu_si128(d.add(48) as *mut __m128i, _mm_unpackhi_epi32(v1, v1));
                s = s.add(32);
                d = d.add(64);
            }
            for _ in 0..W % 8 {
                let px = (s as *const u32).read_unaligned();
                (d as *mut u64).write_unaligned((px as u64) | ((px as u64) << 32));
                s = s.add(4);
                d = d.add(8);
            }
            std::ptr::copy_nonoverlapping(drow, drow.add(DST_STRIDE), DST_STRIDE);
            srow = srow.add(SRC_STRIDE);
            drow = drow.add(DSTEP);
        }
    }
}

/// x86_64 z=2 AVX2: 8 source pixels per iteration as one 256-bit group.
/// `vpunpckldq`/`vpunpckhdq` are lane-local, so two `vpermute2x128`
/// fix the lanes into linear `[a a b b c c d d]` / `[e e f f g g h h]`
/// 32B stores. Costs 1 load + 2 stores + 4 shuffles per 8px.
#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
unsafe fn upscale_z2_avx2(src: *const u8, dst: *mut u8) {
    unsafe {
        use std::arch::x86_64::*;
        const W: usize = VISIBLE_WIDTH as usize;
        const H: usize = VISIBLE_HEIGHT as usize;
        const SRC_STRIDE: usize = W * 4;
        const DST_STRIDE: usize = W * 2 * 4;
        const DSTEP: usize = 2 * DST_STRIDE;
        // SAFETY: same bounds as the SSE2 path; AVX2 guarded by the
        // runtime `is_x86_feature_detected!("avx2")` check in `upscale_z2`.
        let mut srow = src;
        let mut drow = dst;
        for _ in 0..H {
            let mut s = srow;
            let mut d = drow;
            for _ in 0..W / 8 {
                let v = _mm256_loadu_si256(s as *const __m256i);
                let lo = _mm256_unpacklo_epi32(v, v);
                let hi = _mm256_unpackhi_epi32(v, v);
                _mm256_storeu_si256(d as *mut __m256i, _mm256_permute2x128_si256(lo, hi, 0x20));
                _mm256_storeu_si256(
                    d.add(32) as *mut __m256i,
                    _mm256_permute2x128_si256(lo, hi, 0x31),
                );
                s = s.add(32);
                d = d.add(64);
            }
            for _ in 0..W % 8 {
                let px = (s as *const u32).read_unaligned();
                (d as *mut u64).write_unaligned((px as u64) | ((px as u64) << 32));
                s = s.add(4);
                d = d.add(8);
            }
            std::ptr::copy_nonoverlapping(drow, drow.add(DST_STRIDE), DST_STRIDE);
            srow = srow.add(SRC_STRIDE);
            drow = drow.add(DSTEP);
        }
    }
}

/// x86_64 z=4 SSE2: 8 source pixels per iteration as 2x128-bit groups.
/// One 16B load fans out via four `pshufd` into four 16B stores
/// (`[a a a a] [b b b b] [c c c c] [d d d d]`), so 8px costs 2 loads +
/// 8 stores. No AVX2 path: the 256-bit lane split needs an extra fixup
/// for one saved load per 8px.
#[cfg(target_arch = "x86_64")]
unsafe fn upscale_z4_sse2(src: *const u8, dst: *mut u8) {
    unsafe {
        use std::arch::x86_64::*;
        const W: usize = VISIBLE_WIDTH as usize;
        const H: usize = VISIBLE_HEIGHT as usize;
        const SRC_STRIDE: usize = W * 4;
        const DST_STRIDE: usize = W * 4 * 4;
        const DSTEP: usize = 4 * DST_STRIDE;
        // SAFETY: same bounds as above; W=256 divisible by 8.
        let mut srow = src;
        let mut drow = dst;
        for _ in 0..H {
            let mut s = srow;
            let mut d = drow;
            for _ in 0..W / 8 {
                let v0 = _mm_loadu_si128(s as *const __m128i);
                let v1 = _mm_loadu_si128(s.add(16) as *const __m128i);
                _mm_storeu_si128(d as *mut __m128i, _mm_shuffle_epi32(v0, 0x00));
                _mm_storeu_si128(d.add(16) as *mut __m128i, _mm_shuffle_epi32(v0, 0x55));
                _mm_storeu_si128(d.add(32) as *mut __m128i, _mm_shuffle_epi32(v0, 0xAA));
                _mm_storeu_si128(d.add(48) as *mut __m128i, _mm_shuffle_epi32(v0, 0xFF));
                _mm_storeu_si128(d.add(64) as *mut __m128i, _mm_shuffle_epi32(v1, 0x00));
                _mm_storeu_si128(d.add(80) as *mut __m128i, _mm_shuffle_epi32(v1, 0x55));
                _mm_storeu_si128(d.add(96) as *mut __m128i, _mm_shuffle_epi32(v1, 0xAA));
                _mm_storeu_si128(d.add(112) as *mut __m128i, _mm_shuffle_epi32(v1, 0xFF));
                s = s.add(32);
                d = d.add(128);
            }
            for _ in 0..W % 8 {
                let px = (s as *const u32).read_unaligned() as u128;
                (d as *mut u128).write_unaligned(px | (px << 32) | (px << 64) | (px << 96));
                s = s.add(4);
                d = d.add(16);
            }
            std::ptr::copy_nonoverlapping(drow, drow.add(DST_STRIDE), DST_STRIDE);
            std::ptr::copy_nonoverlapping(drow, drow.add(2 * DST_STRIDE), 2 * DST_STRIDE);
            srow = srow.add(SRC_STRIDE);
            drow = drow.add(DSTEP);
        }
    }
}

/// aarch64 z=2 NEON: `zip1`/`zip2` duplicate each lane pair.
/// NEON is mandatory on aarch64, no runtime check.
#[cfg(target_arch = "aarch64")]
unsafe fn upscale_z2_neon(src: *const u8, dst: *mut u8) {
    unsafe {
        use std::arch::aarch64::*;
        const W: usize = VISIBLE_WIDTH as usize;
        const H: usize = VISIBLE_HEIGHT as usize;
        const SRC_STRIDE: usize = W * 4;
        const DST_STRIDE: usize = W * 2 * 4;
        const DSTEP: usize = 2 * DST_STRIDE;
        // SAFETY: same bounds as above.
        let mut srow = src;
        let mut drow = dst;
        for _ in 0..H {
            let mut s = srow;
            let mut d = drow;
            for _ in 0..W / 4 {
                let v = vld1q_u32(s as *const u32);
                vst1q_u32(d as *mut u32, vzip1q_u32(v, v));
                vst1q_u32(d.add(16) as *mut u32, vzip2q_u32(v, v));
                s = s.add(16);
                d = d.add(32);
            }
            std::ptr::copy_nonoverlapping(drow, drow.add(DST_STRIDE), DST_STRIDE);
            srow = srow.add(SRC_STRIDE);
            drow = drow.add(DSTEP);
        }
    }
}

/// aarch64 z=4 NEON: `dup lane` broadcasts one pixel to four.
#[cfg(target_arch = "aarch64")]
unsafe fn upscale_z4_neon(src: *const u8, dst: *mut u8) {
    unsafe {
        use std::arch::aarch64::*;
        const W: usize = VISIBLE_WIDTH as usize;
        const H: usize = VISIBLE_HEIGHT as usize;
        const SRC_STRIDE: usize = W * 4;
        const DST_STRIDE: usize = W * 4 * 4;
        const DSTEP: usize = 4 * DST_STRIDE;
        // SAFETY: same bounds as above.
        let mut srow = src;
        let mut drow = dst;
        for _ in 0..H {
            let mut s = srow;
            let mut d = drow;
            for _ in 0..W / 4 {
                let v = vld1q_u32(s as *const u32);
                vst1q_u32(d as *mut u32, vdupq_laneq_u32(v, 0));
                vst1q_u32(d.add(16) as *mut u32, vdupq_laneq_u32(v, 1));
                vst1q_u32(d.add(32) as *mut u32, vdupq_laneq_u32(v, 2));
                vst1q_u32(d.add(48) as *mut u32, vdupq_laneq_u32(v, 3));
                s = s.add(16);
                d = d.add(64);
            }
            std::ptr::copy_nonoverlapping(drow, drow.add(DST_STRIDE), DST_STRIDE);
            std::ptr::copy_nonoverlapping(drow, drow.add(2 * DST_STRIDE), 2 * DST_STRIDE);
            srow = srow.add(SRC_STRIDE);
            drow = drow.add(DSTEP);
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

    fn distinct_frame() -> Vec<u8> {
        // Distinct colour per logical pixel, so any replication or lane
        // mistake changes the comparison.
        let mut frame = blank_frame();
        for y in 0..240usize {
            for x in 0..256usize {
                let idx = (y * 256 + x) * 4;
                frame[idx..idx + 4].copy_from_slice(&[
                    (x.wrapping_mul(3)) as u8,
                    (y.wrapping_mul(5)) as u8,
                    (x ^ y) as u8,
                    255,
                ]);
            }
        }
        frame
    }

    fn assert_nxn_replication(frame: &[u8], dst: &[u8], zoom: u8) {
        let z = zoom as usize;
        let dst_stride = 256 * z * 4;
        for y in 0..240usize {
            for x in 0..256usize {
                let want = &frame[(y * 256 + x) * 4..][..4];
                for dy in 0..z {
                    let base = ((y * z + dy) * dst_stride) + x * z * 4;
                    for dx in 0..z {
                        assert_eq!(
                            &dst[base + dx * 4..][..4],
                            want,
                            "pixel ({x},{y}) block ({dx},{dy}) at z={zoom}"
                        );
                    }
                }
            }
        }
    }

    #[test]
    fn upscale_replicates_each_pixel_into_nxn_block() {
        let frame = distinct_frame();
        for zoom in [1u8, 2, 3, 4, 5] {
            let (rw, rh) = record_dims(zoom);
            let mut dst = vec![0u8; rw * rh * 4];
            upscale_into(&frame, &mut dst, zoom);
            assert_nxn_replication(&frame, &dst, zoom);
        }
    }

    #[cfg(target_arch = "x86_64")]
    #[test]
    fn sse2_paths_match_scalar() {
        let frame = distinct_frame();
        let (rw2, rh2) = record_dims(2);
        let mut expect = vec![0u8; rw2 * rh2 * 4];
        let mut actual = vec![0u8; rw2 * rh2 * 4];
        // SAFETY: exact 1x/2x lengths; pointers stay in-bounds.
        unsafe {
            upscale_z2_scalar(frame.as_ptr(), expect.as_mut_ptr());
            upscale_z2_sse2(frame.as_ptr(), actual.as_mut_ptr());
        }
        assert_eq!(actual, expect);
        let (rw4, rh4) = record_dims(4);
        let mut expect = vec![0u8; rw4 * rh4 * 4];
        let mut actual = vec![0u8; rw4 * rh4 * 4];
        // SAFETY: exact 1x/4x lengths.
        unsafe {
            upscale_z4_scalar(frame.as_ptr(), expect.as_mut_ptr());
            upscale_z4_sse2(frame.as_ptr(), actual.as_mut_ptr());
        }
        assert_eq!(actual, expect);
    }

    #[cfg(target_arch = "x86_64")]
    #[test]
    fn avx2_z2_matches_scalar() {
        if !std::is_x86_feature_detected!("avx2") {
            return;
        }
        let frame = distinct_frame();
        let (rw, rh) = record_dims(2);
        let mut expect = vec![0u8; rw * rh * 4];
        let mut actual = vec![0u8; rw * rh * 4];
        // SAFETY: guarded by the runtime check above.
        unsafe {
            upscale_z2_scalar(frame.as_ptr(), expect.as_mut_ptr());
            upscale_z2_avx2(frame.as_ptr(), actual.as_mut_ptr());
        }
        assert_eq!(actual, expect);
    }

    #[cfg(target_arch = "aarch64")]
    #[test]
    fn neon_paths_match_scalar() {
        let frame = distinct_frame();
        let (rw2, rh2) = record_dims(2);
        let mut expect = vec![0u8; rw2 * rh2 * 4];
        let mut actual = vec![0u8; rw2 * rh2 * 4];
        // SAFETY: exact lengths; NEON mandatory on aarch64.
        unsafe {
            upscale_z2_scalar(frame.as_ptr(), expect.as_mut_ptr());
            upscale_z2_neon(frame.as_ptr(), actual.as_mut_ptr());
        }
        assert_eq!(actual, expect);
        let (rw4, rh4) = record_dims(4);
        let mut expect = vec![0u8; rw4 * rh4 * 4];
        let mut actual = vec![0u8; rw4 * rh4 * 4];
        // SAFETY: same lengths.
        unsafe {
            upscale_z4_scalar(frame.as_ptr(), expect.as_mut_ptr());
            upscale_z4_neon(frame.as_ptr(), actual.as_mut_ptr());
        }
        assert_eq!(actual, expect);
    }
}
