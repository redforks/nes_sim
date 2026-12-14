//! Batch palette-index -> RGBA conversion for the vblank flush (ticket
//! #65, design basis: `docs/research/simd-batch-conversion.md`).
//!
//! Tier 0 (always): a per-segment 64-entry final-color LUT. Grayscale
//! (index-domain), color lookup, and emphasis (RGB-domain) are folded
//! into one table per flush segment by calling the same
//! `grayscale_index` / `color` / `apply_effects` functions as the
//! per-pixel path, so the batched output agrees with the scalar
//! per-pixel path by construction. A segment whose mask changes no
//! colors (`PpuMask::has_color_effects()` false) fills the LUT with
//! plain palette lookups instead, skipping the grayscale mask and the
//! tint pass.
//!
//! Tier 1 (x86_64 + aarch64): a 16-lane byte-table gather over the
//! LUT's channel planes. x86_64 uses SSSE3 `_mm_shuffle_epi8` behind
//! `is_x86_feature_detected!("ssse3")` runtime dispatch into a
//! `#[target_feature(enable = "ssse3")]` function; aarch64 uses NEON
//! `vqtbl4q_u8` (single 64-byte table lookup per channel, no runtime
//! check: NEON is mandatory on aarch64) with the Tier-0 scalar gather
//! as fallback. The LUT is 4 x 16-byte tables per channel on x86_64
//! (a lane's index selects the quarter from its high bits and shuffles
//! within it); on aarch64 the same 64 bytes feed one `tbl` per channel.
//!
//! Tier 2 (x86_64 only): a 64-lane AVX512VBMI `vpermb` gather over the
//! same channel planes, behind `avx512bw` + `avx512vbmi` runtime
//! dispatch into a `#[target_feature(enable = "avx512bw,avx512vbmi")]`
//! function. One `vpermb` per channel resolves 64 pixels; checked
//! before SSSE3 in `convert`.
//!
//! Deliberately not done:
//! - Portable SIMD (`core::simd`): nightly-only on this stable
//!   toolchain (research note section 2).
//! - AVX2 gather: superseded by the AVX512VBMI Tier 2 above; no
//!   separate AVX2 path (see perf validation #66 for the wash ruling
//!   on the narrower gathers).
//! - wasm32 SIMD128: enablement is compile-time only with no runtime
//!   detection, and the default `nes_web` build does not enable
//!   `+simd128`; a SIMD128 module would trap on engines without SIMD
//!   support. The scalar Tier-0 path is the web path.
//! - Any host-side presentation change: the flush writes the PPU's
//!   owned framebuffer directly, so Zoom Factor replication and the
//!   Presentation Plan stay downstream and unchanged.
//!
//! Perf validation (ticket #66) is recorded in
//! `docs/research/perf-batch-colour.md`: the flush stays far below the
//! Hot Path bar, and the SSSE3 gather measures as a wash against the
//! scalar gather. There is no environment switch to force the scalar
//! path; dispatch is CPU-feature detection alone.

use super::palette::{ColorTheme, Pixel};
use super::registers::PpuMask;

/// Per-segment final-color table: `[Pixel; 64]` (RGBA byte order) for
/// the scalar gather, plus per-channel planes (`[channel][index]`) for
/// the SSSE3 shuffle gather. Alpha is always `0xFF` (see `Pixel::new`).
#[derive(Debug)]
pub(super) struct FinalColorLut {
    pub(super) words: [Pixel; 64],
    // Only consumed by the SIMD gathers (x86_64 SSSE3, aarch64 NEON);
    // on other targets (incl. wasm32) the scalar gather uses `words` alone.
    #[cfg(any(target_arch = "x86_64", target_arch = "aarch64"))]
    planes: [[u8; 64]; 3],
}

/// Build the final-color LUT for one segment's color config from the same
/// three stages as the per-pixel path:
/// `config.apply_effects(theme.color(config.grayscale_index(idx)))`
/// for `idx in 0..64`. A config with no color effects only needs the
/// palette lookup.
///
/// The resolved pixels are materialized once into a `[Pixel; 64]` array;
/// on x86_64/aarch64 the per-channel SIMD planes are then derived from
/// that array.
pub(super) fn build_final_color_lut(theme: &ColorTheme, config: PpuMask) -> FinalColorLut {
    let words = if config.has_color_effects() {
        std::array::from_fn(|idx| {
            config.apply_effects(theme.color(config.grayscale_index(idx as u8)))
        })
    } else {
        *theme.0
    };

    #[cfg(any(target_arch = "x86_64", target_arch = "aarch64"))]
    {
        let planes =
            std::array::from_fn(|channel| std::array::from_fn(|idx| words[idx].0[channel]));
        FinalColorLut { words, planes }
    }
    #[cfg(not(any(target_arch = "x86_64", target_arch = "aarch64")))]
    {
        FinalColorLut { words }
    }
}

/// Scalar Tier-0 gather: `out[i] = lut[indices[i] & 0x3F]`.
/// The `& 0x3F` mask matches `ColorTheme::color` (which masks with
/// `& 0x3F`), so indices above 63 (e.g. a raw palette-RAM byte from
/// the disabled backdrop path) resolve exactly as the per-pixel path.
fn convert_scalar(indices: &[u8], lut: &FinalColorLut, out: &mut [Pixel]) {
    debug_assert_eq!(indices.len(), out.len(), "indices/out length mismatch");
    for (dst, &index) in out.iter_mut().zip(indices) {
        *dst = lut.words[(index & 0x3F) as usize];
    }
}

/// Dispatching convert: AVX512VBMI 64-lane gather on x86_64 when the
/// CPU supports `avx512bw` + `avx512vbmi` (checked first, widest wins),
/// then SSSE3 shuffle gather, then NEON `tbl` gather on aarch64 (always
/// available, compile-time dispatch), scalar gather otherwise
/// (including all wasm32 builds).
pub(super) fn convert(indices: &[u8], lut: &FinalColorLut, out: &mut [Pixel]) {
    #[cfg(target_arch = "x86_64")]
    {
        if std::is_x86_feature_detected!("avx512bw") && std::is_x86_feature_detected!("avx512vbmi")
        {
            // SAFETY: guarded by the runtime AVX512BW + VBMI check above.
            unsafe { convert_avx512vbmi(indices, lut, out) };
            return;
        }
        if std::is_x86_feature_detected!("ssse3") {
            // SAFETY: guarded by the runtime SSSE3 check above.
            unsafe { convert_ssse3(indices, lut, out) };
            return;
        }
    }
    #[cfg(target_arch = "aarch64")]
    {
        // SAFETY: in-bounds load/store pointers (see function body);
        // NEON is mandatory on aarch64, no runtime check needed.
        unsafe { convert_neon(indices, lut, out) };
        return;
    }
    #[cfg(not(target_arch = "aarch64"))]
    convert_scalar(indices, lut, out);
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx512bw,avx512vbmi")]
unsafe fn convert_avx512vbmi(indices: &[u8], lut: &FinalColorLut, out: &mut [Pixel]) {
    unsafe {
        use std::arch::x86_64::*;
        // SAFETY: planes are 64 in-bounds bytes each; chunk/dst pointers
        // below are exactly 64 bytes / 64 words in-bounds. `lut` is
        // immutably borrowed for the whole call.
        let mask = _mm512_set1_epi8(0x3F);
        let tables: [__m512i; 3] = std::array::from_fn(|channel| {
            _mm512_loadu_si512(lut.planes[channel].as_ptr() as *const __m512i)
        });
        let alpha = _mm512_set1_epi8(-1);
        // The unpacks below are lane-local (128-bit lanes), so unpacking
        // linear r/g/b would scatter 4-pixel groups across the four
        // outputs. Pre-permuting the index groups by P cancels the
        // scatter: with P = [0,4,8,12, 1,5,9,13, 2,6,10,14, 3,7,11,15]
        // the four unpacked vectors land linear (pixels 0-15, 16-31,
        // 32-47, 48-63) and store directly with no per-block scalar loop.
        let order = _mm512_setr_epi32(0, 4, 8, 12, 1, 5, 9, 13, 2, 6, 10, 14, 3, 7, 11, 15);
        let (chunks, rem) = indices.as_chunks::<64>();
        let (out_chunks, rem_out) = out.as_chunks_mut::<64>();
        for (chunk, dst) in chunks.iter().zip(out_chunks.iter_mut()) {
            // SAFETY: chunk is exactly 64 bytes / dst exactly 64 words;
            // the load/store pointers below are in-bounds for both.
            let idx = _mm512_permutexvar_epi32(
                order,
                _mm512_and_si512(_mm512_loadu_si512(chunk.as_ptr() as *const __m512i), mask),
            );
            // Indices are pre-masked to 0..63, always in range for one
            // 64-byte `vpermb` table per channel.
            let r = _mm512_permutexvar_epi8(idx, tables[0]);
            let g = _mm512_permutexvar_epi8(idx, tables[1]);
            let b = _mm512_permutexvar_epi8(idx, tables[2]);
            let rg_lo = _mm512_unpacklo_epi8(r, g);
            let rg_hi = _mm512_unpackhi_epi8(r, g);
            let ba_lo = _mm512_unpacklo_epi8(b, alpha);
            let ba_hi = _mm512_unpackhi_epi8(b, alpha);
            let rgba0 = _mm512_unpacklo_epi16(rg_lo, ba_lo);
            let rgba1 = _mm512_unpackhi_epi16(rg_lo, ba_lo);
            let rgba2 = _mm512_unpacklo_epi16(rg_hi, ba_hi);
            let rgba3 = _mm512_unpackhi_epi16(rg_hi, ba_hi);
            let base = dst.as_mut_ptr() as *mut __m512i;
            _mm512_storeu_si512(base, rgba0);
            _mm512_storeu_si512(base.add(1), rgba1);
            _mm512_storeu_si512(base.add(2), rgba2);
            _mm512_storeu_si512(base.add(3), rgba3);
        }
        convert_scalar(rem, lut, rem_out);
    }
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "ssse3")]
unsafe fn convert_ssse3(indices: &[u8], lut: &FinalColorLut, out: &mut [Pixel]) {
    unsafe {
        use std::arch::x86_64::*;
        let mask6 = _mm_set1_epi8(0x3F);
        let mask_low = _mm_set1_epi8(0x0F);
        let mask_high = _mm_set1_epi8(0x03);
        let zero = _mm_setzero_si128();
        // SAFETY: each plane is 64 in-bounds bytes; tables outlive the loop,
        // `lut` is immutably borrowed for the whole call.
        let tables: [[__m128i; 4]; 3] = std::array::from_fn(|channel| {
            let base = lut.planes[channel].as_ptr() as *const __m128i;
            [
                _mm_loadu_si128(base),
                _mm_loadu_si128(base.add(1)),
                _mm_loadu_si128(base.add(2)),
                _mm_loadu_si128(base.add(3)),
            ]
        });
        let (chunks, rem) = indices.as_chunks::<16>();
        let (out_chunks, rem_out) = out.as_chunks_mut::<16>();
        for (chunk, dst) in chunks.iter().zip(out_chunks.iter_mut()) {
            // SAFETY: chunk is exactly 16 bytes / dst exactly 16 words;
            // the load/store pointers below are in-bounds for both.
            let idx = _mm_and_si128(_mm_loadu_si128(chunk.as_ptr() as *const __m128i), mask6);
            let low = _mm_and_si128(idx, mask_low);
            // Per-byte (idx >> 4) & 3: srli_epi16 shifts 16-bit lanes, but
            // idx bytes are <= 0x3F so the cross-byte spill lands in bits
            // >= 4 of the low byte, which the & 0x03 mask clears.
            let high = _mm_and_si128(_mm_srli_epi16(idx, 4), mask_high);
            let eq0 = _mm_cmpeq_epi8(high, zero);
            let eq1 = _mm_cmpeq_epi8(high, _mm_set1_epi8(1));
            let eq2 = _mm_cmpeq_epi8(high, _mm_set1_epi8(2));
            let mut rgb = [[0u8; 16]; 3];
            for channel in 0..3 {
                // 4 x 16-byte tables; quarter selected by high bits.
                let t = &tables[channel];
                let t0 = _mm_shuffle_epi8(t[0], low);
                let t1 = _mm_shuffle_epi8(t[1], low);
                let t2 = _mm_shuffle_epi8(t[2], low);
                let t3 = _mm_shuffle_epi8(t[3], low);
                let v = _mm_blendv_epi8(t3, t2, eq2);
                let v = _mm_blendv_epi8(v, t1, eq1);
                let v = _mm_blendv_epi8(v, t0, eq0);
                _mm_storeu_si128(rgb[channel].as_mut_ptr() as *mut __m128i, v);
            }
            for i in 0..16 {
                dst[i] = Pixel::new(rgb[0][i], rgb[1][i], rgb[2][i]);
            }
        }
        convert_scalar(rem, lut, rem_out);
    }
}

/// NEON `tbl` gather for aarch64: `out[i] = lut[indices[i] & 0x3F]`.
/// Each channel plane (64 bytes) loads once per call as a 4-register
/// table; one `vqtbl4q_u8` per channel resolves 16 pixels, then a
/// single `vst4q_u8` writes 16 RGBA words interleaved (alpha lane is
/// constant `0xFF`). Tail handled by `convert_scalar`.
#[cfg(target_arch = "aarch64")]
unsafe fn convert_neon(indices: &[u8], lut: &FinalColorLut, out: &mut [Pixel]) {
    unsafe {
        use std::arch::aarch64::*;
        // SAFETY: plane pointers are 64 in-bounds bytes each; chunk/dst
        // pointers below are exactly 16 bytes / 16 words in-bounds.
        let tables = [
            vld1q_u8_x4(lut.planes[0].as_ptr()),
            vld1q_u8_x4(lut.planes[1].as_ptr()),
            vld1q_u8_x4(lut.planes[2].as_ptr()),
        ];
        let mask = vdupq_n_u8(0x3F);
        let alpha = vdupq_n_u8(0xFF);
        let (chunks, rem) = indices.as_chunks::<16>();
        let (out_chunks, rem_out) = out.as_chunks_mut::<16>();
        for (chunk, dst) in chunks.iter().zip(out_chunks.iter_mut()) {
            let idx = vandq_u8(vld1q_u8(chunk.as_ptr()), mask);
            let r = vqtbl4q_u8(tables[0], idx);
            let g = vqtbl4q_u8(tables[1], idx);
            let b = vqtbl4q_u8(tables[2], idx);
            vst4q_u8(dst.as_mut_ptr() as *mut u8, uint8x16x4_t(r, g, b, alpha));
        }
        convert_scalar(rem, lut, rem_out);
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::nes::ppu::palette::Pixel;

    fn theme() -> ColorTheme {
        // Distinct color per entry so any index mix-up is visible.
        let mut buf = [0u8; 192];
        for i in 0..64 {
            buf[i * 3] = (i * 4) as u8;
            buf[i * 3 + 1] = (255 - i * 3) as u8;
            buf[i * 3 + 2] = (i * 7) as u8;
        }
        ColorTheme::load_from_pal_buf(&buf)
    }

    fn configs() -> [PpuMask; 4] {
        [
            PpuMask::new(),
            PpuMask::new().with_grayscale(true),
            PpuMask::new().with_red_tint(true),
            PpuMask::new()
                .with_grayscale(true)
                .with_green_tint(true)
                .with_blue_tint(true),
        ]
    }

    #[test]
    fn lut_matches_per_pixel_resolution_for_all_configs() {
        let theme = theme();
        for config in configs() {
            let lut = build_final_color_lut(&theme, config);
            for idx in 0..64u8 {
                let want = config.apply_effects(theme.color(config.grayscale_index(idx)));
                assert_eq!(lut.words[idx as usize], want, "config {config:?} idx {idx}");
            }
        }
    }

    #[test]
    fn scalar_convert_masks_index_to_six_bits() {
        let theme = theme();
        let lut = build_final_color_lut(&theme, configs()[0]);
        // Indices above 63 (incl. the 0xFF empty-slot sentinel) wrap
        // exactly as ColorTheme::color's & 0x3F does on the per-pixel path.
        let indices: Vec<u8> = (0..=255u8).collect();
        let mut out = vec![Pixel::default(); indices.len()];
        convert_scalar(&indices, &lut, &mut out);
        for (i, &index) in indices.iter().enumerate() {
            assert_eq!(
                out[i],
                lut.words[(index & 0x3F) as usize],
                "index {index:#04x}"
            );
            assert_eq!(out[i], theme.color(index));
        }
    }

    #[test]
    fn convert_matches_scalar_for_all_indices_and_configs() {
        let theme = theme();
        let indices: Vec<u8> = (0..=255u8).collect();
        for config in configs() {
            let lut = build_final_color_lut(&theme, config);
            let mut scalar = vec![Pixel::default(); indices.len()];
            let mut auto = vec![Pixel::default(); indices.len()];
            convert_scalar(&indices, &lut, &mut scalar);
            convert(&indices, &lut, &mut auto);
            assert_eq!(auto, scalar, "config {config:?}");
        }
    }

    #[test]
    fn convert_matches_scalar_for_odd_lengths() {
        let theme = theme();
        let lut = build_final_color_lut(&theme, configs()[3]);
        // Deterministic pseudo-random index pattern.
        let indices: Vec<u8> = (0..1000u32).map(|i| ((i * 37 + 11) % 256) as u8).collect();
        for len in [0usize, 1, 15, 16, 17, 31, 32, 33, 63, 100, 255, 256, 1000] {
            let mut scalar = vec![Pixel::default(); len];
            let mut auto = vec![Pixel::default(); len];
            convert_scalar(&indices[..len], &lut, &mut scalar);
            convert(&indices[..len], &lut, &mut auto);
            assert_eq!(auto, scalar, "len {len}");
        }
    }

    #[cfg(target_arch = "x86_64")]
    #[test]
    fn ssse3_convert_matches_scalar() {
        if !std::is_x86_feature_detected!("ssse3") {
            return;
        }
        let theme = theme();
        let indices: Vec<u8> = (0..=255u8).collect();
        for config in configs() {
            let lut = build_final_color_lut(&theme, config);
            let mut scalar = vec![Pixel::default(); indices.len()];
            let mut simd = vec![Pixel::default(); indices.len()];
            convert_scalar(&indices, &lut, &mut scalar);
            // SAFETY: guarded by the runtime check above.
            unsafe { convert_ssse3(&indices, &lut, &mut simd) };
            assert_eq!(simd, scalar, "config {config:?}");
            // Alpha is always opaque.
            for word in &simd {
                assert_eq!(word.0[3], 0xFF);
            }
        }
    }

    #[cfg(target_arch = "x86_64")]
    #[test]
    fn avx512vbmi_convert_matches_scalar() {
        if !std::is_x86_feature_detected!("avx512bw")
            || !std::is_x86_feature_detected!("avx512vbmi")
        {
            return;
        }
        let theme = theme();
        let indices: Vec<u8> = (0..=255u8).collect();
        for config in configs() {
            let lut = build_final_color_lut(&theme, config);
            let mut scalar = vec![Pixel::default(); indices.len()];
            let mut simd = vec![Pixel::default(); indices.len()];
            convert_scalar(&indices, &lut, &mut scalar);
            // SAFETY: guarded by the runtime check above.
            unsafe { convert_avx512vbmi(&indices, &lut, &mut simd) };
            assert_eq!(simd, scalar, "config {config:?}");
            for word in &simd {
                assert_eq!(word.0[3], 0xFF);
            }
        }
    }

    #[cfg(target_arch = "x86_64")]
    #[test]
    fn avx512vbmi_convert_matches_scalar_for_odd_lengths() {
        if !std::is_x86_feature_detected!("avx512bw")
            || !std::is_x86_feature_detected!("avx512vbmi")
        {
            return;
        }
        let theme = theme();
        let lut = build_final_color_lut(&theme, configs()[3]);
        let indices: Vec<u8> = (0..1000u32).map(|i| ((i * 37 + 11) % 256) as u8).collect();
        for len in [0usize, 1, 63, 64, 65, 127, 128, 129, 255, 256, 1000] {
            let mut scalar = vec![Pixel::default(); len];
            let mut simd = vec![Pixel::default(); len];
            convert_scalar(&indices[..len], &lut, &mut scalar);
            // SAFETY: guarded by the runtime check above.
            unsafe { convert_avx512vbmi(&indices[..len], &lut, &mut simd) };
            assert_eq!(simd, scalar, "len {len}");
        }
    }

    #[cfg(target_arch = "aarch64")]
    #[test]
    fn neon_convert_matches_scalar() {
        // NEON is mandatory on aarch64, no runtime check needed.
        let theme = theme();
        let indices: Vec<u8> = (0..=255u8).collect();
        for config in configs() {
            let lut = build_final_color_lut(&theme, config);
            let mut scalar = vec![Pixel::default(); indices.len()];
            let mut simd = vec![Pixel::default(); indices.len()];
            convert_scalar(&indices, &lut, &mut scalar);
            // SAFETY: in-bounds pointers, NEON always available here.
            unsafe { convert_neon(&indices, &lut, &mut simd) };
            assert_eq!(simd, scalar, "config {config:?}");
            for word in &simd {
                assert_eq!(word.0[3], 0xFF);
            }
        }
    }
}
