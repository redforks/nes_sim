//! Terminal video sinks: sixel and kitty graphics (ticket: --video-out).
//!
//! Sixel is raw palette + RLE escapes, kitty is a PNG (via `image`)
//! plus `base64` crate SIMD writer (needs x86-64-v3 for AVX2).
//! Pixels come from stdout only; all status lines stay on stderr (`eprintln!`).
//! `NesRender` feeds terminal screens the clean frame (no gamepad overlay);
//! the overlay composites only into the `--output` recording scratch.

use std::io::Write;

#[allow(dead_code)]
pub const FRAME_W: usize = 256;
#[allow(dead_code)]
pub const FRAME_H: usize = 240;

/// Terminal video selector. `Sdl` lives in the SDL path; this enum covers the
/// terminal half. The clap `ValueEnum` lives on the re-export in `sdl.rs`
/// (single source); this type is the codec without CLI glue.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum TerminalVideo {
    #[default]
    Sixel,
    Kitty,
}

/// RAII alternate-screen + hide-cursor guard. Normal exit restores the
/// terminal via `Drop`. SIGINT (Ctrl-C) terminates without unwinding, so a
/// killed frame may need one `reset`; per-frame output deliberately avoids
/// raw mode so the shell stays usable.
pub struct TerminalGuard {
    active: bool,
}

impl TerminalGuard {
    pub fn enter() -> Self {
        let mut out = std::io::stdout();
        let _ = out.write_all(b"\x1b[?1049h\x1b[H\x1b[?25l");
        let _ = out.flush();
        Self { active: true }
    }
}

impl Drop for TerminalGuard {
    fn drop(&mut self) {
        if self.active {
            let mut out = std::io::stdout();
            let _ = out.write_all(b"\x1b[?25h\x1b[?1049l");
            let _ = out.flush();
        }
    }
}

pub struct TerminalPresenter {
    mode: TerminalVideo,
    width: usize,
    height: usize,
    /// Kitty terminal-side zoom: `Some((cols, rows))` sends wire 1x with
    /// `c,r` display rect; `None` sends wire Nx (fallback, sixel, zoom 1).
    kitty_display: Option<(usize, usize)>,
    // Owns the alternate-screen guard for the life of the run.
    _guard: TerminalGuard,
}

impl TerminalPresenter {
    pub fn new(mode: TerminalVideo, width: usize, height: usize) -> Self {
        Self {
            mode,
            width,
            height,
            kitty_display: None,
            _guard: TerminalGuard::enter(),
        }
    }

    /// Kitty protocol-zoom presenter: wire 1x `256x240`, display `cols x rows`.
    pub fn new_kitty_scaled(cols: usize, rows: usize) -> Self {
        Self {
            mode: TerminalVideo::Kitty,
            width: FRAME_W,
            height: FRAME_H,
            kitty_display: Some((cols, rows)),
            _guard: TerminalGuard::enter(),
        }
    }

    /// True when kitty sends 1x and the terminal scales to Nx.
    pub fn is_kitty_scaled(&self) -> bool {
        self.mode == TerminalVideo::Kitty && self.kitty_display.is_some()
    }

    /// Encode one frame and write it to stdout with cursor-home.
    /// Sixel and kitty fallback take baked Nx; kitty scaled takes 1x.
    pub fn present(&mut self, frame: &[u8]) {
        debug_assert_eq!(frame.len(), self.width * self.height * 4);
        let mut out = std::io::stdout().lock();
        let _ = out.write_all(b"\x1b[H");
        match self.mode {
            TerminalVideo::Sixel => {
                let _ = sixel_encode(frame, self.width, self.height, &mut out);
            }
            TerminalVideo::Kitty => {
                if let Some((cols, rows)) = self.kitty_display {
                    kitty_present_scaled(frame, self.width, self.height, cols, rows, &mut out);
                } else {
                    kitty_present(frame, self.width, self.height, &mut out);
                }
            }
        }
        let _ = out.flush();
    }
}

// --- base64 (kitty needs it; `base64` crate SIMD) -------------------------------
// `base64` 0.23 `Simd` engine: AVX2 path needs x86-64-v3 (see `.cargo/config.toml`).
// v3 micro-bench on 309806B PNG: custom stream 50944ns, scalar 60775ns,
// simd 18475ns. ~2.8x over custom. Do not regress to scalar `STANDARD`.

fn png_bytes(frame: &[u8], w: usize, h: usize) -> Vec<u8> {
    use image::{ExtendedColorType, ImageEncoder as _, codecs::png::PngEncoder};
    use std::io::Cursor;
    // `write_image` takes the frame slice directly: no `to_vec` + no
    // `ImageBuffer` wrapper (the old path memcopied the whole baked frame
    // before the encoder even ran). Pre-size for the common case so the
    // deflate stream does not realloc mid-frame; over-reserve is virtual
    // (only written pages fault).
    let mut buf = Vec::with_capacity((frame.len() / 2).max(2048));
    let enc = PngEncoder::new(Cursor::new(&mut buf));
    enc.write_image(frame, w as u32, h as u32, ExtendedColorType::Rgba8)
        .expect("PNG encode of in-memory frame");
    buf
}

pub fn kitty_present(frame: &[u8], w: usize, h: usize, out: &mut impl Write) {
    kitty_present_inner(frame, w, h, None, out);
}

/// Kitty protocol zoom: wire 1x PNG, terminal scales to `cols x rows` cells.
/// Same chunking/replacement as [`kitty_present`] plus `C=1,c,r` so the
/// larger display rect never moves the cursor (frames re-home each time).
/// Linear-filter upscale in the terminal: blur accepted, pixels not crisp.
/// Header grows by `,C=1` + `,c=`, `,r=` decimals: buffer is 4096+160.
///
/// [`kitty_present`]: fn.kitty_present.html
pub fn kitty_present_scaled(
    frame: &[u8],
    w: usize,
    h: usize,
    cols: usize,
    rows: usize,
    out: &mut impl Write,
) {
    kitty_present_inner(frame, w, h, Some((cols, rows)), out);
}

fn kitty_present_inner(
    frame: &[u8],
    w: usize,
    h: usize,
    display: Option<(usize, usize)>,
    out: &mut impl Write,
) {
    let png = png_bytes(frame, w, h);
    // Kitty chunked transfer: 4096-byte payloads, m=1 while more follows.
    // Stable image id + placement id so each 60 FPS frame replaces the
    // previous placement instead of stacking a new one per frame.
    // q=2 keeps the terminal quiet: we never read its responses.
    //
    // The PNG is base64-streamed in 3072-byte blocks: each block fills
    // exactly one 4096-byte chunk, so there is no intermediate b64 buffer
    // and every non-final chunk is quartet-aligned by construction.
    //
    // One `write_all` per chunk: the buffer holds [header][payload][ST]
    // contiguously, so the old 3-write sequence (header, payload,
    // terminator) collapses to one. Max first header is 27 + 20 + 3 + 20
    // + 5 = 75 bytes unscaled (`push_decimal_at` caps at 20 digits per dim),
    // +4 (`,C=1`) +3+20 (`,c=`) +3+20 (`,r=`) = ~125 scaled;
    // continuation headers are 7 bytes, payload <= 4096, ST is 2.
    use base64::{
        Engine as _,
        engine::{general_purpose::PAD, simd::Simd},
    };
    let simd = Simd::standard(PAD);
    let mut enc = [0u8; 4096 + 160];
    let mut first = true;
    let n_blocks = png.len().div_ceil(3072).max(1);
    for (bi, block) in png.chunks(3072).enumerate() {
        let last = bi + 1 == n_blocks;
        // Header first, straight into the chunk buffer (no `format!`, no
        // extra writes); unscaled path stays byte-identical to the old
        // multi-write sequence.
        let hlen = if first {
            let mut p = 0;
            if let Some((cols, rows)) = display {
                enc[p..p + 31].copy_from_slice(b"\x1b_Ga=T,f=100,i=1,p=1,q=2,C=1,s=");
                p += 31;
                p = push_decimal_at(&mut enc, p, w);
                enc[p..p + 3].copy_from_slice(b",v=");
                p = push_decimal_at(&mut enc, p + 3, h);
                enc[p..p + 3].copy_from_slice(b",c=");
                p = push_decimal_at(&mut enc, p + 3, cols);
                enc[p..p + 3].copy_from_slice(b",r=");
                p = push_decimal_at(&mut enc, p + 3, rows);
            } else {
                enc[p..p + 27].copy_from_slice(b"\x1b_Ga=T,f=100,i=1,p=1,q=2,s=");
                p += 27;
                p = push_decimal_at(&mut enc, p, w);
                enc[p..p + 3].copy_from_slice(b",v=");
                p = push_decimal_at(&mut enc, p + 3, h);
            }
            let tail = if last { b",m=0;" } else { b",m=1;" };
            enc[p..p + 5].copy_from_slice(tail);
            p + 5
        } else {
            enc[..7].copy_from_slice(if last { b"\x1b_Gm=0;" } else { b"\x1b_Gm=1;" });
            7
        };
        // Payload is `ceil(len / 3) * 4` (4096 for full 3072B blocks) after a
        // <= ~125-byte header inside a 4256-byte buffer. SIMD AVX2 needs the
        // v3 target; scalar `STANDARD` is ~3x slower here (measured).
        let out_len = block.len().div_ceil(3) * 4;
        let n = simd
            .encode_slice(block, &mut enc[hlen..hlen + out_len])
            .expect("b64 output fits chunk");
        enc[hlen + n..hlen + n + 2].copy_from_slice(b"\x1b\\");
        let _ = out.write_all(&enc[..hlen + n + 2]);
        first = false;
    }
}

/// Kitty display rect in cells for `Window Zoom` N: `ceil(256*N/cell_w)` x
/// `ceil(240*N/cell_h)`. `None` for zoom 1 (native size, no `c,r`) or when
/// the cell size is unknown: caller falls back to host-baked Nx.
///
/// Reads `TIOCGWINSZ` once (call at startup, not per frame); two integer
/// divides per run, no per-frame cost.
pub fn kitty_display_cells(zoom: u8) -> Option<(usize, usize)> {
    if zoom <= 1 {
        return None;
    }
    let (cell_w, cell_h) = terminal_cell_pixels()?;
    if cell_w == 0 || cell_h == 0 {
        return None;
    }
    let z = zoom as u32;
    let cols = (FRAME_W as u32 * z).div_ceil(cell_w) as usize;
    let rows = (FRAME_H as u32 * z).div_ceil(cell_h) as usize;
    if cols == 0 || rows == 0 {
        return None;
    }
    Some((cols, rows))
}

/// Cell size in pixels from `TIOCGWINSZ`: `(xpixel/cols, ypixel/rows)`.
/// `None` when stdout is not a tty, the ioctl fails, or the kernel reports
/// zeros. No `libc` dep: raw `ioctl` with platform `TIOCGWINSZ`.
#[cfg(unix)]
fn terminal_cell_pixels() -> Option<(u32, u32)> {
    #[repr(C)]
    struct Winsize {
        ws_row: u16,
        ws_col: u16,
        ws_xpixel: u16,
        ws_ypixel: u16,
    }
    #[cfg(target_os = "linux")]
    const TIOCGWINSZ: u64 = 0x5413;
    #[cfg(target_os = "macos")]
    const TIOCGWINSZ: u64 = 0x4008_7468;
    #[cfg(not(any(target_os = "linux", target_os = "macos")))]
    const TIOCGWINSZ: u64 = 0;
    unsafe extern "C" {
        fn ioctl(fd: i32, request: u64, ws: *mut Winsize) -> i32;
    }
    if TIOCGWINSZ == 0 {
        return None;
    }
    let mut ws = Winsize {
        ws_row: 0,
        ws_col: 0,
        ws_xpixel: 0,
        ws_ypixel: 0,
    };
    // SAFETY: plain-old-data out-param, stdout fd, read-only ioctl.
    let rc = unsafe { ioctl(1, TIOCGWINSZ, &mut ws) };
    if rc != 0 || ws.ws_col == 0 || ws.ws_row == 0 || ws.ws_xpixel == 0 || ws.ws_ypixel == 0 {
        return None;
    }
    Some((
        ws.ws_xpixel as u32 / ws.ws_col as u32,
        ws.ws_ypixel as u32 / ws.ws_row as u32,
    ))
}

#[cfg(not(unix))]
fn terminal_cell_pixels() -> Option<(u32, u32)> {
    None
}

// --- sixel (216-color web palette, banded RLE) -----------------------------

/// Bucket LUT for `v * 5 / 255`: the division in quantize is the hottest ALU
/// in the encoder, so it is folded to a 256-byte table at compile time.
const LUT6: [u8; 256] = {
    let mut t = [0u8; 256];
    let mut i = 0usize;
    while i < 256 {
        t[i] = (i * 5 / 255) as u8;
        i += 1;
    }
    t
};

/// Map one RGB pixel to the 6x6x6 web palette index 0..216.
#[inline]
fn rgb_to_216(r: u8, g: u8, b: u8) -> usize {
    LUT6[r as usize] as usize * 36 + LUT6[g as usize] as usize * 6 + LUT6[b as usize] as usize
}

/// Pre-rendered `#<c>` color selectors (1-4 bytes each): skips one decimal
/// conversion per color per band on every frame.
struct SelTable {
    bytes: [u8; 216 * 4],
    start: [u16; 216],
    len: [u8; 216],
}

const SEL: SelTable = {
    let mut t = SelTable {
        bytes: [0u8; 216 * 4],
        start: [0u16; 216],
        len: [0u8; 216],
    };
    let mut c = 0usize;
    let mut off = 0usize;
    while c < 216 {
        t.start[c] = off as u16;
        t.bytes[off] = b'#';
        off += 1;
        if c >= 100 {
            t.bytes[off] = (c / 100) as u8 + b'0';
            off += 1;
        }
        if c >= 10 {
            t.bytes[off] = ((c / 10) % 10) as u8 + b'0';
            off += 1;
        }
        t.bytes[off] = (c % 10) as u8 + b'0';
        off += 1;
        t.len[c] = (off - t.start[c] as usize) as u8;
        c += 1;
    }
    t
};

#[inline]
fn color_sel(c: usize) -> &'static [u8] {
    let s = SEL.start[c] as usize;
    &SEL.bytes[s..s + SEL.len[c] as usize]
}

/// Palette header bytes (`#c;2;r;g;b` for all 216 entries). Constant across
/// frames, so it is rendered once per process instead of per call.
fn palette_bytes() -> &'static [u8] {
    static CACHE: std::sync::OnceLock<Vec<u8>> = std::sync::OnceLock::new();
    CACHE.get_or_init(|| {
        let mut v = Vec::with_capacity(216 * 12);
        for c in 0..216 {
            let (r, g, b) = palette_100(c);
            v.push(b'#');
            let _ = push_decimal(&mut v, c);
            v.extend_from_slice(b";2;");
            let _ = push_decimal(&mut v, r as usize);
            v.push(b';');
            let _ = push_decimal(&mut v, g as usize);
            v.push(b';');
            let _ = push_decimal(&mut v, b as usize);
        }
        v
    })
}

fn palette_100(idx: usize) -> (u8, u8, u8) {
    let r6 = idx / 36;
    let g6 = (idx % 36) / 6;
    let b6 = idx % 6;
    (
        (r6 * 100 / 5) as u8,
        (g6 * 100 / 5) as u8,
        (b6 * 100 / 5) as u8,
    )
}

#[inline]
fn push_decimal(out: &mut impl Write, n: usize) -> std::io::Result<()> {
    if n == 0 {
        return out.write_all(b"0");
    }
    let mut buf = [0u8; 20];
    let mut len = 0;
    let mut v = n;
    while v > 0 {
        buf[len] = (v % 10) as u8 + b'0';
        len += 1;
        v /= 10;
    }
    for i in (0..len).rev() {
        out.write_all(&buf[i..i + 1])?;
    }
    Ok(())
}

#[inline]
fn push_decimal_at(buf: &mut [u8], mut pos: usize, n: usize) -> usize {
    if n == 0 {
        buf[pos] = b'0';
        return pos + 1;
    }
    let mut tmp = [0u8; 20];
    let mut len = 0;
    let mut v = n;
    while v > 0 {
        tmp[len] = (v % 10) as u8 + b'0';
        len += 1;
        v /= 10;
    }
    for i in (0..len).rev() {
        buf[pos] = tmp[i];
        pos += 1;
    }
    pos
}

/// One transpose pass: the band slice, the chunk window, and the color
/// tables it reads. The output `mask_buf` stays a separate argument so the
/// caller's borrow stays simple.
struct TransposeJob<'a> {
    band_buf: &'a [u8],
    rows: usize,
    w: usize,
    x0: usize,
    cw: usize,
    mstride: usize,
    slot_of: &'a [u8; 216],
    order_len: usize,
    zero_slot: u8,
}

/// Transpose one chunk (`cw` columns at band offset `x0`) into `mask_buf`
/// at fixed row stride `mstride`: column masks for ALL used colors,
/// landing `[color][chunk-x]` for sequential RLE below.
///
/// `mask_buf` must hold `order_len * mstride` bytes, `band_buf` must hold
/// `rows * w` bytes, and every `band_buf` value is `< 216` (quantizer
/// range). Full bands (`order_len == 64` with color 0 present) skip the
/// unseen test so the OR-accumulation goes branchless; the fallback covers
/// the rest with identical bytes.
#[inline(always)]
fn transpose_chunk(job: &TransposeJob<'_>, mask_buf: &mut [u8]) {
    let TransposeJob {
        band_buf,
        rows,
        w,
        x0,
        cw,
        mstride,
        slot_of,
        order_len,
        zero_slot,
    } = *job;
    // SAFETY: `x0 + x < w` and `dy < rows` by construction, so
    // `dy * w + x0 + x < rows * w <= band_buf.len()`; `pc < 216 <=
    // slot_of.len()` (quantizer range); `s < order_len <= 64 <= m.len()`;
    // `ci * mstride + x < order_len * mstride <= mask_buf.len()` (grown by
    // the caller). Unchecked drops the per-pixel/per-store checks the
    // compiler cannot elide.
    if order_len == 64 && zero_slot != 0xFF {
        for x in 0..cw {
            let mut m = [0u8; 64];
            unsafe {
                for dy in 0..rows {
                    let pc = *band_buf.get_unchecked(dy * w + x0 + x);
                    let s = *slot_of.get_unchecked(pc as usize);
                    *m.get_unchecked_mut(s as usize) |= 1 << dy;
                }
                for ci in 0..order_len {
                    *mask_buf.get_unchecked_mut(ci * mstride + x) = *m.get_unchecked(ci);
                }
            }
        }
    } else {
        for x in 0..cw {
            let mut m = [0u8; 64];
            unsafe {
                for dy in 0..rows {
                    let s =
                        *slot_of.get_unchecked(*band_buf.get_unchecked(dy * w + x0 + x) as usize);
                    if s != 0xFF {
                        *m.get_unchecked_mut(s as usize) |= 1 << dy;
                    }
                }
                for ci in 0..order_len {
                    *mask_buf.get_unchecked_mut(ci * mstride + x) = *m.get_unchecked(ci);
                }
            }
        }
    }
}

/// Append one chunk column's runs to the staging region at `pos`, chaining
/// the trailing run across chunks: `(cv, cl)` is the previous chunk's
/// withheld run (`cl == 0` = none). Returns `(new_pos, out_v, out_l)`, the
/// next withheld run. Splits at multiples of 1000 exactly like
/// [`flush_sixel_run`], so chunked output is byte-identical to whole-band.
#[inline]
fn rle_chunk(rgn: &mut [u8], mut pos: usize, col: &[u8], cv: u8, cl: usize) -> (usize, u8, usize) {
    debug_assert!(!col.is_empty());
    let (mut run_val, mut run_len, i) = if cl > 0 { (cv, cl, 0) } else { (col[0], 1, 1) };
    for &mask in col[i..].iter() {
        if run_len > 0 && mask == run_val {
            run_len += 1;
            if run_len == 1000 {
                pos = flush_run_at(rgn, pos, run_val, 1000);
                run_len = 0;
            }
        } else {
            if run_len > 0 {
                pos = flush_run_at(rgn, pos, run_val, run_len);
            }
            run_val = mask;
            run_len = 1;
        }
    }
    (pos, run_val, run_len)
}

/// [`flush_sixel_run`] into an absolute position of a scratch region.
/// Same bytes (`!n` + char for runs > 3, raw chars otherwise).
#[inline]
fn flush_run_at(rgn: &mut [u8], mut pos: usize, v: u8, n: usize) -> usize {
    if n == 0 {
        return pos;
    }
    let ch = v + 63;
    if n > 3 {
        rgn[pos] = b'!';
        pos = push_decimal_at(rgn, pos + 1, n);
        rgn[pos] = ch;
        pos + 1
    } else {
        for _ in 0..n {
            rgn[pos] = ch;
            pos += 1;
        }
        pos
    }
}

#[inline]
fn flush_sixel_run(out: &mut impl Write, v: u8, n: usize) -> std::io::Result<()> {
    if n == 0 {
        return Ok(());
    }
    let ch = v + 63;
    if n > 3 {
        out.write_all(b"!")?;
        push_decimal(out, n)?;
        out.write_all(&[ch])?;
    } else {
        for _ in 0..n {
            out.write_all(&[ch])?;
        }
    }
    Ok(())
}

/// Encode a baked 1x RGBA frame as one DECSIXEL sequence. Alpha is ignored
/// (frames are opaque; overlay blends to 255 already).
pub fn sixel_encode(frame: &[u8], w: usize, h: usize, out: &mut impl Write) -> std::io::Result<()> {
    debug_assert_eq!(frame.len(), w * h * 4);
    // Caller owns the sink (stdout lock, reused `Vec` in tests/benches), so
    // no per-frame output alloc here. Band/mask scratch stays thread-local
    // (grown once, reused); flat bands never touch mask/RLE staging.
    out.write_all(b"\x1bPq\"1;1")?;
    // Palette: #0..#215 as RGB 0..100 (cached, constant across frames).
    out.write_all(palette_bytes())?;
    // Band scratch (6*w, reused across calls); the mask/RLE scratch is
    // grown lazily inside on the first non-flat band so solid frames pay
    // for neither (flat bands emit one run straight to `out`).
    let res = BAND_SCRATCH.with(|band_cell| {
        MASK_SCRATCH.with(|mask_cell| {
            let mut band_buf = band_cell.borrow_mut();
            let mut mask_buf = mask_cell.borrow_mut();
            if band_buf.len() < w * 6 {
                band_buf.resize(w * 6, 0);
            }
            encode_bands(frame, w, h, &mut band_buf, &mut mask_buf, out)
        })
    });
    res?;
    out.write_all(b"\x1b\\")?;
    Ok(())
}

// Band/mask scratch reused across calls (thread-local so `present` stays
// `&mut`-only). Grown (zeroed) on first use per size, then free: this keeps
// per-call allocator traffic at zero, which sub-50us solid frames can
// otherwise feel as jitter. Callers fully overwrite the used prefix before
// reading it, so growth is the only zeroing cost and it amortizes to zero.
thread_local! {
    static BAND_SCRATCH: std::cell::RefCell<Vec<u8>> = const { std::cell::RefCell::new(Vec::new()) };
    static MASK_SCRATCH: std::cell::RefCell<Vec<u8>> = const { std::cell::RefCell::new(Vec::new()) };
}

/// Band loop of [`sixel_encode`]: quantize, mask, RLE-emit. `band_buf` must
/// hold `6*w` bytes; `mask_buf` grows lazily on the first non-flat band of
/// the transpose path (flat frames never touch it). Only the used prefix
/// of either is read.
fn encode_bands(
    frame: &[u8],
    w: usize,
    h: usize,
    band_buf: &mut [u8],
    mask_buf: &mut Vec<u8>,
    out: &mut impl Write,
) -> std::io::Result<()> {
    // Bands of 6 rows. Pixels are quantized band-at-a-time into a small
    // buffer (6*w bytes, L1-resident) instead of one full-frame map.
    // Two widths, one fast RLE core: at w <= 512 the whole band transposes
    // into 32KB of L1 and each color runs straight into `out`; past that a
    // whole-band transpose thrashes L1 (2.7x slower measured at w = 1024),
    // so 512-wide chunks stream through the same 32KB buffer with
    // per-color trailing runs riding `carry_*` across chunks into staging.
    // Both are byte-identical (splits still at multiples of 1000).
    let stride = 2 * w + 16;
    let mut rgn: Vec<u8> = Vec::new();
    let bands = h.div_ceil(6);
    for band in 0..bands {
        let y0 = band * 6;
        let rows = (y0 + 6).min(h) - y0;
        // Quantize just this band's rows (LUT, no division). Kept as its
        // own pass: folding order discovery in here puts a dependent load
        // on the per-pixel critical path and costs ~3ns/px (measured).
        for dy in 0..rows {
            let y = y0 + dy;
            let src_row = &frame[y * w * 4..(y + 1) * w * 4];
            let (pxs, _) = src_row.as_chunks::<4>();
            let dst_row = &mut band_buf[dy * w..(dy + 1) * w];
            for (d, px) in dst_row.iter_mut().zip(pxs.iter()) {
                // NB: 216 fits in u8 (max 215). Cast safe.
                *d = rgb_to_216(px[0], px[1], px[2]) as u8;
            }
        }
        // Colors used in this band, first-seen row-major order (cap keeps
        // escapes sane). `slot_of` doubles as the seen set: 0xFF = unseen.
        let mut slot_of = [0xFFu8; 216];
        let mut order_buf = [0usize; 64];
        let mut order_len = 0usize;
        for &pc in band_buf[..rows * w].iter() {
            let pc = pc as usize;
            if slot_of[pc] == 0xFF {
                slot_of[pc] = order_len as u8;
                order_buf[order_len] = pc;
                order_len += 1;
                if order_len == 64 {
                    break;
                }
            }
        }
        let order = &order_buf[..order_len];
        // Fallback: colors that missed the 64 cap reuse color 0 for this
        // band (matches the old `if !seen[pc] { pc = 0; }`); when color 0
        // itself is absent they contribute no bits (0xFF = none).
        let zero_slot = if order_len > 0 && slot_of[0] != 0xFF {
            slot_of[0]
        } else {
            0xFF
        };
        if order_len == 64 {
            for s in slot_of.iter_mut() {
                if *s == 0xFF {
                    *s = zero_slot;
                }
            }
        }
        // Flat bands (solid frames) need no mask buffer: one run of all-1s.
        if order_len == 1 {
            out.write_all(color_sel(order[0]))?;
            // Same 1000-cap run splitting as the generic RLE loop below.
            let v = ((1u16 << rows) - 1) as u8;
            let mut rem = w;
            while rem > 0 {
                let n = rem.min(1000);
                flush_sixel_run(out, v, n)?;
                rem -= n;
            }
            if band + 1 < bands {
                out.write_all(b"-")?; // next band
            }
            continue;
        }
        if w <= 512 {
            // Single-chunk fast path: transpose the whole band (fits L1)
            // and RLE each color straight into `out`: no staging, no
            // carry, and runs stay < 1000 so no split checks.
            if mask_buf.len() < 64 * w {
                mask_buf.resize(64 * w, 0);
            }
            // One transpose call handles the whole band (fits L1).
            transpose_chunk(
                &TransposeJob {
                    band_buf,
                    rows,
                    w,
                    x0: 0,
                    cw: w,
                    mstride: w,
                    slot_of: &slot_of,
                    order_len,
                    zero_slot,
                },
                mask_buf,
            );
            for (ci, &c) in order.iter().enumerate() {
                out.write_all(color_sel(c))?;
                // Sequential read of this color's prebuilt column masks;
                // run state stays scalar (register-resident). w <= 512 so
                // runs can't reach the 1000 split and the cap check folds
                // away; x = 0 seeds the run, leaving one branch per column.
                let col = &mask_buf[ci * w..ci * w + w];
                let mut run_val = col[0];
                let mut run_len = 1usize;
                for &mask in col[1..].iter() {
                    if mask == run_val {
                        run_len += 1;
                    } else {
                        flush_sixel_run(out, run_val, run_len)?;
                        run_val = mask;
                        run_len = 1;
                    }
                }
                flush_sixel_run(out, run_val, run_len)?;
                if ci + 1 < order.len() {
                    out.write_all(b"$")?; // carriage return, same band next color
                }
            }
        } else {
            // Chunked transpose: one pass over each 512-wide chunk builds every
            // color's column masks, landing [color][chunk-x] at fixed 512 stride
            // for sequential RLE below. Chunks stream through the same 32KB
            // buffer, so any width stays L1-resident. Grown lazily: flat bands
            // (solid frames) never pay for it; only the used prefix is read.
            if mask_buf.len() < 64 * 512 {
                mask_buf.resize(64 * 512, 0);
            }
            // Staging regions (one per color); grown lazily so flat bands
            // (solid frames) never pay for them.
            if rgn.is_empty() {
                rgn.resize(64 * stride, 0);
            }
            let rgn = rgn.as_mut_slice();
            // Per-color staging lengths plus the withheld trailing run
            // (`carry_len == 0` = none) chaining chunks within this band.
            let mut lens = [0usize; 64];
            let mut carry_val = [0u8; 64];
            let mut carry_len = [0usize; 64];
            let mut x0 = 0;
            while x0 < w {
                let cw = (w - x0).min(512);
                // One transpose call per chunk through the same 32KB buffer.
                transpose_chunk(
                    &TransposeJob {
                        band_buf,
                        rows,
                        w,
                        x0,
                        cw,
                        mstride: 512,
                        slot_of: &slot_of,
                        order_len,
                        zero_slot,
                    },
                    mask_buf,
                );
                // RLE each color's chunk column into its staging region,
                // chaining the trailing run across chunks via carry.
                for ci in 0..order_len {
                    let base = ci * stride;
                    let col = &mask_buf[ci * 512..ci * 512 + cw];
                    let (npos, nv, nl) =
                        rle_chunk(rgn, base + lens[ci], col, carry_val[ci], carry_len[ci]);
                    lens[ci] = npos - base;
                    carry_val[ci] = nv;
                    carry_len[ci] = nl;
                }
                x0 += cw;
            }
            for (ci, &c) in order.iter().enumerate() {
                let base = ci * stride;
                lens[ci] = flush_run_at(rgn, base + lens[ci], carry_val[ci], carry_len[ci]) - base;
                out.write_all(color_sel(c))?;
                // The region holds exactly this color's runs, in order.
                out.write_all(&rgn[base..base + lens[ci]])?;
                if ci + 1 < order.len() {
                    out.write_all(b"$")?; // carriage return, same band next color
                }
            }
        }
        if band + 1 < bands {
            out.write_all(b"-")?; // next band
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    fn solid_frame(r: u8, g: u8, b: u8) -> Vec<u8> {
        let mut f = vec![0u8; FRAME_W * FRAME_H * 4];
        for px in f.as_chunks_mut::<4>().0 {
            px[0] = r;
            px[1] = g;
            px[2] = b;
            px[3] = 255;
        }
        f
    }

    #[test]
    fn base64_matches_rfc_vectors() {
        use base64::{
            Engine as _,
            engine::{general_purpose::PAD, simd::Simd},
        };
        let simd = Simd::standard(PAD);
        assert_eq!(simd.encode(b""), "");
        assert_eq!(simd.encode(b"f"), "Zg==");
        assert_eq!(simd.encode(b"fo"), "Zm8=");
        assert_eq!(simd.encode(b"foo"), "Zm9v");
        assert_eq!(simd.encode(b"foob"), "Zm9vYg==");
    }

    #[test]
    fn sixel_sequence_framing_and_palette() {
        let f = solid_frame(255, 0, 0);
        let mut s = Vec::new();
        sixel_encode(&f, FRAME_W, FRAME_H, &mut s).unwrap();
        assert!(s.starts_with(b"\x1bPq"), "missing sixel introducer");
        assert!(s.ends_with(b"\x1b\\"), "missing sixel terminator");
        assert!(s.windows(10).any(|w| w == b"#0;2;0;0;0"), "palette missing");
        assert!(s.len() > 1024, "solid frame still carries palette");
    }

    #[test]
    fn web_palette_covers_corners() {
        assert_eq!(rgb_to_216(0, 0, 0), 0);
        assert_eq!(rgb_to_216(255, 255, 255), 215);
        assert_eq!(rgb_to_216(255, 0, 0), 5 * 36);
    }

    #[test]
    fn kitty_png_bytes_are_a_png() {
        let f = solid_frame(1, 2, 3);
        let png = png_bytes(&f, FRAME_W, FRAME_H);
        assert_eq!(&png[0..8], b"\x89PNG\r\n\x1a\n");
    }

    fn kitty_chunks(out: &[u8]) -> Vec<(Vec<u8>, Vec<u8>)> {
        // Split `ESC_G<header>;<payload>ESC\` sequences into parts.
        let mut chunks = Vec::new();
        let mut rest = out;
        while let Some(start) = rest.windows(3).position(|w| w == b"\x1b_G") {
            let body = &rest[start + 3..];
            let semi = body.iter().position(|&b| b == b';').expect("header end");
            let (header, payload_st) = (&body[..semi], &body[semi + 1..]);
            let end = payload_st
                .windows(2)
                .position(|w| w == b"\x1b\\")
                .expect("terminator");
            chunks.push((header.to_vec(), payload_st[..end].to_vec()));
            rest = &payload_st[end + 2..];
        }
        chunks
    }

    #[test]
    fn kitty_first_chunk_replaces_one_placement_quietly() {
        let f = solid_frame(1, 2, 3);
        let mut out = Vec::new();
        kitty_present(&f, FRAME_W, FRAME_H, &mut out);
        let chunks = kitty_chunks(&out);
        assert!(!chunks.is_empty(), "no kitty sequence emitted");
        let first = &chunks[0].0;
        for key in [&b"a=T"[..], b"f=100", b"i=1", b"p=1", b"q=2"] {
            assert!(
                first.split(|&b| b == b',').any(|k| k == key),
                "first header missing {key:?}: {first:?}"
            );
        }
        assert!(out.ends_with(b"\x1b\\"), "missing ST terminator");
        assert!(
            chunks.last().unwrap().0.ends_with(b"m=0"),
            "last chunk must close"
        );
    }

    #[test]
    fn kitty_unscaled_header_has_no_display_rect() {
        let f = solid_frame(1, 2, 3);
        let mut out = Vec::new();
        kitty_present(&f, FRAME_W, FRAME_H, &mut out);
        let chunks = kitty_chunks(&out);
        let first = &chunks[0].0;
        let keys: Vec<&[u8]> = first.split(|&b| b == b',').collect();
        assert!(
            !keys.iter().any(|k| k.starts_with(b"c=")),
            "unscaled must not carry c"
        );
        assert!(
            !keys.iter().any(|k| k.starts_with(b"r=")),
            "unscaled must not carry r"
        );
        assert!(
            !keys.iter().any(|k| *k == b"C=1"),
            "unscaled must not carry C=1"
        );
    }

    #[test]
    fn kitty_scaled_header_carries_cr_and_no_move() {
        let f = solid_frame(1, 2, 3);
        let mut out = Vec::new();
        kitty_present_scaled(&f, FRAME_W, FRAME_H, 64, 30, &mut out);
        let chunks = kitty_chunks(&out);
        assert!(!chunks.is_empty(), "no kitty sequence emitted");
        let first = &chunks[0].0;
        for key in [
            &b"a=T"[..],
            b"f=100",
            b"i=1",
            b"p=1",
            b"q=2",
            b"C=1",
            b"s=256",
            b"v=240",
            b"c=64",
            b"r=30",
        ] {
            assert!(
                first.split(|&b| b == b',').any(|k| k == key),
                "scaled header missing {key:?}: {first:?}"
            );
        }
        assert!(out.ends_with(b"\x1b\\"), "missing ST terminator");
    }

    #[test]
    fn kitty_display_cells_zoom1_is_native() {
        assert_eq!(kitty_display_cells(1), None, "zoom 1 needs no c,r");
    }

    #[test]
    fn kitty_multipart_chunks_stay_within_4096_and_aligned() {
        // Incompressible pixels force a PNG bigger than one chunk.
        let mut f = vec![0u8; FRAME_W * FRAME_H * 4];
        for (i, px) in f.as_chunks_mut::<4>().0.iter_mut().enumerate() {
            let x = i % FRAME_W;
            let y = i / FRAME_W;
            px[0] = ((x * 31 + y * 57 + i) % 251) as u8;
            px[1] = ((x * 13 + y * 91) % 241) as u8;
            px[2] = ((x + y * 7 + i * 3) % 233) as u8;
            px[3] = 255;
        }
        let mut out = Vec::new();
        kitty_present(&f, FRAME_W, FRAME_H, &mut out);
        let chunks = kitty_chunks(&out);
        assert!(
            chunks.len() > 1,
            "fixture must span chunks, got {}",
            chunks.len()
        );
        for (n, (header, payload)) in chunks.iter().enumerate() {
            let last = n + 1 == chunks.len();
            assert!(
                header.ends_with(if last { &b"m=0"[..] } else { &b"m=1"[..] }),
                "chunk {n} bad more-flag: {header:?}"
            );
            assert!(
                payload.len() <= 4096,
                "chunk {n} too big: {}",
                payload.len()
            );
            if !last {
                assert_eq!(payload.len() % 4, 0, "chunk {n} breaks base64 quartet");
            }
        }
    }
}
