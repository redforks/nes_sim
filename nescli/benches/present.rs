//! Terminal/upscale presentation benches: one group per encoder.
//!
//! Measured scope: exactly one encode/upscale call per iteration, result
//! folded through `black_box`. Fixture builds (the 1x source frames and the
//! Nx baked frames) stay outside the timed section.
//!
//! Fixtures: `solid` is one flat colour (best case for sixel RLE and PNG);
//! `noisy` is a deterministic x/y gradient (worst case, forces kitty past
//! one 4096-byte chunk). Both start as 1x 256x240 RGBA; sixel/kitty bench
//! the Nx baked frame (`Window Zoom`: 1x 256x240, 2x 512x480, 4x 1024x960)
//! that `NesRender` hands to the terminal presenter.
//!
//! Both encoders write into a caller sink, so each bench hands it a fresh
//! `Vec` per sample via `iter_batched` (sink alloc excluded) to time the
//! encoder, not the allocator. `upscale_into` writes into a reused Nx
//! scratch frame, matching production.

use nescli::presentation;
use nescli::terminal;

use std::hint::black_box;

use criterion::{BatchSize, BenchmarkId, Criterion, Throughput, criterion_group, criterion_main};
use nes_core::nes::ppu::{VISIBLE_HEIGHT, VISIBLE_WIDTH};

const ZOOMS: [u8; 3] = [1, 2, 4];

fn solid_1x() -> Vec<u8> {
    let mut frame = vec![0u8; VISIBLE_WIDTH as usize * VISIBLE_HEIGHT as usize * 4];
    for px in frame.chunks_exact_mut(4) {
        px.copy_from_slice(&[200, 30, 40, 255]);
    }
    frame
}

fn noisy_1x() -> Vec<u8> {
    let w = VISIBLE_WIDTH as usize;
    let mut frame = vec![0u8; w * VISIBLE_HEIGHT as usize * 4];
    for (i, px) in frame.chunks_exact_mut(4).enumerate() {
        let x = i % w;
        let y = i / w;
        px[0] = ((x * 31 + y * 57 + i) % 251) as u8;
        px[1] = ((x * 13 + y * 91) % 241) as u8;
        px[2] = ((x + y * 7 + i * 3) % 233) as u8;
        px[3] = 255;
    }
    frame
}

fn baked(frame_1x: &[u8], zoom: u8) -> (Vec<u8>, usize, usize) {
    let (rw, rh) = presentation::record_dims(zoom);
    let mut dst = vec![0u8; rw * rh * 4];
    presentation::upscale_into(frame_1x, &mut dst, zoom);
    (dst, rw, rh)
}

fn bench_upscale(criterion: &mut Criterion) {
    let mut group = criterion.benchmark_group("upscale");
    for (name, src) in [("solid", solid_1x()), ("noisy", noisy_1x())] {
        group.throughput(Throughput::Bytes(src.len() as u64));
        for zoom in ZOOMS {
            let (rw, rh) = presentation::record_dims(zoom);
            let mut dst = vec![0u8; rw * rh * 4];
            group.bench_with_input(
                BenchmarkId::new(name, format!("z{zoom}")),
                &zoom,
                |bench, &zoom| {
                    bench.iter(|| {
                        presentation::upscale_into(
                            black_box(&src),
                            black_box(&mut dst),
                            black_box(zoom),
                        );
                        black_box(dst.as_slice());
                    });
                },
            );
        }
    }
    group.finish();
}

fn bench_sixel(criterion: &mut Criterion) {
    let mut group = criterion.benchmark_group("sixel");
    for (name, src) in [("solid", solid_1x()), ("noisy", noisy_1x())] {
        for zoom in ZOOMS {
            let (baked, w, h) = baked(&src, zoom);
            group.throughput(Throughput::Bytes(baked.len() as u64));
            group.bench_with_input(
                BenchmarkId::new(name, format!("z{zoom}")),
                &zoom,
                |bench, _| {
                    bench.iter_batched(
                        Vec::new,
                        |mut sink| {
                            let _ = terminal::sixel_encode(
                                black_box(&baked),
                                black_box(w),
                                black_box(h),
                                &mut sink,
                            );
                            black_box(sink);
                        },
                        BatchSize::SmallInput,
                    );
                },
            );
        }
    }
    group.finish();
}

fn bench_kitty(criterion: &mut Criterion) {
    let mut group = criterion.benchmark_group("kitty");
    for (name, src) in [("solid", solid_1x()), ("noisy", noisy_1x())] {
        for zoom in ZOOMS {
            let (baked, w, h) = baked(&src, zoom);
            group.throughput(Throughput::Bytes(baked.len() as u64));
            group.bench_with_input(
                BenchmarkId::new(name, format!("z{zoom}")),
                &zoom,
                |bench, _| {
                    bench.iter_batched(
                        Vec::new,
                        |mut sink| {
                            terminal::kitty_present(
                                black_box(&baked),
                                black_box(w),
                                black_box(h),
                                &mut sink,
                            );
                            black_box(sink);
                        },
                        BatchSize::SmallInput,
                    );
                },
            );
        }
    }
    group.finish();
}

criterion_group!(benches, bench_upscale, bench_sixel, bench_kitty);
criterion_main!(benches);
