nes_cpu_test := "/tmp/nes-sim-target/debug/nes_cpu_test"

import "just/rom-tests.just"

build_nes_cpu_test:
    cargo build -p nes_cpu_test

# Cross-compile nescli for Raspberry Pi 3B (ARMv8 Cortex-A53, 64-bit glibc Linux).
# Requires 64-bit Pi OS and an aarch64 linker. Features are opt-in: `cpal`
# needs aarch64 ALSA dev libs, `wgpu` needs aarch64 X11/Wayland/GLES libs.
build-nescli-pi3 features="":
    #!/usr/bin/env bash
    set -euo pipefail
    TARGET=aarch64-unknown-linux-gnu
    BIN="/tmp/nes-sim-target/${TARGET}/release-lto/nescli"
    if ! rustup target list --installed | grep -q "$TARGET"; then echo ">> Adding target $TARGET..."; rustup target add "$TARGET"; fi
    if ! command -v aarch64-linux-gnu-gcc >/dev/null 2>&1; then echo "error: aarch64-linux-gnu-gcc not found (Debian: apt install gcc-aarch64-linux-gnu | Arch: pacman -S aarch64-linux-gnu-gcc)" >&2; exit 1; fi
    EXTRA=""; test -z "{{ features }}" || EXTRA="--features {{ features }}";
    echo ">> Building nescli for $TARGET (release-lto, cortex-a53, headless default; features='{{ features }}')..."
    RUSTFLAGS="-C target-cpu=cortex-a53" cargo build -p nescli --no-default-features $EXTRA --profile release-lto --target "$TARGET"
    file "$BIN"
    ls -lh "$BIN"

unit-test:
    cargo test --lib --workspace

# Integration tests (`*/tests/`), which `unit-test`'s --lib skips.
integration-test:
    cargo test --workspace --test '*'

# Lint every workspace crate and target; warnings are failures.
clippy:
    cargo clippy --workspace --all-targets -- -D warnings

# The sink feature matrix: every combination of wgpu, cpal, wayland and gamepad.
check-features:
    #!/usr/bin/env bash
    set -euo pipefail
    for gamepad in "" gamepad; do
        for features in "" wgpu cpal wayland wgpu,cpal wayland,wgpu wayland,cpal wayland,wgpu,cpal; do
            all="${features}${features:+${gamepad:+,}}${gamepad}"
            echo ">> check features: '${all}'"
            cargo check -p nescli --all-targets --no-default-features ${all:+--features "$all"}
        done
    done

fmt-check:
    cargo fmt --all -- --check

# Every local check: format, lint, unit + integration tests, feature matrix.
check: fmt-check clippy unit-test integration-test check-features

[parallel]
passed: check passed_rom_tests

wasm-debug-build:
    cd nes_web && wasm-pack build --release

web-start: wasm-debug-build
    cd www && NODE_OPTIONS=--openssl-legacy-provider pnpm run start

test-cov:
    cd nes_core; cargo tarpaulin --skip-clean --out Html --engine llvm --output-dir /tmp/tarpaulin-output-dir
    xdg-open file:///tmp/tarpaulin-output-dir/tarpaulin-report.html

test-cov-text:
    cd nes_core; cargo tarpaulin --skip-clean --stderr --out Markdown --engine llvm --output-dir /tmp/tarpaulin-output-dir

mount_nes_dev_wiki:
    fuse-zip ../nesdevwiki.zip nesdev-wiki/

# ---- Profiling (perf + flamegraph) -----------------------------------------
# Cargo profile `profiling` inherits release with full symbols (debug=2, lto=false).
# Frame pointers forced via RUSTFLAGS so `perf record -g` yields complete stacks.
# Default movie is the warped SMB1 TAS (17868 frames, ~5min); --trim-after caps it.
# Outputs: /tmp/perf.data, /tmp/perf-report.txt, /tmp/perf-report-self.txt,
#          /tmp/flamegraph.svg (when flamegraph=true).
# Hot Path = Self overhead >3% (`perf report --no-children`).
profile frames="500" flamegraph="true":
    #!/usr/bin/env bash
    set -euo pipefail
    if ! command -v perf >/dev/null 2>&1; then echo "error: perf not found (linux perf-tools)" >&2; exit 1; fi
    NES_ROM="../Super Mario Bros. (Japan, USA).nes"
    NES_MOVIE="../happylee-supermariobros,warped.fm2"
    if [ ! -f "$NES_ROM" ]; then echo "error: ROM not found: $NES_ROM" >&2; exit 1; fi
    if [ ! -f "$NES_MOVIE" ]; then echo "error: movie not found: $NES_MOVIE" >&2; exit 1; fi
    echo ">> Building profiling binary (profile.profiling, force-frame-pointers)..."
    RUSTFLAGS="-C force-frame-pointers=yes" cargo build --profile profiling -p nescli
    echo ">> Sampling {{ frames }} frames video-out-none/no-throttle via perf record -F 997 -g..."
    perf record -o /tmp/perf.data -F 997 -g -- /tmp/nes-sim-target/profiling/nescli run "$NES_ROM" --movie "$NES_MOVIE" --no-throttle --video-out none --trim-after {{ frames }}
    echo ">> perf report (children) -> /tmp/perf-report.txt"
    perf report -i /tmp/perf.data --stdio --percent-limit 1 > /tmp/perf-report.txt 2>&1 || true
    echo ">> perf report (self) -> /tmp/perf-report-self.txt"
    perf report -i /tmp/perf.data --stdio --no-children --percent-limit 2 > /tmp/perf-report-self.txt 2>&1 || true
    echo ">> Top Self overhead:"
    head -n 60 /tmp/perf-report-self.txt
    echo ""
    echo ">> Top Children overhead:"
    head -n 80 /tmp/perf-report.txt
    if [ "{{ flamegraph }}" = "true" ]; then \
        if command -v cargo-flamegraph >/dev/null 2>&1; then \
            echo ">> Generating flamegraph via cargo flamegraph -> /tmp/flamegraph.svg..."; \
            RUSTFLAGS="-C force-frame-pointers=yes" cargo flamegraph --profile profiling -p nescli --output /tmp/flamegraph.svg -- run "$NES_ROM" --movie "$NES_MOVIE" --no-throttle --video-out none --trim-after {{ frames }} || echo "warning: cargo flamegraph failed (check perf permissions)" >&2; \
            ls -lh /tmp/flamegraph.svg 2>&1 | head -n 5; \
        else \
            echo "note: cargo-flamegraph not installed; skipping flamegraph (cargo install flamegraph)" >&2; \
        fi; \
    fi
    echo ">> Done. Artifacts: /tmp/perf.data, /tmp/perf-report.txt, /tmp/perf-report-self.txt"

# Quick perf report without re-sampling (reads /tmp/perf.data)
profile-report:
    #!/usr/bin/env bash
    set -euo pipefail
    if [ ! -f /tmp/perf.data ]; then echo "error: /tmp/perf.data not found; run 'just profile' first" >&2; exit 1; fi
    perf report -i /tmp/perf.data --stdio --percent-limit 1 | head -n 100
    echo "--- Self (>2%) ---"
    perf report -i /tmp/perf.data --stdio --no-children --percent-limit 2 | head -n 60

# Cachegrind fallback (when valgrind installed) — slower, cache-miss focused
profile-cachegrind frames="200":
    #!/usr/bin/env bash
    set -euo pipefail
    if ! command -v valgrind >/dev/null 2>&1; then echo "error: valgrind not found; install valgrind for Cachegrind" >&2; exit 1; fi
    NES_ROM="../Super Mario Bros. (Japan, USA).nes"
    NES_MOVIE="../happylee-supermariobros,warped.fm2"
    RUSTFLAGS="-C force-frame-pointers=yes" cargo build --profile profiling -p nescli
    valgrind --tool=cachegrind --cachegrind-out-file=/tmp/cachegrind.out -- /tmp/nes-sim-target/profiling/nescli run "$NES_ROM" --movie "$NES_MOVIE" --no-throttle --video-out none --trim-after {{ frames }}
    if command -v cg_annotate >/dev/null 2>&1; then cg_annotate /tmp/cachegrind.out | head -n 80; else echo "cg_annotate not found; raw output at /tmp/cachegrind.out"; fi


# The opt-in Video Filter GPU golden and 4K timing: needs a wgpu adapter (lavapipe in CI).
video-filter-gpu-test:
    cargo test -p nes_gui --lib video_filter -- --ignored --nocapture
