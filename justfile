nes_cpu_test := "/tmp/nes-sim-target/debug/nes_cpu_test"

import "just/rom-tests.just"

build_nes_cpu_test:
    cargo build -p nes_cpu_test

# Cross-compile nescli for Raspberry Pi 3B (ARMv8 Cortex-A53, 64-bit glibc Linux).
# Requires 64-bit Pi OS, aarch64 linker, aarch64 SDL2 libs.
build-nescli-pi3 features="":
    #!/usr/bin/env bash
    set -euo pipefail
    TARGET=aarch64-unknown-linux-gnu
    BIN="/tmp/nes-sim-target/${TARGET}/release-lto/nescli"
    if ! rustup target list --installed | grep -q "$TARGET"; then echo ">> Adding target $TARGET..."; rustup target add "$TARGET"; fi
    if ! command -v aarch64-linux-gnu-gcc >/dev/null 2>&1; then echo "error: aarch64-linux-gnu-gcc not found (Debian: apt install gcc-aarch64-linux-gnu | Arch: pacman -S aarch64-linux-gnu-gcc)" >&2; exit 1; fi
    EXTRA=""; test -z "{{ features }}" || EXTRA="--features {{ features }}";
    if [ -n "$EXTRA" ] && [ ! -e /usr/aarch64-linux-gnu/lib/libSDL2.so ] && [ ! -e /usr/aarch64-linux-gnu/lib/libSDL2-2.0.so ] && ! aarch64-linux-gnu-pkg-config --exists sdl2 2>/dev/null; then echo "error: aarch64 SDL2 dev libs not found (Debian: apt install libsdl2-dev:arm64 | Arch: build aarch64 sysroot with SDL2)" >&2; exit 1; fi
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

# The sink feature matrix: no window, wgpu only, SDL only, cpal only, and
# wgpu+cpal (a windowed build with no SDL at all).
check-features:
    cargo check -p nescli --all-targets --no-default-features
    cargo check -p nescli --all-targets --no-default-features --features wgpu
    cargo check -p nescli --all-targets --no-default-features --features sdl
    cargo check -p nescli --all-targets --no-default-features --features cpal
    cargo check -p nescli --all-targets --no-default-features --features wgpu,cpal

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

# Instrumented timing + instruction counts (hotpath crate): builds nescli once
# with `-F hotpath-callgrind`, so `#[hotpath::measure]` rows (main,
# process_frame, Cpu/Ppu/Apu::tick) print on stdout at exit — one binary, two
# legs, identical args/env/cwd:
#   * Native leg prints the timing table. Cpu/Apu::tick fire once per CPU
#     cycle and Ppu::tick once per dot — ~15M calls over 100 frames — so:
#       - HOTPATH_FUNCTIONS_TIME_SAMPLING_RATE times `rate` of the calls
#         (counts stay exact, avg/p95 come from the sample). Per-frame rows
#         (process_frame, main) need rate=1.0 or hundreds of frames: at 0.01
#         only ~1 in 100 calls is timed.
#       - HOTPATH_DRAIN_INTERVAL_MS=1 keeps hotpath's per-thread event
#         backlog from eating memory: every call still queues an event
#         (~90 B) and the default 50 ms drain cannot keep up at ~25M events/s
#         (~7 MB/frame backlog at 1 ms). Needed on both legs.
#   * Callgrind leg runs the same build under valgrind and prints the icount
#     table instead: inclusive instructions executed per function. No timings
#     exist under valgrind (every sampling rate is forced to 0, so `rate`
#     only shapes the native leg), but the counts are exact regardless.
#     `--instr-atstart=no` skips simulating everything before the first
#     guard; HOTPATH_CALLGRIND_OUT_FILE must mirror --callgrind-out-file so
#     hotpath can find its dump. Counts are reproducible for deterministic
#     workloads (windowless movie, no-throttle) but only comparable within one
#     valgrind/rustc/arch — the report tags the tool. Follows
#     https://hotpath.rs/callgrind. The legs build over profile.profiling
#     with RUSTFLAGS="-C target-cpu=x86-64-v2": the global ~/.cargo/config.toml
#     target-cpu=znver5 emits AVX-512 instructions valgrind cannot decode.
#     Switching RUSTFLAGS on the profiling profile makes alternating builds
#     with profile-cpu (force-frame-pointers) rebuild.
# `frames` defaults to 100 (~800 MB); each added frame costs ~7 MB and the
# per-call guards roughly triple the frame time, so compare builds, not
# absolute numbers, when the ticks are measured. The callgrind leg runs the
# whole movie under full simulation — expect it tens of × slower.
hotpath frames="100" rate="0.01":
    #!/usr/bin/env bash
    set -euo pipefail
    if ! command -v valgrind >/dev/null 2>&1; then
        echo "error: valgrind not found (install valgrind for the icount leg)" >&2
        exit 1
    fi
    NES_ROM="../Super Mario Bros. (Japan, USA).nes"
    NES_MOVIE="../happylee-supermariobros,warped.fm2"
    if [ ! -f "$NES_ROM" ]; then echo "error: ROM not found: $NES_ROM" >&2; exit 1; fi
    if [ ! -f "$NES_MOVIE" ]; then echo "error: movie not found: $NES_MOVIE" >&2; exit 1; fi
    BIN=/tmp/nes-sim-target/profiling/nescli
    # Callgrind attribution needs the binary to keep its symbol table, so the
    # icount legs build over profile.profiling (release + debug = 2, no strip).
    # Codegen override: the global ~/.cargo/config.toml sets target-cpu=znver5,
    # which emits AVX-512 (EVEX) instructions valgrind cannot decode (SIGILL,
    # "unhandled instruction bytes: 0x62 …"); RUSTFLAGS in the env replace it
    # with an ISA valgrind 3.25 understands. Not needed for samply, which
    # samples natively and reads znver5 code fine (see profile-cpu).
    echo ">> Building instrumented binary (hotpath-callgrind, profile.profiling)..."
    RUSTFLAGS="-C target-cpu=x86-64-v2 -C link-arg=-fuse-ld=mold" \
        cargo build -p nescli -F hotpath-callgrind --profile profiling
    ARGS=(run "$NES_ROM" --movie "$NES_MOVIE" --video-out none --no-throttle --trim-after {{ frames }})
    echo ">> Timing {{ frames }} frames natively..."
    HOTPATH_FUNCTIONS_TIME_SAMPLING_RATE={{ rate }} HOTPATH_DRAIN_INTERVAL_MS=1 "$BIN" "${ARGS[@]}"
    echo ">> Counting {{ frames }} frames under callgrind (tens of × slower)..."
    CALLGRIND_OUT=/tmp/hotpath-callgrind/callgrind.out
    mkdir -p "$(dirname "$CALLGRIND_OUT")"
    HOTPATH_DRAIN_INTERVAL_MS=1 HOTPATH_CALLGRIND_OUT_FILE="$CALLGRIND_OUT" \
        valgrind -q --tool=callgrind --instr-atstart=no --callgrind-out-file="$CALLGRIND_OUT" \
        "$BIN" "${ARGS[@]}"

# CPU profiling (samply + hotpath): sampling profiler over the frame loop, with
# per-function CPU attribution. Follows https://hotpath.rs/cpu_profiling.
# One-time prerequisites:
#   cargo install samply --locked
#   cargo install hotpath --bin hotpath-samply --version '^0.30'
#   # Linux: let samply attach by PID and read kernel frames (resets on reboot)
#   echo -1 | sudo tee /proc/sys/kernel/perf_event_paranoid
#   echo  0 | sudo tee /proc/sys/kernel/yama/ptrace_scope
#   echo  0 | sudo tee /proc/sys/kernel/kptr_restrict
# The CLI spawns `hotpath-samply`, which in turn drives `samply record --pid`;
# on Linux the run is wrapped in `setsid -w` so the profile is still written if
# the host exits first. The `profiling` cargo profile (release + debug = 2)
# supplies the symbols that map samples back to instrumented functions.
# Output: the CPU table plus a `samply load <path>` line for the flamegraph UI.
# The per-cycle Cpu/Ppu/Apu::tick measures queue ~150k events per frame, which
# costs ~7 MB of backlog per frame even with HOTPATH_DRAIN_INTERVAL_MS=1, hence
# the modest default; raise `frames` for more samply samples if RAM allows.
profile-cpu frames="100" rate="0.01":
    #!/usr/bin/env bash
    set -euo pipefail
    missing=()
    command -v samply >/dev/null 2>&1 || missing+=("samply (cargo install samply --locked)")
    command -v hotpath-samply >/dev/null 2>&1 || missing+=("hotpath-samply (cargo install hotpath --bin hotpath-samply --version '^0.30')")
    if [ ${#missing[@]} -gt 0 ]; then
        printf 'error: missing %s\n' "${missing[@]}" >&2
        exit 1
    fi
    paranoid=$(cat /proc/sys/kernel/perf_event_paranoid)
    ptrace_scope=$(cat /proc/sys/kernel/yama/ptrace_scope 2>/dev/null || echo 0)
    if [ "$paranoid" -gt 1 ] || [ "$ptrace_scope" -ne 0 ]; then
        echo "warning: perf_event_paranoid=$paranoid, ptrace_scope=$ptrace_scope;" >&2
        echo "         samply may record no samples (see the sysctls in this recipe's comment)" >&2
    fi
    NES_ROM="../Super Mario Bros. (Japan, USA).nes"
    NES_MOVIE="../happylee-supermariobros,warped.fm2"
    if [ ! -f "$NES_ROM" ]; then echo "error: ROM not found: $NES_ROM" >&2; exit 1; fi
    if [ ! -f "$NES_MOVIE" ]; then echo "error: movie not found: $NES_MOVIE" >&2; exit 1; fi
    # samply attaches by PID, so on Linux the run must lead its own session or
    # the parent exits before hotpath returns the report.
    RUNNER=()
    if command -v setsid >/dev/null 2>&1; then RUNNER=(setsid -w); fi
    echo ">> Building CPU-profiling binary (hotpath-cpu, profile.profiling)..."
    cargo build -p nescli -F hotpath-cpu --profile profiling
    echo ">> Sampling {{ frames }} frames video-out-none/no-throttle..."
    HOTPATH_FUNCTIONS_TIME_SAMPLING_RATE={{ rate }} HOTPATH_DRAIN_INTERVAL_MS=1 "${RUNNER[@]}" /tmp/nes-sim-target/profiling/nescli run "$NES_ROM" --movie "$NES_MOVIE" --no-throttle --video-out none --trim-after {{ frames }}
    profile=$(ls -t /tmp/hotpath/*/hp.json.gz 2>/dev/null | head -n 1 || true)
    if [ -n "$profile" ]; then
        echo ""
        echo ">> Interactive flamegraph: samply load $profile"
    fi
