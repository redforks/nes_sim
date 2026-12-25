nes_cpu_test := "target/debug/nes_cpu_test"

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
    BIN="target/${TARGET}/release-lto/nescli"
    if ! rustup target list --installed | grep -q "$TARGET"; then echo ">> Adding target $TARGET..."; rustup target add "$TARGET"; fi
    if ! command -v aarch64-linux-gnu-gcc >/dev/null 2>&1; then echo "error: aarch64-linux-gnu-gcc not found (Debian: apt install gcc-aarch64-linux-gnu | Arch: pacman -S aarch64-linux-gnu-gcc)" >&2; exit 1; fi
    EXTRA=""; test -z "{{ features }}" || EXTRA="--features {{ features }}";
    echo ">> Building nescli for $TARGET (release-lto, cortex-a53, headless default; features='{{ features }}')..."
    RUSTFLAGS="-C target-cpu=cortex-a53" cargo build -p nescli --no-default-features $EXTRA --profile release-lto --target "$TARGET"
    file "$BIN"
    ls -lh "$BIN"

# Cross-compile nes_gui (Eframe Front End) for Windows (x86_64-pc-windows-gnu)
# from Linux, mirroring build-nescli-pi3 above. Artifact lands in the
# workspace target dir: target/x86_64-pc-windows-gnu/<profile>/nes_gui.exe.
# Builds the fat-LTO release-lto profile (see [profile.release-lto] in
# Cargo.toml); if that build/link fails the recipe retries once with the
# plain release profile in the same run instead of failing.
# DLL audit (release gate): the .exe must import only Windows system/UCRT
# DLLs -- any MinGW-runtime import (libgcc_s_*, libwinpthread-*, libstdc++-*,
# ...) or any other non-system import fails the recipe.
# Podman/MSVC fallback (documented only, not exercised here): a containerized
# windows-msvc build is the escape hatch ONLY for missing-library link
# errors that MinGW cannot supply, or a DLL audit showing a non-system
# dependency. An LTO linker failure does NOT trigger it (that drops to the
# plain release profile above instead). If such a missing-library/non-system
# trigger ever fires, stop and report it as a blocker rather than
# improvising container infrastructure in this recipe.
build-nes_gui-windows:
    #!/usr/bin/env bash
    set -euo pipefail
    TARGET=x86_64-pc-windows-gnu
    # Fail fast, before compiling, when the MinGW linker is absent.
    if ! command -v x86_64-w64-mingw32-gcc >/dev/null 2>&1; then echo "error: x86_64-w64-mingw32-gcc not found (the MinGW linker for $TARGET)" >&2; echo "hint: Debian/Ubuntu: sudo apt install gcc-mingw-w64-x86-64 mingw-w64-x86-64-dev | Arch: pacman -S mingw-w64-gcc mingw-w64-binutils" >&2; exit 1; fi
    if command -v x86_64-w64-mingw32-objdump >/dev/null 2>&1; then OBJDUMP=x86_64-w64-mingw32-objdump; elif command -v objdump >/dev/null 2>&1; then OBJDUMP=objdump; else echo "error: objdump not found (needed for the DLL/subsystem audit)" >&2; echo "hint: Debian/Ubuntu: sudo apt install binutils binutils-mingw-w64-x86-64 | Arch: pacman -S binutils mingw-w64-binutils" >&2; exit 1; fi
    if ! command -v file >/dev/null 2>&1; then echo "error: file not found (needed to identify the crossbuilt artifact)" >&2; echo "hint: Debian/Ubuntu: sudo apt install file | Arch: pacman -S file" >&2; exit 1; fi
    if ! rustup target list --installed | grep -qx "$TARGET"; then echo ">> Adding target $TARGET..."; rustup target add "$TARGET"; fi
    PROFILE=release-lto
    echo ">> Building nes_gui for $TARGET ($PROFILE, fat-LTO)..."
    if ! cargo build -p nes_gui --profile release-lto --target "$TARGET"; then echo "warning: release-lto (fat-LTO) build/link failed; retrying with the plain release profile" >&2; echo "note: an LTO failure does not trigger the podman/MSVC fallback (missing-library-only)" >&2; PROFILE=release; cargo build -p nes_gui --release --target "$TARGET"; fi
    BIN="target/${TARGET}/${PROFILE}/nes_gui.exe"
    if [ ! -f "$BIN" ]; then echo "error: expected artifact not found: $BIN" >&2; exit 1; fi
    echo ">> Artifact: $BIN (profile: $PROFILE)"
    file "$BIN"
    ls -lh "$BIN"
    # Check objdump's exit status explicitly and fail naming it: masking a
    # crash with || true would mis-report it as "no subsystem/no DLLs".
    # The || true below now only covers the downstream awk/grep/sort stage
    # (e.g. grep finding no "DLL Name" line), which still fails closed via
    # the subsystem/empty-DLLs gates that follow.
    OBJDUMP_X_RAW=$("$OBJDUMP" -x "$BIN") || { s=$?; echo "error: $OBJDUMP failed to inspect $BIN (-x, exit $s); cannot verify the Windows GUI subsystem" >&2; exit 1; }
    SUBSYSTEM_LINE=$(printf '%s\n' "$OBJDUMP_X_RAW" | awk '/^[[:space:]]*Subsystem[[:space:]]/{print; exit}' || true)
    echo ">> Subsystem: $SUBSYSTEM_LINE"
    if ! echo "$SUBSYSTEM_LINE" | grep -q "Windows GUI"; then echo "error: expected Windows GUI subsystem, got: '$SUBSYSTEM_LINE'" >&2; exit 1; fi
    echo ">> Imported DLLs (objdump -p):"
    OBJDUMP_P_RAW=$("$OBJDUMP" -p "$BIN") || { s=$?; echo "error: $OBJDUMP failed to inspect $BIN (-p, exit $s); cannot audit imported DLLs" >&2; exit 1; }
    DLLS=$(printf '%s\n' "$OBJDUMP_P_RAW" | grep -i "DLL Name" | awk '{print tolower($NF)}' | sort -u || true)
    if [ -z "$DLLS" ]; then echo "error: no imported DLLs found in $BIN" >&2; exit 1; fi
    echo "$DLLS" | sed 's/^/  /'
    # DLL audit gate. Deny-list first (MinGW runtimes), then an allowlist of
    # Windows system/UCRT DLLs only -- anything else fails. Allowlist entries,
    # derived from the produced binary's imports: api-ms-win-* (Windows
    # API-set / UCRT crt DLLs), kernel32/kernelbase/ntdll/combase (core OS),
    # user32/gdi32/dwmapi/uxtheme/imm32 (windowing; dwrite/opengl32/dxgi are
    # the graphics stack), ole32/oleaut32 (COM), advapi32/bcrypt/
    # bcryptprimitives/crypt32/secur32 (security/crypto), setupapi/hid
    # (devices), shell32/shlwapi (shell), mmdevapi/winmm (audio),
    # version/ws2_32 (system versioning/networking), msvcrt/ucrtbase
    # (legacy/UCRT C runtimes), uiautomationcore (accessibility).
    # vulkan-1.dll is deliberately NOT allowed: it is a vendor loader loaded
    # dynamically at runtime, not a Windows system import.
    AUDIT_FAIL=0
    while IFS= read -r dll; do
        [ -n "$dll" ] || continue
        case "$dll" in
            libgcc*|libstdc++*|libwinpthread*|*winpthread*|libssp*|libc++*|libunwind*|*mingw*)
                echo "error: DLL audit FAIL: MinGW-runtime import '$dll'" >&2; AUDIT_FAIL=1; continue ;;
        esac
        case "$dll" in
            api-ms-win-*.dll|advapi32.dll|bcrypt.dll|bcryptprimitives.dll|combase.dll|crypt32.dll|dwmapi.dll|dxgi.dll|dwrite.dll|gdi32.dll|hid.dll|imm32.dll|kernel32.dll|kernelbase.dll|mmdevapi.dll|msvcrt.dll|ntdll.dll|ole32.dll|oleaut32.dll|opengl32.dll|secur32.dll|setupapi.dll|shell32.dll|shlwapi.dll|ucrtbase.dll|uiautomationcore.dll|user32.dll|uxtheme.dll|version.dll|winmm.dll|ws2_32.dll)
                ;;
            *)
                echo "error: DLL audit FAIL: non-system/unknown import '$dll'" >&2; AUDIT_FAIL=1 ;;
        esac
    done <<< "$DLLS"
    if [ "$AUDIT_FAIL" -ne 0 ]; then echo ">> DLL audit: FAIL ($BIN)" >&2; exit 1; fi
    echo ">> DLL audit: PASS (only Windows system/UCRT DLLs; no MinGW-runtime imports)"
    echo ">> Done: $BIN"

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
    perf record -o /tmp/perf.data -F 997 -g -- target/profiling/nescli run "$NES_ROM" --movie "$NES_MOVIE" --no-throttle --video-out none --trim-after {{ frames }}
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
    valgrind --tool=cachegrind --cachegrind-out-file=/tmp/cachegrind.out -- target/profiling/nescli run "$NES_ROM" --movie "$NES_MOVIE" --no-throttle --video-out none --trim-after {{ frames }}
    if command -v cg_annotate >/dev/null 2>&1; then cg_annotate /tmp/cachegrind.out | head -n 80; else echo "cg_annotate not found; raw output at /tmp/cachegrind.out"; fi


# The opt-in Video Filter GPU golden and 4K timing: needs a wgpu adapter (lavapipe in CI).
video-filter-gpu-test:
    cargo test -p nes_gui --lib video_filter -- --ignored --nocapture
