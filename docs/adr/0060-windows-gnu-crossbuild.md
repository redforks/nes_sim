# Windows GNU crossbuild for nes_gui

## Status

accepted (spec #392; recipe and GUI subsystem implemented in #397,
this record completed for #399).

Numbering note: spec #392 expected this record to be ADR 0059, but
0059 was already taken by
[ADR 0059](0059-gpu-adapter-selection.md) (GPU Adapter Selection,
spec #393), which was implemented immediately before this work. This
record is therefore 0060; 0059 is not renumbered.

## Context

The Eframe Front End (`nes_gui`) could only be built for the host
platform. A developer on Linux who wanted to hand a Windows build to
a Windows user — or even verify that the GUI still compiles for
Windows — had no supported path, and nobody knew whether the result
would import only Windows system libraries or would drag in MinGW
runtime DLLs a recipient does not have.

Probe builds before the spec settled this empirically: the MinGW
toolchain already on the development host type-checks and links the
front ends for `x86_64-pc-windows-gnu`, and the produced GUI
executable imports only Windows system and UCRT DLLs. The host has
no podman, docker, cargo-xwin, or wine, and none of those absences
blocks the default path chosen below.

The structural precedent is the Raspberry Pi cross-compile recipe
`build-nescli-pi3` in the `justfile`: probe for the cross linker,
auto-add the rust target, build the `release-lto` profile, and
sanity-check the artifact. The Windows recipe mirrors that shape
and adds the gates a Windows GUI needs (profile fallback, GUI
subsystem, DLL audit).

## Decision

- **Primary target: `x86_64-pc-windows-gnu`, `nes_gui` only.** One
  standalone recipe, `just build-nes_gui-windows`, cross-compiles
  the Eframe Front End from Linux. The gnu ABI is primary because
  MinGW is already on the host and probe builds import only
  system/UCRT DLLs — the common path needs no container
  infrastructure. Scope is the GUI only: no Windows build is added
  for `nescli` or any other binary.
- **Fail fast on prerequisites, add the rust target automatically.**
  Before compiling, the recipe probes for `x86_64-w64-mingw32-gcc`
  and stops with an install hint if it is missing (Debian/Ubuntu:
  `apt install gcc-mingw-w64-x86-64 mingw-w64-x86-64-dev`; Arch:
  `pacman -S mingw-w64-gcc mingw-w64-binutils`). It likewise probes
  for `objdump` (the MinGW variant preferred, system `objdump`
  otherwise) for the audits below. If `x86_64-pc-windows-gnu` is not
  an installed rust target, the recipe adds it with
  `rustup target add`.
- **Profile ladder: fat-LTO `release-lto`, falling back to plain
  `release` in the same run.** The recipe first builds
  `--profile release-lto` (the workspace fat-LTO profile,
  `[profile.release-lto]` in `Cargo.toml`). If that build/link
  fails, it warns, prints that an LTO failure does not trigger the
  podman/MSVC fallback, and retries once with `--release` in the
  same run; a second failure fails the recipe. The artifact path
  follows whichever profile actually built.
- **Workspace target directory for this recipe.** The artifact is
  `target/x86_64-pc-windows-gnu/<profile>/nes_gui.exe` under the
  workspace `target/` (profile `release-lto` or `release`), not a
  machine-specific temporary location, and the recipe does not
  configure a global cargo target directory. The recipe prints the
  final artifact path and will fail if the expected artifact is
  missing.
- **DLL audit as a release gate, plus a GUI subsystem gate.** After
  building, the recipe fails unless `objdump -x` reports the
  `Windows GUI` subsystem. It then audits the imports from
  `objdump -p` (lower-cased, de-duplicated; an empty list also
  fails): MinGW-runtime imports are denied first (`libgcc*`,
  `libstdc++*`, `libwinpthread*` / `*winpthread*`, `libssp*`,
  `libc++*`, `libunwind*`, `*mingw*`), and then only an allowlist of
  Windows system/UCRT DLLs passes — `api-ms-win-*.dll` API-set/UCRT
  DLLs and the enumerated system DLLs the produced binary imports
  (core OS, windowing and graphics stack, COM, security/crypto,
  devices, shell, audio, versioning/networking, the legacy/UCRT C
  runtimes, and accessibility; see the recipe's audit comment for
  the full list). Any MinGW-runtime or other non-system/unknown
  import (`vulkan-1.dll`, a vendor loader loaded dynamically at
  runtime rather than a system import, is deliberately not allowed)
  fails the recipe with a non-zero exit — the audit is a gate, not
  a printout.
- **GUI subsystem on Windows targets.** `nes_gui/src/main.rs`
  carries `#![cfg_attr(windows, windows_subsystem = "windows")]`,
  so the executable launches without a console window on Windows
  targets; non-Windows builds are unchanged. The subsystem gate
  above verifies this on the produced artifact.
- **Podman/MSVC is a fallback only, on missing-library triggers
  exclusively.** A containerized windows-msvc build (podman image
  with an MSVC SDK, cargo-xwin style) is the documented escape
  hatch, and nothing more: the recipe does not implement or
  exercise it. It triggers only on (a) missing-library link errors
  that MinGW cannot supply, or (b) a DLL audit showing a
  non-system dependency. It explicitly does **not** trigger on
  LTO failures — those drop to the plain release profile above.
  Podman is not installed on the development host today and is not
  part of the default path; podman is installed on the host only
  if the fallback actually triggers, and the MSVC build then runs
  in an image with the workspace mounted. If such a trigger ever
  fires, stop and report it as a blocker rather than improvising
  container infrastructure in the recipe.
- **Standalone recipe, not in the host check gate.** The recipe is
  not added to `just check` (or `just passed`), matching the
  Raspberry Pi cross-compile precedent: everyday host development
  is unchanged in speed and shape.
- **Runtime smoke is manual on real Windows (#400, human-only).**
  A successful cross-compile, subsystem check, and DLL audit prove
  the artifact's shape, not that the GUI runs. Launching and
  running the application on a real Windows machine is an explicit
  manual step (#400); nobody should mistake a green recipe run for
  runtime verification.

## Consequences

- A Windows recipient gets a single `nes_gui.exe` that imports only
  Windows system/UCRT DLLs (per the audit gate), so there are no
  MinGW runtime DLLs to ship or install alongside it.
- The GUI subsystem hides the console on Windows, so stderr-based
  logging (`env_logger` in `nes_gui/src/main.rs`) is discarded
  there — no console log tail when debugging a Windows run. This
  is accepted because errors still surface in the application's
  own status line (and its fullscreen status overlay), so hiding
  the console does not hide failures from the user.
- A future dependency that imports a new DLL — even a legitimate
  new system DLL — fails the audit until the allowlist is
  consciously extended in the recipe. That friction is intended:
  the allowlist is derived from the produced binary's imports and
  must not widen casually.
- If fat LTO fails, the same run still produces an audited plain
  `release` artifact instead of failing; the profile in use is
  visible in the printed artifact path
  (`.../<profile>/nes_gui.exe`).
- The `windows_subsystem` attribute is conditional on the
  `windows` cfg, not on the gnu ABI specifically, so any future
  MSVC fallback build gets the same no-console behaviour.
- The crossbuild proves nothing about runtime behaviour, and the
  host check gate still says nothing about Windows. Both gaps are
  deliberate and covered only by the manual #400 smoke step.

## Alternatives

- **Make windows-msvc the default (or ship MSVC binaries).**
  Rejected: the MSVC SDK is not on the host, so the default path
  would immediately depend on container infrastructure, while the
  already-installed MinGW toolchain produces a system-only
  executable today.
- **Containerized MSVC build as the default path.** Rejected for
  the same reason; podman/cargo-xwin style builds remain the
  missing-library/non-system-DLL fallback only, never the common
  path, and podman is not installed by default.
- **Trigger the MSVC fallback on LTO failure.** Rejected: an LTO
  linker failure is a profile problem, already covered by the
  plain-release fallback in the same recipe run. Routing it to a
  container build would conflate two unrelated failures and drag
  in heavy infrastructure for an optimisation setting.
- **Keep the console subsystem.** Rejected: a desktop GUI app
  showing a console window behind it is not acceptable behaviour
  for a Windows user. The lost stderr logging is the accepted cost
  (see Consequences).
- **Wine-based runtime automation.** Rejected: wine is not on the
  host and cannot prove real-Windows behaviour; runtime smoke is
  manual on real Windows (#400) instead.
- **CI gate / adding the recipe to `just check`.** Rejected: there
  is no CI in this repository to host it, and the standalone
  recipe (like the Raspberry Pi precedent) keeps the host-native
  check gate unchanged.
- **Shipping runtime DLLs, an installer, or code signing.**
  Rejected/out of scope (#392): the audit gate exists precisely so
  the executable needs nothing beyond Windows system libraries.
  If audit failures appear, fix the import or use the
  missing-library fallback — do not bundle MinGW runtimes.
