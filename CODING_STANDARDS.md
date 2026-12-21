# Coding Standards

Review-time rules for this repo. Mechanical rules (formatting, lints, test
gates) live in the `justfile`: `just check` runs `cargo fmt --check`,
`clippy -D warnings`, unit and integration tests, and the `nescli` feature
matrix. This file holds the judgement calls those checks cannot make.

## One source of truth for shared behavior

- Shared per-frame policy lives in `nescli/src/frame_driver.rs`. A front end
  translates native events into `Action`s and applies the returned `Pacing`;
  it never re-implements movie filtering, hotkey repeat gating or throttling.
  Two windowed front ends behave identically because they run the same driver,
  not because two copies happen to match.
- Shared mappings live in one neutral module. `nescli/src/pad_key.rs` owns the
  `PadKey -> Button` table; each front end only maps its native key codes to
  `PadKey`. When a native mapping test exists, assert parity with the other
  front end's mapping instead of restating the table.
- A shared module names no front-end type. Put a trait at the seam
  (`FrameSink`, `AudioSink` in `frame_driver.rs`) and implement it in the front
  end. If a shared file imports `winit`, the seam is in the wrong place.

## Naming

- Name repeated structural types instead of repeating them (`FrameMailbox`,
  not `Rc<RefCell<Option<Vec<u8>>>>` at every use).
- Name a type for what it is, not for the first caller that needed it
  (`DriverOptions`, not `LoopOptions`, once both front ends use it).
- Keep native vocabulary in the front end and domain vocabulary in the shared
  layer; translate at the boundary.

## Input and quit semantics

- Separate OS/window events from keyboard hotkeys. Window close is always
  honored; keyboard quit is a hotkey and obeys movie-mode filtering and
  key-repeat gating.
- Policy belongs to the driver. A front end only reports whether the key event
  repeated and whether it announces itself.

## Feature gates

- `wgpu`, `cpal`, `wayland` and `gamepad` are independent features: every
  gated path must compile with no features and with every combination of the
  four (`just check-features` covers all sixteen).
- A test that depends on another feature carries the matching
  `#[cfg(feature = "...")]`.
- Reject an impossible sink combination (`--video-out wgpu` in a build without
  wgpu, `--video-out wayland` without the feature or a Wayland session) before
  suggesting a rebuild or a different feature.

## Documentation is part of the change

- Renaming or moving a public type or module means grepping `AGENTS.md`,
  `GLOSSARY.md` and `docs/adr/` for the old name and updating every hit.
- A new user-visible sink, flag or domain concept gets a `GLOSSARY.md` term
  (with `_Avoid_` aliases when the name is easy to confuse), an `AGENTS.md`
  mention where an agent would look, and an ADR when the choice is non-obvious
  or constrains future work.
- Prefer one canonical document and point at it. Do not restate the same
  contract in two files.

## Logging

- Report through the `log` facade, not `println!`/`eprintln!`. ADR-0045
  (`docs/adr/0045-logging-facade.md`) is the canonical contract for levels,
  binary setup and the raw-stderr exceptions.

## Tests

- Test shared policy once in the module that owns it; test each front end's
  translation separately, and cross-check the translations against each other.
- A bug found in review gets a regression test in the same change.

## Lint allows

- `just clippy` is the bar. Fix the finding; an `#[allow]` needs a one-line
  reason and is reserved for wiring or constructor code where a refactor would
  add indirection without adding clarity.
