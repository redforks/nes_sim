# egui_kittest API and version for egui 0.38.1

Research only. No production code changed. This note answers wayfinder
ticket #374 on map #373 ("Map: nes_gui GUI e2e tests with egui_kittest"):
which `egui_kittest` version matches this workspace's egui 0.38.1, what
its harness API does, and whether `NesGuiApp::ui`'s `&mut eframe::Frame`
parameter blocks direct harness use. A throwaway probe (dev-dependency +
two tests appended to `nes_gui/src/tests.rs`, run on this branch, then
reverted) verified the recommendation compiles and drives the real app;
the probe code is not committed.

## Recommendation

- Add `egui_kittest = "0.38.1"` as a **dev-dependency of `nes_gui` only**,
  with exactly one feature: `eframe`. Keep `snapshot`, `wgpu`, and
  `video` off (see "Features" below). Follow the workspace convention
  ("ALL dependencies managed here", root `Cargo.toml:5`) by declaring it
  in `[workspace.dependencies]` and referencing it as
  `egui_kittest = { workspace = true, features = ["eframe"] }` under
  `nes_gui`'s `[dev-dependencies]`; a direct version string in
  `nes_gui/Cargo.toml` also has precedent (`naga`).
- Drive the app with the eframe harness path, **not** a `ui` closure:

  ```rust
  let mut harness = egui_kittest::Harness::builder()
      .with_size(egui::Vec2::new(900.0, 700.0))
      .build_eframe(|_cc| NesGuiApp::with_loaded(loaded_configs_for_test()));
  ```

  The closure must ignore the `CreationContext` and return
  `NesGuiApp::with_loaded(...)` (private, `nes_gui/src/lib.rs:746`). Do
  **not** call `NesGuiApp::new(cc)` (`nes_gui/src/lib.rs:705`): it loads
  every persisted config from the real settings path, opens gilrs
  gamepads, reads the OS locale, and inserts `FrameGpu` pipelines —
  all forbidden in the test path by the map's settled scope.
- **No production seam is needed for v1.** The `eframe` feature exists
  precisely for this: it fabricates a synthetic `eframe::Frame` and
  `CreationContext` for tests (below), so `ui(&mut self, ui, frame)` at
  `nes_gui/src/lib.rs:2954` does not block harness use. This changes the
  premise of the prototype ticket (#381): its question is answered in
  the affirmative by source reading plus the probe, and what remains
  for it is confirming the frame-touching paths (idle inhibition,
  `show_frame`) stay inert headlessly, not extracting a frame-free seam.
- The fixture belongs in-crate as a `#[cfg(test)]` module beside
  `nes_gui/src/tests.rs` (map Notes), reusing
  `loaded_configs_for_test()` (`nes_gui/src/tests.rs:5094`, all-default
  configs, English). No new public API.

## Version match

- `egui_kittest 0.38.1` exists on crates.io/docs.rs (published
  2026-12-15) and depends on `egui 0.38.1` (`default-features = false`),
  optionally `eframe 0.38.1` (`default-features = false`), and
  `kittest 0.5.0`. It is version-locked to the workspace's
  `eframe 0.38.1` / `egui 0.38.1` (root `Cargo.toml:94`, `Cargo.lock`
  egui 0.38.1). `rust-version = "1.95"` for the crate; local toolchain
  is newer.
- Feature unification is benign: the probe resolved and compiled
  against the workspace exactly as-is. The workspace `eframe` already
  enables `accesskit` and `default_fonts` (root `Cargo.toml:95-104`),
  which the harness needs (below); `egui_kittest/eframe` additionally
  enables `eframe/accesskit`, already on.

## Features

From `egui_kittest-0.38.1/Cargo.toml` (`[features]`):

| Feature | Pulls in | Verdict |
|---|---|---|
| `eframe` | `dep:eframe`, `eframe/accesskit` | **On.** Enables `Harness::new_eframe` / `HarnessBuilder::build_eframe` and the synthetic `Frame`. |
| `snapshot` | `dify`, `image/png`, `open`, `tempfile` | Off. Map settles no screenshot/snapshot assertions in v1. |
| `wgpu` | `egui-wgpu`, `pollster`, `image`, `wgpu` (metal/dx12/vulkan/gles), `eframe?/wgpu` | Off. No GPU renderer needed; interaction tests never call `render()`/`snapshot()`. |
| `video` | `snapshot` | Off. Recording only. |
| `x11` | `eframe?/x11` (compile shim) | Off; workspace eframe already has `x11` on Linux. |

With all of `snapshot`/`wgpu`/`video` off the default renderer is
`LazyRenderer`, which does nothing until a render is requested — no
GPU, display, or windowing is touched.

## The `eframe::Frame` question

`HarnessBuilder::build_eframe` (`egui_kittest` `builder.rs:287`,
docs.rs 0.38.1) requires `State: eframe::App + 'static` and:

1. builds `eframe::CreationContext::_new_kittest(ctx)`
   — `egui_ctx` set, `storage: None`, `wgpu_render_state: None`,
   `window: None`, raw handles `Err(NotSupported)`
   (`eframe-0.38.1/src/epi.rs:131-150`);
2. builds `eframe::Frame::_new_kittest()` — same inert fields
   (`epi.rs:816-838`), so `frame.wgpu_render_state()` returns `None`
   and `frame.winit_window()` returns `None`;
3. runs one initial pass, then per step calls `app.logic(ui, frame)`
   followed by `app.ui(ui, frame)` (`app_kind.rs:35-45`).

`NesGuiApp` touches `frame` in exactly three places, all inert under
the synthetic frame:

- `show_frame(ui, fullscreen, frame.wgpu_render_state())`
  (`lib.rs:3235`): with `None`, a loaded machine falls back to
  `Image::from_texture(texture)` (`lib.rs:1937`); the no-ROM
  (`LoadState::Empty`) path draws only a label and never uses it.
- `sync_idle_inhibition(frame)` (`lib.rs:814`, called from both
  `logic` and `ui`): `winit_window()` is `None`, so `minimized =
  false`; with no ROM loaded `wants_repaint()` is false, so
  `should_inhibit(...)` is false and no OS inhibitor is engaged.
  (Loaded-machine cases are fog on the map; the fixture should
  re-check this if a loaded-state fixture ever lands.)
- Frame pipelines in `NesGuiApp::new` are never reached because the
  fixture builds via `with_loaded`, which constructs no GPU resources
  (`lib.rs:746-800` doc: "No filesystem, locale, font-service, or GPU
  access happens here").

Conclusion: a frame-free extraction of `ui` is **not** the known
pattern for egui 0.38 — `build_eframe` is. The prototype ticket should
confirm this empirically per-window rather than refactor production.

## Harness API (0.38.1)

Sources: `egui_kittest` `lib.rs`/`builder.rs`/`node.rs` and
`kittest-0.5.0` `query.rs`/`node.rs`, all via docs.rs 0.38.1 and the
published crate source.

### Construction

- `Harness::new_ui(closure)`, `Harness::new_ui_state(closure, state)`,
  `Harness::new_eframe(builder)` — the closure runs **once immediately
  at construction** to build the initial tree.
- `Harness::builder()` → `HarnessBuilder`:
  - `build_ui(closure)` / `build_ui_state(closure, state)` /
    `build_eframe(|cc| State)` (eframe feature).
  - `with_size(Vec2)` — default 800×600. Pin explicitly (probe used
    900×700; config windows need the room, and off-screen widgets are
    discarded from the accessibility tree).
  - `with_pixels_per_point(f32)` — default 1.0.
  - `with_theme(Theme)` — default Dark.
  - `with_os(OperatingSystem)` — default `Nix` regardless of host;
    pin this for determinism (shortcut-label rendering differs by OS).
  - `with_max_steps(u64)` — default 4; `run()` panics past it.
  - `with_step_dt(f32)` — default 0.25s per step.
  - `with_accessibility_check(bool)` — **default true** (below).
  - `with_context_setup(|ctx| ...)` — runs before the first pass;
    the place for fonts/styles/image loaders. The harness applies its
    own settings after (no cursor blink, no scroll animation,
    `animation_time = 0`).
  - `allow_missing_glyphs()` — default policy panics on tofu.
  - `with_fit_contents()` — ui-closure harnesses only; not for eframe.

### Running frames

- `run() -> u64` — step until no repaint is requested, animations are
  done, and the frame is single-pass; panics if `max_steps` is
  exceeded (with repaint causes). `try_run()` / `run_ok()` return the
  error/`None` instead.
- `step()` — one frame per queued event (each event gets its own
  frame), or one frame if none queued. `run_steps(n)` — `step()` × n,
  never checks settling. This is the only correct driver while a
  modal config window is open (probe finding 3 below).
- `set_size(Vec2)`, `set_pixels_per_point(f32)` on a live harness.
- Viewport commands from the app are mostly dropped: only
  `InnerSize` is applied (harness resizes itself) and, with the
  snapshot/wgpu features off, `Screenshot` is not fulfilled
  (`lib.rs` `handle_viewport_commands`). `Fullscreen` is **not**
  applied to the input viewport, so `NesGuiApp::is_fullscreen`
  (`lib.rs:1579`, reads `input.viewport().fullscreen`) stays false in
  harness runs unless the fixture sets
  `harness.input_mut()` viewport state itself — the fullscreen menu
  item's effect is assertable via `harness.output()` viewport
  commands, not via rendered chrome. (Source-derived; not probed.)

### Finding widgets

Requires `use egui_kittest::kittest::Queryable as _;` (the trait is
re-exported as `egui_kittest::kittest`). All queries are over the
AccessKit tree the harness maintains (`ctx.enable_accesskit()` is set
by the harness itself):

- `get_by_label(label)` — panics if absent or ambiguous;
  `query_by_label(label) -> Option<Node>` — `None` if absent, panics
  if ambiguous. `get_all_by_label` / `query_all_by_label` for multiples.
- `get_by_label_contains(substr)` and `query_by_label_contains` —
  needed for items whose accessible label includes a shortcut hint
  (probe finding 1).
- `get_by_role(role)` / `get_by_role_and_label(role, label)`,
  `get_by_value(value)`, generic `get_by(|&node| pred)` via
  `kittest::by()`.
- Nodes are labelled-by aware: a label node referenced by another
  widget is filtered out of label query results.

`Node` (`egui_kittest::node::Node`, via `kittest::NodeT`):
`accesskit_node()` (role, label, value, `toggled()`, `is_focused()`,
`is_disabled()`, `numeric_value()`), `rect()`, `children()`,
`children_recursive()`, `parent()`.

### Sending input

- Pointer: `node.click()` (move + press + release at the node centre
  with real `egui::Event::PointerButton`s — prefer this, it exercises
  visibility and hit-testing), `click_secondary()`,
  `click_button(btn)`, `click_modifiers(...)`, `hover()`,
  `node.focus()`, `node.type_text(s)` (queues a `Text` event; does not
  focus by itself). Harness-level: `hover_at(pos)`, `drag_at(pos)` /
  `drop_at(pos)`, `remove_cursor()`.
- AccessKit actions (bypass pointer/visibility): `click_accesskit()`,
  `increment_accesskit()` / `decrement_accesskit()`,
  `set_value_accesskit(f64)` / `set_text_value_accesskit(&str)`,
  `scroll_to_me()`, `scroll_up/down/left/right()`.
- Keyboard: `harness.key_press(Key)`, `key_down`/`key_up`,
  `key_combination(&[Keys])`, `key_press_modifiers(modifiers, key)`,
  `key_combination_modifiers(...)`, generic `event(egui::Event)` /
  `event_modifiers(event, modifiers)`.
- Queued input takes effect on the next `run()`/`step()`; query
  results only refresh after a frame runs.

### Reading state afterwards

- `harness.state()` / `state_mut()` / `into_state()` — for
  `build_eframe`, `State` is the app itself (`NesGuiApp`), so
  in-crate tests can assert on app fields directly (probe asserted
  `harness.state().config.is_open()`).
- `node.accesskit_node().toggled()` / `.value()` / `.is_disabled()` /
  `.is_focused()` for widget-level observable state without reaching
  into the app.
- `harness.output()` — last frame's `FullOutput` (viewport commands).

### Accessibility check (default on)

After every settled `run()`, the harness panics if any visible input
widget lacks an accessible name (`check_accessibility`, default
true). The probe's menu-bar and File/Config-menu passes satisfied
this with no widget changes. `harness.unnamed_widgets()` lists
offenders without panicking; `with_accessibility_check(false)` is the
escape hatch if a window (e.g. icon-only controls) needs it
temporarily — prefer fixing the name.

## Headless and determinism requirements

- **Display/GPU/audio/gamepad: none required** for `build_eframe`
  without `wgpu`/`snapshot`. The probe ran under `cargo test`
  headlessly in this environment.
- **Fonts:** egui's built-in fonts come from the `default_fonts`
  feature, already enabled workspace-wide via `eframe`. The harness's
  default missing-glyph policy is `Panic`: English menus rendered fine
  in the probe, but e.g. the `✔` mute checkmark (`lib.rs:1745`) and
  any Chinese label must be verified per-window by the coverage
  tickets; `allow_missing_glyphs()` exists if a specific test
  intentionally renders them. The app's `sync_preview_font` with the
  default English config installs no system font (`install_font`
  short-circuits on `family: None`, `lib.rs:879`) and needs no CJK
  fallback (`needs_cjk_fallback()` false for English), so the fixture
  does not scan host fonts — opening the Font window may,
  which ticket #379 already scopes around.
- **Locale:** `loaded_configs_for_test()` pins `Language::English`
  and every config is a `::default()` whose `Store` path is `None`
  (`config.rs:34,263`), so saves are in-memory no-ops and the real
  `settings.toml` is never touched. `rust_i18n`'s global locale
  defaults to the `en` fallback; the fixture must not call
  `set_language` to a non-English locale in `ui` paths that persist —
  and clicking a Language menu item in tests calls
  `language_config.set()` → `save()`, which is a no-op only because
  the fixture's store path is `None`. Keep it that way.
- **OS/theme/size:** pin via builder (`with_os(Nix)` is already the
  default, `with_theme`, `with_size`) so shortcut text and layout do
  not depend on the host.
- **Clock:** the harness disables cursor blink/scroll animation and
  zeroes `animation_time`; it advances its own `predicted_dt`
  (`step_dt`) rather than wall time. `try_run_realtime` (sleeping)
  is not needed.
- **Parallel tests:** each harness owns its `egui::Context`; the one
  process-global is the i18n locale (above). `Harness` is
  `!Send`/`!Sync` — keep it on the test thread.
- **Config file:** `kittest.toml` at the workspace root only tunes
  snapshot output/diagnostics; v1 needs none.

## Probe findings (empirical, this branch, reverted)

Probe: dev-dependency `egui_kittest = { version = "0.38.1", features =
["eframe"] }`, harness built exactly as in the Recommendation, tests
appended to `nes_gui/src/tests.rs`, run with
`cargo test -p nes_gui --lib probe`. Results:

1. **It compiles and drives the real app.** `build_eframe` with
   `State = NesGuiApp` type-checks (`App + 'static` satisfied),
   `get_by_label("File").click()` + `run()` opened the File menu,
   `Load` was found, and Config → Input opened the Input window
   (`config.is_open()` true, asserted via `harness.state()`). No
   production change was needed.
2. **Exact label ≠ label-with-hint.** `query_by_label("Exit")` is
   `None` (`command_button` appends the shortcut hint to the
   accessible label, `lib.rs:1713`); `query_by_label_contains("Exit")`
   finds it. The fixture should default to `_contains` for menu items
   that carry a hint.
3. **Menu switching needs a close first.** Clicking a second menu
   title while a menu is open only closes the first (an AccessKit
   label dump after File-open → Config-click showed only
   `["File", "Control", "Config"]`); clicking Config alone works.
   Fixture helper: close the open menu (click its title again or
   `Escape`) before opening another.
4. **Modal config windows never settle.** While Input is open, `ui`
   calls `request_repaint()` every pass (`lib.rs:3095`, "keeps a
   gamepad/key capture responsive"), so `harness.run()` panics with
   `ExceededMaxStepsError` — by design, not flakiness. While any
   config window is open, drive with `step()`/`run_steps(n)`; use
   `run()` only in settled states (menus, no window).

## What this leaves for later tickets

- #381 (prototype): premise revised — no frame-free seam to extract.
  Its remaining value is per-window confirmation that `ui` completes
  headlessly (idle inhibition, font sync, viewport commands) and
  pinning the fixture shape. Recommend re-scoping it at claim time
  rather than resolving it as written.
- #375 (harness fixture): build on `build_eframe` + `with_loaded`;
  helpers needed: open-menu (with close-first), `contains` clicking,
  `run()` for menus vs `run_steps()` under modal windows.
- #376/#377/#378/#379: assert through `state()` fields and
  AccessKit node state (`toggled()`, `is_disabled()`); avoid
  `click_accesskit()` where a real pointer click works, so wiring
  breaks fail the test.
- Fullscreen assertion strategy (output viewport commands vs
  injecting viewport input state) is undecided — flagged above under
  "Running frames"; it is not a research blocker.

## Primary sources

- `egui_kittest 0.38.1` crate source and docs.rs pages for the crate,
  `Harness`, and `HarnessBuilder`:
  https://docs.rs/crate/egui_kittest/0.38.1 and
  https://github.com/emilk/egui/tree/main/crates/egui_kittest
  (`Cargo.toml` features, `src/lib.rs`, `src/builder.rs`,
  `src/app_kind.rs`, `src/node.rs`).
- `kittest 0.5.0` crate source (`src/query.rs`, `src/node.rs`) —
  `Queryable`/`NodeT`, label filtering.
- `eframe 0.38.1` crate source (`src/epi.rs:131-150,816-838`) —
  `_new_kittest` synthetic `Frame`/`CreationContext`.
- Local code: root `Cargo.toml`, `nes_gui/Cargo.toml`,
  `nes_gui/src/lib.rs` (`NesGuiApp::new:705`, `with_loaded:746`,
  `sync_idle_inhibition:814`, `install_font:879`, `is_fullscreen:1579`,
  `show_frame:1890`, `ui:2954`, repaint at `:3095`),
  `nes_gui/src/tests.rs:5094` (`loaded_configs_for_test`),
  `nes_gui/src/config.rs:34,263` (`Store`), `nes_gui/src/language.rs`
  (`LanguageConfig`), `nes_gui/locales/en.yml` (menu labels),
  `justfile:24` (`unit-test` = `cargo test --lib --workspace`, so an
  in-crate `#[cfg(test)]` module runs under the existing gate).
- Probe (throwaway, reverted): appended tests in
  `nes_gui/src/tests.rs` on branch `research/egui-kittest-api`,
  `cargo test -p nes_gui --lib probe` — outcomes in "Probe findings".
