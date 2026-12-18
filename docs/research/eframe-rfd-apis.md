# Research: eframe / egui / rfd versions and APIs for the `nes_gui` spec (issue #248)

Researched 2026-12-18 against the **exact crate versions recommended below**
(extracted `.crate` sources from crates.io, docs.rs/crates.io metadata, and a
compile probe — not upstream `main`). Workspace toolchain at research time:
`rustc 1.100.1 (2026-11-25)`, workspace `edition = "2024"`
(`Cargo.toml`, `nescli/Cargo.toml`).

## TL;DR pin recommendation

```toml
# root Cargo.toml [workspace.dependencies]
eframe = { version = "0.38.1", default-features = false, features = [
    "accesskit", "clipboard", "default_fonts", "links",
    "system_fonts", "wayland", "x11", "glow",
] }
rfd = "0.18.0"
```

- **Do not add a direct `egui` dependency.** Use the `eframe::egui` re-export
  (`pub use {egui, egui::emath, egui::epaint}` — eframe 0.38.1 `src/lib.rs:156`).
  This removes any egui/eframe version-skew risk entirely. (If a direct dep is
  ever wanted for docs tooling, pin `egui = "0.38.1"` exactly — minor releases
  are breaking in egui's 0.x line.)
- **The feature list above is upstream's default list minus `wgpu`** (and minus
  `web_screen_reader` / `winit/default`, which are irrelevant for a native-only
  glow app), **plus `glow`**. See §1 for why `default-features = false` is
  mandatory for the "no wgpu" decision, and why `wayland`/`x11` must be listed
  explicitly (a bare `["glow"]` does not compile on Linux — probe-verified).
- **`rfd = "0.18.0"` plain**: its defaults (`xdg-portal` + `wayland`) are what
  we want on Linux; `default-features = false` without re-adding a backend
  feature breaks the Linux build (`build.rs` panics unless exactly one of
  `gtk3`/`gtk4`/`xdg-portal` is enabled).

## 1. Versions, MSRV, edition, defaults (crates.io, 2026-12-18)

| Crate | Latest stable | Released | Crate `rust-version` (MSRV) | Edition |
|---|---|---|---|---|
| `eframe` | **0.38.1** | 2026-12-15 | 1.95 | 2024 |
| `egui` | **0.38.1** | 2026-12-15 | 1.95 | 2024 |
| `rfd` | **0.18.0** | 2026-11-07 | 1.92 | 2021 |

Sources: crates.io API `GET /api/v1/crates/{eframe,egui,rfd}` (requires a
`User-Agent` header; `max_stable_version`, per-version `rust_version`/`edition`).
Both fit this workspace: edition-2024 crates, MSRVs (1.95 / 1.92) well below
the workspace toolchain (1.100.1). `rfd` being edition 2021 is irrelevant —
edition only matters for the crate being built.

### eframe 0.38.1 features (`Cargo.toml.orig` `[features]`)

- `default = ["accesskit", "clipboard", "default_fonts", "links",
  "system_fonts", "wayland", "web_screen_reader", "wgpu", "winit/default",
  "x11"]` — **`wgpu` is a default feature; `glow` is not in defaults at all.**
  So `eframe = "0.38.1"` with no feature surgery pulls the wgpu renderer.
- `glow = ["dep:egui_glow", "dep:glow", "dep:glutin-winit", "dep:glutin"]`
- `wgpu = ["wgpu_no_default_features", "egui-wgpu/default"]`;
  `wgpu_no_default_features = ["dep:wgpu", "dep:egui-wgpu", "dep:pollster"]`
- `wayland` / `x11` forward to `egui-winit/{wayland,x11}`, `glutin?/…`,
  `glutin-winit?/…`, `egui_glow?/…`, `egui-wgpu?/…`. The `wayland` entry is
  annotated *"Required for Linux support (including CI!)"*. eframe's own
  `winit` dep is `default-features = false, features = ["rwh_06"]`, so with
  `default-features = false` on eframe and neither `wayland` nor `x11`
  selected, winit hits
  `compile_error!("The platform you're compiling for is not supported by winit")`
  — reproduced in the probe before adding the features back.

### Confirming the "no wgpu" map decision (what default `wgpu` would pull)

crates.io sparse index (`index.crates.io/ef/ra/eframe`, `eg/ui/egui-wgpu`):

- `egui-wgpu 0.38.1` → `wgpu ^30.0`, `default-features = false`,
  features `["std", "wgsl", "web"]`; plus `egui-wgpu/default` (via eframe's
  `wgpu` feature) pulls `wgpu/default`, `wgpu/webgl`, etc.
- eframe native `wgpu` dep: `^30.0`, features `["std"]` (wasm target entry).

Resolved in a probe lockfile that is **30.0.2**. The workspace already pins
**wgpu 31.0.1** for `nescli` (root `Cargo.toml`). Default-featured eframe would
therefore put **two wgpu majors (30.x and 31.x) in one build graph** — exactly
what the map's "no wgpu" note avoids. The glow-only pin above has **no wgpu in
`cargo tree`** (probe-verified). Glow side versions (sparse index + probe
lockfile): `glow ^0.17.0` → 0.17.0, `glutin ^0.32.3` → 0.32.3,
`glutin-winit` 0.5.0, `egui_glow` 0.38.1.

### Renderer selection

`eframe::Renderer` (`src/epi.rs:667`): variants exist only under their feature
(`Glow` under `glow`, `Wgpu` under `wgpu_no_default_features`); `Default`
picks `Glow` when only glow is enabled, `Wgpu` when only wgpu, and prefers
`Wgpu` if both; `compile_error!` if neither. With the recommended pin,
`NativeOptions::default()` already selects `Renderer::Glow`; spelling it out
(`renderer: eframe::Renderer::Glow`) is harmless and makes intent explicit.
`NativeOptions` also carries `glow_options: egui_glow::GlowConfiguration`
(`epi.rs:400`) — relevant for vsync, §4.

## 2. App trait shape — `ui()`, not `update()` (breaking vs older tutorials)

eframe 0.38.1 `src/epi.rs:164` `pub trait App`:

```rust
fn logic(&mut self, ctx: &egui::Context, frame: &mut Frame) { /* default no-op */ }
fn ui(&mut self, ui: &mut egui::Ui, frame: &mut Frame);       // REQUIRED
```

- There is **no `update()` method in 0.38**. The ticket's wording
  ("inside eframe's `update()`") is obsolete at the pinned version: the spec
  must say implement `eframe::App::ui(&mut self, ui: &mut egui::Ui, frame: &mut eframe::Frame)`.
- `logic()` runs before each `ui()` pass and also when the window is hidden
  (via `Context::run_logic`) but **may not paint**. Natural split for `nes_gui`:
  emulation step in `logic()` (or at the top of `ui()`), painting only in `ui()`.
- Entry point unchanged in shape:
  `eframe::run_native(app_name: &str, native_options: NativeOptions, app_creator: AppCreator<'_>) -> Result`
  (`src/lib.rs:293`, native + a renderer feature required), with
  `AppCreator = Box<dyn FnOnce(&CreationContext<'_>) -> Result<Box<dyn App>, Box<dyn Error>>>` —
  the closure receives `cc: &CreationContext` whose `cc.egui_ctx: &Context` is
  where you `load_texture` once (§5).

## 3. Top menu bar + closing from a menu item

**Panel:** `egui::Panel` (`src/containers/panel.rs:207`), `Panel::top(id_salt)`
(`:268`, non-resizable), `show(self, ui: &mut Ui, add_contents) -> InnerResponse<R>`
(`:425`). The old `TopBottomPanel` name is **gone in 0.38** (no occurrences in
egui 0.38.1 source); use `Panel::top` / `Panel::left` / … `CentralPanel` still
exists. Panels are shown before `CentralPanel` (which must be last).

**Menu bar:** `egui::MenuBar` (`src/containers/menu.rs:321`),
`MenuBar::new().ui(ui, |ui| { … })` (`:361`); items via
`ui.menu_button("File", |ui| { … }) -> InnerResponse<Option<R>>`
(`src/ui.rs:3059`, `impl IntoAtoms` label).

**Close:** `egui::ViewportCommand::Close` (root viewport: shuts the app down)
sent via `Context::send_viewport_cmd(&self, command)` (`src/context.rs:4585`,
→ `send_viewport_cmd_to(self.viewport_id(), …)` `:4605`). Both spellings
compile in 0.38.1 (probe-verified): `ui.ctx().send_viewport_cmd(…)` and —
because `Ui` derefs to `Context` (`src/ui.rs:89 impl Deref for Ui`) —
`ui.send_viewport_cmd(…)`, which is the spelling used in the `MenuBar` doc
example (`menu.rs:314`). Prefer the explicit `ui.ctx().…` in the spec.

**Close the menu itself after an item:** `ui.close()` (`src/ui.rs:1289`,
`&self`, tags-based) — **`ui.close_menu()` no longer exists** (probe error
E0599 in 0.38.1, compiler suggests `close`).

Probe-verified skeleton (compiles as-is at the pins above):

```rust
eframe::egui::Panel::top("top_bar").show(ui, |ui| {
    eframe::egui::MenuBar::new().ui(ui, |ui| {
        ui.menu_button("File", |ui| {
            if ui.button("Open…").clicked() {
                self.picked = rfd::FileDialog::new()
                    .add_filter("NES ROM", &["nes"])
                    .pick_file();
                ui.close();
            }
            if ui.button("Quit").clicked() {
                ui.ctx().send_viewport_cmd(eframe::egui::ViewportCommand::Close);
            }
        });
    });
});
```

Note: the blocking `pick_file()` (§6) runs **on the UI thread inside the menu
callback** — the native dialog is modal and the egui loop simply waits;
no repaint/pacing guarantees apply while it is open. That is the intended
simple design for `nes_gui`; no async plumbing needed.

## 4. Pacing: `request_repaint_after`

`Context::request_repaint_after(&self, duration: Duration)` (`context.rs:2198`,
→ `request_repaint_after_for(duration, viewport_id)`), plus
`request_repaint_after_secs(f32)` (`:2206`).

Doc contract (context.rs, paraphrased with the load-bearing sentences verbatim
in spirit): *"Request repaint after at most specified duration… The backend
can choose to repaint sooner… only the smallest duration will be considered"*
and the **quirk**: *"Duration begins at the next frame… it's not that we are
requesting repaint within X duration. We are rather timing out during app idle
time where we are not receiving any new input events"* (i.e. the timer starts
after the current frame/vsync swap, it is not an absolute deadline).

Native plumbing (eframe 0.38.1 `src/native/run.rs`): egui's repaint callback
becomes `UserEvent::RequestRepaint` with an `Instant::now() + delay` deadline;
`check_redraw_requests` then sets `ControlFlow::WaitUntil(min(next_repaint))`
(or `Wait`), and calls `request_redraw()` when due. Stale requests (old
cumulative pass number) are discarded. Hidden/minimized windows are throttled
separately — pacing promises apply to visible windows.

Consequences for a steady ~16.6 ms cadence:

- **Achievable**: call `ctx.request_repaint_after(Duration::from_micros(16_667))`
  **every frame** (in `ui()`; probe-verified spelling
  `ui.ctx().request_repaint_after(Duration::from_micros(16667))`). Each frame
  re-arms the timer, so the loop wakes at a ~60 Hz cadence.
- **It is relative, not absolute**: because the delay is measured from the
  next frame/idle point, wall-clock drift accumulates if the callback itself
  overruns 16.7 ms — the frame simply slips to the next wake; there is **no
  catch-up burst** and no dropped-frame accounting. If the spec wants
  emulation-time accounting to stay honest, advance the emulated machine by
  elapsed wall time (or fixed steps with a bounded catch-up count), not by
  assuming exactly one frame per wake.
- `request_repaint()` (immediate) exists for input-driven redraws; note
  `request_repaint_after(Duration::ZERO)` internally requests two repaints
  (a settle frame). Don't use zero for the steady cadence.
- **Vsync interaction (glow default)**: `GlowConfiguration.vsync` defaults to
  `true` ("limiting the FPS to the display refresh rate", `egui_glow-0.38.1
  src/lib.rs:117ff`; default `vsync: true` `:145`), settable via
  `NativeOptions.glow_options`. On Wayland eframe always paces by compositor
  frame callbacks and the flag is ignored. On a 60 Hz X11 display, vsync +
  16.7 ms `WaitUntil` compose to a steady 60 Hz; on a 120/144 Hz display the
  16.7 ms timer is the binding constraint. (For contrast, the wgpu backend's
  `SurfaceConfig::LOW_LATENCY` present mode is `AutoVsync` —
  `egui-wgpu-0.38.1 src/lib.rs:85` — one more reason the two backends pace
  slightly differently; irrelevant under the glow pin.)

## 5. Frame texture: `ColorImage`, `TextureHandle::set`, nearest-neighbour

Types live in `epaint` 0.38.1, re-exported through `egui`/`eframe::egui`.

- **Build from raw RGBA**: `ColorImage::from_rgba_unmultiplied([256, 240], rgba: &[u8])`
  (`epaint/src/image.rs:120`) — **panics unless `w*h*4 == rgba.len()`**;
  `from_rgba_premultiplied` (`:135`) is the premultiplied-alpha twin. For an
  opaque NES frame (alpha = 255) the two are visually identical; use
  `from_rgba_unmultiplied`. Also available: `ColorImage::new([w,h], Vec<Color32>)`,
  `filled`, and `pixels_mut()` for reusing one buffer.
- **Create once**: `Context::load_texture(&self, name: impl Into<String>, image: impl Into<ImageData>, options: TextureOptions) -> TextureHandle`
  (`egui/src/context.rs:2833`) — docs warn to call once per texture, not per
  frame. In eframe this happens in the `run_native` creator closure via
  `cc.egui_ctx`. (`load_texture_cached` exists for procedural textures but is
  the wrong tool here.)
- **Update per frame**: `TextureHandle::set(&mut self, image: impl Into<ImageData>, options: TextureOptions)`
  (`epaint/src/texture_handle.rs:70`) — full-texture re-upload;
  `set_partial(pos, …)` (`:78`) exists if only a sub-rectangle changes.
- **Nearest-neighbour**: `TextureOptions::NEAREST` (`epaint/src/textures.rs:191`:
  magnification `Nearest`, minification `Nearest`, `ClampToEdge`, no mips;
  contrast `LINEAR`, the default). Pass it at **load and at every `set()`**.
  The `Image` widget's `.texture_options(...)` is **ignored for
  `ImageSource::Texture`** ("since that texture is already created… set the
  options when creating the texture instead" — `egui/src/widgets/image.rs`
  `texture_options` doc): texture filtering is fixed at
  `load_texture`/`set` time. Setting it on the widget too is harmless but does
  nothing.
- **Display**: `egui::Image::from_texture(texture: impl Into<SizedTexture>)`
  (`widgets/image.rs:102`) — note `SizedTexture: From<&TextureHandle>`
  (`load.rs:488`) exists but `From<TextureHandle>` does **not** (probe E0277):
  pass `&tex`, not `tex.clone()`. Related renames (probe
  deprecation warnings): `TextureHandle::size_vec2` → `resolution_vec2`
  (`texture_handle.rs:103`, old name deprecated at `:109`); tuple form
  `SizedTexture::from((id, vec2))` also works.
- **Per-frame cost shape**: `256·240·4 = 245,760` bytes ≈ 240 KiB CPU→GPU
  upload per `set()`, plus a fresh `Vec<Color32>` (61,440 px) allocation per
  `from_rgba_unmultiplied` call if rebuilt each frame. Cheaper shape: keep one
  `ColorImage`, overwrite via `pixels_mut()`, `set(img.clone(), NEAREST)`, or
  `set_partial` if the dirty region is ever partial. Either is fine at 60 Hz;
  the spec should not mandate rebuilding the `ColorImage` from bytes per frame
  without noting the allocation.

Probe-verified core loop:

```rust
let img = eframe::egui::ColorImage::from_rgba_unmultiplied([256, 240], &rgba);
let tex = cc.egui_ctx.load_texture("nes", img.clone(), eframe::egui::TextureOptions::NEAREST);
// per frame:
tex.set(self.img.clone(), eframe::egui::TextureOptions::NEAREST);
ui.add(eframe::egui::Image::from_texture(&tex)
    .texture_options(eframe::egui::TextureOptions::NEAREST)); // no-op for textures, harmless
```

## 6. `rfd` 0.18.0: `FileDialog`, `*.nes` filter, blocking `pick_file()`

Sync builder (`rfd/src/file_dialog.rs`):

```rust
pub fn new() -> Self                                   // :36 (non-wasm)
pub fn add_filter(mut self, name: impl Into<String>, extensions: &[impl ToString]) -> Self  // :56
pub fn pick_file(self) -> Option<PathBuf>              // :145
```

- `FileDialog::new().add_filter("NES ROM", &["nes"]).pick_file() -> Option<PathBuf>`
  is the whole API needed. **Extensions are given without a dot** (`"nes"`,
  not `"*.nes"` / `".nes"`); backends format `*.{ext}` themselves
  (`*` is special-cased as "any").
- **Cancel (or backend failure) ⇒ `None`.** There is no error type to handle
  on the sync path. `AsyncFileDialog::pick_file()` returning
  `Option<FileHandle>` is a different API — do not spec that one.
- Optional extras if the spec wants them: `set_directory(path)`,
  `set_title(…)`, `set_file_name(…)`; `set_parent(&W)` where
  `W: HasWindowHandle + HasDisplayHandle` (`:101`, Linux **XDG only**.
  **`set_show_hidden_files` is GTK3-only** on Linux (doc at `:124`), silently
  ineffective under the portal backend — don't spec it.)

### Linux backends and system packages (the CI-relevant part)

`rfd` `Cargo.toml.orig`: `default = ["xdg-portal", "wayland"]`;
`gtk3 = ["gtk-sys", "glib-sys", "gobject-sys"]`, `gtk4 = ["dep:gtk4"]`,
`xdg-portal = ["pollster"]`. `build.rs`: on Linux/BSD etc. **exactly one**
backend feature must be enabled or the build panics
(*"You need to enable exactly one backend feature: `gtk3`, `gtk4` or
`xdg-portal`"*). Backend module selection in `src/backend.rs` mirrors this:
`#[cfg(all(rfd_unixlike, not(feature = "gtk3"), not(feature = "gtk4")))]`
→ `xdg_desktop_portal`.

Default **xdg-portal** backend (crate docs `src/lib.rs`, "XDG Desktop Portal
backend"):

- Talks D-Bus to `org.freedesktop.portal.FileChooser` through **libdbus
  dlopened at runtime** (`portal/ffi.rs:201`: tries
  `libdbus-1.so.3` then `libdbus-1.so` via `dlopen`) — **no link-time or
  build-time system packages** (no `libdbus-1-dev`, no GTK dev packages).
- Runtime requirements: a session bus plus a portal backend installed
  (`xdg-desktop-portal-gtk` / `-gnome` / `-kde`; the wlroots portal does not
  implement the required D-Bus API). If libdbus/portal fails it **warns
  "Using zenity fallback"** and runs `zenity --file-selection …` as a
  subprocess (`backend/linux/zenity.rs:40`,
  `backend/xdg_desktop_portal.rs:104`); zenity failure is logged and the call
  returns `None` (`:108`).
- **CI/headless conclusion**: `cargo check`/build in CI needs **no GTK or
  libdbus development packages** with the default features — the probe built
  rfd 0.18.0 cleanly on this machine with defaults. *Running* a dialog needs
  a desktop session (bus + portal or zenity); in a headless CI job
  `pick_file()` simply returns `None`. The spec should therefore treat dialog
  failure as "no file chosen" and never gate tests on it.
- The alternative GTK backends (`default-features = false, features = ["gtk3"]`
  or `["gtk4"]`) need C libraries **and headers at build time**
  (`libgtk-3-dev` / `libgtk-4-dev` on Debian, `gtk3-devel`/`gtk4-devel` on
  Fedora, `gtk3`/`gtk4` on Arch — `src/lib.rs` table). **Avoid**: strictly
  worse CI story for zero benefit here.

## 7. Dependency hygiene for the spec

Root `[workspace.dependencies]` (matching this repo's convention of pinning
everything at the root):

```toml
eframe = { version = "0.38.1", default-features = false, features = [
    "accesskit", "clipboard", "default_fonts", "links",
    "system_fonts", "wayland", "x11", "glow",
] }
rfd = "0.18.0"
```

Rationale, point by point:

- `default-features = false` is **load-bearing**: without it, eframe's
  default `wgpu` feature pulls `egui-wgpu` + `wgpu ^30` (§1), doubling the
  workspace's wgpu majors (31.0.1 is already pinned for `nescli`).
- `glow` is the only renderer feature enabled ⇒ `Renderer::default()` is
  `Renderer::Glow`, and no wgpu appears in the Linux dependency tree
  (probe: `cargo tree` shows `glow 0.17.0`, `glutin 0.32.3`,
  `glutin-winit 0.5.0`, `egui_glow 0.38.1`, zero wgpu).
- `wayland` + `x11` must be explicit (probe: omitting both ⇒ winit
  platform `compile_error!`). `default_fonts` bundles fonts via
  `include_bytes!` (without it egui has no bundled font set).
  `accesskit`/`clipboard`/`links`/`system_fonts` are kept from upstream
  defaults for a usable desktop app (a11y, OS clipboard, clickable links,
  fallback system fonts); dropping any of them is a product choice, not a
  compile requirement. `web_screen_reader` is wasm-only — omit.
- **No direct `egui` dep**: consume `eframe::egui` (re-export,
  `eframe/src/lib.rs:156`). The probe compiled the full menu/texture/dialog
  surface using only `eframe::egui::…` paths. If a future crate needs egui
  types in its public API, add `egui = "0.38.1"` then — cargo feature
  unification will keep it aligned with eframe's `^0.38.1` requirement, but
  an unnecessary direct dep now only adds a skew hazard.
- `rfd = "0.18.0"` with defaults (`xdg-portal`, `wayland`): see §6 for why
  `default-features = false` must not be used casually here.
- Exact pins (`"0.38.1"`, `"0.18.0"`) rather than `"0.38"`/`"0.18"`: egui's
  0.x minors are breaking (0.38 already renamed `App::update`→`App::ui`,
  `TopBottomPanel`→`Panel`, `close_menu`→`close` vs older releases), so the
  spec should name the patch version it verified. Cargo still resolves
  `^0.38.1` semantics from the pin; the point is preventing a silent bump to
  e.g. 0.39 in a future `cargo update -w` from breaking the GUI crate.

## 8. Verification performed for this note

- crates.io API (`max_stable_version`, `rust_version`, `edition`, release
  dates) for `eframe`, `egui`, `rfd`, queried 2026-12-18.
- crates.io sparse index for dependency version requirements
  (`eframe`→`wgpu ^30.0`, `glow ^0.17.0`, `glutin ^0.32.3`, `winit ^0.30.13`;
  `egui-wgpu`→`wgpu ^30.0` features `std,wgsl,web`).
- Extracted `.crate` sources for `eframe-0.38.1`, `egui-0.38.1`,
  `egui-wgpu-0.38.1`, `egui_glow-0.38.1`, `epaint-0.38.1`, `rfd-0.18.0`;
  all API claims above cite file:line in those trees.
- **Compile probe** (throwaway crate, `edition = "2024"`, rustc 1.100.1,
  `--offline` against the local registry cache): first with
  `eframe = { default-features = false, features = ["glow"] }` + direct
  `egui` (failed on winit platform until `wayland`/`x11` were added; failed
  on `ui.close_menu()` and `SizedTexture::from(id, size)` /
  `TextureHandle` by-value — hence §3/§5 spellings), then final form with
  **only** `eframe` (full recommended feature list) + `rfd`, no direct egui:
  `cargo check` clean, and `cargo tree` contains no wgpu. The probe exercised
  `App::ui`, `Panel::top`, `MenuBar`, `menu_button`, `ui.close()`,
  `ui.ctx().send_viewport_cmd(ViewportCommand::Close)` (and separately
  `ui.send_viewport_cmd(…)`, also accepted via `Deref`),
  `request_repaint_after`, `load_texture`/`TextureHandle::set` with
  `TextureOptions::NEAREST`, `Image::from_texture(&tex)`, and
  `FileDialog::new().add_filter("NES ROM", &["nes"]).pick_file()`.
  A running window was **not** launched (headless research environment);
  runtime behaviour claims are from the crate sources cited, not observation.

## Sources

- crates.io API: https://crates.io/api/v1/crates/eframe ,
  https://crates.io/api/v1/crates/egui , https://crates.io/api/v1/crates/rfd
  (versions 0.38.1 / 0.38.1 / 0.18.0; MSRV/edition/release-date fields).
- crates.io sparse index: https://index.crates.io/ef/ra/eframe ,
  https://index.crates.io/eg/ui/egui-wgpu (dependency `req` fields).
- docs.rs (same versions): https://docs.rs/eframe/0.38.1/eframe/ ,
  https://docs.rs/egui/0.38.1/egui/ , https://docs.rs/rfd/0.18.0/rfd/
- Upstream source trees are the published crates above
  (https://github.com/emilk/egui — eframe/egui/egui-wgpu/egui_glow crates;
  https://github.com/rust-lang/rfd is *not* upstream — rfd is
  https://github.com/PolyMeilex/rfd). File:line citations refer to the
  extracted 0.38.1 / 0.18.0 crate sources.
