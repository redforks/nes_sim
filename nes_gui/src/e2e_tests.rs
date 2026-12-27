//! Headless widget-driving e2e tests for [`NesGuiApp`]: the production
//! harness fixture for the `nes_gui` GUI e2e suite.
//!
//! The fixture builds the real app with
//! `egui_kittest::Harness::build_eframe` over
//! `NesGuiApp::with_loaded(loaded_configs_for_test())`. The harness
//! fabricates a synthetic `eframe::Frame` (no window, no GPU render
//! state), so `ui`'s `&mut eframe::Frame` needs no production seam, and
//! `with_loaded` keeps the whole test path off the filesystem, the
//! user's real `settings.toml`, gilrs gamepads, cpal audio, `rfd`
//! dialogs and the OS locale. There is deliberately no new public API:
//! this module is `#[cfg(test)]` and in-crate, beside `tests.rs`.
//!
//! Determinism pins, all in [`harness`]: viewport size, theme and OS
//! (shortcut-label rendering differs by OS), plus English — the loaded
//! configs pin `Language::English` and every config is a default whose
//! settings store path is `None`, so saves are in-memory no-ops.
//!
//! Helpers take `&Harness` for queries and clicks (they only queue
//! events or read the accessibility tree); only stepping needs
//! `&mut Harness`.
//!
//! Hazards the coverage tickets must respect (found by the research
//! and prototype tickets; this module is their canonical record):
//! - Settle with `run()` only when nothing modal is open. The modal
//!   config windows (Input, Hotkeys, Rewind) request a repaint every
//!   pass and never settle — drive them with `run_steps`. After the
//!   window closes, settling works again.
//! - Menu items carrying a shortcut hint expose it in their accessible
//!   label (`Save State Ctrl+S`), so match menu items with the
//!   `_contains` helpers. The exact-label helper is for hint-free
//!   labels such as `Close` and `Cancel`.
//! - The no-ROM status text appears as two accessibility nodes; assert
//!   it with `query_all_by_label_contains`, never `get`.
//! - Clicking a second menu title while a menu is open only closes
//!   the first menu. Always switch menus through [`open_menu`], which
//!   escapes first.
//! - The harness drops the `Fullscreen` viewport command instead of
//!   applying it, so `is_fullscreen` stays false; the command is only
//!   visible in the issuing frame's `output()` viewport commands and
//!   must be collected per step.
//! - The Language submenu's Chinese native label panics under the
//!   harness's default missing-glyph policy on hosts without CJK
//!   fonts. Tests that open it need the `allow_missing_glyphs()`
//!   harness variant ([`harness_allowing_missing_glyphs`]), and must
//!   not switch the process-global locale in the parallel suite:
//!   selecting Simplified Chinese would rename every label under
//!   concurrently running tests, so the Language test only presents
//!   the choices and clicks the already-selected English.
//! - The muted Control menu renders a `✔` checkmark in the Mute
//!   item's label, which wants the same glyph-tolerant variant on
//!   hosts whose fonts lack that glyph; reopening Control while
//!   muted therefore uses [`harness_allowing_missing_glyphs`] too.
//! - A Home tile's corner remove icon renders `✕` (U+2715), which
//!   some host proportional fonts lack (this suite's host does).
//!   Every harness built over a non-empty Recent Games grid
//!   therefore passes `allow_missing_glyphs = true`; production
//!   epaint falls back to tofu for a missing glyph rather than
//!   panicking, so this is a test-harness policy, not an app
//!   requirement. The removal confirmation modal is open while
//!   driving it, so those tests settle with `run_steps` only.
//! - The Audio window's sample-rate `ComboBox` has no accessible
//!   name, so a settling `run()` panics in the accessibility check
//!   while that window is open. Drive Audio with `run_steps` (or an
//!   accessibility-check-off variant), never `run()`.
//! - egui's title-bar close button is labelled `Close window`, not
//!   `Close`: the Audio and APU Monitor windows have no Close button
//!   in their body, so that label is their close control. The modal
//!   config windows (Input/Hotkeys/Rewind) close via their body
//!   `Close` button, and Font via `Accept`/`Cancel`.
//! - Home View is open at construction (on Recent Games) and pauses a
//!   running machine for as long as it is shown, so a test that
//!   injects a running `LoadState` directly must clear `home` (or
//!   leave via Back) before driving input, and frame assertions must
//!   leave Home View first. The status bar still renders `No ROM
//!   loaded` while Home View covers an empty load.
//! - Opening the Font window scans the host font list. Assert the
//!   filter text and size/accept/cancel behaviour only, never the
//!   family list contents.
//! - Slider drags are driven by fractions of the slider node's own
//!   rect (see [`drag_the_only_slider`] and [`begin_slider_drag`]),
//!   never absolute screen coordinates, so host font metrics cannot
//!   move the target. The exact dragged value is not asserted (the
//!   track inset and handle radius make it an egui implementation
//!   detail): assert that the draft changed within the slider's
//!   bounds, then that Accept/Cancel commit or discard exactly that
//!   captured draft. Where several sliders are on screen (the Audio
//!   window's Gain above Stereo Width), identify them by vertical
//!   order ([`slider_rects_top_to_bottom`]) and assert the other
//!   slider's value is untouched, so a swapped or mis-wired slider
//!   fails; the width slider node renders disabled until the Stereo
//!   Widener toggle is on.
//! - The Audio sample-rate ComboBox is reachable by role
//!   (`Role::ComboBox`): its selected text is the node's value, not
//!   a label, and its opened options are labelled `N Hz`. The
//!   stereo toggles stay pure state only because the fixture's audio
//!   stream is closed (an open stream would be reopened through
//!   cpal); the Audio interaction tests assert the stream stays
//!   closed.
//! - `Escape` is Rewind Mode's Cancel key (its default keyboard
//!   binding), so [`open_menu`]'s opening Escape cancels Rewind
//!   Mode: a test asserting menu state during Rewind Mode opens
//!   menus by direct title clicks and never via [`open_menu`].
//! - A wrapped `Label` exposes its text as the node *value*, not
//!   the label, and may expose one node per line: union the rects
//!   of every match for the label's full geometry. Guard with
//!   `bounding_box().is_some()` before `rect()`, which panics on
//!   rect-less nodes.

use egui_kittest::kittest::{NodeT as _, Queryable as _};

use super::*;
use crate::autosave::AutoSave;
use crate::hotkeys::HotkeyModifiers;
use crate::test_support::loaded_configs_for_test;
use nes_core::nes::controller::Button;
use nes_core::{SystemClock, ines::INesFile, mcu::Mcu};

/// The harness driving the real app, as returned by [`harness`].
type Harness = egui_kittest::Harness<'static, NesGuiApp>;

/// A harness around a fresh, ROM-less `NesGuiApp` built from in-memory
/// configs, with size, theme and OS pinned for determinism.
///
/// `with_loaded` does not apply the language to the i18n global (only
/// `NesGuiApp::new` does), so pin the global locale to English here:
/// the loaded configs already pin the app's language, and every
/// label query in this suite is the English catalog text.
fn harness() -> Harness {
    build_harness(false)
}

/// Like [`harness`], but tolerates missing glyphs (tofu) instead of
/// panicking on them. For tests that deliberately render a label
/// whose glyphs the host fonts may lack: the Language submenu's
/// Chinese native label and the muted Mute item's checkmark.
fn harness_allowing_missing_glyphs() -> Harness {
    build_harness(true)
}

fn build_harness(allow_missing_glyphs: bool) -> Harness {
    build_harness_with_size(egui::Vec2::new(1200.0, 900.0), allow_missing_glyphs)
}

fn build_harness_with_size(size: egui::Vec2, allow_missing_glyphs: bool) -> Harness {
    build_harness_with_configs(loaded_configs_for_test(), size, allow_missing_glyphs)
}

fn build_harness_with_configs(
    configs: LoadedConfigs,
    size: egui::Vec2,
    allow_missing_glyphs: bool,
) -> Harness {
    rust_i18n::set_locale(Language::English.tag());
    let builder = egui_kittest::Harness::builder()
        .with_size(size)
        .with_theme(egui::Theme::Dark)
        .with_os(egui::os::OperatingSystem::Nix);
    let builder = if allow_missing_glyphs {
        builder.allow_missing_glyphs()
    } else {
        builder
    };
    builder.build_eframe(move |_cc| NesGuiApp::with_loaded(configs))
}

/// One synthetic enumerated Adapter for the GPU-window harness: the
/// test seam behind the live render state's adapter list, which the
/// headless harness fabricates none of.
fn synthetic_adapter(
    name: &str,
    backend: egui_wgpu::wgpu::Backend,
    device_type: egui_wgpu::wgpu::DeviceType,
    pci_bus_id: &str,
) -> AdapterIdentity {
    AdapterIdentity {
        backend,
        vendor: 0x10de,
        device: 0x2484,
        device_type,
        pci_bus_id: pci_bus_id.to_owned(),
        name: name.to_owned(),
    }
}

/// A harness whose app was built with a synthetic adapter list, the
/// Adapter in use now, and the given persisted Adapter Selection.
fn harness_with_gpu(
    adapters: Vec<AdapterIdentity>,
    adapter_in_use: Option<AdapterIdentity>,
    adapter_selection: AdapterSelectionConfig,
) -> Harness {
    let mut configs = loaded_configs_for_test();
    // Synthetic fixtures are all presentable: the harness has no
    // surface to probe, mirroring `enumerated_adapter(.., None)`.
    configs.adapters = adapters
        .into_iter()
        .map(|identity| EnumeratedAdapter {
            identity,
            surface_compatible: true,
        })
        .collect();
    configs.adapter_in_use = adapter_in_use;
    configs.adapter_selection = adapter_selection;
    build_harness_with_configs(configs, egui::Vec2::new(1200.0, 900.0), false)
}

/// A harness whose app carries the given persisted Audio config
/// (backed by a temp settings store in persistence tests, so a
/// slider drag's save is observable by reloading it without
/// touching the real user settings file).
fn harness_with_audio_config(audio_config: AudioConfig) -> Harness {
    let mut configs = loaded_configs_for_test();
    configs.audio_config = audio_config;
    build_harness_with_configs(configs, egui::Vec2::new(1200.0, 900.0), false)
}

/// A harness whose app carries the given persisted Interface Theme
/// config, explicitly applied to the harness context. The harness
/// builder pins its initial theme (`with_theme(Dark)`) when it
/// creates the context — after the eframe creation closure runs —
/// and `with_loaded` does not apply theme configs itself, so a
/// seeded preference must be set explicitly here (as this helper
/// does, mirroring `NesGuiApp::new`'s startup apply) rather than
/// assumed from the pinned default.
fn harness_with_interface_theme_config(
    interface_theme_config: crate::interface_theme::InterfaceThemeConfig,
) -> Harness {
    let choice = interface_theme_config.choice();
    let mut configs = loaded_configs_for_test();
    configs.interface_theme_config = interface_theme_config;
    let h = build_harness_with_configs(configs, egui::Vec2::new(1200.0, 900.0), false);
    crate::interface_theme::apply_to_context(&h.ctx, choice);
    h
}

/// Open the Config > Audio... window and step it open. Always
/// `run_steps`: a settling `run()` panics on the unnamed sample-rate
/// ComboBox while the window is open (see the module doc).
fn open_audio_window(h: &mut Harness) {
    open_menu(h, "Config");
    click_by_label_contains(h, "Audio...");
    h.run_steps(5);
    assert!(
        h.state().audio_window_open,
        "Audio... should open the Audio window"
    );
}

/// Open the Config > GPU... window and step it open.
fn open_gpu_window(h: &mut Harness) {
    open_menu(h, "Config");
    click_by_label_contains(h, "GPU...");
    h.run_steps(5);
}

/// Click the widget whose accessible label is exactly `label`.
/// For hint-free labels (`Close`, `Cancel`); menu items with a
/// shortcut hint need [`click_by_label_contains`].
fn click_by_label(h: &Harness, label: &str) {
    h.get_by_label(label).click();
}

/// Click the widget whose accessible label contains `label`. The
/// default for menu items, whose labels carry their shortcut hint.
fn click_by_label_contains(h: &Harness, label: &str) {
    h.get_by_label_contains(label).click();
}

/// Open a top-level menu by title, closing any menu already open
/// first: clicking a second title while one is open only closes the
/// first, so escape the open menu, step, then click the title.
fn open_menu(h: &mut Harness, label: &str) {
    h.key_press(egui::Key::Escape);
    h.run_steps(2);
    click_by_label_contains(h, label);
    h.run_steps(3);
}

/// Open the Config menu and then one of its submenus by title,
/// stepping rather than settling: submenu clicks are driven the
/// same way the probe drove them, and no modal window is involved.
fn open_config_submenu(h: &mut Harness, title: &str) {
    open_menu(h, "Config");
    click_by_label_contains(h, title);
    h.run_steps(3);
}

/// Click the text input and type `text` into it (panics unless
/// exactly one text input is on screen). The Font window's filter
/// is the suite's first — and currently only — text input; it has a
/// hint but no accessible label, so this finds it by role rather
/// than by label. The click and the text queue together, in order,
/// and land over the following steps.
fn type_into_text_input(h: &mut Harness, text: &str) {
    {
        let input = h.get_by_role(egui::accesskit::Role::TextInput);
        input.click();
        input.type_text(text);
    }
    h.run_steps(4);
}

/// Drag the screen's only slider from `from` to `to`, each a fraction
/// of the slider node's own rect width at its centre height. Press,
/// move and release are separate steps so the drag lands as a real
/// pointer drag. Only valid while exactly one slider is on screen
/// (the Font window's size slider).
fn drag_the_only_slider(h: &mut Harness, from: f32, to: f32) {
    let rect = h.get_by_role(egui::accesskit::Role::Slider).rect();
    let end = begin_slider_drag(h, rect, from, to);
    end_slider_drag(h, end);
}

/// Press at `from` and move to `to`, each a fraction of `rect`'s
/// width at its centre height, holding the press so the caller can
/// assert the live mid-drag state before [`end_slider_drag`]
/// releases. Returns the drag-end position for the release.
fn begin_slider_drag(h: &mut Harness, rect: egui::Rect, from: f32, to: f32) -> egui::Pos2 {
    let y = rect.center().y;
    let start = egui::pos2(rect.min.x + rect.width() * from, y);
    let end = egui::pos2(rect.min.x + rect.width() * to, y);
    h.drag_at(start);
    h.run_steps(2);
    h.hover_at(end);
    h.run_steps(2);
    end
}

/// Release a drag begun by [`begin_slider_drag`] at its end position
/// and step so the release lands (and any drag-end save runs).
fn end_slider_drag(h: &mut Harness, end: egui::Pos2) {
    h.drop_at(end);
    h.run_steps(3);
}

/// Every slider on screen as `(rect, disabled, numeric value)`,
/// sorted top to bottom by rect. Multi-slider windows (Audio:
/// Output Gain above Stereo Width) are identified by this expected
/// geometry; single-slider callers use [`drag_the_only_slider`].
fn slider_rects_top_to_bottom(h: &Harness) -> Vec<(egui::Rect, bool, Option<f64>)> {
    let mut sliders: Vec<(egui::Rect, bool, Option<f64>)> = h
        .query_all_by_role(egui::accesskit::Role::Slider)
        .map(|node| {
            let accesskit = node.accesskit_node();
            (
                node.rect(),
                accesskit.is_disabled(),
                accesskit.numeric_value(),
            )
        })
        .collect();
    sliders.sort_by(|a, b| {
        a.0.min
            .y
            .partial_cmp(&b.0.min.y)
            .unwrap_or(std::cmp::Ordering::Equal)
    });
    sliders
}

#[test]
fn the_menu_bar_renders_and_a_menu_opens() {
    let mut h = harness();
    h.run();

    for label in ["File", "Control", "Config"] {
        assert!(
            h.query_by_label_contains(label).is_some(),
            "the menu bar should render {label} before any interaction"
        );
    }
    // One `get` would panic: the status text is two nodes.
    assert!(
        h.query_all_by_label_contains("No ROM loaded").count() >= 1,
        "the no-ROM status text should render at rest"
    );

    // Leave Home View (open at rest, no Back with nothing loaded)
    // so its tiles cannot shadow the File menu queries below.
    leave_home_view(&mut h);

    click_by_label_contains(&h, "File");
    h.run();
    assert!(
        h.query_by_label_contains("Exit").is_some(),
        "opening File should show its items through real widgets"
    );
    assert!(
        h.get_by_label_contains("Save State")
            .accesskit_node()
            .is_disabled(),
        "Save State must stay disabled with no ROM loaded"
    );
}

#[test]
fn opening_a_second_menu_closes_the_first() {
    let mut h = harness();
    h.run();

    open_menu(&mut h, "File");
    assert!(
        h.query_by_label_contains("Exit").is_some(),
        "File should be open before switching"
    );

    open_menu(&mut h, "Config");
    assert!(
        h.query_by_label_contains("Exit").is_none(),
        "switching menus must close File before opening Config"
    );
    assert!(
        h.query_by_label_contains("Fullscreen").is_some(),
        "Config should be open after switching"
    );
}

#[test]
fn typing_into_a_text_input_reaches_the_app() {
    let mut h = harness();
    h.run();

    open_menu(&mut h, "Config");
    click_by_label_contains(&h, "Font...");
    h.run_steps(4);
    assert!(
        h.state().font_window.is_open(),
        "the Font window should open from its menu item"
    );

    // Only the resulting filter text is asserted: the window scans
    // the host font list on first show, which must stay out of the
    // assertions.
    type_into_text_input(&mut h, "Mono");
    assert_eq!(
        h.state().font_filter,
        "Mono",
        "typed text should reach the Font window's filter through the widget"
    );

    click_by_label(&h, "Cancel");
    h.run_steps(4);
    assert!(
        !h.state().font_window.is_open(),
        "Cancel should close the Font window"
    );
}

#[test]
fn file_menu_items_are_present_and_gated_without_a_rom() {
    let mut h = harness();
    h.run();

    // Leave Home View (open at rest, no Back with nothing loaded)
    // so its tiles cannot shadow the File menu queries below.
    leave_home_view(&mut h);

    open_menu(&mut h, "File");
    // `Open` carries its Ctrl+O shortcut hint in the accessible
    // label. It stays enabled and first: picking a ROM is how a load
    // starts, so it is never clicked here (it opens an `rfd` dialog).
    assert!(
        !h.get_by_label_contains("Open Ctrl+O")
            .accesskit_node()
            .is_disabled(),
        "Open should be enabled with no ROM loaded and show its Ctrl+O hint"
    );
    for label in ["Save State", "Load State", "Exit"] {
        assert!(
            h.query_by_label_contains(label).is_some(),
            "the File menu should show {label}"
        );
    }
    // Save needs a running machine, so it is disabled here; Load
    // State is enabled even with no ROM (loading switches to the
    // save's ROM). Neither is clicked: both open `rfd` dialogs.
    assert!(
        h.get_by_label_contains("Save State")
            .accesskit_node()
            .is_disabled(),
        "Save State must stay disabled with no ROM loaded"
    );
    assert!(
        !h.get_by_label_contains("Load State")
            .accesskit_node()
            .is_disabled(),
        "Load State should be enabled with no ROM loaded (asserted, never clicked)"
    );
    assert!(
        !h.get_by_label_contains("Exit")
            .accesskit_node()
            .is_disabled(),
        "Exit should be present and enabled (asserted, never clicked)"
    );
    assert!(
        h.query_by_label_contains("Recent ROMs").is_none(),
        "no Recent ROMs entry should render while the recent list is empty"
    );
}

#[test]
fn control_menu_is_gated_without_a_rom_and_mute_toggles() {
    // Reopening Control while muted renders the checkmark glyph, so
    // this test uses the glyph-tolerant harness (see module doc).
    let mut h = harness_allowing_missing_glyphs();
    h.run();
    assert!(!h.state().audio.is_muted(), "audio starts unmuted");

    open_menu(&mut h, "Control");
    for label in ["Pause", "Hard Reset", "Soft Reset"] {
        assert!(
            h.get_by_label_contains(label)
                .accesskit_node()
                .is_disabled(),
            "{label} must stay disabled with no ROM loaded"
        );
    }
    assert!(
        !h.get_by_label_contains("Mute")
            .accesskit_node()
            .is_disabled(),
        "Mute should be enabled with no ROM loaded"
    );

    click_by_label_contains(&h, "Mute");
    h.run();
    assert!(h.state().audio.is_muted(), "clicking Mute should mute");

    // The muted menu reflects the state in the item's label.
    open_menu(&mut h, "Control");
    assert!(
        h.query_by_label_contains("\u{2714} Mute").is_some(),
        "the muted Mute item should carry the checkmark"
    );
    click_by_label_contains(&h, "Mute");
    h.run();
    assert!(!h.state().audio.is_muted(), "clicking Mute again unmutes");
}

#[test]
fn config_menu_lists_every_item() {
    let mut h = harness();
    h.run();

    open_menu(&mut h, "Config");
    // Window-opening items are only asserted present here; driving
    // each window open/closed belongs to the config-window coverage.
    for label in [
        "Input...",
        "Hotkeys...",
        "Rewind...",
        "Font...",
        "Language",
        "Theme",
        "Palette",
        "Zoom",
        "Video Filter",
        "Audio...",
        "GPU...",
        "APU Monitor...",
        "Fullscreen",
    ] {
        assert!(
            h.query_by_label_contains(label).is_some(),
            "the Config menu should show {label}"
        );
    }
}

#[test]
fn palette_submenu_builtin_choices_change_the_active_palette() {
    let mut h = harness();
    h.run();
    assert_eq!(
        h.state().palette.active(),
        PaletteSelection::Builtin(BuiltinPalette::Default),
        "the fixture starts on the default builtin palette"
    );

    // Every builtin choice, in menu order: clicking each label must
    // select exactly that palette, so a mis-wired radio fails here.
    for (label, builtin) in [
        ("NES Default", BuiltinPalette::Default),
        ("Digital Prime (FBX)", BuiltinPalette::DigitalPrime),
        ("Magnum (FBX)", BuiltinPalette::Magnum),
        ("Smooth V2 (FBX)", BuiltinPalette::SmoothV2),
        ("NES Classic (FBX)", BuiltinPalette::NesClassic),
    ] {
        open_config_submenu(&mut h, "Palette");
        assert!(
            h.query_by_label_contains("Load Palette File...").is_some(),
            "the Palette submenu should offer loading a palette file (asserted, never clicked)"
        );
        assert!(
            h.query_by_label_contains("About Builtin Palettes...")
                .is_some(),
            "the Palette submenu should offer the builtin attribution"
        );
        click_by_label_contains(&h, label);
        h.run_steps(3);
        assert_eq!(
            h.state().palette.active(),
            PaletteSelection::Builtin(builtin),
            "clicking {label} should select that builtin palette"
        );
        assert!(
            h.query_by_label_contains(label).is_none(),
            "selecting {label} should close the Palette submenu"
        );
    }
}

#[test]
fn zoom_submenu_choices_change_the_zoom() {
    let mut h = harness();
    h.run();
    assert_eq!(h.state().zoom.zoom(), Zoom::Fit, "the fixture starts Fit");

    open_config_submenu(&mut h, "Zoom");
    for label in [
        "Fit to window",
        "1\u{d7}",
        "2\u{d7}",
        "3\u{d7}",
        "4\u{d7}",
        "5\u{d7}",
        "6\u{d7}",
        "7\u{d7}",
        "8\u{d7}",
        "9\u{d7}",
    ] {
        assert!(
            h.query_all_by_label_contains(label).count() >= 1,
            "the Zoom submenu should offer {label}"
        );
    }
    click_by_label_contains(&h, "3\u{d7}");
    h.run_steps(3);
    assert_eq!(
        h.state().zoom.zoom(),
        Zoom::Fixed(3),
        "clicking 3x should select the fixed 3x zoom"
    );
    assert!(
        h.query_by_label_contains("3\u{d7}").is_none(),
        "selecting a zoom should close the Zoom submenu"
    );

    open_config_submenu(&mut h, "Zoom");
    click_by_label_contains(&h, "Fit to window");
    h.run_steps(3);
    assert_eq!(
        h.state().zoom.zoom(),
        Zoom::Fit,
        "clicking Fit to window should return to Fit"
    );
}

#[test]
fn video_filter_submenu_choices_change_the_filter() {
    let mut h = harness();
    h.run();
    assert_eq!(
        h.state().video_filter.filter(),
        VideoFilter::Off,
        "the fixture starts with no video filter"
    );

    // Every filter, in menu order (see `VideoFilter::ALL`): each
    // label must select exactly its filter.
    for (label, filter) in [
        ("Off", VideoFilter::Off),
        ("Scanlines", VideoFilter::Scanlines),
        ("CRT-lite", VideoFilter::CrtLite),
        ("CRT-arcade", VideoFilter::CrtArcade),
        ("LCD grid", VideoFilter::LcdGrid),
        ("Scale2x", VideoFilter::Scale2x),
        ("Scale3x", VideoFilter::Scale3x),
        ("Scale4x", VideoFilter::Scale4x),
        ("ScaleFX", VideoFilter::ScaleFx),
        ("HQ2x", VideoFilter::Hq2x),
        ("HQ3x", VideoFilter::Hq3x),
        ("HQ4x", VideoFilter::Hq4x),
        ("xBR-lv3", VideoFilter::Xbr),
        ("Super xBR", VideoFilter::SuperXbr),
        ("xBR-Hybrid", VideoFilter::XbrHybrid),
        ("2xSaI", VideoFilter::TwoXSai),
        ("Super 2xSaI", VideoFilter::SuperTwoXSai),
        ("Super Eagle", VideoFilter::SuperEagle),
    ] {
        open_config_submenu(&mut h, "Video Filter");
        // "2xSaI" is a substring of "Super 2xSaI" and every xBR label
        // shares the "xBR" substring; click those exactly.
        if label == "2xSaI" || label.contains("xBR") {
            click_by_label(&h, label);
        } else {
            click_by_label_contains(&h, label);
        }
        h.run_steps(3);
        assert_eq!(
            h.state().video_filter.filter(),
            filter,
            "clicking {label} should select that video filter"
        );
        assert!(
            h.query_by_label_contains(label).is_none(),
            "selecting {label} should close the Video Filter submenu"
        );
    }
}

#[test]
fn language_submenu_presents_choices_without_switching_locale() {
    // The Chinese native label wants the glyph-tolerant harness.
    // Simplified Chinese is deliberately never clicked: it moves
    // the process-global locale, which would rename labels under
    // parallel tests (see the module doc). Clicking the
    // already-selected English still proves the radio is wired to
    // this app's language without moving the global.
    let mut h = harness_allowing_missing_glyphs();
    h.run();

    open_config_submenu(&mut h, "Language");
    assert!(
        h.query_by_label_contains("English").is_some(),
        "the Language submenu should offer English"
    );
    assert!(
        h.query_all_by_label_contains("\u{7b80}\u{4f53}\u{4e2d}\u{6587}")
            .count()
            >= 1,
        "the Language submenu should offer Simplified Chinese by its native label"
    );
    let english = h.get_by_label_contains("English");
    assert_eq!(
        english.accesskit_node().toggled(),
        Some(egui::accesskit::Toggled::True),
        "English should render as the selected language choice"
    );

    click_by_label_contains(&h, "English");
    h.run_steps(3);
    assert_eq!(
        h.state().language,
        Language::English,
        "clicking the selected English should leave the language English"
    );
    assert_eq!(
        &*rust_i18n::locale(),
        "en",
        "the global locale must stay English for the parallel suite"
    );
    assert!(
        h.query_by_label_contains("English").is_none(),
        "clicking a language should close the Language submenu"
    );
}

#[test]
fn interface_theme_submenu_choices_apply_and_persist() {
    use egui::ThemePreference;

    // Seed an explicit Light choice in a real settings store, so
    // persistence to the file is observable after a click (the
    // default in-memory fixture config saves nowhere).
    let dir = std::env::temp_dir().join(format!(
        "nes_gui_interface_theme_e2e_{}",
        std::process::id()
    ));
    let store = dir.join("settings.toml");
    std::fs::create_dir_all(&dir).unwrap();
    std::fs::write(&store, "[theme]\npreference = \"light\"\n").unwrap();
    let interface_theme_config =
        crate::interface_theme::InterfaceThemeConfig::load_from(Some(store.clone()));
    assert_eq!(
        interface_theme_config.saved_choice(),
        Some(ThemePreference::Light)
    );

    let mut h = harness_with_interface_theme_config(interface_theme_config);
    h.run();
    // The seeded Light overrides the harness-pinned Dark theme.
    assert_eq!(
        h.ctx.options(|o| o.theme_preference),
        ThemePreference::Light,
        "the seeded preference should be applied to the context"
    );
    assert_eq!(
        h.state().interface_theme_config.choice(),
        ThemePreference::Light,
        "the app should carry the seeded preference"
    );

    // The Theme submenu sits directly after Language in the Config
    // menu (above Palette): assert the vertical order.
    open_menu(&mut h, "Config");
    let language_y = h.get_by_label_contains("Language").rect().min.y;
    let theme_y = h.get_by_label_contains("Theme").rect().min.y;
    let palette_y = h.get_by_label_contains("Palette").rect().min.y;
    assert!(
        language_y < theme_y && theme_y < palette_y,
        "Theme should sit directly after Language and before Palette \
         (language y={language_y}, theme y={theme_y}, palette y={palette_y})"
    );

    // Every choice, in menu order, with the seeded choice marked.
    open_config_submenu(&mut h, "Theme");
    for label in ["System", "Dark", "Light"] {
        assert!(
            h.query_by_label(label).is_some(),
            "the Theme submenu should offer {label}"
        );
    }
    assert_eq!(
        h.get_by_label("Light").accesskit_node().toggled(),
        Some(egui::accesskit::Toggled::True),
        "the seeded Light choice should render as selected"
    );
    assert_eq!(
        h.get_by_label("Dark").accesskit_node().toggled(),
        Some(egui::accesskit::Toggled::False),
        "Dark should start unselected"
    );

    // Clicking Dark applies it to the running app, persists it, and
    // closes the menu.
    click_by_label(&h, "Dark");
    h.run_steps(3);
    assert_eq!(
        h.ctx.options(|o| o.theme_preference),
        ThemePreference::Dark,
        "clicking Dark should apply it to the context immediately"
    );
    assert_eq!(
        h.state().interface_theme_config.saved_choice(),
        Some(ThemePreference::Dark),
        "clicking Dark should record the choice"
    );
    assert!(
        std::fs::read_to_string(&store)
            .unwrap()
            .contains("preference = \"dark\""),
        "clicking Dark should persist dark to the settings store"
    );
    assert!(
        h.query_by_label("Dark").is_none(),
        "clicking a theme row should close the Theme submenu"
    );

    // Clicking System likewise applies and persists System.
    open_config_submenu(&mut h, "Theme");
    click_by_label(&h, "System");
    h.run_steps(3);
    assert_eq!(
        h.ctx.options(|o| o.theme_preference),
        ThemePreference::System,
        "clicking System should apply it to the context immediately"
    );
    assert_eq!(
        h.state().interface_theme_config.saved_choice(),
        Some(ThemePreference::System),
        "clicking System should record the choice"
    );
    assert!(
        std::fs::read_to_string(&store)
            .unwrap()
            .contains("preference = \"system\""),
        "clicking System should persist system to the settings store"
    );
    assert!(
        h.query_by_label("System").is_none(),
        "clicking System should close the Theme submenu"
    );

    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn interface_theme_submenu_explicit_system_pick_persists_when_nothing_was_saved() {
    use egui::ThemePreference;

    // Nothing saved: the store path does not exist yet, so the
    // launched preference is the System default and no file is
    // written at startup. Picking the already-selected System row
    // must still persist an explicit "system" value.
    let dir = std::env::temp_dir().join(format!(
        "nes_gui_interface_theme_system_e2e_{}",
        std::process::id()
    ));
    let store = dir.join("settings.toml");
    let interface_theme_config =
        crate::interface_theme::InterfaceThemeConfig::load_from(Some(store.clone()));
    assert_eq!(interface_theme_config.saved_choice(), None);
    assert!(!store.exists(), "startup must write nothing");

    let mut h = harness_with_interface_theme_config(interface_theme_config);
    h.run();
    assert_eq!(
        h.ctx.options(|o| o.theme_preference),
        ThemePreference::System
    );
    assert!(!store.exists(), "startup must write nothing");

    open_config_submenu(&mut h, "Theme");
    assert_eq!(
        h.get_by_label("System").accesskit_node().toggled(),
        Some(egui::accesskit::Toggled::True),
        "the default System choice should render as selected"
    );
    // Hovering the System row names the resolved OS appearance;
    // the harness context detects none, so it states unknown. The
    // row's own label stays the plain stable "System".
    let system_centre = h.get_by_label("System").rect().center();
    h.hover_at(system_centre);
    h.run_steps(30);
    assert!(
        h.query_by_label_contains("Follow the system theme preference.")
            .is_none(),
        "hovering System should not add a generic hover line"
    );
    assert!(
        h.query_by_label_contains("The system theme is unknown.")
            .is_some(),
        "hovering System should state that the OS appearance is unknown"
    );
    click_by_label(&h, "System");
    h.run_steps(3);
    assert_eq!(
        h.ctx.options(|o| o.theme_preference),
        ThemePreference::System
    );
    assert_eq!(
        h.state().interface_theme_config.saved_choice(),
        Some(ThemePreference::System),
        "the explicit System pick should be recorded even though it was already current"
    );
    assert!(
        std::fs::read_to_string(&store)
            .unwrap()
            .contains("preference = \"system\""),
        "the explicit System pick when nothing was saved persists an explicit system value"
    );
    assert!(
        h.query_by_label("System").is_none(),
        "clicking System should close the Theme submenu"
    );

    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn fullscreen_checkbox_issues_a_fullscreen_viewport_command() {
    let mut h = harness();
    h.run();

    open_menu(&mut h, "Config");
    let checkbox = h.get_by_label_contains("Fullscreen");
    assert_eq!(
        checkbox.accesskit_node().toggled(),
        Some(egui::accesskit::Toggled::False),
        "Fullscreen should start unchecked"
    );
    checkbox.click();
    // The harness drops the viewport command instead of applying
    // it, so the app still reads windowed; the command is only
    // visible in the issuing frame's output, collected per step
    // (see the module doc).
    let mut saw_fullscreen_command = false;
    for _ in 0..6 {
        h.step();
        saw_fullscreen_command |= h
            .output()
            .viewport_output
            .values()
            .flat_map(|vo| vo.commands.iter())
            .any(|c| matches!(c, egui::ViewportCommand::Fullscreen(true)));
    }
    assert!(
        saw_fullscreen_command,
        "clicking Fullscreen should issue Fullscreen(true) in an issuing frame"
    );
}

#[test]
fn apu_monitor_checkbox_toggles_the_monitor() {
    let mut h = harness();
    h.run();
    assert!(!h.state().monitor.is_open(), "the monitor starts closed");

    open_menu(&mut h, "Config");
    let checkbox = h.get_by_label_contains("APU Monitor...");
    assert_eq!(
        checkbox.accesskit_node().toggled(),
        Some(egui::accesskit::Toggled::False),
        "the APU Monitor checkbox should start unchecked"
    );
    checkbox.click();
    h.run_steps(4);
    assert!(
        h.state().monitor.is_open(),
        "checking APU Monitor should open the monitor"
    );

    // The monitor is not modal, so the menu bar stays reachable:
    // reopen Config and uncheck to close it again.
    click_by_label_contains(&h, "Config");
    h.run_steps(3);
    let checkbox = h.get_by_label_contains("APU Monitor...");
    assert_eq!(
        checkbox.accesskit_node().toggled(),
        Some(egui::accesskit::Toggled::True),
        "the APU Monitor checkbox should reflect the open monitor"
    );
    checkbox.click();
    h.run_steps(4);
    assert!(
        !h.state().monitor.is_open(),
        "unchecking APU Monitor should close the monitor"
    );
}

#[test]
fn input_window_opens_shows_bindings_and_closes_via_close_button() {
    let mut h = harness();
    h.run();

    open_menu(&mut h, "Config");
    click_by_label_contains(&h, "Input...");
    h.run_steps(4);
    assert!(
        h.state().config.is_showing(ConfigWindow::Input),
        "Input... should open the Input window"
    );
    assert!(
        h.query_by_label_contains("Controller 1").is_some(),
        "the Input window should show the first controller's bindings"
    );

    click_by_label(&h, "Close");
    h.run_steps(4);
    assert!(
        !h.state().config.is_open(),
        "the Input window's Close button should close it"
    );
}

#[test]
fn input_window_suppresses_hotkeys_until_it_closes() {
    let mut h = harness();
    h.run();
    assert!(!h.state().audio.is_muted(), "audio starts unmuted");

    open_menu(&mut h, "Config");
    click_by_label_contains(&h, "Input...");
    h.run_steps(4);
    assert!(
        h.state().config.is_showing(ConfigWindow::Input),
        "the Input window should be open before probing suppression"
    );

    // M is the default unmodified Mute hotkey and is not owned by a
    // controller binding. While the modal Input window is open,
    // hotkeys are suppressed, so it must not mute.
    h.key_press(egui::Key::M);
    h.run_steps(3);
    assert!(
        !h.state().audio.is_muted(),
        "the Mute hotkey must be suppressed while the Input window is open"
    );

    click_by_label(&h, "Close");
    h.run_steps(4);
    assert!(!h.state().config.is_open(), "the Input window should close");

    // Positive control: after closing, the same key press mutes.
    h.key_press(egui::Key::M);
    h.run_steps(3);
    assert!(
        h.state().audio.is_muted(),
        "the Mute hotkey should work again once the Input window closes"
    );
}

#[test]
fn hotkeys_window_opens_shows_commands_and_closes_via_close_button() {
    let mut h = harness();
    h.run();

    open_menu(&mut h, "Config");
    click_by_label_contains(&h, "Hotkeys...");
    h.run_steps(4);
    assert!(
        h.state().config.is_showing(ConfigWindow::Hotkeys),
        "Hotkeys... should open the Hotkeys window"
    );
    assert!(
        h.query_by_label_contains("Pause/Resume").is_some(),
        "the Hotkeys window should list its commands"
    );

    click_by_label(&h, "Close");
    h.run_steps(4);
    assert!(
        !h.state().config.is_open(),
        "the Hotkeys window's Close button should close it"
    );
}

#[test]
fn hotkeys_window_suppresses_hotkeys_until_it_closes() {
    let mut h = harness();
    h.run();
    assert!(!h.state().audio.is_muted(), "audio starts unmuted");

    open_menu(&mut h, "Config");
    click_by_label_contains(&h, "Hotkeys...");
    h.run_steps(4);
    assert!(
        h.state().config.is_showing(ConfigWindow::Hotkeys),
        "the Hotkeys window should be open before probing suppression"
    );

    // Same Mute probe as the Input window: suppressed while the
    // modal Hotkeys window is open, live again after it closes.
    h.key_press(egui::Key::M);
    h.run_steps(3);
    assert!(
        !h.state().audio.is_muted(),
        "the Mute hotkey must be suppressed while the Hotkeys window is open"
    );

    click_by_label(&h, "Close");
    h.run_steps(4);
    assert!(
        !h.state().config.is_open(),
        "the Hotkeys window should close"
    );

    h.key_press(egui::Key::M);
    h.run_steps(3);
    assert!(
        h.state().audio.is_muted(),
        "the Mute hotkey should work again once the Hotkeys window closes"
    );
}

#[test]
fn rewind_window_opens_and_closes_via_close_button() {
    let mut h = harness();
    h.run();

    open_menu(&mut h, "Config");
    click_by_label_contains(&h, "Rewind...");
    h.run_steps(4);
    assert!(
        h.state().config.is_showing(ConfigWindow::Rewind),
        "Rewind... should open the Rewind window"
    );
    assert!(
        h.query_by_label_contains("Enable Rewind").is_some(),
        "the Rewind window should show its enable control"
    );

    click_by_label(&h, "Close");
    h.run_steps(4);
    assert!(
        !h.state().config.is_open(),
        "the Rewind window's Close button should close it"
    );
}

#[test]
fn font_window_accept_closes_it() {
    // The Cancel path is covered by
    // `typing_into_a_text_input_reaches_the_app`; this covers the
    // other close control. Only open state is asserted, never the
    // scanned family list (see the module doc).
    let mut h = harness();
    h.run();

    open_menu(&mut h, "Config");
    click_by_label_contains(&h, "Font...");
    h.run_steps(4);
    assert!(
        h.state().font_window.is_open(),
        "Font... should open the Font window"
    );
    assert!(
        h.query_by_label_contains("Family").is_some(),
        "the Font window should show its family filter"
    );

    click_by_label(&h, "Accept");
    h.run_steps(4);
    assert!(
        !h.state().font_window.is_open(),
        "the Font window's Accept button should close it"
    );
}

#[test]
fn audio_window_opens_and_closes_via_title_bar_close() {
    // Presence only here; the stereo-toggle and sample-rate
    // interactions are covered by the Audio tests at the end of
    // this module. `run_steps` throughout — a settling `run()`
    // panics on the unnamed sample-rate ComboBox while open (see
    // the module doc).
    let mut h = harness();
    h.run();
    assert!(
        !h.state().audio_window_open,
        "the Audio window starts closed"
    );

    open_menu(&mut h, "Config");
    click_by_label_contains(&h, "Audio...");
    h.run_steps(5);
    assert!(
        h.state().audio_window_open,
        "Audio... should open the Audio window"
    );
    assert!(
        h.query_by_label_contains("Sample Rate").is_some(),
        "the Audio window should show its sample-rate control"
    );
    assert!(
        h.query_by_label_contains("Stereo APU Mix").is_some(),
        "the Audio window should show its stereo controls"
    );

    // The Audio window has no Close button in its body; egui's
    // title-bar close button is labelled `Close window`.
    click_by_label(&h, "Close window");
    h.run_steps(4);
    assert!(
        !h.state().audio_window_open,
        "the Audio window's title-bar close button should close it"
    );
}

#[test]
fn apu_monitor_window_opens_and_closes_via_title_bar_close() {
    // Presence only here: the Freeze interaction is covered by the
    // APU Monitor test at the end of this module, and open/close via
    // the menu checkbox is covered by
    // `apu_monitor_checkbox_toggles_the_monitor`; this covers the
    // window's own title-bar close control.
    let mut h = harness();
    h.run();
    assert!(!h.state().monitor.is_open(), "the monitor starts closed");

    open_menu(&mut h, "Config");
    click_by_label_contains(&h, "APU Monitor...");
    h.run_steps(5);
    assert!(
        h.state().monitor.is_open(),
        "checking APU Monitor should open the monitor window"
    );
    assert!(
        h.query_by_label_contains("Freeze").is_some(),
        "the APU Monitor window should show its Freeze control"
    );
    assert!(
        h.query_all_by_label_contains("No active APU trace").count() >= 1,
        "with no ROM loaded the monitor should show its empty state"
    );

    click_by_label(&h, "Close window");
    h.run_steps(4);
    assert!(
        !h.state().monitor.is_open(),
        "the APU Monitor window's title-bar close button should close it"
    );
}

#[test]
fn input_window_click_capture_rebinds_a_key_reset_restores_and_close_dismisses() {
    let mut h = harness();
    h.run();
    assert_eq!(
        h.state().input.keyboard_binding(PadPort::A, Button::A),
        Some(egui::Key::Z),
        "Controller 1 A starts on its default Z"
    );
    assert_eq!(
        h.state().input.keyboard_binding(PadPort::A, Button::B),
        Some(egui::Key::X),
        "Controller 1 B starts on its default X"
    );

    open_menu(&mut h, "Config");
    click_by_label_contains(&h, "Input...");
    h.run_steps(4);
    assert!(
        h.state().config.is_showing(ConfigWindow::Input),
        "the Input window should be open before arming a capture"
    );

    // Arm the Controller 1 A keyboard cell by clicking its current
    // binding: `Z` is the only cell with that exact label (the
    // gamepad cells show pad-button names, Controller 2 is unbound).
    click_by_label(&h, "Z");
    h.run_steps(3);
    assert_eq!(
        h.state().config.capture,
        Some(CaptureRequest::Input(Capture {
            target: BindingTarget::new(PadPort::A, Button::A),
            kind: BindingKind::Keyboard,
        })),
        "clicking the A keyboard cell should arm its capture"
    );
    assert!(
        h.query_by_label_contains("Press a key").is_some(),
        "the armed cell should prompt for a key"
    );

    // Refusal path: X is already Controller 1 B, so the capture is
    // refused with a notice, the binding is unchanged, and the
    // capture stays armed for another key.
    h.key_press(egui::Key::X);
    h.run_steps(3);
    assert_eq!(
        h.state().input.keyboard_binding(PadPort::A, Button::A),
        Some(egui::Key::Z),
        "a refused key must not rebind Controller 1 A"
    );
    assert!(
        h.query_by_label_contains("already bound to Controller 1 B")
            .is_some(),
        "the refusal notice should name the owning Controller 1 B cell"
    );
    assert!(
        h.state().config.capture.is_some(),
        "a refused capture should stay armed"
    );

    // A free key completes the capture through the real keyboard path.
    h.key_press(egui::Key::P);
    h.run_steps(3);
    assert_eq!(
        h.state().input.keyboard_binding(PadPort::A, Button::A),
        Some(egui::Key::P),
        "pressing P should rebind Controller 1 A to P"
    );
    assert_eq!(
        h.state().config.capture,
        None,
        "a completed capture should disarm"
    );
    assert!(
        h.query_by_label("P").is_some(),
        "the rebound cell should show its new key"
    );

    click_by_label(&h, "Reset Defaults");
    h.run_steps(3);
    assert_eq!(
        h.state().input.keyboard_binding(PadPort::A, Button::A),
        Some(egui::Key::Z),
        "Reset Defaults should restore Controller 1 A to Z"
    );

    click_by_label(&h, "Close");
    h.run_steps(4);
    assert!(
        !h.state().config.is_open(),
        "the Input window's Close button should dismiss it after a rebind"
    );
}

#[test]
fn input_window_zapper_selection_suppresses_port2_and_switching_back_restores_it() {
    use crate::input::Port2Device;

    let mut h = loaded_machine_harness();
    // Port 2 A on Q and Port 2 Turbo B on W; both free in the fixture.
    h.state_mut()
        .input
        .set_keyboard(PadPort::B, Button::A, Some(egui::Key::Q));
    h.state_mut()
        .input
        .set_turbo_keyboard(PadPort::B, Button::B, Some(egui::Key::W));
    assert_eq!(
        h.state().input.port2_device(),
        Port2Device::Gamepad,
        "Port 2 starts as a Gamepad"
    );

    // Positive control: Q reaches Pad Port B's A button ($4017 bit 0)
    // before the Zapper is selected, and no Zapper bits are present.
    h.event(key_event(egui::Key::Q, true));
    step_one_frame_through_app(&mut h);
    let bits = port2_bits(h.state_mut());
    assert_eq!(bits & 0x01, 0x01, "Q should press Port 2 A as a Gamepad");
    assert_eq!(bits & 0x18, 0x00, "no Zapper bits while disconnected");
    h.event(key_event(egui::Key::Q, false));
    step_one_frame_through_app(&mut h);
    assert_eq!(
        port2_bits(h.state_mut()) & 0x01,
        0x00,
        "releasing Q should release Port 2 A"
    );

    open_menu(&mut h, "Config");
    click_by_label_contains(&h, "Input...");
    h.run_steps(4);
    assert!(
        h.state().config.is_showing(ConfigWindow::Input),
        "the Input window should be open"
    );
    assert!(
        h.query_by_label("Gamepad").is_some(),
        "the Port 2 device selector should offer Gamepad"
    );
    assert!(
        !h.get_by_label("Q").accesskit_node().is_disabled(),
        "the Port 2 A keyboard cell starts enabled"
    );

    click_by_label(&h, "Zapper");
    h.run_steps(3);
    assert_eq!(
        h.state().input.port2_device(),
        Port2Device::Zapper,
        "selecting Zapper should change the Port 2 device"
    );
    assert!(
        h.query_by_label_contains("Mouse aim replaces this controller")
            .is_some(),
        "the Zapper hint should show while Port 2 is a Zapper"
    );
    assert!(
        h.get_by_label("Q").accesskit_node().is_disabled(),
        "the Port 2 A keyboard cell should be disabled for the Zapper"
    );
    assert!(
        h.get_by_label("W").accesskit_node().is_disabled(),
        "the Port 2 Turbo cell should be disabled for the Zapper"
    );
    assert_eq!(
        h.state().input.keyboard_binding(PadPort::B, Button::A),
        Some(egui::Key::Q),
        "the stored Port 2 binding is preserved, not erased"
    );

    click_by_label(&h, "Close");
    h.run_steps(4);
    assert!(!h.state().config.is_open(), "the Input window should close");

    // The Zapper is connected with no trigger and an off-screen aim:
    // $4017 bit 3 (no light) reads set and bit 4 (trigger) clear.
    let bits = port2_bits(h.state_mut());
    assert_eq!(bits & 0x08, 0x08, "connected Zapper should read no-light");
    assert_eq!(bits & 0x10, 0x00, "the Zapper must not read a trigger");

    // Port 2 keyboard input is suppressed while the Zapper is selected.
    h.event(key_event(egui::Key::Q, true));
    step_one_frame_through_app(&mut h);
    assert_eq!(
        port2_bits(h.state_mut()) & 0x01,
        0x00,
        "Q must not press Port 2 A while the Zapper is selected"
    );
    h.event(key_event(egui::Key::Q, false));
    step_one_frame_through_app(&mut h);

    // Port 2 Turbo is suppressed too: a full six-frame phase must
    // never raise Pad Port B's B button ($4017 bit 1).
    h.event(key_event(egui::Key::W, true));
    for _ in 0..6 {
        step_one_frame_through_app(&mut h);
        assert_eq!(
            port2_bits(h.state_mut()) & 0x02,
            0x00,
            "Port 2 Turbo must not fire while the Zapper is selected"
        );
    }
    h.event(key_event(egui::Key::W, false));
    step_one_frame_through_app(&mut h);

    // Port 1 is untouched: Z still presses Pad Port A's A button.
    h.event(key_event(egui::Key::Z, true));
    step_one_frame_through_app(&mut h);
    assert!(
        port_a_held(h.state_mut()),
        "Port 1 A should still work while the Zapper is selected"
    );
    h.event(key_event(egui::Key::Z, false));
    step_one_frame_through_app(&mut h);

    // Switching back to Gamepad disconnects the Zapper and restores
    // the preserved Port 2 bindings.
    open_menu(&mut h, "Config");
    click_by_label_contains(&h, "Input...");
    h.run_steps(4);
    click_by_label(&h, "Gamepad");
    h.run_steps(3);
    assert_eq!(
        h.state().input.port2_device(),
        Port2Device::Gamepad,
        "selecting Gamepad should restore the Port 2 device"
    );
    assert!(
        !h.get_by_label("Q").accesskit_node().is_disabled(),
        "the Port 2 keyboard cell should re-enable for the Gamepad"
    );
    click_by_label(&h, "Close");
    h.run_steps(4);

    h.event(key_event(egui::Key::Q, true));
    step_one_frame_through_app(&mut h);
    let bits = port2_bits(h.state_mut());
    assert_eq!(bits & 0x01, 0x01, "Q should press Port 2 A again");
    assert_eq!(bits & 0x18, 0x00, "the Zapper should be disconnected");
    h.event(key_event(egui::Key::Q, false));
    step_one_frame_through_app(&mut h);
}

#[test]
fn zapper_mouse_aim_lights_over_the_picture_and_not_outside_it() {
    use crate::input::Port2Device;

    let mut h = loaded_machine_harness();
    freeze_pacer(&mut h);
    brighten_backdrop(h.state_mut());
    h.state_mut().set_port2_device(Port2Device::Zapper);
    h.run_steps(2);
    let rect = h
        .state()
        .displayed_frame_rect
        .expect("the presented frame rect is cached");
    // No pointer yet: off-screen aim, crosshair-free, no light.
    assert!(!zapper_senses_light(h.state_mut()), "no pointer, no light");
    assert_no_zapper_cursor(&h);

    let center = rect.center();
    h.hover_at(center);
    h.run_steps(2);
    assert_zapper_cursor_shown(&h);
    assert_eq!(
        harness_cursor_icon(&h),
        egui::CursorIcon::Crosshair,
        "the stock crosshair stays requested as the fallback"
    );
    assert_eq!(
        h.ctx.pointer_hover_pos(),
        Some(center),
        "the pointer stays where it was put (unlocked)"
    );
    assert!(
        zapper_senses_light(h.state_mut()),
        "aim over the bright picture should sense light"
    );
    assert_eq!(
        port2_bits(h.state_mut()) & 0x10,
        0,
        "no trigger without a click (#428)"
    );

    // Letterbox / just outside the picture: normal cursor, no light.
    let outside = egui::pos2(rect.min.x - 2.0, center.y);
    h.hover_at(outside);
    h.run_steps(2);
    assert_eq!(
        harness_cursor_icon(&h),
        egui::CursorIcon::Default,
        "outside the picture the cursor is normal"
    );
    assert_no_zapper_cursor(&h);
    assert!(
        !zapper_senses_light(h.state_mut()),
        "outside aim must not sense light"
    );

    // Back inside re-aims live.
    h.hover_at(center);
    h.run_steps(2);
    assert_zapper_cursor_shown(&h);
    assert!(
        zapper_senses_light(h.state_mut()),
        "returning inside re-aims live"
    );
}

#[test]
fn zapper_cursor_is_cleared_on_the_empty_view_with_no_rom_loaded() {
    use crate::input::Port2Device;

    // The ROM-less harness: `with_loaded` starts on the Empty load
    // with Home View open, and there is no Back button to leave it
    // with nothing loaded (see `leave_home_view`).
    let mut h = harness();
    h.state_mut().set_port2_device(Port2Device::Zapper);
    assert!(
        matches!(h.state().load, LoadState::Empty { .. }),
        "no ROM is loaded"
    );
    // Home View at rest: no Zapper cursor bitmap, normal OS cursor.
    h.hover_at(egui::pos2(600.0, 450.0));
    h.run_steps(2);
    assert!(h.state().home.is_some(), "Home View is open at rest");
    assert_no_zapper_cursor(&h);
    assert_eq!(
        harness_cursor_icon(&h),
        egui::CursorIcon::Default,
        "Home View keeps the normal OS cursor even with Zapper selected"
    );

    // The Empty view (Home left, still no ROM loaded): the Zapper
    // cursor stays cleared and the normal OS cursor is used.
    leave_home_view(&mut h);
    assert!(h.state().home.is_none(), "Home View left");
    assert!(
        matches!(h.state().load, LoadState::Empty { .. }),
        "still no ROM loaded on the Empty view"
    );
    h.hover_at(egui::pos2(600.0, 450.0));
    h.run_steps(2);
    assert_no_zapper_cursor(&h);
    assert_eq!(
        harness_cursor_icon(&h),
        egui::CursorIcon::Default,
        "the Empty view keeps the normal OS cursor even with Zapper selected"
    );
}

#[test]
fn zapper_aim_is_offscreen_in_pause_config_home_rewind_and_halted_states() {
    use crate::input::Port2Device;

    let mut h = loaded_machine_harness();
    freeze_pacer(&mut h);
    brighten_backdrop(h.state_mut());
    h.state_mut().set_port2_device(Port2Device::Zapper);
    h.run_steps(2);
    let rect = h.state().displayed_frame_rect.expect("cached rect");
    h.hover_at(rect.center());
    h.run_steps(2);
    assert!(
        zapper_senses_light(h.state_mut()),
        "live baseline senses light"
    );

    // Pause: aim off-screen, but the crosshair stays over the picture.
    assert!(h.state_mut().toggle_pause(), "pause engages");
    h.run_steps(2);
    assert!(
        !zapper_senses_light(h.state_mut()),
        "paused aim is off-screen"
    );
    assert_eq!(
        harness_cursor_icon(&h),
        egui::CursorIcon::Crosshair,
        "paused picture keeps the crosshair"
    );
    assert_zapper_cursor_shown(&h);
    assert!(h.state_mut().toggle_pause(), "pause resumes");
    h.run_steps(2);
    assert!(zapper_senses_light(h.state_mut()), "resuming re-aims live");

    // Config window (modal): aim off-screen.
    open_menu(&mut h, "Config");
    click_by_label_contains(&h, "Input...");
    h.run_steps(3);
    assert!(h.state().config.is_open(), "config window open");
    h.run_steps(2);
    assert!(
        !zapper_senses_light(h.state_mut()),
        "config-window aim is off-screen"
    );
    // The crosshair is about where the pointer is, not the modal
    // state: over an uncovered part of the picture it stays while
    // the config window is open (aim still off-screen), and over
    // the config window surface itself the cursor is normal.
    // Bottom-left inset: clear of the menu-bar/status panel areas
    // and of the centered config window.
    let uncovered = egui::pos2(rect.min.x + 6.0, rect.max.y - 6.0);
    h.hover_at(uncovered);
    h.run_steps(2);
    assert_eq!(
        harness_cursor_icon(&h),
        egui::CursorIcon::Crosshair,
        "config-open keeps the crosshair over uncovered picture"
    );
    assert_zapper_cursor_shown(&h);
    assert!(
        !zapper_senses_light(h.state_mut()),
        "config-open aim stays off-screen even under the crosshair"
    );
    let close_rect = h.get_by_label("Close").rect();
    h.hover_at(close_rect.center());
    h.run_steps(2);
    assert_ne!(
        harness_cursor_icon(&h),
        egui::CursorIcon::Crosshair,
        "over the config window the cursor is normal"
    );
    assert_no_zapper_cursor(&h);
    h.hover_at(rect.center());
    click_by_label(&h, "Close");
    h.run_steps(3);
    assert!(!h.state().config.is_open(), "config window closed");
    h.run_steps(1);
    assert!(
        zapper_senses_light(h.state_mut()),
        "closing config re-aims live"
    );

    // Home View: aim off-screen.
    h.state_mut().open_home();
    h.run_steps(2);
    assert!(h.state().home.is_some(), "Home View open");
    assert!(
        !zapper_senses_light(h.state_mut()),
        "Home aim is off-screen"
    );
    assert_no_zapper_cursor(&h);
    h.state_mut().close_home(true);
    h.run_steps(2);
    assert_zapper_cursor_shown(&h);
    assert!(
        zapper_senses_light(h.state_mut()),
        "leaving Home re-aims live"
    );

    // Rewind Mode: aim off-screen.
    advance_loaded_machine(&mut h, 30);
    assert!(h.state_mut().load.enter_rewind(), "rewind enters");
    h.state_mut().begin_rewind();
    h.run_steps(2);
    assert!(
        !zapper_senses_light(h.state_mut()),
        "rewind aim is off-screen"
    );
    assert_zapper_cursor_shown(&h);
    assert!(h.state_mut().load.cancel_rewind(), "rewind cancels");
    h.state_mut().finish_rewind();
    h.run_steps(2);
    assert!(
        zapper_senses_light(h.state_mut()),
        "leaving rewind re-aims live"
    );

    // Halted: aim off-screen.
    {
        let app = h.state_mut();
        let LoadState::Running { halt, .. } = &mut app.load else {
            panic!("expected a running machine");
        };
        *halt = Some(crate::session::Halt::InvalidInstruction);
    }
    h.run_steps(2);
    assert!(
        !zapper_senses_light(h.state_mut()),
        "halted aim is off-screen"
    );
    assert_zapper_cursor_shown(&h);
}

#[test]
fn zapper_aim_is_offscreen_over_a_gui_menu_overlaying_the_picture() {
    use crate::input::Port2Device;

    let mut h = loaded_machine_harness();
    freeze_pacer(&mut h);
    brighten_backdrop(h.state_mut());
    h.state_mut().set_port2_device(Port2Device::Zapper);
    h.run_steps(2);
    let rect = h.state().displayed_frame_rect.expect("cached rect");
    h.hover_at(rect.center());
    h.run_steps(2);
    assert!(
        zapper_senses_light(h.state_mut()),
        "live baseline over the bright picture"
    );

    // A menu popup over the picture is a GUI surface: the pointer
    // geometrically inside the picture but over the popup senses no
    // light behind the GUI, and the cursor is normal there.
    open_menu(&mut h, "Control");
    let mute_rect = h.get_by_label_contains("Mute").rect();
    let over_menu = egui::pos2(rect.min.x + 4.0, mute_rect.center().y);
    assert!(
        rect.contains(over_menu) && mute_rect.contains(over_menu),
        "the point {over_menu:?} should be over both the menu {mute_rect:?} and the picture {rect:?}"
    );
    h.hover_at(over_menu);
    h.run_steps(2);
    assert!(
        !zapper_senses_light(h.state_mut()),
        "aim over a GUI menu overlaying the picture is off-screen"
    );
    assert_ne!(
        harness_cursor_icon(&h),
        egui::CursorIcon::Crosshair,
        "over a GUI menu the cursor is normal"
    );
    assert_no_zapper_cursor(&h);

    // Closing the popup and returning to uncovered picture re-aims.
    h.key_press(egui::Key::Escape);
    h.run_steps(2);
    h.hover_at(rect.center());
    h.run_steps(2);
    assert_zapper_cursor_shown(&h);
    assert!(
        zapper_senses_light(h.state_mut()),
        "uncovered picture re-aims live after the menu closes"
    );
}

#[test]
fn zapper_switch_preserves_a_latched_port2_turbo_and_restores_it() {
    use crate::input::{Port2Device, TurboMode};

    let mut h = loaded_machine_harness();
    // F8: unbound by default (W is Port 2's normal Right binding,
    // which would route as a plain hold instead of a Turbo toggle).
    h.state_mut()
        .input
        .set_turbo_keyboard(PadPort::B, Button::B, Some(egui::Key::F8));
    assert_eq!(h.state().input.turbo_mode(PadPort::B), TurboMode::Latch);

    // Latch Port 2 Turbo B on and watch it autofire ($4017 bit 1).
    h.event(key_event(egui::Key::F8, true));
    step_one_frame_through_app(&mut h);
    h.event(key_event(egui::Key::F8, false));
    let mut saw_on = false;
    for _ in 0..6 {
        step_one_frame_through_app(&mut h);
        saw_on |= port2_button_b_held(h.state_mut());
    }
    assert!(saw_on, "the latched Turbo should autofire as a Gamepad");

    // Selecting the Zapper suppresses the output but must not destroy
    // the latch, its bindings, or its mode.
    h.state_mut().set_port2_device(Port2Device::Zapper);
    for _ in 0..6 {
        step_one_frame_through_app(&mut h);
        assert!(
            !port2_button_b_held(h.state_mut()),
            "Port 2 Turbo is suppressed while the Zapper is selected"
        );
    }
    assert_eq!(
        h.state()
            .input
            .turbo_keyboard_binding(PadPort::B, Button::B),
        Some(egui::Key::F8),
        "the Turbo binding survives the device switch"
    );
    assert_eq!(
        h.state().input.turbo_mode(PadPort::B),
        TurboMode::Latch,
        "the Turbo mode survives the device switch"
    );

    // Switching back resumes the preserved latch with no new toggle.
    h.state_mut().set_port2_device(Port2Device::Gamepad);
    let mut saw_on = false;
    for _ in 0..6 {
        step_one_frame_through_app(&mut h);
        saw_on |= port2_button_b_held(h.state_mut());
    }
    assert!(
        saw_on,
        "the preserved latch resumes autofiring on the Gamepad"
    );
}

#[test]
fn zapper_switch_preserves_a_held_port2_turbo_across_the_switch() {
    use crate::input::{Port2Device, TurboMode};

    let mut h = loaded_machine_harness();
    h.state_mut()
        .input
        .set_turbo_mode(PadPort::B, TurboMode::Hold);
    h.state_mut()
        .input
        .set_turbo_keyboard(PadPort::B, Button::B, Some(egui::Key::F8));

    // Engage Hold Turbo B and keep the key down across the switch.
    h.event(key_event(egui::Key::F8, true));
    let mut saw_on = false;
    for _ in 0..6 {
        step_one_frame_through_app(&mut h);
        saw_on |= port2_button_b_held(h.state_mut());
    }
    assert!(saw_on, "held Hold Turbo autofires as a Gamepad");

    h.state_mut().set_port2_device(Port2Device::Zapper);
    for _ in 0..6 {
        step_one_frame_through_app(&mut h);
        assert!(
            !port2_button_b_held(h.state_mut()),
            "held Hold Turbo is suppressed while the Zapper is selected"
        );
    }

    // Back to the Gamepad with W never released: the preserved
    // engagement resumes without a fresh press.
    h.state_mut().set_port2_device(Port2Device::Gamepad);
    let mut saw_on = false;
    for _ in 0..6 {
        step_one_frame_through_app(&mut h);
        saw_on |= port2_button_b_held(h.state_mut());
    }
    assert!(
        saw_on,
        "the still-held Hold engagement resumes on the Gamepad"
    );

    // Releasing the key then stops it for good.
    h.event(key_event(egui::Key::F8, false));
    for _ in 0..6 {
        step_one_frame_through_app(&mut h);
    }
    assert!(
        !port2_button_b_held(h.state_mut()),
        "releasing the held Turbo key stops the autofire"
    );
}

fn primary_button_event(pos: egui::Pos2, pressed: bool) -> egui::Event {
    egui::Event::PointerButton {
        pos,
        button: egui::PointerButton::Primary,
        pressed,
        modifiers: egui::Modifiers::default(),
    }
}

/// A real primary press at `pos`, stepped so the pass that carries
/// it runs (the zapper trigger decision happens in that pass).
fn press_primary_at(h: &mut Harness, pos: egui::Pos2) {
    h.event(primary_button_event(pos, true));
    h.run_steps(1);
}

/// A real primary release at `pos`, stepped so the pass lands it.
fn release_primary_at(h: &mut Harness, pos: egui::Pos2) {
    h.event(primary_button_event(pos, false));
    h.run_steps(1);
}

/// The `$4017` trigger bit (0x10) as a game would read it.
fn zapper_trigger_bit(h: &mut Harness) -> u8 {
    port2_bits(h.state_mut()) & 0x10
}

/// Step past the core trigger hold (~100 ms, about six frames) by
/// direct machine ticks, then assert the trigger bit has expired.
/// The pacer stays frozen, so only these direct steps move time.
fn expire_zapper_trigger(h: &mut Harness) {
    advance_loaded_machine(h, 8);
    assert_eq!(
        zapper_trigger_bit(h),
        0,
        "the trigger hold expires after about six frames"
    );
}

/// A loaded machine with Port 2 = Zapper and the presented picture
/// rect, pacer frozen so passes cannot step between the press and
/// the `$4017` read.
fn zapper_trigger_harness() -> (Harness, egui::Rect) {
    use crate::input::Port2Device;

    let mut h = loaded_machine_harness();
    freeze_pacer(&mut h);
    h.state_mut().set_port2_device(Port2Device::Zapper);
    h.run_steps(2);
    let rect = h
        .state()
        .displayed_frame_rect
        .expect("the presented frame rect is cached");
    assert_eq!(zapper_trigger_bit(&mut h), 0, "no trigger before any press");
    (h, rect)
}

#[test]
fn zapper_fresh_press_inside_fires_once_and_a_hold_does_not_autofire() {
    let (mut h, rect) = zapper_trigger_harness();
    let center = rect.center();

    press_primary_at(&mut h, center);
    assert_ne!(
        zapper_trigger_bit(&mut h),
        0,
        "a fresh press inside the picture pulls the trigger"
    );

    // Keep holding while the trigger expires: no new press, so no
    // refire even though the core hold is long gone.
    expire_zapper_trigger(&mut h);
    h.run_steps(2);
    assert_eq!(
        zapper_trigger_bit(&mut h),
        0,
        "holding the button down must not autofire"
    );
    assert!(
        h.state().zapper_pointer_down,
        "the held button stays tracked as down"
    );

    // Release and freshly press inside: fires again.
    release_primary_at(&mut h, center);
    assert!(
        !h.state().zapper_pointer_down,
        "release clears the held state"
    );
    press_primary_at(&mut h, center);
    assert_ne!(
        zapper_trigger_bit(&mut h),
        0,
        "release and repress inside the picture fires again"
    );
    release_primary_at(&mut h, center);
    expire_zapper_trigger(&mut h);
}

#[test]
fn zapper_dragging_a_held_pointer_into_the_picture_does_not_fire() {
    let (mut h, rect) = zapper_trigger_harness();
    let center = rect.center();
    let outside = egui::pos2(rect.min.x - 2.0, center.y);

    press_primary_at(&mut h, outside);
    assert_eq!(
        zapper_trigger_bit(&mut h),
        0,
        "a press starting outside the picture does not fire"
    );

    // Drag the still-held pointer into the picture: moves only, no
    // fire; a further stepped pass still held stays inert.
    h.hover_at(center);
    h.run_steps(2);
    assert_eq!(
        zapper_trigger_bit(&mut h),
        0,
        "dragging a held pointer into the picture does not fire"
    );

    // Release inside, then a fresh press inside fires.
    release_primary_at(&mut h, center);
    press_primary_at(&mut h, center);
    assert_ne!(
        zapper_trigger_bit(&mut h),
        0,
        "a fresh press inside after the drag fires"
    );
    release_primary_at(&mut h, center);
    expire_zapper_trigger(&mut h);
}

#[test]
fn zapper_gui_menu_config_and_overlay_clicks_never_fire() {
    let (mut h, rect) = zapper_trigger_harness();

    // A menu item whose popup overlays the picture: the press lands
    // inside the displayed rect but on the GUI, so it must not fire.
    open_menu(&mut h, "Control");
    h.run_steps(2);
    let mute_rect = h.get_by_label_contains("Mute").rect();
    assert!(
        mute_rect.intersects(rect),
        "the Mute item {mute_rect:?} should overlay the picture {rect:?}"
    );
    press_primary_at(&mut h, mute_rect.center());
    assert_eq!(
        zapper_trigger_bit(&mut h),
        0,
        "a click on a menu item never fires, even over the picture"
    );
    release_primary_at(&mut h, mute_rect.center());
    h.run_steps(2);
    assert_eq!(zapper_trigger_bit(&mut h), 0, "the menu click stays inert");

    // The modal Input config window's Close button, over the picture.
    open_menu(&mut h, "Config");
    click_by_label_contains(&h, "Input...");
    h.run_steps(3);
    assert!(h.state().config.is_open(), "config window open");
    let close_rect = h.get_by_label("Close").rect();
    assert!(
        close_rect.intersects(rect),
        "the Close button {close_rect:?} should overlay the picture {rect:?}"
    );
    press_primary_at(&mut h, close_rect.center());
    assert_eq!(
        zapper_trigger_bit(&mut h),
        0,
        "a click on a config window never fires"
    );
    release_primary_at(&mut h, close_rect.center());
    h.run_steps(3);
    assert!(!h.state().config.is_open(), "config window closed");
    assert_eq!(zapper_trigger_bit(&mut h), 0);

    // A non-modal overlay window (Audio) floating over the picture:
    // gameplay is live underneath, but its widgets consume the press.
    open_audio_window(&mut h);
    // The Audio window docks at the left, mostly beside the picture;
    // its widener row crosses the picture's left edge, and the
    // title-bar Close button marks the window's right edge. Press
    // on that row just inside the picture: over the window surface
    // and over the picture at once.
    let widener_rect = h.get_by_label_contains("Stereo Widener").rect();
    let close_rect = h.get_by_label("Close window").rect();
    let press_pos = egui::pos2(rect.min.x + 4.0, widener_rect.center().y);
    assert!(
        rect.contains(press_pos),
        "the press {press_pos:?} should be inside the picture {rect:?}"
    );
    assert!(
        press_pos.x < close_rect.max.x && press_pos.y > widener_rect.min.y,
        "the press {press_pos:?} should land on the Audio window surface \
         (row {widener_rect:?}, right edge {close_rect:?})"
    );
    press_primary_at(&mut h, press_pos);
    assert_eq!(
        zapper_trigger_bit(&mut h),
        0,
        "a click on an overlay window never fires"
    );
    release_primary_at(&mut h, press_pos);
    h.run_steps(2);
    assert_eq!(
        zapper_trigger_bit(&mut h),
        0,
        "the overlay click stays inert"
    );
    h.state_mut().audio_window_open = false;
    h.run_steps(2);
}

#[test]
fn zapper_trigger_is_suppressed_while_frozen_and_never_queued_across_a_freeze() {
    let (mut h, rect) = zapper_trigger_harness();
    let center = rect.center();

    // Live sanity: a fresh press fires.
    press_primary_at(&mut h, center);
    assert_ne!(zapper_trigger_bit(&mut h), 0, "live press fires");
    release_primary_at(&mut h, center);
    expire_zapper_trigger(&mut h);

    // Pause: press inert (crosshair still shows), and nothing fires
    // late when gameplay resumes.
    assert!(h.state_mut().toggle_pause(), "pause engages");
    h.hover_at(center);
    h.run_steps(2);
    assert_eq!(
        harness_cursor_icon(&h),
        egui::CursorIcon::Crosshair,
        "the crosshair remains over the picture while paused"
    );
    assert_zapper_cursor_shown(&h);
    press_primary_at(&mut h, center);
    assert_eq!(
        zapper_trigger_bit(&mut h),
        0,
        "a press during Pause does not fire"
    );
    release_primary_at(&mut h, center);
    assert!(h.state_mut().toggle_pause(), "pause resumes");
    h.run_steps(2);
    assert_eq!(
        zapper_trigger_bit(&mut h),
        0,
        "no click is queued across Pause/resume"
    );
    press_primary_at(&mut h, center);
    assert_ne!(
        zapper_trigger_bit(&mut h),
        0,
        "a fresh press after resume fires"
    );
    release_primary_at(&mut h, center);
    expire_zapper_trigger(&mut h);

    // Rewind Mode: same suppression, no late fire on exit.
    advance_loaded_machine(&mut h, 30);
    assert!(h.state_mut().load.enter_rewind(), "rewind enters");
    h.state_mut().begin_rewind();
    h.run_steps(2);
    press_primary_at(&mut h, center);
    assert_eq!(
        zapper_trigger_bit(&mut h),
        0,
        "a press during Rewind Mode does not fire"
    );
    release_primary_at(&mut h, center);
    assert!(h.state_mut().load.cancel_rewind(), "rewind cancels");
    h.state_mut().finish_rewind();
    h.run_steps(2);
    assert_eq!(
        zapper_trigger_bit(&mut h),
        0,
        "no click is queued across Rewind exit"
    );
    press_primary_at(&mut h, center);
    assert_ne!(
        zapper_trigger_bit(&mut h),
        0,
        "a fresh press after Rewind fires"
    );
    release_primary_at(&mut h, center);
    expire_zapper_trigger(&mut h);

    // Config window: press at the picture center is swallowed with
    // all other input while the window is open.
    open_menu(&mut h, "Config");
    click_by_label_contains(&h, "Input...");
    h.run_steps(3);
    assert!(h.state().config.is_open(), "config window open");
    press_primary_at(&mut h, center);
    assert_eq!(
        zapper_trigger_bit(&mut h),
        0,
        "a press while a config window is open does not fire"
    );
    release_primary_at(&mut h, center);
    click_by_label(&h, "Close");
    h.run_steps(3);
    assert!(!h.state().config.is_open(), "config window closed");
    h.run_steps(1);
    assert_eq!(
        zapper_trigger_bit(&mut h),
        0,
        "no click is queued across config close"
    );
    press_primary_at(&mut h, center);
    assert_ne!(
        zapper_trigger_bit(&mut h),
        0,
        "a fresh press after config close fires"
    );
    release_primary_at(&mut h, center);
    expire_zapper_trigger(&mut h);

    // Home View: press inert, nothing queued on return to gameplay.
    h.state_mut().open_home();
    h.run_steps(2);
    assert!(h.state().home.is_some(), "Home View open");
    press_primary_at(&mut h, center);
    assert_eq!(
        zapper_trigger_bit(&mut h),
        0,
        "a press in Home View does not fire"
    );
    release_primary_at(&mut h, center);
    h.state_mut().close_home(true);
    h.run_steps(2);
    assert_eq!(
        zapper_trigger_bit(&mut h),
        0,
        "no click is queued across leaving Home View"
    );
    press_primary_at(&mut h, center);
    assert_ne!(
        zapper_trigger_bit(&mut h),
        0,
        "a fresh press back in gameplay fires"
    );
    release_primary_at(&mut h, center);
    expire_zapper_trigger(&mut h);

    // Halted: press inert (last, since a halt cannot be undone here).
    {
        let app = h.state_mut();
        let LoadState::Running { halt, .. } = &mut app.load else {
            panic!("expected a running machine");
        };
        *halt = Some(crate::session::Halt::InvalidInstruction);
    }
    h.run_steps(2);
    press_primary_at(&mut h, center);
    assert_eq!(
        zapper_trigger_bit(&mut h),
        0,
        "a press while halted does not fire"
    );
    release_primary_at(&mut h, center);
}

#[test]
fn zapper_press_with_no_machine_loaded_is_inert() {
    // Startup state: Home View over no machine. A press anywhere
    // must be a harmless no-op (the unfocused gate, which the
    // harness cannot reproduce, is covered by the pure gate test
    // `zapper_trigger_gate_inherits_every_aim_freeze_and_the_unfocused_gate`).
    let mut h = harness();
    h.run_steps(2);
    assert!(
        matches!(h.state().load, LoadState::Empty { .. }),
        "nothing loaded yet"
    );
    press_primary_at(&mut h, egui::pos2(600.0, 450.0));
    release_primary_at(&mut h, egui::pos2(600.0, 450.0));
    assert!(
        matches!(h.state().load, LoadState::Empty { .. }),
        "a press with no machine changes nothing"
    );
}

/// A silent fake live-audio sink, so a test can pre-open the app's
/// stream (or reopen it at a new sample rate) without a real device.
struct ZapperFakeSink;

impl nes_audio::LiveAudio for ZapperFakeSink {
    fn push(&mut self, _chunk: &[f32]) {}
}

fn zapper_fake_audio() -> nes_audio::AudioOutput {
    nes_audio::AudioOutput::new(Box::new(ZapperFakeSink))
}

/// Pre-open a fake stream at the app's configured rate, so a later
/// `ensure_open` (fresh load) or reopen (sample-rate swap) never
/// touches a real audio device in the harness.
fn preopen_fake_audio(h: &mut Harness) {
    let rate = h.state().audio_config.sample_rate();
    h.state_mut()
        .audio
        .ensure_open(rate, || Ok(zapper_fake_audio()));
}

#[test]
fn zapper_selection_and_live_aim_survive_a_live_sample_rate_swap() {
    use crate::input::Port2Device;

    let mut h = loaded_machine_harness();
    freeze_pacer(&mut h);
    brighten_backdrop(h.state_mut());
    h.state_mut().set_port2_device(Port2Device::Zapper);
    h.run_steps(2);
    let rect = h.state().displayed_frame_rect.expect("cached rect");
    h.hover_at(rect.center());
    h.run_steps(2);
    assert!(
        zapper_senses_light(h.state_mut()),
        "baseline: live aim senses light before the swap"
    );

    // The swap rebuilds the machine from a snapshot (host Zapper
    // state is not in it): the persisted selection and the live
    // pointer aim must be reapplied to the rebuilt machine. Step to
    // a frame boundary first (the light probe ticked mid-frame, and
    // a snapshot is only valid at the save point).
    advance_loaded_machine(&mut h, 1);
    h.state_mut()
        .set_sample_rate_with(22_050, |_mode, _rate| Ok(zapper_fake_audio()));
    assert_eq!(
        h.state().audio_config.sample_rate(),
        22_050,
        "the sample-rate swap itself applies"
    );
    h.run_steps(2);
    // Connected-vs-disconnected is observable off-picture: a
    // connected Zapper aimed off-screen reads no-light (bit 3 set),
    // while a disconnected one reads 0x00 there too.
    h.hover_at(egui::pos2(rect.min.x - 2.0, rect.center().y));
    h.run_steps(2);
    assert_eq!(
        port2_bits(h.state_mut()) & 0x08,
        0x08,
        "the rebuilt machine reconnects the Zapper (off-picture reads no-light)"
    );
    h.hover_at(rect.center());
    h.run_steps(2);
    assert!(
        zapper_senses_light(h.state_mut()),
        "the rebuilt machine aims at the live pointer"
    );
    assert_eq!(
        port2_bits(h.state_mut()) & 0x10,
        0,
        "no trigger is revived by the swap"
    );

    // With the Gamepad selected, a swap must not connect a Zapper.
    h.state_mut().set_port2_device(Port2Device::Gamepad);
    h.run_steps(2);
    advance_loaded_machine(&mut h, 1);
    h.state_mut()
        .set_sample_rate_with(48_000, |_mode, _rate| Ok(zapper_fake_audio()));
    h.run_steps(2);
    assert_eq!(
        port2_bits(h.state_mut()) & 0x18,
        0,
        "Gamepad selection stays disconnected across the swap"
    );
}

#[test]
fn zapper_selection_survives_fresh_load_and_both_resets() {
    use crate::input::Port2Device;

    fn synthetic_ines() -> INesFile {
        let mut image = vec![0x4e, 0x45, 0x53, 0x1a, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0];
        image.extend(std::iter::repeat_n(0u8, 16 * 1024));
        INesFile::new(image).expect("minimal test ROM is valid")
    }

    let mut h = harness();
    preopen_fake_audio(&mut h);
    h.state_mut().set_port2_device(Port2Device::Zapper);
    let ctx = egui::Context::default();
    h.state_mut().load_rom(
        &ctx,
        LoadInput::Chosen {
            file_name: "game.nes".to_owned(),
            rom_path: None,
            rom: Ok(synthetic_ines()),
        },
    );
    freeze_pacer(&mut h);
    h.run_steps(3);
    assert!(
        matches!(h.state().load, LoadState::Running { .. }),
        "the fresh load runs a machine"
    );
    assert!(h.state().home.is_none(), "a fresh load leaves Home View");
    brighten_backdrop(h.state_mut());
    let rect = h.state().displayed_frame_rect.expect("cached rect");
    h.hover_at(rect.center());
    h.run_steps(2);
    assert!(
        zapper_senses_light(h.state_mut()),
        "fresh load connects the Zapper at the live aim"
    );

    press_primary_at(&mut h, rect.center());
    assert_ne!(zapper_trigger_bit(&mut h), 0, "press fires before reset");
    release_primary_at(&mut h, rect.center());
    h.state_mut().reset_machine(crate::session::ResetKind::Hard);
    assert_eq!(
        zapper_trigger_bit(&mut h),
        0,
        "a hard reset aborts the in-flight trigger hold"
    );
    h.run_steps(2);
    h.hover_at(egui::pos2(rect.min.x - 2.0, rect.center().y));
    h.run_steps(2);
    assert_eq!(
        port2_bits(h.state_mut()) & 0x08,
        0x08,
        "hard reset keeps the Zapper connected (off-picture = no-light)"
    );
    brighten_backdrop(h.state_mut());
    advance_loaded_machine(&mut h, 2);
    h.hover_at(rect.center());
    h.run_steps(2);
    assert!(
        zapper_senses_light(h.state_mut()),
        "hard reset re-aims at the live pointer"
    );

    press_primary_at(&mut h, rect.center());
    assert_ne!(
        zapper_trigger_bit(&mut h),
        0,
        "press fires before soft reset"
    );
    release_primary_at(&mut h, rect.center());
    h.state_mut().reset_machine(crate::session::ResetKind::Soft);
    assert_ne!(
        zapper_trigger_bit(&mut h),
        0,
        "a soft reset leaves the trigger countdown in flight"
    );
    h.run_steps(2);
    assert!(
        zapper_senses_light(h.state_mut()),
        "soft reset keeps the live aim"
    );
    expire_zapper_trigger(&mut h);

    h.state_mut().set_port2_device(Port2Device::Gamepad);
    h.state_mut().load_rom(
        &ctx,
        LoadInput::Chosen {
            file_name: "game.nes".to_owned(),
            rom_path: None,
            rom: Ok(synthetic_ines()),
        },
    );
    h.run_steps(3);
    assert_eq!(
        port2_bits(h.state_mut()) & 0x18,
        0,
        "a fresh load with Gamepad selected leaves the Zapper disconnected"
    );
}

#[test]
fn zapper_selection_and_trigger_survive_save_state_loads_in_place_and_switching() {
    use crate::input::Port2Device;

    fn synthetic_image(tail: u8) -> Vec<u8> {
        let mut image = vec![0x4e, 0x45, 0x53, 0x1a, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0];
        let mut prg = vec![0u8; 16 * 1024];
        let last = prg.len() - 1;
        prg[last] = tail;
        image.extend(prg);
        image
    }

    fn with_synthetic_rom(path: &std::path::Path, image: Vec<u8>) -> LoadState {
        let ines = INesFile::new(image).expect("minimal test ROM is valid");
        LoadState::empty().with_load_input(
            LoadInput::Chosen {
                file_name: path
                    .file_name()
                    .expect("named ROM")
                    .to_string_lossy()
                    .into_owned(),
                rom_path: Some(path.to_path_buf()),
                rom: Ok(ines),
            },
            crate::audio::DEFAULT_SAMPLE_RATE,
            || {
                egui::Context::default().load_texture(
                    "test",
                    egui::ColorImage::filled([1, 1], egui::Color32::BLACK),
                    egui::TextureOptions::NEAREST,
                )
            },
        )
    }

    let dir = std::env::temp_dir().join(format!("nes_gui_state429_{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&dir);
    std::fs::create_dir_all(&dir).unwrap();
    let game_path = dir.join("game.nes");
    std::fs::write(&game_path, synthetic_image(0)).unwrap();
    let alt_path = dir.join("alt.nes");
    std::fs::write(&alt_path, synthetic_image(0xFF)).unwrap();

    // A donor save for the alternate ROM, for the switching load.
    let mut donor = with_synthetic_rom(&alt_path, synthetic_image(0xFF));
    let mut donor_monitor = ApuMonitor::new();
    for _ in 0..12 {
        donor.step_frame_with_capture(None, &mut donor_monitor, 1.0, true);
    }
    let alt_target = dir.join("alt.state");
    assert!(donor.save_state_to(&alt_target), "donor save writes");

    // The app under test runs the game ROM (path known, so manual
    // saves work), with a fake stream pre-opened for switched loads.
    let mut h = harness();
    preopen_fake_audio(&mut h);
    h.state_mut().load = with_synthetic_rom(&game_path, synthetic_image(0));
    h.run_steps(2);
    click_by_label(&h, "Back");
    h.run_steps(2);
    freeze_pacer(&mut h);
    brighten_backdrop(h.state_mut());
    h.state_mut().set_port2_device(Port2Device::Zapper);
    h.run_steps(2);
    let rect = h.state().displayed_frame_rect.expect("cached rect");
    h.hover_at(rect.center());
    h.run_steps(2);
    assert!(
        zapper_senses_light(h.state_mut()),
        "baseline: live aim senses light before saving"
    );

    // Save with a trigger in flight, then let it expire.
    press_primary_at(&mut h, rect.center());
    assert_ne!(zapper_trigger_bit(&mut h), 0, "press fires before save");
    release_primary_at(&mut h, rect.center());
    advance_loaded_machine(&mut h, 1);
    let target = dir.join("game.state");
    assert!(
        h.state_mut().load.save_state_to(&target),
        "manual save writes the envelope"
    );
    let raw = std::fs::read_to_string(&target).unwrap();
    assert!(
        raw.contains("zapper_trigger_cycles"),
        "the envelope carries the core trigger countdown"
    );
    assert_eq!(
        raw.matches("zapper").count(),
        1,
        "host Zapper connection/aim is not serialized: {raw}"
    );
    expire_zapper_trigger(&mut h);
    assert_eq!(zapper_trigger_bit(&mut h), 0, "trigger expired pre-load");

    // In-place load: the countdown is restored (not revived aim
    // alone), and host selection/aim reapplies immediately.
    let ctx = egui::Context::default();
    h.state_mut().load_state(&ctx, &target);
    assert_ne!(
        zapper_trigger_bit(&mut h),
        0,
        "the in-flight countdown survives the save/load round-trip"
    );
    h.run_steps(2);
    h.hover_at(egui::pos2(rect.min.x - 2.0, rect.center().y));
    h.run_steps(2);
    assert_eq!(
        port2_bits(h.state_mut()) & 0x08,
        0x08,
        "in-place load reconnects the Zapper (off-picture = no-light)"
    );
    h.hover_at(rect.center());
    h.run_steps(2);
    assert!(
        zapper_senses_light(h.state_mut()),
        "in-place load re-aims at the live pointer (saved backdrop is bright)"
    );
    expire_zapper_trigger(&mut h);

    // Switching load to the alternate ROM's save: the new machine
    // gets the current selection/aim, not anything from the file.
    h.state_mut().load_state(&ctx, &alt_target);
    h.run_steps(3);
    assert!(
        h.state()
            .load
            .status_text()
            .starts_with("Loaded state: alt"),
        "the switching load lands on the alt ROM: {}",
        h.state().load.status_text()
    );
    brighten_backdrop(h.state_mut());
    advance_loaded_machine(&mut h, 1);
    h.hover_at(rect.center());
    h.run_steps(2);
    assert!(
        zapper_senses_light(h.state_mut()),
        "switching load reconnects the Zapper at the live aim"
    );
    h.hover_at(egui::pos2(rect.min.x - 2.0, rect.center().y));
    h.run_steps(2);
    assert_eq!(
        port2_bits(h.state_mut()) & 0x08,
        0x08,
        "switching load leaves the Zapper connected (off-picture = no-light)"
    );

    // Switching back with Gamepad selected: no Zapper connected.
    h.state_mut().set_port2_device(Port2Device::Gamepad);
    h.state_mut().load_state(&ctx, &target);
    h.run_steps(3);
    assert_eq!(
        port2_bits(h.state_mut()) & 0x18,
        0,
        "switching load with Gamepad selected leaves the Zapper disconnected"
    );
    std::fs::remove_dir_all(&dir).ok();
}

#[test]
fn zapper_trigger_countdown_survives_rewind_commit_and_cancel_reapplies_aim() {
    use crate::input::Port2Device;

    let mut h = loaded_machine_harness();
    freeze_pacer(&mut h);
    brighten_backdrop(h.state_mut());
    h.state_mut().set_port2_device(Port2Device::Zapper);
    h.run_steps(2);
    let rect = h.state().displayed_frame_rect.expect("cached rect");
    h.hover_at(rect.center());
    h.run_steps(2);
    assert!(
        zapper_senses_light(h.state_mut()),
        "baseline: live aim senses light before the trigger"
    );

    // Align a press so a capture boundary lands ~1 frame into the
    // ~6-frame trigger hold: captures land every 12 frames, so press
    // 5 frames before the next boundary. One Rewind step back is
    // one second (5 entries), so after 60 more frames (trigger long
    // expired) a single step previews exactly the trigger entry.
    let now = harness_machine_frame_no(&h.state().load) as u64;
    let boundary = now + (12 - now % 12) % 12 + if now % 12 == 0 { 12 } else { 0 };
    let press_at = boundary - 5;
    // Step by frame number, not by step count: the harness startup
    // can leave the machine mid-frame, where a step first completes
    // the partial frame.
    while (harness_machine_frame_no(&h.state().load) as u64) < press_at {
        advance_loaded_machine(&mut h, 1);
    }
    press_primary_at(&mut h, rect.center());
    assert_ne!(zapper_trigger_bit(&mut h), 0, "press fires");
    release_primary_at(&mut h, rect.center());
    while (harness_machine_frame_no(&h.state().load) as u64) < boundary {
        advance_loaded_machine(&mut h, 1);
    }
    assert_eq!(
        harness_machine_frame_no(&h.state().load) as u64,
        boundary,
        "the capture boundary is reached with the trigger in flight"
    );
    advance_loaded_machine(&mut h, 60);
    assert_eq!(
        zapper_trigger_bit(&mut h),
        0,
        "the trigger expired in the live machine before rewinding"
    );

    assert!(
        h.state_mut().load.enter_rewind(),
        "setup: enter Rewind Mode"
    );
    h.run_steps(2);
    assert!(h.state().load.rewind_active(), "setup: rewinding");
    assert!(
        h.state_mut().load.step_rewind(),
        "setup: one step back lands on the trigger entry"
    );
    assert!(
        h.state_mut().load.commit_rewind(),
        "setup: commit restores the trigger entry"
    );
    assert_ne!(
        zapper_trigger_bit(&mut h),
        0,
        "the captured countdown is restored with the entry"
    );
    h.state_mut().finish_rewind();
    h.run_steps(2);
    assert!(
        zapper_senses_light(h.state_mut()),
        "commit re-aims at the live pointer (no stale off-screen aim)"
    );
    expire_zapper_trigger(&mut h);
    assert_eq!(zapper_trigger_bit(&mut h), 0, "trigger expired again");

    // Cancel: the newest entry is restored and the live aim reapplied.
    assert!(h.state_mut().load.enter_rewind(), "setup: re-enter");
    h.run_steps(2);
    assert!(h.state_mut().load.cancel_rewind(), "setup: cancel restores");
    h.state_mut().finish_rewind();
    h.run_steps(2);
    assert!(
        zapper_senses_light(h.state_mut()),
        "cancel re-aims at the live pointer"
    );
    h.hover_at(egui::pos2(rect.min.x - 2.0, rect.center().y));
    h.run_steps(2);
    assert_eq!(
        port2_bits(h.state_mut()) & 0x08,
        0x08,
        "cancel keeps the Zapper connected (off-picture = no-light)"
    );
}

#[test]
fn zapper_selection_survives_home_continue_switched_and_in_place() {
    use crate::input::Port2Device;

    let (dir, _rom_path, _other_path, _saved_clock, configs) =
        continue_replay_fixture("zapcontinue", true);
    let mut h = build_harness_with_configs(configs, egui::Vec2::new(1200.0, 900.0), true);
    // Fake stream first: the switched Continue's fresh-load effects
    // `ensure_open` at the configured rate.
    preopen_fake_audio(&mut h);
    h.state_mut().set_port2_device(Port2Device::Zapper);
    h.run_steps(2);
    click_by_label(&h, "Continue");
    h.run_steps(3);
    assert!(
        matches!(h.state().load, LoadState::Running { .. }),
        "switched Continue loads a machine: {}",
        h.state().load.status_text()
    );
    assert!(h.state().home.is_none(), "Continue leaves Home View");
    freeze_pacer(&mut h);
    brighten_backdrop(h.state_mut());
    let rect = h.state().displayed_frame_rect.expect("cached rect");
    h.hover_at(rect.center());
    h.run_steps(2);
    assert!(
        zapper_senses_light(h.state_mut()),
        "switched Continue connects the Zapper at the live aim"
    );

    // In-place Continue with the Gamepad selected: the restored
    // countdown (none here) is all the snapshot carries, and the
    // Gamepad selection wins over any connection the snapshot era
    // might suggest.
    h.state_mut().set_port2_device(Port2Device::Gamepad);
    // Step to a frame boundary first: the light probe ticked
    // mid-frame, and the autosave `open_home` captures on exit is
    // only valid at the save point.
    advance_loaded_machine(&mut h, 1);
    h.state_mut().open_home();
    h.run_steps(2);
    click_by_label(&h, "Continue");
    h.run_steps(3);
    assert!(
        matches!(h.state().load, LoadState::Running { .. }),
        "in-place Continue keeps the machine: {}",
        h.state().load.status_text()
    );
    assert_eq!(
        port2_bits(h.state_mut()) & 0x18,
        0,
        "in-place Continue with Gamepad selected leaves the Zapper disconnected"
    );

    // In-place Continue with the Zapper selected again: reconnected.
    h.state_mut().set_port2_device(Port2Device::Zapper);
    advance_loaded_machine(&mut h, 1);
    h.state_mut().open_home();
    h.run_steps(2);
    click_by_label(&h, "Continue");
    h.run_steps(3);
    freeze_pacer(&mut h);
    brighten_backdrop(h.state_mut());
    h.hover_at(rect.center());
    h.run_steps(2);
    assert!(
        zapper_senses_light(h.state_mut()),
        "in-place Continue reconnects the Zapper at the live aim"
    );
    h.hover_at(egui::pos2(rect.min.x - 2.0, rect.center().y));
    h.run_steps(2);
    assert_eq!(
        port2_bits(h.state_mut()) & 0x08,
        0x08,
        "in-place Continue leaves the Zapper connected (off-picture = no-light)"
    );
    std::fs::remove_dir_all(&dir).ok();
}

#[test]
fn gamepad_selected_shows_the_normal_cursor_over_the_picture() {
    let mut h = loaded_machine_harness();
    freeze_pacer(&mut h);
    h.run_steps(2);
    let rect = h.state().displayed_frame_rect.expect("cached rect");
    h.hover_at(rect.center());
    h.run_steps(2);
    assert_eq!(
        harness_cursor_icon(&h),
        egui::CursorIcon::Default,
        "Gamepad keeps the normal cursor over the picture"
    );
    assert_no_zapper_cursor(&h);
}

#[test]
fn hotkeys_window_click_capture_rebinds_a_key_reset_restores_and_close_dismisses() {
    let mut h = harness();
    h.run();
    let soft_reset_default = Hotkey::new(egui::Key::F2, HotkeyModifiers::NONE);
    assert_eq!(
        h.state().hotkeys.binding(HotkeyCommand::SoftReset),
        Some(soft_reset_default),
        "Soft Reset starts on its default F2"
    );

    open_menu(&mut h, "Config");
    click_by_label_contains(&h, "Hotkeys...");
    h.run_steps(4);
    assert!(
        h.state().config.is_showing(ConfigWindow::Hotkeys),
        "the Hotkeys window should be open before arming a capture"
    );

    // Arm the Soft Reset row by clicking its current binding: `F2`
    // is the only cell with that exact label.
    click_by_label(&h, "F2");
    h.run_steps(3);
    assert_eq!(
        h.state().config.capture,
        Some(CaptureRequest::Hotkey(HotkeyCommand::SoftReset)),
        "clicking the Soft Reset cell should arm its capture"
    );
    assert!(
        h.query_by_label_contains("Press a key").is_some(),
        "the armed cell should prompt for a key"
    );

    // Refusal path: an unmodified X already drives Controller 1 B,
    // so the hotkey capture is refused, the binding is unchanged,
    // and the capture stays armed for another key.
    h.key_press(egui::Key::X);
    h.run_steps(3);
    assert_eq!(
        h.state().hotkeys.binding(HotkeyCommand::SoftReset),
        Some(soft_reset_default),
        "a refused key must not rebind Soft Reset"
    );
    assert!(
        h.query_by_label_contains("already bound to Controller 1 B")
            .is_some(),
        "the refusal notice should name the owning Controller 1 B cell"
    );
    assert!(
        h.state().config.capture.is_some(),
        "a refused capture should stay armed"
    );

    // A free key completes the capture through the real keyboard path.
    h.key_press(egui::Key::P);
    h.run_steps(3);
    assert_eq!(
        h.state().hotkeys.binding(HotkeyCommand::SoftReset),
        Some(Hotkey::new(egui::Key::P, HotkeyModifiers::NONE)),
        "pressing P should rebind Soft Reset to plain P"
    );
    assert_eq!(
        h.state().config.capture,
        None,
        "a completed capture should disarm"
    );
    assert!(
        h.query_by_label("P").is_some(),
        "the rebound cell should show its new key"
    );

    click_by_label(&h, "Reset Defaults");
    h.run_steps(3);
    assert_eq!(
        h.state().hotkeys.binding(HotkeyCommand::SoftReset),
        Some(soft_reset_default),
        "Reset Defaults should restore Soft Reset to F2"
    );
    assert_eq!(
        h.state().hotkeys.binding(HotkeyCommand::Mute),
        Some(Hotkey::new(egui::Key::M, HotkeyModifiers::NONE)),
        "Reset Defaults should restore Mute to M"
    );

    click_by_label(&h, "Close");
    h.run_steps(4);
    assert!(
        !h.state().config.is_open(),
        "the Hotkeys window's Close button should dismiss it after a rebind"
    );
}

#[test]
fn hotkeys_window_lists_open_with_ctrl_o_rebinds_and_reset_restores() {
    let mut h = harness();
    h.run();
    let open_default = Hotkey::new(egui::Key::O, HotkeyModifiers::CTRL);
    assert_eq!(
        h.state().hotkeys.binding(HotkeyCommand::OpenRom),
        Some(open_default),
        "Open starts on its default Ctrl+O"
    );

    open_menu(&mut h, "Config");
    click_by_label_contains(&h, "Hotkeys...");
    h.run_steps(4);
    assert!(
        h.state().config.is_showing(ConfigWindow::Hotkeys),
        "the Hotkeys window should be open"
    );
    assert!(
        h.query_by_label_contains("Open").is_some(),
        "the Hotkeys window should list Open"
    );

    // Arm the Open row by clicking its current Ctrl+O cell.
    click_by_label(&h, "Ctrl+O");
    h.run_steps(3);
    assert_eq!(
        h.state().config.capture,
        Some(CaptureRequest::Hotkey(HotkeyCommand::OpenRom)),
        "clicking the Ctrl+O cell should arm the Open capture"
    );

    h.key_press(egui::Key::P);
    h.run_steps(3);
    assert_eq!(
        h.state().hotkeys.binding(HotkeyCommand::OpenRom),
        Some(Hotkey::new(egui::Key::P, HotkeyModifiers::NONE)),
        "pressing P should rebind Open to plain P"
    );
    assert!(
        h.query_by_label("P").is_some(),
        "the rebound cell should show its new key"
    );

    click_by_label(&h, "Reset Defaults");
    h.run_steps(3);
    assert_eq!(
        h.state().hotkeys.binding(HotkeyCommand::OpenRom),
        Some(open_default),
        "Reset Defaults should restore Open to Ctrl+O"
    );
    assert!(
        h.query_by_label("Ctrl+O").is_some(),
        "the restored cell should show Ctrl+O"
    );

    click_by_label(&h, "Close");
    h.run_steps(4);
    assert!(!h.state().config.is_open(), "Close should dismiss it");
}

#[test]
fn rewind_window_click_capture_rebinds_a_key_reset_restores_and_close_dismisses() {
    let mut h = harness();
    h.run();
    assert_eq!(
        h.state().rewind_config.key_binding(RewindCommand::Commit),
        Some(egui::Key::Enter),
        "Commit starts on its default Enter"
    );
    assert_eq!(
        h.state().rewind_config.key_binding(RewindCommand::Rewind),
        Some(egui::Key::Backspace),
        "Rewind starts on its default Backspace"
    );

    open_menu(&mut h, "Config");
    click_by_label_contains(&h, "Rewind...");
    h.run_steps(4);
    assert!(
        h.state().config.is_showing(ConfigWindow::Rewind),
        "the Rewind window should be open before arming a capture"
    );

    // Arm the Commit modal-keyboard cell by clicking its current
    // binding: `Enter` is the only cell with that exact label (the
    // pad cells show pad-button names).
    click_by_label(&h, "Enter");
    h.run_steps(3);
    assert_eq!(
        h.state().config.capture,
        Some(CaptureRequest::RewindKey(RewindCommand::Commit)),
        "clicking the Commit keyboard cell should arm its capture"
    );
    assert!(
        h.query_by_label_contains("Press a key").is_some(),
        "the armed cell should prompt for a key"
    );

    // Refusal path: Backspace already enters Rewind Mode, so the
    // capture is refused with a notice, the binding is unchanged,
    // and the capture stays armed for another key.
    h.key_press(egui::Key::Backspace);
    h.run_steps(3);
    assert_eq!(
        h.state().rewind_config.key_binding(RewindCommand::Commit),
        Some(egui::Key::Enter),
        "a refused key must not rebind Commit"
    );
    assert!(
        h.query_by_label_contains("already bound to Rewind")
            .is_some(),
        "the refusal notice should name the owning Rewind command"
    );
    assert!(
        h.state().config.capture.is_some(),
        "a refused capture should stay armed"
    );

    // A free key completes the capture through the real keyboard path.
    h.key_press(egui::Key::P);
    h.run_steps(3);
    assert_eq!(
        h.state().rewind_config.key_binding(RewindCommand::Commit),
        Some(egui::Key::P),
        "pressing P should rebind Commit to P"
    );
    assert_eq!(
        h.state().config.capture,
        None,
        "a completed capture should disarm"
    );
    assert!(
        h.query_by_label("P").is_some(),
        "the rebound cell should show its new key"
    );

    click_by_label(&h, "Reset Defaults");
    h.run_steps(3);
    assert_eq!(
        h.state().rewind_config.key_binding(RewindCommand::Commit),
        Some(egui::Key::Enter),
        "Reset Defaults should restore Commit to Enter"
    );
    assert_eq!(
        h.state().rewind_config.key_binding(RewindCommand::Rewind),
        Some(egui::Key::Backspace),
        "Reset Defaults should restore Rewind to Backspace"
    );

    click_by_label(&h, "Close");
    h.run_steps(4);
    assert!(
        !h.state().config.is_open(),
        "the Rewind window's Close button should dismiss it after a rebind"
    );
}

#[test]
fn font_window_size_slider_accept_persists_the_draft_and_cancel_discards_it() {
    let mut h = harness();
    h.run();
    assert_eq!(
        h.state().font.base_size(),
        13.0,
        "the fixture starts at the default base size"
    );

    open_menu(&mut h, "Config");
    click_by_label_contains(&h, "Font...");
    h.run_steps(4);
    assert!(
        h.state().font_window.is_open(),
        "the Font window should open"
    );
    assert_eq!(
        h.state().font_window.draft().size,
        13.0,
        "the draft starts at the accepted size"
    );
    assert!(
        h.state().font_window.draft().family.is_none(),
        "no family is chosen in the pinned-default setup"
    );

    drag_the_only_slider(&mut h, 0.2, 0.8);
    let dragged = h.state().font_window.draft().size;
    assert_ne!(dragged, 13.0, "dragging the slider should move the draft");
    assert!(
        (8.0..=32.0).contains(&dragged),
        "the dragged draft {dragged} should stay within the slider bounds"
    );
    assert_eq!(
        h.state().font.base_size(),
        13.0,
        "the slider previews only: the accepted size is unchanged until Accept"
    );
    assert_eq!(
        h.state()
            .font_window
            .preview_size(h.state().font.base_size()),
        dragged,
        "the preview should follow the draft while the window is open"
    );

    click_by_label(&h, "Accept");
    h.run_steps(4);
    assert!(
        !h.state().font_window.is_open(),
        "Accept should close the Font window"
    );
    assert_eq!(
        h.state().font.base_size(),
        dragged,
        "Accept should persist exactly the dragged draft"
    );

    // Reopening starts the draft at the accepted size; dragging back
    // down and cancelling must discard that change.
    open_menu(&mut h, "Config");
    click_by_label_contains(&h, "Font...");
    h.run_steps(4);
    assert_eq!(
        h.state().font_window.draft().size,
        dragged,
        "a reopened draft should start at the accepted size"
    );

    drag_the_only_slider(&mut h, 0.8, 0.2);
    let redragged = h.state().font_window.draft().size;
    assert_ne!(
        redragged, dragged,
        "dragging back down should move the draft away from the accepted size"
    );
    assert_eq!(
        h.state().font.base_size(),
        dragged,
        "the accepted size is still unchanged before Cancel"
    );

    click_by_label(&h, "Cancel");
    h.run_steps(4);
    assert!(
        !h.state().font_window.is_open(),
        "Cancel should close the Font window"
    );
    assert_eq!(
        h.state().font.base_size(),
        dragged,
        "Cancel should discard the dragged change"
    );
    assert_eq!(
        h.state().font_window.draft().size,
        dragged,
        "Cancel should restore the draft to the accepted size"
    );
}

#[test]
fn audio_window_stereo_toggles_are_mutually_exclusive_without_opening_a_stream() {
    let mut h = harness();
    h.run();
    assert!(
        !h.state().audio.is_open(),
        "the fixture has no audio stream open"
    );
    assert!(!h.state().audio_config.stereo_enabled());
    assert!(!h.state().audio_config.stereo_mix_enabled());

    open_menu(&mut h, "Config");
    click_by_label_contains(&h, "Audio...");
    h.run_steps(5);
    assert_eq!(
        h.get_by_label_contains("Stereo Widener")
            .accesskit_node()
            .toggled(),
        Some(egui::accesskit::Toggled::False)
    );
    assert_eq!(
        h.get_by_label_contains("Stereo APU Mix")
            .accesskit_node()
            .toggled(),
        Some(egui::accesskit::Toggled::False)
    );

    click_by_label_contains(&h, "Stereo Widener");
    h.run_steps(4);
    assert!(
        h.state().audio_config.stereo_enabled(),
        "the widener should turn on"
    );
    assert!(!h.state().audio_config.stereo_mix_enabled());
    assert_eq!(
        h.get_by_label_contains("Stereo Widener")
            .accesskit_node()
            .toggled(),
        Some(egui::accesskit::Toggled::True)
    );
    assert!(
        !h.state().audio.is_open(),
        "toggling must stay pure state with no stream"
    );

    click_by_label_contains(&h, "Stereo APU Mix");
    h.run_steps(4);
    assert!(
        h.state().audio_config.stereo_mix_enabled(),
        "the mix should turn on"
    );
    assert!(
        !h.state().audio_config.stereo_enabled(),
        "turning the mix on should turn the widener off"
    );
    assert_eq!(
        h.get_by_label_contains("Stereo APU Mix")
            .accesskit_node()
            .toggled(),
        Some(egui::accesskit::Toggled::True)
    );
    assert!(
        h.get_by_label_contains("Stereo Widener")
            .accesskit_node()
            .is_disabled(),
        "the widener section is disabled while the mix is on"
    );
    assert!(
        !h.state().audio.is_open(),
        "toggling must stay pure state with no stream"
    );

    click_by_label_contains(&h, "Stereo APU Mix");
    h.run_steps(4);
    assert!(
        !h.state().audio_config.stereo_mix_enabled(),
        "the mix should turn back off"
    );
    assert!(!h.state().audio_config.stereo_enabled());
    assert!(
        !h.get_by_label_contains("Stereo Widener")
            .accesskit_node()
            .is_disabled(),
        "turning the mix off should re-enable the widener"
    );

    click_by_label_contains(&h, "Stereo Widener");
    h.run_steps(4);
    assert!(
        h.state().audio_config.stereo_enabled(),
        "the re-enabled widener should turn on"
    );
    assert!(!h.state().audio.is_open());

    click_by_label(&h, "Close window");
    h.run_steps(4);

    open_menu(&mut h, "Config");
    click_by_label_contains(&h, "Audio...");
    h.run_steps(5);
    assert_eq!(
        h.get_by_label_contains("Stereo Widener")
            .accesskit_node()
            .toggled(),
        Some(egui::accesskit::Toggled::True),
        "the widener state should survive closing and reopening the window"
    );
    assert_eq!(
        h.get_by_label_contains("Stereo APU Mix")
            .accesskit_node()
            .toggled(),
        Some(egui::accesskit::Toggled::False)
    );
    assert!(!h.state().audio.is_open());

    click_by_label(&h, "Close window");
    h.run_steps(4);
}

#[test]
fn audio_window_sample_rate_choice_applies_without_a_stream() {
    let mut h = harness();
    h.run();
    assert!(
        !h.state().audio.is_open(),
        "the fixture has no audio stream open"
    );
    assert_eq!(h.state().audio_config.sample_rate(), 48_000);

    open_menu(&mut h, "Config");
    click_by_label_contains(&h, "Audio...");
    h.run_steps(5);

    let combo = h.get_by_role(egui::accesskit::Role::ComboBox);
    assert_eq!(combo.value(), Some("48000 Hz".to_string()));
    combo.click();
    h.run_steps(4);
    assert!(
        h.query_by_label_contains("22050 Hz").is_some(),
        "opening the combo should offer the other sample rates"
    );

    click_by_label_contains(&h, "22050 Hz");
    h.run_steps(4);
    assert_eq!(
        h.state().audio_config.sample_rate(),
        22_050,
        "choosing an option should apply the sample rate"
    );
    assert_eq!(
        h.get_by_role(egui::accesskit::Role::ComboBox).value(),
        Some("22050 Hz".to_string()),
        "the combo should show the chosen rate"
    );
    assert!(
        !h.state().audio.is_open(),
        "with no ROM loaded the choice is pure state: no stream is opened"
    );

    click_by_label(&h, "Close window");
    h.run_steps(4);
}

#[test]
fn audio_window_gain_and_stereo_width_slider_drags_apply_live_and_persist_on_release() {
    // A real temp settings store backs the audio config, so the
    // drag-end saves are observable by reloading it; the real user
    // settings file is never touched. Start from a clean slate in
    // case a previous run with a reused pid left a store behind.
    let store = crate::test_support::temp_store("audio_slider_e2e");
    let _ = std::fs::remove_dir_all(store.parent().unwrap());
    let audio_config = AudioConfig::load_from(Some(store.clone()));
    assert_eq!(audio_config.gain(), crate::audio::DEFAULT_GAIN);
    assert_eq!(audio_config.stereo_width(), nes_audio::DEFAULT_STEREO_WIDTH);
    let mut h = harness_with_audio_config(audio_config);
    h.run();
    assert!(
        !h.state().audio.is_open(),
        "the fixture has no audio stream open"
    );
    let initial_gain = h.state().audio_config.gain();
    let initial_width = h.state().audio_config.stereo_width();
    assert!(
        !h.state().audio_config.stereo_enabled(),
        "the Stereo Widener starts off"
    );

    open_audio_window(&mut h);
    // Both sliders render, Output Gain above Stereo Width; the
    // width slider is disabled while the widener is off.
    let sliders = slider_rects_top_to_bottom(&h);
    assert_eq!(
        sliders.len(),
        2,
        "the Audio window should show exactly the gain and width sliders"
    );
    assert!(
        !sliders[0].1,
        "the Output Gain slider (top) should be enabled"
    );
    assert!(
        sliders[1].1,
        "the Stereo Width slider (bottom) should be disabled while the widener is off"
    );

    // Enable the widener through its real checkbox so the width
    // slider enables; with no stream open this stays pure state.
    click_by_label_contains(&h, "Stereo Widener");
    h.run_steps(4);
    assert!(
        h.state().audio_config.stereo_enabled(),
        "the widener should turn on so its width slider enables"
    );
    assert!(
        !h.state().audio.is_open(),
        "toggling must stay pure state with no stream"
    );
    let sliders = slider_rects_top_to_bottom(&h);
    assert_eq!(sliders.len(), 2, "both Audio sliders should still render");
    assert!(
        !sliders[1].1,
        "the Stereo Width slider should enable once the widener is on"
    );
    let (gain_rect, width_rect) = (sliders[0].0, sliders[1].0);
    assert!(
        gain_rect.min.y < width_rect.min.y,
        "Output Gain should sit above Stereo Width"
    );

    // Drag Output Gain up with a real held pointer drag: the value
    // reaches `audio_config` live, before release, while the saved
    // store still holds the initial gain (persistence is drag-end
    // only) and the width is untouched (the top slider is gain).
    let gain_end = begin_slider_drag(&mut h, gain_rect, 0.25, 0.8);
    let mid_drag_gain = h.state().audio_config.gain();
    assert_ne!(
        mid_drag_gain, initial_gain,
        "dragging Output Gain should move the live gain before release"
    );
    assert!(
        mid_drag_gain > initial_gain,
        "dragging Output Gain up should raise the live gain above {initial_gain}"
    );
    assert!(
        (crate::audio::MIN_GAIN..=crate::audio::MAX_GAIN).contains(&mid_drag_gain),
        "the dragged gain {mid_drag_gain} should stay within the slider bounds"
    );
    assert_eq!(
        h.state().audio_config.stereo_width(),
        initial_width,
        "dragging the top (gain) slider must not move the stereo width"
    );
    assert_eq!(
        AudioConfig::load_from(Some(store.clone())).gain(),
        initial_gain,
        "the gain must not persist mid-drag, before the pointer is released"
    );
    assert!(
        !h.state().audio.is_open(),
        "a gain drag with no stream open must stay pure state"
    );

    // Releasing the pointer persists exactly the dragged gain.
    end_slider_drag(&mut h, gain_end);
    let dragged_gain = h.state().audio_config.gain();
    assert_eq!(
        dragged_gain, mid_drag_gain,
        "releasing at the hovered position should keep the dragged gain"
    );
    assert_eq!(
        AudioConfig::load_from(Some(store.clone())).gain(),
        dragged_gain,
        "releasing Output Gain should persist the dragged gain to the store"
    );

    // Drag Stereo Width down the same way: live before release,
    // persisted only on release, and Output Gain untouched (the
    // bottom slider is width, not gain).
    let sliders = slider_rects_top_to_bottom(&h);
    assert_eq!(sliders.len(), 2, "both Audio sliders should still render");
    assert!(!sliders[1].1, "the Stereo Width slider should stay enabled");
    let width_end = begin_slider_drag(&mut h, sliders[1].0, 0.5, 0.15);
    let mid_drag_width = h.state().audio_config.stereo_width();
    assert_ne!(
        mid_drag_width, initial_width,
        "dragging Stereo Width should move the live width before release"
    );
    assert!(
        mid_drag_width < initial_width,
        "dragging Stereo Width down should lower the live width below {initial_width}"
    );
    assert!(
        (nes_audio::MIN_STEREO_WIDTH..=nes_audio::MAX_STEREO_WIDTH).contains(&mid_drag_width),
        "the dragged width {mid_drag_width} should stay within the slider bounds"
    );
    assert_eq!(
        h.state().audio_config.gain(),
        dragged_gain,
        "dragging the bottom (width) slider must not move the Output Gain"
    );
    assert!(
        h.state().audio_config.stereo_enabled(),
        "the widener should stay on while its width drags"
    );
    let reloaded_mid_width = AudioConfig::load_from(Some(store.clone()));
    assert_eq!(
        reloaded_mid_width.stereo_width(),
        initial_width,
        "the width must not persist mid-drag, before the pointer is released"
    );
    assert_eq!(
        reloaded_mid_width.gain(),
        dragged_gain,
        "the gain persisted on its release should survive the width drag"
    );
    assert!(
        !h.state().audio.is_open(),
        "a width drag with no stream open must stay pure state"
    );

    end_slider_drag(&mut h, width_end);
    let dragged_width = h.state().audio_config.stereo_width();
    assert_eq!(
        dragged_width, mid_drag_width,
        "releasing at the hovered position should keep the dragged width"
    );
    let reloaded = AudioConfig::load_from(Some(store.clone()));
    assert_eq!(
        reloaded.stereo_width(),
        dragged_width,
        "releasing Stereo Width should persist the dragged width to the store"
    );
    assert!(
        reloaded.stereo_enabled(),
        "the persisted widener should stay enabled after the width drag"
    );
    assert_eq!(
        reloaded.gain(),
        dragged_gain,
        "the persisted gain should survive the width drag's save"
    );

    // Close and reopen: both dragged values are the shown state.
    click_by_label(&h, "Close window");
    h.run_steps(4);
    assert!(
        !h.state().audio_window_open,
        "the Audio window's title-bar close should close it"
    );
    open_audio_window(&mut h);
    assert_eq!(
        h.state().audio_config.gain(),
        dragged_gain,
        "the reopened window should keep the dragged gain"
    );
    assert_eq!(
        h.state().audio_config.stereo_width(),
        dragged_width,
        "the reopened window should keep the dragged width"
    );
    assert!(h.state().audio_config.stereo_enabled());
    let sliders = slider_rects_top_to_bottom(&h);
    assert_eq!(
        sliders.len(),
        2,
        "both Audio sliders should render on reopen"
    );
    assert!(
        !sliders[1].1,
        "the Stereo Width slider should render enabled on reopen"
    );
    for (index, expected) in [(0usize, dragged_gain), (1usize, dragged_width)] {
        let numeric = sliders[index]
            .2
            .expect("each Audio slider should expose its numeric value");
        assert!(
            (numeric - f64::from(expected)).abs() < 0.05,
            "the reopened slider {index} should show {expected} (numeric {numeric})"
        );
    }
    assert!(
        !h.state().audio.is_open(),
        "the drags must never have opened a stream"
    );

    click_by_label(&h, "Close window");
    h.run_steps(4);
    assert!(!h.state().audio_window_open);
    crate::test_support::cleanup(&store);
}

#[test]
fn apu_monitor_freeze_checkbox_toggles_and_closing_releases_it() {
    let mut h = harness();
    h.run();

    open_menu(&mut h, "Config");
    click_by_label_contains(&h, "APU Monitor...");
    h.run_steps(5);
    assert!(
        h.state().monitor.is_open(),
        "the APU Monitor window should open"
    );
    assert!(!h.state().monitor.is_frozen());
    assert_eq!(
        h.get_by_label_contains("Freeze").accesskit_node().toggled(),
        Some(egui::accesskit::Toggled::False)
    );

    click_by_label_contains(&h, "Freeze");
    h.run_steps(4);
    assert!(
        h.state().monitor.is_frozen(),
        "Freeze should hold the picture"
    );
    assert_eq!(
        h.get_by_label_contains("Freeze").accesskit_node().toggled(),
        Some(egui::accesskit::Toggled::True)
    );

    click_by_label_contains(&h, "Freeze");
    h.run_steps(4);
    assert!(
        !h.state().monitor.is_frozen(),
        "unchecking Freeze resumes updates"
    );

    click_by_label_contains(&h, "Freeze");
    h.run_steps(4);
    assert!(h.state().monitor.is_frozen());

    click_by_label(&h, "Close window");
    h.run_steps(4);
    assert!(
        !h.state().monitor.is_open(),
        "the title-bar close should close the monitor"
    );
    assert!(
        !h.state().monitor.is_frozen(),
        "closing the monitor releases a held freeze"
    );

    open_menu(&mut h, "Config");
    click_by_label_contains(&h, "APU Monitor...");
    h.run_steps(5);
    assert!(h.state().monitor.is_open());
    assert!(
        !h.state().monitor.is_frozen(),
        "a reopened monitor starts unfrozen"
    );
    assert_eq!(
        h.get_by_label_contains("Freeze").accesskit_node().toggled(),
        Some(egui::accesskit::Toggled::False)
    );

    click_by_label(&h, "Close window");
    h.run_steps(4);
    assert!(!h.state().monitor.is_open());
}

#[test]
fn gpu_window_lists_automatic_and_synthetic_adapters_and_shows_in_use() {
    let discrete = synthetic_adapter(
        "NVIDIA RTX 3070",
        egui_wgpu::wgpu::Backend::Vulkan,
        egui_wgpu::wgpu::DeviceType::DiscreteGpu,
        "0000:01:00.0",
    );
    let integrated = synthetic_adapter(
        "Intel UHD Graphics",
        egui_wgpu::wgpu::Backend::Vulkan,
        egui_wgpu::wgpu::DeviceType::IntegratedGpu,
        "",
    );
    let cpu = synthetic_adapter(
        "llvmpipe (LLVMpipe)",
        egui_wgpu::wgpu::Backend::Gl,
        egui_wgpu::wgpu::DeviceType::Cpu,
        "",
    );
    let mut h = harness_with_gpu(
        vec![discrete.clone(), integrated, cpu],
        Some(discrete),
        AdapterSelectionConfig::default(),
    );
    h.run();
    open_gpu_window(&mut h);

    assert!(
        h.state().gpu_window_open,
        "GPU... should open the GPU window"
    );
    // Automatic is the first row and starts selected; every synthetic
    // adapter then lists as name — backend — device type, with the PCI
    // bus ID shown where the adapter reports one. CPU adapters list
    // like any other. Exact row labels are the spec's format.
    assert_eq!(
        h.get_by_label("Automatic").accesskit_node().toggled(),
        Some(egui::accesskit::Toggled::True),
        "Automatic should be the selected row first"
    );
    for row in [
        "NVIDIA RTX 3070 \u{2014} Vulkan \u{2014} Discrete GPU \u{2014} 0000:01:00.0",
        "Intel UHD Graphics \u{2014} Vulkan \u{2014} Integrated GPU",
        "llvmpipe (LLVMpipe) \u{2014} Gl \u{2014} CPU",
    ] {
        assert!(
            h.query_by_label(row).is_some(),
            "the GPU window should list the row {row:?}"
        );
    }
    assert!(
        h.query_by_label_contains("Adapter in use now: NVIDIA RTX 3070")
            .is_some(),
        "the window should show the Adapter in use now"
    );
    assert!(
        h.query_by_label_contains("Restart required").is_none(),
        "Automatic resolving to the in-use Adapter needs no restart note"
    );
}

#[test]
fn gpu_window_selection_persists_immediately_and_restart_note_tracks_the_in_use_adapter() {
    let discrete = synthetic_adapter(
        "NVIDIA RTX 3070",
        egui_wgpu::wgpu::Backend::Vulkan,
        egui_wgpu::wgpu::DeviceType::DiscreteGpu,
        "0000:01:00.0",
    );
    let integrated = synthetic_adapter(
        "Intel UHD Graphics",
        egui_wgpu::wgpu::Backend::Vulkan,
        egui_wgpu::wgpu::DeviceType::IntegratedGpu,
        "",
    );
    let store = crate::config::test_support::temp_store("gpu_window_e2e");
    let config = AdapterSelectionConfig::load_from(Some(store.clone()));
    let mut h = harness_with_gpu(
        vec![discrete.clone(), integrated.clone()],
        Some(discrete.clone()),
        config,
    );
    h.run();
    open_gpu_window(&mut h);

    // Selecting another Adapter saves immediately (reload proves the
    // persisted text, not just in-memory state) and differs from the
    // Adapter in use, so the restart-required note appears.
    click_by_label_contains(&h, "Intel UHD Graphics");
    h.run_steps(4);
    assert_eq!(
        h.state().adapter_selection.selection(),
        &AdapterSelection::Explicit(integrated.clone()),
        "clicking a row should select that Adapter"
    );
    assert_eq!(
        AdapterSelectionConfig::load_from(Some(store.clone())).selection(),
        &AdapterSelection::Explicit(integrated),
        "the selection should persist immediately, with no Apply step"
    );
    assert!(
        h.query_by_label_contains("Restart required").is_some(),
        "a selection differing from the in-use Adapter should show the note"
    );

    // Selecting the Adapter in use needs no restart.
    click_by_label(
        &h,
        "NVIDIA RTX 3070 \u{2014} Vulkan \u{2014} Discrete GPU \u{2014} 0000:01:00.0",
    );
    h.run_steps(4);
    assert_eq!(
        h.state().adapter_selection.selection(),
        &AdapterSelection::Explicit(discrete.clone()),
        "clicking the in-use row should select it explicitly"
    );
    assert!(
        h.query_by_label_contains("Restart required").is_none(),
        "selecting the in-use Adapter should hide the note"
    );

    // Selecting Automatic clears the saved selection.
    click_by_label(&h, "Automatic");
    h.run_steps(4);
    assert_eq!(
        h.state().adapter_selection.selection(),
        &AdapterSelection::Automatic,
        "clicking Automatic should clear the selection"
    );
    assert_eq!(
        AdapterSelectionConfig::load_from(Some(store.clone())).selection(),
        &AdapterSelection::Automatic,
        "Automatic should persist as a cleared selection"
    );
    assert!(
        h.query_by_label_contains("Restart required").is_none(),
        "Automatic resolving to the in-use Adapter should hide the note"
    );
    crate::config::test_support::cleanup(&store);
}

#[test]
fn gpu_window_with_no_adapters_shows_only_automatic() {
    // The default fixture has no render state: no enumerated adapters
    // and no Adapter in use.
    let mut h = harness();
    h.run();
    open_gpu_window(&mut h);

    assert!(
        h.state().gpu_window_open,
        "GPU... should open the GPU window"
    );
    assert_eq!(
        h.get_by_label("Automatic").accesskit_node().toggled(),
        Some(egui::accesskit::Toggled::True),
        "Automatic should be the only, selected row"
    );
    assert!(
        h.query_by_label_contains("Adapter in use now: not available")
            .is_some(),
        "with no render state the in-use line should say so"
    );
    assert!(
        h.query_by_label_contains("Restart required").is_none(),
        "Automatic with nothing in use needs no restart note"
    );
}

#[test]
fn opening_the_gpu_window_does_not_pause_emulation() {
    let mut h = harness();
    h.run();
    open_gpu_window(&mut h);

    assert!(
        h.state().gpu_window_open,
        "the GPU window should be open for this check"
    );
    assert!(
        !h.state().config.is_open(),
        "the GPU window must not open a pausing modal config window"
    );
    assert!(
        !h.state().load.is_paused(),
        "opening the GPU window must not pause emulation"
    );
}

/// Whether Pad Port A's A button is held on the running machine,
/// strobed the way `tests.rs::a_button_held` reads it.
fn port_a_held(app: &mut NesGuiApp) -> bool {
    let LoadState::Running { machine, .. } = &mut app.load else {
        panic!("expected a running machine");
    };
    let clock = SystemClock::default();
    machine.mcu_mut().write(0x4016, 1, clock);
    let held = machine.mcu().peek(0x4016) & 0x01 == 0x01;
    machine.mcu_mut().write(0x4016, 0, clock);
    held
}

/// The raw `$4017` byte the way a game would read Port 2: bit 0 is Pad
/// Port B's A button and bits 3/4 are the Zapper's light-sense/trigger
/// bits (ORed together by the core). Strobed like [`port_a_held`]: a
/// `$4016` write strobes both controllers (`$4017` writes belong to the
/// APU frame counter), so only the peek at `$4017` differs.
fn port2_bits(app: &mut NesGuiApp) -> u8 {
    let LoadState::Running { machine, .. } = &mut app.load else {
        panic!("expected a running machine");
    };
    let clock = SystemClock::default();
    machine.mcu_mut().write(0x4016, 1, clock);
    let bits = machine.mcu().peek(0x4017);
    machine.mcu_mut().write(0x4016, 0, clock);
    bits
}

/// Whether Pad Port B's B button is currently held, read the way a
/// game reads it: strobe, latch on the falling edge, then serial
/// reads past A (bit 0) to B (bit 1). The `peek` byte `port2_bits`
/// reads only ever exposes the current serial bit, so it cannot
/// observe this button.
fn port2_button_b_held(app: &mut NesGuiApp) -> bool {
    let LoadState::Running { machine, .. } = &mut app.load else {
        panic!("expected a running machine");
    };
    let clock = SystemClock::default();
    machine.mcu_mut().write(0x4016, 1, clock);
    machine.mcu_mut().write(0x4016, 0, clock);
    let _a = machine.mcu_mut().read(0x4017) & 0x01;
    // A separating bus cycle: contiguous reads re-drive the same
    // shift stage instead of advancing (see nes_core's /OE tests).
    machine.mcu_mut().write_zero_page(0x10, 0, clock);
    let held = machine.mcu_mut().read(0x4017) & 0x01 == 0x01;
    machine.mcu_mut().write(0x4016, 0, clock);
    held
}

/// Make the backdrop white so the Zapper aperture senses light
/// anywhere on the picture (the synthetic ROM otherwise renders the
/// default black backdrop).
fn brighten_backdrop(app: &mut NesGuiApp) {
    let LoadState::Running { machine, .. } = &mut app.load else {
        panic!("expected a running machine");
    };
    let clock = SystemClock::default();
    // A $2002 read resets the $2005/$2006 write toggle, which a hard
    // reset can leave set (its scroll reset counts as a first
    // write); without the sync the address below lands off-palette.
    machine.mcu_mut().read(0x2002);
    machine.mcu_mut().write(0x2006, 0x3f, clock);
    machine.mcu_mut().write(0x2006, 0x00, clock);
    machine.mcu_mut().write(0x2007, 0x30, clock);
}

/// Whether the Zapper senses light at `$4017` at any beam position
/// over the next two frames of direct machine ticks. The pacer is
/// frozen by the caller, so app passes cannot step; direct ticks
/// advance only the beam, polling the real `$4017` peek the way a
/// game would.
fn zapper_senses_light(app: &mut NesGuiApp) -> bool {
    let LoadState::Running { machine, .. } = &mut app.load else {
        panic!("expected a running machine");
    };
    for tick in 0..60_000u32 {
        machine.tick();
        if tick % 61 == 0 && machine.mcu().peek(0x4017) & 0x08 == 0 {
            return true;
        }
    }
    false
}

fn harness_cursor_icon(h: &Harness) -> egui::CursorIcon {
    h.output().platform_output.cursor_icon
}

/// The Zapper cursor the last pass requested (ADR 0064): the custom OS
/// cursor bitmap, if any. The harness pins `pixels_per_point` at 1.0,
/// so a shown Zapper cursor is the 32x32 logical canvas with its
/// hotspot at the exact center.
fn harness_cursor_image(h: &Harness) -> Option<egui::CustomCursorImage> {
    h.output().platform_output.cursor_image.clone()
}

fn assert_zapper_cursor_shown(h: &Harness) {
    let image = harness_cursor_image(h).expect("the Zapper cursor image is requested");
    assert_eq!(
        image.size,
        [32, 32],
        "32 logical points at 1.0 pixels-per-point"
    );
    assert_eq!(image.hotspot, [16, 16], "hotspot at the exact center");
    assert_eq!(image.rgba.len(), 32 * 32 * 4);
}

fn assert_no_zapper_cursor(h: &Harness) {
    assert!(
        harness_cursor_image(h).is_none(),
        "no Zapper cursor image is requested"
    );
}

/// A press-only keyboard event (the GPU-input test's shape):
/// `key_press` queues press+release together, which proves nothing
/// about a held button.
fn key_event(key: egui::Key, pressed: bool) -> egui::Event {
    egui::Event::Key {
        key,
        physical_key: None,
        pressed,
        repeat: false,
        modifiers: egui::Modifiers::NONE,
    }
}

#[test]
fn controller_input_reaches_the_machine_while_the_gpu_window_is_open() {
    // The ROM-less harness cannot observe pad state, so this loads
    // a synthetic ROM and drives a real keyboard press through the
    // production routing path (events -> `HeldKeys::route` ->
    // `forward_pad_edges` -> machine), not only the open/pause flags.
    let mut h = harness();
    let mut image = vec![0x4e, 0x45, 0x53, 0x1a, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0];
    image.extend(std::iter::repeat_n(0u8, 16 * 1024));
    let ines = INesFile::new(image).expect("minimal test ROM is valid");
    h.state_mut().load = LoadState::empty().with_load_input(
        LoadInput::Chosen {
            file_name: "game.nes".to_owned(),
            rom_path: None,
            rom: Ok(ines),
        },
        crate::audio::DEFAULT_SAMPLE_RATE,
        || {
            egui::Context::default().load_texture(
                "test",
                egui::ColorImage::filled([1, 1], egui::Color32::BLACK),
                egui::TextureOptions::NEAREST,
            )
        },
    );
    // Home View is open from construction and pauses a running
    // machine while shown; this test drives the machine directly.
    h.state_mut().home = None;
    open_gpu_window(&mut h);
    assert!(h.state().gpu_window_open, "the GPU window should be open");
    assert!(
        !h.state().config.is_open(),
        "the GPU window must not open a pausing modal config window"
    );
    assert!(
        !h.state().load.is_paused(),
        "opening the GPU window must not pause emulation"
    );

    // Press-only (no release yet): `key_press` queues press+release
    // together, which would end unheld. Z is the default Pad Port A
    // Button A binding.
    h.event(egui::Event::Key {
        key: egui::Key::Z,
        physical_key: None,
        pressed: true,
        repeat: false,
        modifiers: egui::Modifiers::NONE,
    });
    // A/B edges are emitted by the Turbo resolver per emulated
    // frame, and the pacer is wall-clock: headless steps run in
    // microseconds, so no frame comes due on its own. Re-arming the
    // pacer makes the next pass step deterministically (no sleeps).
    h.state_mut().pacer = FramePacer::new(std::time::Instant::now());
    h.run_steps(1);
    assert!(
        h.state().held_keys.any_held(),
        "the keyboard hold should route while the GPU window is open"
    );
    assert!(
        port_a_held(h.state_mut()),
        "Button A should reach the machine while the GPU window is open"
    );

    h.event(egui::Event::Key {
        key: egui::Key::Z,
        physical_key: None,
        pressed: false,
        repeat: false,
        modifiers: egui::Modifiers::NONE,
    });
    h.state_mut().pacer = FramePacer::new(std::time::Instant::now());
    h.run_steps(1);
    assert!(
        !h.state().held_keys.any_held(),
        "release should clear the hold"
    );
    assert!(
        !port_a_held(h.state_mut()),
        "release should reach the machine while the GPU window is open"
    );
}

/// Leave Home View directly and settle: with nothing loaded there
/// is no Back button to click, so at-rest tests clear the view
/// state instead.
fn leave_home_view(h: &mut Harness) {
    h.state_mut().home = None;
    h.run_steps(2);
}

/// Inject a synthetic running ROM the way the GPU-window input test
/// does, so Home View pause semantics can be driven through widgets.
fn load_synthetic_rom(h: &mut Harness) {
    let mut image = vec![0x4e, 0x45, 0x53, 0x1a, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0];
    image.extend(std::iter::repeat_n(0u8, 16 * 1024));
    let ines = INesFile::new(image).expect("minimal test ROM is valid");
    h.state_mut().load = LoadState::empty().with_load_input(
        LoadInput::Chosen {
            file_name: "game.nes".to_owned(),
            rom_path: None,
            rom: Ok(ines),
        },
        crate::audio::DEFAULT_SAMPLE_RATE,
        || {
            egui::Context::default().load_texture(
                "test",
                egui::ColorImage::filled([1, 1], egui::Color32::BLACK),
                egui::TextureOptions::NEAREST,
            )
        },
    );
}

/// A harness with the synthetic ROM loaded and Home View left via
/// its Back button, so the running machine is unpaused and no Home
/// tile shadows the menu queries below.
fn loaded_machine_harness() -> Harness {
    let mut h = harness();
    load_synthetic_rom(&mut h);
    h.run_steps(2);
    click_by_label(&h, "Back");
    h.run_steps(2);
    assert!(h.state().home.is_none(), "Back leaves Home View");
    assert!(
        matches!(h.state().load, LoadState::Running { .. }),
        "the synthetic ROM loaded"
    );
    assert!(
        !h.state().load.is_paused(),
        "leaving Home View resumes the pause it caused"
    );
    h
}

/// Step the loaded machine `frames` frames directly (setup only,
/// as the Continue/Replay donor does) so its clock, frame count
/// and Rewind Buffer have observable contents before a menu click.
/// A paused machine refuses, so callers advance only while running.
fn advance_loaded_machine(h: &mut Harness, frames: usize) {
    let mut monitor = ApuMonitor::new();
    let app = h.state_mut();
    assert!(
        matches!(app.load, LoadState::Running { .. }),
        "expected a running machine"
    );
    for _ in 0..frames {
        app.load
            .step_frame_with_capture(None, &mut monitor, 1.0, true);
    }
}

/// Make the next real harness pass step exactly one emulated frame
/// (the GPU-input test's pacer re-arm): no sleeps, no wall-clock
/// luck. While paused the pass steps nothing.
fn step_one_frame_through_app(h: &mut Harness) {
    h.state_mut().pacer = FramePacer::new(std::time::Instant::now());
    h.run_steps(1);
}

/// Arm the pacer far in the future so no harness pass steps a frame:
/// captures taken before a menu click then compare exactly across
/// it, instead of racing the wall-clock frame deadline.
fn freeze_pacer(h: &mut Harness) {
    h.state_mut().pacer =
        FramePacer::new(std::time::Instant::now() + std::time::Duration::from_secs(3600));
}

fn harness_machine_frame_no(state: &LoadState) -> usize {
    match state {
        LoadState::Running { machine, .. } => machine.frame_no(),
        LoadState::Empty { .. } => panic!("expected a running machine"),
    }
}

/// Entries currently in the loaded machine's Rewind Buffer
/// (`RewindBuffer::len` is test-only, like the preview accessors).
fn harness_rewind_entries(state: &LoadState) -> usize {
    match state {
        LoadState::Running { rewind, .. } => rewind.len(),
        LoadState::Empty { .. } => panic!("expected a running machine"),
    }
}

/// Fill the Rewind Buffer deterministically, then enter Rewind Mode
/// with a real Backspace press (its default modal binding in the
/// fixture's loaded configs). Setup steps the machine directly (as
/// [`advance_loaded_machine`] does); the entry itself is keyboard
/// driven. Returns the newest entry's frame number, which the
/// callers derive every other expected frame from: how many frames
/// the harness startup passes stepped before the fill is a pacer
/// detail, while the capture cadence (one entry every 12 frames)
/// and the one-second step (5 entries) are the contract.
///
/// The pacer is frozen before the press so no pass can step the
/// machine between the fill and the entry, and the press is
/// settled with `run_steps`: a modal pass never settles with
/// `run()` (see the module hazards).
fn fill_buffer_and_enter_rewind_with_keyboard(h: &mut Harness) -> u64 {
    assert_eq!(
        h.state().rewind_config.key_binding(RewindCommand::Rewind),
        Some(egui::Key::Backspace),
        "the fixture pins Rewind to its default Backspace"
    );
    assert_eq!(
        h.state().rewind_config.key_binding(RewindCommand::Commit),
        Some(egui::Key::Enter),
        "the fixture pins Commit to its default Enter"
    );
    assert_eq!(
        h.state().rewind_config.key_binding(RewindCommand::Cancel),
        Some(egui::Key::Escape),
        "the fixture pins Cancel to its default Escape"
    );
    // Advance to the next capture boundary, then 108 more frames:
    // nine further entries, ten in all, the newest sitting exactly
    // on a boundary the live machine has reached.
    let start = harness_machine_frame_no(&h.state().load) as u64;
    let mut to_boundary = (12 - start % 12) % 12;
    if to_boundary == 0 {
        to_boundary = 12;
    }
    advance_loaded_machine(h, (to_boundary + 108) as usize);
    let newest = harness_machine_frame_no(&h.state().load) as u64;
    assert_eq!(newest % 12, 0, "the fill ends on a capture boundary");
    assert_eq!(
        harness_rewind_entries(&h.state().load),
        10,
        "108 frames past the boundary fill ten entries"
    );
    freeze_pacer(h);

    h.key_press(egui::Key::Backspace);
    h.run_steps(3);
    assert!(
        h.state().load.rewind_active(),
        "Backspace should enter Rewind Mode"
    );
    assert!(
        !h.state().load.is_paused(),
        "Rewind Mode is not a user Pause"
    );
    assert_eq!(
        h.state().load.rewind_preview_frame(),
        Some(newest),
        "entry previews the newest entry"
    );
    assert_eq!(
        h.state().load.rewind_offset_seconds(),
        Some(0.0),
        "entry has stepped nowhere yet"
    );
    assert_eq!(
        h.state().load.rewind_timeline_position(),
        Some(1.0),
        "the cursor starts at the newest end of the timeline"
    );
    assert_eq!(
        h.state().load.rewind_overlay_text().as_deref(),
        Some("Rewind 0.0s   A Resume   B Cancel"),
        "the entry overlay should announce the mode"
    );
    assert_eq!(
        harness_machine_frame_no(&h.state().load) as u64,
        newest,
        "entering previews without touching the machine"
    );
    newest
}

/// One RAM byte of the loaded machine, read the way `port_a_held`
/// strobes the pads. The reset tests poke a sentinel byte so a
/// hard reset (power cycle) clearing it and a soft reset (RESET
/// button) preserving it are both observable.
fn loaded_machine_ram_byte(app: &NesGuiApp, address: u16) -> u8 {
    match &app.load {
        LoadState::Running { machine, .. } => machine.mcu().peek(address),
        LoadState::Empty { .. } => panic!("expected a running machine"),
    }
}

/// Seed two mixed samples of monitor history. The ring only
/// records while the monitor is open, and closing the monitor
/// clears the ring again, so it stays open (its window draws but
/// the menu bar above it stays reachable, as in
/// `apu_monitor_window_opens_and_closes_via_title_bar_close`).
fn seed_monitor_history(h: &mut Harness) {
    let monitor = &mut h.state_mut().monitor;
    monitor.set_open(true);
    monitor.push_mixed(&[0.25, -0.25]);
}

fn poke_loaded_machine_ram(app: &mut NesGuiApp, address: u16, value: u8) {
    match &mut app.load {
        LoadState::Running { machine, .. } => {
            machine
                .mcu_mut()
                .write(address, value, SystemClock::default());
        }
        LoadState::Empty { .. } => panic!("expected a running machine"),
    }
}

#[test]
fn control_pause_and_resume_items_pause_and_resume_the_loaded_machine() {
    let mut h = loaded_machine_harness();
    advance_loaded_machine(&mut h, 2);
    assert!(
        harness_machine_clock(&h.state().load) > 0,
        "setup must advance the machine clock"
    );
    // The app pass itself steps while running (pacer-armed, so
    // exactly one frame): the later frozen clock is meaningful.
    step_one_frame_through_app(&mut h);
    let clock_before_pause = harness_machine_clock(&h.state().load);
    assert!(
        clock_before_pause > 0,
        "a pacer-armed pass steps a frame while running"
    );

    open_menu(&mut h, "Control");
    assert!(
        !h.get_by_label_contains("Pause")
            .accesskit_node()
            .is_disabled(),
        "Pause should be enabled with a machine running"
    );
    assert!(
        h.query_by_label_contains("Resume").is_none(),
        "a running machine offers Pause, not Resume"
    );
    // Hard/Soft Reset gate on Running alone: enabled here, and
    // (asserted below) still enabled while paused.
    for label in ["Hard Reset", "Soft Reset"] {
        assert!(
            !h.get_by_label_contains(label)
                .accesskit_node()
                .is_disabled(),
            "{label} should be enabled with a machine running"
        );
    }

    click_by_label_contains(&h, "Pause");
    h.run_steps(3);
    assert!(
        h.state().load.is_paused(),
        "clicking Pause should pause the machine"
    );
    assert_eq!(
        h.state().load.status_text(),
        "Paused",
        "the status line should show the pause"
    );

    // A pacer-armed pass steps nothing while paused.
    step_one_frame_through_app(&mut h);
    h.run_steps(1);
    assert_eq!(
        harness_machine_clock(&h.state().load),
        clock_before_pause,
        "the paused machine must not step"
    );

    // The item flips to Resume (and stays enabled, so it can
    // resume); the resets stay enabled because the machine is
    // still in the Running slot.
    open_menu(&mut h, "Control");
    assert!(
        !h.get_by_label_contains("Resume")
            .accesskit_node()
            .is_disabled(),
        "Resume should be enabled while paused"
    );
    for label in ["Hard Reset", "Soft Reset"] {
        assert!(
            !h.get_by_label_contains(label)
                .accesskit_node()
                .is_disabled(),
            "{label} should stay enabled while paused (still Running)"
        );
    }

    click_by_label_contains(&h, "Resume");
    h.run_steps(3);
    assert!(
        !h.state().load.is_paused(),
        "clicking Resume should resume the machine"
    );
    assert_eq!(
        h.state().load.status_text(),
        "Loaded: game.nes",
        "the status line should show the running machine again"
    );

    step_one_frame_through_app(&mut h);
    assert!(
        harness_machine_clock(&h.state().load) > clock_before_pause,
        "the resumed machine steps again"
    );

    open_menu(&mut h, "Control");
    assert!(
        h.query_by_label_contains("Pause").is_some(),
        "the item flips back to Pause after resuming"
    );
    assert!(
        h.query_by_label_contains("Resume").is_none(),
        "a resumed machine no longer offers Resume"
    );
}

#[test]
fn hard_reset_item_restarts_the_loaded_machine_through_the_menu() {
    let mut h = loaded_machine_harness();
    advance_loaded_machine(&mut h, 24);
    poke_loaded_machine_ram(h.state_mut(), 0x0042, 0xAB);
    seed_monitor_history(&mut h);
    assert_eq!(
        loaded_machine_ram_byte(h.state(), 0x0042),
        0xAB,
        "setup must dirty RAM so the power cycle is observable"
    );
    assert!(
        harness_machine_clock(&h.state().load) > 0
            && harness_machine_frame_no(&h.state().load) >= 24,
        "setup must advance the clock and frame count"
    );
    assert!(
        h.state().monitor.mixed().len() > 0,
        "setup must seed the monitor history"
    );
    // Freeze the pacer so the click pass cannot step a catch-up
    // frame: the post-reset clock/frame assertions stay exact.
    freeze_pacer(&mut h);

    open_menu(&mut h, "Control");
    assert!(
        !h.get_by_label_contains("Hard Reset")
            .accesskit_node()
            .is_disabled(),
        "Hard Reset should be enabled with a machine running"
    );
    click_by_label_contains(&h, "Hard Reset");
    h.run_steps(3);

    assert_eq!(
        harness_machine_clock(&h.state().load),
        0,
        "Hard Reset (power cycle) restarts the bus clock"
    );
    assert_eq!(
        harness_machine_frame_no(&h.state().load),
        0,
        "Hard Reset restarts the frame count"
    );
    assert_eq!(
        loaded_machine_ram_byte(h.state(), 0x0042),
        0,
        "Hard Reset clears RAM"
    );
    assert_eq!(
        h.state().monitor.mixed().len(),
        0,
        "Hard Reset clears the monitor history"
    );
    assert_eq!(
        h.state().load.status_text(),
        "Loaded: game.nes",
        "the machine is running again after the power cycle"
    );

    // Clicked while paused it also clears the pause. The reset
    // pass re-arms pacing and steps a catch-up frame, so frame
    // assertions are inequalities here; RAM and pause are exact.
    advance_loaded_machine(&mut h, 24);
    poke_loaded_machine_ram(h.state_mut(), 0x0042, 0xAB);
    let clock_before = harness_machine_clock(&h.state().load);
    let frames_before = harness_machine_frame_no(&h.state().load);
    assert!(clock_before > 0 && frames_before >= 24, "setup re-advanced");
    open_menu(&mut h, "Control");
    click_by_label_contains(&h, "Pause");
    h.run_steps(3);
    assert!(h.state().load.is_paused(), "setup paused via the menu");

    open_menu(&mut h, "Control");
    assert!(
        !h.get_by_label_contains("Hard Reset")
            .accesskit_node()
            .is_disabled(),
        "Hard Reset stays enabled while paused"
    );
    click_by_label_contains(&h, "Hard Reset");
    h.run_steps(3);
    assert!(
        !h.state().load.is_paused(),
        "a Hard Reset clicked while paused clears the pause"
    );
    assert_eq!(
        loaded_machine_ram_byte(h.state(), 0x0042),
        0,
        "the power cycle still clears RAM from paused"
    );
    assert!(
        harness_machine_frame_no(&h.state().load) < frames_before,
        "the frame count restarted from paused (catch-up frames aside)"
    );
    assert!(
        harness_machine_clock(&h.state().load) < clock_before,
        "the clock restarted from paused (catch-up frames aside)"
    );
}

#[test]
fn soft_reset_item_resets_the_loaded_machine_without_power_cycling() {
    let mut h = loaded_machine_harness();
    advance_loaded_machine(&mut h, 24);
    poke_loaded_machine_ram(h.state_mut(), 0x0042, 0xAB);
    seed_monitor_history(&mut h);
    let monitor_before = h.state().monitor.mixed().len();
    assert!(monitor_before > 0, "setup must seed the monitor history");
    freeze_pacer(&mut h);
    let clock_before = harness_machine_clock(&h.state().load);
    let frames_before = harness_machine_frame_no(&h.state().load);
    assert!(
        clock_before > 0 && frames_before >= 24,
        "setup must advance the clock and frame count"
    );

    open_menu(&mut h, "Control");
    assert!(
        !h.get_by_label_contains("Soft Reset")
            .accesskit_node()
            .is_disabled(),
        "Soft Reset should be enabled with a machine running"
    );
    click_by_label_contains(&h, "Soft Reset");
    h.run_steps(3);

    // A soft reset is the front-panel RESET button: the session
    // runs again, but clock, frame count, RAM and monitor history
    // all survive — exactly what a mis-wired Hard Reset would wipe.
    assert_eq!(
        harness_machine_clock(&h.state().load),
        clock_before,
        "Soft Reset keeps the bus clock running"
    );
    assert_eq!(
        harness_machine_frame_no(&h.state().load),
        frames_before,
        "Soft Reset keeps the PPU running mid-frame"
    );
    assert_eq!(
        loaded_machine_ram_byte(h.state(), 0x0042),
        0xAB,
        "Soft Reset preserves RAM"
    );
    assert_eq!(
        h.state().monitor.mixed().len(),
        monitor_before,
        "Soft Reset keeps the monitor history"
    );
    assert_eq!(
        h.state().load.status_text(),
        "Loaded: game.nes",
        "the machine is running after the soft reset"
    );

    // Clicked while paused it clears the pause without wiping the
    // machine (frame/clock inequalities: the reset pass steps a
    // catch-up frame once pacing re-arms).
    open_menu(&mut h, "Control");
    click_by_label_contains(&h, "Pause");
    h.run_steps(3);
    assert!(h.state().load.is_paused(), "setup paused via the menu");
    let clock_before = harness_machine_clock(&h.state().load);
    let frames_before = harness_machine_frame_no(&h.state().load);

    open_menu(&mut h, "Control");
    assert!(
        !h.get_by_label_contains("Soft Reset")
            .accesskit_node()
            .is_disabled(),
        "Soft Reset stays enabled while paused"
    );
    click_by_label_contains(&h, "Soft Reset");
    h.run_steps(3);
    assert!(
        !h.state().load.is_paused(),
        "a Soft Reset clicked while paused clears the pause"
    );
    assert_eq!(
        loaded_machine_ram_byte(h.state(), 0x0042),
        0xAB,
        "Soft Reset from paused still preserves RAM"
    );
    assert!(
        harness_machine_frame_no(&h.state().load) >= frames_before,
        "Soft Reset from paused keeps the frame count (catch-up aside)"
    );
    assert!(
        harness_machine_clock(&h.state().load) >= clock_before,
        "Soft Reset from paused keeps the clock (catch-up aside)"
    );
}

#[test]
fn file_save_and_load_state_items_gate_on_the_loaded_machine_without_dialogs() {
    // Neither item is ever clicked in any phase below: each click
    // opens a native `rfd` dialog. Only the enabled/disabled
    // rendering of the real File menu items is asserted, in each
    // `LoadState` the gate distinguishes. (The no-ROM phase —
    // Save disabled, Load State enabled — is covered by
    // `file_menu_items_are_present_and_gated_without_a_rom`.)
    let mut h = loaded_machine_harness();
    // Fill the Rewind Buffer now for the final phase.
    advance_loaded_machine(&mut h, 24);
    freeze_pacer(&mut h);

    // Running, unpaused: both items enabled.
    open_menu(&mut h, "File");
    for label in ["Save State", "Load State"] {
        assert!(
            !h.get_by_label_contains(label)
                .accesskit_node()
                .is_disabled(),
            "{label} should be enabled with a machine running"
        );
    }
    assert!(
        matches!(h.state().load, LoadState::Running { .. }),
        "asserting the gate must not disturb the machine"
    );
    assert_eq!(
        h.state().load.status_text(),
        "Loaded: game.nes",
        "asserting the gate opens no dialog and changes nothing"
    );

    // Paused (via the real Control item): a paused machine is
    // still Running, so both items stay enabled.
    open_menu(&mut h, "Control");
    click_by_label_contains(&h, "Pause");
    h.run_steps(3);
    assert!(h.state().load.is_paused(), "setup paused via the menu");
    open_menu(&mut h, "File");
    for label in ["Save State", "Load State"] {
        assert!(
            !h.get_by_label_contains(label)
                .accesskit_node()
                .is_disabled(),
            "{label} should stay enabled while paused"
        );
    }

    // Resume so Rewind Mode can be entered (one freeze at a time).
    open_menu(&mut h, "Control");
    click_by_label_contains(&h, "Resume");
    h.run_steps(3);
    assert!(!h.state().load.is_paused(), "setup resumed via the menu");
    assert!(
        h.state_mut().load.enter_rewind(),
        "setup: enter Rewind Mode over the buffered frames"
    );
    h.run_steps(2);
    assert!(
        h.state().load.rewind_active(),
        "setup: Rewind Mode is active"
    );

    // Rewinding: both items disabled — the session gate's only
    // closed state. The Control items show the same split: Pause
    // cannot engage over Rewind Mode, but the resets still gate
    // on Running alone and stay enabled. Menus open by direct
    // title clicks here: `open_menu`'s Escape is Rewind Mode's
    // Cancel key and would leave the mode before the assertions.
    click_by_label_contains(&h, "File");
    h.run_steps(3);
    assert!(
        h.state().load.rewind_active(),
        "opening File must not leave Rewind Mode"
    );
    for label in ["Save State", "Load State"] {
        assert!(
            h.get_by_label_contains(label)
                .accesskit_node()
                .is_disabled(),
            "{label} must stay disabled during Rewind Mode"
        );
    }
    // A second title click while File is open only closes it, so
    // click Control twice (no Escape, same reason as above).
    click_by_label_contains(&h, "Control");
    h.run_steps(2);
    click_by_label_contains(&h, "Control");
    h.run_steps(3);
    assert!(
        h.state().load.rewind_active(),
        "switching to Control must not leave Rewind Mode"
    );
    assert!(
        h.get_by_label_contains("Pause")
            .accesskit_node()
            .is_disabled(),
        "Pause must stay disabled during Rewind Mode"
    );
    for label in ["Hard Reset", "Soft Reset"] {
        assert!(
            !h.get_by_label_contains(label)
                .accesskit_node()
                .is_disabled(),
            "{label} should stay enabled during Rewind Mode (still Running)"
        );
    }
}

#[test]
fn home_view_is_open_at_startup_with_only_the_recent_games_grid() {
    let mut h = harness();
    h.run();
    assert!(h.state().home.is_some(), "Home View greets a fresh app");
    assert!(
        h.query_by_label_contains("Back").is_none(),
        "Home View hides Back while no ROM is loaded"
    );
    assert!(
        h.query_by_label_contains("No games played yet").is_some(),
        "the empty Recent Games grid explains itself"
    );
    // The Recent Save States tab is deleted (#412): no tab strip and
    // no save surface exists for a pre-existing registry file to
    // resurrect.
    assert!(
        h.query_by_label_contains("Recent Save States").is_none(),
        "no Recent Save States surface exists"
    );
    assert!(
        h.query_by_label_contains("No recent save states").is_none(),
        "no Recent Save States empty state exists"
    );
}

#[test]
fn file_menu_home_entry_opens_home_view() {
    let mut h = harness();
    h.run_steps(2);
    // Back exists only with a ROM loaded, so inject one to leave
    // Home View through it before reopening from the File menu.
    load_synthetic_rom(&mut h);
    h.run_steps(2);
    click_by_label(&h, "Back");
    h.run_steps(2);
    assert!(h.state().home.is_none(), "Back leaves Home View");
    open_menu(&mut h, "File");
    click_by_label_contains(&h, "Home");
    h.run_steps(3);
    assert!(h.state().home.is_some(), "File > Home opens Home View");
}
#[test]
fn home_view_pauses_a_running_game_and_back_resumes_it() {
    let mut h = harness();
    load_synthetic_rom(&mut h);
    // The synthetic load bypasses the app load path (which would
    // close Home View), so enter Home View over the running machine
    // through the real seam: reopening is what pauses it.
    h.state_mut().home = None;
    h.state_mut().open_home();
    h.run_steps(2);
    assert!(
        h.state().load.is_paused(),
        "a running machine is paused while Home View is shown"
    );
    click_by_label(&h, "Back");
    h.run_steps(2);
    assert!(h.state().home.is_none());
    assert!(
        !h.state().load.is_paused(),
        "Back resumes the pause Home View caused"
    );
}

#[test]
fn clicking_a_recent_game_tile_loads_it_and_leaves_home_view() {
    let dir = std::env::temp_dir().join(format!("nes_gui_home_{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let rom_path = dir.join("home_game.nes");
    let mut image = vec![0x4e, 0x45, 0x53, 0x1a, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0];
    image.extend(std::iter::repeat_n(0u8, 16 * 1024));
    std::fs::write(&rom_path, &image).unwrap();
    let mut configs = loaded_configs_for_test();
    configs.home_library.record(&rom_path);
    let mut h = build_harness_with_configs(configs, egui::Vec2::new(1200.0, 900.0), true);
    h.run_steps(2);
    // The ROM name is plain text: clicking it loads nothing.
    click_by_label(&h, "home_game.nes");
    h.run_steps(3);
    assert!(
        h.state().home.is_some(),
        "clicking the ROM name leaves Home View open"
    );
    assert!(
        !matches!(h.state().load, LoadState::Running { .. }),
        "clicking the ROM name loads nothing"
    );
    // The thumbnail is the tile's primary-action target.
    h.get_by_role(egui::accesskit::Role::Image).click();
    h.run_steps(3);
    assert!(
        matches!(h.state().load, LoadState::Running { .. }),
        "clicking the thumbnail loads its ROM"
    );
    assert!(h.state().home.is_none(), "loading leaves Home View");
    std::fs::remove_dir_all(&dir).ok();
}

#[test]
fn clicking_a_file_recent_roms_entry_loads_it_and_updates_the_recent_list() {
    // The File > Recent ROMs counterpart to the Home tile click
    // above: same temp-ROM shape, but driven through the real File
    // menu and its Recent ROMs submenu. Every store the click can
    // touch (recent list, thumbs, autosaves) is rooted in this temp
    // dir via the Home Library's one config root, never the real user settings
    // path, and the remaining loaded configs save nowhere.
    let dir = std::env::temp_dir().join(format!(
        "nes_gui_file_recent_clickthrough_{}",
        std::process::id()
    ));
    let _ = std::fs::remove_dir_all(&dir);
    std::fs::create_dir_all(&dir).unwrap();
    let make_image = || {
        let mut image = vec![0x4e, 0x45, 0x53, 0x1a, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0];
        image.extend(std::iter::repeat_n(0u8, 16 * 1024));
        image
    };
    let game_file = dir.join("game.nes");
    let other_file = dir.join("other.nes");
    std::fs::write(&game_file, make_image()).unwrap();
    std::fs::write(&other_file, make_image()).unwrap();
    let rom_path = std::fs::canonicalize(&game_file).unwrap();
    let other_path = std::fs::canonicalize(&other_file).unwrap();
    let store = dir.join("recent_roms.txt");
    let mut configs = loaded_configs_for_test();
    configs.home_library = HomeLibrary::at_config_root(Some(dir.clone()));
    // The clicked game starts behind `other`, so a successful click
    // must visibly move it to the front (and restamp it), not merely
    // leave the list it was already heading.
    configs.home_library.record_at(&rom_path, Some(60));
    configs.home_library.record_at(&other_path, Some(50));
    assert_eq!(
        configs.home_library.entries()[1].path,
        rom_path,
        "the fixture lists the game second, behind the other entry"
    );
    // Glyph-tolerant harness: the non-empty Home grid renders the
    // tile corner-remove glyph (see the module doc).
    let mut h = build_harness_with_configs(configs, egui::Vec2::new(1200.0, 900.0), true);
    h.run_steps(2);
    assert!(
        !matches!(h.state().load, LoadState::Running { .. }),
        "nothing is loaded before the click"
    );
    // Leave Home View so its tiles cannot shadow the File menu
    // queries below (no Back with nothing loaded, as elsewhere).
    leave_home_view(&mut h);

    open_menu(&mut h, "File");
    assert!(
        h.query_by_label_contains("Recent ROMs").is_some(),
        "the File menu should show the Recent ROMs submenu title"
    );
    assert!(
        h.query_by_label("game.nes").is_none(),
        "the recent entries stay hidden until the submenu opens"
    );
    click_by_label_contains(&h, "Recent ROMs");
    h.run_steps(3);
    for label in ["game.nes", "other.nes", "Clear Recent"] {
        assert!(
            h.query_by_label(label).is_some(),
            "the Recent ROMs submenu should show {label}"
        );
    }

    click_by_label(&h, "game.nes");
    h.run_steps(3);

    match &h.state().load {
        LoadState::Running {
            file_name,
            rom_path: loaded_path,
            ..
        } => {
            assert_eq!(file_name, "game.nes", "the clicked ROM loaded");
            assert_eq!(
                loaded_path.as_deref(),
                Some(rom_path.as_path()),
                "the running machine is the clicked entry's ROM"
            );
        }
        LoadState::Empty { .. } => panic!(
            "clicking the Recent ROMs entry should load it into Running: {}",
            h.state().load.status_text()
        ),
    }
    assert_eq!(
        h.state().load.status_text(),
        "Loaded: game.nes",
        "the status line names the clicked ROM"
    );
    assert!(h.state().home.is_none(), "loading leaves Home View closed");
    assert!(
        h.query_by_label_contains("Clear Recent").is_none(),
        "clicking a recent entry should close the File menu"
    );
    let entries = h.state().home_library.entries();
    assert_eq!(entries.len(), 2, "no duplicate recent entry");
    assert_eq!(
        entries[0].path, rom_path,
        "the clicked entry moves to the front of the recent list"
    );
    assert!(
        entries[0].loaded_at.is_some_and(|stamp| stamp > 60),
        "the clicked entry is restamped at load time"
    );
    assert_eq!(
        (entries[1].path.as_path(), entries[1].loaded_at),
        (other_path.as_path(), Some(50)),
        "the unclicked entry is untouched behind it"
    );
    // The update reached the temp store, not the real user list:
    // reloading from the fixture path shows the same front entry.
    let reloaded = HomeLibrary::at_config_root(Some(dir.clone()));
    assert_eq!(
        reloaded.entries(),
        h.state().home_library.entries(),
        "the restamped front entry persisted to the temp recent store"
    );
    assert!(
        store.starts_with(&dir),
        "the recent store lived under the temp fixture dir"
    );
    std::fs::remove_dir_all(&dir).ok();
}

#[test]
fn recent_game_tiles_show_the_last_loaded_datetime_when_stamped() {
    let dir = std::env::temp_dir().join(format!("nes_gui_home_date_{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let stamped_path = dir.join("stamped_game.nes");
    let legacy_path = dir.join("legacy_game.nes");
    for rom_path in [&stamped_path, &legacy_path] {
        let mut image = vec![0x4e, 0x45, 0x53, 0x1a, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0];
        image.extend(std::iter::repeat_n(0u8, 16 * 1024));
        std::fs::write(rom_path, &image).unwrap();
    }
    // 2026-01-01 00:30 UTC; the rendered line is host-timezone local.
    let stamp = 1_767_227_400;
    let mut configs = loaded_configs_for_test();
    configs.home_library.record_at(&legacy_path, None);
    configs.home_library.record_at(&stamped_path, Some(stamp));
    let mut h = build_harness_with_configs(configs, egui::Vec2::new(1200.0, 900.0), true);
    h.run_steps(2);
    let expected = crate::home::format_local_datetime(stamp).expect("representable instant");
    assert!(
        h.query_by_label_contains(&expected).is_some(),
        "the stamped tile shows its local datetime {expected}"
    );
    assert!(
        h.query_by_label_contains("1970").is_none(),
        "the legacy tile shows no datetime line"
    );
    std::fs::remove_dir_all(&dir).ok();
}

#[test]
fn recent_game_tile_resolves_its_stored_thumbnail() {
    let dir = std::env::temp_dir().join(format!("nes_gui_home_thumb_{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let rom_path = dir.join("thumb_game.nes");
    let mut configs = loaded_configs_for_test();
    configs.home_library = HomeLibrary::at_config_root(Some(dir.clone()));
    assert!(
        configs
            .home_library
            .store_thumbnail(&rom_path, &vec![128u8; 256 * 240 * 4]),
        "the thumbnail is stored"
    );
    configs
        .home_library
        .record_at(&rom_path, Some(1_700_000_000));
    let mut h = build_harness_with_configs(configs, egui::Vec2::new(1200.0, 900.0), true);
    h.run_steps(2);
    assert!(
        h.state().home_thumb_cache.contains_key(&rom_path),
        "the Home tile decoded the stored thumbnail instead of the placeholder"
    );
    std::fs::remove_dir_all(&dir).ok();
}

/// A one-tile Recent Games fixture for the corner-remove
/// confirmation (#413): the ROM file on disk, a stored Thumbnail,
/// and a stored Auto Save slot for its entry, all through the
/// Home Library rooted at the fixture dir (as in production), so
/// the app decodes from the same thumbs/autosaves directories.
fn removal_fixture(tag: &str) -> (std::path::PathBuf, std::path::PathBuf, LoadedConfigs) {
    let dir =
        std::env::temp_dir().join(format!("nes_gui_home_remove_{tag}_{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&dir);
    std::fs::create_dir_all(&dir).unwrap();
    let rom_path = dir.join("removed_game.nes");
    std::fs::write(&rom_path, b"rom bytes stay").unwrap();
    let mut configs = loaded_configs_for_test();
    configs.home_library = HomeLibrary::at_config_root(Some(dir.clone()));
    assert!(
        configs
            .home_library
            .store_thumbnail(&rom_path, &vec![64u8; 256 * 240 * 4])
    );
    assert!(configs.home_library.store_autosave(
        &rom_path,
        &AutoSave {
            rom_path: rom_path.to_string_lossy().into_owned(),
            rom_sha256: "0".repeat(64),
            captured_at: 1_700_000_000,
            snapshot: serde_json::json!({}),
        }
    ));
    configs
        .home_library
        .record_at(&rom_path, Some(1_700_000_000));
    (dir, rom_path, configs)
}

fn removal_harness(tag: &str) -> (std::path::PathBuf, std::path::PathBuf, Harness) {
    let (dir, rom_path, configs) = removal_fixture(tag);
    let mut h = build_harness_with_configs(configs, egui::Vec2::new(1200.0, 900.0), true);
    h.run_steps(2);
    assert!(
        h.query_by_label("removed_game.nes").is_some(),
        "the tile renders"
    );
    assert!(
        h.query_by_label("Remove").is_none(),
        "the old below-the-date Remove text button no longer exists"
    );
    (dir, rom_path, h)
}

/// Click the tile's corner icon and step the confirmation open.
/// A modal is up afterwards, so settling (`run()`) is never used
/// while it is open — only `run_steps`.
fn open_remove_confirmation(h: &mut Harness) {
    click_by_label(h, "\u{2715}");
    h.run_steps(3);
    assert!(
        h.query_by_label_contains("Remove removed_game.nes?")
            .is_some(),
        "the confirmation names the game"
    );
    assert!(
        h.query_by_label_contains("Continue point will be deleted")
            .is_some(),
        "the confirmation states the Continue point will be deleted"
    );
    assert!(
        h.query_by_label_contains("ROM file itself will not be deleted")
            .is_some(),
        "the confirmation states the ROM file itself will not be deleted"
    );
    assert!(
        h.state()
            .home
            .as_ref()
            .is_some_and(|home| home.pending_remove.is_some()),
        "the icon pended exactly one confirmation without loading the tile"
    );
}

#[test]
fn confirming_corner_removal_deletes_entry_auto_save_and_thumbnail_but_spares_the_rom() {
    let (dir, rom_path, mut h) = removal_harness("confirm");
    let icon_rect = h.get_by_label("\u{2715}").rect();
    assert!(
        icon_rect.width() >= 28.0 && icon_rect.height() >= 28.0,
        "the corner icon has a comfortable hit target, got {icon_rect:?}"
    );
    open_remove_confirmation(&mut h);
    assert!(h.state().home.is_some(), "Home View stays open");
    assert!(
        !h.state().home_library.is_empty(),
        "opening the confirmation deletes nothing"
    );

    click_by_label(&h, "Remove");
    h.run_steps(3);

    assert!(h.state().home_library.is_empty(), "the entry is gone");
    assert!(
        h.query_by_label("removed_game.nes").is_none(),
        "the tile is gone"
    );
    assert_eq!(
        std::fs::read(&rom_path).unwrap(),
        b"rom bytes stay",
        "the ROM file is untouched and loadable afterward"
    );
    assert_eq!(
        h.state().home_library.thumbnail_rgba(&rom_path),
        None,
        "the thumbnail is gone"
    );
    let autosave_path = h
        .state()
        .home_library
        .autosave_path(&rom_path)
        .expect("the Auto Save slot path");
    assert!(!autosave_path.exists(), "the Auto Save slot is gone");
    assert!(
        h.state()
            .home
            .as_ref()
            .is_some_and(|home| home.pending_remove.is_none()),
        "the confirmation is dismissed"
    );
    std::fs::remove_dir_all(&dir).ok();
}

#[test]
fn cancelling_the_removal_confirmation_keeps_everything() {
    let (dir, rom_path, mut h) = removal_harness("cancel");
    open_remove_confirmation(&mut h);

    click_by_label(&h, "Cancel");
    h.run_steps(3);

    assert!(!h.state().home_library.is_empty(), "the entry remains");
    assert!(
        h.query_by_label("removed_game.nes").is_some(),
        "the tile remains"
    );
    assert_eq!(
        std::fs::read(&rom_path).unwrap(),
        b"rom bytes stay",
        "the ROM file is untouched"
    );
    assert!(
        h.state().home_library.thumbnail_rgba(&rom_path).is_some(),
        "the thumbnail remains"
    );
    let autosave_path = h
        .state()
        .home_library
        .autosave_path(&rom_path)
        .expect("the Auto Save slot path");
    assert!(autosave_path.exists(), "the Auto Save slot remains");
    assert!(
        h.state()
            .home
            .as_ref()
            .is_some_and(|home| home.pending_remove.is_none()),
        "the confirmation is dismissed"
    );
    std::fs::remove_dir_all(&dir).ok();
}

#[test]
fn escape_cancels_the_removal_confirmation_and_keeps_everything() {
    let (dir, rom_path, mut h) = removal_harness("escape");
    open_remove_confirmation(&mut h);

    h.key_press(egui::Key::Escape);
    h.run_steps(3);

    assert!(h.state().home.is_some(), "Home View stays open");
    assert!(!h.state().home_library.is_empty(), "the entry remains");
    assert!(
        h.query_by_label("removed_game.nes").is_some(),
        "the tile remains"
    );
    assert_eq!(
        std::fs::read(&rom_path).unwrap(),
        b"rom bytes stay",
        "the ROM file is untouched"
    );
    assert!(
        h.state().home_library.thumbnail_rgba(&rom_path).is_some(),
        "the thumbnail remains"
    );
    assert!(
        h.state()
            .home
            .as_ref()
            .is_some_and(|home| home.pending_remove.is_none()),
        "Escape cancelled the confirmation"
    );
    std::fs::remove_dir_all(&dir).ok();
}

#[test]
fn clicking_behind_the_removal_confirmation_does_not_load_the_tile() {
    let (dir, rom_path, mut h) = removal_harness("behind");
    open_remove_confirmation(&mut h);

    // The tile's thumbnail sits behind the modal: clicking it must
    // never trigger its primary action.
    h.get_by_role(egui::accesskit::Role::Image).click();
    h.run_steps(3);

    assert!(h.state().home.is_some(), "Home View stays open");
    assert!(
        matches!(h.state().load, LoadState::Empty { .. }),
        "the tile behind the modal was not loaded"
    );
    assert!(!h.state().home_library.is_empty(), "the entry remains");
    assert_eq!(
        std::fs::read(&rom_path).unwrap(),
        b"rom bytes stay",
        "the ROM file is untouched"
    );
    std::fs::remove_dir_all(&dir).ok();
}

#[test]
fn a_missing_game_tile_stays_listed_and_reports_the_failure() {
    let dir =
        std::env::temp_dir().join(format!("nes_gui_home_missing_game_{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let rom_path = dir.join("missing.nes"); // deliberately never written
    let mut configs = loaded_configs_for_test();
    configs
        .home_library
        .record_at(&rom_path, Some(1_700_000_000));
    let mut h = build_harness_with_configs(configs, egui::Vec2::new(1200.0, 900.0), true);
    h.run_steps(2);
    assert!(
        h.query_by_label("missing.nes").is_some(),
        "the tile stays visible with its known name"
    );

    // The thumbnail is the tile's primary-action target (the ROM
    // name below it is inert text).
    h.get_by_role(egui::accesskit::Role::Image).click();
    h.run_steps(2);

    assert!(
        h.state().load.status_text().contains("Failed to load"),
        "the existing load-failure status shows: {}",
        h.state().load.status_text()
    );
    assert!(h.state().home.is_some(), "Home View stays open");
    assert_eq!(
        h.state().home_library.entries().len(),
        1,
        "the tile is kept until manually removed (unlike the File menu)"
    );
    assert!(h.query_by_label("missing.nes").is_some(), "still listed");
    std::fs::remove_dir_all(&dir).ok();
}

/// A Recent Games fixture for the Continue/Replay buttons (#411): a
/// game tile listed behind another entry, optionally with a valid
/// Auto Save captured after the donor machine ran some frames. The
/// game path is canonical everywhere (Recent entry, Auto Save slot
/// key, and the wrapper's stored ROM path agree), and the returned
/// clock is the donor's at capture time. The other entry starts in
/// front so a successful load can be seen moving the game to the
/// front and restamping it. No Auto Save is stored when
/// `with_auto_save` is false.
fn continue_replay_fixture(
    tag: &str,
    with_auto_save: bool,
) -> (
    std::path::PathBuf,
    std::path::PathBuf,
    std::path::PathBuf,
    u64,
    LoadedConfigs,
) {
    let dir = std::env::temp_dir().join(format!(
        "nes_gui_home_continue_replay_{tag}_{}",
        std::process::id()
    ));
    let _ = std::fs::remove_dir_all(&dir);
    std::fs::create_dir_all(&dir).unwrap();
    let make_image = || {
        let mut image = vec![0x4e, 0x45, 0x53, 0x1a, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0];
        image.extend(std::iter::repeat_n(0u8, 16 * 1024));
        image
    };
    let rom_file = dir.join("game.nes");
    std::fs::write(&rom_file, make_image()).unwrap();
    let other_path = dir.join("other.nes");
    std::fs::write(&other_path, make_image()).unwrap();
    let rom_path = std::fs::canonicalize(&rom_file).unwrap();
    let mut configs = loaded_configs_for_test();
    configs.home_library = HomeLibrary::at_config_root(Some(dir.clone()));
    let mut saved_clock = 0;
    if with_auto_save {
        let ines = INesFile::new(make_image()).expect("minimal test ROM is valid");
        let rom_hash = crate::session::sha256_hex(&nes_core::snapshot::rom_sha256(&ines));
        let mut donor = LoadState::empty().with_load_input(
            LoadInput::Chosen {
                file_name: "game.nes".to_owned(),
                rom_path: Some(rom_path.clone()),
                rom: Ok(ines),
            },
            crate::audio::DEFAULT_SAMPLE_RATE,
            || {
                egui::Context::default().load_texture(
                    "test",
                    egui::ColorImage::filled([1, 1], egui::Color32::BLACK),
                    egui::TextureOptions::NEAREST,
                )
            },
        );
        // A save is only valid at a frame boundary, so run the donor first.
        let mut monitor = ApuMonitor::new();
        for _ in 0..12 {
            donor.step_frame_with_capture(None, &mut monitor, 1.0, true);
        }
        let (clock, snapshot_text) = match &donor {
            LoadState::Running { machine, .. } => (
                machine.clock_cycles(),
                nes_core::snapshot::save_state_json(machine).expect("the donor machine snapshots"),
            ),
            LoadState::Empty { .. } => panic!("the donor is running"),
        };
        saved_clock = clock;
        let save = AutoSave {
            rom_path: rom_path.to_string_lossy().into_owned(),
            rom_sha256: rom_hash,
            captured_at: 1_700_000_100,
            snapshot: serde_json::from_str(&snapshot_text).unwrap(),
        };
        assert!(configs.home_library.store_autosave(&rom_path, &save));
    }
    configs.home_library.record_at(&rom_path, Some(60));
    configs.home_library.record_at(&other_path, Some(50));
    (dir, rom_path, other_path, saved_clock, configs)
}

fn harness_machine_clock(state: &LoadState) -> u64 {
    match state {
        LoadState::Running { machine, .. } => machine.clock_cycles(),
        LoadState::Empty { .. } => panic!("expected a running machine"),
    }
}

#[test]
fn an_auto_save_tile_shows_continue_and_replay_and_continue_restores_it() {
    let (dir, rom_path, _other_path, saved_clock, configs) =
        continue_replay_fixture("continue", true);
    let mut h = build_harness_with_configs(configs, egui::Vec2::new(1200.0, 900.0), true);
    h.run_steps(2);
    assert!(
        h.query_by_label("Continue").is_some(),
        "a tile with an Auto Save shows Continue"
    );
    assert!(
        h.query_all_by_label("Replay").count() >= 1,
        "a tile with an Auto Save also shows Replay"
    );

    click_by_label(&h, "Continue");
    h.run_steps(3);

    assert!(
        matches!(h.state().load, LoadState::Running { .. }),
        "Continue loads a machine: {}",
        h.state().load.status_text()
    );
    assert!(h.state().home.is_none(), "Continue leaves Home View");
    assert!(
        h.state().load.status_text().starts_with("Loaded state: "),
        "Continue restores the captured state: {}",
        h.state().load.status_text()
    );
    assert!(
        harness_machine_clock(&h.state().load) >= saved_clock,
        "Continue returns to at least the captured moment"
    );
    let entries = h.state().home_library.entries();
    assert_eq!(entries.len(), 2, "no duplicate entry");
    assert_eq!(
        entries[0].path, rom_path,
        "Continue moves the entry to the front"
    );
    assert!(
        entries[0].loaded_at.is_some_and(|stamp| stamp > 60),
        "Continue restamps the last-loaded time"
    );
    std::fs::remove_dir_all(&dir).ok();
}

/// Click the Replay button of the `game.nes` tile. Every Recent
/// Games tile with no Auto Save also shows Replay, so the exact
/// label is ambiguous in a multi-tile grid; the game's own Replay
/// is the one nearest its title text.
fn click_game_tile_replay(h: &Harness) {
    let title_center = h.get_by_label("game.nes").rect().center();
    let distance = |node: &egui_kittest::Node<'_>| {
        let center = node.rect().center();
        (center.x - title_center.x).powi(2) + (center.y - title_center.y).powi(2)
    };
    let replay = h
        .query_all_by_label("Replay")
        .min_by(|a, b| {
            distance(a)
                .partial_cmp(&distance(b))
                .expect("finite distances")
        })
        .expect("the game tile shows Replay");
    replay.click();
}

#[test]
fn replay_on_an_auto_save_tile_fresh_loads_the_rom() {
    let (dir, rom_path, _other_path, saved_clock, configs) =
        continue_replay_fixture("replayautosave", true);
    let mut h = build_harness_with_configs(configs, egui::Vec2::new(1200.0, 900.0), true);
    h.run_steps(2);
    assert!(
        h.query_all_by_label("Continue").count() == 1,
        "the Auto Save tile shows Continue"
    );

    click_game_tile_replay(&h);
    h.run_steps(3);

    assert!(
        matches!(h.state().load, LoadState::Running { .. }),
        "Replay loads a machine: {}",
        h.state().load.status_text()
    );
    assert!(h.state().home.is_none(), "Replay leaves Home View");
    assert_eq!(
        h.state().load.status_text(),
        "Loaded: game.nes",
        "Replay is a fresh power-on load, not a state restore"
    );
    assert!(
        harness_machine_clock(&h.state().load) < saved_clock,
        "Replay starts before the captured moment"
    );
    let entries = h.state().home_library.entries();
    assert_eq!(entries.len(), 2, "no duplicate entry");
    assert_eq!(
        entries[0].path, rom_path,
        "Replay moves the entry to the front"
    );
    assert!(
        entries[0].loaded_at.is_some_and(|stamp| stamp > 60),
        "Replay restamps the last-loaded time"
    );
    std::fs::remove_dir_all(&dir).ok();
}

#[test]
fn a_tile_without_an_auto_save_shows_only_replay_and_replay_fresh_loads_it() {
    let (dir, rom_path, _other_path, _saved_clock, configs) =
        continue_replay_fixture("replayonly", false);
    let mut h = build_harness_with_configs(configs, egui::Vec2::new(1200.0, 900.0), true);
    h.run_steps(2);
    assert_eq!(
        h.query_all_by_label("Continue").count(),
        0,
        "no Auto Save anywhere: no Continue control at all"
    );
    assert!(
        h.query_all_by_label("Replay").count() >= 1,
        "a tile with no Auto Save still shows Replay"
    );

    click_game_tile_replay(&h);
    h.run_steps(3);

    assert!(
        matches!(h.state().load, LoadState::Running { .. }),
        "Replay loads a machine: {}",
        h.state().load.status_text()
    );
    assert!(h.state().home.is_none(), "Replay leaves Home View");
    assert_eq!(h.state().load.status_text(), "Loaded: game.nes");
    let entries = h.state().home_library.entries();
    assert_eq!(entries.len(), 2, "no duplicate entry");
    assert_eq!(
        entries[0].path, rom_path,
        "Replay moves the entry to the front"
    );
    assert!(
        entries[0].loaded_at.is_some_and(|stamp| stamp > 60),
        "Replay restamps the last-loaded time"
    );
    std::fs::remove_dir_all(&dir).ok();
}

#[test]
fn a_refused_continue_records_nothing_and_replay_still_fresh_loads() {
    let (dir, rom_path, _other_path, _saved_clock, configs) =
        continue_replay_fixture("refusedcontinue", true);
    std::fs::write(
        configs.home_library.autosave_path(&rom_path).unwrap(),
        b"not json",
    )
    .unwrap();
    let recent_before = configs.home_library.entries().to_vec();
    let mut h = build_harness_with_configs(configs, egui::Vec2::new(1200.0, 900.0), true);
    h.run_steps(2);
    assert_eq!(
        h.query_all_by_label("Continue").count(),
        1,
        "a corrupt Auto Save still offers Continue (it refuses, never fresh-loads)"
    );

    click_by_label(&h, "Continue");
    h.run_steps(3);

    assert!(
        h.state().home.is_some(),
        "a refused Continue leaves Home View open"
    );
    assert!(
        h.state().load.status_text().contains("Load state failed"),
        "the load-failure status shows: {}",
        h.state().load.status_text()
    );
    assert_eq!(
        h.state().home_library.entries(),
        recent_before.as_slice(),
        "a refused Continue records nothing"
    );
    assert!(
        h.query_all_by_label("Replay").count() >= 1,
        "Replay is still offered after the refusal"
    );

    click_game_tile_replay(&h);
    h.run_steps(3);

    assert!(
        matches!(h.state().load, LoadState::Running { .. }),
        "Replay after a refusal fresh-loads: {}",
        h.state().load.status_text()
    );
    assert_eq!(h.state().load.status_text(), "Loaded: game.nes");
    assert!(h.state().home.is_none(), "Replay leaves Home View");
    let entries = h.state().home_library.entries();
    assert_eq!(
        entries[0].path, rom_path,
        "the successful Replay records the entry"
    );
    assert!(
        entries[0].loaded_at.is_some_and(|stamp| stamp > 60),
        "the successful Replay restamps the last-loaded time"
    );
    std::fs::remove_dir_all(&dir).ok();
}

#[test]
fn a_refused_replay_records_nothing() {
    let (dir, rom_path, _other_path, _saved_clock, configs) =
        continue_replay_fixture("refusedreplay", false);
    std::fs::remove_file(&rom_path).unwrap();
    let recent_before = configs.home_library.entries().to_vec();
    let mut h = build_harness_with_configs(configs, egui::Vec2::new(1200.0, 900.0), true);
    h.run_steps(2);

    click_game_tile_replay(&h);
    h.run_steps(3);

    assert!(
        h.state().home.is_some(),
        "a refused Replay leaves Home View open"
    );
    assert!(
        h.state().load.status_text().contains("Failed to load"),
        "the load-failure status shows: {}",
        h.state().load.status_text()
    );
    assert_eq!(
        h.state().home_library.entries(),
        recent_before.as_slice(),
        "a refused Replay records nothing and keeps the tile"
    );
    std::fs::remove_dir_all(&dir).ok();
}

#[test]
fn the_empty_games_grid_shows_explanatory_text() {
    let mut h = harness();
    h.run_steps(2);
    assert!(
        h.query_by_label("No games played yet. Load a ROM to see it here.")
            .is_some(),
        "the empty Recent Games grid explains itself instead of a blank grid"
    );
    assert!(
        h.query_by_label("No recent save states. Save or load one first.")
            .is_none(),
        "the deleted Recent Save States empty state is gone"
    );
}

#[test]
fn home_tile_name_datetime_and_buttons_sit_below_the_thumbnail() {
    let (dir, _rom_path, h) = removal_harness("geometry");
    let image = h.get_by_role(egui::accesskit::Role::Image).rect();
    assert_eq!(
        image.size(),
        egui::vec2(256.0, 240.0),
        "the thumbnail keeps the native frame size"
    );
    let title = h.get_by_label("removed_game.nes").rect();
    assert!(
        title.min.y >= image.max.y,
        "the ROM name starts below the thumbnail: title {title:?}, image {image:?}"
    );
    let expected =
        crate::home::format_local_datetime(1_700_000_000).expect("representable instant");
    let datetime = h
        .query_by_label_contains(&expected)
        .expect("the tile shows its datetime")
        .rect();
    assert!(
        datetime.min.y >= title.max.y,
        "the datetime sits below the ROM name: datetime {datetime:?}, title {title:?}"
    );
    for label in ["Continue", "Replay"] {
        let button = h.get_by_label(label).rect();
        assert!(
            button.min.y >= datetime.max.y,
            "the {label} button sits below the datetime: button {button:?}, datetime {datetime:?}"
        );
    }
    std::fs::remove_dir_all(&dir).ok();
}

#[test]
fn a_long_rom_name_wraps_within_the_tile_width() {
    let dir = std::env::temp_dir().join(format!("nes_gui_home_long_{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let rom_path = dir.join("Castlevania - Dracula's Curse (USA) (Rev 1) [h1C].nes");
    let mut image = vec![0x4e, 0x45, 0x53, 0x1a, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0];
    image.extend(std::iter::repeat_n(0u8, 16 * 1024));
    std::fs::write(&rom_path, &image).unwrap();
    let mut configs = loaded_configs_for_test();
    configs.home_library.record(&rom_path);
    let mut h = build_harness_with_configs(configs, egui::Vec2::new(1200.0, 900.0), true);
    h.run_steps(2);
    let image = h.get_by_role(egui::accesskit::Role::Image).rect();
    // A label exposes its text as the node value; a wrapped one
    // may expose one node per line, so union every match.
    let mut name_rect: Option<egui::Rect> = None;
    for node in h.root().children_recursive() {
        let acc = node.accesskit_node();
        if acc.bounding_box().is_some()
            && acc
                .value()
                .is_some_and(|value| value.contains("Castlevania"))
        {
            name_rect = Some(match name_rect {
                Some(rect) => rect.union(node.rect()),
                None => node.rect(),
            });
        }
    }
    let name_rect = name_rect.expect("the tile shows the long ROM name");
    assert!(
        name_rect.min.y >= image.max.y,
        "the long ROM name sits below the thumbnail: name {name_rect:?}, image {image:?}"
    );
    assert!(
        name_rect.min.x >= image.min.x && name_rect.max.x <= image.max.x,
        "the long ROM name stays within the tile width: name {name_rect:?}, image {image:?}"
    );
    assert!(
        name_rect.height() > 24.0,
        "the long ROM name wraps onto more than one line, got {name_rect:?}"
    );
    std::fs::remove_dir_all(&dir).ok();
}

#[test]
fn opening_a_config_window_during_rewind_mode_leaves_the_mode_cleanly() {
    let mut h = loaded_machine_harness();
    let _newest = fill_buffer_and_enter_rewind_with_keyboard(&mut h);
    // Step back so the preview is away from the newest entry: the
    // config-open leave must cancel back to it.
    h.key_press(egui::Key::Backspace);
    h.run_steps(3);
    assert!(h.state().load.rewind_active());
    assert!(
        h.state().audio.rewind_muted(),
        "Rewind Mode mutes the sink while active"
    );

    open_config_submenu(&mut h, "Input...");
    assert!(
        h.state().config.is_showing(ConfigWindow::Input),
        "the Input window opened over Rewind Mode"
    );
    assert!(
        !h.state().load.rewind_active(),
        "opening config leaves Rewind Mode cleanly"
    );
    assert!(
        !h.state().audio.rewind_muted(),
        "the temporary rewind mute ends with the mode"
    );
    assert!(
        h.state().freeze.is_frozen(),
        "the blocking-config freeze replaces the rewind freeze"
    );

    click_by_label(&h, "Close");
    h.run_steps(3);
    assert!(!h.state().config.is_open(), "Close closes the Input window");
    assert!(
        h.state().freeze.is_live(),
        "closing config unfreezes gameplay input"
    );
    let before = harness_machine_frame_no(&h.state().load);
    advance_loaded_machine(&mut h, 12);
    assert!(
        harness_machine_frame_no(&h.state().load) > before,
        "the machine runs again after config closes"
    );
}

#[test]
fn rewind_mode_keyboard_enters_steps_back_and_commits_the_preview() {
    let mut h = loaded_machine_harness();
    let newest = fill_buffer_and_enter_rewind_with_keyboard(&mut h);
    let entries = harness_rewind_entries(&h.state().load);
    // One Backspace step walks back five entries: one second.
    let stepped = newest - 60;

    h.key_press(egui::Key::Backspace);
    h.run_steps(3);
    assert!(
        h.state().load.rewind_active(),
        "stepping must stay in Rewind Mode"
    );
    assert_eq!(
        h.state().load.rewind_preview_frame(),
        Some(stepped),
        "one Rewind press steps the preview back one second"
    );
    assert_eq!(
        h.state().load.rewind_offset_seconds(),
        Some(1.0),
        "the stepped preview is one second back"
    );
    let timeline = h
        .state()
        .load
        .rewind_timeline_position()
        .expect("an active preview has a timeline position");
    let expected_timeline = (entries - 1 - 5) as f32 / (entries - 1) as f32;
    assert!(
        (timeline - expected_timeline).abs() < 1e-6,
        "the cursor should sit five entries back: {timeline} vs {expected_timeline}"
    );
    assert_eq!(
        h.state().load.rewind_overlay_text().as_deref(),
        Some("Rewind 1.0s   A Resume   B Cancel"),
        "the overlay should name the stepped offset"
    );
    assert_eq!(
        harness_machine_frame_no(&h.state().load) as u64,
        newest,
        "stepping previews without touching the machine"
    );
    assert_eq!(
        harness_rewind_entries(&h.state().load),
        entries,
        "stepping keeps the buffer"
    );

    // Enter commits. `finish_rewind` re-arms the pacer at `now`
    // (its deadline is already due), so the pass after the exit
    // pass inside this step runs exactly one catch-up frame past
    // the restored preview: frame expectations below are the
    // restored entry plus that one frame.
    h.key_press(egui::Key::Enter);
    h.run_steps(1);
    assert!(
        !h.state().load.rewind_active(),
        "Enter should commit and leave Rewind Mode"
    );
    assert!(!h.state().load.is_paused(), "commit is not a user Pause");
    assert_eq!(
        h.state().load.rewind_preview_frame(),
        None,
        "no preview survives the commit"
    );
    assert_eq!(
        h.state().load.rewind_offset_seconds(),
        None,
        "no offset survives the commit"
    );
    assert_eq!(
        h.state().load.rewind_timeline_position(),
        None,
        "no timeline position survives the commit"
    );
    assert_eq!(
        h.state().load.rewind_overlay_text(),
        None,
        "no overlay text survives the commit"
    );
    assert_eq!(
        harness_machine_frame_no(&h.state().load) as u64,
        stepped + 1,
        "commit restores the previewed entry plus one catch-up frame"
    );
    assert_eq!(
        harness_rewind_entries(&h.state().load),
        entries - 5,
        "commit discards the newer future and keeps older history"
    );

    // Keyboard-only proof of the truncation: re-enter and step to
    // the oldest survivor, then cancel back to the committed entry.
    freeze_pacer(&mut h);
    h.key_press(egui::Key::Backspace);
    h.run_steps(3);
    assert_eq!(
        h.state().load.rewind_preview_frame(),
        Some(stepped),
        "the committed entry is the newest after commit"
    );
    h.key_press(egui::Key::Backspace);
    h.run_steps(3);
    assert_eq!(
        h.state().load.rewind_preview_frame(),
        Some(newest - ((entries - 1) * 12) as u64),
        "stepping reaches the oldest surviving history"
    );
    h.key_press(egui::Key::Escape);
    h.run_steps(1);
    assert!(
        !h.state().load.rewind_active(),
        "Escape should leave Rewind Mode"
    );
    assert_eq!(
        harness_machine_frame_no(&h.state().load) as u64,
        stepped + 1,
        "cancel after a commit returns to the newest (committed) entry plus one frame"
    );
    assert_eq!(
        harness_rewind_entries(&h.state().load),
        entries - 5,
        "cancel keeps the truncated buffer"
    );
}

#[test]
fn rewind_mode_keyboard_clamps_at_the_oldest_and_escape_cancels_to_newest() {
    let mut h = loaded_machine_harness();
    let newest = fill_buffer_and_enter_rewind_with_keyboard(&mut h);
    let entries = harness_rewind_entries(&h.state().load);
    let oldest = newest - ((entries - 1) * 12) as u64;

    // Step twice: five entries, then clamped at the oldest.
    h.key_press(egui::Key::Backspace);
    h.run_steps(3);
    assert_eq!(
        h.state().load.rewind_preview_frame(),
        Some(newest - 60),
        "the first step lands one second back"
    );
    h.key_press(egui::Key::Backspace);
    h.run_steps(3);
    assert_eq!(
        h.state().load.rewind_preview_frame(),
        Some(oldest),
        "the second step clamps at the oldest entry"
    );
    assert_eq!(
        h.state().load.rewind_offset_seconds(),
        Some((entries - 1) as f64 / 5.0),
        "the clamped offset spans the whole buffer"
    );
    assert_eq!(
        h.state().load.rewind_timeline_position(),
        Some(0.0),
        "the cursor sits at the oldest end of the timeline"
    );
    assert_eq!(
        h.state().load.rewind_overlay_text().as_deref(),
        Some(
            format!(
                "Rewind {:.1}s (oldest)   A Resume   B Cancel",
                (entries - 1) as f64 / 5.0
            )
            .as_str()
        ),
        "the overlay should mark the oldest entry"
    );
    assert_eq!(
        harness_machine_frame_no(&h.state().load) as u64,
        newest,
        "scrubbing still has not touched the machine"
    );

    // A further Rewind press at the oldest is a no-op, never a wrap.
    h.key_press(egui::Key::Backspace);
    h.run_steps(3);
    assert!(
        h.state().load.rewind_active(),
        "a clamped step must stay in Rewind Mode"
    );
    assert_eq!(
        h.state().load.rewind_preview_frame(),
        Some(oldest),
        "the preview stays clamped at the oldest"
    );

    // Escape cancels: one step only, for the same pacer reason as
    // the commit test (the restored entry plus one catch-up frame).
    h.key_press(egui::Key::Escape);
    h.run_steps(1);
    assert!(
        !h.state().load.rewind_active(),
        "Escape should cancel and leave Rewind Mode"
    );
    assert!(!h.state().load.is_paused(), "cancel is not a user Pause");
    assert_eq!(
        h.state().load.rewind_preview_frame(),
        None,
        "no preview survives the cancel"
    );
    assert_eq!(
        h.state().load.rewind_offset_seconds(),
        None,
        "no offset survives the cancel"
    );
    assert_eq!(
        h.state().load.rewind_overlay_text(),
        None,
        "no overlay text survives the cancel"
    );
    assert_eq!(
        harness_machine_frame_no(&h.state().load) as u64,
        newest + 1,
        "cancel restores the newest entry, plus the one catch-up frame"
    );
    assert_eq!(
        harness_rewind_entries(&h.state().load),
        entries,
        "cancel keeps the whole buffer"
    );

    // Keyboard-only proof the buffer survived intact: re-enter,
    // confirm the cursor is back at the newest, and cancel again.
    freeze_pacer(&mut h);
    h.key_press(egui::Key::Backspace);
    h.run_steps(3);
    assert_eq!(
        h.state().load.rewind_preview_frame(),
        Some(newest),
        "re-entry previews the newest entry again"
    );
    h.key_press(egui::Key::Escape);
    h.run_steps(1);
    assert!(
        !h.state().load.rewind_active(),
        "the second Escape should leave Rewind Mode"
    );
    assert_eq!(
        harness_machine_frame_no(&h.state().load) as u64,
        newest + 1,
        "the second cancel restores the newest again, plus one frame"
    );
    assert_eq!(
        harness_rewind_entries(&h.state().load),
        entries,
        "the buffer is unchanged after both cancels"
    );
}
