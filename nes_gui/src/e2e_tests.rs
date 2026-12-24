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
//!   fonts. Tests that open it need an `allow_missing_glyphs()`
//!   harness variant, and must not switch the process-global locale
//!   in the parallel suite.
//! - The Audio window's sample-rate `ComboBox` has no accessible
//!   name, so a settling `run()` panics in the accessibility check
//!   while that window is open. Drive Audio with `run_steps` (or an
//!   accessibility-check-off variant), never `run()`.
//! - Opening the Font window scans the host font list. Assert the
//!   filter text and size/accept/cancel behaviour only, never the
//!   family list contents.

use egui_kittest::kittest::{NodeT as _, Queryable as _};

use super::*;
use crate::test_support::loaded_configs_for_test;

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
    rust_i18n::set_locale(Language::English.tag());
    egui_kittest::Harness::builder()
        .with_size(egui::Vec2::new(1200.0, 900.0))
        .with_theme(egui::Theme::Dark)
        .with_os(egui::os::OperatingSystem::Nix)
        .build_eframe(|_cc| NesGuiApp::with_loaded(loaded_configs_for_test()))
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
