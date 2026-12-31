//! App-level tests for `lib.rs`: layout/menu helpers, session and rewind
//! behaviour driven through `super::*`, and app construction.
//! Module-local tests live beside their owning submodules.

use super::*;
use crate::audio::{PlaybackMode, StereoEffect};
use crate::autosave::AutoSave;
use crate::frame_gpu::is_srgb;
use crate::hotkeys::HotkeyModifiers;
use crate::palette::PaletteError;
use crate::session::{NesGuiMachine, RateChangeError, push_gained, sha256_hex};
use crate::test_support::loaded_configs_for_test;
use crate::turbo::TurboSourceId;
use eframe::egui::{Color32, ColorImage, Context, Key, TextureHandle, TextureOptions};
use eframe::wgpu;
use nes_audio::{AudioOutput, LiveAudio};
use nes_core::{ExecuteResult, SystemClock, ines::INesFile, mcu::Mcu, nes::controller::Button};
use std::{
    cell::{Cell, RefCell},
    rc::Rc,
    time::Duration,
};

#[test]
fn the_frame_is_centered_with_even_letterbox_bars() {
    let available = egui::Rect::from_min_size(egui::pos2(10.0, 20.0), egui::vec2(1000.0, 500.0));
    let rect = frame_rect(available, Zoom::Fit, 1.0);

    assert_eq!(rect.center(), available.center());
    // Height is the limiting axis here, so the frame fills it and the
    // horizontal bars take the rest.
    assert!((rect.height() - available.height()).abs() < 0.01);
    assert!((rect.width() - 500.0 * FRAME_WIDTH as f32 / FRAME_HEIGHT as f32).abs() < 0.01);
    assert!(
        (rect.left() - available.left()).abs() - (available.right() - rect.right()).abs() < 0.01
    );
}

#[test]
fn a_width_limited_frame_keeps_its_aspect_and_centers_vertically() {
    let available = egui::Rect::from_min_size(egui::pos2(0.0, 0.0), egui::vec2(512.0, 1000.0));
    let rect = frame_rect(available, Zoom::Fit, 1.0);

    assert_eq!(rect.center(), available.center());
    assert!((rect.width() - available.width()).abs() < 0.01);
    assert!((rect.height() - 512.0 * FRAME_HEIGHT as f32 / FRAME_WIDTH as f32).abs() < 0.01);
}

#[test]
fn a_fixed_zoom_is_exact_when_it_fits() {
    let available = egui::Rect::from_min_size(egui::pos2(0.0, 0.0), egui::vec2(1000.0, 800.0));
    let rect = frame_rect(available, Zoom::Fixed(2), 1.0);

    assert_eq!(rect.center(), available.center());
    assert!((rect.width() - 512.0).abs() < 0.01);
    assert!((rect.height() - 480.0).abs() < 0.01);
}

#[test]
fn a_fixed_zoom_is_physical_pixels_on_a_hidpi_display() {
    let available = egui::Rect::from_min_size(egui::pos2(0.0, 0.0), egui::vec2(1000.0, 800.0));
    // 4 device pixels per NES pixel is 2 points at a 2x pixels-per-point.
    let rect = frame_rect(available, Zoom::Fixed(4), 2.0);

    assert!((rect.width() - 512.0).abs() < 0.01);
    assert!((rect.height() - 480.0).abs() < 0.01);
}

#[test]
fn a_fixed_zoom_larger_than_the_window_is_capped_at_fit() {
    let available = egui::Rect::from_min_size(egui::pos2(0.0, 0.0), egui::vec2(300.0, 200.0));
    let rect = frame_rect(available, Zoom::Fixed(9), 1.0);

    assert_eq!(rect.center(), available.center());
    // Height is the limiting axis, so the picture fills it instead of
    // being clipped at 9x.
    assert!((rect.height() - available.height()).abs() < 0.01);
}

fn menu_bar_rect() -> egui::Rect {
    egui::Rect::from_min_size(egui::Pos2::ZERO, egui::vec2(800.0, 20.0))
}

#[test]
fn zapper_pointer_maps_corners_and_center_through_the_displayed_rect() {
    let rect = egui::Rect::from_min_size(egui::pos2(100.0, 50.0), egui::vec2(512.0, 480.0));
    assert_eq!(
        zapper_aim_for_pointer(rect, Some(egui::pos2(100.0, 50.0))),
        ZapperAim::OnScreen { x: 0, y: 0 }
    );
    assert_eq!(
        zapper_aim_for_pointer(rect, Some(egui::pos2(356.0, 290.0))),
        ZapperAim::OnScreen { x: 128, y: 120 }
    );
    assert_eq!(
        zapper_aim_for_pointer(rect, Some(egui::pos2(611.0, 529.0))),
        ZapperAim::OnScreen { x: 255, y: 239 }
    );
}

#[test]
fn zapper_pointer_outside_the_picture_is_the_offscreen_sentinel() {
    let rect = egui::Rect::from_min_size(egui::pos2(100.0, 50.0), egui::vec2(512.0, 480.0));
    assert_eq!(
        zapper_aim_for_pointer(rect, Some(egui::pos2(99.0, 290.0))),
        ZapperAim::Offscreen
    );
    assert_eq!(
        zapper_aim_for_pointer(rect, Some(egui::pos2(612.0, 290.0))),
        ZapperAim::Offscreen
    );
    assert_eq!(
        zapper_aim_for_pointer(rect, Some(egui::pos2(356.0, 530.0))),
        ZapperAim::Offscreen
    );
    assert_eq!(zapper_aim_for_pointer(rect, None), ZapperAim::Offscreen);
    assert_eq!(ZapperAim::Offscreen.core(), ZAPPER_OFFSCREEN_AIM);
    assert_ne!(ZAPPER_OFFSCREEN_AIM, (256, 240));
    assert_ne!(ZAPPER_OFFSCREEN_AIM, (u16::MAX, u16::MAX));
}

#[test]
fn zapper_pointer_maps_through_fit_fixed_hidpi_and_fullscreen_rects() {
    let fit = frame_rect(
        egui::Rect::from_min_size(egui::pos2(0.0, 0.0), egui::vec2(1000.0, 480.0)),
        Zoom::Fit,
        1.0,
    );
    assert_eq!(
        zapper_aim_for_pointer(fit, Some(fit.center())),
        ZapperAim::OnScreen { x: 128, y: 120 }
    );
    assert_eq!(
        zapper_aim_for_pointer(fit, Some(egui::pos2(0.0, 240.0))),
        ZapperAim::Offscreen
    );
    let hidpi = frame_rect(
        egui::Rect::from_min_size(egui::pos2(0.0, 0.0), egui::vec2(1000.0, 800.0)),
        Zoom::Fixed(4),
        2.0,
    );
    assert_eq!(
        zapper_aim_for_pointer(hidpi, Some(hidpi.min + egui::vec2(2.0, 2.0))),
        ZapperAim::OnScreen { x: 1, y: 1 }
    );
    assert_eq!(
        zapper_aim_for_pointer(hidpi, Some(hidpi.center())),
        ZapperAim::OnScreen { x: 128, y: 120 }
    );
    let full = frame_rect(
        egui::Rect::from_min_size(egui::pos2(0.0, 0.0), egui::vec2(1920.0, 1080.0)),
        Zoom::Fit,
        1.0,
    );
    assert_eq!(
        zapper_aim_for_pointer(full, Some(full.center())),
        ZapperAim::OnScreen { x: 128, y: 120 }
    );
    assert_eq!(
        zapper_aim_for_pointer(full, Some(egui::pos2(0.0, 540.0))),
        ZapperAim::Offscreen
    );
}

/// A gate with every factor live; each test flips one factor.
fn live_zapper_gate() -> ZapperLiveGate {
    ZapperLiveGate {
        zapper_selected: true,
        focused: true,
        config_open: false,
        home_open: false,
        paused: false,
        rewinding: false,
        halted: false,
        running: true,
        pointer_over_gui: false,
    }
}

#[test]
fn zapper_gate_is_live_only_when_selected_focused_running_and_unfrozen() {
    let rect = egui::Rect::from_min_size(egui::pos2(100.0, 50.0), egui::vec2(512.0, 480.0));
    let center = Some(rect.center());
    let live = live_zapper_gate();
    assert!(live.is_live());
    assert_eq!(
        live.aim(Some(rect), center),
        ZapperAim::OnScreen { x: 128, y: 120 }
    );
    // Every single factor closing the gate aims off-screen instead.
    let mut gate = live;
    gate.zapper_selected = false;
    assert!(!gate.is_live(), "Gamepad selected");
    let mut gate = live;
    gate.focused = false;
    assert!(!gate.is_live(), "unfocused");
    assert_eq!(gate.aim(Some(rect), center), ZapperAim::Offscreen);
    let mut gate = live;
    gate.config_open = true;
    assert!(!gate.is_live(), "config window open");
    let mut gate = live;
    gate.home_open = true;
    assert!(!gate.is_live(), "Home View open");
    let mut gate = live;
    gate.paused = true;
    assert!(!gate.is_live(), "paused");
    let mut gate = live;
    gate.rewinding = true;
    assert!(!gate.is_live(), "rewinding");
    let mut gate = live;
    gate.halted = true;
    assert!(!gate.is_live(), "halted");
    let mut gate = live;
    gate.running = false;
    assert!(!gate.is_live(), "not running");
    let mut gate = live;
    gate.pointer_over_gui = true;
    assert!(!gate.is_live(), "pointer over a GUI surface");
    assert_eq!(
        gate.aim(Some(rect), center),
        ZapperAim::Offscreen,
        "no light is sensed behind a GUI surface"
    );
    // A live gate without a presented rect still aims off-screen.
    assert_eq!(live.aim(None, center), ZapperAim::Offscreen);
}

#[test]
fn a_stale_geometry_stamp_never_trusts_the_cached_rect() {
    let rect = egui::Rect::from_min_size(egui::pos2(0.0, 0.0), egui::vec2(512.0, 480.0));
    let presented = FrameGeometryStamp {
        viewport: egui::Rect::from_min_size(egui::pos2(0.0, 0.0), egui::vec2(800.0, 600.0)),
        pixels_per_point: 1.0,
        zoom: Zoom::Fit,
        fullscreen: false,
    };
    // Same inputs: the presented rect is current.
    assert_eq!(
        current_displayed_rect(Some(rect), Some(presented), Some(presented)),
        Some(rect)
    );
    // Any geometry input changing makes the cached rect stale until
    // the next presentation, so aim/trigger resolve off-screen.
    for changed in [
        FrameGeometryStamp {
            viewport: egui::Rect::from_min_size(egui::pos2(0.0, 0.0), egui::vec2(1024.0, 600.0)),
            ..presented
        },
        FrameGeometryStamp {
            pixels_per_point: 2.0,
            ..presented
        },
        FrameGeometryStamp {
            zoom: Zoom::Fixed(2),
            ..presented
        },
        FrameGeometryStamp {
            fullscreen: true,
            ..presented
        },
    ] {
        assert_eq!(
            current_displayed_rect(Some(rect), Some(presented), Some(changed)),
            None,
            "stale stamp {changed:?}"
        );
    }
    // Nothing presented (or nothing current yet) is never trusted.
    assert_eq!(
        current_displayed_rect(Some(rect), None, Some(presented)),
        None
    );
    assert_eq!(
        current_displayed_rect(Some(rect), Some(presented), None),
        None
    );
    assert_eq!(
        current_displayed_rect(None, Some(presented), Some(presented)),
        None
    );
}

fn zapper_cursor_pixel(image: &egui::CustomCursorImage, x: u16, y: u16) -> [u8; 4] {
    let index = (usize::from(y) * usize::from(image.size[0]) + usize::from(x)) * 4;
    image.rgba[index..index + 4].try_into().expect("RGBA pixel")
}

#[test]
fn zapper_cursor_is_32_logical_points_with_a_centered_hotspot() {
    let image = zapper_cursor_image(1.0);
    assert_eq!(image.size, [32, 32]);
    assert_eq!(image.hotspot, [16, 16]);
    assert_eq!(image.rgba.len(), 32 * 32 * 4);
    assert_eq!(
        zapper_cursor_pixel(&image, 16, 16),
        [0, 0, 0, 0],
        "the hotspot sits in the transparent center gap"
    );
}

#[test]
fn zapper_cursor_has_light_arms_dark_outline_and_center_gap() {
    let light = [255, 255, 255, 255];
    let dark = [0, 0, 0, 255];
    let clear = [0, 0, 0, 0];
    let image = zapper_cursor_image(1.0);
    // Light arms: the horizontal arm rows and the vertical arm columns,
    // away from the canvas edges and the center.
    for (x, y) in [(8, 15), (8, 16), (20, 15), (15, 8), (16, 8), (15, 20)] {
        assert_eq!(
            zapper_cursor_pixel(&image, x, y),
            light,
            "light arm at {x},{y}"
        );
    }
    // Dark outline: one logical point around the arms and their end caps.
    for (x, y) in [
        (8, 14),
        (8, 17),
        (14, 8),
        (17, 8),
        (2, 15),
        (13, 16),
        (29, 15),
    ] {
        assert_eq!(
            zapper_cursor_pixel(&image, x, y),
            dark,
            "outline at {x},{y}"
        );
    }
    // Transparent: beyond the outline, the corners, and the whole
    // 4x4 center gap the hotspot sits in.
    for (x, y) in [
        (8, 13),
        (1, 15),
        (0, 0),
        (14, 14),
        (15, 15),
        (16, 16),
        (17, 17),
        (17, 14),
    ] {
        assert_eq!(zapper_cursor_pixel(&image, x, y), clear, "clear at {x},{y}");
    }
}

#[test]
fn zapper_cursor_scales_with_pixels_per_point() {
    // (pixels_per_point, physical size, hotspot) written out from the
    // 32x32 logical canvas: size = round(32 * scale), hotspot =
    // round(16 * scale) (the logical half-size scaled the same way,
    // not the floored half of the physical size: 35 at 1.1 -> 18).
    for (scale, size, hotspot) in [
        (0.5, 16, 8),
        (1.0, 32, 16),
        (1.25, 40, 20),
        (1.5, 48, 24),
        (2.0, 64, 32),
        (1.1, 35, 18),
    ] {
        let image = zapper_cursor_image(scale);
        assert_eq!(image.size, [size, size], "scale {scale}");
        assert_eq!(image.hotspot, [hotspot, hotspot], "scale {scale}");
        assert_eq!(
            image.rgba.len(),
            usize::from(size) * usize::from(size) * 4,
            "scale {scale}"
        );
        assert_eq!(
            zapper_cursor_pixel(&image, hotspot, hotspot),
            [0, 0, 0, 0],
            "center gap at the hotspot under scale {scale}"
        );
        assert!(
            image
                .rgba
                .as_chunks::<4>()
                .0
                .contains(&[255, 255, 255, 255]),
            "light arms survive scaling at {scale}"
        );
    }
    // A doubled scale doubles the arm coordinates from the 1x canvas.
    let doubled = zapper_cursor_image(2.0);
    assert_eq!(zapper_cursor_pixel(&doubled, 16, 30), [255, 255, 255, 255]);
    assert_eq!(zapper_cursor_pixel(&doubled, 16, 28), [0, 0, 0, 255]);
    // Degenerate tiny scales: the rounded hotspot is clamped to the
    // physical bounds (edge - 1) so it stays inside the bitmap, e.g.
    // at 0.04 round(16 * 0.04) = 1 would fall outside the 1-pixel edge.
    for (scale, size, hotspot) in [(0.01, 1, 0), (0.02, 1, 0), (0.04, 1, 0), (0.1, 3, 2)] {
        let image = zapper_cursor_image(scale);
        assert_eq!(image.size, [size, size], "scale {scale}");
        assert_eq!(image.hotspot, [hotspot, hotspot], "scale {scale}");
        assert_eq!(
            image.rgba.len(),
            usize::from(size) * usize::from(size) * 4,
            "scale {scale}"
        );
        assert!(
            image.hotspot[0] < size && image.hotspot[1] < size,
            "hotspot stays inside the {size}-pixel bitmap at scale {scale}"
        );
    }
    // A non-positive or non-finite scale falls back to 1.0 rather than
    // minting a broken bitmap.
    for scale in [0.0, -1.0, f32::NAN, f32::INFINITY] {
        let image = zapper_cursor_image(scale);
        assert_eq!(image.size, [32, 32], "scale {scale}");
        assert_eq!(image.hotspot, [16, 16], "scale {scale}");
    }
}

#[test]
fn zapper_cursor_cache_reuses_one_image_until_the_scale_changes() {
    let mut cache = ZapperCursorCache::default();
    let at_one = cache.image_for(1.0);
    let still_one = cache.image_for(1.0);
    assert!(
        std::sync::Arc::ptr_eq(&at_one.rgba, &still_one.rgba),
        "an unchanged scale reuses the same Arc so backends do not re-upload"
    );
    let at_two = cache.image_for(2.0);
    assert!(!std::sync::Arc::ptr_eq(&at_one.rgba, &at_two.rgba));
    assert_eq!(at_two.size, [64, 64]);
    let still_two = cache.image_for(2.0);
    assert!(std::sync::Arc::ptr_eq(&at_two.rgba, &still_two.rgba));
    // Returning to a previous scale mints a new image rather than
    // resurrecting the dropped one.
    let back_at_one = cache.image_for(1.0);
    assert!(!std::sync::Arc::ptr_eq(&at_two.rgba, &back_at_one.rgba));
    assert_eq!(back_at_one.size, [32, 32]);
}

fn pointer_button(pos: egui::Pos2, pressed: bool, button: egui::PointerButton) -> egui::Event {
    egui::Event::PointerButton {
        pos,
        button,
        pressed,
        modifiers: egui::Modifiers::default(),
    }
}

fn primary_press(pos: egui::Pos2) -> egui::Event {
    pointer_button(pos, true, egui::PointerButton::Primary)
}

fn primary_release(pos: egui::Pos2) -> egui::Event {
    pointer_button(pos, false, egui::PointerButton::Primary)
}

#[test]
fn zapper_fresh_press_inside_fires_once_per_press_not_per_hold() {
    let rect = egui::Rect::from_min_size(egui::pos2(100.0, 50.0), egui::vec2(512.0, 480.0));
    let center = rect.center();
    // The press pass fires and leaves the button down.
    let (fire, down) = zapper_trigger_for_pass(&[primary_press(center)], Some(rect), true, false);
    assert!(fire, "a fresh press inside the picture fires");
    assert!(down);
    // Held passes afterwards (no new press event, or a repeated one
    // while still down) never refire: holding must not autofire.
    let (fire, down) = zapper_trigger_for_pass(&[], Some(rect), true, down);
    assert!(!fire, "a held button does not autofire");
    assert!(down);
    let (fire, _) = zapper_trigger_for_pass(&[primary_press(center)], Some(rect), true, down);
    assert!(!fire, "a press event while already down is not fresh");
    // Release, then a fresh press inside fires again.
    let (fire, down) = zapper_trigger_for_pass(&[primary_release(center)], Some(rect), true, down);
    assert!(!fire);
    assert!(!down);
    let (fire, _) = zapper_trigger_for_pass(&[primary_press(center)], Some(rect), true, down);
    assert!(fire, "release and repress inside fires again");
}

#[test]
fn zapper_dragging_a_held_pointer_into_the_picture_never_fires() {
    let rect = egui::Rect::from_min_size(egui::pos2(100.0, 50.0), egui::vec2(512.0, 480.0));
    let outside = egui::pos2(rect.min.x - 5.0, rect.center().y);
    let center = rect.center();
    // Press outside: no fire, but the button is now down.
    let (fire, down) = zapper_trigger_for_pass(&[primary_press(outside)], Some(rect), true, false);
    assert!(!fire, "a press outside the picture does not fire");
    assert!(down);
    // Dragging in (moves only, then even a stray press event while
    // held) never fires: only the press's starting position counts.
    let (fire, down) =
        zapper_trigger_for_pass(&[egui::Event::PointerMoved(center)], Some(rect), true, down);
    assert!(!fire, "dragging a held pointer in does not fire");
    assert!(down);
    let (fire, down) = zapper_trigger_for_pass(&[primary_press(center)], Some(rect), true, down);
    assert!(!fire, "still-held press after drag-in is not fresh");
    // Release inside, then press inside: fires.
    let (fire, down) = zapper_trigger_for_pass(&[primary_release(center)], Some(rect), true, down);
    assert!(!fire);
    assert!(!down);
    let (fire, _) = zapper_trigger_for_pass(&[primary_press(center)], Some(rect), true, down);
    assert!(fire);
}

#[test]
fn zapper_press_on_the_far_edge_or_without_a_rect_does_not_fire() {
    let rect = egui::Rect::from_min_size(egui::pos2(100.0, 50.0), egui::vec2(512.0, 480.0));
    // Exactly on the far edge is outside for the aim mapping, so it
    // is outside for the trigger too (one shared inside test).
    let edge = egui::pos2(rect.max.x, rect.center().y);
    let (fire, down) = zapper_trigger_for_pass(&[primary_press(edge)], Some(rect), true, false);
    assert!(!fire, "the far edge is outside the picture");
    assert!(down, "the press still marks the button down");
    let (fire, _) = zapper_trigger_for_pass(&[primary_press(rect.center())], None, true, false);
    assert!(!fire, "no presented picture, no fire");
}

#[test]
fn zapper_press_while_frozen_is_never_queued_past_the_freeze() {
    let rect = egui::Rect::from_min_size(egui::pos2(100.0, 50.0), egui::vec2(512.0, 480.0));
    let center = rect.center();
    // Press while frozen (paused, rewinding, config open, unfocused:
    // the caller folds `zapper_aim_is_live` into `can_fire`): inert,
    // but the down state is tracked.
    let (fire, down) = zapper_trigger_for_pass(&[primary_press(center)], Some(rect), false, false);
    assert!(!fire, "a press during a freeze does not fire");
    assert!(down, "the press is still tracked as down");
    // Resumed, still holding: nothing fires late — no click is queued
    // across the freeze.
    let (fire, down) = zapper_trigger_for_pass(&[], Some(rect), true, down);
    assert!(
        !fire,
        "resumed gameplay needs a fresh press, not the frozen one"
    );
    assert!(down);
    // Release during a later freeze, press after resume: fires, so
    // the down state tracked through freezes stays truthful.
    let (fire, down) = zapper_trigger_for_pass(&[primary_release(center)], Some(rect), false, down);
    assert!(!fire);
    assert!(!down, "a release during a freeze is not forgotten");
    let (fire, _) = zapper_trigger_for_pass(&[primary_press(center)], Some(rect), true, down);
    assert!(fire, "a fresh press after the freeze fires");
}

#[test]
fn zapper_trigger_gate_inherits_every_aim_freeze_and_the_unfocused_gate() {
    // The caller's `can_fire` is the one `ZapperLiveGate` (plus the
    // popup/press-over-GUI checks); drive the press decision with the
    // gate directly so each suppressing state (including unfocused,
    // which the headless harness cannot reproduce) is covered here.
    let rect = egui::Rect::from_min_size(egui::pos2(100.0, 50.0), egui::vec2(512.0, 480.0));
    let press = [primary_press(rect.center())];
    let (fire, _) =
        zapper_trigger_for_pass(&press, Some(rect), live_zapper_gate().is_live(), false);
    assert!(fire, "live gameplay fires");
    let closed_gates = [
        ZapperLiveGate {
            zapper_selected: false,
            ..live_zapper_gate()
        },
        ZapperLiveGate {
            focused: false,
            ..live_zapper_gate()
        },
        ZapperLiveGate {
            config_open: true,
            ..live_zapper_gate()
        },
        ZapperLiveGate {
            home_open: true,
            ..live_zapper_gate()
        },
        ZapperLiveGate {
            paused: true,
            ..live_zapper_gate()
        },
        ZapperLiveGate {
            rewinding: true,
            ..live_zapper_gate()
        },
        ZapperLiveGate {
            halted: true,
            ..live_zapper_gate()
        },
        ZapperLiveGate {
            running: false,
            ..live_zapper_gate()
        },
        ZapperLiveGate {
            pointer_over_gui: true,
            ..live_zapper_gate()
        },
    ];
    for gate in closed_gates {
        let (fire, down) = zapper_trigger_for_pass(&press, Some(rect), gate.is_live(), false);
        assert!(!fire, "every non-live gate suppresses the trigger");
        assert!(down, "the suppressed press still tracks the button");
    }
}

#[test]
fn zapper_only_the_primary_button_drives_the_trigger() {
    let rect = egui::Rect::from_min_size(egui::pos2(100.0, 50.0), egui::vec2(512.0, 480.0));
    let center = rect.center();
    for button in [egui::PointerButton::Secondary, egui::PointerButton::Middle] {
        let (fire, down) = zapper_trigger_for_pass(
            &[pointer_button(center, true, button)],
            Some(rect),
            true,
            false,
        );
        assert!(!fire, "{button:?} never fires the Zapper");
        assert!(!down, "{button:?} does not mark the primary button down");
    }
    // A secondary press while the primary is held neither fires nor
    // disturbs the tracked primary state.
    let (fire, down) = zapper_trigger_for_pass(
        &[pointer_button(center, true, egui::PointerButton::Secondary)],
        Some(rect),
        true,
        true,
    );
    assert!(!fire);
    assert!(down);
}

#[test]
fn the_menu_bar_is_never_revealed_outside_fullscreen() {
    assert!(!menu_revealed(
        false,
        Some(egui::pos2(50.0, 1.0)),
        true,
        true,
        Some(menu_bar_rect())
    ));
}

#[test]
fn the_pointer_in_the_top_strip_reveals_the_menu_bar() {
    assert!(menu_revealed(
        true,
        Some(egui::pos2(50.0, 1.0)),
        false,
        false,
        None
    ));
    assert!(!menu_revealed(
        true,
        Some(egui::pos2(50.0, 50.0)),
        false,
        false,
        None
    ));
}

#[test]
fn holding_alt_reveals_the_menu_bar() {
    assert!(menu_revealed(
        true,
        Some(egui::pos2(50.0, 500.0)),
        true,
        false,
        None
    ));
    assert!(!menu_revealed(
        true,
        Some(egui::pos2(50.0, 500.0)),
        false,
        false,
        None
    ));
}

#[test]
fn an_open_popup_keeps_the_menu_bar_revealed() {
    assert!(menu_revealed(
        true,
        Some(egui::pos2(50.0, 500.0)),
        false,
        true,
        None
    ));
}

#[test]
fn the_pointer_over_the_bar_keeps_it_revealed() {
    assert!(menu_revealed(
        true,
        Some(egui::pos2(50.0, 10.0)),
        false,
        false,
        Some(menu_bar_rect())
    ));
    assert!(!menu_revealed(
        true,
        Some(egui::pos2(50.0, 30.0)),
        false,
        false,
        Some(menu_bar_rect())
    ));
}

#[test]
fn a_gone_pointer_hides_the_menu_bar() {
    assert!(!menu_revealed(true, None, false, false, None));
}

#[test]
fn escape_leaves_fullscreen_when_nothing_consumed_it() {
    assert!(escape_leaves_fullscreen(true, false, false, false, false));
}

#[test]
fn escape_never_enters_fullscreen() {
    assert!(!escape_leaves_fullscreen(false, false, false, false, false));
}

#[test]
fn escape_that_closed_the_attribution_modal_does_not_leave_fullscreen() {
    assert!(!escape_leaves_fullscreen(true, true, false, false, false));
}

#[test]
fn escape_that_closed_a_menu_popup_does_not_leave_fullscreen() {
    assert!(!escape_leaves_fullscreen(true, false, true, false, false));
}

#[test]
fn escape_consumed_by_a_config_surface_does_not_leave_fullscreen() {
    assert!(!escape_leaves_fullscreen(true, false, false, true, false));
}

#[test]
fn escape_that_cancels_a_home_removal_confirmation_does_not_leave_fullscreen() {
    assert!(!escape_leaves_fullscreen(true, false, false, false, true));
}

#[test]
fn the_hotkeys_window_consumes_escape_but_the_input_and_rewind_windows_do_not() {
    let mut config = ConfigWindowState::default();
    config.open(ConfigWindow::Input);
    assert!(!config.consumes_escape());
    config.open(ConfigWindow::Hotkeys);
    assert!(config.consumes_escape());
    config.open(ConfigWindow::Rewind);
    assert!(!config.consumes_escape());
}

#[test]
fn an_armed_capture_consumes_escape_in_any_window() {
    let mut config = ConfigWindowState::default();
    config.open(ConfigWindow::Input);
    config.capture = Some(CaptureRequest::Hotkey(HotkeyCommand::Mute));
    assert!(config.consumes_escape());
}

#[test]
fn fit_fills_a_fullscreen_monitor_with_the_largest_aspect_preserving_picture() {
    let monitor = egui::Rect::from_min_size(egui::pos2(0.0, 0.0), egui::vec2(1920.0, 1080.0));
    let rect = frame_rect(monitor, Zoom::Fit, 1.0);

    assert_eq!(rect.center(), monitor.center());
    // A 16:9 monitor is wider than the 4:3 frame, so height is limiting.
    assert!((rect.height() - monitor.height()).abs() < 0.01);
    assert!((rect.width() - 1080.0 * FRAME_WIDTH as f32 / FRAME_HEIGHT as f32).abs() < 0.01);
}

#[test]
fn a_fixed_zoom_in_fullscreen_stays_exact_and_centered() {
    let monitor = egui::Rect::from_min_size(egui::pos2(100.0, 50.0), egui::vec2(1920.0, 1080.0));
    let rect = frame_rect(monitor, Zoom::Fixed(3), 1.0);

    assert_eq!(rect.center(), monitor.center());
    assert!((rect.width() - 768.0).abs() < 0.01);
    assert!((rect.height() - 720.0).abs() < 0.01);
}

#[test]
fn a_fixed_zoom_in_fullscreen_never_queues_a_window_resize() {
    assert!(!queues_zoom_resize(Zoom::Fixed(3), true));
    assert!(queues_zoom_resize(Zoom::Fixed(3), false));
    assert!(!queues_zoom_resize(Zoom::Fit, true));
    assert!(!queues_zoom_resize(Zoom::Fit, false));
}

#[test]
fn leaving_fullscreen_restores_the_size_from_before_it() {
    let mut size = WindowedSize::default();
    // Every windowed pass saves the latest size; the last one before the
    // excursion is what comes back.
    assert_eq!(size.observe(false, egui::vec2(1024.0, 768.0)), None);
    assert_eq!(size.observe(false, egui::vec2(800.0, 600.0)), None);
    assert_eq!(size.observe(true, egui::vec2(1920.0, 1080.0)), None);
    assert_eq!(size.observe(true, egui::vec2(1920.0, 1080.0)), None);
    assert_eq!(
        size.observe(false, egui::vec2(1920.0, 1080.0)),
        Some(egui::vec2(800.0, 600.0))
    );
    // Restored once: later windowed passes change nothing.
    assert_eq!(size.observe(false, egui::vec2(800.0, 600.0)), None);
}

#[test]
fn an_os_initiated_fullscreen_exit_restores_the_same_size() {
    // Nothing calls a toggle on the way out: the viewport flag flips.
    let mut size = WindowedSize::default();
    size.observe(false, egui::vec2(640.0, 480.0));
    assert_eq!(size.observe(true, egui::vec2(1920.0, 1080.0)), None);
    assert_eq!(
        size.observe(false, egui::vec2(1920.0, 1080.0)),
        Some(egui::vec2(640.0, 480.0))
    );
}

#[test]
fn entering_without_an_explicit_remember_still_restores() {
    // No toggle path ran before the viewport reported fullscreen, yet the
    // windowed pass already saved the size.
    let mut size = WindowedSize::default();
    size.observe(false, egui::vec2(900.0, 700.0));
    size.observe(true, egui::vec2(1600.0, 900.0));
    assert_eq!(
        size.observe(false, egui::vec2(1600.0, 900.0)),
        Some(egui::vec2(900.0, 700.0))
    );
}

#[test]
fn a_new_fullscreen_excursion_remembers_the_new_size() {
    let mut size = WindowedSize::default();
    size.observe(false, egui::vec2(800.0, 600.0));
    size.observe(true, egui::vec2(1920.0, 1080.0));
    size.observe(false, egui::vec2(1920.0, 1080.0));

    size.observe(false, egui::vec2(1024.0, 768.0));
    size.observe(true, egui::vec2(1920.0, 1080.0));
    assert_eq!(
        size.observe(false, egui::vec2(1920.0, 1080.0)),
        Some(egui::vec2(1024.0, 768.0))
    );
}

fn test_texture() -> TextureHandle {
    Context::default().load_texture(
        "test",
        ColorImage::filled([1, 1], Color32::BLACK),
        TextureOptions::NEAREST,
    )
}

/// A minimal valid iNES image: NROM, one 16 KiB PRG page, no CHR.
fn test_rom_image() -> Vec<u8> {
    let mut image = vec![0x4e, 0x45, 0x53, 0x1a, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0];
    image.extend(std::iter::repeat_n(0u8, 16 * 1024));
    image
}

fn test_ines() -> INesFile {
    INesFile::new(test_rom_image()).expect("minimal test ROM is valid")
}

fn chosen(file_name: &str, rom: Result<INesFile, String>) -> LoadInput {
    LoadInput::Chosen {
        file_name: file_name.to_owned(),
        rom_path: None,
        rom,
    }
}

/// A running session whose stored ROM path is `rom_path` (the file itself
/// need not exist unless a test drives canonicalization or IO).
fn running_state_at(rom_path: &std::path::Path) -> LoadState {
    LoadState::empty().with_load_input(
        LoadInput::Chosen {
            file_name: rom_display_name(rom_path),
            rom_path: Some(rom_path.to_path_buf()),
            rom: Ok(test_ines()),
        },
        audio::DEFAULT_SAMPLE_RATE,
        test_texture,
    )
}

/// A second valid ROM image (one PRG byte differs, so its hash differs):
/// the "different ROM" a switching load must move to.
fn alt_rom_image() -> Vec<u8> {
    let mut image = test_rom_image();
    image[116] = 0x42;
    image
}

/// A running session built from `ines` but identified by `rom_path`.
fn running_state_with(rom_path: &std::path::Path, ines: INesFile) -> LoadState {
    LoadState::empty().with_load_input(
        LoadInput::Chosen {
            file_name: rom_display_name(rom_path),
            rom_path: Some(rom_path.to_path_buf()),
            rom: Ok(ines),
        },
        audio::DEFAULT_SAMPLE_RATE,
        test_texture,
    )
}

static SAVE_STATE_DIR_COUNTER: std::sync::atomic::AtomicUsize =
    std::sync::atomic::AtomicUsize::new(0);

/// A unique empty directory under the temp dir for one save-state test.
fn temp_save_dir(tag: &str) -> std::path::PathBuf {
    let unique = SAVE_STATE_DIR_COUNTER.fetch_add(1, std::sync::atomic::Ordering::SeqCst);
    let dir = std::env::temp_dir().join(format!(
        "nes_gui_save_state_{}_{tag}_{unique}",
        std::process::id()
    ));
    let _ = std::fs::remove_dir_all(&dir);
    std::fs::create_dir_all(&dir).unwrap();
    dir
}

/// Records emitted audio chunks through shared state, so a test can
/// inspect them after `step_frame` returns.
#[derive(Clone, Default)]
struct RecordingSink {
    chunks: Rc<RefCell<Vec<Vec<f32>>>>,
    stereo_chunks: Rc<RefCell<Vec<Vec<f32>>>>,
    muted: Rc<Cell<bool>>,
    width: Rc<Cell<f32>>,
    discarded: Rc<Cell<usize>>,
}

impl LiveAudio for RecordingSink {
    fn push(&mut self, chunk: &[f32]) {
        self.chunks.borrow_mut().push(chunk.to_vec());
    }

    fn push_stereo(&mut self, chunk: &[f32]) {
        self.stereo_chunks.borrow_mut().push(chunk.to_vec());
    }

    fn set_muted(&mut self, muted: bool) {
        self.muted.set(muted);
    }

    fn set_stereo_width(&mut self, width: f32) {
        self.width.set(width);
    }

    fn discard(&mut self) {
        self.discarded.set(self.discarded.get() + 1);
    }
}

fn audio_output() -> (AudioOutput, RecordingSink) {
    let sink = RecordingSink::default();
    (AudioOutput::new(Box::new(sink.clone())), sink)
}

fn running_state() -> LoadState {
    LoadState::empty().with_load_input(
        chosen("game.nes", Ok(test_ines())),
        audio::DEFAULT_SAMPLE_RATE,
        test_texture,
    )
}

#[test]
fn a_rom_load_builds_the_machine_at_the_chosen_apu_sample_rate() {
    let state = LoadState::empty().with_load_input(
        chosen("game.nes", Ok(test_ines())),
        22_050,
        test_texture,
    );

    let LoadState::Running { machine, .. } = &state else {
        panic!("expected a running machine");
    };
    assert_eq!(machine.mcu().apu().sample_rate(), 22_050);
}

#[test]
fn the_default_config_loads_a_game_at_48k() {
    let config = AudioConfig::default();
    assert_eq!(config.sample_rate(), 48_000);

    let state = LoadState::empty().with_load_input(
        chosen("game.nes", Ok(test_ines())),
        config.sample_rate(),
        test_texture,
    );

    let LoadState::Running { machine, .. } = &state else {
        panic!("expected a running machine");
    };
    assert_eq!(machine.mcu().apu().sample_rate(), 48_000);
}

fn machine_clock(state: &LoadState) -> u64 {
    match state {
        LoadState::Running { machine, .. } => machine.clock_cycles(),
        LoadState::Empty { .. } => panic!("expected a running machine"),
    }
}

/// The display name of the ROM the machine is running, when one is
/// loaded (test-local replacement for the deleted app helper, whose
/// only production caller was the Recent Save States registry).
fn loaded_rom_name(app: &NesGuiApp) -> Option<String> {
    match &app.load {
        LoadState::Running {
            rom_path: Some(path),
            ..
        } => Some(rom_display_name(path)),
        _ => None,
    }
}

fn machine_apu_rate(state: &LoadState) -> u32 {
    match state {
        LoadState::Running { machine, .. } => machine.mcu().apu().sample_rate(),
        LoadState::Empty { .. } => panic!("expected a running machine"),
    }
}

/// The real restore step the app passes into the transaction.
fn restore_snapshot(machine: &mut NesGuiMachine, snapshot: &str) -> Result<(), String> {
    load_state_json(machine, snapshot).map_err(|error| error.to_string())
}

#[test]
fn a_live_rate_change_rebuilds_the_machine_and_stream_together() {
    let mut state = running_state();
    run_frames(&mut state, 24);
    let frame = emulated_frame(&state);
    let clock = machine_clock(&state);
    let (old_output, old_sink) = audio_output();
    let mut audio = GuiAudio::new();
    audio.ensure_open(48_000, || Ok(old_output));
    let mut config = AudioConfig::default();
    let palette = PaletteState::default();
    let opened = Rc::new(Cell::new(0));
    let opened_seen = opened.clone();

    let outcome = apply_sample_rate_setting(
        &mut state,
        &mut audio,
        &mut config,
        &palette,
        96_000,
        move |_mode, rate| {
            opened_seen.set(rate);
            let (output, _sink) = audio_output();
            Ok(output)
        },
        restore_snapshot,
    );

    assert!(
        matches!(outcome, CommitOutcome::AppliedOnly(_)),
        "no settings file, so the change applies only for the session: {outcome:?}"
    );
    assert_eq!(opened.get(), 96_000, "the sink is asked for the new rate");
    assert_eq!(audio.sample_rate(), Some(96_000));
    assert_eq!(config.sample_rate(), 96_000);
    assert_eq!(machine_apu_rate(&state), 96_000);
    assert_eq!(emulated_frame(&state), frame, "same frame position");
    assert_eq!(machine_clock(&state), clock, "same emulated clock");
    assert_eq!(
        old_sink.discarded.get(),
        1,
        "queued old-rate audio is dropped"
    );

    run_frames(&mut state, 1);
    assert_eq!(emulated_frame(&state), frame + 1, "the game continues");
}

#[test]
fn a_live_rate_change_leaves_the_next_frame_deadline_untouched() {
    // The swap rebuilds the machine and the stream but must not re-arm or
    // flush the pacer: the next frame stays due at the same deadline, so
    // no catch-up burst follows. The pacer is a separate value in the app
    // loop, so this is the closest seam the headless tests have; a full
    // `update` pass needs a real `eframe::Frame`.
    let mut state = running_state();
    run_frames(&mut state, 24);
    let (old_output, _sink) = audio_output();
    let mut audio = GuiAudio::new();
    audio.ensure_open(48_000, || Ok(old_output));
    let mut config = AudioConfig::default();
    let palette = PaletteState::default();

    let now = Instant::now();
    let mut pacer = FramePacer::new(now);
    assert_eq!(pacer.steps(now), 1, "the first frame is due immediately");
    let deadline = pacer.time_until_next(now);
    assert_eq!(deadline, FRAME_DURATION);

    let outcome = apply_sample_rate_setting(
        &mut state,
        &mut audio,
        &mut config,
        &palette,
        96_000,
        |_mode, _rate| {
            let (output, _sink) = audio_output();
            Ok(output)
        },
        restore_snapshot,
    );

    assert!(
        matches!(outcome, CommitOutcome::AppliedOnly(_)),
        "no settings file, so the change applies only for the session: {outcome:?}"
    );
    assert_eq!(
        pacer.time_until_next(now),
        deadline,
        "the swap must not move the next frame deadline"
    );
    assert_eq!(pacer.steps(now), 0, "no frame is due yet");
    assert_eq!(
        pacer.steps(now + deadline),
        1,
        "exactly one frame is due at the deadline: no catch-up burst"
    );
}

#[test]
fn a_live_rate_change_keeps_the_rewind_buffer_usable() {
    let mut state = running_state();
    run_frames(&mut state, 120);
    assert_eq!(buffered_entries(&state), 10);
    let mut audio = GuiAudio::new();
    let (output, _sink) = audio_output();
    audio.ensure_open(48_000, || Ok(output));
    let mut config = AudioConfig::default();
    let palette = PaletteState::default();

    let outcome = apply_sample_rate_setting(
        &mut state,
        &mut audio,
        &mut config,
        &palette,
        22_050,
        |_mode, _rate| {
            let (output, _sink) = audio_output();
            Ok(output)
        },
        restore_snapshot,
    );

    assert!(
        matches!(outcome, CommitOutcome::AppliedOnly(_)),
        "no settings file, so the change applies only for the session: {outcome:?}"
    );
    assert_eq!(buffered_entries(&state), 10, "entries survive the swap");
    assert!(state.enter_rewind());
    assert_eq!(state.rewind_preview_frame(), Some(120));
    assert!(state.step_rewind());
    assert!(
        state.commit_rewind(),
        "an entry saved at the old rate restores best-effort"
    );
    assert_eq!(emulated_frame(&state), 60);
}

#[test]
fn a_failed_restore_keeps_the_old_machine_stream_and_rate() {
    let mut state = running_state();
    run_frames(&mut state, 24);
    let frame = emulated_frame(&state);
    let clock = machine_clock(&state);
    let (old_output, old_sink) = audio_output();
    let mut audio = GuiAudio::new();
    audio.ensure_open(48_000, || Ok(old_output));
    let store = test_support::write_store("restore_fail", "[audio]\nsample_rate = 48000\n");
    let mut config = AudioConfig::load_from(Some(store.clone()));
    let palette = PaletteState::default();

    let outcome = apply_sample_rate_setting(
        &mut state,
        &mut audio,
        &mut config,
        &palette,
        96_000,
        |_mode, _rate| {
            let (output, _sink) = audio_output();
            Ok(output)
        },
        |_machine, _snapshot| Err("injected restore failure".to_owned()),
    );

    assert!(matches!(outcome, CommitOutcome::Rejected(_)), "{outcome:?}");
    assert_eq!(config.sample_rate(), 48_000, "the dropdown reverts");
    assert_eq!(
        audio.sample_rate(),
        Some(48_000),
        "the old stream rate stays"
    );
    assert_eq!(machine_apu_rate(&state), 48_000, "the old machine stays");
    assert_eq!(emulated_frame(&state), frame);
    assert_eq!(machine_clock(&state), clock);
    assert!(
        audio
            .status_text("Loaded: game.nes".to_owned())
            .contains("injected restore failure")
    );
    let persisted = std::fs::read_to_string(&store).unwrap();
    assert!(persisted.contains("sample_rate = 48000"), "{persisted}");
    assert_eq!(old_sink.discarded.get(), 0, "nothing was dropped");
    audio.output_mut().unwrap().push_samples(&[1.0; 1024]);
    assert!(
        !old_sink.chunks.borrow().is_empty(),
        "the old stream still receives audio"
    );
    test_support::cleanup(&store);
}

#[test]
fn a_failed_stream_reopen_keeps_the_old_machine_stream_and_rate() {
    let mut state = running_state();
    run_frames(&mut state, 24);
    let frame = emulated_frame(&state);
    let (old_output, old_sink) = audio_output();
    let mut audio = GuiAudio::new();
    audio.ensure_open(48_000, || Ok(old_output));
    let store = test_support::write_store("stream_fail", "[audio]\nsample_rate = 48000\n");
    let mut config = AudioConfig::load_from(Some(store.clone()));
    let palette = PaletteState::default();

    let outcome = apply_sample_rate_setting(
        &mut state,
        &mut audio,
        &mut config,
        &palette,
        96_000,
        |_mode, _rate| Err("no default cpal output device".to_owned()),
        restore_snapshot,
    );

    assert!(matches!(outcome, CommitOutcome::Rejected(_)), "{outcome:?}");
    assert_eq!(config.sample_rate(), 48_000, "the dropdown reverts");
    assert_eq!(
        audio.sample_rate(),
        Some(48_000),
        "the old stream rate stays"
    );
    assert_eq!(machine_apu_rate(&state), 48_000, "the old machine stays");
    assert_eq!(emulated_frame(&state), frame);
    assert!(
        audio
            .status_text("Loaded: game.nes".to_owned())
            .contains("no default cpal output device")
    );
    let persisted = std::fs::read_to_string(&store).unwrap();
    assert!(persisted.contains("sample_rate = 48000"), "{persisted}");
    assert_eq!(old_sink.discarded.get(), 0, "nothing was dropped");
    test_support::cleanup(&store);
}

#[test]
fn a_rate_choice_with_no_game_is_persisted_for_the_next_load() {
    let store = test_support::write_store("no_game", "");
    let mut config = AudioConfig::load_from(Some(store.clone()));
    let mut state = LoadState::empty();
    let mut audio = GuiAudio::new();
    let palette = PaletteState::default();

    let outcome = apply_sample_rate_setting(
        &mut state,
        &mut audio,
        &mut config,
        &palette,
        96_000,
        |_mode, _rate| panic!("nothing loaded: no stream is opened"),
        |_machine, _snapshot| panic!("nothing loaded: no machine is rebuilt"),
    );

    assert_eq!(outcome, CommitOutcome::Persisted);
    assert_eq!(config.sample_rate(), 96_000);
    let persisted = std::fs::read_to_string(&store).unwrap();
    assert!(persisted.contains("sample_rate = 96000"), "{persisted}");
    test_support::cleanup(&store);
}

/// The top-left RGBA pixel of the next rendered frame.
fn first_frame_pixel(state: &mut LoadState) -> [u8; 4] {
    let LoadState::Running { machine, .. } = state else {
        panic!("expected a running machine");
    };
    let output = machine.process_frame();
    output.frame[0..4]
        .try_into()
        .expect("the frame starts with a whole RGBA pixel")
}

#[test]
fn selecting_a_palette_recolors_the_next_frame() {
    let mut default_state = running_state();
    let default_pixel = first_frame_pixel(&mut default_state);

    let mut recolored = running_state();
    let mut palette = PaletteState::default();
    let (theme, _) = palette
        .select(PaletteSelection::Builtin(BuiltinPalette::DigitalPrime))
        .expect("a builtin resolves");
    recolored.set_color_theme(theme);

    assert_ne!(
        first_frame_pixel(&mut recolored),
        default_pixel,
        "the next rendered frame uses the chosen palette"
    );
}

#[test]
fn a_palette_chosen_before_a_load_reaches_the_new_machine() {
    let mut palette = PaletteState::default();
    palette
        .select(PaletteSelection::Builtin(BuiltinPalette::Magnum))
        .expect("a builtin resolves");

    let mut loaded = LoadState::empty().with_load_input(
        chosen("game.nes", Ok(test_ines())),
        audio::DEFAULT_SAMPLE_RATE,
        test_texture,
    );
    // The same helper load_rom calls: the new machine receives the active
    // palette after construction.
    apply_active_palette(&mut loaded, &palette);

    let mut default_state = running_state();
    assert_ne!(
        first_frame_pixel(&mut loaded),
        first_frame_pixel(&mut default_state)
    );
}

#[test]
fn setting_a_palette_with_nothing_loaded_is_a_no_op() {
    let mut state = LoadState::empty();

    state.set_color_theme(PaletteState::default().theme());

    assert!(matches!(state, LoadState::Empty { .. }));
}

#[test]
fn palette_status_appends_the_localized_reason() {
    let error = PaletteError::UnknownBuiltin("nope".to_owned());

    assert_eq!(
        palette_status("Loaded: game.nes".to_owned(), Some(&error)),
        "Loaded: game.nes | palette unavailable: Unknown builtin palette: nope"
    );
    assert_eq!(
        palette_status("Loaded: game.nes".to_owned(), None),
        "Loaded: game.nes"
    );
}

#[test]
fn a_halt_status_overlays_in_fullscreen() {
    let mut state = running_state();
    state.record_frame_result(ExecuteResult::Halt);
    let line = state.status_text();

    assert_eq!(
        fullscreen_overlay(true, &line, state.failure_text().as_deref()),
        Some("Halted: invalid instruction".to_owned())
    );
}

#[test]
fn a_stop_status_overlays_in_fullscreen() {
    let mut state = running_state();
    state.record_frame_result(ExecuteResult::Stop(7));
    let line = state.status_text();

    assert_eq!(
        fullscreen_overlay(true, &line, state.failure_text().as_deref()),
        Some("Stopped with code 7".to_owned())
    );
}

#[test]
fn a_load_failure_overlays_in_fullscreen() {
    let state = LoadState::empty().with_load_input(
        chosen("broken.nes", Err("invalid iNES header".to_owned())),
        audio::DEFAULT_SAMPLE_RATE,
        test_texture,
    );
    let line = state.status_text();

    assert_eq!(
        fullscreen_overlay(true, &line, state.failure_text().as_deref()),
        Some("Failed to load: invalid iNES header".to_owned())
    );
}

#[test]
fn a_normal_status_does_not_overlay_in_fullscreen() {
    let state = running_state();
    let line = state.status_text();

    assert_eq!(
        fullscreen_overlay(true, &line, state.failure_text().as_deref()),
        None
    );
}

#[test]
fn an_audio_reason_does_not_overlay_in_fullscreen() {
    let mut audio = GuiAudio::new();
    audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, || {
        Err("no default cpal output device".to_owned())
    });
    let state = running_state();
    let line = audio.status_text(state.status_text());

    assert!(
        line.contains("audio unavailable"),
        "the reason must be on the line for this test to bite"
    );
    assert_eq!(
        fullscreen_overlay(true, &line, state.failure_text().as_deref()),
        None
    );
}

#[test]
fn the_app_status_suffix_shows_latch_turbo_and_never_hold_turbo() {
    let mut app = NesGuiApp::with_loaded(loaded_configs_for_test());
    app.set_turbo_mode(PadPort::A, TurboMode::Latch);
    app.set_turbo_mode(PadPort::B, TurboMode::Hold);
    press_turbo(&mut app, PadPort::A, Button::A, 1);
    // A real Hold engagement on the Hold port: it may not surface,
    // because the suffix lists Latch-mode latches only.
    press_turbo(&mut app, PadPort::B, Button::B, 2);
    press_turbo(&mut app, PadPort::B, Button::B, 16);

    assert_eq!(
        app.turbo.status_suffix(),
        Some(" | Turbo: P1 A".to_string())
    );
    press_turbo(&mut app, PadPort::A, Button::A, 3);
    assert_eq!(
        app.turbo.status_suffix(),
        None,
        "Hold alone never earns the suffix"
    );
}

#[test]
fn a_pad_loss_while_rewinding_clears_its_port_and_other_edges_drop() {
    let mut app = NesGuiApp::with_loaded(loaded_configs_for_test());
    press_turbo(&mut app, PadPort::A, Button::A, 4);
    press_turbo(&mut app, PadPort::B, Button::B, 17);
    assert_eq!(app.turbo.step_frame().len(), 2, "both slots resolved on");

    app.apply_turbo_edges_while_frozen(
        vec![
            TurboSourceEdge::pressed(PadPort::A, Button::B, turbo_source(91)),
            TurboSourceEdge::pressed(PadPort::A, Button::B, turbo_source(92)),
            TurboSourceEdge::released(PadPort::B, Button::B, turbo_source(93)),
        ],
        vec![PadPort::B],
    );

    // P2's Hold is gone at once (a still-engaged B would re-press on the
    // next step), the dropped Engage/Press never engaged P1 B, and the
    // Disengage landed only as part of the Cancel clear.
    assert!(app.turbo.step_frame().is_empty());
}

fn key_event(key: Key, pressed: bool) -> egui::Event {
    egui::Event::Key {
        key,
        physical_key: None,
        pressed,
        repeat: false,
        modifiers: egui::Modifiers::NONE,
    }
}

/// Press a keyboard hold through the app's normal-play path: route it,
/// drain it into the resolver and forward it to the machine.
fn press_keyboard_key(app: &mut NesGuiApp, key: Key) {
    let routed = app
        .held_keys
        .route(&[key_event(key, true)], &app.input, false);
    let mut immediate = Vec::new();
    app.drain_key_input(routed, &mut immediate);
    app.load.forward_pad_edges(immediate);
}

/// A synthetic Turbo source identity for tests that drive the Turbo
/// module directly; distinct tags are distinct physical sources.
fn turbo_source(tag: u8) -> TurboSourceId {
    TurboSourceId::Gamepad(PadUuid::new([tag; 16]))
}

/// Drive one raw Turbo press edge into the app's Turbo module.
fn press_turbo(app: &mut NesGuiApp, port: PadPort, button: Button, tag: u8) {
    app.turbo
        .apply_source_edge(TurboSourceEdge::pressed(port, button, turbo_source(tag)));
}

#[test]
fn pausing_suspends_holds_and_resume_re_presses_them_with_turbo_preserved() {
    let mut app = NesGuiApp::with_loaded(loaded_configs_for_test());
    app.load = running_state();
    press_keyboard_key(&mut app, Key::ArrowRight);
    press_turbo(&mut app, PadPort::A, Button::A, 5);
    press_turbo(&mut app, PadPort::B, Button::B, 18);
    assert!(app.held_keys.any_held());

    assert!(app.toggle_pause());

    assert!(app.load.is_paused());
    assert!(!app.held_keys.any_held(), "the hold is suspended, not held");
    assert!(app.turbo.any_active(), "Latch and Hold survive the pause");

    assert!(app.toggle_pause());

    assert!(!app.load.is_paused());
    assert!(app.freeze.pending_key_resume());
    app.resume_pending_keys(|key| key == Key::ArrowRight);
    assert!(
        app.held_keys.any_held(),
        "still-held key re-presses on resume"
    );
    assert_eq!(
        app.turbo.step_frame(),
        vec![
            PadEdge::Press(PadPort::A, Button::A),
            PadEdge::Press(PadPort::B, Button::B),
        ],
        "preserved Turbo resolves again after resume"
    );

    // The re-press registered exactly one hold: its release reaches the
    // controller once and leaves nothing held.
    let released = app
        .held_keys
        .route(&[key_event(Key::ArrowRight, false)], &app.input, false);
    assert_eq!(
        released.edges,
        vec![PadEdge::Release(PadPort::A, Button::Right)]
    );
    assert!(!app.held_keys.any_held());
}

#[test]
fn a_key_released_while_paused_stays_released_on_resume() {
    let mut app = NesGuiApp::with_loaded(loaded_configs_for_test());
    app.load = running_state();
    press_keyboard_key(&mut app, Key::ArrowRight);
    assert!(app.toggle_pause());

    assert!(app.toggle_pause());
    // The key went up during the pause, so resume forgets it: no re-press,
    // and the late release event has nothing to end.
    app.resume_pending_keys(|_| false);
    assert!(!app.held_keys.any_held());
    let released = app
        .held_keys
        .route(&[key_event(Key::ArrowRight, false)], &app.input, false);
    assert!(released.edges.is_empty() && released.turbo.is_empty() && released.speed.is_empty());
}

#[test]
fn a_key_first_pressed_while_paused_stays_dead_on_resume() {
    let mut app = NesGuiApp::with_loaded(loaded_configs_for_test());
    app.load = running_state();
    press_keyboard_key(&mut app, Key::ArrowRight);
    assert!(app.toggle_pause());

    // A press during the freeze is discarded with the frozen pass (the
    // `ui` handled branch never routes it), so only the pre-pause hold is
    // suspended for resume.
    let discarded = app
        .held_keys
        .route(&[key_event(Key::ArrowLeft, true)], &app.input, true);
    assert!(discarded.edges.is_empty() && discarded.turbo.is_empty() && discarded.speed.is_empty());

    assert!(app.toggle_pause());
    app.resume_pending_keys(|key| key == Key::ArrowRight || key == Key::ArrowLeft);
    assert!(app.held_keys.any_held(), "the pre-pause hold re-presses");
    let right_release =
        app.held_keys
            .route(&[key_event(Key::ArrowRight, false)], &app.input, false);
    assert_eq!(
        right_release.edges,
        vec![PadEdge::Release(PadPort::A, Button::Right)]
    );
    assert!(
        !app.held_keys.any_held(),
        "the during-pause ArrowLeft press never engaged, so nothing remains held"
    );
    // Its real release ends nothing, and a fresh press works again.
    let left_release = app
        .held_keys
        .route(&[key_event(Key::ArrowLeft, false)], &app.input, false);
    assert!(left_release.edges.is_empty());
    press_keyboard_key(&mut app, Key::ArrowLeft);
    assert!(app.held_keys.any_held());
}

#[test]
fn a_config_window_while_paused_clears_turbo_and_holds_without_resurrection() {
    let mut app = NesGuiApp::with_loaded(loaded_configs_for_test());
    app.load = running_state();
    press_keyboard_key(&mut app, Key::ArrowRight);
    press_turbo(&mut app, PadPort::A, Button::A, 6);
    press_turbo(&mut app, PadPort::B, Button::B, 19);
    assert!(app.toggle_pause());
    assert!(app.turbo.any_active(), "Pause alone preserves Turbo");

    // Config-open clear points, as the `ui` pass runs them: held keys are
    // released through the resolver, then every latch/Hold clears.
    let mut immediate = Vec::new();
    let releases = app.held_keys.release_all(&app.input);
    app.drain_key_input(releases, &mut immediate);
    immediate.extend(app.turbo.clear_all());
    app.load.forward_pad_edges(immediate);
    // Config-close clear points: Turbo clears again (pad `forget_held`
    // has no pad in this harness).
    app.load.forward_pad_edges(app.turbo.clear_all());

    assert!(
        app.load.is_paused(),
        "closing config never clears a user Pause"
    );
    assert!(
        app.freeze.contains(FreezeSource::Pause),
        "the user pause freeze is still active underneath config"
    );
    assert!(
        !app.turbo.any_active(),
        "config cleared the preserved Turbo"
    );

    assert!(app.toggle_pause());
    assert!(
        !app.freeze.contains(FreezeSource::Pause),
        "resume ends the pause freeze exactly once"
    );
    assert!(app.freeze.pending_key_resume());
    app.resume_pending_keys(|_| true);
    assert!(
        !app.held_keys.any_held(),
        "the config-cleared keyboard hold is not resurrected"
    );
    assert!(
        app.turbo.step_frame().is_empty(),
        "config-cleared Turbo does not resurrect on resume"
    );
    app.finish_pause();
    assert!(
        !app.freeze.pending_key_resume(),
        "a second finish is a no-op"
    );
}

#[test]
fn a_pad_loss_while_paused_clears_its_port_and_other_edges_drop() {
    let mut app = NesGuiApp::with_loaded(loaded_configs_for_test());
    app.load = running_state();
    press_turbo(&mut app, PadPort::A, Button::A, 7);
    press_turbo(&mut app, PadPort::B, Button::B, 20);
    assert!(app.toggle_pause());

    app.apply_turbo_edges_while_frozen(
        vec![
            TurboSourceEdge::pressed(PadPort::A, Button::B, turbo_source(94)),
            TurboSourceEdge::pressed(PadPort::A, Button::B, turbo_source(95)),
            TurboSourceEdge::released(PadPort::B, Button::B, turbo_source(96)),
        ],
        vec![PadPort::B],
    );

    // A suspended port does not step; end the suspension the way the
    // next live pass would (reconcile against the physical snapshot,
    // which holds no sources here).
    app.turbo
        .resume_all(&crate::turbo::TurboHeldSnapshot::default(), None);
    assert_eq!(
        app.turbo.step_frame(),
        vec![PadEdge::Press(PadPort::A, Button::A)],
        "P2 cleared by the loss, P1 latch preserved, dropped edges never landed"
    );
}

#[test]
fn pausing_during_rewind_is_refused_and_leaves_input_alone() {
    let mut app = NesGuiApp::with_loaded(loaded_configs_for_test());
    app.load = running_state();
    run_frames(&mut app.load, 120);
    assert!(app.load.enter_rewind());
    press_keyboard_key(&mut app, Key::ArrowRight);
    press_turbo(&mut app, PadPort::A, Button::A, 8);

    assert!(!app.toggle_pause(), "no second freeze inside Rewind Mode");

    assert!(!app.load.is_paused());
    assert!(app.load.rewind_active());
    assert!(
        !app.freeze.contains(FreezeSource::Pause),
        "a refused toggle suspends nothing"
    );
    assert!(app.held_keys.any_held());
    assert!(app.turbo.any_active());
}

#[test]
fn a_reset_while_paused_restores_suspended_input_exactly_once() {
    let mut app = NesGuiApp::with_loaded(loaded_configs_for_test());
    app.load = running_state();
    press_keyboard_key(&mut app, Key::ArrowRight);
    press_turbo(&mut app, PadPort::A, Button::A, 9);
    assert!(app.toggle_pause());

    // The reset clears the pause flag at the session seam (ticket 361)
    // and finishes the input freeze at the reset site itself, so the
    // suspended input restores exactly once with no later repair pass.
    app.reset_machine(ResetKind::Hard);
    assert!(!app.load.is_paused());
    assert!(!app.freeze.contains(FreezeSource::Pause));
    assert!(app.freeze.pending_key_resume());
    app.resume_pending_keys(|key| key == Key::ArrowRight);
    assert!(app.held_keys.any_held());
    assert!(
        app.turbo.any_active(),
        "the latch survives reset-while-paused"
    );

    app.finish_pause();
    assert!(
        !app.freeze.pending_key_resume(),
        "a second finish is a no-op"
    );
}

#[test]
fn focus_loss_during_pause_clears_suspended_holds_and_turbo() {
    let mut app = NesGuiApp::with_loaded(loaded_configs_for_test());
    app.load = running_state();
    press_keyboard_key(&mut app, Key::ArrowRight);
    press_turbo(&mut app, PadPort::A, Button::A, 10);
    assert!(app.toggle_pause());
    assert!(app.turbo.any_active(), "Pause alone preserves Turbo");

    app.handle_focus_loss(false);
    assert!(app.freeze.contains(FreezeSource::FocusLoss));
    assert!(!app.turbo.any_active(), "focus loss clears preserved Turbo");
    app.handle_focus_loss(true);
    assert!(!app.freeze.contains(FreezeSource::FocusLoss));
    assert!(
        app.freeze.contains(FreezeSource::Pause),
        "refocus alone does not lift the user pause"
    );

    assert!(app.toggle_pause());
    app.resume_pending_keys(|_| true);
    assert!(
        !app.held_keys.any_held(),
        "the focus-cleared suspended hold queues no re-press"
    );
    assert!(
        app.turbo.step_frame().is_empty(),
        "cleared Turbo stays cleared"
    );
}

#[test]
fn config_opening_during_rewind_leaves_the_mode_and_clears_input() {
    let mut app = NesGuiApp::with_loaded(loaded_configs_for_test());
    app.load = running_state();
    run_frames(&mut app.load, 120);
    press_keyboard_key(&mut app, Key::ArrowRight);
    press_turbo(&mut app, PadPort::A, Button::A, 11);
    assert!(app.load.enter_rewind());
    app.begin_rewind();
    assert!(app.load.rewind_active());
    assert!(app.audio.rewind_muted());

    app.handle_config_opened();
    assert!(!app.load.rewind_active(), "config opening ends Rewind Mode");
    assert!(
        !app.audio.rewind_muted(),
        "the rewind mute does not survive"
    );
    assert!(app.freeze.contains(FreezeSource::BlockingConfig));
    assert!(!app.freeze.contains(FreezeSource::Rewind));
    assert!(!app.turbo.any_active(), "config clears the preserved latch");
    assert!(!app.held_keys.any_held());

    app.handle_config_closed();
    assert!(app.freeze.is_live(), "closing config unfreezes the machine");
    app.resume_pending_keys(|_| true);
    assert!(
        !app.held_keys.any_held(),
        "the config-cleared suspended hold does not resurrect"
    );
}

#[test]
fn a_turbo_suffix_does_not_overlay_in_fullscreen() {
    let mut turbo = TurboState::default();
    turbo.apply_source_edge(TurboSourceEdge::pressed(
        PadPort::A,
        Button::A,
        turbo_source(90),
    ));
    let state = running_state();
    let suffix = turbo.status_suffix().expect("the latch is active");
    let line = format!("{}{}", state.status_text(), suffix);

    assert!(
        line.contains("Turbo"),
        "the suffix must be on the line for this test to bite"
    );
    assert_eq!(
        fullscreen_overlay(true, &line, state.failure_text().as_deref()),
        None
    );
}

#[test]
fn a_failure_does_not_overlay_outside_fullscreen() {
    let mut state = running_state();
    state.record_frame_result(ExecuteResult::Halt);
    let line = state.status_text();

    assert_eq!(
        fullscreen_overlay(false, &line, state.failure_text().as_deref()),
        None
    );
}

#[test]
fn a_failure_overlay_drops_the_audio_reason() {
    let mut audio = GuiAudio::new();
    audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, || {
        Err("no default cpal output device".to_owned())
    });
    let mut state = running_state();
    state.record_frame_result(ExecuteResult::Halt);
    let line = audio.status_text(state.status_text());

    assert_eq!(
        fullscreen_overlay(true, &line, state.failure_text().as_deref()),
        Some("Halted: invalid instruction".to_owned())
    );
}

#[test]
fn a_running_frame_forwards_its_samples() {
    let mut state = running_state();
    let (mut audio, sink) = audio_output();

    state.step_frame(Some(&mut audio), &mut ApuMonitor::new(), 1.0);

    assert!(
        !sink.chunks.borrow().is_empty(),
        "the frame's flushed tail reaches the sink"
    );
}

#[test]
fn a_frame_at_modified_speed_feeds_silence_instead_of_its_samples() {
    let mut state = running_state();
    let (mut audio, sink) = audio_output();

    // At a modified speed the stepped samples are dropped (counted, not
    // pushed); the caller feeds the per-interval silence for the batch.
    let mut pacing = crate::session::SilencePacing::default();
    let dropped = state.step_frame_with_capture_at_speed(
        Some(&mut audio),
        &mut ApuMonitor::new(),
        1.0,
        false,
        true,
        true,
    );
    assert!(dropped > 0, "the dropped frame's samples are counted");
    assert!(
        sink.chunks.borrow().is_empty(),
        "dropped samples never reach the sink"
    );
    let silence_len = pacing.take(dropped, PlaybackSpeed::Slow);
    state.push_speed_silence(Some(&mut audio), silence_len);

    let chunks = sink.chunks.borrow();
    assert!(!chunks.is_empty(), "silence still reaches the sink");
    assert!(
        chunks.iter().flatten().all(|sample| *sample == 0.0),
        "at a modified speed the sink is fed silence, never the stepped samples"
    );
}

#[test]
fn a_fast_batch_of_four_stepped_frames_feeds_one_nominal_frame_of_silence() {
    // Reference: one frame of real audio at 1x.
    let mut reference = running_state();
    let (mut ref_audio, ref_sink) = audio_output();
    // Warm up: the first frame after load produces fewer samples.
    for _ in 0..3 {
        reference.step_frame_with_capture_at_speed(
            Some(&mut ref_audio),
            &mut ApuMonitor::new(),
            1.0,
            false,
            false,
            true,
        );
    }
    ref_sink.chunks.borrow_mut().clear();
    reference.step_frame_with_capture_at_speed(
        Some(&mut ref_audio),
        &mut ApuMonitor::new(),
        1.0,
        false,
        false,
        true,
    );
    let nominal: usize = ref_sink
        .chunks
        .borrow()
        .iter()
        .map(|chunk| chunk.len())
        .sum();
    assert!(nominal > 0, "the reference frame produced audio");

    // A 4x batch steps four frames over one nominal interval: the sink
    // must receive one nominal frame of silence for that interval, not
    // one per stepped frame.
    let mut app = NesGuiApp::with_loaded(loaded_configs_for_test());
    app.load = running_state();
    let (audio_out, sink) = audio_output();
    app.audio
        .ensure_open(audio::DEFAULT_SAMPLE_RATE, || Ok(audio_out));
    app.step_frames(3, PlaybackSpeed::Normal);
    sink.chunks.borrow_mut().clear();
    app.step_frames(4, PlaybackSpeed::Fast);
    let fed: usize = sink.chunks.borrow().iter().map(|chunk| chunk.len()).sum();
    assert!(
        fed.abs_diff(nominal) <= 4,
        "4x batch of 4 stepped frames feeds one nominal frame of silence ({fed} vs {nominal})"
    );
    assert!(
        sink.chunks
            .borrow()
            .iter()
            .flatten()
            .all(|sample| *sample == 0.0)
    );
}

#[test]
fn a_slow_frame_feeds_four_nominal_frames_of_silence() {
    let mut reference = running_state();
    let (mut ref_audio, ref_sink) = audio_output();
    // Warm up: the first frame after load produces fewer samples.
    for _ in 0..3 {
        reference.step_frame_with_capture_at_speed(
            Some(&mut ref_audio),
            &mut ApuMonitor::new(),
            1.0,
            false,
            false,
            true,
        );
    }
    ref_sink.chunks.borrow_mut().clear();
    reference.step_frame_with_capture_at_speed(
        Some(&mut ref_audio),
        &mut ApuMonitor::new(),
        1.0,
        false,
        false,
        true,
    );
    let nominal: usize = ref_sink
        .chunks
        .borrow()
        .iter()
        .map(|chunk| chunk.len())
        .sum();

    let mut app = NesGuiApp::with_loaded(loaded_configs_for_test());
    app.load = running_state();
    let (audio_out, sink) = audio_output();
    app.audio
        .ensure_open(audio::DEFAULT_SAMPLE_RATE, || Ok(audio_out));
    app.step_frames(3, PlaybackSpeed::Normal);
    sink.chunks.borrow_mut().clear();
    app.step_frames(1, PlaybackSpeed::Slow);
    let fed: usize = sink.chunks.borrow().iter().map(|chunk| chunk.len()).sum();
    assert!(
        fed.abs_diff(nominal * 4) <= 16,
        "1/4x one stepped frame feeds four nominal frames of silence ({fed} vs {})",
        nominal * 4
    );
}

#[test]
fn engaging_a_modified_speed_discards_queued_audio_and_release_resumes_normal_pushing() {
    let mut app = NesGuiApp::with_loaded(loaded_configs_for_test());
    app.load = running_state();
    let (audio_out, sink) = audio_output();
    app.audio
        .ensure_open(audio::DEFAULT_SAMPLE_RATE, || Ok(audio_out));

    // A normal frame queues real audio.
    app.step_frames(1, PlaybackSpeed::Normal);
    assert_eq!(sink.discarded.get(), 0, "1x queues without discarding");
    assert!(!sink.chunks.borrow().is_empty());

    // Engaging 4x discards the queued 1x audio exactly once.
    app.step_frames(4, PlaybackSpeed::Fast);
    assert_eq!(
        sink.discarded.get(),
        1,
        "engaging non-1x discards prior queue"
    );

    // Staying at 4x discards nothing more, and releasing to 1x resumes
    // normal pushes with no discard.
    app.step_frames(4, PlaybackSpeed::Fast);
    assert_eq!(
        sink.discarded.get(),
        1,
        "staying at 4x discards nothing more"
    );
    let before = sink
        .chunks
        .borrow()
        .iter()
        .map(|chunk: &Vec<f32>| chunk.len())
        .sum::<usize>();
    app.step_frames(1, PlaybackSpeed::Normal);
    assert_eq!(sink.discarded.get(), 1, "releasing to 1x discards nothing");
    let after: usize = sink.chunks.borrow().iter().map(|chunk| chunk.len()).sum();
    assert!(after > before, "1x pushes samples again after release");
    assert_eq!(
        emulated_frame(&app.load),
        1 + 4 + 4 + 1,
        "every batch stepped"
    );
}

#[test]
fn an_unpresented_frame_steps_without_replacing_the_presented_texture() {
    fn presented_rgba(state: &LoadState) -> Vec<u8> {
        let LoadState::Running { frame_rgba, .. } = state else {
            panic!("expected a running machine");
        };
        frame_rgba.clone()
    }

    let mut state = running_state();
    let before = presented_rgba(&state);
    let frames_before = emulated_frame(&state);

    state.step_frame_with_capture_at_speed(None, &mut ApuMonitor::new(), 1.0, false, false, false);
    assert_eq!(
        emulated_frame(&state),
        frames_before + 1,
        "the frame still stepped"
    );
    assert_eq!(
        presented_rgba(&state),
        before,
        "only the last stepped frame of a repaint is presented"
    );
}

#[test]
fn a_running_frame_forwards_its_stereo_buffer_when_the_mix_is_on() {
    let mut state = running_state();
    state.set_stereo_mix(true);
    let (mut audio, sink) = audio_output();

    state.step_frame(Some(&mut audio), &mut ApuMonitor::new(), 1.0);

    let stereo = sink.stereo_chunks.borrow();
    assert!(!stereo.is_empty(), "the stereo path reaches the sink");
    assert!(
        stereo.iter().all(|chunk| chunk.len() % 2 == 0),
        "every chunk carries whole left/right frames"
    );
    assert!(
        sink.chunks.borrow().is_empty(),
        "the mono path is not used while the mix is on"
    );
}

#[test]
fn stereo_mix_setting_reaches_the_machine() {
    let mut state = running_state();

    state.set_stereo_mix(true);
    let LoadState::Running { machine, .. } = &state else {
        panic!("expected a running machine");
    };
    assert!(machine.stereo_mix_enabled());

    state.set_stereo_mix(false);
    let LoadState::Running { machine, .. } = &state else {
        panic!("expected a running machine");
    };
    assert!(!machine.stereo_mix_enabled());
}

#[test]
fn monitor_records_mixed_samples_without_an_audio_device() {
    let mut state = running_state();
    let mut monitor = ApuMonitor::new();
    monitor.set_open(true);

    state.step_frame(None, &mut monitor, 1.0);

    assert!(
        monitor.mixed().len() > 0,
        "the monitor does not depend on cpal opening"
    );
}

#[test]
fn closed_monitor_records_no_mixed_samples() {
    let mut state = running_state();
    let mut monitor = ApuMonitor::new();

    state.step_frame(None, &mut monitor, 1.0);

    assert_eq!(monitor.mixed().len(), 0);
}

/// Samples in one channel ring of the active trace, or zero when the tap
/// is off.
fn traced_samples(state: &LoadState) -> usize {
    let LoadState::Running { machine, .. } = state else {
        return 0;
    };
    machine
        .mcu()
        .apu_trace()
        .map_or(0, |trace| trace.channel(ApuTraceChannel::Pulse1).len())
}

#[test]
fn channel_and_mixed_rings_receive_the_same_frames() {
    let mut state = running_state();
    let mut monitor = ApuMonitor::new();
    monitor.set_open(true);
    sync_apu_trace(&mut state, &monitor);

    for _ in 0..3 {
        state.step_frame(None, &mut monitor, 1.0);
    }

    let LoadState::Running { machine, .. } = &state else {
        panic!("expected a running machine");
    };
    let trace = machine.mcu().apu_trace().expect("tap is enabled");
    assert!(monitor.mixed().len() > 0);
    for channel in ApuTraceChannel::ALL {
        assert_eq!(
            trace.channel(channel).len(),
            monitor.mixed().len(),
            "{channel:?} and the mixed ring saw the same frames"
        );
    }
}

#[test]
fn enabling_and_disabling_the_monitor_clears_both_rings() {
    let mut state = running_state();
    let mut monitor = ApuMonitor::new();
    monitor.set_open(true);
    sync_apu_trace(&mut state, &monitor);
    state.step_frame(None, &mut monitor, 1.0);
    assert!(monitor.mixed().len() > 0);
    assert!(traced_samples(&state) > 0);

    monitor.set_open(false);
    sync_apu_trace(&mut state, &monitor);
    assert_eq!(monitor.mixed().len(), 0, "disabling clears the mixed ring");
    assert_eq!(
        traced_samples(&state),
        0,
        "disabling drops the channel rings"
    );

    monitor.set_open(true);
    sync_apu_trace(&mut state, &monitor);
    assert_eq!(
        monitor.mixed().len(),
        0,
        "enabling starts the mixed ring empty"
    );
    assert_eq!(
        traced_samples(&state),
        0,
        "enabling starts the channel rings empty"
    );
}

#[test]
fn freeze_pauses_both_channel_and_mixed_acquisition() {
    let mut state = running_state();
    let mut monitor = ApuMonitor::new();
    monitor.set_open(true);
    sync_apu_trace(&mut state, &monitor);
    state.step_frame(None, &mut monitor, 1.0);
    let channel_samples = traced_samples(&state);
    let mixed_samples = monitor.mixed().len();
    assert!(channel_samples > 0 && mixed_samples > 0);

    monitor.set_frozen(true);
    sync_apu_trace(&mut state, &monitor);
    for _ in 0..2 {
        state.step_frame(None, &mut monitor, 1.0);
    }
    assert_eq!(
        traced_samples(&state),
        channel_samples,
        "freeze holds the channel rings"
    );
    assert_eq!(
        monitor.mixed().len(),
        mixed_samples,
        "freeze holds the mixed ring"
    );

    monitor.set_frozen(false);
    sync_apu_trace(&mut state, &monitor);
    state.step_frame(None, &mut monitor, 1.0);
    assert!(
        traced_samples(&state) > channel_samples,
        "unfreeze resumes the channel rings"
    );
    assert!(
        monitor.mixed().len() > mixed_samples,
        "unfreeze resumes the mixed ring"
    );
}

#[test]
fn hard_reset_clears_both_histories_but_soft_reset_keeps_them() {
    let mut state = running_state();
    let mut monitor = ApuMonitor::new();
    monitor.set_open(true);
    sync_apu_trace(&mut state, &monitor);
    state.step_frame(None, &mut monitor, 1.0);
    assert!(traced_samples(&state) > 0 && monitor.mixed().len() > 0);

    reset_machine_and_monitor(&mut state, &mut monitor, ResetKind::Soft);
    state.step_frame(None, &mut monitor, 1.0);
    assert!(
        traced_samples(&state) > 0,
        "soft reset keeps the channel history"
    );
    assert!(
        monitor.mixed().len() > 0,
        "soft reset keeps the mixed history"
    );

    reset_machine_and_monitor(&mut state, &mut monitor, ResetKind::Hard);
    assert_eq!(
        traced_samples(&state),
        0,
        "hard reset clears the channel history"
    );
    assert_eq!(
        monitor.mixed().len(),
        0,
        "hard reset clears the mixed history"
    );
}

#[test]
fn muting_playback_does_not_change_the_mixed_ring() {
    let mut muted_state = running_state();
    let mut plain_state = running_state();
    let mut muted_monitor = ApuMonitor::new();
    let mut plain_monitor = ApuMonitor::new();
    muted_monitor.set_open(true);
    plain_monitor.set_open(true);
    let (mut muted_audio, _) = audio_output();
    muted_audio.set_muted(true);
    let (mut plain_audio, _) = audio_output();

    muted_state.step_frame(Some(&mut muted_audio), &mut muted_monitor, 1.0);
    plain_state.step_frame(Some(&mut plain_audio), &mut plain_monitor, 1.0);

    assert_eq!(
        muted_monitor.mixed().slices(),
        plain_monitor.mixed().slices(),
        "the mixed ring taps before the sink, so mute cannot change it"
    );
}

fn flattened(sink: &RecordingSink) -> Vec<f32> {
    sink.chunks.borrow().iter().flatten().copied().collect()
}

#[test]
fn gain_scales_and_clamps_samples_before_the_sink() {
    let (mut audio, sink) = audio_output();

    push_gained(
        &mut audio,
        &[0.25, -0.25, 0.75, -0.75],
        2.0,
        AudioOutput::push_samples,
        AudioOutput::flush_frame,
    );

    assert_eq!(flattened(&sink), vec![0.5, -0.5, 1.0, -1.0]);
}

#[test]
fn zero_gain_sends_silence_to_the_sink() {
    let (mut audio, sink) = audio_output();

    push_gained(
        &mut audio,
        &[0.25, -0.75],
        0.0,
        AudioOutput::push_samples,
        AudioOutput::flush_frame,
    );

    assert_eq!(flattened(&sink), vec![0.0, 0.0]);
}

#[test]
fn stereo_gain_scales_and_clamps_pairs_before_the_sink() {
    let (mut audio, sink) = audio_output();

    push_gained(
        &mut audio,
        &[0.25, -0.25, 0.75, -0.75],
        2.0,
        AudioOutput::push_stereo_samples,
        AudioOutput::flush_stereo_frame,
    );

    let flat: Vec<f32> = sink
        .stereo_chunks
        .borrow()
        .iter()
        .flatten()
        .copied()
        .collect();
    assert_eq!(flat, vec![0.5, -0.5, 1.0, -1.0]);
}

#[test]
fn gain_does_not_change_the_mixed_ring() {
    let mut silent_state = running_state();
    let mut plain_state = running_state();
    let mut silent_monitor = ApuMonitor::new();
    let mut plain_monitor = ApuMonitor::new();
    silent_monitor.set_open(true);
    plain_monitor.set_open(true);
    let (mut silent_audio, _) = audio_output();
    let (mut plain_audio, _) = audio_output();

    silent_state.step_frame(Some(&mut silent_audio), &mut silent_monitor, 0.0);
    plain_state.step_frame(Some(&mut plain_audio), &mut plain_monitor, 1.0);

    assert_eq!(
        silent_monitor.mixed().slices(),
        plain_monitor.mixed().slices(),
        "the mixed ring taps before gain"
    );
}

#[test]
fn nothing_loaded_forwards_no_samples() {
    let mut state = LoadState::empty();
    let (mut audio, sink) = audio_output();

    state.step_frame(Some(&mut audio), &mut ApuMonitor::new(), 1.0);

    assert!(sink.chunks.borrow().is_empty());
}

#[test]
fn a_halted_machine_forwards_no_samples() {
    let mut state = running_state();
    state.record_frame_result(ExecuteResult::Halt);
    let (mut audio, sink) = audio_output();

    state.step_frame(Some(&mut audio), &mut ApuMonitor::new(), 1.0);

    assert!(sink.chunks.borrow().is_empty());
}

#[test]
fn audio_opens_once_and_survives_reloads() {
    let mut audio = GuiAudio::new();
    let opens = Rc::new(RefCell::new(0));

    for _ in 0..2 {
        let opens = opens.clone();
        audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, move || {
            *opens.borrow_mut() += 1;
            let (output, _sink) = audio_output();
            Ok(output)
        });
    }

    assert_eq!(*opens.borrow(), 1, "the stream opens only once");
    assert!(audio.output_mut().is_some());
}

#[test]
fn a_stream_opened_for_another_rate_is_reopened_and_reapplies_mute_and_width() {
    let mut audio = GuiAudio::new();
    let (old_output, old_sink) = audio_output();
    audio.ensure_open(44_100, || Ok(old_output));
    audio.set_muted(true);
    audio.set_stereo_width(0.5);

    let (new_output, new_sink) = audio_output();
    audio.ensure_open(96_000, || Ok(new_output));

    assert_eq!(audio.sample_rate(), Some(96_000));
    assert!(new_sink.muted.get(), "mute is reapplied");
    assert_eq!(new_sink.width.get(), 0.5, "the width is reapplied");
    audio.output_mut().unwrap().push_samples(&[1.0; 1024]);
    assert!(
        old_sink.chunks.borrow().is_empty(),
        "the old stream is dropped"
    );
    assert!(!new_sink.chunks.borrow().is_empty());
}

#[test]
fn a_failed_open_at_another_rate_drops_the_old_stream() {
    let mut audio = GuiAudio::new();
    let (old_output, _) = audio_output();
    audio.ensure_open(44_100, || Ok(old_output));

    audio.ensure_open(96_000, || Err("no default cpal output device".to_owned()));

    assert!(
        audio.output_mut().is_none(),
        "a stream at another rate cannot play the new machine"
    );
    assert_eq!(audio.sample_rate(), None);
    assert_eq!(
        audio.status_text("Loaded: game.nes".to_owned()),
        "Loaded: game.nes | audio unavailable: no default cpal output device"
    );
}

#[test]
fn a_widener_toggle_reopens_at_the_configured_rate() {
    let mut audio = GuiAudio::new();
    let (old_output, _) = audio_output();
    audio.ensure_open(44_100, || Ok(old_output));
    let mut config = AudioConfig::default();
    config.set_sample_rate(96_000);

    let outcome = apply_stereo_strategy(&mut audio, &mut config, StereoEffect::Widener, |_| {
        let (output, _sink) = audio_output();
        Ok(output)
    });

    assert!(
        matches!(outcome, CommitOutcome::AppliedOnly(_)),
        "no settings file, so the change applies only for the session: {outcome:?}"
    );
    assert_eq!(audio.sample_rate(), Some(96_000));
}

#[test]
fn mute_reaches_the_open_sink_and_survives_reopening() {
    let mut audio = GuiAudio::new();
    audio.set_muted(true);

    let (output, sink) = audio_output();
    audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, || Ok(output));

    assert!(sink.muted.get(), "opening applies the current mute state");
    assert!(audio.output_mut().is_some(), "the stream stays available");

    audio.set_muted(false);
    assert!(!sink.muted.get(), "unmuting reaches the sink");
}

#[test]
fn audio_open_failure_is_reported_and_the_next_attempt_succeeds() {
    let mut audio = GuiAudio::new();
    let opens = Rc::new(RefCell::new(0));

    let first = opens.clone();
    audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, move || {
        *first.borrow_mut() += 1;
        Err("no default cpal output device".to_owned())
    });
    assert!(audio.output_mut().is_none());
    assert_eq!(
        audio.status_text("Loaded: game.nes".to_owned()),
        "Loaded: game.nes | audio unavailable: no default cpal output device"
    );

    let second = opens.clone();
    audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, move || {
        *second.borrow_mut() += 1;
        let (output, _sink) = audio_output();
        Ok(output)
    });

    assert_eq!(*opens.borrow(), 2, "a failed open is retried");
    assert!(audio.output_mut().is_some());
    assert_eq!(
        audio.status_text("Loaded: game.nes".to_owned()),
        "Loaded: game.nes"
    );
}

#[test]
fn opening_applies_the_current_width() {
    let mut audio = GuiAudio::new();
    audio.set_stereo_width(0.25);
    let (output, sink) = audio_output();

    audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, || Ok(output));

    assert_eq!(sink.width.get(), 0.25, "opening applies the current width");
}

#[test]
fn width_reaches_the_open_sink() {
    let mut audio = GuiAudio::new();
    let (output, sink) = audio_output();
    audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, || Ok(output));

    audio.set_stereo_width(0.5);

    assert_eq!(sink.width.get(), 0.5);
}

#[test]
fn rewind_mute_is_temporary_and_independent_of_the_user_mute() {
    let mut audio = GuiAudio::new();
    let (output, sink) = audio_output();
    audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, || Ok(output));

    audio.set_rewind_muted(true);
    assert!(sink.muted.get(), "entering Rewind Mode mutes the sink");
    audio.set_rewind_muted(false);
    assert!(
        !sink.muted.get(),
        "leaving restores the user's unmuted state"
    );

    audio.set_muted(true);
    audio.set_rewind_muted(true);
    audio.set_rewind_muted(false);
    assert!(sink.muted.get(), "the user's mute survives leaving rewind");
}

#[test]
fn discard_reaches_the_open_sink() {
    let mut audio = GuiAudio::new();
    let (output, sink) = audio_output();
    audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, || Ok(output));

    audio.discard();

    assert_eq!(sink.discarded.get(), 1);
}

#[test]
fn a_successful_reopen_swaps_the_sink_and_reapplies_mute_and_width() {
    let mut audio = GuiAudio::new();
    let (old_output, old_sink) = audio_output();
    audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, || Ok(old_output));
    audio.set_muted(true);

    let (new_output, new_sink) = audio_output();
    assert!(audio.reopen(|| Ok(new_output), 0.75, audio::DEFAULT_SAMPLE_RATE));

    assert!(new_sink.muted.get(), "mute is reapplied to the new stream");
    assert_eq!(new_sink.width.get(), 0.75, "the new width is applied");
    assert_eq!(audio.width(), 0.75);

    // Feeding now reaches the new sink only: the old stream is dropped.
    audio.output_mut().unwrap().push_samples(&[1.0; 1024]);
    assert!(!new_sink.chunks.borrow().is_empty());
    assert!(old_sink.chunks.borrow().is_empty());
}

#[test]
fn a_failed_reopen_keeps_the_old_stream_and_reports_the_error() {
    let mut audio = GuiAudio::new();
    let (old_output, old_sink) = audio_output();
    audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, || Ok(old_output));

    assert!(!audio.reopen(
        || Err("no two-channel cpal output config".to_owned()),
        0.75,
        audio::DEFAULT_SAMPLE_RATE
    ));

    assert_eq!(audio.width(), 0.0, "a failed reopen keeps the old width");
    assert!(audio.output_mut().is_some(), "the old stream stays open");

    audio.output_mut().unwrap().push_samples(&[1.0; 1024]);
    assert!(
        !old_sink.chunks.borrow().is_empty(),
        "the old sink is still fed"
    );
    assert_eq!(
        audio.status_text("Loaded: game.nes".to_owned()),
        "Loaded: game.nes | audio unavailable: no two-channel cpal output config"
    );
}

#[test]
fn a_successful_reopen_clears_a_stale_rate_change_error() {
    let mut audio = GuiAudio::new();
    let (output, _sink) = audio_output();
    audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, || Ok(output));
    audio.set_rate_error(RateChangeError::Restore("injected".to_owned()));
    assert!(
        audio
            .status_text("Loaded: game.nes".to_owned())
            .contains("injected"),
        "the abandoned rate change is reported first"
    );

    let (new_output, _new_sink) = audio_output();
    assert!(audio.reopen(|| Ok(new_output), 0.0, audio::DEFAULT_SAMPLE_RATE));

    assert_eq!(
        audio.status_text("Loaded: game.nes".to_owned()),
        "Loaded: game.nes",
        "a later successful audio operation clears the stale reason"
    );
}

#[test]
fn enabling_the_widener_reopens_and_reapplies_mute_and_width() {
    let mut audio = GuiAudio::new();
    let (old_output, old_sink) = audio_output();
    audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, || Ok(old_output));
    audio.set_muted(true);
    let mut config = AudioConfig::default();

    let (new_output, new_sink) = audio_output();
    let outcome = apply_stereo_strategy(&mut audio, &mut config, StereoEffect::Widener, |_| {
        Ok(new_output)
    });

    assert!(
        matches!(outcome, CommitOutcome::AppliedOnly(_)),
        "a successful reopen keeps the toggle for the session: {outcome:?}"
    );
    assert!(config.stereo_enabled());
    assert!(new_sink.muted.get(), "Mute is reapplied to the new stream");
    assert_eq!(
        new_sink.width.get(),
        config.effective_width(),
        "the effective width is forwarded"
    );
    audio.output_mut().unwrap().push_samples(&[1.0; 1024]);
    assert!(!new_sink.chunks.borrow().is_empty());
    assert!(
        old_sink.chunks.borrow().is_empty(),
        "the old stream is dropped"
    );
}

#[test]
fn a_refused_save_after_a_successful_reopen_keeps_the_new_strategy() {
    let mut audio = GuiAudio::new();
    let (old_output, _) = audio_output();
    audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, || Ok(old_output));
    // No settings file: the save after the reopen is refused.
    let mut config = AudioConfig::default();

    let (new_output, new_sink) = audio_output();
    let outcome = apply_stereo_strategy(&mut audio, &mut config, StereoEffect::StereoMix, |_| {
        Ok(new_output)
    });

    assert!(
        matches!(outcome, CommitOutcome::AppliedOnly(_)),
        "the reopen succeeded but the write was refused: {outcome:?}"
    );
    assert_eq!(
        config.strategy().effect(),
        StereoEffect::StereoMix,
        "the runtime keeps the choice when only the save failed"
    );
    assert_eq!(new_sink.width.get(), 0.0);
}

#[test]
fn a_failed_reopen_reverts_the_widener_toggle() {
    let mut audio = GuiAudio::new();
    let (old_output, old_sink) = audio_output();
    audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, || Ok(old_output));
    let mut config = AudioConfig::default();

    let outcome = apply_stereo_strategy(&mut audio, &mut config, StereoEffect::Widener, |_| {
        Err("no two-channel cpal output config".to_owned())
    });

    assert!(matches!(outcome, CommitOutcome::Rejected(_)), "{outcome:?}");
    assert!(
        !config.stereo_enabled(),
        "the failed toggle is reverted, not persisted"
    );
    audio.output_mut().unwrap().push_samples(&[1.0; 1024]);
    assert!(
        !old_sink.chunks.borrow().is_empty(),
        "the old stream is still fed"
    );
    assert_eq!(
        audio.status_text("Loaded: game.nes".to_owned()),
        "Loaded: game.nes | audio unavailable: no two-channel cpal output config"
    );
}

#[test]
fn enabling_the_stereo_mix_turns_the_widener_off_and_reopens() {
    let mut audio = GuiAudio::new();
    let (old_output, old_sink) = audio_output();
    audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, || Ok(old_output));
    audio.set_muted(true);
    let mut config = AudioConfig::default();
    config.set_strategy(StereoEffect::Widener);
    config.set_stereo_width(0.8);

    let (new_output, new_sink) = audio_output();
    let outcome = apply_stereo_strategy(&mut audio, &mut config, StereoEffect::StereoMix, |_| {
        Ok(new_output)
    });

    assert!(
        matches!(outcome, CommitOutcome::AppliedOnly(_)),
        "no settings file, so the change applies only for the session: {outcome:?}"
    );
    assert!(config.stereo_mix_enabled());
    assert!(!config.stereo_enabled(), "the widener is turned off first");
    assert!(new_sink.muted.get(), "Mute is reapplied");
    assert_eq!(new_sink.width.get(), 0.0, "the widener width is zeroed");
    audio.output_mut().unwrap().push_samples(&[1.0; 1024]);
    assert!(!new_sink.chunks.borrow().is_empty());
    assert!(
        old_sink.chunks.borrow().is_empty(),
        "the old stream is dropped"
    );
}

#[test]
fn a_failed_stereo_mix_reopen_reverts_both_toggles() {
    let mut audio = GuiAudio::new();
    let (old_output, old_sink) = audio_output();
    audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, || Ok(old_output));
    let mut config = AudioConfig::default();
    config.set_strategy(StereoEffect::Widener);

    let outcome = apply_stereo_strategy(&mut audio, &mut config, StereoEffect::StereoMix, |_| {
        Err("no two-channel cpal output config".to_owned())
    });

    assert!(matches!(outcome, CommitOutcome::Rejected(_)), "{outcome:?}");
    assert!(!config.stereo_mix_enabled(), "the mix toggle is reverted");
    assert!(config.stereo_enabled(), "the widener toggle is restored");
    audio.output_mut().unwrap().push_samples(&[1.0; 1024]);
    assert!(
        !old_sink.chunks.borrow().is_empty(),
        "the old stream is still fed"
    );
    assert_eq!(
        audio.status_text("Loaded: game.nes".to_owned()),
        "Loaded: game.nes | audio unavailable: no two-channel cpal output config"
    );
}

#[test]
fn stereo_mix_without_an_open_stream_applies_on_the_next_open() {
    let mut audio = GuiAudio::new();
    let mut config = AudioConfig::default();

    assert!(matches!(
        apply_stereo_strategy(
            &mut audio,
            &mut config,
            StereoEffect::StereoMix,
            |_| panic!("nothing to reopen when no stream is open"),
        ),
        CommitOutcome::AppliedOnly(_)
    ));
    assert!(config.stereo_mix_enabled());
    assert_eq!(audio.width(), 0.0);
}

#[test]
fn a_widener_toggle_reopens_in_widener_mode_and_stops_the_mix() {
    let mut audio = GuiAudio::new();
    let (old_output, _old_sink) = audio_output();
    audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, || Ok(old_output));
    let mut config = AudioConfig::default();
    config.set_strategy(StereoEffect::StereoMix);

    let (new_output, new_sink) = audio_output();
    let opened = Rc::new(RefCell::new(None));
    let seen = opened.clone();
    let outcome = apply_stereo_strategy(
        &mut audio,
        &mut config,
        StereoEffect::Widener,
        move |mode| {
            *seen.borrow_mut() = Some(mode);
            Ok(new_output)
        },
    );

    assert!(
        matches!(outcome, CommitOutcome::AppliedOnly(_)),
        "no settings file, so the change applies only for the session: {outcome:?}"
    );
    assert_eq!(*opened.borrow(), Some(PlaybackMode::Widener));
    assert!(config.stereo_enabled());
    assert!(!config.stereo_mix_enabled(), "the mix is turned off first");
    assert_eq!(new_sink.width.get(), config.effective_width());
}

#[test]
fn status_text_is_unchanged_without_an_audio_error() {
    assert_eq!(
        GuiAudio::new().status_text("Loaded: game.nes".to_owned()),
        "Loaded: game.nes"
    );
}

#[test]
fn default_keys_map_to_port_one_and_not_port_two() {
    let input = InputConfig::default();
    let table = [
        (Key::Z, Button::A),
        (Key::X, Button::B),
        (Key::Space, Button::Select),
        (Key::Enter, Button::Start),
        (Key::ArrowUp, Button::Up),
        (Key::ArrowDown, Button::Down),
        (Key::ArrowLeft, Button::Left),
        (Key::ArrowRight, Button::Right),
    ];
    for (key, button) in table {
        assert_eq!(
            input.keyboard_button(PadPort::A, key),
            Some(button),
            "key {key:?}"
        );
        assert_eq!(input.keyboard_button(PadPort::B, key), None, "key {key:?}");
    }
    // The old hardcoded aliases are no longer bound: the config defaults
    // replaced that table.
    for key in [Key::M, Key::W, Key::E, Key::J, Key::Q, Key::K] {
        assert_eq!(
            input.keyboard_button(PadPort::A, key),
            None,
            "alias {key:?}"
        );
    }
    assert_eq!(input.keyboard_button(PadPort::A, Key::F2), None);
    assert_eq!(input.keyboard_button(PadPort::A, Key::Escape), None);
}

#[test]
fn repeats_do_not_press_but_release_always_releases() {
    let input = InputConfig::default();

    assert_eq!(
        input.keyboard_edges(Key::Z, true, false),
        vec![PadEdge::Press(PadPort::A, Button::A)]
    );
    assert!(input.keyboard_edges(Key::Z, true, true).is_empty());
    assert_eq!(
        input.keyboard_edges(Key::Z, false, false),
        vec![PadEdge::Release(PadPort::A, Button::A)]
    );
    assert!(input.keyboard_edges(Key::F2, true, false).is_empty());
}

/// The A-button line of both pads, sampled through the controller strobe.
fn a_button_held(state: &mut LoadState) -> (bool, bool) {
    let LoadState::Running { machine, .. } = state else {
        panic!("expected a running machine");
    };
    let clock = SystemClock::default();
    machine.mcu_mut().write(0x4016, 1, clock);
    let pads = (
        machine.mcu().peek(0x4016) & 0x01 == 0x01,
        machine.mcu().peek(0x4017) & 0x01 == 0x01,
    );
    machine.mcu_mut().write(0x4016, 0, clock);
    pads
}

#[test]
fn pad_edges_reach_the_controller_port_they_name() {
    let mut state = running_state();

    state.forward_pad_edges([
        PadEdge::Press(PadPort::A, Button::A),
        PadEdge::Press(PadPort::B, Button::A),
    ]);
    assert_eq!(a_button_held(&mut state), (true, true));

    state.forward_pad_edges([PadEdge::Release(PadPort::A, Button::A)]);
    assert_eq!(
        a_button_held(&mut state),
        (false, true),
        "port B stays held"
    );

    state.forward_pad_edges([PadEdge::Release(PadPort::B, Button::A)]);
    assert_eq!(a_button_held(&mut state), (false, false));

    state.forward_pad_edges([PadEdge::Press(PadPort::B, Button::A)]);
    assert_eq!(a_button_held(&mut state), (false, true), "only port B");
}

#[test]
fn success_from_empty_runs_with_loaded_status() {
    let state = LoadState::empty().with_load_input(
        chosen("game.nes", Ok(test_ines())),
        audio::DEFAULT_SAMPLE_RATE,
        test_texture,
    );

    match &state {
        LoadState::Running { file_name, .. } => assert_eq!(file_name, "game.nes"),
        LoadState::Empty { .. } => panic!("expected a running machine"),
    }
    assert_eq!(state.status_text(), "Loaded: game.nes");
}

#[test]
fn success_while_running_replaces_the_machine() {
    // Advance the running machine so replacement is observable.
    let mut state = LoadState::empty().with_load_input(
        chosen("first.nes", Ok(test_ines())),
        audio::DEFAULT_SAMPLE_RATE,
        test_texture,
    );
    if let LoadState::Running { machine, .. } = &mut state {
        let _ = machine.tick();
    }

    let state = state.with_load_input(
        chosen("second.nes", Ok(test_ines())),
        audio::DEFAULT_SAMPLE_RATE,
        test_texture,
    );

    match &state {
        LoadState::Running {
            machine, file_name, ..
        } => {
            assert_eq!(file_name, "second.nes");
            assert_eq!(machine.clock_cycles(), 0, "fresh machine");
        }
        LoadState::Empty { .. } => panic!("expected a running machine"),
    }
    assert_eq!(state.status_text(), "Loaded: second.nes");
}

#[test]
fn failure_while_running_keeps_the_machine_and_reports_the_error() {
    let mut state = LoadState::empty().with_load_input(
        chosen("first.nes", Ok(test_ines())),
        audio::DEFAULT_SAMPLE_RATE,
        test_texture,
    );
    if let LoadState::Running { machine, .. } = &mut state {
        let _ = machine.tick();
    }

    let clock = match &state {
        LoadState::Running { machine, .. } => machine.clock_cycles(),
        LoadState::Empty { .. } => panic!("expected a running machine"),
    };
    assert!(clock > 0);

    let state = state.with_load_input(
        chosen("broken.nes", Err("invalid iNES header".to_owned())),
        audio::DEFAULT_SAMPLE_RATE,
        test_texture,
    );

    match &state {
        LoadState::Running {
            machine, file_name, ..
        } => {
            assert_eq!(file_name, "first.nes");
            assert_eq!(machine.clock_cycles(), clock, "previous machine kept");
        }
        LoadState::Empty { .. } => panic!("expected the previous machine to be kept"),
    }
    assert_eq!(state.status_text(), "Failed to load: invalid iNES header");
}

#[test]
fn failure_from_empty_stays_empty_and_reports_the_error() {
    let state = LoadState::empty().with_load_input(
        chosen("broken.nes", Err("invalid iNES header".to_owned())),
        audio::DEFAULT_SAMPLE_RATE,
        test_texture,
    );

    assert!(matches!(state, LoadState::Empty { .. }));
    assert_eq!(state.status_text(), "Failed to load: invalid iNES header");
}

#[test]
fn cancel_changes_nothing() {
    let empty = LoadState::empty();
    let cancelled = empty.with_load_input(
        LoadInput::Cancelled,
        audio::DEFAULT_SAMPLE_RATE,
        test_texture,
    );
    assert_eq!(cancelled.status_text(), "No ROM loaded");

    let mut running = LoadState::empty().with_load_input(
        chosen("game.nes", Ok(test_ines())),
        audio::DEFAULT_SAMPLE_RATE,
        test_texture,
    );
    if let LoadState::Running { machine, .. } = &mut running {
        let _ = machine.tick();
    }
    let clock = match &running {
        LoadState::Running { machine, .. } => machine.clock_cycles(),
        LoadState::Empty { .. } => panic!("expected a running machine"),
    };
    let cancelled = running.with_load_input(
        LoadInput::Cancelled,
        audio::DEFAULT_SAMPLE_RATE,
        test_texture,
    );
    assert_eq!(cancelled.status_text(), "Loaded: game.nes");
    match cancelled {
        LoadState::Running { machine, .. } => assert_eq!(machine.clock_cycles(), clock),
        LoadState::Empty { .. } => panic!("expected the machine to survive a cancel"),
    }
}

#[test]
fn hard_reset_clears_the_halt_and_restarts_the_clock() {
    let mut state = LoadState::empty().with_load_input(
        chosen("game.nes", Ok(test_ines())),
        audio::DEFAULT_SAMPLE_RATE,
        test_texture,
    );
    if let LoadState::Running { machine, .. } = &mut state {
        let _ = machine.tick();
    }
    let clock = match &state {
        LoadState::Running { machine, .. } => machine.clock_cycles(),
        LoadState::Empty { .. } => panic!("expected a running machine"),
    };
    assert!(
        clock > 0,
        "the tick must advance the clock for this test to bite"
    );
    state.record_frame_result(ExecuteResult::Stop(3));
    assert!(state.is_halted());

    state.apply_reset(ResetKind::Hard);

    assert!(!state.is_halted());
    assert!(state.wants_repaint());
    match &state {
        LoadState::Running { machine, .. } => assert_eq!(machine.clock_cycles(), 0),
        LoadState::Empty { .. } => panic!("expected a running machine"),
    }
}

#[test]
fn soft_reset_clears_the_halt_and_keeps_running() {
    let mut state = LoadState::empty().with_load_input(
        chosen("game.nes", Ok(test_ines())),
        audio::DEFAULT_SAMPLE_RATE,
        test_texture,
    );
    if let LoadState::Running { machine, .. } = &mut state {
        let _ = machine.tick();
    }
    let clock = match &state {
        LoadState::Running { machine, .. } => machine.clock_cycles(),
        LoadState::Empty { .. } => panic!("expected a running machine"),
    };
    assert!(
        clock > 0,
        "the tick must advance the clock for this test to bite"
    );
    state.record_frame_result(ExecuteResult::Halt);
    assert!(state.is_halted());

    state.apply_reset(ResetKind::Soft);

    assert!(!state.is_halted());
    assert!(state.wants_repaint());
    assert_eq!(state.status_text(), "Loaded: game.nes");
    match &state {
        LoadState::Running { machine, .. } => assert_eq!(machine.clock_cycles(), clock),
        LoadState::Empty { .. } => panic!("expected a running machine"),
    }
}

#[test]
fn reset_with_nothing_loaded_changes_nothing() {
    let mut state = LoadState::empty();

    state.apply_reset(ResetKind::Soft);

    assert!(matches!(state, LoadState::Empty { .. }));
    assert_eq!(state.status_text(), "No ROM loaded");
}

#[test]
fn halt_freezes_on_the_last_frame_with_the_halt_status() {
    let mut state = LoadState::empty().with_load_input(
        chosen("game.nes", Ok(test_ines())),
        audio::DEFAULT_SAMPLE_RATE,
        test_texture,
    );

    state.record_frame_result(ExecuteResult::Halt);

    assert!(state.is_halted());
    assert!(!state.wants_repaint(), "a halted machine must not repaint");
    assert_eq!(state.status_text(), "Halted: invalid instruction");
}

#[test]
fn stop_freezes_with_its_code() {
    let mut state = LoadState::empty().with_load_input(
        chosen("game.nes", Ok(test_ines())),
        audio::DEFAULT_SAMPLE_RATE,
        test_texture,
    );

    state.record_frame_result(ExecuteResult::Stop(7));

    assert!(state.is_halted());
    assert!(!state.wants_repaint());
    assert_eq!(state.status_text(), "Stopped with code 7");
}

#[test]
fn should_reset_keeps_running() {
    let mut state = LoadState::empty().with_load_input(
        chosen("game.nes", Ok(test_ines())),
        audio::DEFAULT_SAMPLE_RATE,
        test_texture,
    );

    state.record_frame_result(ExecuteResult::ShouldReset);

    assert!(!state.is_halted());
    assert!(state.wants_repaint());
    assert_eq!(state.status_text(), "Loaded: game.nes");
}

#[test]
fn continue_keeps_running() {
    let mut state = LoadState::empty().with_load_input(
        chosen("game.nes", Ok(test_ines())),
        audio::DEFAULT_SAMPLE_RATE,
        test_texture,
    );

    state.record_frame_result(ExecuteResult::Continue);

    assert!(!state.is_halted());
    assert!(state.wants_repaint());
    assert_eq!(state.status_text(), "Loaded: game.nes");
}

#[test]
fn pausing_freezes_stepping_repaint_and_shows_paused_status() {
    let mut state = running_state();
    run_frames(&mut state, 12);
    let frame = emulated_frame(&state);
    let (output, sink) = audio_output();
    let mut audio = GuiAudio::new();
    audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, || Ok(output));
    audio.set_muted(true);
    let mut pacer = FramePacer::new(Instant::now());

    assert!(toggle_pause(&mut state, &mut audio, &mut pacer));

    assert!(state.is_paused());
    assert!(!state.wants_repaint(), "a paused machine must not repaint");
    assert_eq!(state.status_text(), "Paused");
    assert_eq!(sink.discarded.get(), 1, "queued audio is dropped at once");
    assert!(
        audio.is_muted(),
        "pausing leaves the user's Mute setting alone"
    );
    assert!(
        state.can_toggle_pause(),
        "the item stays enabled while paused"
    );

    state.step_frame(audio.output_mut(), &mut ApuMonitor::new(), 1.0);
    assert_eq!(emulated_frame(&state), frame, "no frame steps while paused");
    assert!(
        sink.chunks.borrow().is_empty() && sink.stereo_chunks.borrow().is_empty(),
        "no audio is pushed while paused"
    );
}

#[test]
fn resuming_re_arms_pacing_and_steps_again() {
    let mut state = running_state();
    run_frames(&mut state, 12);
    let frame = emulated_frame(&state);
    let (output, _sink) = audio_output();
    let mut audio = GuiAudio::new();
    audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, || Ok(output));
    let mut pacer = FramePacer::new(Instant::now());
    assert!(toggle_pause(&mut state, &mut audio, &mut pacer));
    // A long pause must not be replayed as a catch-up burst on resume.
    let mut pacer = FramePacer::new(Instant::now() - Duration::from_secs(60));

    assert!(toggle_pause(&mut state, &mut audio, &mut pacer));

    assert!(!state.is_paused());
    assert!(state.wants_repaint());
    assert_eq!(state.status_text(), "Loaded: game.nes");
    assert_eq!(
        pacer.steps(Instant::now()),
        1,
        "the pacer is re-armed: one on-time frame, no burst"
    );
    run_frames(&mut state, 1);
    assert_eq!(emulated_frame(&state), frame + 1, "stepping resumes");
}

#[test]
fn both_resets_clear_the_pause() {
    for kind in [ResetKind::Hard, ResetKind::Soft] {
        let mut state = running_state();
        let (output, _sink) = audio_output();
        let mut audio = GuiAudio::new();
        audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, || Ok(output));
        let mut pacer = FramePacer::new(Instant::now());
        assert!(toggle_pause(&mut state, &mut audio, &mut pacer));

        state.apply_reset(kind);

        assert!(!state.is_paused(), "{kind:?} reset clears the pause");
        assert!(state.wants_repaint(), "{kind:?} reset resumes repaints");
        assert_eq!(state.status_text(), "Loaded: game.nes");
    }
}

#[test]
fn loading_a_new_rom_starts_unpaused() {
    let mut state = running_state();
    let (output, _sink) = audio_output();
    let mut audio = GuiAudio::new();
    audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, || Ok(output));
    let mut pacer = FramePacer::new(Instant::now());
    assert!(toggle_pause(&mut state, &mut audio, &mut pacer));

    let state = state.with_load_input(
        chosen("second.nes", Ok(test_ines())),
        audio::DEFAULT_SAMPLE_RATE,
        test_texture,
    );

    assert!(!state.is_paused());
    assert!(state.wants_repaint());
    assert_eq!(state.status_text(), "Loaded: second.nes");
}

#[test]
fn a_load_failure_outranks_the_paused_status_but_keeps_the_pause() {
    let mut state = running_state();
    let (output, _sink) = audio_output();
    let mut audio = GuiAudio::new();
    audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, || Ok(output));
    let mut pacer = FramePacer::new(Instant::now());
    assert!(toggle_pause(&mut state, &mut audio, &mut pacer));

    let state = state.with_load_input(
        chosen("broken.nes", Err("invalid iNES header".to_owned())),
        audio::DEFAULT_SAMPLE_RATE,
        test_texture,
    );

    assert!(state.is_paused(), "a failed load changes no machine state");
    assert_eq!(state.status_text(), "Failed to load: invalid iNES header");
}

#[test]
fn pause_is_unavailable_without_a_rom_while_halted_and_while_rewinding() {
    let (output, sink) = audio_output();
    let mut audio = GuiAudio::new();
    audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, || Ok(output));
    let mut pacer = FramePacer::new(Instant::now());

    let mut empty = LoadState::empty();
    assert!(!empty.can_toggle_pause());
    assert!(!toggle_pause(&mut empty, &mut audio, &mut pacer));
    assert_eq!(empty.status_text(), "No ROM loaded");

    let mut halted = running_state();
    halted.record_frame_result(ExecuteResult::Stop(3));
    assert!(!halted.can_toggle_pause());
    assert!(!toggle_pause(&mut halted, &mut audio, &mut pacer));
    assert!(!halted.is_paused());
    assert_eq!(halted.status_text(), "Stopped with code 3");

    let mut rewinding = running_state();
    run_frames(&mut rewinding, 120);
    assert!(rewinding.enter_rewind());
    assert!(!rewinding.can_toggle_pause());
    assert!(!toggle_pause(&mut rewinding, &mut audio, &mut pacer));
    assert!(!rewinding.is_paused());
    assert!(rewinding.rewind_active());

    assert_eq!(sink.discarded.get(), 0, "no refused toggle discards audio");
}

#[test]
fn rewind_entry_is_refused_while_paused() {
    let mut state = running_state();
    run_frames(&mut state, 120);
    let (output, _sink) = audio_output();
    let mut audio = GuiAudio::new();
    audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, || Ok(output));
    let mut pacer = FramePacer::new(Instant::now());
    assert!(toggle_pause(&mut state, &mut audio, &mut pacer));

    assert!(!state.enter_rewind(), "one freeze at a time");
    assert!(!state.rewind_active());
    assert!(state.is_paused());

    assert!(toggle_pause(&mut state, &mut audio, &mut pacer));
    assert!(state.enter_rewind(), "resuming first re-opens Rewind entry");
}

#[test]
fn the_rewind_entry_pass_keeps_the_repaint_loop_alive() {
    let mut state = running_state();
    run_frames(&mut state, 120);
    assert!(!state.rewind_active());

    // The entry pass: Rewind Mode was not active at its start, but the
    // pad is polled only inside a pass, so this pass must still request
    // the next one or gamepad Rewind input is never seen again.
    assert!(state.enter_rewind());
    assert!(
        frozen_pass_repaints(false, &state),
        "the entry pass must request a repaint"
    );
    assert!(frozen_pass_repaints(true, &state), "active passes repaint");

    // The exit pass (commit or cancel already applied) still repaints
    // once, via the was-active half; normal play repaints from there.
    assert!(state.commit_rewind());
    assert!(!state.rewind_active());
    assert!(frozen_pass_repaints(true, &state));

    // A user Pause deliberately requests no repaint: it is treated like
    // halted, with pad losses picked up on the next event-driven pass.
    let (output, _sink) = audio_output();
    let mut audio = GuiAudio::new();
    audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, || Ok(output));
    let mut pacer = FramePacer::new(Instant::now());
    assert!(toggle_pause(&mut state, &mut audio, &mut pacer));
    assert!(
        !frozen_pass_repaints(false, &state),
        "a user Pause requests no repaint"
    );
}

#[test]
fn a_config_window_opening_while_paused_leaves_the_pause() {
    let mut state = running_state();
    run_frames(&mut state, 12);
    let frame = emulated_frame(&state);
    let (output, _sink) = audio_output();
    let mut audio = GuiAudio::new();
    audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, || Ok(output));
    let mut pacer = FramePacer::new(Instant::now());
    assert!(toggle_pause(&mut state, &mut audio, &mut pacer));

    // The config-opening session transition the UI runs: it ends a Rewind
    // session if one is active and must not touch the user pause.
    let _ = leave_rewind_for_config(&mut state, &mut audio, &mut pacer);

    assert!(
        state.is_paused(),
        "closing config never resumes a user pause"
    );
    state.step_frame(audio.output_mut(), &mut ApuMonitor::new(), 1.0);
    assert_eq!(emulated_frame(&state), frame, "still frozen");
}

#[test]
fn nothing_loaded_never_requests_repaints() {
    assert!(!LoadState::empty().wants_repaint());
    let failed = LoadState::empty().with_load_input(
        chosen("broken.nes", Err("invalid iNES header".to_owned())),
        audio::DEFAULT_SAMPLE_RATE,
        test_texture,
    );
    assert!(!failed.wants_repaint());
}

#[test]
fn loading_a_new_rom_clears_the_halt() {
    let mut state = LoadState::empty().with_load_input(
        chosen("first.nes", Ok(test_ines())),
        audio::DEFAULT_SAMPLE_RATE,
        test_texture,
    );
    state.record_frame_result(ExecuteResult::Halt);
    assert!(state.is_halted());

    let state = state.with_load_input(
        chosen("second.nes", Ok(test_ines())),
        audio::DEFAULT_SAMPLE_RATE,
        test_texture,
    );

    assert!(!state.is_halted());
    assert!(state.wants_repaint());
    assert_eq!(state.status_text(), "Loaded: second.nes");
}

#[test]
fn a_failed_load_keeps_a_halted_machine_halted() {
    let mut state = LoadState::empty().with_load_input(
        chosen("game.nes", Ok(test_ines())),
        audio::DEFAULT_SAMPLE_RATE,
        test_texture,
    );
    state.record_frame_result(ExecuteResult::Halt);

    let state = state.with_load_input(
        chosen("broken.nes", Err("invalid iNES header".to_owned())),
        audio::DEFAULT_SAMPLE_RATE,
        test_texture,
    );

    assert!(state.is_halted());
    assert!(!state.wants_repaint());
    assert_eq!(state.status_text(), "Failed to load: invalid iNES header");
}

#[test]
fn parse_failure_reads_invalid_ines_header() {
    let path = std::env::temp_dir().join(format!(
        "nes_gui_invalid_{}_{}.nes",
        std::process::id(),
        line!()
    ));
    std::fs::write(&path, b"not a rom").unwrap();

    assert_eq!(load_ines_file(&path).unwrap_err(), "invalid iNES header");

    std::fs::remove_file(&path).unwrap();
}

#[test]
fn unreadable_file_reports_the_os_error() {
    let path = std::env::temp_dir().join(format!(
        "nes_gui_missing_{}_{}.nes",
        std::process::id(),
        line!()
    ));
    let _ = std::fs::remove_file(&path);

    let error = load_ines_file(&path).unwrap_err();

    assert!(
        error.contains("No such file or directory"),
        "unexpected error: {error}"
    );
}

/// Feed the pacer repaint timestamps at `hz` for `seconds` and count steps.
fn paced_steps(hz: u32, seconds: u32) -> u32 {
    let start = std::time::Instant::now();
    let mut pacer = FramePacer::new(start);
    let mut steps = 0;
    for i in 1..=hz as u64 * seconds as u64 {
        let now = start + Duration::from_secs_f64(i as f64 / hz as f64);
        steps += pacer.steps(now);
    }
    steps
}

#[test]
fn the_pacer_steps_at_the_nes_frame_rate_whatever_the_repaint_rate() {
    // The audio device consumes the machine's APU Sample Rate in samples
    // per second (44 100 Hz by default; the GUI choice may differ), so the
    // pacer must produce one NES frame per FRAME_DURATION regardless of
    // how often egui repaints.
    let expected = (10.0 / FRAME_DURATION.as_secs_f64()).round() as i64;
    for hz in [58, 60, 144] {
        let steps = paced_steps(hz, 10) as i64;
        assert!(
            (steps - expected).abs() <= 1,
            "repaint {hz} Hz stepped {steps} frames, expected ~{expected}"
        );
    }
}

#[test]
fn repeated_repaints_at_the_same_instant_step_one_frame() {
    let now = std::time::Instant::now();
    let mut pacer = FramePacer::new(now);

    assert_eq!(pacer.steps(now), 1);
    for _ in 0..100 {
        assert_eq!(pacer.steps(now), 0, "an event repaint must not add a frame");
    }
}

#[test]
fn a_long_stall_resyncs_instead_of_bursting() {
    let start = std::time::Instant::now();
    let mut pacer = FramePacer::new(start);
    let stalled = start + Duration::from_secs(5);

    assert_eq!(pacer.steps(stalled), FramePacer::MAX_CATCH_UP);
    // The deadline resynced to the stall, so the next pass runs one frame.
    assert_eq!(pacer.steps(stalled), 1);
    assert!(pacer.time_until_next(stalled) <= FRAME_DURATION);
}

#[test]
fn pacer_due_frames_scale_with_playback_speed() {
    use crate::input::PlaybackSpeed;

    let start = std::time::Instant::now();
    // One nominal frame interval after construction: the initial deadline
    // plus this interval are due at 1x, five quarter-intervals at 4x, and
    // only the initial deadline at 1/4x.
    let mut normal = FramePacer::new(start);
    assert_eq!(
        normal.steps_at(start + FRAME_DURATION, PlaybackSpeed::Normal),
        2
    );
    let mut fast = FramePacer::new(start);
    assert_eq!(
        fast.steps_at(start + FRAME_DURATION, PlaybackSpeed::Fast),
        5
    );
    let mut slow = FramePacer::new(start);
    assert_eq!(
        slow.steps_at(start + FRAME_DURATION, PlaybackSpeed::Slow),
        1
    );
    // At four nominal intervals the 1/4x pacer has its second frame due.
    assert_eq!(
        slow.steps_at(start + FRAME_DURATION * 4, PlaybackSpeed::Slow),
        1
    );
    assert_eq!(
        slow.steps_at(start + FRAME_DURATION * 4, PlaybackSpeed::Slow),
        0
    );
}

#[test]
fn pacer_catch_up_cap_and_long_lag_resync_hold_at_modified_speeds() {
    use crate::input::PlaybackSpeed;

    let start = std::time::Instant::now();
    let stalled = start + Duration::from_secs(5);
    // The cap bounds wall-clock burst time: three nominal intervals'
    // worth of frames (twelve quarter-interval frames at 4x, one
    // quadruple-interval frame at 1/4x), then the long-lag resync.
    let mut fast = FramePacer::new(start);
    assert_eq!(
        fast.steps_at(stalled, PlaybackSpeed::Fast),
        FramePacer::MAX_CATCH_UP * 4
    );
    assert_eq!(fast.steps_at(stalled, PlaybackSpeed::Fast), 1, "resynced");

    let mut slow = FramePacer::new(start);
    assert_eq!(slow.steps_at(stalled, PlaybackSpeed::Slow), 1);
    assert_eq!(slow.steps_at(stalled, PlaybackSpeed::Slow), 1, "resynced");
}

#[test]
fn opening_a_config_window_marks_it_open_and_drops_the_capture() {
    let mut config = ConfigWindowState {
        capture: Some(CaptureRequest::Hotkey(HotkeyCommand::Mute)),
        ..ConfigWindowState::default()
    };

    config.open(ConfigWindow::Input);

    assert!(config.is_open());
    assert!(config.is_showing(ConfigWindow::Input));
    assert_eq!(
        config.capture, None,
        "the key that opened the window cannot bind a cell"
    );
}

#[test]
fn opening_one_config_window_replaces_the_other() {
    let mut config = ConfigWindowState::default();
    config.open(ConfigWindow::Input);

    config.open(ConfigWindow::Hotkeys);

    assert!(config.is_showing(ConfigWindow::Hotkeys));
    assert!(!config.is_showing(ConfigWindow::Input));
}

#[test]
fn closing_returns_the_releases_suppressed_while_open() {
    let mut config = ConfigWindowState::default();
    config.open(ConfigWindow::Input);
    config.suppress([
        PadEdge::Press(PadPort::A, Button::A),
        PadEdge::Release(PadPort::A, Button::A),
    ]);

    config.close();

    assert!(!config.is_open());
    assert_eq!(
        config.take_pending_releases(),
        vec![PadEdge::Release(PadPort::A, Button::A)],
        "only releases are replayed; a suppressed press never reached the machine"
    );
    assert!(
        config.take_pending_releases().is_empty(),
        "draining is one-shot"
    );
}

#[test]
fn an_unmodified_hotkey_refuses_a_controller_capture() {
    let hotkeys = HotkeysConfig::default();

    assert_eq!(
        controller_capture_conflict(&hotkeys, Key::M).map(|notice| notice.text()),
        Some("M is already bound to the Mute hotkey.".to_owned())
    );
    assert_eq!(
        controller_capture_conflict(&hotkeys, Key::Q),
        None,
        "Ctrl+Q is modified and may share the base key"
    );
    assert_eq!(controller_capture_conflict(&hotkeys, Key::S), None);
}

#[test]
fn a_controller_binding_refuses_an_unmodified_hotkey_capture() {
    let input = InputConfig::default();

    assert_eq!(
        hotkey_capture_conflict(&input, Hotkey::new(Key::Z, HotkeyModifiers::NONE), false)
            .map(|notice| notice.text()),
        Some("Z is already bound to Controller 1 A.".to_owned())
    );
    assert_eq!(
        hotkey_capture_conflict(&input, Hotkey::new(Key::Z, HotkeyModifiers::CTRL), false),
        None,
        "a modified hotkey may share the base key"
    );
    assert_eq!(
        hotkey_capture_conflict(&input, Hotkey::new(Key::S, HotkeyModifiers::NONE), false),
        None
    );
}

#[test]
fn a_turbo_keyboard_cell_also_refuses_an_unmodified_hotkey_capture() {
    let mut input = InputConfig::default();
    input.set_turbo_keyboard(PadPort::A, Button::A, Some(Key::T));

    assert_eq!(
        hotkey_capture_conflict(&input, Hotkey::new(Key::T, HotkeyModifiers::NONE), false)
            .map(|notice| notice.text()),
        Some("T is already bound to Controller 1 Turbo A.".to_owned())
    );
}

#[test]
fn a_speed_keyboard_cell_also_refuses_an_unmodified_hotkey_capture() {
    let mut input = InputConfig::default();
    input.set_speed_keyboard(SpeedKind::Fast, Some(Key::T));

    assert_eq!(
        hotkey_capture_conflict(&input, Hotkey::new(Key::T, HotkeyModifiers::NONE), false)
            .map(|notice| notice.text()),
        Some("T is already bound to Controller 1 Speed Fast.".to_owned())
    );
}

#[test]
fn a_held_keyboard_speed_key_is_forgotten_across_a_pause() {
    let mut app = NesGuiApp::with_loaded(loaded_configs_for_test());
    app.load = running_state();
    app.input.set_speed_keyboard(SpeedKind::Fast, Some(Key::Q));
    press_keyboard_key(&mut app, Key::Q);
    assert_eq!(app.speed.multiplier(), PlaybackSpeed::Fast);

    assert!(app.toggle_pause());
    assert_eq!(
        app.speed.multiplier(),
        PlaybackSpeed::Normal,
        "Pause suspends keyboard speed instead of preserving it like Turbo"
    );
    assert!(!app.held_keys.any_held());

    assert!(app.toggle_pause());
    app.resume_pending_keys(|key| key == Key::Q);
    assert_eq!(
        app.speed.multiplier(),
        PlaybackSpeed::Normal,
        "a still-held speed key does not re-engage after resume"
    );

    let mut immediate = Vec::new();
    let released = app
        .held_keys
        .route(&[key_event(Key::Q, false)], &app.input, false);
    app.drain_key_input(released, &mut immediate);
    press_keyboard_key(&mut app, Key::Q);
    assert_eq!(
        app.speed.multiplier(),
        PlaybackSpeed::Fast,
        "released and pressed again, the remapped key engages"
    );
}

#[test]
fn remapped_keyboard_speed_keys_cancel_while_both_held() {
    let mut app = NesGuiApp::with_loaded(loaded_configs_for_test());
    app.load = running_state();
    app.input.set_speed_keyboard(SpeedKind::Fast, Some(Key::Q));
    app.input.set_speed_keyboard(SpeedKind::Slow, Some(Key::W));

    press_keyboard_key(&mut app, Key::Q);
    assert_eq!(app.speed.multiplier(), PlaybackSpeed::Fast);
    press_keyboard_key(&mut app, Key::W);
    assert_eq!(
        app.speed.multiplier(),
        PlaybackSpeed::Normal,
        "both remapped speed keys held cancel to 1x"
    );

    let mut immediate = Vec::new();
    let released = app
        .held_keys
        .route(&[key_event(Key::Q, false)], &app.input, false);
    app.drain_key_input(released, &mut immediate);
    assert_eq!(
        app.speed.multiplier(),
        PlaybackSpeed::Slow,
        "releasing fast leaves the still-held slow key in effect"
    );

    let released = app
        .held_keys
        .route(&[key_event(Key::W, false)], &app.input, false);
    app.drain_key_input(released, &mut immediate);
    assert_eq!(app.speed.multiplier(), PlaybackSpeed::Normal);
}

#[test]
fn keyboard_repeats_never_change_the_multiplier() {
    let mut app = NesGuiApp::with_loaded(loaded_configs_for_test());
    app.load = running_state();
    app.input.set_speed_keyboard(SpeedKind::Fast, Some(Key::Q));
    press_keyboard_key(&mut app, Key::Q);
    assert_eq!(app.speed.multiplier(), PlaybackSpeed::Fast);

    for _ in 0..3 {
        let repeat = egui::Event::Key {
            key: Key::Q,
            physical_key: None,
            pressed: true,
            repeat: true,
            modifiers: egui::Modifiers::NONE,
        };
        let routed = app.held_keys.route(&[repeat], &app.input, false);
        assert!(routed.speed.is_empty(), "an OS repeat engages nothing");
        let mut immediate = Vec::new();
        app.drain_key_input(routed, &mut immediate);
        assert_eq!(
            app.speed.multiplier(),
            PlaybackSpeed::Fast,
            "repeats do not stack or drop the held speed"
        );
    }

    let mut immediate = Vec::new();
    let released = app
        .held_keys
        .route(&[key_event(Key::Q, false)], &app.input, false);
    app.drain_key_input(released, &mut immediate);
    assert_eq!(
        app.speed.multiplier(),
        PlaybackSpeed::Normal,
        "one release ends the one real press, however many repeats fell between"
    );
}

#[test]
fn port_b_keyboard_sources_never_change_playback_speed() {
    let mut app = NesGuiApp::with_loaded(loaded_configs_for_test());
    app.load = running_state();
    app.input.set_speed_keyboard(SpeedKind::Fast, Some(Key::Q));
    app.input.set_keyboard(PadPort::B, Button::A, Some(Key::K));
    app.input
        .set_turbo_keyboard(PadPort::B, Button::A, Some(Key::J));

    let routed = app
        .held_keys
        .route(&[key_event(Key::K, true)], &app.input, false);
    assert_eq!(
        routed.edges,
        vec![PadEdge::Press(PadPort::B, Button::A)],
        "the key drives Port B normally"
    );
    assert!(routed.speed.is_empty(), "Port B keys are not speed sources");
    let mut immediate = Vec::new();
    app.drain_key_input(routed, &mut immediate);
    press_keyboard_key(&mut app, Key::J);
    assert_eq!(
        app.speed.multiplier(),
        PlaybackSpeed::Normal,
        "neither Port B normal nor Port B Turbo keys touch speed"
    );
}

#[test]
fn entering_rewind_clears_keyboard_speed_until_repressed() {
    let mut app = NesGuiApp::with_loaded(loaded_configs_for_test());
    app.load = running_state();
    app.input.set_speed_keyboard(SpeedKind::Fast, Some(Key::Q));
    press_keyboard_key(&mut app, Key::Q);
    assert_eq!(app.speed.multiplier(), PlaybackSpeed::Fast);

    app.begin_rewind();
    assert_eq!(
        app.speed.multiplier(),
        PlaybackSpeed::Normal,
        "Rewind entry suspends speed instead of preserving it like Turbo"
    );
    assert!(!app.speed.any_held());

    app.finish_rewind();
    app.resume_pending_keys(|key| key == Key::Q);
    assert_eq!(
        app.speed.multiplier(),
        PlaybackSpeed::Normal,
        "a still-held speed key does not re-engage after Rewind exit"
    );

    let mut immediate = Vec::new();
    let released = app
        .held_keys
        .route(&[key_event(Key::Q, false)], &app.input, false);
    app.drain_key_input(released, &mut immediate);
    press_keyboard_key(&mut app, Key::Q);
    assert_eq!(
        app.speed.multiplier(),
        PlaybackSpeed::Fast,
        "released and pressed again, the key engages"
    );
}

#[test]
fn a_halt_clears_keyboard_speed_until_repressed() {
    let mut app = NesGuiApp::with_loaded(loaded_configs_for_test());
    app.load = running_state();
    app.input.set_speed_keyboard(SpeedKind::Fast, Some(Key::Q));
    press_keyboard_key(&mut app, Key::Q);
    assert_eq!(app.speed.multiplier(), PlaybackSpeed::Fast);

    app.load.record_frame_result(ExecuteResult::Halt);
    assert!(app.load.is_halted());
    app.clear_speed_on_halt();
    assert_eq!(
        app.speed.multiplier(),
        PlaybackSpeed::Normal,
        "a halt clears any held speed"
    );
    assert!(!app.held_keys.any_held());

    let mut immediate = Vec::new();
    let released = app
        .held_keys
        .route(&[key_event(Key::Q, false)], &app.input, false);
    app.drain_key_input(released, &mut immediate);
    press_keyboard_key(&mut app, Key::Q);
    assert_eq!(
        app.speed.multiplier(),
        PlaybackSpeed::Fast,
        "released and pressed again, the key engages"
    );
}

#[test]
fn a_pad_loss_forgets_keyboard_speed_so_its_release_cannot_cancel_a_pad_engagement() {
    let mut app = NesGuiApp::with_loaded(loaded_configs_for_test());
    app.load = running_state();
    app.input.set_speed_keyboard(SpeedKind::Fast, Some(Key::Q));
    press_keyboard_key(&mut app, Key::Q);
    assert_eq!(
        app.speed.multiplier(),
        PlaybackSpeed::Fast,
        "keyboard fast held"
    );

    // Port A pad loss while the keyboard key is still held.
    app.apply_speed_edges([SpeedEdge::Cancel]);
    assert_eq!(
        app.speed.multiplier(),
        PlaybackSpeed::Normal,
        "pad loss clears speed"
    );
    assert!(
        !app.held_keys.any_held(),
        "the keyboard engagement is forgotten too"
    );

    // A (new) pad's fast trigger engages.
    app.apply_speed_edges([SpeedEdge::Engage(SpeedKind::Fast)]);
    assert_eq!(
        app.speed.multiplier(),
        PlaybackSpeed::Fast,
        "pad fast engaged"
    );

    // Releasing the forgotten keyboard key must emit no Disengage that
    // would drive the pad's engagement to zero.
    let mut immediate = Vec::new();
    let released = app
        .held_keys
        .route(&[key_event(Key::Q, false)], &app.input, false);
    assert!(
        released.speed.is_empty(),
        "the forgotten key's release emits nothing"
    );
    app.drain_key_input(released, &mut immediate);
    assert_eq!(
        app.speed.multiplier(),
        PlaybackSpeed::Fast,
        "the pad engagement survives the keyboard release"
    );

    app.apply_speed_edges([SpeedEdge::Disengage(SpeedKind::Fast)]);
    assert_eq!(app.speed.multiplier(), PlaybackSpeed::Normal);

    // The keyboard key works again once released and pressed again.
    press_keyboard_key(&mut app, Key::Q);
    assert_eq!(app.speed.multiplier(), PlaybackSpeed::Fast);
}

#[test]
fn with_no_speed_binding_held_the_1x_paths_are_unchanged() {
    // Resolver and suffix: nothing held is exactly 1x with no suffix.
    let mut app = NesGuiApp::with_loaded(loaded_configs_for_test());
    app.load = running_state();
    assert_eq!(app.speed.multiplier(), PlaybackSpeed::Normal);
    assert_eq!(app.speed.status_suffix(), None);
    assert!(!app.speed.any_held());

    // Pacing: one nominal interval yields the nominal two due frames
    // (the construction deadline plus one interval), as at 1x before.
    let start = std::time::Instant::now();
    let mut pacer = FramePacer::new(start);
    assert_eq!(
        pacer.steps_at(start + FRAME_DURATION, app.speed.multiplier()),
        2
    );

    // Turbo at 1x: a latch press still autofires on the next step.
    press_turbo(&mut app, PadPort::A, Button::A, 12);
    assert_eq!(
        app.turbo.step_frame(),
        vec![PadEdge::Press(PadPort::A, Button::A)]
    );

    // Audio and Rewind recording at 1x: real samples reach the sink and
    // the buffer captures one entry per twelve emulated frames.
    let mut state = running_state();
    let (mut audio, sink) = audio_output();
    let mut monitor = ApuMonitor::new();
    state.step_frame_with_capture_at_speed(Some(&mut audio), &mut monitor, 1.0, true, false, true);
    assert!(
        !sink.chunks.borrow().is_empty(),
        "at 1x the frame's samples reach the sink"
    );
    for _ in 0..11 {
        state.step_frame_with_capture_at_speed(None, &mut monitor, 1.0, true, false, true);
    }
    assert_eq!(emulated_frame(&state), 12);
    assert_eq!(
        buffered_entries(&state),
        1,
        "one Rewind entry after twelve frames at 1x"
    );
}

/// A unique settings file under the temp dir, cleaned by the caller.
fn temp_settings(tag: &str) -> std::path::PathBuf {
    std::env::temp_dir()
        .join(format!("nes_gui_cross_{}_{tag}", std::process::id()))
        .join(config::SETTINGS_FILE)
}

#[test]
fn all_settings_sections_coexist_in_one_document() {
    let path = temp_settings("all");
    std::fs::create_dir_all(path.parent().unwrap()).unwrap();
    std::fs::write(
        &path,
        "# my settings\n\n# input stays here\n[input]\nfuture = \"keep\"\n\n# font stays here\n[font]\nfuture = \"keep\"\n\n# audio stays here\n[audio]\nfuture = \"keep\"\n\n# widener stays here\n[audio.stereo_widener]\nfuture = \"keep\"\n\n# hotkeys stay here\n[hotkeys]\nfuture = \"keep\"\n\n# language stays here\n[language]\nfuture = \"keep\"\n",
    )
    .unwrap();

    let mut input = InputConfig::load_from(Some(path.clone()));
    input.set_keyboard(PadPort::A, Button::A, Some(Key::Z));
    let mut font = FontConfig::load_from(Some(path.clone()));
    font.set(font::FontChoice {
        size: 20.0,
        family: Some("Cross Family".to_owned()),
    });
    let mut audio = AudioConfig::load_from(Some(path.clone()));
    audio.set_gain(2.0);
    audio.set_strategy(StereoEffect::Widener);
    audio.set_stereo_width(0.75);
    let mut hotkeys = HotkeysConfig::load_from(Some(path.clone()));
    hotkeys.set(
        HotkeyCommand::Exit,
        Some(Hotkey::new(Key::F7, HotkeyModifiers::CTRL)),
    );
    let mut language = LanguageConfig::load_from(Some(path.clone()));
    language.set(Language::SimplifiedChinese);

    // Each section reloads its own value from the shared document.
    assert_eq!(
        InputConfig::load_from(Some(path.clone())).keyboard_button(PadPort::A, Key::Z),
        Some(Button::A)
    );
    let font = FontConfig::load_from(Some(path.clone()));
    assert_eq!(font.base_size(), 20.0);
    assert_eq!(font.family(), Some("Cross Family"));
    let audio = AudioConfig::load_from(Some(path.clone()));
    assert_eq!(audio.gain(), 2.0);
    assert!(audio.stereo_enabled());
    assert_eq!(audio.stereo_width(), 0.75);
    assert_eq!(
        HotkeysConfig::load_from(Some(path.clone())).binding(HotkeyCommand::Exit),
        Some(Hotkey::new(Key::F7, HotkeyModifiers::CTRL))
    );
    assert_eq!(
        LanguageConfig::load_from(Some(path.clone())).saved(),
        Some(Language::SimplifiedChinese)
    );

    // ...and every save left the other sections' comments and unknown
    // keys alone.
    let body = std::fs::read_to_string(&path).unwrap();
    for marker in [
        "# my settings",
        "# input stays here",
        "# font stays here",
        "# audio stays here",
        "# widener stays here",
        "# hotkeys stay here",
        "# language stays here",
    ] {
        assert!(body.contains(marker), "lost {marker:?}: {body}");
    }
    for section in [
        "input",
        "font",
        "audio",
        "audio.stereo_widener",
        "hotkeys",
        "language",
    ] {
        assert!(
            body.contains(&format!("[{section}]")),
            "lost [{section}]: {body}"
        );
    }
    assert_eq!(body.matches("future = \"keep\"").count(), 6, "{body}");
    std::fs::remove_dir_all(path.parent().unwrap()).unwrap();
}

#[test]
fn closing_drops_the_armed_capture() {
    let mut config = ConfigWindowState {
        capture: Some(CaptureRequest::Hotkey(HotkeyCommand::Mute)),
        ..ConfigWindowState::default()
    };

    config.close();

    assert_eq!(config.capture, None);
}

/// Step `frames` emulated frames with Rewind capture enabled.
fn run_frames(state: &mut LoadState, frames: usize) {
    let mut monitor = ApuMonitor::new();
    for _ in 0..frames {
        state.step_frame_with_capture(None, &mut monitor, 1.0, true);
    }
}

fn emulated_frame(state: &LoadState) -> u64 {
    match state {
        LoadState::Running { machine, .. } => machine.frame_no() as u64,
        LoadState::Empty { .. } => panic!("expected a running machine"),
    }
}

fn buffered_entries(state: &LoadState) -> usize {
    match state {
        LoadState::Running { rewind, .. } => rewind.len(),
        LoadState::Empty { .. } => panic!("expected a running machine"),
    }
}

#[test]
fn rewind_captures_one_entry_every_twelfth_frame() {
    let mut state = running_state();
    run_frames(&mut state, 11);
    assert_eq!(buffered_entries(&state), 0, "nothing before the boundary");
    run_frames(&mut state, 1);
    assert_eq!(buffered_entries(&state), 1, "first Frame boundary");
    run_frames(&mut state, 24);
    assert_eq!(buffered_entries(&state), 3);
}

#[test]
fn rewind_steps_back_a_second_and_previews_the_stored_frame() {
    let mut state = running_state();
    run_frames(&mut state, 120); // entries at frames 12, 24, ..., 120
    assert_eq!(buffered_entries(&state), 10);

    assert!(state.enter_rewind());
    assert_eq!(state.rewind_preview_frame(), Some(120));
    assert_eq!(state.rewind_offset_seconds(), Some(0.0));

    assert!(state.step_rewind());
    assert_eq!(state.rewind_preview_frame(), Some(60), "one second back");
    assert_eq!(state.rewind_offset_seconds(), Some(1.0));
    assert_eq!(
        state.rewind_overlay_text().as_deref(),
        Some("Rewind 1.0s   A Resume   B Cancel")
    );
    assert_eq!(
        emulated_frame(&state),
        120,
        "preview does not touch the machine"
    );

    assert!(state.step_rewind());
    assert_eq!(
        state.rewind_preview_frame(),
        Some(12),
        "clamped at the oldest"
    );
    assert!(state.step_rewind());
    assert_eq!(state.rewind_preview_frame(), Some(12), "still clamped");
}

#[test]
fn rewind_commit_restores_the_preview_and_keeps_older_history() {
    let mut state = running_state();
    run_frames(&mut state, 120);
    assert!(state.enter_rewind());
    assert!(state.step_rewind());
    assert_eq!(state.rewind_preview_frame(), Some(60));

    assert!(state.commit_rewind());

    assert!(!state.rewind_active());
    assert_eq!(
        emulated_frame(&state),
        60,
        "the previewed entry is restored"
    );
    assert!(state.enter_rewind());
    assert_eq!(
        state.rewind_preview_frame(),
        Some(60),
        "newer entries are gone, so the committed entry is newest"
    );
    assert!(state.step_rewind());
    assert_eq!(
        state.rewind_preview_frame(),
        Some(12),
        "older history survived the commit"
    );
}

#[test]
fn rewind_cancel_restores_the_newest_and_keeps_the_buffer() {
    let mut state = running_state();
    run_frames(&mut state, 120);
    assert!(state.enter_rewind());
    assert!(state.step_rewind());
    assert_eq!(state.rewind_preview_frame(), Some(60));

    assert!(state.cancel_rewind());

    assert!(!state.rewind_active());
    assert_eq!(emulated_frame(&state), 120, "newest entry restored");
    assert_eq!(buffered_entries(&state), 10, "cancel keeps the buffer");
}

#[test]
fn rewind_works_from_a_halted_machine_and_commit_resumes_it() {
    let mut state = running_state();
    run_frames(&mut state, 24);
    state.record_frame_result(ExecuteResult::Halt);
    assert!(state.is_halted());

    assert!(state.enter_rewind());
    assert!(state.step_rewind());
    assert!(state.commit_rewind());

    assert!(!state.is_halted(), "a healthy restore clears the halt");
    assert_eq!(emulated_frame(&state), 12);
    run_frames(&mut state, 1);
    assert!(emulated_frame(&state) > 12, "the machine runs again");
}

#[test]
fn a_reset_clears_the_rewind_buffer() {
    let mut state = running_state();
    run_frames(&mut state, 24);
    assert_eq!(buffered_entries(&state), 2);
    state.apply_reset(ResetKind::Soft);
    assert_eq!(buffered_entries(&state), 0, "soft reset clears");

    let mut state = running_state();
    run_frames(&mut state, 24);
    assert_eq!(buffered_entries(&state), 2);
    state.apply_reset(ResetKind::Hard);
    assert_eq!(buffered_entries(&state), 0, "hard reset clears");
}

#[test]
fn a_rom_load_clears_the_rewind_buffer() {
    let mut state = running_state();
    run_frames(&mut state, 24);
    assert_eq!(buffered_entries(&state), 2);

    state = state.with_load_input(
        chosen("other.nes", Ok(test_ines())),
        audio::DEFAULT_SAMPLE_RATE,
        test_texture,
    );

    assert_eq!(buffered_entries(&state), 0, "history never spans machines");
}

#[test]
fn a_frame_loop_soft_reset_clears_rewind_and_leaves_the_mode() {
    let mut state = running_state();
    run_frames(&mut state, 24);
    assert!(state.enter_rewind());

    state.record_frame_result(ExecuteResult::ShouldReset);

    assert!(!state.rewind_active());
    assert_eq!(buffered_entries(&state), 0);
    assert_eq!(state.rewind_preview_frame(), None);
    assert!(!state.enter_rewind(), "no old entry can be restored");
}

#[test]
fn a_reset_during_rewind_mode_forgets_every_entry() {
    for kind in [ResetKind::Hard, ResetKind::Soft] {
        let mut state = running_state();
        run_frames(&mut state, 24);
        assert!(state.enter_rewind());

        state.apply_reset(kind);

        assert!(!state.rewind_active(), "{kind:?} reset ends the mode");
        assert_eq!(buffered_entries(&state), 0, "{kind:?} reset clears");
        assert_eq!(state.rewind_preview_frame(), None);
        assert!(!state.enter_rewind(), "{kind:?}: nothing to restore");
    }
}

#[test]
fn a_rom_load_during_rewind_mode_replaces_the_machine_and_the_mode() {
    let mut state = running_state();
    run_frames(&mut state, 24);
    assert!(state.enter_rewind());

    state = state.with_load_input(
        chosen("other.nes", Ok(test_ines())),
        audio::DEFAULT_SAMPLE_RATE,
        test_texture,
    );

    assert!(!state.rewind_active(), "the old mode does not survive");
    assert_eq!(buffered_entries(&state), 0, "history never spans machines");
    assert_eq!(state.rewind_preview_frame(), None);
    assert!(!state.enter_rewind(), "no entry from the old machine");
}

#[test]
fn commit_and_cancel_each_end_the_rewind_session_once() {
    for commit in [true, false] {
        let mut state = running_state();
        run_frames(&mut state, 120);
        assert!(state.enter_rewind());
        assert!(state.step_rewind());

        let (output, sink) = audio_output();
        let mut audio = GuiAudio::new();
        audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, || Ok(output));
        audio.set_rewind_muted(true);
        let mut pacer = FramePacer::new(Instant::now() - Duration::from_secs(1));

        let restored = if commit {
            state.commit_rewind()
        } else {
            state.cancel_rewind()
        };
        assert!(restored);
        assert!(end_rewind_session(&mut state, &mut audio, &mut pacer));
        assert!(
            !end_rewind_session(&mut state, &mut audio, &mut pacer),
            "a second call must not discard or re-arm again"
        );

        assert_eq!(sink.discarded.get(), 1, "queued audio dropped once");
        assert!(!audio.rewind_muted());
        assert_eq!(
            pacer.steps(Instant::now()),
            1,
            "the pacer is re-armed: no catch-up burst"
        );
    }
}

#[test]
fn opening_a_config_window_cancels_rewind_and_leaves_no_mode_state() {
    let mut state = running_state();
    run_frames(&mut state, 120);
    assert!(state.enter_rewind());
    assert!(state.step_rewind());
    assert_eq!(state.rewind_preview_frame(), Some(60));

    let (output, sink) = audio_output();
    let mut audio = GuiAudio::new();
    audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, || Ok(output));
    audio.set_rewind_muted(true);
    let mut pacer = FramePacer::new(Instant::now() - Duration::from_secs(1));

    assert!(leave_rewind_for_config(&mut state, &mut audio, &mut pacer));

    assert!(!state.rewind_active(), "the mode does not survive");
    assert_eq!(state.rewind_preview_frame(), None);
    assert_eq!(emulated_frame(&state), 120, "cancel restores newest");
    assert_eq!(buffered_entries(&state), 10, "cancel keeps the buffer");
    assert!(!audio.rewind_muted());
    assert_eq!(sink.discarded.get(), 1);
    assert_eq!(pacer.steps(Instant::now()), 1, "pacing restarts");

    assert!(
        !leave_rewind_for_config(&mut state, &mut audio, &mut pacer),
        "closing the window has nothing left to clean up"
    );
    assert_eq!(sink.discarded.get(), 1);
}

#[test]
fn opening_a_config_window_at_the_newest_entry_keeps_the_live_machine() {
    let mut state = running_state();
    run_frames(&mut state, 125); // live frame 125, newest entry 120

    assert!(state.enter_rewind());
    assert!(state.rewind_at_newest());

    let (output, sink) = audio_output();
    let mut audio = GuiAudio::new();
    audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, || Ok(output));
    audio.set_rewind_muted(true);
    let mut pacer = FramePacer::new(Instant::now() - Duration::from_secs(1));

    assert!(leave_rewind_for_config(&mut state, &mut audio, &mut pacer));

    assert_eq!(
        emulated_frame(&state),
        125,
        "opening a window must not silently rewind to the last capture"
    );
    assert!(!state.rewind_active(), "the mode does not survive");
    assert_eq!(buffered_entries(&state), 10, "the buffer is kept");
    assert!(!audio.rewind_muted());
    assert_eq!(sink.discarded.get(), 1, "queued audio dropped once");
    assert_eq!(pacer.steps(Instant::now()), 1, "pacing restarts");
}

#[test]
fn the_config_pause_keeps_the_machine_runnable_after_it_closes() {
    let mut state = running_state();
    run_frames(&mut state, 120);
    assert!(state.enter_rewind());
    assert!(state.step_rewind());

    let (output, _sink) = audio_output();
    let mut audio = GuiAudio::new();
    audio.ensure_open(audio::DEFAULT_SAMPLE_RATE, || Ok(output));
    audio.set_rewind_muted(true);
    let mut pacer = FramePacer::new(Instant::now());
    leave_rewind_for_config(&mut state, &mut audio, &mut pacer);

    // Closing the window re-arms the pacer and the machine steps again
    // from the restored newest frame, with no rewind state involved.
    let pacer = FramePacer::new(Instant::now());
    run_frames(&mut state, 12);

    assert_eq!(emulated_frame(&state), 132, "emulation resumes");
    assert!(!state.rewind_active());
    assert_eq!(
        pacer.time_until_next(Instant::now()),
        Duration::ZERO,
        "a fresh pacer is immediately due"
    );
}

#[test]
fn holding_y_scrubs_on_the_repeat_clock_and_release_stops() {
    let mut state = running_state();
    run_frames(&mut state, 120); // entries at frames 12..120
    assert!(state.enter_rewind());
    let start = Instant::now();

    assert!(state.step_rewind(), "the tap steps one second");
    assert_eq!(state.rewind_preview_frame(), Some(60));

    assert!(state.hold_rewind(start), "arming keeps the preview");
    assert_eq!(state.rewind_preview_frame(), Some(60), "no step yet");
    assert!(state.hold_rewind(start + Duration::from_millis(49)));
    assert_eq!(state.rewind_preview_frame(), Some(60), "not due");
    assert!(state.hold_rewind(start + Duration::from_millis(50)));
    assert_eq!(state.rewind_preview_frame(), Some(48), "4x: one entry");
    assert!(state.hold_rewind(start + Duration::from_millis(100)));
    assert_eq!(state.rewind_preview_frame(), Some(36));

    state.release_rewind_hold();
    assert!(state.hold_rewind(start + Duration::from_millis(500)));
    assert_eq!(
        state.rewind_preview_frame(),
        Some(36),
        "release stops immediately; a new hold re-arms"
    );
    assert!(state.hold_rewind(start + Duration::from_millis(550)));
    assert_eq!(state.rewind_preview_frame(), Some(24));
}

#[test]
fn the_hold_clamps_at_the_oldest_entry_and_the_overlay_shows_the_maximum() {
    let mut state = running_state();
    run_frames(&mut state, 120);
    assert!(state.enter_rewind());
    let start = Instant::now();
    state.step_rewind();

    for millis in (0..=1000).step_by(50) {
        state.hold_rewind(start + Duration::from_millis(millis));
    }

    assert_eq!(state.rewind_preview_frame(), Some(12), "the oldest entry");
    assert_eq!(
        state.rewind_overlay_text().as_deref(),
        Some("Rewind 1.8s (oldest)   A Resume   B Cancel")
    );
    // Further rewind input is a no-op, never a wrap.
    state.hold_rewind(start + Duration::from_secs(60));
    assert_eq!(state.rewind_preview_frame(), Some(12));
    assert!(state.commit_rewind(), "the clamped entry commits");
}

#[test]
fn disabling_rewind_clears_the_history_and_leaves_the_mode() {
    let mut state = running_state();
    run_frames(&mut state, 24);
    assert!(state.enter_rewind());

    state.clear_rewind();

    assert_eq!(buffered_entries(&state), 0);
    assert!(!state.rewind_active());
}

#[test]
fn changing_depth_resizes_the_running_buffer_and_trims_the_oldest() {
    let mut state = running_state();
    run_frames(&mut state, 720); // 60 entries, capped at the 10 s capacity of 50
    assert_eq!(buffered_entries(&state), 50);

    state.set_rewind_depth(5);

    assert_eq!(buffered_entries(&state), 25, "5 seconds of entries");
    assert!(state.enter_rewind());
    assert_eq!(
        state.rewind_preview_frame(),
        Some(720),
        "the newest entry survives the trim"
    );
}

#[test]
fn capture_is_refused_while_rewind_mode_is_active() {
    let mut state = running_state();
    run_frames(&mut state, 24);
    assert!(state.enter_rewind());
    let before = buffered_entries(&state);

    run_frames(&mut state, 24);

    assert_eq!(buffered_entries(&state), before);
}

#[test]
fn an_open_menu_popup_is_seen_at_the_start_of_the_next_pass() {
    let ctx = Context::default();
    let popup = egui::Id::unique("menu_popup_regression");
    // A menu opens during one pass...
    let mut output = ctx.run_ui(egui::RawInput::default(), |ctx| {
        egui::Popup::open_id(ctx, popup);
    });
    output.textures_delta.clear();
    // ...and the next pass decides whether to reveal the floating bar
    // before drawing any menu. ctx.any_popup_open() only sees popups drawn
    // in the current pass, so it reads false here; menu_popup_open must
    // see the state carried over from the previous pass.
    let mut seen = None;
    let mut output = ctx.run_ui(egui::RawInput::default(), |ctx| {
        seen = Some((menu_popup_open(ctx), ctx.any_popup_open()));
    });
    output.textures_delta.clear();
    assert_eq!(
        seen,
        Some((true, false)),
        "the reveal decision needs the popup state from the previous pass"
    );
}

/// Only the two 8-bit sRGB surface formats take the linear-output path.
#[test]
fn only_srgb_texture_formats_take_the_linear_path() {
    assert!(is_srgb(wgpu::TextureFormat::Bgra8UnormSrgb));
    assert!(is_srgb(wgpu::TextureFormat::Rgba8UnormSrgb));
    assert!(!is_srgb(wgpu::TextureFormat::Bgra8Unorm));
    assert!(!is_srgb(wgpu::TextureFormat::Rgba8Unorm));
}

/// The frame shader parses and validates with naga, the validator wgpu
/// itself uses, so a WGSL typo fails in `just unit-test` without a GPU.
#[test]
fn the_frame_shader_validates() {
    let module =
        naga::front::wgsl::parse_str(include_str!("frame.wgsl")).expect("frame.wgsl parses");
    naga::valid::Validator::new(
        naga::valid::ValidationFlags::all(),
        naga::valid::Capabilities::all(),
    )
    .validate(&module)
    .expect("frame.wgsl validates");

    let entries: Vec<&str> = module
        .entry_points
        .iter()
        .map(|entry| entry.name.as_str())
        .collect();
    for required in [
        "vs_main",
        "fs_main",
        "fs_main_srgb",
        "fs_crt_lite",
        "fs_crt_lite_srgb",
        "fs_scanlines",
        "fs_scanlines_srgb",
        "fs_crt_arcade",
        "fs_crt_arcade_srgb",
        "fs_lcd_grid",
        "fs_lcd_grid_srgb",
        "fs_scale2x",
        "fs_scale2x_srgb",
        "fs_scale3x",
        "fs_scale3x_srgb",
        "fs_scale4x",
        "fs_scale4x_srgb",
        "fs_super_eagle",
        "fs_super_eagle_srgb",
        "fs_hq2x",
        "fs_hq2x_srgb",
        "fs_hq3x",
        "fs_hq3x_srgb",
        "fs_hq4x",
        "fs_hq4x_srgb",
        "fs_xbr",
        "fs_xbr_srgb",
        "fs_2xsai",
        "fs_2xsai_srgb",
        "fs_super_2xsai",
        "fs_super_2xsai_srgb",
        "fs_super_xbr_pass0",
        "fs_super_xbr_pass1",
        "fs_super_xbr_pass2",
        "fs_super_xbr_final",
        "fs_super_xbr_final_srgb",
        "fs_scalefx_pass0",
        "fs_scalefx_pass1",
        "fs_scalefx_pass2",
        "fs_scalefx_pass3",
        "fs_scalefx_final",
        "fs_scalefx_final_srgb",
        "fs_xbr_hybrid_pass0",
        "fs_xbr_hybrid_pass1",
        "fs_xbr_hybrid_final",
        "fs_xbr_hybrid_final_srgb",
    ] {
        assert!(
            entries.contains(&required),
            "missing entry point {required}: {entries:?}"
        );
    }
}

/// A wgpu device plus the frame GPU built for it, shared by the opt-in
/// GPU tests below.
fn test_gpu() -> (wgpu::Device, wgpu::Queue, FrameGpu) {
    let instance = wgpu::Instance::default();
    let adapter =
        pollster::block_on(instance.request_adapter(&wgpu::RequestAdapterOptions::default()))
            .expect("an adapter");
    let (device, queue) =
        pollster::block_on(adapter.request_device(&wgpu::DeviceDescriptor::default()))
            .expect("a device");
    let gpu = FrameGpu::new(&device, wgpu::TextureFormat::Rgba8Unorm).expect("pipelines");
    (device, queue, gpu)
}

/// Chain (and single-pass) creation failure degrades as ADR 0053
/// prescribes: `FrameGpu::from_shader` logs once and returns `None`, so
/// the app keeps the plain egui frame and the saved Filter Selection is
/// untouched. Needs a wgpu adapter, like the other GPU tests.
#[test]
#[ignore = "needs a wgpu adapter; run with just video-filter-gpu-test"]
fn a_broken_frame_shader_degrades_to_no_gpu_resources() {
    let instance = wgpu::Instance::default();
    let adapter =
        pollster::block_on(instance.request_adapter(&wgpu::RequestAdapterOptions::default()))
            .expect("an adapter");
    let (device, _queue) =
        pollster::block_on(adapter.request_device(&wgpu::DeviceDescriptor::default()))
            .expect("a device");
    assert!(
        FrameGpu::from_shader(&device, wgpu::TextureFormat::Rgba8Unorm, "not wgsl").is_none(),
        "a rejected shader must degrade to no GPU resources (plain frame)"
    );
}

/// Deterministic and high-frequency: every NES pixel differs.
fn test_frame() -> Vec<u8> {
    let mut rgba = Vec::with_capacity(FRAME_WIDTH * FRAME_HEIGHT * 4);
    for y in 0..FRAME_HEIGHT {
        for x in 0..FRAME_WIDTH {
            rgba.extend_from_slice(&[
                (x as u8).wrapping_mul(3),
                (y as u8).wrapping_mul(5),
                ((x ^ y) as u8).wrapping_mul(7),
                255,
            ]);
        }
    }
    rgba
}

/// Render one Video Filter over the uploaded frame and read the whole RGBA
/// image back, tightly packed (the wgpu row padding is stripped).
fn render_filter(
    device: &wgpu::Device,
    queue: &wgpu::Queue,
    gpu: &FrameGpu,
    filter: VideoFilter,
    width: u32,
    height: u32,
) -> Vec<u8> {
    // Chain filters first render their passes into native-size
    // intermediates (the final pass below then samples the last one);
    // single-pass filters have no chain and skip straight through. The
    // frame was uploaded by the caller before this render.
    gpu.execute_chain(device, queue, filter);
    let target = device.create_texture(&wgpu::TextureDescriptor {
        label: Some("video filter test target"),
        size: wgpu::Extent3d {
            width,
            height,
            depth_or_array_layers: 1,
        },
        mip_level_count: 1,
        sample_count: 1,
        dimension: wgpu::TextureDimension::D2,
        format: wgpu::TextureFormat::Rgba8Unorm,
        usage: wgpu::TextureUsages::RENDER_ATTACHMENT | wgpu::TextureUsages::COPY_SRC,
        view_formats: &[],
    });
    let view = target.create_view(&wgpu::TextureViewDescriptor::default());
    let mut encoder = device.create_command_encoder(&wgpu::CommandEncoderDescriptor::default());
    {
        let mut pass = encoder.begin_render_pass(&wgpu::RenderPassDescriptor {
            label: Some("video filter test pass"),
            color_attachments: &[Some(wgpu::RenderPassColorAttachment {
                view: &view,
                resolve_target: None,
                ops: wgpu::Operations {
                    load: wgpu::LoadOp::Clear(wgpu::Color::BLACK),
                    store: wgpu::StoreOp::Store,
                },
                depth_slice: None,
            })],
            depth_stencil_attachment: None,
            timestamp_writes: None,
            occlusion_query_set: None,
            multiview_mask: None,
        });
        pass.set_pipeline(gpu.pipeline_for(filter));
        pass.set_bind_group(0, gpu.bind_group_for(filter), &[]);
        pass.draw(0..3, 0..1);
    }
    let unpadded = width * 4;
    let padded =
        unpadded.div_ceil(wgpu::COPY_BYTES_PER_ROW_ALIGNMENT) * wgpu::COPY_BYTES_PER_ROW_ALIGNMENT;
    let readback = device.create_buffer(&wgpu::BufferDescriptor {
        label: Some("video filter test readback"),
        size: u64::from(padded) * u64::from(height),
        usage: wgpu::BufferUsages::COPY_DST | wgpu::BufferUsages::MAP_READ,
        mapped_at_creation: false,
    });
    encoder.copy_texture_to_buffer(
        wgpu::TexelCopyTextureInfo {
            texture: &target,
            mip_level: 0,
            origin: wgpu::Origin3d::ZERO,
            aspect: wgpu::TextureAspect::All,
        },
        wgpu::TexelCopyBufferInfo {
            buffer: &readback,
            layout: wgpu::TexelCopyBufferLayout {
                offset: 0,
                bytes_per_row: Some(padded),
                rows_per_image: Some(height),
            },
        },
        wgpu::Extent3d {
            width,
            height,
            depth_or_array_layers: 1,
        },
    );
    queue.submit([encoder.finish()]);
    readback.slice(..).map_async(wgpu::MapMode::Read, |_| {});
    device
        .poll(wgpu::PollType::wait_indefinitely())
        .expect("the readback maps");
    let data = readback.slice(..).get_mapped_range().expect("mapped range");
    let mut out = Vec::with_capacity((unpadded * height) as usize);
    for row in 0..height {
        let start = (row * padded) as usize;
        out.extend_from_slice(&data[start..start + unpadded as usize]);
    }
    drop(data);
    readback.unmap();
    out
}

/// One RGBA pixel of a tightly packed image.
fn pixel(rgba: &[u8], width: u32, x: u32, y: u32) -> [u8; 4] {
    let start = ((y * width + x) * 4) as usize;
    rgba[start..start + 4].try_into().expect("four channels")
}

/// Opt-in GPU golden (#333): render each accepted filter look over a fixed
/// synthetic frame at `max(3, N)` (ADR 0058) and compare a 64x64 crop. It
/// needs a wgpu adapter, so it is ignored by default and run by
/// `just video-filter-gpu-test`. Set `NES_GUI_UPDATE_GOLDEN=1` to rewrite
/// the goldens after an accepted look change.
#[test]
#[ignore = "needs a wgpu adapter; run with just video-filter-gpu-test"]
fn video_filter_golden() {
    let (device, queue, gpu) = test_gpu();
    gpu.upload(&queue, &test_frame());

    const CROP: u32 = 64;
    for filter in VideoFilter::ALL {
        let scale = filter.native_scale().max(3);
        let width = FRAME_WIDTH as u32 * scale;
        let height = FRAME_HEIGHT as u32 * scale;
        let rendered = render_filter(&device, &queue, &gpu, filter, width, height);
        let mut got = Vec::with_capacity((CROP * CROP * 4) as usize);
        for y in 0..CROP {
            for x in 0..CROP {
                got.extend_from_slice(&pixel(&rendered, width, x, y));
            }
        }

        let golden_path = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join(format!(
            "goldens/video-filter-{}-{}x-64x64.rgba",
            filter.id(),
            scale
        ));
        if std::env::var_os("NES_GUI_UPDATE_GOLDEN").is_some() {
            std::fs::create_dir_all(golden_path.parent().unwrap()).unwrap();
            std::fs::write(&golden_path, &got).unwrap();
            continue;
        }
        let golden = std::fs::read(&golden_path).unwrap_or_else(|error| {
            panic!(
                "cannot read {} ({error}); regenerate with NES_GUI_UPDATE_GOLDEN=1",
                golden_path.display()
            )
        });
        assert_eq!(got.len(), golden.len(), "{} golden size", filter.id());
        let max_diff = got
            .iter()
            .zip(&golden)
            .map(|(a, b)| a.abs_diff(*b))
            .max()
            .unwrap_or(0);
        assert!(
            max_diff <= 3,
            "Video Filter {} golden drifted (max channel diff {max_diff}); if the look \
             change is intended, regenerate with NES_GUI_UPDATE_GOLDEN=1",
            filter.id()
        );
    }
}

/// Opt-in 4K timing companion to the golden: one full-frame pass per
/// filter, printed for the record. No assertion: GPU clocks and adapters
/// vary. Run with `just video-filter-gpu-test`.
#[test]
#[ignore = "needs a wgpu adapter; run with just video-filter-gpu-test"]
fn video_filter_4k_timing() {
    let (device, queue, gpu) = test_gpu();

    const WIDTH: u32 = 3840;
    const HEIGHT: u32 = 2160;
    let target = device.create_texture(&wgpu::TextureDescriptor {
        label: Some("video filter 4K timing target"),
        size: wgpu::Extent3d {
            width: WIDTH,
            height: HEIGHT,
            depth_or_array_layers: 1,
        },
        mip_level_count: 1,
        sample_count: 1,
        dimension: wgpu::TextureDimension::D2,
        format: wgpu::TextureFormat::Rgba8Unorm,
        usage: wgpu::TextureUsages::RENDER_ATTACHMENT,
        view_formats: &[],
    });
    let view = target.create_view(&wgpu::TextureViewDescriptor::default());

    for filter in VideoFilter::ALL {
        gpu.execute_chain(&device, &queue, filter);
        let mut warmup = device.create_command_encoder(&wgpu::CommandEncoderDescriptor::default());
        {
            let mut pass = warmup.begin_render_pass(&wgpu::RenderPassDescriptor {
                label: Some("video filter 4K warmup"),
                color_attachments: &[Some(wgpu::RenderPassColorAttachment {
                    view: &view,
                    resolve_target: None,
                    ops: wgpu::Operations {
                        load: wgpu::LoadOp::Clear(wgpu::Color::BLACK),
                        store: wgpu::StoreOp::Store,
                    },
                    depth_slice: None,
                })],
                depth_stencil_attachment: None,
                timestamp_writes: None,
                occlusion_query_set: None,
                multiview_mask: None,
            });
            pass.set_pipeline(gpu.pipeline_for(filter));
            pass.set_bind_group(0, gpu.bind_group_for(filter), &[]);
            pass.draw(0..3, 0..1);
        }
        queue.submit([warmup.finish()]);
        device
            .poll(wgpu::PollType::wait_indefinitely())
            .expect("warmup done");

        const RUNS: u32 = 5;
        let start = std::time::Instant::now();
        for _ in 0..RUNS {
            // Chain passes are part of the filter's cost (they run at
            // native resolution; only the final stage is at 4K).
            gpu.execute_chain(&device, &queue, filter);
            let mut encoder =
                device.create_command_encoder(&wgpu::CommandEncoderDescriptor::default());
            {
                let mut pass = encoder.begin_render_pass(&wgpu::RenderPassDescriptor {
                    label: Some("video filter 4K timing"),
                    color_attachments: &[Some(wgpu::RenderPassColorAttachment {
                        view: &view,
                        resolve_target: None,
                        ops: wgpu::Operations {
                            load: wgpu::LoadOp::Clear(wgpu::Color::BLACK),
                            store: wgpu::StoreOp::Store,
                        },
                        depth_slice: None,
                    })],
                    depth_stencil_attachment: None,
                    timestamp_writes: None,
                    occlusion_query_set: None,
                    multiview_mask: None,
                });
                pass.set_pipeline(gpu.pipeline_for(filter));
                pass.set_bind_group(0, gpu.bind_group_for(filter), &[]);
                pass.draw(0..3, 0..1);
            }
            queue.submit([encoder.finish()]);
            device
                .poll(wgpu::PollType::wait_indefinitely())
                .expect("pass done");
        }
        println!(
            "4K {}: {:.3} ms",
            filter.id(),
            start.elapsed().as_secs_f64() * 1000.0 / f64::from(RUNS)
        );
    }
}

/// Opt-in GPU no-op check: at exactly one device pixel per NES pixel every
/// filter's fade is 0, so each must render byte-identically to Off.
#[test]
#[ignore = "needs a wgpu adapter; run with just video-filter-gpu-test"]
fn video_filters_are_a_no_op_at_1x() {
    let (device, queue, gpu) = test_gpu();
    gpu.upload(&queue, &test_frame());

    let width = FRAME_WIDTH as u32;
    let height = FRAME_HEIGHT as u32;
    let off = render_filter(&device, &queue, &gpu, VideoFilter::Off, width, height);
    for filter in VideoFilter::ALL {
        let got = render_filter(&device, &queue, &gpu, filter, width, height);
        assert!(got == off, "{} is not a no-op at 1x", filter.id());
    }
}

/// Opt-in GPU check at a fractional Fit scale: each upscaler is rendered
/// at (N - 0.5)x, where its fade is `(N - 1.5) / (N - 1)` (0.5 at 2x,
/// 0.75 at 3x, 5/6 at 4x), so each upscaled fragment must differ from both the
/// nearest 1x sample and the full Nx algorithm output. That pins
/// 0 < fade < 1 per native scale. (1.5x cannot serve N=3: every fragment
/// centre then lies exactly on a sub-cell boundary, where the Rust and
/// shader `floor` computations can disagree by rounding.)
#[test]
#[ignore = "needs a wgpu adapter; run with just video-filter-gpu-test"]
fn video_filter_fades_in_at_a_fractional_scale() {
    let (device, queue, gpu) = test_gpu();
    // Flat 8x8 blocks: the upscalers only rewrite a pixel when its
    // neighbours tie, which a per-pixel gradient almost never does.
    const PALETTE: [[u8; 3]; 4] = [[220, 40, 40], [40, 200, 60], [50, 60, 230], [230, 210, 50]];
    let mut frame = Vec::with_capacity(FRAME_WIDTH * FRAME_HEIGHT * 4);
    for y in 0..FRAME_HEIGHT {
        for x in 0..FRAME_WIDTH {
            let color = PALETTE[((x / 8) * 3 + y / 8) % PALETTE.len()];
            frame.extend_from_slice(&[color[0], color[1], color[2], 255]);
        }
    }
    gpu.upload(&queue, &frame);

    let nearest = render_filter(&device, &queue, &gpu, VideoFilter::Off, 256, 240);
    for filter in VideoFilter::ALL {
        let n = filter.native_scale();
        if n < 2 {
            continue;
        }
        let display_scale = n as f32 - 0.5;
        let faded_w = (256.0 * display_scale) as u32;
        let faded_h = (240.0 * display_scale) as u32;
        let full_w = 256 * n;
        let full_h = 240 * n;
        let full = render_filter(&device, &queue, &gpu, filter, full_w, full_h);
        let faded = render_filter(&device, &queue, &gpu, filter, faded_w, faded_h);

        let mut pinned = 0;
        for y in 0..faded_h {
            for x in 0..faded_w {
                // The shader's own cell/sub math on the Nx grid.
                let pos_x = (x as f32 + 0.5) / display_scale;
                let pos_y = (y as f32 + 0.5) / display_scale;
                // Skip fragments on a sub-cell boundary: there the Rust
                // and shader floor computations may legitimately differ
                // by rounding.
                let frac_x = (pos_x * n as f32).fract();
                let frac_y = (pos_y * n as f32).fract();
                if frac_x < 0.001 || frac_x > 0.999 || frac_y < 0.001 || frac_y > 0.999 {
                    continue;
                }
                let cell_x = pos_x.floor();
                let cell_y = pos_y.floor();
                let sub_x = (pos_x * n as f32).floor() - cell_x * n as f32;
                let sub_y = (pos_y * n as f32).floor() - cell_y * n as f32;

                let near = pixel(&nearest, 256, cell_x as u32, cell_y as u32);
                let full_px = pixel(
                    &full,
                    full_w,
                    cell_x as u32 * n + sub_x as u32,
                    cell_y as u32 * n + sub_y as u32,
                );
                // Only pin fragments where nearest and the full algorithm
                // differ enough that the fractional mix cannot round back
                // to either endpoint.
                let spread = near
                    .iter()
                    .zip(full_px.iter())
                    .map(|(a, b)| a.abs_diff(*b))
                    .max()
                    .unwrap();
                if spread < 8 {
                    continue;
                }
                let got = pixel(&faded, faded_w, x, y);
                assert_ne!(got, near, "{} fade is 0 at ({x}, {y})", filter.id());
                assert_ne!(got, full_px, "{} fade is 1 at ({x}, {y})", filter.id());
                pinned += 1;
            }
        }
        assert!(
            pinned > 100,
            "{}: only {pinned} fragments pinned the fade",
            filter.id()
        );
    }
}

/// The two-colour corner frame shared by the Scale3x/Scale4x/HQ3x/HQ4x
/// corner checks: white above/left of NES pixel (10, 10), `dark` at and
/// below/right of it, so (10, 10) is the dark centre pixel enclosed by
/// white above and left.
fn corner_frame(dark: [u8; 4]) -> Vec<u8> {
    const WHITE: [u8; 4] = [240, 240, 240, 255];
    let mut frame = Vec::with_capacity(FRAME_WIDTH * FRAME_HEIGHT * 4);
    for y in 0..FRAME_HEIGHT {
        for x in 0..FRAME_WIDTH {
            let color = if x >= 10 && y >= 10 { dark } else { WHITE };
            frame.extend_from_slice(&color);
        }
    }
    frame
}

/// Render `filter` at native `scale`x over [`corner_frame`] and return
/// the rendered pixels and their width (`256 * scale`).
fn render_corner(filter: VideoFilter, dark: [u8; 4], scale: u32) -> (Vec<u8>, u32) {
    let (device, queue, gpu) = test_gpu();
    gpu.upload(&queue, &corner_frame(dark));
    let width = FRAME_WIDTH as u32 * scale;
    let height = FRAME_HEIGHT as u32 * scale;
    (
        render_filter(&device, &queue, &gpu, filter, width, height),
        width,
    )
}

/// Assert the `N`x`N` block of the centre cell (10, 10) -- device pixels
/// `(10*N .. 10*N+N, 10*N .. 10*N+N)` -- equals the hand-derived
/// `expected` block, pixel by pixel.
fn assert_corner_block<const N: usize>(
    rendered: &[u8],
    width: u32,
    expected: &[[[u8; 4]; N]; N],
    label: &str,
) {
    let origin = 10 * N as u32;
    for (row, expected_row) in expected.iter().enumerate() {
        for (col, want) in expected_row.iter().enumerate() {
            let got = pixel(rendered, width, origin + col as u32, origin + row as u32);
            assert_eq!(&got, want, "{label} corner block at ({col}, {row})");
        }
    }
}

/// Opt-in GPU check of the Scale3x corner rule at native 3x: a two-colour
/// corner (white above/left of (10,10), dark at and below/right of it)
/// renders the centre cell's 3x3 block with the dark colour pulled only
/// into the bottom-right outputs, per the reference EPX equations
/// (E0/E1/E3 take the neighbouring white, the rest stay dark). Expected
/// pixels are that hand-derived 3x3, not a re-render.
#[test]
#[ignore = "needs a wgpu adapter; run with just video-filter-gpu-test"]
fn scale3x_smoothing_at_a_corner_matches_the_reference_rules() {
    const WHITE: [u8; 4] = [240, 240, 240, 255];
    const DARK: [u8; 4] = [10, 10, 200, 255];
    let (rendered, width) = render_corner(VideoFilter::Scale3x, DARK, 3);
    // Centre cell (10, 10) is the dark pixel enclosed by white above and
    // left: its 3x3 block at device (30..33, 30..33) is
    //   W W D
    //   W D D
    //   D D D
    let expected = [
        [WHITE, WHITE, DARK],
        [WHITE, DARK, DARK],
        [DARK, DARK, DARK],
    ];
    assert_corner_block(&rendered, width, &expected, "scale3x");
}

/// Opt-in GPU check of the Scale4x corner rule at native 4x: the same
/// two-colour corner as the Scale3x check, rendered through EPX applied
/// twice (the first EPX turns the centre cell (10, 10) into W D / D D;
/// the second EPX on that 2x image pulls white into the top row and the
/// left column of its 4x4 block). Expected pixels are that hand-derived
/// 4x4 from applying the EPX equations twice, not a re-render.
#[test]
#[ignore = "needs a wgpu adapter; run with just video-filter-gpu-test"]
fn scale4x_smoothing_at_a_corner_matches_epx_applied_twice() {
    const WHITE: [u8; 4] = [240, 240, 240, 255];
    const DARK: [u8; 4] = [10, 10, 200, 255];
    let (rendered, width) = render_corner(VideoFilter::Scale4x, DARK, 4);
    // Centre cell (10, 10): its 4x4 block at device (40..44, 40..44) is
    //   W W W D
    //   W D D D
    //   W D D D
    //   D D D D
    let expected = [
        [WHITE, WHITE, WHITE, DARK],
        [WHITE, DARK, DARK, DARK],
        [WHITE, DARK, DARK, DARK],
        [DARK, DARK, DARK, DARK],
    ];
    assert_corner_block(&rendered, width, &expected, "scale4x");
}

/// Opt-in GPU check of the HQ3x pattern rules at native 3x: a two-colour
/// corner (white above/left of (10,10), dark at and below/right of it)
/// puts the dark centre pixel in pattern 239 (NW/N/NE/W differ, E/SW/S/SE
/// do not). The reference case 239 is, in row-major output order:
/// `if Diff(w4,w2) { PIXEL00_C } else { PIXEL00_2 }`, `PIXEL01_C`,
/// `PIXEL02_1R`, `PIXEL10_C`, `PIXEL11`, `PIXEL12_1`,
/// `if Diff(w8,w4) { PIXEL20_C } else { PIXEL20_2 }`, `PIXEL21_C`,
/// `PIXEL22_1R`. Here both whites make the first test false, so
/// PIXEL00_2 = (2E+W+W)/4, and dark-vs-white makes the second true, so
/// PIXEL20_C; every other output resolves to the dark centre. Expected
/// pixels are that hand-derived 3x3, not a re-render. Both colours are
/// multiples of 16 per channel so every blend above is exact.
#[test]
#[ignore = "needs a wgpu adapter; run with just video-filter-gpu-test"]
fn hq3x_smoothing_at_a_corner_matches_the_reference_rules() {
    const DARK: [u8; 4] = [16, 16, 208, 255];
    const BLEND: [u8; 4] = [128, 128, 224, 255];
    let (rendered, width) = render_corner(VideoFilter::Hq3x, DARK, 3);
    // Centre cell (10, 10) is the dark pixel enclosed by white above and
    // left: its 3x3 block at device (30..33, 30..33) is
    //   BLEND D D
    //   D     D D
    //   D     D D
    let expected = [[BLEND, DARK, DARK], [DARK, DARK, DARK], [DARK, DARK, DARK]];
    assert_corner_block(&rendered, width, &expected, "hq3x");
}

/// Opt-in GPU check of the HQ4x pattern rules at native 4x: the same
/// two-colour corner as HQ3x above puts the dark centre pixel (10, 10) in
/// pattern 47 (NW/N/NE/W/SW differ from the dark centre, E/S/SE do not;
/// 1+2+4+8+32). The reference case 47 is, in row-major output order:
/// `if Diff(w4,w2) { PIXEL00_0 } else { PIXEL00_20 }`, `PIXEL01_0`,
/// `PIXEL02_32`, `PIXEL03_82`, `PIXEL10_0`, `PIXEL11_0`, `PIXEL12_32`,
/// `PIXEL13_82`, `PIXEL20_31`, `PIXEL21_31`, `PIXEL22_70`, `PIXEL23_60`,
/// `PIXEL30_81`, `PIXEL31_81`, `PIXEL32_60`, `PIXEL33_20`. Here both
/// whites make the Diff test false, so output 00 is
/// PIXEL00_20 = Interp2(E, w2, w4) = (2E+W+W)/4, and every other macro
/// interpolates only between dark pixels (E with E-side neighbours w6/w8,
/// or the plain centre), so it resolves to the dark centre. Expected
/// pixels are that hand-derived 4x4, not a re-render. Both colours are
/// multiples of 16 per channel so every blend above is exact.
#[test]
#[ignore = "needs a wgpu adapter; run with just video-filter-gpu-test"]
fn hq4x_smoothing_at_a_corner_matches_the_reference_rules() {
    const DARK: [u8; 4] = [16, 16, 208, 255];
    const BLEND: [u8; 4] = [128, 128, 224, 255];
    let (rendered, width) = render_corner(VideoFilter::Hq4x, DARK, 4);
    // Centre cell (10, 10) is the dark pixel enclosed by white above and
    // left: its 4x4 block at device (40..44, 40..44) is
    //   BLEND D D D
    //   D     D D D
    //   D     D D D
    //   D     D D D
    let expected = [
        [BLEND, DARK, DARK, DARK],
        [DARK, DARK, DARK, DARK],
        [DARK, DARK, DARK, DARK],
        [DARK, DARK, DARK, DARK],
    ];
    assert_corner_block(&rendered, width, &expected, "hq4x");
}

#[test]
fn save_dialog_seed_uses_the_rom_directory_and_stem_state_name() {
    let dir = temp_save_dir("seed");
    let rom_path = dir.join("my game.nes");
    let state = running_state_at(&rom_path);

    assert_eq!(
        state.save_dialog_seed_or_error().ok(),
        Some((dir.clone(), "my game.state".to_string()))
    );
    assert!(state.can_save_state());
    assert!(state.can_load_state());
    assert_eq!(LoadState::empty().save_dialog_seed_or_error().ok(), None);
    assert!(!LoadState::empty().can_save_state());
    assert!(LoadState::empty().can_load_state());
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn a_missing_save_dialog_seed_is_a_reported_save_failure_not_silence() {
    // Running, but the ROM was loaded without a known path: the menu and
    // hotkey are enabled, so the seed failure must reach the status line.
    let mut no_path = running_state();
    assert!(no_path.can_save_state());
    assert_eq!(no_path.save_dialog_seed_or_error().ok(), None);
    let error = no_path.save_dialog_seed_or_error().unwrap_err();
    assert!(!error.is_empty(), "the seed failure names its cause");
    no_path.fail_state_save(error);
    assert!(
        no_path.status_text().starts_with("Save state failed:"),
        "seed failure surfaces on the status line, got: {}",
        no_path.status_text()
    );

    // A ROM path with no file stem cannot seed `<stem>.state` either.
    let no_stem = running_state_at(std::path::Path::new(".."));
    assert!(no_stem.can_save_state());
    assert_eq!(no_stem.save_dialog_seed_or_error().ok(), None);
    assert!(no_stem.save_dialog_seed_or_error().is_err());

    // A non-UTF-8 stem is refused rather than lossily mangled.
    #[cfg(unix)]
    {
        use std::os::unix::ffi::OsStringExt;
        let mut stem = std::ffi::OsString::from_vec(vec![0xff, 0xfe]);
        stem.push(".nes");
        let non_utf8 = running_state_at(&std::path::PathBuf::from(stem));
        assert_eq!(non_utf8.save_dialog_seed_or_error().ok(), None);
        assert!(non_utf8.save_dialog_seed_or_error().is_err());
    }
}

#[test]
fn a_save_writes_an_envelope_with_the_canonical_rom_path_and_a_round_tripping_snapshot() {
    let dir = temp_save_dir("envelope");
    let rom_path = dir.join("game.nes");
    std::fs::write(&rom_path, test_rom_image()).unwrap();
    let mut state = running_state_at(&rom_path);
    run_frames(&mut state, 12);
    let saved_frame = emulated_frame(&state);
    let saved_clock = machine_clock(&state);

    let target = dir.join("game.state");
    assert!(state.save_state_to(&target));
    assert_eq!(state.status_text(), "Saved state: game.state");

    let text = std::fs::read_to_string(&target).unwrap();
    let envelope: serde_json::Value = serde_json::from_str(&text).unwrap();
    let canonical = std::fs::canonicalize(&rom_path).unwrap();
    assert_eq!(
        envelope["rom_path"],
        serde_json::Value::String(canonical.to_str().unwrap().to_string())
    );
    let snapshot = &envelope["snapshot"];
    assert_eq!(snapshot["format_version"], 3);
    assert_eq!(
        snapshot["rom_sha256"],
        sha256_hex(&nes_core::snapshot::rom_sha256(&test_ines()))
    );
    // The nested DTO is the unchanged core snapshot: it restores cleanly.
    let mut fresh = running_state_at(&rom_path);
    run_frames(&mut fresh, 3);
    assert!(
        fresh
            .load_state_from(&target, audio::DEFAULT_SAMPLE_RATE, test_texture)
            .is_loaded()
    );
    assert_eq!(emulated_frame(&fresh), saved_frame);
    assert_eq!(machine_clock(&fresh), saved_clock);
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn a_successful_in_place_load_restores_and_clears_rewind_halt_and_pause() {
    let dir = temp_save_dir("inplace");
    let rom_path = dir.join("game.nes");
    std::fs::write(&rom_path, test_rom_image()).unwrap();
    let mut state = running_state_at(&rom_path);
    run_frames(&mut state, 24);
    let target = dir.join("game.state");
    assert!(state.save_state_to(&target));
    let saved_frame = emulated_frame(&state);
    let saved_clock = machine_clock(&state);

    run_frames(&mut state, 24);
    assert_eq!(buffered_entries(&state), 4);
    // Simulate the frozen states a load must clear: a halt and a user Pause.
    state.record_frame_result(ExecuteResult::Halt);
    if let LoadState::Running { paused, .. } = &mut state {
        *paused = true;
    }

    assert!(
        state
            .load_state_from(&target, audio::DEFAULT_SAMPLE_RATE, test_texture)
            .is_loaded()
    );
    assert_eq!(emulated_frame(&state), saved_frame);
    assert_eq!(machine_clock(&state), saved_clock);
    assert_eq!(buffered_entries(&state), 0, "the Rewind Buffer is cleared");
    assert!(!state.is_halted());
    assert!(!state.is_paused(), "a load clears Pause like a ROM load");
    assert_eq!(state.status_text(), "Loaded state: game.state");
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn an_in_place_load_never_consults_the_stored_rom_path() {
    let dir = temp_save_dir("moved");
    let rom_path = dir.join("game.nes");
    std::fs::write(&rom_path, test_rom_image()).unwrap();
    let mut state = running_state_at(&rom_path);
    run_frames(&mut state, 12);
    let target = dir.join("game.state");
    assert!(state.save_state_to(&target));
    let saved_clock = machine_clock(&state);

    // Point the stored path at a file that does not exist, and delete the
    // ROM itself: the already-loaded bytes are authoritative on a match.
    let mut envelope: serde_json::Value =
        serde_json::from_str(&std::fs::read_to_string(&target).unwrap()).unwrap();
    envelope["rom_path"] = serde_json::Value::String("/nonexistent/moved/game.nes".to_string());
    std::fs::write(&target, serde_json::to_string_pretty(&envelope).unwrap()).unwrap();
    std::fs::remove_file(&rom_path).unwrap();
    run_frames(&mut state, 12);

    assert!(
        state
            .load_state_from(&target, audio::DEFAULT_SAMPLE_RATE, test_texture)
            .is_loaded()
    );
    assert_eq!(machine_clock(&state), saved_clock);
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn a_plain_no_envelope_snapshot_dto_loads_in_place() {
    let dir = temp_save_dir("plain");
    let rom_path = dir.join("game.nes");
    std::fs::write(&rom_path, test_rom_image()).unwrap();
    let mut state = running_state_at(&rom_path);
    run_frames(&mut state, 12);
    let plain = match &state {
        LoadState::Running { machine, .. } => {
            nes_core::snapshot::save_state_json(machine.as_ref()).unwrap()
        }
        LoadState::Empty { .. } => panic!("expected a running machine"),
    };
    let target = dir.join("game.state");
    std::fs::write(&target, &plain).unwrap();
    let saved_clock = machine_clock(&state);
    run_frames(&mut state, 12);

    assert!(
        state
            .load_state_from(&target, audio::DEFAULT_SAMPLE_RATE, test_texture)
            .is_loaded()
    );
    assert_eq!(machine_clock(&state), saved_clock);
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn refused_loads_leave_the_machine_rewind_halt_and_pause_untouched() {
    let dir = temp_save_dir("refused");
    let rom_path = dir.join("game.nes");
    std::fs::write(&rom_path, test_rom_image()).unwrap();
    let mut donor = running_state_at(&rom_path);
    run_frames(&mut donor, 12);
    let valid = match &donor {
        LoadState::Running { machine, .. } => {
            nes_core::snapshot::save_state_json(machine.as_ref()).unwrap()
        }
        LoadState::Empty { .. } => panic!("expected a running machine"),
    };
    let mut wrong_version: serde_json::Value = serde_json::from_str(&valid).unwrap();
    wrong_version["format_version"] = serde_json::json!(99);
    let mut wrong_mapper: serde_json::Value = serde_json::from_str(&valid).unwrap();
    wrong_mapper["cartridge"]["mapper"] = serde_json::json!("MMC1");
    let mut alt_image = test_rom_image();
    alt_image[16] = 1;
    let alt = INesFile::new(alt_image).unwrap();
    let mut alt_machine = NesGuiMachine::new_with_sample_rate(
        &alt,
        nes_core::EmptyPlugin::new(),
        audio::DEFAULT_SAMPLE_RATE,
    );
    alt_machine.process_frame();
    let wrong_rom = nes_core::snapshot::save_state_json(&alt_machine).unwrap();

    let cases: Vec<(&str, String)> = vec![
        ("corrupt", "not json".to_string()),
        ("truncated", valid[..valid.len() / 2].to_string()),
        ("wrong_version", wrong_version.to_string()),
        ("wrong_mapper", wrong_mapper.to_string()),
        ("wrong_rom", wrong_rom),
    ];
    for (name, content) in cases {
        let target = dir.join(format!("{name}.state"));
        std::fs::write(&target, &content).unwrap();
        let mut state = running_state_at(&rom_path);
        run_frames(&mut state, 24);
        let clock = machine_clock(&state);
        let frame = emulated_frame(&state);
        let buffered = buffered_entries(&state);
        state.record_frame_result(ExecuteResult::Halt);
        if let LoadState::Running { paused, .. } = &mut state {
            *paused = true;
        }

        assert!(
            !state
                .load_state_from(&target, audio::DEFAULT_SAMPLE_RATE, test_texture)
                .is_loaded(),
            "{name} must be refused"
        );
        assert_eq!(machine_clock(&state), clock, "{name}: clock untouched");
        assert_eq!(emulated_frame(&state), frame, "{name}: frame untouched");
        assert_eq!(
            buffered_entries(&state),
            buffered,
            "{name}: rewind untouched"
        );
        assert!(state.is_halted(), "{name}: halt untouched");
        assert!(state.is_paused(), "{name}: Pause untouched");
        assert!(
            state.status_text().starts_with("Load state failed: "),
            "{name}: {} ",
            state.status_text()
        );
    }
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn a_failed_save_preserves_the_previous_file_and_leaves_no_temporary_file() {
    let dir = temp_save_dir("savefail");
    // The stored ROM path does not exist, so canonicalization refuses the
    // save before anything is written.
    let mut state = running_state_at(&dir.join("missing.nes"));
    run_frames(&mut state, 12);
    let target = dir.join("game.state");
    std::fs::write(&target, "previous checkpoint").unwrap();

    assert!(!state.save_state_to(&target));
    assert!(
        state.status_text().starts_with("Save state failed: "),
        "{}",
        state.status_text()
    );
    assert_eq!(
        std::fs::read_to_string(&target).unwrap(),
        "previous checkpoint"
    );
    let entries: Vec<_> = std::fs::read_dir(&dir)
        .unwrap()
        .map(|entry| entry.unwrap().file_name())
        .collect();
    assert_eq!(entries.len(), 1, "no temporary file left: {entries:?}");
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn a_save_into_a_missing_directory_fails_without_touching_the_machine() {
    let dir = temp_save_dir("saveio");
    let rom_path = dir.join("game.nes");
    std::fs::write(&rom_path, test_rom_image()).unwrap();
    let mut state = running_state_at(&rom_path);
    run_frames(&mut state, 12);
    let clock = machine_clock(&state);

    assert!(!state.save_state_to(&dir.join("nope/game.state")));
    assert!(state.status_text().starts_with("Save state failed: "));
    assert_eq!(machine_clock(&state), clock);
    let entries: Vec<_> = std::fs::read_dir(&dir)
        .unwrap()
        .map(|entry| entry.unwrap().file_name())
        .collect();
    assert_eq!(entries.len(), 1, "only the ROM file: {entries:?}");
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn save_and_load_are_inert_during_rewind_mode() {
    let dir = temp_save_dir("rewind");
    let rom_path = dir.join("game.nes");
    std::fs::write(&rom_path, test_rom_image()).unwrap();
    let mut state = running_state_at(&rom_path);
    run_frames(&mut state, 24);
    let valid_target = dir.join("valid.state");
    assert!(state.save_state_to(&valid_target));
    run_frames(&mut state, 24);
    let clock = machine_clock(&state);
    assert!(state.enter_rewind());
    assert!(!state.can_save_state());
    assert!(!state.can_load_state());
    let status = state.status_text();

    let refused_target = dir.join("refused.state");
    assert!(!state.save_state_to(&refused_target));
    assert!(!refused_target.exists());
    assert!(
        !state
            .load_state_from(&valid_target, audio::DEFAULT_SAMPLE_RATE, test_texture)
            .is_loaded()
    );
    assert_eq!(machine_clock(&state), clock);
    assert_eq!(state.status_text(), status);
    assert!(state.rewind_active());
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn a_successful_app_load_resets_turbo_held_audio_monitor_and_pause() {
    let dir = temp_save_dir("appload");
    let rom_path = dir.join("game.nes");
    std::fs::write(&rom_path, test_rom_image()).unwrap();
    let mut app = NesGuiApp::with_loaded(loaded_configs_for_test());
    app.load = running_state_at(&rom_path);
    run_frames(&mut app.load, 12);
    let target = dir.join("game.state");
    assert!(app.load.save_state_to(&target));
    let saved_clock = machine_clock(&app.load);
    run_frames(&mut app.load, 12);

    press_turbo(&mut app, PadPort::A, Button::A, 13);
    press_keyboard_key(&mut app, Key::ArrowRight);
    assert!(app.turbo.any_active());
    let (output, sink) = audio_output();
    app.audio.ensure_open(48_000, || Ok(output));
    app.monitor.set_open(true);
    app.monitor.push_mixed(&[0.25, -0.25]);
    assert!(app.monitor.mixed().len() > 0);
    assert!(app.toggle_pause());
    assert!(app.load.is_paused());
    // Entering Pause already discarded once; the load discards again.
    let discarded_before_load = sink.discarded.get();

    app.load_state(&Context::default(), &target);

    assert_eq!(
        sink.discarded.get(),
        discarded_before_load + 1,
        "queued audio is discarded by the load"
    );
    assert!(!app.turbo.any_active(), "Turbo state resets");
    assert!(!app.held_keys.any_held(), "held keys reset");
    assert!(!app.load.is_paused(), "a load clears Pause like a ROM load");
    assert_eq!(app.monitor.mixed().len(), 0, "monitor history clears");
    assert_eq!(machine_clock(&app.load), saved_clock);
    assert_eq!(app.load.status_text(), "Loaded state: game.state");
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn load_from_empty_switches_to_the_stored_rom_and_restores() {
    let dir = temp_save_dir("fromempty");
    let alt_path = dir.join("alt game.nes");
    std::fs::write(&alt_path, alt_rom_image()).unwrap();
    let mut donor = running_state_with(
        &alt_path,
        INesFile::new(alt_rom_image()).expect("alt ROM is valid"),
    );
    run_frames(&mut donor, 12);
    let saved_frame = emulated_frame(&donor);
    let saved_clock = machine_clock(&donor);
    let target = dir.join("alt.state");
    assert!(donor.save_state_to(&target));
    let canonical = std::fs::canonicalize(&alt_path).unwrap();

    let mut state = LoadState::empty();
    assert!(
        state.can_load_state(),
        "Load State is offered with no ROM loaded"
    );
    let outcome = state.load_state_from(&target, audio::DEFAULT_SAMPLE_RATE, test_texture);

    assert_eq!(outcome, StateLoadOutcome::LoadedSwitched(canonical.clone()));
    assert_eq!(emulated_frame(&state), saved_frame);
    assert_eq!(machine_clock(&state), saved_clock);
    assert_eq!(state.status_text(), "Loaded state: alt.state");
    let LoadState::Running {
        rom_path,
        file_name,
        ..
    } = &state
    else {
        panic!("expected a running machine after a switching load");
    };
    assert_eq!(rom_path.as_deref(), Some(canonical.as_path()));
    assert_eq!(file_name, "alt game.nes");
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn load_with_a_different_rom_loaded_swaps_only_after_verification() {
    let dir = temp_save_dir("switch");
    let alt_path = dir.join("alt.nes");
    std::fs::write(&alt_path, alt_rom_image()).unwrap();
    let mut donor = running_state_with(
        &alt_path,
        INesFile::new(alt_rom_image()).expect("alt ROM is valid"),
    );
    run_frames(&mut donor, 12);
    let saved_frame = emulated_frame(&donor);
    let saved_clock = machine_clock(&donor);
    let target = dir.join("alt.state");
    assert!(donor.save_state_to(&target));
    let canonical = std::fs::canonicalize(&alt_path).unwrap();

    let rom_path = dir.join("game.nes");
    std::fs::write(&rom_path, test_rom_image()).unwrap();
    let mut state = running_state_at(&rom_path);
    run_frames(&mut state, 24);
    assert_eq!(buffered_entries(&state), 2);
    state.record_frame_result(ExecuteResult::Halt);
    if let LoadState::Running { paused, .. } = &mut state {
        *paused = true;
    }

    // Build at a non-default rate: the switched machine takes the
    // configured rate the caller passes, exactly as a ROM load does.
    let outcome = state.load_state_from(&target, 22_050, test_texture);

    assert_eq!(outcome, StateLoadOutcome::LoadedSwitched(canonical.clone()));
    assert_eq!(emulated_frame(&state), saved_frame);
    assert_eq!(machine_clock(&state), saved_clock);
    assert_eq!(machine_apu_rate(&state), 22_050);
    assert_eq!(buffered_entries(&state), 0, "the Rewind Buffer is cleared");
    assert!(!state.is_halted(), "halt cleared");
    assert!(
        !state.is_paused(),
        "a switching load clears Pause like a ROM load"
    );
    assert_eq!(state.status_text(), "Loaded state: alt.state");
    let LoadState::Running {
        rom_path: stored,
        file_name,
        ..
    } = &state
    else {
        panic!("expected a running machine after a switching load");
    };
    assert_eq!(stored.as_deref(), Some(canonical.as_path()));
    assert_eq!(file_name, "alt.nes");
    let _ = std::fs::remove_dir_all(&dir);
}

/// Write the alt ROM, save a state from a short donor run, and return
/// the save target plus the canonical alt ROM path stored in it.
fn alt_envelope(dir: &std::path::Path) -> (std::path::PathBuf, std::path::PathBuf) {
    let alt_path = dir.join("alt.nes");
    std::fs::write(&alt_path, alt_rom_image()).unwrap();
    let mut donor = running_state_with(
        &alt_path,
        INesFile::new(alt_rom_image()).expect("alt ROM is valid"),
    );
    run_frames(&mut donor, 12);
    let target = dir.join("alt.state");
    assert!(donor.save_state_to(&target));
    let canonical = std::fs::canonicalize(&alt_path).unwrap();
    (target, canonical)
}

/// A running game-ROM session frozen by a halt and a user Pause, with
/// Rewind entries buffered: the state a refused load must not touch.
fn frozen_game_state(dir: &std::path::Path) -> LoadState {
    let rom_path = dir.join("game.nes");
    std::fs::write(&rom_path, test_rom_image()).unwrap();
    let mut state = running_state_at(&rom_path);
    run_frames(&mut state, 24);
    state.record_frame_result(ExecuteResult::Halt);
    if let LoadState::Running { paused, .. } = &mut state {
        *paused = true;
    }
    state
}

fn assert_frozen_game_untouched(state: &LoadState, clock: u64, frame: u64, buffered: usize) {
    assert_eq!(machine_clock(state), clock, "clock untouched");
    assert_eq!(emulated_frame(state), frame, "frame untouched");
    assert_eq!(buffered_entries(state), buffered, "Rewind Buffer untouched");
    assert!(state.is_halted(), "halt untouched");
    assert!(state.is_paused(), "Pause untouched");
    assert!(
        state.status_text().starts_with("Load state failed: "),
        "{}",
        state.status_text()
    );
}

#[test]
fn a_switching_load_with_a_missing_stored_rom_fails_untouched() {
    let dir = temp_save_dir("missingrom");
    let (target, canonical) = alt_envelope(&dir);
    std::fs::remove_file(&canonical).unwrap();

    // From empty: stays empty, one status-line failure.
    let mut empty = LoadState::empty();
    let outcome = empty.load_state_from(&target, audio::DEFAULT_SAMPLE_RATE, test_texture);
    assert_eq!(outcome, StateLoadOutcome::Refused);
    assert!(matches!(empty, LoadState::Empty { .. }));
    assert!(
        empty.status_text().starts_with("Load state failed: "),
        "{}",
        empty.status_text()
    );

    // With a different ROM loaded: machine, Rewind Buffer, halt and
    // Pause all stay exactly as they were.
    let mut state = frozen_game_state(&dir);
    let clock = machine_clock(&state);
    let frame = emulated_frame(&state);
    let buffered = buffered_entries(&state);
    let outcome = state.load_state_from(&target, audio::DEFAULT_SAMPLE_RATE, test_texture);
    assert_eq!(outcome, StateLoadOutcome::Refused);
    assert_frozen_game_untouched(&state, clock, frame, buffered);
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn a_switching_load_with_an_unreadable_or_invalid_stored_rom_fails_untouched() {
    let dir = temp_save_dir("badrom");
    let (target, canonical) = alt_envelope(&dir);
    let original = std::fs::read_to_string(&target).unwrap();

    // Invalid ROM contents at the stored path.
    std::fs::write(&canonical, b"not a ROM").unwrap();
    let mut state = frozen_game_state(&dir);
    let clock = machine_clock(&state);
    let frame = emulated_frame(&state);
    let buffered = buffered_entries(&state);
    assert_eq!(
        state.load_state_from(&target, audio::DEFAULT_SAMPLE_RATE, test_texture),
        StateLoadOutcome::Refused
    );
    assert_frozen_game_untouched(&state, clock, frame, buffered);

    // The stored path is now a directory: reading it fails.
    std::fs::remove_file(&canonical).unwrap();
    std::fs::create_dir(&canonical).unwrap();
    assert_eq!(
        state.load_state_from(&target, audio::DEFAULT_SAMPLE_RATE, test_texture),
        StateLoadOutcome::Refused
    );
    assert_frozen_game_untouched(&state, clock, frame, buffered);
    assert_eq!(std::fs::read_to_string(&target).unwrap(), original);
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn a_switching_load_without_a_stored_rom_path_is_refused_untouched() {
    let dir = temp_save_dir("norompath");
    let alt_path = dir.join("alt.nes");
    std::fs::write(&alt_path, alt_rom_image()).unwrap();
    let mut donor = running_state_with(
        &alt_path,
        INesFile::new(alt_rom_image()).expect("alt ROM is valid"),
    );
    run_frames(&mut donor, 12);
    let plain = match &donor {
        LoadState::Running { machine, .. } => {
            nes_core::snapshot::save_state_json(machine.as_ref()).unwrap()
        }
        LoadState::Empty { .. } => panic!("expected a running machine"),
    };
    let target = dir.join("plain.state");
    std::fs::write(&target, &plain).unwrap();

    // No ROM loaded: a plain DTO can only load on a hash match, and
    // there is no loaded ROM to match.
    let mut empty = LoadState::empty();
    assert_eq!(
        empty.load_state_from(&target, audio::DEFAULT_SAMPLE_RATE, test_texture),
        StateLoadOutcome::Refused
    );
    assert!(matches!(empty, LoadState::Empty { .. }));
    assert!(empty.status_text().starts_with("Load state failed: "));

    // A different ROM loaded: same refusal, session untouched.
    let mut state = frozen_game_state(&dir);
    let clock = machine_clock(&state);
    let frame = emulated_frame(&state);
    let buffered = buffered_entries(&state);
    assert_eq!(
        state.load_state_from(&target, audio::DEFAULT_SAMPLE_RATE, test_texture),
        StateLoadOutcome::Refused
    );
    assert_frozen_game_untouched(&state, clock, frame, buffered);
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn a_replaced_rom_at_the_stored_path_is_refused_on_the_temporary_machine() {
    let dir = temp_save_dir("replacedrom");
    let (target, canonical) = alt_envelope(&dir);
    // Same path, different bytes: the saved hash no longer matches.
    std::fs::write(&canonical, test_rom_image()).unwrap();

    let mut empty = LoadState::empty();
    assert_eq!(
        empty.load_state_from(&target, audio::DEFAULT_SAMPLE_RATE, test_texture),
        StateLoadOutcome::Refused
    );
    assert!(matches!(empty, LoadState::Empty { .. }));

    let mut state = frozen_game_state(&dir);
    let clock = machine_clock(&state);
    let frame = emulated_frame(&state);
    let buffered = buffered_entries(&state);
    assert_eq!(
        state.load_state_from(&target, audio::DEFAULT_SAMPLE_RATE, test_texture),
        StateLoadOutcome::Refused
    );
    assert_frozen_game_untouched(&state, clock, frame, buffered);
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn corrupt_and_mismatched_files_are_refused_on_the_switching_path() {
    let dir = temp_save_dir("switchcorrupt");
    let (target, _canonical) = alt_envelope(&dir);
    let envelope_text = std::fs::read_to_string(&target).unwrap();

    // Corrupt save file, loaded from empty: the peek fails before any
    // ROM is read, and the empty state is untouched but for the status.
    let corrupt = dir.join("corrupt.state");
    std::fs::write(&corrupt, &envelope_text[..envelope_text.len() / 2]).unwrap();
    let mut empty = LoadState::empty();
    assert_eq!(
        empty.load_state_from(&corrupt, audio::DEFAULT_SAMPLE_RATE, test_texture),
        StateLoadOutcome::Refused
    );
    assert!(matches!(empty, LoadState::Empty { .. }));
    assert!(empty.status_text().starts_with("Load state failed: "));

    // Wrong version and wrong mapper inside an otherwise valid
    // envelope: the temporary machine refuses, a running different ROM
    // is untouched.
    for name in ["wrong_version", "wrong_mapper"] {
        let mut envelope: serde_json::Value = serde_json::from_str(&envelope_text).unwrap();
        if name == "wrong_version" {
            envelope["snapshot"]["format_version"] = serde_json::json!(99);
        } else {
            envelope["snapshot"]["cartridge"]["mapper"] = serde_json::json!("MMC1");
        }
        let mutated = dir.join(format!("{name}.state"));
        std::fs::write(&mutated, serde_json::to_string_pretty(&envelope).unwrap()).unwrap();

        let mut state = frozen_game_state(&dir);
        let clock = machine_clock(&state);
        let frame = emulated_frame(&state);
        let buffered = buffered_entries(&state);
        assert_eq!(
            state.load_state_from(&mutated, audio::DEFAULT_SAMPLE_RATE, test_texture),
            StateLoadOutcome::Refused,
            "{name} must be refused by the temporary machine"
        );
        assert_frozen_game_untouched(&state, clock, frame, buffered);
    }
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn a_successful_app_switching_load_applies_rom_load_side_effects() {
    let dir = temp_save_dir("appswitch");
    let alt_path = dir.join("alt.nes");
    std::fs::write(&alt_path, alt_rom_image()).unwrap();
    let mut donor = running_state_with(
        &alt_path,
        INesFile::new(alt_rom_image()).expect("alt ROM is valid"),
    );
    run_frames(&mut donor, 12);
    let target = dir.join("alt.state");
    assert!(donor.save_state_to(&target));
    let canonical = std::fs::canonicalize(&alt_path).unwrap();

    let mut app = NesGuiApp::with_loaded(loaded_configs_for_test());
    app.audio_config.set_sample_rate(22_050);
    app.audio_config.set_strategy(StereoEffect::StereoMix);
    app.palette
        .select(PaletteSelection::Builtin(BuiltinPalette::Magnum))
        .expect("a builtin resolves");
    let rom_path = dir.join("game.nes");
    std::fs::write(&rom_path, test_rom_image()).unwrap();
    app.load = running_state_at(&rom_path);
    run_frames(&mut app.load, 24);
    press_turbo(&mut app, PadPort::A, Button::A, 14);
    press_keyboard_key(&mut app, Key::ArrowRight);
    assert!(app.turbo.any_active());
    // Pre-open a recording sink at the configured rate, so the stream
    // the switch keeps is the test's, never a real device.
    let (output, sink) = audio_output();
    app.audio.ensure_open(22_050, || Ok(output));
    app.monitor.set_open(true);
    app.monitor.push_mixed(&[0.25, -0.25]);
    assert!(app.toggle_pause());
    assert!(app.load.is_paused());
    let discarded_before_load = sink.discarded.get();

    app.load_state(&Context::default(), &target);

    assert_eq!(
        sink.discarded.get(),
        discarded_before_load + 1,
        "queued audio is discarded by the load"
    );
    assert!(!app.turbo.any_active(), "Turbo state resets");
    assert!(!app.held_keys.any_held(), "held keys reset");
    assert!(
        !app.load.is_paused(),
        "a switching load clears Pause like a ROM load"
    );
    assert_eq!(app.monitor.mixed().len(), 0, "monitor history clears");
    assert_eq!(
        app.home_library.entries().len(),
        1,
        "the ROM is recorded in Recent ROMs"
    );
    assert_eq!(app.home_library.entries()[0].path, canonical);
    assert_eq!(
        machine_apu_rate(&app.load),
        22_050,
        "built at the configured rate"
    );
    let LoadState::Running { machine, .. } = &app.load else {
        panic!("expected a running machine after a switching load");
    };
    assert!(
        machine.stereo_mix_enabled(),
        "stereo settings apply to the new machine"
    );
    assert_eq!(app.load.status_text(), "Loaded state: alt.state");

    // The same donor timeline at the default palette: the next frame
    // differs only by the active palette applied on the switch.
    let mut default_alt = running_state_with(
        &alt_path,
        INesFile::new(alt_rom_image()).expect("alt ROM is valid"),
    );
    run_frames(&mut default_alt, 12);
    assert_ne!(
        first_frame_pixel(&mut app.load),
        first_frame_pixel(&mut default_alt),
        "the active palette reaches the switched machine"
    );
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn a_successful_app_save_writes_the_manual_save_file_without_a_thumbnail() {
    let dir = temp_save_dir("appsave");
    let rom_path = dir.join("game.nes");
    std::fs::write(&rom_path, test_rom_image()).unwrap();
    let mut configs = loaded_configs_for_test();
    configs.home_library = HomeLibrary::at_config_root(Some(dir.clone()));
    let mut app = NesGuiApp::with_loaded(configs);
    app.load = running_state_at(&rom_path);
    run_frames(&mut app.load, 12);
    let target = dir.join("game.state");

    app.save_state(&target);

    assert!(target.exists(), "the manual save file was written");
    assert_eq!(app.load.status_text(), "Saved state: game.state");
    assert_eq!(
        app.home_library.thumbnail_rgba(&target),
        None,
        "a manual save captures no save thumbnail (the registry is deleted)"
    );
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn a_refused_app_save_writes_no_file() {
    let dir = temp_save_dir("apprefused");
    let mut app = NesGuiApp::with_loaded(loaded_configs_for_test());
    // No ROM loaded: the session seam refuses and writes nothing.
    let target = dir.join("game.state");
    app.save_state(&target);

    assert!(!target.exists(), "a refused save creates no file");
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn a_successful_app_load_restores_the_manual_save() {
    let dir = temp_save_dir("appload");
    let rom_path = dir.join("game.nes");
    std::fs::write(&rom_path, test_rom_image()).unwrap();
    let mut donor = running_state_at(&rom_path);
    run_frames(&mut donor, 12);
    let donor_clock = machine_clock(&donor);
    let target = dir.join("game.state");
    assert!(donor.save_state_to(&target));

    let mut app = NesGuiApp::with_loaded(loaded_configs_for_test());
    app.load = running_state_at(&rom_path);
    run_frames(&mut app.load, 24);
    app.load_state(&Context::default(), &target);

    assert_eq!(
        machine_clock(&app.load),
        donor_clock,
        "the manual save restores its exact moment"
    );
    assert_eq!(app.load.status_text(), "Loaded state: game.state");
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn a_failed_home_load_keeps_the_recent_entry() {
    // Home View semantics: a tile whose ROM file is gone stays listed
    // (with the load-failure status) until manually removed.
    let mut app = NesGuiApp::with_loaded(loaded_configs_for_test());
    let missing = Path::new("definitely_missing_rom.nes");
    app.home_library.record_at(missing, Some(1_700_000_000));

    assert!(!app.load_path_from_home(&Context::default(), missing));

    assert_eq!(app.home_library.entries().len(), 1, "the entry is kept");
    assert_eq!(app.home_library.entries()[0].path, missing);
}

#[test]
fn a_failed_file_menu_load_drops_the_recent_entry() {
    // File > Recent ROMs semantics stay as they were: a path that
    // fails to load is dropped from the list.
    let mut app = NesGuiApp::with_loaded(loaded_configs_for_test());
    let missing = Path::new("definitely_missing_rom.nes");
    app.home_library.record_at(missing, Some(1_700_000_000));

    assert!(!app.load_path(&Context::default(), missing));

    assert!(app.home_library.is_empty(), "the entry is dropped");
}

#[test]
fn a_refused_app_switching_load_leaves_pause_turbo_and_recent_untouched() {
    let dir = temp_save_dir("apprefusedswitch");
    let (target, canonical) = alt_envelope(&dir);
    std::fs::remove_file(&canonical).unwrap();

    let mut app = NesGuiApp::with_loaded(loaded_configs_for_test());
    let rom_path = dir.join("game.nes");
    std::fs::write(&rom_path, test_rom_image()).unwrap();
    app.load = running_state_at(&rom_path);
    run_frames(&mut app.load, 24);
    let clock = machine_clock(&app.load);
    press_turbo(&mut app, PadPort::A, Button::A, 15);
    assert!(app.toggle_pause());
    assert!(app.load.is_paused());

    app.load_state(&Context::default(), &target);

    assert!(app.load.is_paused(), "a failed load leaves Pause untouched");
    assert!(
        app.turbo.any_active(),
        "a failed load leaves Turbo untouched"
    );
    assert!(
        app.home_library.is_empty(),
        "a failed load records no Recent ROM"
    );
    assert_eq!(machine_clock(&app.load), clock, "the machine is untouched");
    assert!(
        app.load.status_text().starts_with("Load state failed: "),
        "{}",
        app.load.status_text()
    );
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn the_app_builds_from_loaded_configs_without_startup_io() {
    let app = NesGuiApp::with_loaded(loaded_configs_for_test());

    // Idle startup state: nothing loaded, no fixed zoom to apply,
    // the default APU Sample Rate, and no font definitions installed yet.
    assert!(!app.load.wants_repaint());
    assert!(!app.pending_zoom_resize);
    assert_eq!(app.audio_config.sample_rate(), 48_000);
    assert!(app.applied_family.is_none());
    assert!(!app.applied_cjk);
    assert!(app.home_library.is_empty());
}

// ===== PROTOTYPE (wayfinder #381, throwaway branch prototype/egui-kittest-seam) =====
// Throwaway probe, NOT the production fixture (#375). Question, revised by the
// #374 research: does `build_eframe` + `with_loaded` drive every menu and
// config surface headlessly with frame-touching paths inert, and what fixture
// shape should #375 adopt? Prints state via eprintln! (run with --nocapture).
use egui_kittest::kittest::NodeT as _;
use egui_kittest::kittest::Queryable as _;

fn probe_harness() -> egui_kittest::Harness<'static, NesGuiApp> {
    egui_kittest::Harness::builder()
        .with_size(egui::Vec2::new(1200.0, 900.0))
        .with_theme(egui::Theme::Dark)
        .with_os(egui::os::OperatingSystem::Nix)
        .build_eframe(|_cc| NesGuiApp::with_loaded(loaded_configs_for_test()))
}

fn probe_labels(h: &egui_kittest::Harness<'_, NesGuiApp>) -> Vec<String> {
    h.root()
        .children_recursive()
        .filter_map(|n| n.accesskit_node().label())
        .map(|l| l.to_owned())
        .collect()
}

fn probe_unnamed(h: &egui_kittest::Harness<'_, NesGuiApp>) -> Vec<String> {
    h.root()
        .children_recursive()
        .filter(|n| {
            let node = n.accesskit_node();
            matches!(
                node.role(),
                egui::accesskit::Role::Button
                    | egui::accesskit::Role::CheckBox
                    | egui::accesskit::Role::RadioButton
                    | egui::accesskit::Role::TextInput
                    | egui::accesskit::Role::Slider
            ) && node.label().is_none_or(|l| l.is_empty())
        })
        .map(|n| format!("{:?} rect={:?}", n.accesskit_node().role(), n.rect()))
        .collect()
}

fn probe_click_contains(h: &egui_kittest::Harness<'_, NesGuiApp>, label: &str) {
    h.get_by_label_contains(label).click();
}

fn probe_open_config_menu(h: &mut egui_kittest::Harness<'_, NesGuiApp>) {
    // Research finding: opening a second menu while one is open only closes
    // the first, so Escape-close first when a menu might already be open.
    h.key_press(egui::Key::Escape);
    h.run_steps(2);
    probe_click_contains(h, "Config");
    h.run_steps(3);
}

#[test]
fn probe_menus_open_and_mute_toggles() {
    let mut h = probe_harness();
    eprintln!("settled-at-rest try_run ok={}", h.try_run().is_ok());
    eprintln!("labels-at-rest={:?}", probe_labels(&h));
    eprintln!("unnamed-at-rest={:?}", probe_unnamed(&h));
    eprintln!(
        "no-rom-loaded nodes={}",
        h.query_all_by_label_contains("No ROM loaded").count()
    );
    assert!(h.query_all_by_label_contains("No ROM loaded").count() >= 1);

    // Leave Home View (open at rest, no Back with nothing loaded)
    // so its tiles cannot shadow the "Save State" menu query below.
    h.state_mut().home = None;
    h.run_steps(2);

    probe_click_contains(&h, "File");
    h.run();
    eprintln!("file-menu labels={:?}", probe_labels(&h));
    let node = h.get_by_label_contains("Save State");
    eprintln!(
        "save-state disabled={}",
        node.accesskit_node().is_disabled()
    );
    assert!(
        node.accesskit_node().is_disabled(),
        "no ROM: Save State disabled"
    );
    assert!(h.query_by_label_contains("Exit").is_some());

    h.key_press(egui::Key::Escape);
    h.run_steps(2);
    probe_click_contains(&h, "Control");
    h.run();
    eprintln!("control-menu labels={:?}", probe_labels(&h));
    let pause = h.get_by_label_contains("Pause");
    eprintln!("pause disabled={}", pause.accesskit_node().is_disabled());
    assert!(
        pause.accesskit_node().is_disabled(),
        "no ROM: Pause disabled"
    );
    let hard = h.get_by_label_contains("Hard Reset");
    assert!(hard.accesskit_node().is_disabled());

    probe_click_contains(&h, "Mute");
    h.run();
    eprintln!(
        "muted={} labels={:?}",
        h.state().audio.is_muted(),
        probe_labels(&h)
    );
    assert!(h.state().audio.is_muted());
}

#[test]
fn probe_config_submenu_selectors_change_state() {
    let mut h = probe_harness();
    h.run();

    // Palette builtin choice.
    probe_open_config_menu(&mut h);
    probe_click_contains(&h, "Palette");
    h.run_steps(3);
    for label in [
        "NES Default",
        "Digital Prime (FBX)",
        "NES Classic (FBX)",
        "Load Palette File...",
    ] {
        assert!(
            h.query_by_label_contains(label).is_some(),
            "missing {label}"
        );
    }
    probe_click_contains(&h, "NES Classic (FBX)");
    h.run_steps(3);
    eprintln!("palette={:?}", h.state().palette.active());
    assert_eq!(
        h.state().palette.active(),
        PaletteSelection::Builtin(BuiltinPalette::NesClassic)
    );

    // Zoom fixed choice (the \u{d7} glyph).
    probe_open_config_menu(&mut h);
    probe_click_contains(&h, "Zoom");
    h.run_steps(3);
    eprintln!("zoom labels={:?}", probe_labels(&h));
    probe_click_contains(&h, "3\u{d7}");
    h.run_steps(3);
    eprintln!("zoom={:?}", h.state().zoom.zoom());
    assert_eq!(h.state().zoom.zoom(), Zoom::Fixed(3));

    // Video Filter choice.
    probe_open_config_menu(&mut h);
    probe_click_contains(&h, "Video Filter");
    h.run_steps(3);
    probe_click_contains(&h, "Scanlines");
    h.run_steps(3);
    eprintln!("filter={:?}", h.state().video_filter.filter());
    assert_eq!(h.state().video_filter.filter(), VideoFilter::Scanlines);

    // Fullscreen checkbox: harness drops the viewport command.
    probe_open_config_menu(&mut h);
    let fs = h.get_by_label_contains("Fullscreen");
    eprintln!(
        "fullscreen toggled-before={:?}",
        fs.accesskit_node().toggled()
    );
    fs.click();
    // Viewport commands live only in the frame that issued them; collect
    // per-step instead of reading the last frame.
    let mut cmds: Vec<String> = Vec::new();
    for _ in 0..6 {
        h.step();
        cmds.extend(
            h.output()
                .viewport_output
                .values()
                .flat_map(|vo| vo.commands.iter())
                .map(|c| format!("{c:?}")),
        );
    }
    eprintln!("viewport commands={cmds:?}");
    assert!(
        cmds.iter().any(|c| c.contains("Fullscreen")),
        "fullscreen command issued: {cmds:?}"
    );
    // The harness never applies Fullscreen to its input viewport, so the
    // app still reads windowed: assertable only via output commands (above)
    // or by injecting viewport input state. Probe prints, does not assert.
}

#[test]
fn probe_modal_config_windows_open_and_close() {
    // Input: opens, never settles (continuous repaint), Escape alone does
    // not close it, Close button does.
    let mut h = probe_harness();
    h.run();
    probe_open_config_menu(&mut h);
    probe_click_contains(&h, "Input...");
    h.run_steps(4);
    eprintln!(
        "input showing={} settled={} unnamed={:?}",
        h.state().config.is_showing(ConfigWindow::Input),
        h.try_run().is_ok(),
        probe_unnamed(&h)
    );
    assert!(h.state().config.is_showing(ConfigWindow::Input));
    // Arm a capture from an Unbound cell if one is reachable, then Escape
    // must cancel the capture but leave the window open.
    let cells: Vec<_> = h.query_all_by_label("Unbound").collect();
    eprintln!("unbound cells={}", cells.len());
    if let Some(cell) = cells.first() {
        cell.click();
        h.run_steps(3);
        eprintln!(
            "capture after cell click={:?} press-key-label={}",
            h.state().config.capture,
            h.query_by_label_contains("Press a key...").is_some()
        );
        h.key_press(egui::Key::Escape);
        h.run_steps(3);
        eprintln!(
            "capture after Escape={:?} still-showing={}",
            h.state().config.capture,
            h.state().config.is_showing(ConfigWindow::Input)
        );
    }
    h.get_by_label("Close").click();
    h.run_steps(4);
    eprintln!(
        "after Close is_open={} settled-now={}",
        h.state().config.is_open(),
        h.try_run().is_ok()
    );
    assert!(!h.state().config.is_open());

    // Hotkeys: Escape closes when nothing is armed.
    let mut h = probe_harness();
    h.run();
    probe_open_config_menu(&mut h);
    probe_click_contains(&h, "Hotkeys...");
    h.run_steps(4);
    eprintln!(
        "hotkeys showing={} unnamed={:?}",
        h.state().config.is_showing(ConfigWindow::Hotkeys),
        probe_unnamed(&h)
    );
    assert!(h.state().config.is_showing(ConfigWindow::Hotkeys));
    h.key_press(egui::Key::Escape);
    h.run_steps(4);
    eprintln!(
        "hotkeys after Escape is_open={}",
        h.state().config.is_open()
    );
    assert!(!h.state().config.is_open());

    // Rewind settings: Close button closes.
    let mut h = probe_harness();
    h.run();
    probe_open_config_menu(&mut h);
    probe_click_contains(&h, "Rewind...");
    h.run_steps(4);
    eprintln!(
        "rewind showing={} unnamed={:?} enable-label={}",
        h.state().config.is_showing(ConfigWindow::Rewind),
        probe_unnamed(&h),
        h.query_by_label_contains("Enable Rewind").is_some()
    );
    assert!(h.state().config.is_showing(ConfigWindow::Rewind));
    h.get_by_label("Close").click();
    h.run_steps(4);
    assert!(!h.state().config.is_open());
}

#[test]
fn probe_font_audio_monitor_attribution_windows() {
    let settings_before = crate::config::settings_path().map(|p| std::fs::read(&p).ok());
    let mut h = probe_harness();
    h.run();

    // Font window: host font scan happens on first show; Cancel discards.
    probe_open_config_menu(&mut h);
    let started = std::time::Instant::now();
    probe_click_contains(&h, "Font...");
    h.run_steps(4);
    let families = h.state_mut().system_fonts().families();
    eprintln!(
        "font open={} scan+steps={:?} families={} settled={} unnamed={:?}",
        h.state().font_window.is_open(),
        started.elapsed(),
        families.len(),
        h.try_run().is_ok(),
        probe_unnamed(&h)
    );
    assert!(h.state().font_window.is_open());
    h.get_by_label("Cancel").click();
    h.run_steps(4);
    eprintln!(
        "font after Cancel open={} settled={}",
        h.state().font_window.is_open(),
        h.try_run().is_ok()
    );
    assert!(!h.state().font_window.is_open());

    // Audio window: no-ROM stereo/rate changes must not open a cpal stream.
    probe_open_config_menu(&mut h);
    probe_click_contains(&h, "Audio...");
    h.run_steps(4);
    {
        let open = h.state().audio_window_open;
        eprintln!(
            "audio open={open} unnamed={:?} (try_run panics: ComboBox lacks accessible name)",
            probe_unnamed(&h)
        );
    }
    assert!(h.state().audio_window_open);
    probe_click_contains(&h, "Stereo APU Mix");
    h.run_steps(4);
    eprintln!(
        "mix={} audio-open={}",
        h.state().audio_config.stereo_mix_enabled(),
        h.state().audio.is_open()
    );
    assert!(h.state().audio_config.stereo_mix_enabled());
    assert!(
        !h.state().audio.is_open(),
        "no cpal stream may open with no ROM"
    );
    // Sample-rate combo: the rate is the combo's *value*, not its label.
    h.get_by(|n| n.value().is_some_and(|v| v.contains("48000")))
        .click();
    h.run_steps(3);
    eprintln!(
        "rate labels={:?}",
        probe_labels(&h)
            .iter()
            .filter(|l| l.contains("Hz"))
            .collect::<Vec<_>>()
    );
    if h.query_by_label_contains("44100 Hz").is_some() {
        probe_click_contains(&h, "44100 Hz");
        h.run_steps(4);
        eprintln!(
            "rate={} audio-open={}",
            h.state().audio_config.sample_rate(),
            h.state().audio.is_open()
        );
        assert_eq!(h.state().audio_config.sample_rate(), 44_100);
        assert!(!h.state().audio.is_open());
    }
    // Close via title-bar X: dump buttons, click the unnamed one at the
    // window corner if exactly the probe can identify it by rect.
    let buttons: Vec<String> = h
        .root()
        .children_recursive()
        .filter(|n| n.accesskit_node().role() == egui::accesskit::Role::Button)
        .map(|n| format!("label={:?} rect={:?}", n.accesskit_node().label(), n.rect()))
        .collect();
    eprintln!("audio buttons={buttons:?}");

    // APU Monitor window via its Config checkbox; Freeze toggles.
    let mut h = probe_harness();
    h.run();
    probe_open_config_menu(&mut h);
    probe_click_contains(&h, "APU Monitor...");
    h.run_steps(4);
    eprintln!(
        "monitor open={} settled={} no-trace={} unnamed={:?}",
        h.state().monitor.is_open(),
        h.try_run().is_ok(),
        h.query_by_label_contains("No active APU trace").is_some(),
        probe_unnamed(&h)
    );
    assert!(h.state().monitor.is_open());
    probe_click_contains(&h, "Freeze");
    h.run_steps(3);
    eprintln!("frozen={}", h.state().monitor.is_frozen());
    assert!(h.state().monitor.is_frozen());

    // Palette attribution modal.
    let mut h = probe_harness();
    h.run();
    probe_open_config_menu(&mut h);
    probe_click_contains(&h, "Palette");
    h.run_steps(3);
    probe_click_contains(&h, "About Builtin Palettes...");
    h.run_steps(4);
    eprintln!(
        "attribution open={} settled={} unnamed={:?}",
        h.state().attribution.is_open(),
        h.try_run().is_ok(),
        probe_unnamed(&h)
    );
    assert!(h.state().attribution.is_open());
    h.get_by_label("Close").click();
    h.run_steps(4);
    eprintln!(
        "attribution after Close open={}",
        h.state().attribution.is_open()
    );
    assert!(!h.state().attribution.is_open());

    let settings_after = crate::config::settings_path().map(|p| std::fs::read(&p).ok());
    eprintln!("settings untouched={}", settings_before == settings_after);
    assert_eq!(
        settings_before, settings_after,
        "real settings.toml must not be touched"
    );
}

#[test]
fn probe_language_submenu_glyph_policy() {
    // Default Panic policy dies on the Chinese native label before any
    // click (see first probe run). With tofu allowed, opening works.
    let mut h = egui_kittest::Harness::builder()
        .with_size(egui::Vec2::new(1200.0, 900.0))
        .with_theme(egui::Theme::Dark)
        .with_os(egui::os::OperatingSystem::Nix)
        .allow_missing_glyphs()
        .build_eframe(|_cc| NesGuiApp::with_loaded(loaded_configs_for_test()));
    h.run();
    probe_open_config_menu(&mut h);
    probe_click_contains(&h, "Language");
    h.run_steps(3);
    eprintln!("language labels={:?}", probe_labels(&h));
    assert!(h.query_by_label_contains("English").is_some());
    // Clicking the already-selected English changes nothing and never
    // moves the process-global locale.
    probe_click_contains(&h, "English");
    h.run_steps(3);
    assert_eq!(h.state().language, Language::English);
    eprintln!("locale after English click={:?}", &*rust_i18n::locale());
}

#[test]
fn home_is_open_at_startup_on_recent_games() {
    let app = NesGuiApp::with_loaded(loaded_configs_for_test());
    assert!(app.home.is_some(), "Home View opens at startup");
    assert!(!app.freeze.is_frozen(), "nothing loaded: no freeze either");
}

#[test]
fn opening_home_pauses_a_running_game_and_leaving_resumes_it() {
    let mut app = NesGuiApp::with_loaded(loaded_configs_for_test());
    app.load = running_state();
    app.home = None;
    app.open_home();
    assert!(app.load.is_paused(), "Home View pauses a running machine");
    assert!(
        app.freeze.contains(FreezeSource::Home) && app.freeze.contains(FreezeSource::Pause),
        "Home View entered over a running machine freezes as Pause+Home"
    );
    app.close_home(true);
    assert!(!app.load.is_paused(), "leaving resumes a Home-caused pause");
    assert!(app.home.is_none());
}
#[test]
fn opening_home_over_a_user_pause_leaves_the_pause_alone() {
    let mut app = NesGuiApp::with_loaded(loaded_configs_for_test());
    app.load = running_state();
    app.home = None;
    assert!(app.toggle_pause(), "the user Pause engages");
    app.open_home();
    assert!(app.load.is_paused());
    assert!(
        app.freeze.contains(FreezeSource::Home),
        "Home View is open over the pre-existing pause"
    );
    app.close_home(true);
    assert!(
        app.load.is_paused(),
        "Back must not resume a pause it did not cause"
    );
}

/// An app with its Auto Save and thumbnail stores under a temp dir,
/// a real ROM file loaded from it, and Home View not yet open.
fn autosave_app(tag: &str) -> (NesGuiApp, std::path::PathBuf, std::path::PathBuf) {
    let dir = temp_save_dir(tag);
    let rom_path = dir.join("game.nes");
    std::fs::write(&rom_path, test_rom_image()).unwrap();
    let mut app = NesGuiApp::with_loaded(loaded_configs_for_test());
    app.home_library = HomeLibrary::at_config_root(Some(dir.clone()));
    app.load = running_state_at(&rom_path);
    app.home = None;
    (app, rom_path, dir)
}

#[test]
fn entering_home_captures_an_auto_save_and_refreshes_the_thumbnail() {
    let (mut app, rom_path, dir) = autosave_app("capture");
    run_frames(&mut app.load, 12);
    let presented = vec![9u8; FRAME_WIDTH * FRAME_HEIGHT * 4];
    if let LoadState::Running { frame_rgba, .. } = &mut app.load {
        *frame_rgba = presented.clone();
    }

    app.open_home();

    assert!(app.home.is_some(), "Home View opened");
    let save = app
        .home_library
        .read_autosave(&rom_path)
        .expect("entering Home captured an Auto Save");
    assert!(save.captured_at > 0, "capture is stamped");
    assert_eq!(
        std::path::PathBuf::from(&save.rom_path),
        std::fs::canonicalize(&rom_path).unwrap(),
        "the wrapper carries the canonical ROM path"
    );
    let expected_hash = sha256_hex(&rom_sha256(&test_ines()));
    assert_eq!(save.rom_sha256, expected_hash, "capture-time content hash");
    assert_eq!(
        save.snapshot.get("rom_sha256").and_then(|v| v.as_str()),
        Some(expected_hash.as_str()),
        "the Snapshot DTO is stored unchanged alongside the hash"
    );
    assert_eq!(
        app.home_library.thumbnail_rgba(&rom_path),
        Some(presented),
        "the thumbnail refreshes from the same presented frame"
    );
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn entering_home_captures_an_auto_save_while_paused() {
    let (mut app, rom_path, dir) = autosave_app("capturepaused");
    assert!(app.toggle_pause(), "the user Pause engages");

    app.open_home();

    assert!(app.home.is_some());
    assert!(
        app.home_library.read_autosave(&rom_path).is_some(),
        "a paused machine still captures"
    );
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn entering_home_captures_an_auto_save_while_halted() {
    let (mut app, rom_path, dir) = autosave_app("capturehalted");
    app.load.record_frame_result(ExecuteResult::Halt);
    assert!(app.load.is_halted());

    app.open_home();

    assert!(app.home.is_some());
    assert!(
        app.home_library.read_autosave(&rom_path).is_some(),
        "a halted machine still captures"
    );
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn entering_home_with_nothing_loaded_captures_nothing() {
    let (mut app, rom_path, dir) = autosave_app("capturenone");
    app.load = LoadState::empty();

    app.open_home();

    assert!(app.home.is_some(), "Home View still opens");
    assert_eq!(app.home_library.read_autosave(&rom_path), None);
    assert!(!app.home_library.has_autosave(&rom_path));
    let _ = std::fs::remove_dir_all(&dir);
}

#[cfg(unix)]
#[test]
fn a_failed_capture_write_keeps_the_previous_auto_save_and_home_opens() {
    use std::os::unix::fs::PermissionsExt;

    let (mut app, rom_path, dir) = autosave_app("capturefail");
    let previous = AutoSave {
        rom_path: rom_path.to_string_lossy().into_owned(),
        rom_sha256: "previous".to_owned(),
        captured_at: 123,
        snapshot: serde_json::json!({"format_version": 1}),
    };
    assert!(app.home_library.store_autosave(&rom_path, &previous));
    let autosaves_dir = dir.join("autosaves");
    std::fs::set_permissions(&autosaves_dir, std::fs::Permissions::from_mode(0o555)).unwrap();

    app.open_home();

    std::fs::set_permissions(&autosaves_dir, std::fs::Permissions::from_mode(0o755)).unwrap();
    assert!(app.home.is_some(), "the failed write never blocks Home");
    assert_eq!(
        app.home_library
            .read_autosave(&rom_path)
            .map(|save| save.captured_at),
        Some(123),
        "the previous Auto Save survives"
    );
    let _ = std::fs::remove_dir_all(&dir);
}

/// Capture an Auto Save for the app's loaded ROM at a fixed time,
/// the way entering Home would, and return the machine clock that
/// capture froze.
fn capture_saved_clock(app: &mut NesGuiApp, rom_path: &std::path::Path) -> u64 {
    run_frames(&mut app.load, 12);
    let clock = machine_clock(&app.load);
    app.capture_autosave_at(1_700_000_100);
    assert!(
        app.home_library.read_autosave(rom_path).is_some(),
        "the fixture captured an Auto Save"
    );
    clock
}

#[test]
fn continue_restores_in_place_and_moves_the_entry_to_front() {
    let (mut app, rom_path, dir) = autosave_app("continueinplace");
    let saved_clock = capture_saved_clock(&mut app, &rom_path);
    let canonical = std::fs::canonicalize(&rom_path).unwrap();
    app.home_library.record_at(&canonical, Some(60));
    let other = dir.join("other.nes");
    app.home_library.record_at(&other, Some(50));
    // Play on past the capture and Pause, as a user returning to
    // the game would leave it.
    run_frames(&mut app.load, 24);
    assert_ne!(machine_clock(&app.load), saved_clock);
    assert!(app.toggle_pause());
    app.home = Some(HomeState::new());

    assert!(app.continue_autosave(&Context::default(), &rom_path));

    assert!(app.home.is_none(), "a successful Continue leaves Home");
    assert!(!app.load.is_paused(), "Continue clears Pause like a load");
    assert_eq!(
        machine_clock(&app.load),
        saved_clock,
        "the captured machine is back"
    );
    assert!(
        app.load.status_text().starts_with("Loaded state: "),
        "{}",
        app.load.status_text()
    );
    let entries = app.home_library.entries();
    assert_eq!(entries.len(), 2, "no duplicate entry");
    assert_eq!(
        entries[0].path, canonical,
        "the continued entry moves to the front"
    );
    assert!(
        entries[0].loaded_at.is_some_and(|stamp| stamp > 60),
        "the continued entry is restamped to now"
    );
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn continue_switches_to_the_stored_rom_when_another_is_loaded() {
    let dir = temp_save_dir("continueswitch");
    let alt_path = dir.join("alt.nes");
    std::fs::write(&alt_path, alt_rom_image()).unwrap();
    let game_path = dir.join("game.nes");
    std::fs::write(&game_path, test_rom_image()).unwrap();
    let mut app = NesGuiApp::with_loaded(loaded_configs_for_test());
    app.home_library = HomeLibrary::at_config_root(Some(dir.clone()));
    app.load = running_state_with(
        &alt_path,
        INesFile::new(alt_rom_image()).expect("alt ROM is valid"),
    );
    let saved_clock = capture_saved_clock(&mut app, &alt_path);
    let canonical = std::fs::canonicalize(&alt_path).unwrap();
    app.home_library.record_at(&canonical, Some(60));

    app.load = running_state_at(&game_path);
    run_frames(&mut app.load, 24);
    app.home = Some(HomeState::new());

    assert!(app.continue_autosave(&Context::default(), &alt_path));

    assert!(app.home.is_none());
    assert_eq!(
        machine_clock(&app.load),
        saved_clock,
        "the alt machine is restored"
    );
    assert_eq!(loaded_rom_name(&app).as_deref(), Some("alt.nes"));
    assert_eq!(
        app.home_library.entries()[0].path,
        canonical,
        "the switched entry is recorded"
    );
    assert!(!app.load.is_paused());
    let _ = std::fs::remove_dir_all(&dir);
}

#[cfg(unix)]
#[test]
fn continuing_a_noncanonical_entry_moves_the_clicked_entry_to_front() {
    let (mut app, rom_path, dir) = autosave_app("continuenoncanonical");
    let link_dir = dir.join("link");
    std::os::unix::fs::symlink(&dir, &link_dir).unwrap();
    let linked = link_dir.join("game.nes");
    assert_ne!(
        linked,
        std::fs::canonicalize(&rom_path).unwrap(),
        "the symlinked spelling really differs from the canonical path"
    );
    // The Recent entry carries the symlinked spelling (as a load via
    // the link would record it), while the loaded machine knows the
    // real spelling. The capture must key the slot by the entry, so
    // Continue on the clicked entry finds it.
    app.home_library.record_at(&linked, Some(60));
    let other = dir.join("other.nes");
    app.home_library.record_at(&other, Some(50));
    run_frames(&mut app.load, 12);
    let saved_clock = machine_clock(&app.load);
    app.capture_autosave_at(1_700_000_100);
    assert!(
        app.home_library.read_autosave(&linked).is_some(),
        "the capture is keyed by the clicked entry, not the loaded spelling"
    );

    run_frames(&mut app.load, 24);
    assert_ne!(machine_clock(&app.load), saved_clock);
    assert!(app.toggle_pause());
    app.home = Some(HomeState::new());

    assert!(app.continue_autosave(&Context::default(), &linked));

    assert_eq!(machine_clock(&app.load), saved_clock, "Continue landed");
    let entries = app.home_library.entries();
    assert_eq!(entries.len(), 2, "no duplicate canonical entry");
    assert_eq!(
        entries[0].path, linked,
        "the clicked entry moves to the front, keeping its spelling"
    );
    assert!(
        entries[0].loaded_at.is_some_and(|stamp| stamp > 60),
        "the clicked entry is restamped"
    );
    // A later leaving capture still hits the clicked entry's slot.
    run_frames(&mut app.load, 12);
    app.capture_autosave_at(1_700_000_200);
    assert_eq!(
        app.home_library
            .read_autosave(&linked)
            .map(|save| save.captured_at),
        Some(1_700_000_200),
        "slot lookup by the clicked entry hits after Continue"
    );
    let _ = std::fs::remove_dir_all(&dir);
}

/// Assert a refused Continue changed nothing: machine clock,
/// Pause, Home View, Recent list, and the Auto Save slot all stay.
fn assert_continue_refused(app: &NesGuiApp, clock: u64, slot_path: &std::path::Path) {
    assert_eq!(machine_clock(&app.load), clock, "machine untouched");
    assert!(app.load.is_paused(), "Pause untouched");
    assert!(app.home.is_some(), "Home View stays open");
    assert!(
        app.load.status_text().starts_with("Load state failed: "),
        "{}",
        app.load.status_text()
    );
    assert!(
        app.home_library.has_autosave(slot_path),
        "the Auto Save slot is retained"
    );
}

fn refused_continue_app(tag: &str) -> (NesGuiApp, std::path::PathBuf, std::path::PathBuf) {
    let (mut app, rom_path, dir) = autosave_app(tag);
    capture_saved_clock(&mut app, &rom_path);
    app.home_library.record_at(&rom_path, Some(60));
    run_frames(&mut app.load, 24);
    assert!(app.toggle_pause());
    app.home = Some(HomeState::new());
    (app, rom_path, dir)
}

#[test]
fn continue_refuses_a_corrupt_auto_save_and_changes_nothing() {
    let (mut app, rom_path, dir) = refused_continue_app("continuecorrupt");
    let clock = machine_clock(&app.load);
    let recent_before = app.home_library.entries().to_vec();
    std::fs::write(
        app.home_library.autosave_path(&rom_path).unwrap(),
        b"not json",
    )
    .unwrap();

    assert!(!app.continue_autosave(&Context::default(), &rom_path));

    assert_continue_refused(&app, clock, &rom_path);
    assert_eq!(
        app.home_library.entries(),
        recent_before.as_slice(),
        "nothing is recorded"
    );
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn continue_refuses_a_snapshot_with_an_unacceptable_format_version() {
    let (mut app, rom_path, dir) = refused_continue_app("continueversion");
    let clock = machine_clock(&app.load);
    let recent_before = app.home_library.entries().to_vec();
    let mut save = app.home_library.read_autosave(&rom_path).unwrap();
    save.snapshot["format_version"] = serde_json::json!(999_999);
    assert!(app.home_library.store_autosave(&rom_path, &save));

    assert!(!app.continue_autosave(&Context::default(), &rom_path));

    assert_continue_refused(&app, clock, &rom_path);
    assert_eq!(app.home_library.entries(), recent_before.as_slice());
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn continue_refuses_when_the_rom_file_content_changed_since_capture() {
    let (mut app, rom_path, dir) = refused_continue_app("continuechanged");
    let clock = machine_clock(&app.load);
    let recent_before = app.home_library.entries().to_vec();
    std::fs::write(&rom_path, alt_rom_image()).unwrap();

    assert!(!app.continue_autosave(&Context::default(), &rom_path));

    assert_continue_refused(&app, clock, &rom_path);
    assert_eq!(app.home_library.entries(), recent_before.as_slice());
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn continue_refuses_when_the_rom_file_is_missing() {
    let (mut app, rom_path, dir) = refused_continue_app("continuemissing");
    let clock = machine_clock(&app.load);
    let recent_before = app.home_library.entries().to_vec();
    std::fs::remove_file(&rom_path).unwrap();

    assert!(!app.continue_autosave(&Context::default(), &rom_path));

    assert_continue_refused(&app, clock, &rom_path);
    assert_eq!(app.home_library.entries(), recent_before.as_slice());
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn a_tile_with_an_auto_save_continues_and_one_without_loads_the_rom() {
    let (mut app, rom_path, dir) = autosave_app("tilechoice");
    let plain = dir.join("plain.nes");
    assert_eq!(
        app.home_library.primary_action_for(&plain),
        TilePrimaryAction::LoadRomFresh,
        "no Auto Save: a fresh ROM load"
    );

    capture_saved_clock(&mut app, &rom_path);
    assert_eq!(
        app.home_library.primary_action_for(&rom_path),
        TilePrimaryAction::ContinueAutoSave,
        "an Auto Save slot makes the tile Continue"
    );

    std::fs::write(app.home_library.autosave_path(&rom_path).unwrap(), b"junk").unwrap();
    assert_eq!(
        app.home_library.primary_action_for(&rom_path),
        TilePrimaryAction::ContinueAutoSave,
        "even a corrupt slot Continues (and refuses), never fresh-loads"
    );
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn opening_home_is_refused_during_rewind_mode() {
    let mut app = NesGuiApp::with_loaded(loaded_configs_for_test());
    app.load = running_state();
    app.home = None;
    run_frames(&mut app.load, 120);
    assert!(app.load.enter_rewind(), "Rewind Mode entered");
    app.open_home();
    assert!(
        app.home.is_none(),
        "Home View is unreachable while rewinding"
    );
}

/// The machine clock a stored Auto Save restores to, read back
/// through the ordinary envelope load seam.
fn slot_restored_clock(app: &NesGuiApp, rom_path: &std::path::Path, dir: &std::path::Path) -> u64 {
    let save = app
        .home_library
        .read_autosave(rom_path)
        .expect("Auto Save slot exists");
    let envelope = serde_json::json!({
        "rom_path": save.rom_path,
        "snapshot": save.snapshot,
    });
    let target = dir.join("slot_restore.state");
    std::fs::write(&target, envelope.to_string()).unwrap();
    let mut fresh = running_state_at(rom_path);
    assert!(
        fresh
            .load_state_from(&target, audio::DEFAULT_SAMPLE_RATE, test_texture)
            .is_loaded(),
        "the captured Auto Save restores"
    );
    machine_clock(&fresh)
}

fn set_presented_frame(app: &mut NesGuiApp, value: u8) {
    if let LoadState::Running { frame_rgba, .. } = &mut app.load {
        *frame_rgba = vec![value; FRAME_WIDTH * FRAME_HEIGHT * 4];
    }
}

/// The live machine's framebuffer bytes, independent of any
/// presented/preview frame the session currently shows.
fn live_frame_bytes(state: &LoadState) -> Vec<u8> {
    match state {
        LoadState::Running { machine, .. } => machine
            .mcu()
            .ppu()
            .frame_pixels()
            .iter()
            .flatten()
            .copied()
            .collect(),
        LoadState::Empty { .. } => panic!("expected a running machine"),
    }
}

#[test]
fn app_exit_captures_the_live_machine_and_its_presented_frame() {
    let (mut app, rom_path, dir) = autosave_app("exitcapture");
    run_frames(&mut app.load, 12);
    let live_clock = machine_clock(&app.load);
    set_presented_frame(&mut app, 9);

    app.request_exit(&Context::default());

    let save = app
        .home_library
        .read_autosave(&rom_path)
        .expect("exiting captured an Auto Save");
    assert!(save.captured_at > 0, "the exit capture is stamped");
    assert_eq!(
        slot_restored_clock(&app, &rom_path, &dir),
        live_clock,
        "the capture holds the live machine at exit"
    );
    assert_eq!(
        app.home_library.thumbnail_rgba(&rom_path),
        Some(vec![9u8; FRAME_WIDTH * FRAME_HEIGHT * 4]),
        "the thumbnail refreshes from the presented frame"
    );
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn window_close_captures_once_and_a_second_exit_signal_changes_nothing() {
    use eframe::App as _;

    let (mut app, rom_path, dir) = autosave_app("exitonce");
    run_frames(&mut app.load, 12);
    set_presented_frame(&mut app, 9);
    app.on_exit();
    let captured = app
        .home_library
        .read_autosave(&rom_path)
        .expect("close captured");
    let thumb = app.home_library.thumbnail_rgba(&rom_path);

    // The machine cannot step after the window starts closing, but a
    // second exit signal must still never recapture over the first.
    run_frames(&mut app.load, 24);
    set_presented_frame(&mut app, 7);
    app.on_exit();
    app.request_exit(&Context::default());

    assert_eq!(
        app.home_library.read_autosave(&rom_path),
        Some(captured),
        "the first exit capture stands"
    );
    assert_eq!(app.home_library.thumbnail_rgba(&rom_path), thumb);
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn exiting_mid_rewind_captures_live_state_and_refreshes_the_live_thumbnail() {
    use eframe::App as _;

    let (mut app, rom_path, dir) = autosave_app("exitrewind");
    run_frames(&mut app.load, 240);
    let live_clock = machine_clock(&app.load);
    let live_frame = live_frame_bytes(&app.load);
    let sentinel = vec![7u8; FRAME_WIDTH * FRAME_HEIGHT * 4];
    assert!(app.home_library.store_thumbnail(&rom_path, &sentinel));
    assert!(app.load.enter_rewind(), "Rewind Mode entered");
    assert!(app.load.step_rewind(), "the preview cursor stepped back");
    assert!(app.load.rewind_active());

    app.on_exit();

    assert_eq!(
        slot_restored_clock(&app, &rom_path, &dir),
        live_clock,
        "exit captures the live machine, not the preview cursor's"
    );
    assert_eq!(
        app.home_library.thumbnail_rgba(&rom_path),
        Some(live_frame),
        "exit mid-Rewind refreshes the thumbnail from the live frame, never the preview"
    );
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn replacing_a_rom_mid_rewind_captures_live_state_and_the_live_thumbnail() {
    let (mut app, rom_path, dir) = autosave_app("loadrewind");
    let alt_path = dir.join("alt.nes");
    std::fs::write(&alt_path, alt_rom_image()).unwrap();
    run_frames(&mut app.load, 240);
    let live_clock = machine_clock(&app.load);
    let live_frame = live_frame_bytes(&app.load);
    let sentinel = vec![7u8; FRAME_WIDTH * FRAME_HEIGHT * 4];
    assert!(app.home_library.store_thumbnail(&rom_path, &sentinel));
    assert!(app.load.enter_rewind(), "Rewind Mode entered");
    assert!(app.load.step_rewind(), "the preview cursor stepped back");

    assert!(app.load_path(&Context::default(), &alt_path));

    assert_eq!(
        slot_restored_clock(&app, &rom_path, &dir),
        live_clock,
        "replacement mid-Rewind captures the live machine"
    );
    assert_eq!(
        app.home_library.thumbnail_rgba(&rom_path),
        Some(live_frame),
        "replacement mid-Rewind refreshes the thumbnail from the live frame"
    );
    let _ = std::fs::remove_dir_all(&dir);
}

/// A save-state envelope for `rom_path`'s image, written by a
/// throwaway session, plus the machine clock it froze.
fn envelope_for(
    dir: &std::path::Path,
    name: &str,
    rom_path: &std::path::Path,
    image: Vec<u8>,
) -> (std::path::PathBuf, u64) {
    let mut state = running_state_with(rom_path, INesFile::new(image).expect("test ROM is valid"));
    run_frames(&mut state, 12);
    let clock = machine_clock(&state);
    let target = dir.join(name);
    assert!(state.save_state_to(&target));
    (target, clock)
}

/// Seed the loaded ROM's Auto Save and thumbnail at a fixed stamp,
/// so a later capture (or its absence) is observable.
fn seed_slot(app: &mut NesGuiApp, rom_path: &std::path::Path) {
    set_presented_frame(app, 9);
    app.capture_autosave_at(111);
    assert_eq!(
        app.home_library
            .read_autosave(rom_path)
            .map(|save| save.captured_at),
        Some(111),
        "the fixture seeded the slot"
    );
}

/// Assert the Auto Save and thumbnail are byte-for-byte the seeded
/// ones: no capture fired.
fn assert_slot_unchanged(app: &NesGuiApp, rom_path: &std::path::Path, before: &AutoSave) {
    assert_eq!(
        app.home_library.read_autosave(rom_path).as_ref(),
        Some(before),
        "no capture overwrote the Auto Save slot"
    );
    assert_eq!(
        app.home_library.thumbnail_rgba(rom_path),
        Some(vec![9u8; FRAME_WIDTH * FRAME_HEIGHT * 4]),
        "no capture refreshed the thumbnail"
    );
}

#[test]
fn loading_another_rom_captures_the_outgoing_game_first() {
    let (mut app, rom_path, dir) = autosave_app("loadcapture");
    let alt_path = dir.join("alt.nes");
    std::fs::write(&alt_path, alt_rom_image()).unwrap();
    run_frames(&mut app.load, 12);
    let live_clock = machine_clock(&app.load);
    set_presented_frame(&mut app, 9);

    assert!(app.load_path(&Context::default(), &alt_path));

    assert_eq!(loaded_rom_name(&app).as_deref(), Some("alt.nes"));
    assert_eq!(
        slot_restored_clock(&app, &rom_path, &dir),
        live_clock,
        "the outgoing game was captured before the transition"
    );
    assert_eq!(
        app.home_library.thumbnail_rgba(&rom_path),
        Some(vec![9u8; FRAME_WIDTH * FRAME_HEIGHT * 4])
    );
    assert_eq!(
        app.home_library.read_autosave(&alt_path),
        None,
        "the incoming game is not captured"
    );
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn a_failed_fresh_load_captures_nothing() {
    let (mut app, rom_path, dir) = autosave_app("loadfail");
    run_frames(&mut app.load, 12);
    seed_slot(&mut app, &rom_path);
    let before = app.home_library.read_autosave(&rom_path).unwrap();
    run_frames(&mut app.load, 24);
    let bad_path = dir.join("bad.nes");
    std::fs::write(&bad_path, b"not a rom").unwrap();

    assert!(!app.load_path(&Context::default(), &bad_path));

    assert_slot_unchanged(&app, &rom_path, &before);
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn reloading_the_same_rom_fresh_captures_nothing() {
    let (mut app, rom_path, dir) = autosave_app("loadsame");
    run_frames(&mut app.load, 12);
    seed_slot(&mut app, &rom_path);
    let before = app.home_library.read_autosave(&rom_path).unwrap();
    run_frames(&mut app.load, 24);

    assert!(app.load_path(&Context::default(), &rom_path));

    assert_slot_unchanged(&app, &rom_path, &before);
    let _ = std::fs::remove_dir_all(&dir);
}

#[cfg(unix)]
#[test]
fn reloading_the_same_rom_via_another_spelling_captures_nothing() {
    let (mut app, rom_path, dir) = autosave_app("loadsamealias");
    let link_dir = dir.join("link");
    std::os::unix::fs::symlink(&dir, &link_dir).unwrap();
    let linked = link_dir.join("game.nes");
    run_frames(&mut app.load, 12);
    seed_slot(&mut app, &rom_path);
    let before = app.home_library.read_autosave(&rom_path).unwrap();
    run_frames(&mut app.load, 24);

    assert!(app.load_path(&Context::default(), &linked));

    assert_slot_unchanged(&app, &rom_path, &before);
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn a_switching_save_load_captures_the_outgoing_game_first() {
    let (mut app, rom_path, dir) = autosave_app("switchcapture");
    let alt_path = dir.join("alt.nes");
    std::fs::write(&alt_path, alt_rom_image()).unwrap();
    let (target, _) = envelope_for(&dir, "alt.state", &alt_path, alt_rom_image());
    run_frames(&mut app.load, 12);
    seed_slot(&mut app, &rom_path);
    run_frames(&mut app.load, 24);
    let live_clock = machine_clock(&app.load);
    set_presented_frame(&mut app, 5);

    app.load_state(&Context::default(), &target);

    assert_eq!(loaded_rom_name(&app).as_deref(), Some("alt.nes"));
    assert_eq!(
        slot_restored_clock(&app, &rom_path, &dir),
        live_clock,
        "the outgoing game was captured before the switch"
    );
    let save = app.home_library.read_autosave(&rom_path).unwrap();
    assert_ne!(save.captured_at, 111, "the slot was recaptured");
    assert_eq!(
        app.home_library.thumbnail_rgba(&rom_path),
        Some(vec![5u8; FRAME_WIDTH * FRAME_HEIGHT * 4]),
        "the thumbnail refreshed from the outgoing presented frame"
    );
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn an_in_place_save_load_captures_nothing() {
    let (mut app, rom_path, dir) = autosave_app("inplacecapture");
    let (target, saved_clock) = envelope_for(&dir, "game.state", &rom_path, test_rom_image());
    run_frames(&mut app.load, 12);
    seed_slot(&mut app, &rom_path);
    let before = app.home_library.read_autosave(&rom_path).unwrap();
    run_frames(&mut app.load, 24);

    app.load_state(&Context::default(), &target);

    assert_eq!(
        machine_clock(&app.load),
        saved_clock,
        "the in-place load really happened"
    );
    assert_slot_unchanged(&app, &rom_path, &before);
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn a_refused_save_load_captures_nothing() {
    let (mut app, rom_path, dir) = autosave_app("refusedcapture");
    run_frames(&mut app.load, 12);
    seed_slot(&mut app, &rom_path);
    let before = app.home_library.read_autosave(&rom_path).unwrap();
    let target = dir.join("junk.state");
    std::fs::write(&target, b"not an envelope").unwrap();
    run_frames(&mut app.load, 24);

    app.load_state(&Context::default(), &target);

    assert_slot_unchanged(&app, &rom_path, &before);
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn pause_resets_and_same_rom_save_load_are_not_capture_triggers() {
    let (mut app, rom_path, dir) = autosave_app("nontriggers");
    run_frames(&mut app.load, 12);
    seed_slot(&mut app, &rom_path);
    let before = app.home_library.read_autosave(&rom_path).unwrap();

    assert!(app.toggle_pause(), "Pause engages");
    assert!(app.toggle_pause(), "Pause resumes");
    reset_machine_and_monitor(&mut app.load, &mut app.monitor, ResetKind::Hard);
    reset_machine_and_monitor(&mut app.load, &mut app.monitor, ResetKind::Soft);
    let target = dir.join("manual.state");
    app.save_state(&target);
    app.load_state(&Context::default(), &target);

    assert_slot_unchanged(&app, &rom_path, &before);
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn continuing_another_games_auto_save_captures_the_outgoing_game() {
    let dir = temp_save_dir("continueswitchcapture");
    let alt_path = dir.join("alt.nes");
    std::fs::write(&alt_path, alt_rom_image()).unwrap();
    let game_path = dir.join("game.nes");
    std::fs::write(&game_path, test_rom_image()).unwrap();
    let mut app = NesGuiApp::with_loaded(loaded_configs_for_test());
    app.home_library = HomeLibrary::at_config_root(Some(dir.clone()));
    app.load = running_state_with(
        &alt_path,
        INesFile::new(alt_rom_image()).expect("alt ROM is valid"),
    );
    let saved_clock = capture_saved_clock(&mut app, &alt_path);

    app.load = running_state_at(&game_path);
    run_frames(&mut app.load, 12);
    seed_slot(&mut app, &game_path);
    run_frames(&mut app.load, 24);
    let live_clock = machine_clock(&app.load);
    set_presented_frame(&mut app, 5);
    app.home = Some(HomeState::new());

    assert!(app.continue_autosave(&Context::default(), &alt_path));

    assert_eq!(machine_clock(&app.load), saved_clock, "Continue landed");
    assert_eq!(
        slot_restored_clock(&app, &game_path, &dir),
        live_clock,
        "the outgoing game was captured before the switch"
    );
    assert_ne!(
        app.home_library
            .read_autosave(&game_path)
            .unwrap()
            .captured_at,
        111,
        "the outgoing slot was recaptured"
    );
    assert_eq!(
        app.home_library.thumbnail_rgba(&game_path),
        Some(vec![5u8; FRAME_WIDTH * FRAME_HEIGHT * 4])
    );
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn leaving_owner_prepares_without_writing_and_discard_writes_nothing() {
    let (mut app, rom_path, dir) = autosave_app("leavingprepare");
    run_frames(&mut app.load, 12);
    set_presented_frame(&mut app, 9);

    let prepared = app
        .leaving
        .prepare_for_switching_load(
            LeavingReason::SwitchingStateLoad,
            &app.load,
            &app.home_library,
            4242,
        )
        .expect("a running machine prepares a leaving capture");
    assert_eq!(
        app.home_library.read_autosave(&rom_path),
        None,
        "preparing writes no Auto Save"
    );
    assert_eq!(
        app.home_library.thumbnail_rgba(&rom_path),
        None,
        "preparing writes no Thumbnail"
    );
    prepared.discard();
    assert_eq!(
        app.home_library.read_autosave(&rom_path),
        None,
        "a discarded capture writes nothing"
    );

    let prepared = app
        .leaving
        .prepare_for_switching_load(
            LeavingReason::SwitchingStateLoad,
            &app.load,
            &app.home_library,
            4242,
        )
        .expect("the machine still prepares after a discard");
    app.leaving.commit(prepared, &app.home_library);
    assert_eq!(
        app.home_library
            .read_autosave(&rom_path)
            .map(|save| save.captured_at),
        Some(4242),
        "commit stamps the capture time taken at prepare"
    );
    assert_eq!(
        app.home_library.thumbnail_rgba(&rom_path),
        Some(vec![9u8; FRAME_WIDTH * FRAME_HEIGHT * 4]),
        "commit writes the thumbnail from the same capture"
    );
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn leaving_owner_fresh_load_eligibility_uses_file_identity() {
    let (app, rom_path, dir) = autosave_app("leavingfresh");
    let other = dir.join("other.nes");
    std::fs::write(&other, alt_rom_image()).unwrap();

    assert!(
        app.leaving
            .prepare_for_fresh_load(
                LeavingReason::FreshLoadOtherRom,
                &app.load,
                Some(&rom_path),
                &app.home_library,
                1
            )
            .is_none(),
        "reloading the same ROM prepares nothing"
    );
    assert!(
        app.leaving
            .prepare_for_fresh_load(
                LeavingReason::FreshLoadOtherRom,
                &app.load,
                Some(&other),
                &app.home_library,
                1
            )
            .is_some(),
        "loading another ROM prepares the outgoing capture"
    );
    assert!(
        app.leaving
            .prepare_for_fresh_load(
                LeavingReason::FreshLoadOtherRom,
                &app.load,
                None,
                &app.home_library,
                1
            )
            .is_none(),
        "an incoming load with no path replaces nothing identifiable"
    );
    let empty = LoadState::empty();
    assert!(
        app.leaving
            .prepare_for_switching_load(
                LeavingReason::SwitchingStateLoad,
                &empty,
                &app.home_library,
                1
            )
            .is_none(),
        "nothing loaded prepares nothing"
    );
    let _ = std::fs::remove_dir_all(&dir);
}

#[cfg(unix)]
#[test]
fn leaving_owner_fresh_load_eligibility_sees_through_path_spelling() {
    let (app, rom_path, dir) = autosave_app("leavingalias");
    let link_dir = dir.join("link");
    std::os::unix::fs::symlink(&dir, &link_dir).unwrap();
    let linked = link_dir.join("game.nes");
    assert_ne!(linked, rom_path);

    assert!(
        app.leaving
            .prepare_for_fresh_load(
                LeavingReason::FreshLoadOtherRom,
                &app.load,
                Some(&linked),
                &app.home_library,
                1
            )
            .is_none(),
        "the same file under another spelling is still the same ROM"
    );
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn leaving_owner_exit_captures_exactly_once_with_the_first_timestamp() {
    let (mut app, rom_path, dir) = autosave_app("leavingexitonce");
    run_frames(&mut app.load, 12);
    set_presented_frame(&mut app, 9);
    app.leaving
        .capture_for_exit(&app.load, &app.home_library, 111);

    run_frames(&mut app.load, 24);
    set_presented_frame(&mut app, 7);
    app.leaving
        .capture_for_exit(&app.load, &app.home_library, 222);

    assert_eq!(
        app.home_library
            .read_autosave(&rom_path)
            .map(|save| save.captured_at),
        Some(111),
        "the first exit signal's capture and timestamp stand"
    );
    assert_eq!(
        app.home_library.thumbnail_rgba(&rom_path),
        Some(vec![9u8; FRAME_WIDTH * FRAME_HEIGHT * 4]),
        "a repeated exit signal refreshes nothing"
    );
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn leaving_owner_mid_rewind_pairs_the_live_snapshot_with_the_live_frame() {
    let (mut app, rom_path, dir) = autosave_app("leavingrewind");
    run_frames(&mut app.load, 240);
    let live_clock = machine_clock(&app.load);
    let live_frame = live_frame_bytes(&app.load);
    assert!(app.load.enter_rewind(), "Rewind Mode entered");
    assert!(app.load.step_rewind(), "the preview cursor stepped back");
    set_presented_frame(&mut app, 7);

    let prepared = app
        .leaving
        .prepare_for_switching_load(
            LeavingReason::SwitchingStateLoad,
            &app.load,
            &app.home_library,
            777,
        )
        .expect("a rewinding machine still prepares");
    app.leaving.commit(prepared, &app.home_library);

    assert_eq!(
        slot_restored_clock(&app, &rom_path, &dir),
        live_clock,
        "the committed snapshot is the live machine's, not the preview cursor's"
    );
    assert_eq!(
        app.home_library.thumbnail_rgba(&rom_path),
        Some(live_frame),
        "the committed thumbnail is the live frame, never the preview"
    );
    let _ = std::fs::remove_dir_all(&dir);
}
