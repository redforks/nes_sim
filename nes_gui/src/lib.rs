//! eframe front end for the NES emulator.
//!
//! The crate is the GUI shell around [`nes_core`]: it owns the window, the
//! File and Control menus, ROM loading, per-port input translation and frame
//! presentation. All emulation policy stays in `nes_core`; this crate only
//! drives it.

mod adapter;
mod audio;
mod autosave;
mod config;
mod font;
mod frame_gpu;
mod gamepad;
mod home;
mod home_library;
mod hotkeys;
mod idle;
mod input;
mod input_freeze;
mod interface_theme;
mod language;
mod leaving;
mod monitor;
mod palette;
mod recent;
mod rewind;
mod rewind_settings;
mod routing;
mod session;
#[cfg(test)]
mod test_support;
mod thumbnails;
mod turbo;
mod video_filter;
mod zoom;

// Catalogs live under the crate root and are embedded at compile time; English
// is the fallback for any key a translation is missing.
rust_i18n::i18n!("locales", fallback = "en");

use rust_i18n::t;

use std::collections::HashMap;
use std::path::{Path, PathBuf};
use std::time::{Duration, Instant};

use eframe::App;
use eframe::egui::{
    self, CentralPanel, Color32, ColorImage, Image, MenuBar, Panel, TextureHandle, TextureOptions,
    Ui, ViewportCommand,
};
use eframe::egui_wgpu;
use nes_audio::{MAX_STEREO_WIDTH, MIN_STEREO_WIDTH};
use nes_core::{
    nes::apu::ApuTraceChannel,
    snapshot::{load_state_json, peek_snapshot_header, rom_sha256},
};

use adapter::{
    AdapterIdentity, AdapterSelection, AdapterSelectionConfig, EnumeratedAdapter,
    device_type_label_key, restart_required,
};
use audio::{AudioConfig, OFFERED_SAMPLE_RATES, StereoEffect};
use config::CommitOutcome;
use font::{FontConfig, FontWindow};
use frame_gpu::{FrameCallback, FrameGpu};
use gamepad::{ConnectedPad, Gamepads};
use home::HomeState;
use home_library::{HomeLibrary, HomeTile, TilePrimaryAction};
use hotkeys::{
    DispatchGates, Hotkey, HotkeyCaptureResult, HotkeyCommand, HotkeysConfig, captured_hotkey,
    dispatch,
};
use idle::{IdleGuard, SystemInhibitor, should_inhibit};
use input::{
    BUTTONS, BindingTarget, CaptureResult, InputConfig, PadEdge, PadPin, PadPort, PadPresses,
    PadStatus, PadUuid, PlaybackSpeed, Port2Device, SpeedEdge, SpeedKind, SpeedState,
    TURBO_BUTTONS, TurboMode, captured_key, captured_pad_button, gamepad_button_name, pad_status,
    turbo_index,
};
use input_freeze::{EnterOutcome, FreezeSource, InputFreeze, LeaveOutcome};
use language::{Language, LanguageConfig};
use leaving::{LeavingCaptureOwner, LeavingReason};
use monitor::{ApuMonitor, MinMax, decimate, format_extreme};
use palette::{AttributionDialog, BuiltinPalette, PaletteSelection, PaletteState};
use rewind::{RewindCommand, RewindInput};
use rewind_settings::{MAX_DEPTH_SECONDS, MIN_DEPTH_SECONDS, RewindCaptureResult, RewindConfig};
use routing::{HeldKeys, KeyInput};
use session::{
    FramePacer, GuiAudio, LoadInput, LoadState, ResetKind, SilencePacing, StateLoadOutcome,
    apply_active_palette, apply_sample_rate_setting, apply_stereo_strategy, end_rewind_session,
    frozen_pass_repaints, leave_rewind_for_config, load_ines_file, open_cpal_audio, palette_status,
    reset_machine_and_monitor, rom_display_name, sha256_hex, sync_apu_trace, toggle_pause,
};
use turbo::{TurboHeldSnapshot, TurboSourceEdge, TurboState};
use video_filter::{VideoFilter, VideoFilterConfig};
use zoom::{Zoom, ZoomConfig};

/// Width of the NES visible frame in pixels.
const FRAME_WIDTH: usize = 256;
/// Height of the NES visible frame in pixels.
const FRAME_HEIGHT: usize = 240;
/// One NTSC PPU frame: 89,342 dots at 5,369,318 Hz (~60.0988 Hz). Pacing at
/// this rate keeps the APU's sample production matched to the frame cadence
/// at whatever APU Sample Rate the machine was built at (the core default is
/// 44 100 Hz; the GUI player may choose another), so the live audio queue
/// neither drains nor overflows.
const FRAME_DURATION: Duration = Duration::from_nanos(16_639_357);
/// The Zapper aim while no pointer drives it (#426; mouse aiming is
/// #427): far outside the visible frame and the core's edge-bleed
/// aperture, so the light sense always reads no-light. It must stay
/// modest — the core adds the aperture radius to the aim in `u16`.
const ZAPPER_OFFSCREEN_AIM: (u16, u16) = (1000, 1000);
/// The Zapper aim in NES coordinates: a pointer over the displayed
/// picture, or the explicit off-screen state. The off-screen aim is
/// never `(256, 240)` (its aperture would bleed into the edge rows) nor
/// `u16::MAX` (the core adds the aperture radius in `u16`); the one
/// [`ZapperAim::core`] mapping below is the only place it becomes the
/// sentinel pair the core seam takes.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum ZapperAim {
    /// No light: the pointer is absent, outside the picture, over a GUI
    /// surface, or the live gate is closed.
    Offscreen,
    /// The pointer over the picture, in logical 256x240 coordinates.
    OnScreen { x: u16, y: u16 },
}

impl ZapperAim {
    /// The `(x, y)` pair the core seam takes.
    fn core(self) -> (u16, u16) {
        match self {
            Self::Offscreen => ZAPPER_OFFSCREEN_AIM,
            Self::OnScreen { x, y } => (x, y),
        }
    }

    /// Whether a pointer sits over the picture (the trigger's inside
    /// test shares the aim mapping).
    fn is_on_screen(self) -> bool {
        matches!(self, Self::OnScreen { .. })
    }
}

/// Map a pointer position through the displayed frame `rect` (the one
/// source of truth shared with drawing, cached by `show_frame`) into
/// logical 256x240 NES coordinates. A pointer outside the picture, in a
/// letterbox bar, exactly on its far edge, or absent resolves
/// [`ZapperAim::Offscreen`].
fn zapper_aim_for_pointer(rect: egui::Rect, pointer: Option<egui::Pos2>) -> ZapperAim {
    let Some(pointer) = pointer else {
        return ZapperAim::Offscreen;
    };
    let inside = pointer.x >= rect.min.x
        && pointer.x < rect.max.x
        && pointer.y >= rect.min.y
        && pointer.y < rect.max.y;
    if rect.width() <= 0.0 || rect.height() <= 0.0 || !inside {
        return ZapperAim::Offscreen;
    }
    let x = ((pointer.x - rect.min.x) / rect.width() * FRAME_WIDTH as f32).floor();
    let y = ((pointer.y - rect.min.y) / rect.height() * FRAME_HEIGHT as f32).floor();
    ZapperAim::OnScreen {
        x: x.clamp(0.0, (FRAME_WIDTH - 1) as f32) as u16,
        y: y.clamp(0.0, (FRAME_HEIGHT - 1) as f32) as u16,
    }
}

/// The one live gate every Zapper consumer derives from (aim, trigger,
/// machine-replacement reapply): the pointer may drive the Zapper only
/// while the Zapper is selected, the window is focused, a machine is
/// running, and no freeze surface (config window, Home View, Pause,
/// Rewind Mode), halt, or GUI surface over the picture holds it.
/// Anything else aims off-screen, so no stale light survives a non-live
/// state and no pointer over a menu, popup, or floating window senses
/// light behind the GUI. Built once per pass from app state by
/// `NesGuiApp::zapper_live_gate`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct ZapperLiveGate {
    zapper_selected: bool,
    focused: bool,
    config_open: bool,
    home_open: bool,
    paused: bool,
    rewinding: bool,
    halted: bool,
    running: bool,
    /// The pointer sits on a GUI surface above the root layer (see
    /// [`pointer_over_gui_surface`]), however small or non-modal.
    pointer_over_gui: bool,
}

impl ZapperLiveGate {
    /// Whether the pointer may drive the Zapper live under this gate.
    fn is_live(self) -> bool {
        self.zapper_selected
            && self.focused
            && !self.config_open
            && !self.home_open
            && !self.paused
            && !self.rewinding
            && !self.halted
            && self.running
            && !self.pointer_over_gui
    }

    /// The aim under this gate: the pointer mapped through `rect`
    /// while live, else off-screen.
    fn aim(self, rect: Option<egui::Rect>, pointer: Option<egui::Pos2>) -> ZapperAim {
        if self.is_live() {
            rect.map_or(ZapperAim::Offscreen, |rect| {
                zapper_aim_for_pointer(rect, pointer)
            })
        } else {
            ZapperAim::Offscreen
        }
    }
}

/// The geometry inputs deciding the presented frame rect (`frame_rect`:
/// the available area inside the viewport, the Window Zoom, and the
/// pixels-per-point). A cached rect is only trusted while these match
/// the current pass, so a resize, zoom, fullscreen, or DPI change
/// resolves off-screen/no-fire through the stale rect for the one pass
/// until `show_frame` presents the new one.
#[derive(Debug, Clone, Copy, PartialEq)]
struct FrameGeometryStamp {
    viewport: egui::Rect,
    pixels_per_point: f32,
    zoom: Zoom,
    fullscreen: bool,
}

/// The cached presented rect while its geometry stamp is still the
/// current one; a stamp change (or no rect presented yet) resolves to
/// `None`, never a stale mapping.
fn current_displayed_rect(
    rect: Option<egui::Rect>,
    presented_stamp: Option<FrameGeometryStamp>,
    current_stamp: Option<FrameGeometryStamp>,
) -> Option<egui::Rect> {
    match (rect, presented_stamp, current_stamp) {
        (Some(rect), Some(presented), Some(current)) if presented == current => Some(rect),
        _ => None,
    }
}

/// Decide one pass's Zapper trigger outcome from its pointer events:
/// whether this pass fires the core trigger, and the primary-button
/// down state it leaves behind. Only a fresh primary press (the button
/// was up) starting inside `rect` while `can_fire` holds fire —
/// holding, dragging an already-held pointer in, and presses while
/// frozen never do, and no press is queued: a press seen while
/// `can_fire` is false only marks the button down, so the next live
/// pass needs a new press after a release. The down state is tracked
/// on every pass, frozen or not, so a release during a freeze is not
/// forgotten. `can_fire` folds in the live gate
/// ([`ZapperLiveGate`]) and the GUI-consumption check; `rect` is
/// the last presented frame rect, so the inside test shares the aim
/// mapping's one-pass lag (and its far-edge exclusion).
fn zapper_trigger_for_pass(
    events: &[egui::Event],
    rect: Option<egui::Rect>,
    can_fire: bool,
    primary_was_down: bool,
) -> (bool, bool) {
    let mut fire = false;
    let mut primary_down = primary_was_down;
    for event in events {
        let egui::Event::PointerButton {
            pos,
            button: egui::PointerButton::Primary,
            pressed,
            ..
        } = event
        else {
            continue;
        };
        if *pressed {
            if !primary_down
                && can_fire
                && rect.is_some_and(|rect| zapper_aim_for_pointer(rect, Some(*pos)).is_on_screen())
            {
                fire = true;
            }
            primary_down = true;
        } else {
            primary_down = false;
        }
    }
    (fire, primary_down)
}

/// Whether `pos` sits on a GUI surface above the root layer — a
/// window, a menu popup, or the floating fullscreen menu bar —
/// whose clicks belong to the GUI, never the Zapper. The root
/// (`Background`) layer is the picture canvas plus the docked
/// panels; the docked panels never overlap the picture in
/// windowed mode, and the floating bar is a `Foreground` area, so
/// the layer order alone separates GUI presses from picture
/// presses. (`Context::is_pointer_over_egui` is not used: this
/// runs at pass start, before the root UI available rect is
/// re-established, where it reports the whole picture as egui.)
fn pointer_over_gui_surface(ctx: &egui::Context, pos: egui::Pos2) -> bool {
    matches!(ctx.layer_id_at(pos), Some(layer) if layer.order != egui::Order::Background)
}

/// The Zapper cursor's logical canvas edge, in points (ADR 0064): fixed
/// across Window Zoom and fullscreen, scaled only by `pixels_per_point`
/// into physical pixels.
const ZAPPER_CURSOR_LOGICAL_SIZE: f32 = 32.0;
/// Straight non-premultiplied RGBA for the Zapper cursor's light arms.
const ZAPPER_CURSOR_LIGHT: [u8; 4] = [255, 255, 255, 255];
/// Straight non-premultiplied RGBA for the Zapper cursor's dark outline.
const ZAPPER_CURSOR_DARK: [u8; 4] = [0, 0, 0, 255];
/// The transparent pixel the Zapper cursor's background and center gap
/// share.
const ZAPPER_CURSOR_CLEAR: [u8; 4] = [0, 0, 0, 0];

/// Whether logical point `(x, y)` on the 32-point Zapper cursor canvas
/// lies in `rect` (min inclusive, max exclusive, both in points). This
/// is deliberately not `Rect::contains`, which is max-inclusive and
/// would paint pixels on a rect's max edge.
fn zapper_cursor_in_rect(x: f32, y: f32, rect: egui::Rect) -> bool {
    x >= rect.min.x && x < rect.max.x && y >= rect.min.y && y < rect.max.y
}

/// The Zapper cursor pixel (straight non-premultiplied RGBA) whose center
/// sits at logical point `(x, y)` on the 32-point canvas: light arms two
/// points thick ending short of the edges, a one-point dark outline
/// around them (end caps included), and a transparent 4-point center
/// gap. The outline rects stop at the gap's edges, so the gap stays
/// fully clear.
fn zapper_cursor_logical_pixel(x: f32, y: f32) -> [u8; 4] {
    // Light arms: horizontal rows y 15..17 (`x` 3..13 and 19..29) and
    // vertical columns x 15..17 (`y` 3..13 and 19..29).
    const LIGHT_RECTS: [egui::Rect; 4] = [
        egui::Rect::from_min_max(egui::pos2(3.0, 15.0), egui::pos2(13.0, 17.0)),
        egui::Rect::from_min_max(egui::pos2(19.0, 15.0), egui::pos2(29.0, 17.0)),
        egui::Rect::from_min_max(egui::pos2(15.0, 3.0), egui::pos2(17.0, 13.0)),
        egui::Rect::from_min_max(egui::pos2(15.0, 19.0), egui::pos2(17.0, 29.0)),
    ];
    // The same arms expanded by one point on every side.
    const OUTLINE_RECTS: [egui::Rect; 4] = [
        egui::Rect::from_min_max(egui::pos2(2.0, 14.0), egui::pos2(14.0, 18.0)),
        egui::Rect::from_min_max(egui::pos2(18.0, 14.0), egui::pos2(30.0, 18.0)),
        egui::Rect::from_min_max(egui::pos2(14.0, 2.0), egui::pos2(18.0, 14.0)),
        egui::Rect::from_min_max(egui::pos2(14.0, 18.0), egui::pos2(18.0, 30.0)),
    ];
    if LIGHT_RECTS
        .iter()
        .any(|&rect| zapper_cursor_in_rect(x, y, rect))
    {
        ZAPPER_CURSOR_LIGHT
    } else if OUTLINE_RECTS
        .iter()
        .any(|&rect| zapper_cursor_in_rect(x, y, rect))
    {
        ZAPPER_CURSOR_DARK
    } else {
        ZAPPER_CURSOR_CLEAR
    }
}

/// Build the Zapper cursor bitmap for `pixels_per_point` (ADR 0064): a
/// 32x32 logical-point crosshair (light arms, dark outline, center gap)
/// scaled into physical pixels. The physical edge is
/// `round(32 * scale)` (at least one pixel) and the hotspot is
/// `round(16 * scale)` — the logical half-size scaled and rounded the
/// same way, not half of the rounded edge (at scale 1.1 the 35-pixel
/// edge takes hotspot 18, not 17) — clamped to `edge - 1` so a
/// degenerate tiny scale cannot put it outside the bitmap. At scale
/// 1.0 that is the exact canvas center, and the hotspot pixel sits in
/// the transparent center gap. Each physical pixel samples
/// the logical canvas at its center, so arms keep their logical
/// proportions at any scale. A non-positive or non-finite scale falls
/// back to 1.0; egui-winit passes size and hotspot to winit verbatim as
/// physical pixels, so the scaling belongs here.
fn zapper_cursor_image(pixels_per_point: f32) -> egui::CustomCursorImage {
    let scale = if pixels_per_point.is_finite() && pixels_per_point > 0.0 {
        pixels_per_point
    } else {
        1.0
    };
    let edge = (ZAPPER_CURSOR_LOGICAL_SIZE * scale).round().max(1.0) as u16;
    let mut rgba = vec![0u8; usize::from(edge) * usize::from(edge) * 4];
    for y in 0..edge {
        for x in 0..edge {
            let logical_x = (f32::from(x) + 0.5) / scale;
            let logical_y = (f32::from(y) + 0.5) / scale;
            let pixel = zapper_cursor_logical_pixel(logical_x, logical_y);
            let index = (usize::from(y) * usize::from(edge) + usize::from(x)) * 4;
            rgba[index..index + 4].copy_from_slice(&pixel);
        }
    }
    let hotspot =
        ((ZAPPER_CURSOR_LOGICAL_SIZE / 2.0 * scale).round().max(0.0) as u16).min(edge - 1);
    egui::CustomCursorImage {
        rgba: rgba.into(),
        size: [edge, edge],
        hotspot: [hotspot, hotspot],
    }
}

/// The one cached Zapper cursor image: egui-winit dedupes cursor uploads
/// by `Arc` pointer identity, so an unchanged `pixels_per_point` reuses
/// the same image every frame while a scale change mints a new one for
/// the backend to pick up.
#[derive(Debug, Default)]
struct ZapperCursorCache {
    pixels_per_point: Option<f32>,
    image: Option<egui::CustomCursorImage>,
}

impl ZapperCursorCache {
    /// The Zapper cursor image for `pixels_per_point`, rebuilding only
    /// when the scale changed since the cached image was minted.
    fn image_for(&mut self, pixels_per_point: f32) -> egui::CustomCursorImage {
        if self.pixels_per_point == Some(pixels_per_point)
            && let Some(image) = &self.image
        {
            return image.clone();
        }
        let image = zapper_cursor_image(pixels_per_point);
        self.pixels_per_point = Some(pixels_per_point);
        self.image = Some(image.clone());
        image
    }
}

/// Height of one APU Monitor graph, in pixels.
const MONITOR_GRAPH_HEIGHT: f32 = 70.0;
/// A fixed Window Zoom may miss the fit by one window-system rounding step.
/// Drawing a hair past the edge is invisible; capping would make every fixed
/// level permanently short.
const ZOOM_ROUNDING_SLACK: f32 = 1.0;

/// A menu button that shows its command's shortcut hint, if bound. The hint
/// still renders on a disabled item, so a reset explains why it does nothing
/// with no ROM loaded.
fn command_button(ui: &mut Ui, label: &str, hint: Option<String>, enabled: bool) -> egui::Response {
    let mut button = egui::Button::new(label);
    if let Some(hint) = hint {
        button = button.shortcut_text(hint);
    }
    ui.add_enabled(enabled, button)
}

/// The status text to draw over the bottom of a fullscreen picture, if any.
/// Fullscreen hides the status bar, but a failure must still explain a frozen
/// game: keep the failure text alone. A normal readout, the audio-unavailable
/// reason and the Turbo suffix never overlay, and nothing does outside
/// fullscreen.
fn fullscreen_overlay(fullscreen: bool, line: &str, failure: Option<&str>) -> Option<String> {
    if !fullscreen {
        return None;
    }
    let failure = failure?;
    // Only the failure survives: the bar's line may append an audio reason or
    // a Turbo suffix, and neither belongs on the clean picture.
    line.starts_with(failure).then(|| failure.to_owned())
}

/// A release edge for every NES button on both ports: used when Rewind Mode
/// starts or ends so no button is stranded across the pause or the restore.
fn all_pad_releases() -> impl Iterator<Item = PadEdge> {
    PadPort::ALL.into_iter().flat_map(|port| {
        BUTTONS
            .into_iter()
            .map(move |button| PadEdge::Release(port, button))
    })
}

/// Paint the Rewind Mode overlay near the bottom of the frame: the offset
/// plus the `A Resume` / `B Cancel` hints, and a timeline bar of the buffered
/// range with the cursor marked. The text uses the installed text style, so
/// the Font setting reaches it like every other surface (ADR 0039).
/// Fit the NES frame into `available`, centered on both axes so the leftover
/// space becomes even letterbox bars. Fit uses the largest aspect-preserving
/// fractional scale; a fixed Window Zoom uses `N` physical pixels per NES
/// pixel (converted to egui points), capped at the fit scale so a smaller
/// window shrinks the picture instead of clipping it.
fn frame_rect(available: egui::Rect, zoom: Zoom, pixels_per_point: f32) -> egui::Rect {
    let fit =
        (available.width() / FRAME_WIDTH as f32).min(available.height() / FRAME_HEIGHT as f32);
    let scale = match zoom {
        Zoom::Fit => fit,
        Zoom::Fixed(n) => {
            let fixed = n as f32 / pixels_per_point;
            let fits = fixed * FRAME_WIDTH as f32 <= available.width() + ZOOM_ROUNDING_SLACK
                && fixed * FRAME_HEIGHT as f32 <= available.height() + ZOOM_ROUNDING_SLACK;
            if fits { fixed } else { fit }
        }
    };
    let size = egui::vec2(FRAME_WIDTH as f32 * scale, FRAME_HEIGHT as f32 * scale);
    egui::Rect::from_center_size(available.center(), size)
}

/// Height of the top-edge strip that reveals the floating menu bar.
const MENU_REVEAL_STRIP: f32 = 4.0;

/// Whether the floating menu bar is revealed in fullscreen. A pointer in the
/// top strip or a held Alt/Option reveals it; an open popup or a pointer over
/// the bar keeps it visible until both are gone and the pointer leaves.
fn menu_revealed(
    fullscreen: bool,
    pointer: Option<egui::Pos2>,
    alt_held: bool,
    popup_open: bool,
    bar_rect: Option<egui::Rect>,
) -> bool {
    if !fullscreen {
        return false;
    }
    if popup_open || alt_held {
        return true;
    }
    let Some(pointer) = pointer else {
        return false;
    };
    pointer.y <= MENU_REVEAL_STRIP || bar_rect.is_some_and(|bar| bar.contains(pointer))
}

/// Whether a menu or other memory-tracked popup is open. [`Context::any_popup_open`]
/// only sees popups drawn earlier in the *current* pass, so it reads false at the
/// start of a pass; the reveal and `Escape` decisions need the state carried over
/// from the previous pass, which egui keeps in memory.
fn menu_popup_open(ctx: &egui::Context) -> bool {
    egui::Popup::is_any_open(ctx)
}

/// Whether choosing `zoom` should grow the window to hold it. Fullscreen owns
/// the viewport size, so a fixed level there only changes the picture.
fn queues_zoom_resize(zoom: Zoom, fullscreen: bool) -> bool {
    !fullscreen && zoom.fixed().is_some()
}

/// Whether an `Escape` press this pass should leave fullscreen. It never
/// enters it, and it only leaves when nothing else consumed the press first:
/// the attribution modal closes on `Escape`, a menu popup closes on it, an
/// open Home removal confirmation cancels on it, and an
/// open config surface may consume it (see
/// [`ConfigWindowState::consumes_escape`]). An Input or Rewind window that is
/// not capturing does not consume it, so `Escape` still leaves fullscreen.
fn escape_leaves_fullscreen(
    fullscreen: bool,
    attribution_open: bool,
    popup_was_open: bool,
    escape_consumed_by_config: bool,
    home_remove_open: bool,
) -> bool {
    fullscreen
        && !attribution_open
        && !popup_was_open
        && !escape_consumed_by_config
        && !home_remove_open
}

/// Remembers the windowed size across a fullscreen excursion so leaving
/// restores it exactly, whether Escape, a hotkey, the menu or the window
/// manager ends it. Fullscreen itself is derived from the viewport; this only
/// carries the size that cannot be.
#[derive(Default)]
struct WindowedSize {
    /// The size captured when fullscreen was entered.
    saved: Option<egui::Vec2>,
    /// The fullscreen flag seen on the previous pass.
    was_fullscreen: bool,
}

impl WindowedSize {
    /// Feed the current fullscreen flag and window size. On a windowed pass it
    /// saves the latest size (so an OS- or window-manager-initiated entry is
    /// covered too) and returns the size to restore exactly once when a
    /// fullscreen excursion just ended. A fullscreen pass changes nothing.
    fn observe(&mut self, fullscreen: bool, current: egui::Vec2) -> Option<egui::Vec2> {
        let left = self.was_fullscreen && !fullscreen;
        self.was_fullscreen = fullscreen;
        if left {
            return self.saved.take();
        }
        if !fullscreen {
            self.saved = Some(current);
        }
        None
    }
}

/// The floating box shared by the Rewind and failure overlays near the
/// bottom of `frame`: it wraps `text` to the frame, draws the translucent
/// background and the text, and hides instead of drawing something clipped
/// when the box cannot fit. `extra_height` reserves room below the text for
/// caller-drawn content.
struct OverlayBox {
    painter: egui::Painter,
    background: egui::Rect,
    padding: egui::Vec2,
    text_size: egui::Vec2,
    width: f32,
}

fn overlay_box(ui: &Ui, frame: egui::Rect, text: &str, extra_height: f32) -> Option<OverlayBox> {
    let font = egui::TextStyle::Body.resolve(ui.style());
    let padding = egui::vec2(12.0, 6.0);
    // A fixed Window Zoom can make the frame smaller than the UI text (1x on
    // a 2x display is 128x120 points). Wrap to the frame and hide rather than
    // draw something clipped or illegible.
    let wrap_width = (frame.width() - padding.x * 2.0).max(0.0);
    if wrap_width <= 0.0 {
        return None;
    }
    let galley = ui
        .painter()
        .layout(text.to_owned(), font, Color32::WHITE, wrap_width);
    let text_size = galley.size();
    let width = text_size.x.max(160.0).min(wrap_width);
    let size = egui::vec2(width, text_size.y + extra_height) + padding * 2.0;
    if size.x > frame.width() || size.y > frame.height() {
        return None;
    }
    let center = egui::pos2(frame.center().x, frame.bottom() - size.y * 0.5 - 12.0);
    let background = egui::Rect::from_center_size(center, size);
    if background.top() < frame.top() {
        return None;
    }
    let painter = ui.painter().clone();
    painter.rect_filled(background, 6.0, Color32::from_black_alpha(180));
    painter.galley(background.min + padding, galley, Color32::WHITE);
    Some(OverlayBox {
        painter,
        background,
        padding,
        text_size,
        width,
    })
}

/// Paint the Rewind Mode overlay near the bottom of the frame: the offset
/// plus the `A Resume` / `B Cancel` hints, and a timeline bar of the buffered
/// range with the cursor marked. The text uses the installed text style, so
/// the Font setting reaches it like every other surface (ADR 0039).
fn draw_rewind_overlay(ui: &Ui, frame: egui::Rect, text: &str, timeline: f32) {
    let bar_height = 4.0;
    let gap = 6.0;
    let Some(overlay) = overlay_box(ui, frame, text, gap + bar_height) else {
        return;
    };

    // The track spans the buffered range (oldest left, newest right); the
    // filled part is how far back the cursor sits.
    let bar = egui::Rect::from_min_size(
        egui::pos2(
            overlay.background.min.x + overlay.padding.x,
            overlay.background.min.y + overlay.padding.y + overlay.text_size.y + gap,
        ),
        egui::vec2(overlay.width, bar_height),
    );
    let radius = bar_height * 0.5;
    overlay
        .painter
        .rect_filled(bar, radius, Color32::from_white_alpha(60));
    let position = timeline.clamp(0.0, 1.0);
    overlay.painter.rect_filled(
        egui::Rect::from_min_max(
            bar.min,
            egui::pos2(bar.min.x + bar.width() * position, bar.max.y),
        ),
        radius,
        Color32::WHITE,
    );
}

/// Paint the failure status over the bottom of a fullscreen picture: the
/// status bar is hidden, but a halt, stop or load failure must not be silent.
/// The box matches the Rewind overlay's so it stays legible on any palette.
fn draw_status_overlay(ui: &Ui, frame: egui::Rect, text: &str) {
    let _ = overlay_box(ui, frame, text, 0.0);
}

/// A pad's display label: its name, or the UUID when gilrs reports no name.
fn pad_label(name: &str, uuid: PadUuid) -> String {
    if name.is_empty() {
        uuid.to_hex()
    } else {
        name.to_owned()
    }
}

/// Which kind of binding a capture is waiting for.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum BindingKind {
    Keyboard,
    Gamepad,
}

impl BindingKind {
    /// Whether this cell waits for a pad button rather than a key.
    fn is_gamepad(self) -> bool {
        matches!(self, Self::Gamepad)
    }

    /// The Rewind capture this cell arms for `command`.
    fn rewind_capture(self, command: RewindCommand) -> CaptureRequest {
        match self {
            Self::Keyboard => CaptureRequest::RewindKey(command),
            Self::Gamepad => CaptureRequest::RewindPad(command),
        }
    }

    /// Unbind one Rewind command from this cell's input kind.
    fn clear_rewind(self, config: &mut RewindConfig, command: RewindCommand) -> CommitOutcome {
        match self {
            Self::Keyboard => config.clear_key(command),
            Self::Gamepad => config.clear_pad(command),
        }
    }
}

/// The cell waiting for the next key or pad button, if a capture is armed.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct Capture {
    target: BindingTarget,
    kind: BindingKind,
}

/// What an armed capture is waiting for: an Input cell or a Hotkey command.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum CaptureRequest {
    Input(Capture),
    Hotkey(HotkeyCommand),
    /// A Controller 1 pad button for one Rewind command.
    RewindPad(RewindCommand),
    /// A modal keyboard key for one Rewind command.
    RewindKey(RewindCommand),
}

impl CaptureRequest {
    /// Whether this armed capture consumes pad buttons.
    fn wants_pad(self) -> bool {
        match self {
            Self::Input(capture) => capture.kind.is_gamepad(),
            Self::RewindPad(_) => true,
            Self::Hotkey(_) | Self::RewindKey(_) => false,
        }
    }
}

/// The config surface that is open, if any. At most one is open at a time.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum ConfigWindow {
    Input,
    Hotkeys,
    Rewind,
}

/// The shared state of a config window.
///
/// While a config window is open the emulator pauses and controller edges are
/// suppressed. Opening or closing drops the armed capture, so the key that
/// opened the window can never bind a cell.
#[derive(Debug, Default)]
struct ConfigWindowState {
    open: Option<ConfigWindow>,
    /// The cell waiting for the next key or pad button, if a capture is armed.
    capture: Option<CaptureRequest>,
    /// Release edges produced while the window suppressed controller input.
    /// Replayed on close so a pad that moved or disconnected cannot leave a
    /// button stuck on the paused machine.
    pending_pad_releases: Vec<PadEdge>,
}

impl ConfigWindowState {
    /// Whether any config window is open: emulation pauses and controller
    /// input is suppressed while it is.
    fn is_open(&self) -> bool {
        self.open.is_some()
    }

    /// Whether `window` is the one showing.
    fn is_showing(&self, window: ConfigWindow) -> bool {
        self.open == Some(window)
    }

    /// Open `window`, replacing any other config surface and dropping the
    /// armed capture.
    fn open(&mut self, window: ConfigWindow) {
        self.open = Some(window);
        self.capture = None;
    }

    /// Close the window and drop the armed capture. Suppressed releases stay
    /// queued for the caller to replay.
    fn close(&mut self) {
        self.open = None;
        self.capture = None;
    }

    /// Whether this surface consumes an `Escape` press this pass: an armed
    /// capture cancels, and the Hotkeys window closes when nothing is armed.
    /// The Input and Rewind windows leave `Escape` alone otherwise.
    fn consumes_escape(&self) -> bool {
        self.capture.is_some() || self.is_showing(ConfigWindow::Hotkeys)
    }

    /// Keep suppressed release edges so closing cannot strand a button.
    fn suppress(&mut self, edges: impl IntoIterator<Item = PadEdge>) {
        self.pending_pad_releases.extend(
            edges
                .into_iter()
                .filter(|edge| matches!(edge, PadEdge::Release(..))),
        );
    }

    /// Drain the releases suppressed while the window was open.
    fn take_pending_releases(&mut self) -> Vec<PadEdge> {
        std::mem::take(&mut self.pending_pad_releases)
    }
}

/// A refused capture or pad pin, stored as data so a live language switch
/// retranslates a notice that is still on screen.
#[derive(Debug, Clone, PartialEq, Eq)]
enum Notice {
    /// A controller key is already bound to an unmodified hotkey.
    KeyBoundToHotkey { key: String, command: HotkeyCommand },
    /// A captured key or pad button is already bound to another NES cell.
    KeyBoundToController { name: String, target: BindingTarget },
    /// A hotkey is already bound to a controller binding.
    HotkeyBoundToController {
        hotkey: String,
        target: BindingTarget,
    },
    /// A hotkey is already bound to another GUI command.
    HotkeyBoundToCommand {
        hotkey: String,
        command: HotkeyCommand,
    },
    /// The pad is already pinned to another controller port.
    PadPinned { port: PadPort },
    /// A captured pad button is already bound to another Rewind command.
    RewindButtonBound {
        name: String,
        command: RewindCommand,
    },
    /// A captured key is already bound to another Rewind command.
    RewindKeyBound { key: String, command: RewindCommand },
}

impl Notice {
    /// The current-language text.
    fn text(&self) -> String {
        match self {
            Self::KeyBoundToHotkey { key, command } => t!(
                "input.notice.bound_to_hotkey",
                key = key,
                hotkey = command.label()
            )
            .into_owned(),
            Self::KeyBoundToController { name, target } => t!(
                "input.notice.bound_to_controller",
                name = name,
                port = target.port().number(),
                button = target.label()
            )
            .into_owned(),
            Self::HotkeyBoundToController { hotkey, target } => t!(
                "hotkeys.conflict_controller",
                hotkey = hotkey,
                port = target.port().number(),
                button = target.label()
            )
            .to_string(),
            Self::HotkeyBoundToCommand { hotkey, command } => t!(
                "hotkeys.conflict_command",
                hotkey = hotkey,
                command = command.label()
            )
            .to_string(),
            Self::PadPinned { port } => {
                t!("input.notice.pad_pinned", port = port.number()).into_owned()
            }
            Self::RewindButtonBound { name, command } => t!(
                "rewind.notice.bound_button",
                name = name,
                command = command.label()
            )
            .into_owned(),
            Self::RewindKeyBound { key, command } => t!(
                "rewind.notice.bound_key",
                key = key,
                command = command.label()
            )
            .into_owned(),
        }
    }
}

/// The cached CJK fallback lookup, with its three states named so the field
/// needs no decoding comment.
#[derive(Debug, Default)]
enum CjkFallback {
    /// Discovery has not run yet.
    #[default]
    NotLookedUp,
    /// Discovery ran and no CJK-capable font is installed.
    NoneInstalled,
    /// Discovery found this face.
    Face(font::LoadedFace),
}

/// Every persisted setting and opened subsystem [`NesGuiApp::new`] loads
/// or opens at startup, bundled so the app can be built from already-loaded
/// values ([`NesGuiApp::with_loaded`]) without touching the filesystem,
/// the OS locale, or the GPU again.
struct LoadedConfigs {
    home_library: HomeLibrary,
    input: InputConfig,
    hotkeys: HotkeysConfig,
    audio_config: AudioConfig,
    palette: PaletteState,
    font: FontConfig,
    language: Language,
    language_config: LanguageConfig,
    interface_theme_config: interface_theme::InterfaceThemeConfig,
    rewind_config: RewindConfig,
    zoom: ZoomConfig,
    video_filter: VideoFilterConfig,
    /// The persisted Adapter Selection (which live list it names is
    /// checked against `adapters` at startup, not here).
    adapter_selection: AdapterSelectionConfig,
    /// Every enumerated Adapter from the live render state, with
    /// its presentation compatibility as far as construction can
    /// prove it (see `NesGuiApp::new`); empty with no render state
    /// (headless/test construction) or on web, where egui-wgpu
    /// exposes no enumeration.
    adapters: Vec<EnumeratedAdapter>,
    /// The Adapter in use now, from the live render state; `None`
    /// with no render state.
    adapter_in_use: Option<AdapterIdentity>,
    gamepads: Option<Gamepads>,
    gamepad_error: Option<String>,
}

/// The eframe application: menu, load slot, presentation, live audio.
pub struct NesGuiApp {
    load: LoadState,
    /// The one Home View data owner (#437): Recent ROMs, their
    /// Thumbnails and Auto Save slots under one config root. The
    /// deleted/evicted entry identities it returns drive the
    /// texture-cache eviction below.
    home_library: HomeLibrary,
    /// Ready tile descriptors for the current Home session,
    /// built once from the Home Library and reused across frames
    /// (rebuilding per frame would re-read and re-decode every
    /// thumbnail). Invalidated when Home (re)opens — entering
    /// Home recaptures sidecars — and whenever the library reports
    /// changed entries through `evict_home_thumbnails`.
    home_tiles: Option<Vec<HomeTile>>,
    /// The leaving-capture owner (#434): every route out of a game
    /// captures its Auto Save and Thumbnail through it, and it
    /// holds the exit exactly-once latch.
    leaving: LeavingCaptureOwner,
    /// Decoded Home tile thumbnails, valid for the current Home
    /// session only (cleared when Home View opens).
    home_thumb_cache: HashMap<PathBuf, TextureHandle>,
    /// One live output stream for the app's lifetime, opened after the first
    /// successful ROM load.
    audio: GuiAudio,
    /// Wall-clock frame pacing, so repaints do not set the emulation rate.
    pacer: FramePacer,
    /// Holds the OS idle assertion while gameplay runs, so the screen does
    /// not blank or sleep mid-level.
    idle: IdleGuard<SystemInhibitor>,
    /// Per-port keyboard mapping, persisted in the shared settings file.
    input: InputConfig,
    /// GUI command shortcuts, persisted in the shared settings file.
    hotkeys: HotkeysConfig,
    /// The open config surface, its armed capture, and the releases it
    /// suppressed. Emulation pauses and input is suppressed while it is open.
    config: ConfigWindowState,
    /// Output Gain, persisted in the shared settings file. An output setting,
    /// not monitor state: it scales playback even while the monitor is closed.
    audio_config: AudioConfig,
    /// Config > Audio... is showing. Runtime-only and independent of the
    /// modal config windows and the APU Monitor.
    audio_window_open: bool,
    /// Config > GPU... is showing. Runtime-only and independent of the
    /// modal config windows, like the Audio window.
    gpu_window_open: bool,
    /// The persisted Adapter Selection, changed by the GPU window.
    adapter_selection: AdapterSelectionConfig,
    /// Every enumerated Adapter from the live render state at
    /// construction; empty in headless/test construction and on
    /// web (no enumeration exposed there).
    adapters: Vec<EnumeratedAdapter>,
    /// The Adapter in use now, read from the live render state at
    /// construction; `None` in headless/test construction.
    adapter_in_use: Option<AdapterIdentity>,
    /// Config > APU Monitor... window state and the GUI-owned mixed ring.
    /// Runtime-only, like the config window's open flag.
    monitor: ApuMonitor,
    /// Config > Palette choice, persisted in the shared settings file.
    palette: PaletteState,
    /// The About Builtin Palettes modal; runtime-only, never persisted.
    attribution: AttributionDialog,
    /// Global UI font size, persisted in the shared settings file.
    font: FontConfig,
    /// Config > Font... is showing; its draft previews live.
    font_window: FontWindow,
    /// Installed font families, discovered the first time the picker needs
    /// them and cached afterwards, so startup pays nothing.
    system_fonts: Option<font::SystemFonts>,
    /// Filter text for the family list; UI-only, never persisted.
    font_filter: String,
    /// Family last handed to egui: the outer `None` means definitions were
    /// never installed, `Some(None)` the built-in font and `Some(Some(name))`
    /// a system family. One field, so "not installed yet" cannot be confused
    /// with "the built-in font is installed".
    applied_family: Option<Option<String>>,
    /// Whether the last installed definitions included the CJK fallback, so a
    /// language change reinstalls even when the family did not change.
    applied_cjk: bool,
    /// Interface language, applied to the i18n runtime and the menu.
    language: Language,
    /// Persisted language choice, in the shared `settings.toml`.
    language_config: LanguageConfig,
    /// Persisted Interface Theme choice, in the shared `settings.toml`.
    interface_theme_config: interface_theme::InterfaceThemeConfig,
    /// The discovered CJK fallback face, cached while Chinese is active.
    cjk_fallback: CjkFallback,
    /// Why the last capture was refused, shown beside its cell.
    capture_notice: Option<(BindingTarget, Notice)>,
    /// Why the last hotkey capture was refused, shown beside its row.
    hotkey_notice: Option<(HotkeyCommand, Notice)>,
    /// Why the last Pad Pin change was refused, shown under that port.
    pin_notice: Option<(PadPort, Notice)>,
    /// Why the latest GUI setting commit was not saved, shown in the
    /// status line (ticket #435). `None` after a persisted or
    /// unchanged commit.
    settings_notice: Option<String>,
    /// Rewind bindings, depth, overlay and enablement, persisted in the
    /// shared settings file.
    rewind_config: RewindConfig,
    /// Why the last Rewind binding capture was refused, shown beside its row.
    rewind_notice: Option<(RewindCommand, BindingKind, Notice)>,
    /// Window Zoom choice, persisted in the shared settings file.
    zoom: ZoomConfig,
    /// Video Filter selection, persisted in the shared settings file.
    video_filter: VideoFilterConfig,
    /// A fixed Window Zoom was chosen or restored: resize the window to it
    /// at the end of this pass.
    pending_zoom_resize: bool,
    /// The windowed size to put back when a fullscreen excursion ends; it
    /// tracks the latest windowed size every pass so an OS-initiated entry is
    /// restored too.
    windowed_size: WindowedSize,
    /// Latched Turbo A/B state and the combined A/B resolver.
    turbo: TurboState,
    /// Momentary Playback Speed resolver (Pad Port A holds only); host
    /// presentation state, never persisted or saved.
    speed: SpeedState,
    /// Fractional carry converting dropped stepped samples at a modified
    /// speed into per-interval silence (see [`SilencePacing`]).
    silence_pacing: SilencePacing,
    /// The speed the last stepped batch ran at, so engaging a modified
    /// speed discards queued 1x audio exactly once at the transition.
    last_stepped_speed: PlaybackSpeed,
    /// Keys whose press reached the controller; a release only reaches it
    /// for one of these.
    held_keys: HeldKeys,
    /// The one gameplay input-freeze owner: Pause, Rewind Mode,
    /// blocking config windows, Home View and focus loss enter/leave
    /// through it, and the derived live/frozen state (plus any armed
    /// keyboard re-press and Home's pause ownership) lives there
    /// instead of in mirrored per-source flags.
    freeze: InputFreeze,
    /// Physical pads on the two controller ports; `None` when gilrs cannot
    /// initialize, which leaves keyboard input working.
    gamepads: Option<Gamepads>,
    /// Why the gamepad subsystem failed to open, shown in the input window so
    /// it is distinct from a working system with no pad connected.
    gamepad_error: Option<String>,
    /// The floating fullscreen menu bar's rect from the last pass, so a
    /// pointer resting on the revealed bar keeps it visible.
    menu_bar_rect: Option<egui::Rect>,
    /// Home View, open at startup (nothing is loaded yet) and whenever
    /// File > Home opened it since. While it is shown the frame area is
    /// the tile grid and a running machine is paused (see `ui`).
    home: Option<HomeState>,
    /// The last presented picture rect, cached by `show_frame`:
    /// input/stepping runs before `show_frame` in a pass, so the
    /// Zapper aim for this pass maps through last pass's rect (the
    /// same rect drawing used). `None` while Home View or nothing
    /// loaded is shown.
    displayed_frame_rect: Option<egui::Rect>,
    /// The geometry inputs the cached rect was presented under, and
    /// this pass's inputs: a mismatch means the cached rect is stale
    /// (resize/zoom/fullscreen/DPI) and resolves off-screen/no-fire
    /// until `show_frame` presents the new rect (see
    /// [`current_displayed_rect`]).
    displayed_frame_stamp: Option<FrameGeometryStamp>,
    geometry_stamp: Option<FrameGeometryStamp>,
    /// Whether this pass's pointer sits on a GUI surface above the
    /// root layer, refreshed at the top of `ui` so the one live gate
    /// aims off-screen/no-fire behind menus, popups, and windows.
    zapper_pointer_over_gui: bool,
    /// Port B gamepad Turbo engagements are suspended for the Zapper
    /// (snapshot kept, polls silent), to resume on Gamepad selection
    /// like a freeze rather than being cleared.
    zapper_gamepad_turbo_suspended: bool,
    /// A Zapper-to-Gamepad switch left suspended keyboard Hold
    /// engagements to reconcile once a pass has physical key state.
    pending_zapper_turbo_resume: bool,
    /// A preserving freeze ended and the Turbo module's suspended ports
    /// still await their snapshot resume (see `resume_pending_keys`).
    pending_turbo_resume: bool,
    /// Whether the primary mouse button is currently down, tracked
    /// from pointer events on every pass (frozen or not) so a Zapper
    /// trigger fires only on a fresh press, never on a hold or a
    /// drag-in.
    zapper_pointer_down: bool,
    /// This pass's pointer and focus snapshot, refreshed at the top
    /// of `ui` (and by `update_zapper_aim`), so a machine replacement
    /// outside the normal aim pass can reapply the current live aim
    /// instead of a stale or off-screen one.
    zapper_pointer: Option<egui::Pos2>,
    zapper_focused: bool,
    /// The cached Zapper cursor bitmap, minted per `pixels_per_point`
    /// and reused across frames at an unchanged scale (ADR 0064).
    zapper_cursor_cache: ZapperCursorCache,
    /// The shared placeholder tile image, created on first Home pass.
    home_placeholder: Option<TextureHandle>,
}

/// The wgpu configuration for startup, honoring the persisted Adapter
/// Selection in the shared `settings.toml` (ADR 0059): Automatic keeps
/// egui-wgpu's default adapter choice, an explicit selection installs
/// the native adapter selector before the device is created.
pub fn wgpu_configuration() -> eframe::egui_wgpu::WgpuConfiguration {
    adapter::wgpu_configuration(adapter::AdapterSelectionConfig::load().selection())
}

/// The current Unix time in seconds for a capture stamp, or `0`
/// before the epoch.
fn now_unix_seconds_or_zero() -> u64 {
    recent::now_unix_seconds().unwrap_or(0)
}

impl NesGuiApp {
    /// Build the app. No texture is created until the first ROM loads, and no
    /// audio device is opened until the first load succeeds.
    ///
    /// Startup I/O lives here only: every persisted config is loaded, the
    /// font and locale side effects applied, and the frame pipelines handed
    /// to the renderer. The app itself is assembled by
    /// [`Self::with_loaded`], so tests can build it from in-memory configs.
    pub fn new(cc: &eframe::CreationContext<'_>) -> Self {
        let (gamepads, gamepad_error) = match Gamepads::open() {
            Ok(gamepads) => (Some(gamepads), None),
            Err(error) => (None, Some(error)),
        };
        let font = FontConfig::load();
        font::apply(&cc.egui_ctx, font.base_size());
        // Loaded here and applied to the context once the app is
        // assembled (below); loading writes nothing (no resolved OS
        // value is frozen into a saved choice).
        let interface_theme_config = interface_theme::InterfaceThemeConfig::load();
        // The saved choice wins; on first run the OS locale decides and the
        // detected choice is saved once.
        let mut language_config = LanguageConfig::load();
        let language = language_config.resolve(sys_locale::get_locale().as_deref());
        rust_i18n::set_locale(language.tag());
        // The pipelines live in the renderer's callback resources: `paint`
        // cannot reach the renderer itself. A rejected pipeline leaves the
        // map without them, so every frame falls back to the plain image.
        if let Some(render_state) = &cc.wgpu_render_state
            && let Some(gpu) = FrameGpu::new(&render_state.device, render_state.target_format)
        {
            render_state.renderer.write().callback_resources.insert(gpu);
        }
        // The enumerated list and the Adapter in use now come from the
        // live render state; with none (headless construction) both
        // stay empty, and the GPU window shows only Automatic.
        // The pair is kept consistent: either both halves come from
        // a live render state, or both are absent. On web egui-wgpu
        // exposes no enumeration and its selector path is not used,
        // so the list is empty and nothing is recorded as in use —
        // keeping an in-use Adapter beside an empty list would
        // manufacture a restart note for Automatic.
        #[cfg(not(target_arch = "wasm32"))]
        let (adapters, adapter_in_use) = match &cc.wgpu_render_state {
            Some(render_state) => {
                let in_use = AdapterIdentity::from_info(&render_state.adapter.get_info());
                // `RenderState` exposes no surface here, so surface
                // compatibility cannot be probed for the enumerated
                // Adapters. The one Adapter in use is proven
                // presentable (its device was created for the window
                // surface) and is the only one marked so; the flag's
                // only use here is resolving Automatic for the
                // restart-required note, where treating the rest as
                // unproven avoids claiming Automatic would move to
                // an Adapter it cannot present on. The next launch
                // re-derives true compatibility in the selector.
                let adapters = render_state
                    .available_adapters
                    .iter()
                    .map(|adapter| {
                        let identity = AdapterIdentity::from_info(&adapter.get_info());
                        EnumeratedAdapter {
                            surface_compatible: identity == in_use,
                            identity,
                        }
                    })
                    .collect();
                (adapters, Some(in_use))
            }
            None => (Vec::new(), None),
        };
        #[cfg(target_arch = "wasm32")]
        let (adapters, adapter_in_use): (Vec<EnumeratedAdapter>, Option<AdapterIdentity>) =
            (Vec::new(), None);
        let mut app = Self::with_loaded(LoadedConfigs {
            home_library: HomeLibrary::load(),
            input: InputConfig::load(),
            hotkeys: HotkeysConfig::load(),
            audio_config: AudioConfig::load(),
            palette: PaletteState::load(),
            font,
            language,
            language_config,
            interface_theme_config,
            rewind_config: RewindConfig::load(),
            zoom: ZoomConfig::load(),
            video_filter: VideoFilterConfig::load(),
            adapter_selection: AdapterSelectionConfig::load(),
            adapters,
            adapter_in_use,
            gamepads,
            gamepad_error,
        });
        // Startup-only application of the persisted Interface Theme,
        // from the config the app now carries.
        interface_theme::apply_to_context(&cc.egui_ctx, app.interface_theme_config.choice());
        // Restore the saved family (the only way to know whether it is still
        // installed) and install the CJK fallback when Chinese is active.
        app.sync_preview_font(&cc.egui_ctx);
        app
    }

    /// Assemble the app from already-loaded startup state. No filesystem,
    /// locale, font-service, or GPU access happens here; the only derived
    /// value is whether a fixed Window Zoom was restored.
    fn with_loaded(loaded: LoadedConfigs) -> Self {
        let LoadedConfigs {
            home_library,
            input,
            hotkeys,
            audio_config,
            palette,
            font,
            language,
            language_config,
            interface_theme_config,
            rewind_config,
            zoom,
            video_filter,
            adapter_selection,
            adapters,
            adapter_in_use,
            gamepads,
            gamepad_error,
        } = loaded;
        let pending_zoom_resize = zoom.zoom().fixed().is_some();
        let turbo_modes = [input.turbo_mode(PadPort::A), input.turbo_mode(PadPort::B)];
        Self {
            load: LoadState::empty(),
            home_library,
            home_tiles: None,
            leaving: LeavingCaptureOwner::new(),
            home_thumb_cache: HashMap::new(),
            audio: GuiAudio::new(),
            pacer: FramePacer::new(Instant::now()),
            idle: IdleGuard::new(SystemInhibitor),
            input,
            hotkeys,
            config: ConfigWindowState::default(),
            audio_config,
            audio_window_open: false,
            gpu_window_open: false,
            adapter_selection,
            adapters,
            adapter_in_use,
            monitor: ApuMonitor::new(),
            palette,
            attribution: AttributionDialog::default(),
            font,
            font_window: FontWindow::default(),
            system_fonts: None,
            font_filter: String::new(),
            applied_family: None,
            applied_cjk: false,
            language,
            language_config,
            interface_theme_config,
            cjk_fallback: CjkFallback::NotLookedUp,
            capture_notice: None,
            hotkey_notice: None,
            pin_notice: None,
            settings_notice: None,
            rewind_config,
            rewind_notice: None,
            zoom,
            video_filter,
            pending_zoom_resize,
            windowed_size: WindowedSize::default(),
            turbo: TurboState::new(turbo_modes),
            speed: SpeedState::default(),
            silence_pacing: SilencePacing::default(),
            last_stepped_speed: PlaybackSpeed::Normal,
            held_keys: HeldKeys::default(),
            freeze: InputFreeze::default(),
            gamepads,
            gamepad_error,
            menu_bar_rect: None,
            home: Some(HomeState::new()),
            displayed_frame_rect: None,
            displayed_frame_stamp: None,
            geometry_stamp: None,
            zapper_pointer_over_gui: false,
            zapper_gamepad_turbo_suspended: false,
            pending_zapper_turbo_resume: false,
            pending_turbo_resume: false,
            zapper_pointer_down: false,
            zapper_pointer: None,
            zapper_focused: false,
            zapper_cursor_cache: ZapperCursorCache::default(),
            home_placeholder: None,
        }
    }

    /// Hold the OS idle assertion exactly while gameplay runs: a machine is
    /// stepping frames, no config window, Rewind Mode or user Pause stops
    /// it, and the window is not minimized. Both `ui` and `logic` call this: eframe runs
    /// no `ui` pass while minimized, so `logic` is the only place a minimize
    /// can release the assertion, and `ui` is the only place a halt (which
    /// requests no further pass) can.
    fn sync_idle_inhibition(&mut self, frame: &eframe::Frame) {
        let minimized = frame
            .winit_window()
            .and_then(|window| window.is_minimized())
            .unwrap_or(false);
        self.idle.sync(should_inhibit(
            self.load.wants_repaint(),
            self.config.is_open(),
            self.load.rewind_active(),
            minimized,
            self.load.is_paused(),
        ));
    }

    /// The cached system font database, scanned on first use.
    fn system_fonts(&mut self) -> &font::SystemFonts {
        self.system_fonts
            .get_or_insert_with(font::SystemFonts::load)
    }

    /// Install the previewed family when it changed since the last pass.
    ///
    /// The comparison borrows the preview, so an unchanged pass allocates
    /// nothing; only a change copies the family name.
    fn sync_preview_font(&mut self, ctx: &egui::Context) {
        let family = self.font_window.preview_family(self.font.family());
        let cjk = self.language.needs_cjk_fallback();
        if self.applied_cjk == cjk
            && self
                .applied_family
                .as_ref()
                .is_some_and(|applied| applied.as_deref() == family)
        {
            return;
        }
        let family = family.map(str::to_owned);
        self.install_font(ctx, family.as_deref());
    }

    /// The CJK fallback face, discovered once while Chinese is active and
    /// cached. A system without a CJK font logs a warning and renders tofu:
    /// no font is bundled with the GUI.
    fn cjk_fallback(&mut self) -> Option<font::LoadedFace> {
        if let CjkFallback::Face(face) = &self.cjk_fallback {
            return Some(face.clone());
        }
        if matches!(&self.cjk_fallback, CjkFallback::NoneInstalled) {
            return None;
        }
        let discovered = self.system_fonts().cjk_fallback();
        self.cjk_fallback = match &discovered {
            Some(face) => CjkFallback::Face(face.clone()),
            None => {
                log::warn!("no CJK-capable system font found; Chinese text may not render");
                CjkFallback::NoneInstalled
            }
        };
        discovered
    }

    /// Install one family into egui, with the CJK fallback behind it while
    /// Chinese is active. A family that is no longer installed resolves to no
    /// face, which silently installs the built-in font; the saved name is
    /// kept by [`FontConfig`] regardless.
    fn install_font(&mut self, ctx: &egui::Context, family: Option<&str>) {
        let face = family.and_then(|name| self.system_fonts().face(name));
        let cjk = if self.language.needs_cjk_fallback() {
            self.cjk_fallback()
        } else {
            None
        };
        ctx.set_fonts(font::definitions(face, cjk));
        self.applied_family = Some(family.map(str::to_owned));
        self.applied_cjk = self.language.needs_cjk_fallback();
        // `set_fonts` takes effect on the next pass.
        ctx.request_repaint();
    }

    /// Record one GUI setting commit's outcome in the status line
    /// (ticket #435): a persisted or unchanged commit clears any
    /// earlier notice; an applied-only commit (the save was refused,
    /// e.g. an unparseable settings file left untouched) stays visible
    /// with its reason, while the value keeps applying this session.
    /// A rejected commit's reason is shown too — except sample-rate
    /// and stereo rejections, which the audio status already explains
    /// and whose callers clear this notice instead.
    fn note_commit(&mut self, outcome: CommitOutcome) {
        match outcome {
            CommitOutcome::Persisted | CommitOutcome::Unchanged => {
                self.settings_notice = None;
            }
            CommitOutcome::AppliedOnly(reason) => {
                self.settings_notice =
                    Some(t!("status.setting_not_saved", error = reason).into_owned());
            }
            CommitOutcome::Rejected(reason) => {
                self.settings_notice = Some(reason);
            }
        }
    }

    /// Switch language live: update the runtime locale, persist the tag and
    /// reinstall the fonts so a CJK fallback appears or disappears now.
    fn set_language(&mut self, ctx: &egui::Context, language: Language) {
        if self.language == language {
            return;
        }
        self.language = language;
        rust_i18n::set_locale(language.tag());
        let outcome = self.language_config.set(language);
        self.note_commit(outcome);
        // The CJK need changed, so the preview sync reinstalls the definitions
        // even when the family did not.
        self.sync_preview_font(ctx);
    }

    /// Switch Interface Theme live: persist the pick and apply it to
    /// the running app (no restart, no pause to emulation). There is
    /// deliberately no early return for the already-current choice:
    /// an explicit System pick when nothing was previously saved
    /// must still persist an explicit `"system"` value.
    fn set_interface_theme_preference(
        &mut self,
        ctx: &egui::Context,
        choice: egui::ThemePreference,
    ) {
        // A refused save (ADR 0062's malformed-file exception) still
        // applies session-only; the outcome is reported in the status
        // line, not discarded.
        let outcome = self.interface_theme_config.set(choice);
        self.note_commit(outcome);
        interface_theme::apply_to_context(ctx, choice);
    }

    /// The side-effects a fresh machine needs, shared by a ROM load and
    /// a switching save-state load (the one place a switched load differs
    /// is what the caller adds around this: Recent ROMs, plus the
    /// texture/session identity the session seam already swapped in):
    /// a rate-change failure from the previous game no longer explains
    /// the status line, the Rewind Buffer starts at the configured
    /// depth, the stream is opened (or kept, if already open) at the
    /// configured APU Sample Rate with the configured stereo settings,
    /// the APU Monitor tap is fresh, and the new machine starts with
    /// the active palette.
    fn apply_fresh_machine_side_effects(&mut self, sample_rate: u32) {
        self.audio.clear_rate_error();
        self.load
            .set_rewind_depth(self.rewind_config.depth_seconds());
        // The stereo settings decide both the device config and the
        // width the fresh stream starts with; the machine gets the core
        // stereo switch after construction.
        let mode = self.audio_config.playback_mode();
        self.audio
            .set_stereo_width(self.audio_config.effective_width());
        self.audio
            .ensure_open(sample_rate, || open_cpal_audio(mode, sample_rate));
        self.load
            .set_stereo_mix(self.audio_config.stereo_mix_enabled());
        // A fresh machine builds with a fresh monitor tap.
        self.monitor.clear_history();
        // The new machine starts with the active palette, so a choice
        // made before the load carries over.
        apply_active_palette(&mut self.load, &self.palette);
        // The Zapper connection is host state, not machine state: a
        // fresh machine starts disconnected until re-applied here.
        self.apply_port2_device();
    }

    fn load_rom(&mut self, ctx: &egui::Context, input: LoadInput) {
        let loaded = matches!(&input, LoadInput::Chosen { rom: Ok(_), .. });
        // A fresh load of another ROM replaces the current game:
        // the leaving-capture owner prepares the outgoing capture
        // before the attempt (a same-ROM reload, under any spelling,
        // prepares nothing), and it is committed only after the
        // replacement lands — a failed or cancelled load captures
        // nothing. The capture is log-only on failure and never
        // blocks the load (issue #408).
        let incoming_path = match &input {
            LoadInput::Chosen { rom_path, .. } => rom_path.as_deref(),
            LoadInput::Cancelled => None,
        };
        let mut pending = self.leaving.prepare_for_fresh_load(
            LeavingReason::FreshLoadOtherRom,
            &self.load,
            incoming_path,
            &self.home_library,
            now_unix_seconds_or_zero(),
        );
        let sample_rate = self.audio_config.sample_rate();
        let previous = std::mem::replace(&mut self.load, LoadState::empty());
        self.load = previous.with_load_input(input, sample_rate, || {
            ctx.load_texture(
                "nes_frame",
                ColorImage::filled([FRAME_WIDTH, FRAME_HEIGHT], Color32::BLACK),
                TextureOptions::NEAREST,
            )
        });
        // A failed load never opens or feeds a device; a successful one opens
        // the stream once and keeps it across later reloads and halts, and
        // leaves Home View (a load shows the game, never the grid). The
        // fresh machine is unpaused, and the load terminally clears any
        // input freeze the replaced machine was under.
        if loaded {
            // The replacement landed: the prepared outgoing capture
            // may be written now.
            if let Some(prepared) = pending.take() {
                self.leaving.commit(prepared, &self.home_library);
            }
            self.home = None;
            if self.freeze.contains(FreezeSource::Rewind) {
                end_rewind_session(&mut self.load, &mut self.audio, &mut self.pacer);
            }
            self.freeze.clear_terminal();
            self.apply_fresh_machine_side_effects(sample_rate);
            // A load is a fresh start: the machine is replaced, so a Turbo
            // release edge has no one to reach and the whole resolver resets.
            // The pacing gap since the last frame is not replayed either.
            self.turbo = TurboState::new([
                self.input.turbo_mode(PadPort::A),
                self.input.turbo_mode(PadPort::B),
            ]);
            self.clear_speed();
            self.held_keys = HeldKeys::default();
            self.pacer = FramePacer::new(Instant::now());
        } else if let Some(prepared) = pending.take() {
            // The replacement never landed: the prepared capture is
            // discarded and the previous artifacts stand.
            prepared.discard();
        }
    }

    /// Load `path` and keep the recent list honest: a successful load moves
    /// it to the front, a failed one drops it.
    /// Load the ROM at `path` (the File-menu seam): a failed load
    /// drops the path from Recent ROMs.
    fn load_path(&mut self, ctx: &egui::Context, path: &Path) -> bool {
        self.load_path_inner(ctx, path, true)
    }

    /// Load the ROM at `path` from a Home tile: a failed load keeps
    /// the tile listed (the missing file may return; removal is the
    /// user's explicit Remove button). The two surfaces intentionally
    /// differ here: File > Recent ROMs drops a path it cannot load,
    /// Home View keeps its tiles until removed.
    fn load_path_from_home(&mut self, ctx: &egui::Context, path: &Path) -> bool {
        self.load_path_inner(ctx, path, false)
    }

    fn load_path_inner(
        &mut self,
        ctx: &egui::Context,
        path: &Path,
        remove_on_failure: bool,
    ) -> bool {
        let rom = load_ines_file(path);
        let loaded = rom.is_ok();
        let input = LoadInput::Chosen {
            file_name: rom_display_name(path),
            rom_path: Some(path.to_path_buf()),
            rom,
        };
        self.load_rom(ctx, input);
        if loaded {
            self.record_and_evict(path);
        } else if remove_on_failure {
            // File > Recent ROMs: a failed load drops the entry
            // through the library cascade (its sidecars go too).
            self.remove_and_evict(path);
        }
        loaded
    }

    /// Evict the cached Home textures for entries the Home Library
    /// reports changed (removed holes, cleared, or evicted past
    /// the cap): their sidecars are already deleted, and a stale
    /// cached texture would resurrect the deleted thumbnail.
    fn evict_home_thumbnails(&mut self, entries: &[PathBuf]) {
        for entry in entries {
            self.home_thumb_cache.remove(entry);
        }
        // The cached descriptors name the changed entries (and
        // may carry their deleted thumbnail bytes): rebuild next
        // Home frame from the library.
        self.home_tiles = None;
    }

    /// Record a loaded ROM through the Home Library and evict the
    /// textures (and cached descriptors) of any entry its MRU cap
    /// evicted, whose sidecars the library cascade-deleted.
    fn record_and_evict(&mut self, path: &Path) {
        let evicted = self.home_library.record(path);
        self.evict_home_thumbnails(&evicted);
    }

    /// Remove a Recent ROMs entry through the Home Library cascade
    /// and evict its cached texture/descriptors.
    fn remove_and_evict(&mut self, path: &Path) {
        let removed = self.home_library.remove(path);
        self.evict_home_thumbnails(&removed);
    }

    /// Continue `entry_path`'s Auto Save: restore the captured
    /// machine state in place when it belongs to the loaded ROM,
    /// otherwise by switching to the stored ROM, through the same
    /// session seam a manual save-state load uses. Before any
    /// restore the slot is validated — it parses, the ROM file it
    /// names still exists, and its current contents still hash to
    /// the capture-time hash — because the in-place seam never
    /// consults the stored path. Every refusal puts the load
    /// failure on the status line and changes nothing: Home View
    /// stays open, nothing is recorded, and no fresh load is
    /// silently substituted. A success behaves like a save-state
    /// load (Home closes, Pause clears) plus recording the ROM as
    /// most-recently loaded on both branches.
    fn continue_autosave(&mut self, ctx: &egui::Context, entry_path: &Path) -> bool {
        let Some(save) = self.home_library.read_autosave(entry_path) else {
            self.load
                .fail_state_load("auto save is missing or corrupt".to_owned());
            return false;
        };
        let rom_path = PathBuf::from(&save.rom_path);
        let ines = match load_ines_file(&rom_path) {
            Ok(ines) => ines,
            Err(error) => {
                self.load.fail_state_load(error);
                return false;
            }
        };
        if let Err(error) = peek_snapshot_header(&save.snapshot_text()) {
            self.load.fail_state_load(error.to_string());
            return false;
        }
        if sha256_hex(&rom_sha256(&ines)) != save.rom_sha256 {
            self.load.fail_state_load(format!(
                "{} changed since the auto save was captured",
                rom_path.display()
            ));
            return false;
        }
        let Some(target) = self.home_library.autosave_path(entry_path) else {
            self.load
                .fail_state_load("auto save is missing or corrupt".to_owned());
            return false;
        };
        let sample_rate = self.audio_config.sample_rate();
        // Continuing into another ROM is a switching load: the
        // outgoing capture is prepared before the transition and
        // committed only when the switch lands, exactly like a
        // manual save-state load. An in-place Continue discards it,
        // so the slot being continued is never overwritten.
        let mut pending = self.leaving.prepare_for_switching_load(
            LeavingReason::SwitchingStateLoad,
            &self.load,
            &self.home_library,
            now_unix_seconds_or_zero(),
        );
        let outcome = self.load.load_state_from(&target, sample_rate, || {
            ctx.load_texture(
                "nes_frame",
                ColorImage::filled([FRAME_WIDTH, FRAME_HEIGHT], Color32::BLACK),
                TextureOptions::NEAREST,
            )
        });
        match outcome {
            StateLoadOutcome::LoadedSwitched(_switched_path) => {
                if let Some(prepared) = pending.take() {
                    self.leaving.commit(prepared, &self.home_library);
                }
                self.apply_fresh_machine_side_effects(sample_rate);
                // Record the clicked entry, not the envelope's
                // stored (canonical) path: the entry carries the
                // spelling its Auto Save slot is keyed by, and
                // recording the canonical spelling would leave the
                // clicked entry behind and create a duplicate whose
                // slot lookup misses. The switched path names the
                // same file by identity (`recent::same_path`).
                self.record_and_evict(entry_path);
            }
            StateLoadOutcome::LoadedInPlace => {
                if let Some(prepared) = pending.take() {
                    prepared.discard();
                }
                // As above: restamp the clicked entry in place.
                self.record_and_evict(entry_path);
            }
            StateLoadOutcome::Inert | StateLoadOutcome::Refused => {
                if let Some(prepared) = pending.take() {
                    prepared.discard();
                }
                return false;
            }
        }
        // A successful Continue leaves Home View and clears Pause
        // exactly like a save-state load.
        self.finish_successful_state_load();
        true
    }

    /// Load the save state at `target` through the session seam. The
    /// session verifies the restore (in place, or on a temporary machine
    /// built from the envelope's stored ROM path) before anything here
    /// is touched. On success the app layer resets exactly what a ROM
    /// load resets (Turbo resolver, held keys, queued audio, monitor
    /// history); the session has already cleared halt, Pause and the
    /// Rewind Buffer. A switching load additionally behaves like a ROM
    /// load: Recent ROMs, the configured-depth Rewind Buffer, the live
    /// stream at the configured APU Sample Rate, the stereo settings
    /// and the active palette all apply to the new machine. A user
    /// Pause cleared by a successful load ends terminally at the load
    /// (see [`Self::finish_successful_state_load`]), exactly like a ROM
    /// load; a refused load leaves Pause (and everything else) untouched.
    fn load_state(&mut self, ctx: &egui::Context, target: &Path) {
        let sample_rate = self.audio_config.sample_rate();
        // A switching load replaces the current game, so its outgoing
        // capture is taken before the transition — but committed only
        // when the switch lands: an in-place load (same ROM) and a
        // refused one capture nothing (issue #408).
        let mut pending = self.leaving.prepare_for_switching_load(
            LeavingReason::SwitchingStateLoad,
            &self.load,
            &self.home_library,
            now_unix_seconds_or_zero(),
        );
        let outcome = self.load.load_state_from(target, sample_rate, || {
            ctx.load_texture(
                "nes_frame",
                ColorImage::filled([FRAME_WIDTH, FRAME_HEIGHT], Color32::BLACK),
                TextureOptions::NEAREST,
            )
        });
        match outcome {
            StateLoadOutcome::LoadedSwitched(rom_path) => {
                if let Some(prepared) = pending.take() {
                    self.leaving.commit(prepared, &self.home_library);
                }
                // Exactly the ROM-load side-effects for the fresh
                // machine, plus Recent ROMs (the session seam already
                // swapped in the stored ROM's identity and texture).
                self.apply_fresh_machine_side_effects(sample_rate);
                self.record_and_evict(&rom_path);
            }
            StateLoadOutcome::LoadedInPlace => {
                if let Some(prepared) = pending.take() {
                    prepared.discard();
                }
            }
            StateLoadOutcome::Inert | StateLoadOutcome::Refused => {
                if let Some(prepared) = pending.take() {
                    prepared.discard();
                }
                return;
            }
        }
        // A successful load leaves Home View, exactly like a ROM load.
        self.finish_successful_state_load();
    }

    /// The shared finish for a successful save-state load (Continue
    /// and File > Load State alike): leave Home View, reset the
    /// Turbo resolver, any momentary Playback Speed, and held keys,
    /// discard queued audio and monitor history, and restart the
    /// frame pacer so the load pause is not replayed as a catch-up
    /// burst.
    fn finish_successful_state_load(&mut self) {
        self.home = None;
        // A successful replacement is a terminal clear: a Rewind
        // session's mute ends with the old machine, and no suspended
        // hold or pending re-press survives into the new one.
        if self.freeze.contains(FreezeSource::Rewind) {
            end_rewind_session(&mut self.load, &mut self.audio, &mut self.pacer);
        }
        self.freeze.clear_terminal();
        self.turbo = TurboState::new([
            self.input.turbo_mode(PadPort::A),
            self.input.turbo_mode(PadPort::B),
        ]);
        // A snapshot load keeps whatever connection the saved machine
        // had; the persisted Port 2 device is authoritative, so
        // re-apply it (idempotent) over the loaded state.
        self.apply_port2_device();
        self.clear_speed();
        self.held_keys = HeldKeys::default();
        self.audio.discard();
        self.monitor.clear_history();
        self.pacer = FramePacer::new(Instant::now());
    }

    /// Save the running machine's state to the user-chosen `target`
    /// through the session seam. A refused save changes nothing.
    /// Manual saves record nothing and capture no thumbnail: the
    /// Recent Save States registry is deleted (#412), and File >
    /// Save State / Load State work on user files only.
    fn save_state(&mut self, target: &Path) {
        self.load.save_state_to(target);
    }

    /// The one Save State action behind File > Save State and the
    /// SaveState hotkey: the save dialog seeded from the loaded ROM,
    /// then [`Self::save_state`]. Inert exactly when the menu item is
    /// disabled; a cancelled dialog changes nothing. A running machine
    /// whose ROM path cannot seed the dialog is a reported save
    /// failure on the status line, never a silent no-op.
    fn request_save_state(&mut self) {
        if !self.load.can_save_state() {
            return;
        }
        match self.load.save_dialog_seed_or_error() {
            Ok((dir, file_name)) => {
                let picked = rfd::FileDialog::new()
                    .set_directory(dir)
                    .set_file_name(file_name)
                    .add_filter("NES Save State", &["state"])
                    .save_file();
                if let Some(path) = picked {
                    self.save_state(&path);
                }
            }
            Err(error) => self.load.fail_state_save(error),
        }
    }

    /// The one Open-ROM action behind File > Open and the OpenRom
    /// hotkey: the native ROM picker, then the File-menu load seam.
    /// A cancelled picker goes through the cancelled-load seam, so it
    /// changes nothing.
    fn request_open_rom(&mut self, ctx: &egui::Context) {
        let picked = rfd::FileDialog::new()
            .add_filter("NES ROM", &["nes"])
            .pick_file();
        match picked {
            Some(path) => {
                self.load_path(ctx, &path);
            }
            None => self.load_rom(ctx, LoadInput::Cancelled),
        }
    }

    /// The one Load State action behind File > Load State and the
    /// LoadState hotkey: the pick-file dialog, then [`Self::load_state`].
    /// Inert exactly when the menu item is disabled; cancelling changes
    /// nothing. A successful load clears a user Pause like a ROM
    /// load does (see [`Self::load_state`]); a failed one leaves Pause
    /// untouched.
    fn request_load_state(&mut self, ctx: &egui::Context) {
        if !self.load.can_load_state() {
            return;
        }
        let mut dialog = rfd::FileDialog::new().add_filter("NES Save State", &["state"]);
        if let Some(dir) = self.load.rom_directory() {
            dialog = dialog.set_directory(dir);
        }
        if let Some(path) = dialog.pick_file() {
            self.load_state(ctx, &path);
        }
    }

    /// Feed normal A/B edges to the Turbo resolver; queue every other edge to
    /// forward unchanged.
    fn feed_edges(
        &mut self,
        edges: impl IntoIterator<Item = PadEdge>,
        immediate: &mut Vec<PadEdge>,
    ) {
        for edge in edges {
            // While the Zapper owns Port 2, a Port B press never reaches
            // the resolver or the machine, from the keyboard, a pad, or
            // a resume drain. Releases pass through and clear state.
            if let PadEdge::Press(port, _) = edge
                && self.suppresses_port2(port)
            {
                continue;
            }
            match edge {
                PadEdge::Press(port, button) if turbo_index(button).is_some() => {
                    self.turbo.press(port, button);
                }
                PadEdge::Release(port, button) if turbo_index(button).is_some() => {
                    self.turbo.release(port, button);
                }
                other => immediate.push(other),
            }
        }
    }

    /// The formatted shortcut hint for `command`, if it is bound.
    fn shortcut_hint(&self, command: HotkeyCommand, is_mac: bool) -> Option<String> {
        self.hotkeys
            .binding(command)
            .map(|hotkey| hotkey.format(is_mac))
    }

    /// Apply the APU Sample Rate choice. With nothing loaded it is recorded for
    /// the next load; with a game running it is applied live as one transaction,
    /// keeping the machine's progress and Rewind Buffer and reverting on any
    /// failure (see [`apply_sample_rate_setting`]).
    fn set_sample_rate(&mut self, sample_rate: u32) {
        self.set_sample_rate_with(sample_rate, open_cpal_audio);
    }

    /// [`Self::set_sample_rate`] with the stream opener injected, so
    /// headless tests can drive the live swap with a fake sink instead
    /// of a real audio device.
    fn set_sample_rate_with(
        &mut self,
        sample_rate: u32,
        open: impl FnOnce(audio::PlaybackMode, u32) -> Result<nes_audio::AudioOutput, String>,
    ) {
        let outcome = apply_sample_rate_setting(
            &mut self.load,
            &mut self.audio,
            &mut self.audio_config,
            &self.palette,
            sample_rate,
            open,
            |machine, snapshot| {
                load_state_json(machine, snapshot).map_err(|error| error.to_string())
            },
        );
        match outcome {
            // A rejected swap kept the old rate and stream; the audio
            // status line already carries the reason.
            CommitOutcome::Rejected(_) => {
                self.settings_notice = None;
            }
            outcome => {
                self.note_commit(outcome);
                // A successful swap replaced the machine from a snapshot,
                // which carries no host Zapper state: reapply the
                // persisted Port 2 device and the current live aim.
                self.apply_port2_device();
            }
        }
    }

    /// Choose the one audio strategy. The Stereo Widener and the Stereo
    /// APU Mix are alternatives of a single choice, so choosing either
    /// turns the other off and reopens the stream for the target's mode;
    /// only a successful swap is persisted, and the core's Stereo APU
    /// Mix switch follows the settled choice. A failed reopen restores
    /// the previous strategy whole and leaves the device reason in the
    /// status line.
    fn set_stereo_effect(&mut self, effect: StereoEffect) {
        let sample_rate = self.audio_config.sample_rate();
        match apply_stereo_strategy(&mut self.audio, &mut self.audio_config, effect, |mode| {
            open_cpal_audio(mode, sample_rate)
        }) {
            // A failed reopen restored the previous strategy; the audio
            // status line already carries the reason.
            CommitOutcome::Rejected(_) => {
                self.settings_notice = None;
            }
            outcome => {
                self.note_commit(outcome);
                self.load
                    .set_stereo_mix(self.audio_config.stereo_mix_enabled());
            }
        }
    }

    /// Toggle Control > Mute. The menu item and the Mute hotkey share it.
    fn toggle_mute(&mut self) {
        self.audio.set_muted(!self.audio.is_muted());
    }

    /// The first modal Rewind key pressed this pass, while Rewind Mode owns
    /// input. OS key repeats are ignored: a hold is driven by the repeat clock.
    fn rewind_key_command(&self, ui: &Ui) -> Option<RewindCommand> {
        ui.input(|state| {
            state.events.iter().find_map(|event| match event {
                egui::Event::Key {
                    key,
                    pressed: true,
                    repeat: false,
                    ..
                } => self.rewind_config.key_owner(*key),
                _ => None,
            })
        })
    }

    /// Whether the modal Rewind key is physically held, for hold-scrub.
    fn rewind_key_held(&self, ui: &Ui) -> bool {
        let Some(key) = self.rewind_config.key_binding(RewindCommand::Rewind) else {
            return false;
        };
        ui.input(|state| state.key_down(key))
    }

    /// Drain one keyboard bundle into this pass's immediate edges: normal
    /// edges feed the resolver and Turbo edges apply in order. Every site
    /// that settles held keys outside normal play (Rewind entry and exit,
    /// a config opening, focus loss) drains through here so the sequence
    /// cannot drift between them.
    fn drain_key_input(&mut self, input: KeyInput, immediate: &mut Vec<PadEdge>) {
        self.feed_edges(input.edges, immediate);
        for edge in input.turbo {
            self.apply_turbo_edge(edge);
        }
        self.apply_speed_edges(input.speed);
    }

    /// Enter Rewind Mode: keep every Turbo latch but re-resolve it on exit,
    /// suspend keyboard and gamepad holds, release every controller button
    /// and mute the sink. Controller input is suppressed while the mode is
    /// active.
    fn begin_rewind(&mut self) {
        if self.freeze.enter(FreezeSource::Rewind) != EnterOutcome::Entered {
            return;
        }
        self.suspend_input_for_freeze();
        self.load.release_rewind_hold();
        self.audio.set_rewind_muted(true);
    }

    /// The input half of entering a preserving freeze (Rewind Mode or a
    /// user Pause): suspend keyboard holds (their releases drain through
    /// the resolver), suspend the Turbo module without dropping any
    /// driver, and release every controller button on the machine. The
    /// gamepad adapter needs no snapshot call: it keeps reporting raw
    /// trigger transitions and its `down` state feeds the resume
    /// snapshot. Session deltas (the rewind mute, the Pause snapshot)
    /// stay with the callers.
    fn suspend_input_for_freeze(&mut self) {
        let mut immediate = Vec::new();
        // `HeldKeys::suspend` never returns Turbo edges (its suspended
        // Turbo keys stay in the Turbo module's preserved source sets
        // until resume), but the drain is the same one every other site
        // uses.
        let releases = self.held_keys.suspend(&self.input);
        self.drain_key_input(releases, &mut immediate);
        self.turbo.suspend();
        // Playback Speed is not preserved across a freeze: it clears at
        // entry (and again at exit), so a still-held trigger never
        // re-engages until released and pressed again.
        self.clear_speed();
        self.load.forward_pad_edges(immediate);
        self.load.forward_pad_edges(all_pad_releases());
        self.aim_zapper_offscreen();
    }

    /// Apply one raw Turbo source edge from either device (gamepad poll
    /// or keyboard routing) in normal play: the Turbo module classifies
    /// it (Latch toggle, Hold join/leave) and ignores it while its port
    /// is suspended. Keyboard and gamepad sources for one slot sit in
    /// the same held-source set, so the slot stays engaged until every
    /// source lets go.
    fn apply_turbo_edge(&mut self, edge: TurboSourceEdge) {
        // While the Zapper owns Port 2, Port B Turbo sources are
        // dropped outright (the module also has the port suspended):
        // a source let go meanwhile is reconciled out of the preserved
        // set by the switch-back snapshot, never by a stray edge.
        if self.suppresses_port2(edge.port) {
            return;
        }
        self.turbo.apply_source_edge(edge);
    }

    /// Clear Playback Speed at a halt: unlike a preserving freeze the
    /// halted machine never resumes the hold, so forget the device
    /// engagements too — a trigger or key still held when the halt
    /// clears (a reset or a load) must not engage until it is released
    /// and pressed again.
    fn clear_speed_on_halt(&mut self) {
        self.clear_speed();
    }

    /// Clear Playback Speed everywhere it is held: the resolver, the
    /// keyboard engagements (forgotten, so a key still physically down
    /// stays dead until released and pressed again; its later release
    /// emits no Disengage that could cancel a pad engagement), the
    /// gamepad engagements, and the silence pacing of the last stepped
    /// batch. The one clear every suspension site shares (ROM and
    /// save-state load, freeze entry and exit, config open and close,
    /// focus loss, pad loss, halt), so no source can strand a count.
    fn clear_speed(&mut self) {
        let _ = self.held_keys.forget_speed();
        if let Some(gamepads) = &mut self.gamepads {
            gamepads.clear_speed_engagement();
        }
        self.speed.clear();
        self.silence_pacing.reset();
        self.last_stepped_speed = PlaybackSpeed::Normal;
    }

    /// Apply Playback Speed edges in normal play. A pad loss
    /// ([`SpeedEdge::Cancel`]) clears speed at the one central clear, so
    /// the keyboard holds it was cancelling cannot strand counts that a
    /// later release would spend against a re-engaged speed.
    fn apply_speed_edges(&mut self, edges: impl IntoIterator<Item = SpeedEdge>) {
        for edge in edges {
            match edge {
                SpeedEdge::Cancel => self.clear_speed(),
                other => self.speed.apply(other),
            }
        }
    }

    /// The texture for a Home tile: the entry's stored thumbnail
    /// (the Home Library descriptor's RGBA snapshot) decoded once
    /// for this Home session, or the shared placeholder when none
    /// exists. Keyed the same way for ROM and save paths; they
    /// live in one cache, evicted by entry identity.
    fn home_thumb_texture(
        &mut self,
        ui: &Ui,
        rom_path: &Path,
        thumbnail: Option<&[u8]>,
    ) -> TextureHandle {
        if let Some(texture) = self.home_thumb_cache.get(rom_path) {
            return texture.clone();
        }
        let texture = match thumbnail {
            Some(rgba) => ui.ctx().load_texture(
                format!("home_thumb_{}", thumbnails::thumb_file_name(rom_path)),
                ColorImage::from_rgba_unmultiplied([FRAME_WIDTH, FRAME_HEIGHT], rgba),
                TextureOptions::NEAREST,
            ),
            None => self.home_placeholder_texture(ui),
        };
        self.home_thumb_cache
            .insert(rom_path.to_path_buf(), texture.clone());
        texture
    }

    /// Step `due` frames at `speed`, Turbo-resolved per stepped frame.
    ///
    /// At a modified speed the stepped samples are dropped and the sink
    /// receives one stretch of silence per batch, sized by
    /// [`SilencePacing`] to the nominal interval the batch covered —
    /// never one frame of silence per stepped frame. Engaging a
    /// modified speed from 1x discards the queued 1x audio first, so no
    /// pre-engage backlog plays through the silence; releasing to 1x
    /// resumes normal sample pushes with no backlog to drain. At 4x only
    /// the last stepped frame of the batch is presented; Rewind capture
    /// stays per emulated frame.
    fn step_frames(&mut self, due: u32, speed: PlaybackSpeed) {
        if speed != self.last_stepped_speed {
            if speed.is_modified() && !self.last_stepped_speed.is_modified() {
                self.audio.discard();
            }
            self.silence_pacing.reset();
            self.last_stepped_speed = speed;
        }
        let mut dropped_len = 0;
        for index in 0..due {
            // Belt and braces with the edge guards: while the Zapper
            // owns Port 2 its Turbo slots are preserved but not
            // stepped (phase frozen, no edges), exactly as a freeze
            // suspends them; the press filter covers any stray edge.
            let zapper = self.port2_is_zapper();
            self.load.forward_pad_edges(
                self.turbo
                    .step_frame_excluding(if zapper { Some(PadPort::B) } else { None })
                    .into_iter()
                    .filter(|edge| !zapper || !matches!(edge, PadEdge::Press(PadPort::B, _))),
            );
            let present = speed != PlaybackSpeed::Fast || index + 1 == due;
            dropped_len += self.load.step_frame_with_capture_at_speed(
                self.audio.output_mut(),
                &mut self.monitor,
                self.audio_config.gain(),
                self.rewind_config.enabled(),
                speed.is_modified(),
                present,
            );
        }
        if speed.is_modified() {
            let silence_len = self.silence_pacing.take(dropped_len, speed);
            self.load
                .push_speed_silence(self.audio.output_mut(), silence_len);
        }
        if self.load.is_halted() {
            let releases = self.turbo.clear_all();
            self.load.forward_pad_edges(releases);
            self.clear_speed_on_halt();
            // A halt is a terminal clear: no suspended hold, Turbo
            // engagement or pending re-press survives into the halt.
            self.freeze.clear_terminal();
            self.aim_zapper_offscreen();
        }
    }

    /// Apply the Playback Speed edges that must land while a preserving
    /// freeze is active: only a Pad Port A pad loss acts, clearing the
    /// resolver (already cleared at entry); engage/disengage edges are
    /// dropped and the device engagement is forgotten again at exit.
    fn apply_speed_edges_while_frozen(&mut self, edges: Vec<SpeedEdge>) {
        for edge in edges {
            if matches!(edge, SpeedEdge::Cancel) {
                self.clear_speed();
            }
        }
    }

    /// Apply the Turbo inputs that must land while a preserving freeze
    /// (Rewind Mode or a user Pause) is active. A pad loss clears its
    /// port in the Turbo module immediately (its releases may never
    /// arrive, so a preserved latch or Hold would strand on). Raw
    /// source edges go through the same module operation as in normal
    /// play — the suspended module ignores them — while the adapters
    /// keep tracking physical down state, so the exit resume reconciles
    /// against whether each source is still held, phase included.
    fn apply_turbo_edges_while_frozen(
        &mut self,
        edges: Vec<TurboSourceEdge>,
        clears: Vec<PadPort>,
    ) {
        for port in clears {
            let releases = self.turbo.clear_port(port);
            self.load.forward_pad_edges(releases);
        }
        for edge in edges {
            self.apply_turbo_edge(edge);
        }
    }

    /// Leave Rewind Mode after a commit or cancel: unmute, drop the abandoned
    /// future's queued audio, re-arm pacing so the pause is not replayed as a
    /// catch-up burst, and make the physical pad and keyboard authoritative
    /// again. Held keys are re-pressed on the next unpaused pass, mirroring
    /// the pad's forget-and-repoll.
    fn finish_rewind(&mut self) {
        if self.freeze.leave(FreezeSource::Rewind) != LeaveOutcome::Left {
            return;
        }
        end_rewind_session(&mut self.load, &mut self.audio, &mut self.pacer);
        self.restore_input_after_freeze(|gamepads| gamepads.forget_normal_held());
    }

    /// The input half of leaving a preserving freeze: release everything
    /// again (a pad may have changed while frozen), let the caller restore
    /// each pad's normal holds its own way, queue the Turbo snapshot
    /// resume and the suspended keyboard holds for re-press.
    /// Session deltas (rewind unmute, Pause pacing) stay with the callers.
    fn restore_input_after_freeze(&mut self, restore_normal: impl Fn(&mut Gamepads)) {
        self.load.forward_pad_edges(all_pad_releases());
        if let Some(gamepads) = &mut self.gamepads {
            restore_normal(gamepads);
        }
        // Unlike Turbo, Playback Speed never resumes across a freeze:
        // forget the device engagement so a still-held trigger stays
        // dead until released and pressed again.
        self.clear_speed();
        // The Turbo module's ports stay suspended until the resume pass
        // reconciles them against the adapters' held snapshots (the
        // keyboard snapshot needs this pass's physical key state).
        self.pending_turbo_resume = true;
        // Resuming a freeze re-derives the Zapper from the persisted
        // selection and the current pointer: a Rewind restore may
        // have replaced the machine state, and a stale aim must
        // never survive the freeze.
        self.apply_port2_device();
        // The freeze owner armed the keyboard re-press when the
        // preserving source left; the next live pass consumes it
        // together with the Turbo resume.
    }

    /// Toggle the user Pause through the one central path every caller
    /// (the Control menu and the `PauseResume` hotkey) must use, so input
    /// suspension cannot be skipped or diverge: the session transition
    /// discards audio on entry and re-arms pacing on resume, and the input
    /// freeze mirrors Rewind Mode's begin/end. Returns whether the pause changed; a refused
    /// toggle (nothing loaded, halted, rewinding) suspends nothing.
    fn toggle_pause(&mut self) -> bool {
        let was_paused = self.load.is_paused();
        if !toggle_pause(&mut self.load, &mut self.audio, &mut self.pacer) {
            return false;
        }
        if was_paused {
            self.finish_pause();
        } else {
            self.begin_pause();
        }
        true
    }

    /// Capture an Auto Save of the loaded machine for its Recent
    /// ROMs entry, and refresh that entry's thumbnail from the same
    /// presented frame, in one step, through the leaving-capture
    /// owner (`leaving::LeavingCaptureOwner`). A leaving trigger
    /// that acts immediately (Home View opening, app exit) uses
    /// this; one that fires only on a successful transition
    /// prepares first and commits on success. With nothing loaded
    /// it captures nothing, and a failed capture never blocks the
    /// trigger.
    fn capture_autosave_at(&mut self, captured_at: u64) {
        self.leaving.capture_immediate(
            LeavingReason::EnteringHome,
            &self.load,
            &self.home_library,
            captured_at,
        );
    }

    /// Capture the leaving Auto Save for app exit, exactly once:
    /// File > Exit, the Exit hotkey, an OS window close, and
    /// eframe's shutdown hook all funnel here; the owner holds the
    /// exactly-once latch, so the first signal wins and later ones
    /// change nothing. Runs over any open surface and in any
    /// machine state.
    fn capture_for_exit(&mut self) {
        self.leaving
            .capture_for_exit(&self.load, &self.home_library, now_unix_seconds_or_zero());
    }

    /// Open Home View over the frame area. Entering pauses a running
    /// machine with the ordinary user-Pause path and remembers that
    /// Home View caused it, so leaving can resume exactly that pause
    /// and no other. A machine already paused stays paused (and is
    /// not Home View's to resume); a halted or empty one has nothing
    /// to pause. Inert when already open or during Rewind Mode.
    fn open_home(&mut self) {
        if self.home.is_some() || self.load.rewind_active() {
            return;
        }
        // Enter the freeze source before toggling the pause, so the
        // owner captures whether a user pause already existed: only
        // a pause Home itself causes becomes Home's to lift.
        if self.freeze.enter(FreezeSource::Home) == EnterOutcome::Refused {
            return;
        }
        self.capture_autosave_at(now_unix_seconds_or_zero());
        // Thumbnails may have been recaptured or evicted since the
        // last Home session; decode fresh ones for this session,
        // and rebuild the cached tile descriptors after the
        // entering-Home capture above refreshed the sidecars.
        self.home_thumb_cache.clear();
        self.home_tiles = None;
        self.home = Some(HomeState::new());
        if !self.load.is_paused() && self.load.can_toggle_pause() {
            self.toggle_pause();
        }
    }

    /// Leave Home View. With `resume`, a pause Home View itself caused
    /// is undone through the same central path; any other pause (the
    /// user's own, including one entered from the Control menu while
    /// Home View was open) is left exactly as it is.
    fn close_home(&mut self, resume: bool) {
        if self.home.take().is_none() {
            return;
        }
        let owned_pause = self.freeze.leave_home();
        if resume && owned_pause && self.load.is_paused() {
            self.toggle_pause();
        }
    }

    /// Enter a user Pause: suspend keyboard and gamepad holds, preserve
    /// every Turbo latch and Hold engagement but re-resolve it on resume,
    /// and release every controller button on the machine. No temporary
    /// mute (unlike Rewind): the session toggle already discarded queued
    /// audio, and nothing is pushed while paused. Controller input is
    /// suppressed while paused.
    fn begin_pause(&mut self) {
        if self.freeze.enter(FreezeSource::Pause) != EnterOutcome::Entered {
            return;
        }
        // Snapshot the pad's normal holds before the freeze: only these
        // re-press on resume, so a button first pressed during the Pause
        // (keyboard holds are already selective via `HeldKeys::suspend`)
        // queues nothing.
        if let Some(gamepads) = &mut self.gamepads {
            gamepads.suspend_normal_held();
        }
        self.suspend_input_for_freeze();
    }

    /// Leave a user Pause's input freeze exactly once, mirroring
    /// `finish_rewind` minus the rewind session: release everything again
    /// (a pad may have changed while paused), queue the selective
    /// normal-hold reconcile the next poll applies (pre-Pause holds
    /// re-press exactly once, first-presses made during the Pause are
    /// seeded dead), reconcile suspended Turbo engagements, and queue
    /// the suspended keyboard holds for re-press. Pacing is re-armed
    /// here too: the resume path already did so in the session toggle,
    /// and a reset/ROM load that cleared the pause externally did not.
    fn finish_pause(&mut self) {
        if self.freeze.leave(FreezeSource::Pause) != LeaveOutcome::Left {
            return;
        }
        self.pacer = FramePacer::new(Instant::now());
        self.restore_input_after_freeze(|gamepads| {
            gamepads.resume_normal_held_after_pause();
        });
    }

    /// Re-press keyboard holds a freeze suspended, if one is pending:
    /// still-down keys press again, let-go keys stay released, and a
    /// let-go Hold disengages while a still-held one resumes silently
    /// (the resolver never dropped it). The caller owns the gate — no
    /// config window, no Rewind Mode, no user Pause.
    fn resume_pending_keys(&mut self, is_down: impl Fn(egui::Key) -> bool) {
        let keyboard_pending = self.freeze.take_pending_key_resume();
        if !keyboard_pending && !self.pending_turbo_resume {
            return;
        }
        self.pending_turbo_resume = false;
        let mut snapshot = TurboHeldSnapshot::default();
        let mut immediate = Vec::new();
        if keyboard_pending {
            let (resumed, keyboard_snapshot) = self.held_keys.resume(&self.input, &is_down);
            snapshot.extend(keyboard_snapshot);
            self.drain_key_input(resumed, &mut immediate);
        } else {
            snapshot.extend(self.held_keys.turbo_snapshot(&is_down));
        }
        if let Some(gamepads) = &self.gamepads {
            snapshot.extend(gamepads.turbo_snapshot());
        }
        // A port suspended independently of the freeze (Port B under
        // the Zapper) keeps its own suspension and resume.
        let except = if self.port2_is_zapper() {
            Some(PadPort::B)
        } else {
            None
        };
        self.turbo.resume_all(&snapshot, except);
        self.load.forward_pad_edges(immediate);
    }

    /// Release every held key through the resolver, clear every Turbo
    /// latch/Hold and Playback Speed, and forward the resulting edges:
    /// the clearing entry sequence shared by config-open and focus
    /// loss, where no later event will deliver the releases (feed them
    /// through the resolver first so a Turbo count drops before its
    /// latch clears).
    fn clear_held_turbo_speed_and_forward(&mut self) {
        let mut immediate = Vec::new();
        let releases = self.held_keys.release_all(&self.input);
        self.drain_key_input(releases, &mut immediate);
        immediate.extend(self.turbo.clear_all());
        self.clear_speed();
        self.load.forward_pad_edges(immediate);
    }

    /// A blocking config window just opened (the transition the `ui`
    /// pass detects): Rewind Mode never survives the config pause, so
    /// it leaves first (cancel to the newest entry, or drop the buffer
    /// if that restore fails), then the BlockingConfig source enters
    /// and clears every Turbo latch, keyboard hold and Playback Speed
    /// multiplier. The releases are trusted now because no later event
    /// will deliver them while the window swallows input.
    fn handle_config_opened(&mut self) {
        if self.freeze.contains(FreezeSource::Rewind) {
            leave_rewind_for_config(&mut self.load, &mut self.audio, &mut self.pacer);
            self.freeze.leave(FreezeSource::Rewind);
        }
        if self.freeze.enter(FreezeSource::BlockingConfig) == EnterOutcome::Entered {
            self.clear_held_turbo_speed_and_forward();
        }
    }

    /// The blocking config window just closed: leave the source,
    /// re-arm pacing once so the paused span is not replayed as a
    /// catch-up burst, drop the capture state, and reselect the pads
    /// (`forget_held` makes the next poll re-press only buttons still
    /// physically down). Turbo and Speed clear again so nothing the
    /// window swallowed can resurrect. A user pause underneath the
    /// window stays frozen in the owner.
    fn handle_config_closed(&mut self) {
        self.freeze.leave(FreezeSource::BlockingConfig);
        self.pacer = FramePacer::new(Instant::now());
        self.config.close();
        self.capture_notice = None;
        self.pin_notice = None;
        if let Some(gamepads) = &mut self.gamepads {
            gamepads.forget_held();
        }
        let releases = self.turbo.clear_all();
        self.load.forward_pad_edges(releases);
        self.clear_speed();
    }

    /// Window focus for this pass: a window that lost focus may never
    /// deliver the key/pad releases behind a hold or latch, so drop
    /// them rather than fire unseen. The FocusLoss source is a
    /// clearing entry (nothing queued for the refocus) and never
    /// freezes emulation itself. Flush only when something is
    /// actually held or suspended — a preserving freeze's suspended
    /// holds included, so they cannot queue a re-press after focus
    /// returns.
    fn handle_focus_loss(&mut self, focused: bool) {
        if !focused {
            let flush = self.turbo.any_active()
                || self.held_keys.any_held()
                || self.speed.any_held()
                || self.freeze.contains(FreezeSource::Pause)
                || self.freeze.contains(FreezeSource::Rewind);
            self.freeze.enter(FreezeSource::FocusLoss);
            if flush {
                self.clear_held_turbo_speed_and_forward();
            }
        } else {
            self.freeze.leave(FreezeSource::FocusLoss);
        }
    }

    /// Choose one port's Turbo Mode (persisted by the input config) and
    /// clear that port's Turbo state: a latch or Hold engaged under the old
    /// mode must not carry into the new one.
    fn set_turbo_mode(&mut self, port: PadPort, mode: TurboMode) {
        let outcome = self.input.set_turbo_mode(port, mode);
        self.note_commit(outcome);
        let releases = self.turbo.set_mode(port, mode);
        self.load.forward_pad_edges(releases);
        self.held_keys.forget_turbo_port(port);
    }

    /// Whether Pad Port 2 currently presents the Zapper instead of a
    /// gamepad: every standard Port 2 source is then suppressed.
    fn port2_is_zapper(&self) -> bool {
        self.input.port2_device() == Port2Device::Zapper
    }

    /// Whether a Port 2 edge must be suppressed because the Zapper owns
    /// the port. Releases always pass: they only clear machine state.
    fn suppresses_port2(&self, port: PadPort) -> bool {
        port == PadPort::B && self.port2_is_zapper()
    }

    /// The one live gate, built from current app state: the only way
    /// aim, trigger, and machine-replacement reapply derive liveness.
    /// `focused` is this pass's snapshot (see `ui`); the pointer-over-
    /// GUI flag was refreshed at the top of the same pass.
    fn zapper_live_gate(&self, focused: bool) -> ZapperLiveGate {
        ZapperLiveGate {
            zapper_selected: self.port2_is_zapper(),
            focused,
            config_open: self.freeze.contains(FreezeSource::BlockingConfig),
            home_open: self.freeze.contains(FreezeSource::Home),
            paused: self.freeze.contains(FreezeSource::Pause),
            rewinding: self.freeze.contains(FreezeSource::Rewind),
            halted: self.load.is_halted(),
            running: matches!(self.load, LoadState::Running { .. }),
            pointer_over_gui: self.zapper_pointer_over_gui,
        }
    }

    /// The last presented rect while its geometry stamp is current;
    /// stale after a resize/zoom/fullscreen/DPI change until
    /// `show_frame` presents the new rect (see
    /// [`current_displayed_rect`]).
    fn zapper_displayed_rect(&self) -> Option<egui::Rect> {
        current_displayed_rect(
            self.displayed_frame_rect,
            self.displayed_frame_stamp,
            self.geometry_stamp,
        )
    }

    /// The aim a machine replacement must restore right now: the
    /// mapped live pointer while the one gate is live (over the last
    /// presented rect cached by `show_frame`), else off-screen. Never a
    /// stale aim from the replaced machine.
    fn current_zapper_aim(&self) -> ZapperAim {
        self.zapper_live_gate(self.zapper_focused)
            .aim(self.zapper_displayed_rect(), self.zapper_pointer)
    }

    /// Push the persisted Port 2 device onto the running machine: the
    /// single seam every machine creation/replacement funnels through
    /// (the connection/aim are host state, not in a snapshot; ADR 0063
    /// enumerates the sites). Selecting the Zapper first releases
    /// every held Port B button on the machine (the core ORs pad B bits
    /// with the Zapper bits at `$4017`, so a stranded press would keep
    /// reading) and suspends Port B Turbo exactly like a freeze
    /// suspends a port: the resolver keeps its latch/Hold slots and
    /// phase with normal/resolved forgotten, keyboard and gamepad Hold
    /// engagements are snapshotted rather than cleared, and stored
    /// bindings, Pad Pin, and Turbo settings are untouched. While the
    /// Zapper owns the port, Port B Turbo presses/engagements are
    /// dropped (`apply_turbo_edge`) and the resolver does not step Port
    /// B (`step_frames`), so nothing fires and nothing is destroyed.
    /// Selecting Gamepad disconnects the Zapper, resumes the suspended
    /// gamepad engagements (a still-held trigger silently, a let-go
    /// one disengages), and queues the keyboard reconcile for the next
    /// pass with physical key state; the stored bindings apply again
    /// from the next input edge. Idempotent.
    fn apply_port2_device(&mut self) {
        if self.port2_is_zapper() {
            self.load.forward_pad_edges(
                BUTTONS
                    .into_iter()
                    .map(|button| PadEdge::Release(PadPort::B, button)),
            );
            self.turbo.suspend_port(PadPort::B);
            self.held_keys.suspend_port_turbo(PadPort::B);
            self.zapper_gamepad_turbo_suspended = true;
            let aim = self.current_zapper_aim().core();
            self.load.set_zapper_connected(true, aim);
        } else {
            self.load.set_zapper_connected(false, ZAPPER_OFFSCREEN_AIM);
            if self.zapper_gamepad_turbo_suspended {
                self.zapper_gamepad_turbo_suspended = false;
                // The Turbo resume itself is deferred to the next live
                // pass, where the keyboard snapshot is available and
                // joins the gamepad snapshot in one reconciliation.
                self.pending_zapper_turbo_resume = true;
            }
        }
    }

    /// Reset the running machine (Control menu and hotkeys share
    /// this path) and reapply the persisted Port 2 device: a hard
    /// reset rebuilds core controller state, so the host Zapper
    /// connection/aim must be pushed again rather than assumed.
    fn reset_machine(&mut self, kind: ResetKind) {
        reset_machine_and_monitor(&mut self.load, &mut self.monitor, kind);
        // The session reset cleared the pause/rewind flags; finish
        // the input freeze they caused here, at the transition site,
        // so suspended input restores exactly once without a later
        // pass repairing it.
        if self.freeze.contains(FreezeSource::Rewind) {
            self.finish_rewind();
        } else if self.freeze.contains(FreezeSource::Pause) {
            self.finish_pause();
        }
        self.apply_port2_device();
    }

    /// Aim the Zapper off-screen when it owns Port 2, so no stale light
    /// survives a non-live state. The next live pass re-aims from the
    /// current pointer (see [`Self::update_zapper_aim`]).
    fn aim_zapper_offscreen(&mut self) {
        if self.port2_is_zapper() {
            self.load.aim_zapper(ZAPPER_OFFSCREEN_AIM);
        }
    }

    /// Drive the Zapper aim from the pointer for this pass, before any
    /// frame steps: live only while the one [`ZapperLiveGate`] holds
    /// (a pointer over a GUI surface closes it too, so no light is
    /// sensed behind a menu, popup, or floating window), in which
    /// case the pointer maps through the last presented frame rect
    /// cached by `show_frame` (input runs before drawing in a pass,
    /// so this pass's own rect does not exist yet; a stale-geometry
    /// rect resolves off-screen). Every other state aims off-screen.
    /// No-op when the Gamepad owns Port 2.
    fn update_zapper_aim(&mut self, focused: bool, pointer: Option<egui::Pos2>) {
        self.zapper_pointer = pointer;
        self.zapper_focused = focused;
        if !self.port2_is_zapper() {
            return;
        }
        let aim = self.current_zapper_aim().core();
        self.load.aim_zapper(aim);
    }

    /// Fire the Zapper trigger for this pass's pointer events, if a
    /// fresh primary press inside the picture qualifies (see
    /// [`zapper_trigger_for_pass`]). Called once per pass near the
    /// top of `ui`, before any freeze handling can skip the normal
    /// path, so the button's down state is tracked through every
    /// state and a press made while frozen is dropped rather than
    /// queued. The live gate is the aim gate at pass start (plus the
    /// attribution modal, which overlays the picture without opening
    /// a config window); a press the GUI consumed — a popup open at
    /// pass start, or the press landing on a GUI surface above the
    /// root layer (see [`pointer_over_gui_surface`]) — never fires.
    /// The trigger pulls before this pass steps any frame.
    fn update_zapper_trigger(&mut self, ctx: &egui::Context, focused: bool, popup_was_open: bool) {
        let has_primary_button = ctx.input(|state| {
            state.events.iter().any(|event| {
                matches!(
                    event,
                    egui::Event::PointerButton {
                        button: egui::PointerButton::Primary,
                        ..
                    }
                )
            })
        });
        if !has_primary_button {
            return;
        }
        let events = ctx.input(|state| state.events.clone());
        // The one live gate at pass start, plus the attribution modal,
        // which overlays the picture without opening a config window.
        let live = self.zapper_live_gate(focused).is_live() && !self.attribution.is_open();
        let first_press_pos = events.iter().find_map(|event| match event {
            egui::Event::PointerButton {
                pos,
                button: egui::PointerButton::Primary,
                pressed: true,
                ..
            } => Some(*pos),
            _ => None,
        });
        let press_over_gui = first_press_pos.is_some_and(|pos| pointer_over_gui_surface(ctx, pos));
        let can_fire = live && !popup_was_open && !press_over_gui;
        let (fire, primary_down) = zapper_trigger_for_pass(
            &events,
            self.zapper_displayed_rect(),
            can_fire,
            self.zapper_pointer_down,
        );
        self.zapper_pointer_down = primary_down;
        if fire {
            self.load.trigger_zapper();
        }
    }

    /// Choose the device Pad Port 2 presents (persisted by the input
    /// config) and apply it live. Switching to the Zapper drops a
    /// capture armed on a Port 2 cell, since those rows go disabled.
    fn set_port2_device(&mut self, device: Port2Device) {
        let outcome = self.input.set_port2_device(device);
        self.note_commit(outcome);
        if device == Port2Device::Zapper
            && let Some(CaptureRequest::Input(capture)) = self.config.capture
            && capture.target.port() == PadPort::B
        {
            self.config.capture = None;
            self.capture_notice = None;
        }
        self.apply_port2_device();
    }

    /// Choose a Video Palette: persist it and recolor the running machine.
    /// A failed selection keeps the previous choice and records the reason.
    fn set_palette(&mut self, selection: PaletteSelection) {
        if let Ok((theme, outcome)) = self.palette.select(selection) {
            self.load.set_color_theme(theme);
            self.note_commit(outcome);
        }
    }

    /// Open a config surface, dropping any stale capture state. The menu and
    /// the Input/Hotkeys hotkeys share it.
    fn open_config(&mut self, window: ConfigWindow) {
        self.config.open(window);
        self.capture_notice = None;
        self.hotkey_notice = None;
        self.rewind_notice = None;
    }

    /// Choose a Window Zoom level. A fixed level queues the window resize
    /// that makes its N× frame fit, except in fullscreen, where the viewport
    /// already owns the size; Fit leaves the window alone.
    fn set_zoom(&mut self, ctx: &egui::Context, zoom: Zoom) {
        let outcome = self.zoom.set(zoom);
        self.note_commit(outcome);
        if queues_zoom_resize(zoom, Self::is_fullscreen(ctx)) {
            self.pending_zoom_resize = true;
        }
    }

    /// Apply a new Rewind depth live: the running buffer resizes (trimming the
    /// oldest entries) and the setting is persisted by the caller when the
    /// slider interaction ends.
    fn set_rewind_depth(&mut self, seconds: u32) {
        // Preview only: the buffer resizes live, and the depth commit
        // happens once when the slider interaction settles.
        self.rewind_config.preview_depth(seconds);
        self.load
            .set_rewind_depth(self.rewind_config.depth_seconds());
    }

    /// Turn rewind on or off, persisting the choice. Disabling clears the
    /// history and leaves Rewind Mode, so no stale mute or cursor survives.
    fn set_rewind_enabled(&mut self, enabled: bool) {
        let outcome = self.rewind_config.set_enabled(enabled);
        self.note_commit(outcome);
        if !enabled {
            self.load.clear_rewind();
            self.finish_rewind();
        }
    }

    /// Capture the leaving Auto Save, then ask the viewport to
    /// close. File > Exit and the Exit hotkey share it.
    fn request_exit(&mut self, ctx: &egui::Context) {
        self.capture_for_exit();
        ctx.send_viewport_cmd(ViewportCommand::Close);
    }

    /// Run this pass's bound hotkey, if any. Suppressed while a config window
    /// is open or a capture is armed; effects reuse the menu action paths so a
    /// hotkey and a menu click cannot diverge.
    fn handle_hotkeys(&mut self, ui: &Ui) {
        // The session is the single source for every gate: dispatch
        // consults these rather than re-deriving them.
        let gates = DispatchGates {
            suppressed: self.config.is_open() || self.config.capture.is_some(),
            running: matches!(&self.load, LoadState::Running { .. }),
            can_toggle_pause: self.load.can_toggle_pause(),
            can_save_state: self.load.can_save_state(),
            can_load_state: self.load.can_load_state(),
        };
        let input = &self.input;
        let command = ui.input(|state| {
            dispatch(&self.hotkeys, &state.events, gates, |key| {
                input.keyboard_owner(key).is_some()
            })
        });
        match command {
            Some(HotkeyCommand::Mute) => self.toggle_mute(),
            Some(HotkeyCommand::PauseResume) => {
                self.toggle_pause();
            }
            Some(HotkeyCommand::HardReset) => self.reset_machine(ResetKind::Hard),
            Some(HotkeyCommand::SoftReset) => self.reset_machine(ResetKind::Soft),
            Some(HotkeyCommand::OpenInput) => self.open_config(ConfigWindow::Input),
            Some(HotkeyCommand::OpenHotkeys) => self.open_config(ConfigWindow::Hotkeys),
            Some(HotkeyCommand::Exit) => self.request_exit(ui.ctx()),
            Some(HotkeyCommand::Fullscreen) => self.toggle_fullscreen(ui.ctx()),
            Some(HotkeyCommand::SaveState) => self.request_save_state(),
            Some(HotkeyCommand::LoadState) => self.request_load_state(ui.ctx()),
            Some(HotkeyCommand::OpenRom) => self.request_open_rom(ui.ctx()),
            None => {}
        }
    }

    /// Whether the viewport is in OS fullscreen. Derived from the viewport,
    /// never stored: an OS- or window-manager-initiated exit is reflected on
    /// the next pass without extra bookkeeping.
    fn is_fullscreen(ctx: &egui::Context) -> bool {
        ctx.input(|input| input.viewport().fullscreen.unwrap_or(false))
    }

    /// The one fullscreen entry/exit path: the Config checkbox, the Fullscreen
    /// hotkey and `Escape` all come through here so none can diverge. Entering
    /// drops any queued zoom resize because fullscreen owns the viewport size;
    /// the windowed size to restore is tracked by [`WindowedSize::observe`] on
    /// every windowed pass, so nothing is remembered here.
    fn set_fullscreen(&mut self, ctx: &egui::Context, fullscreen: bool) {
        if fullscreen == Self::is_fullscreen(ctx) {
            return;
        }
        if fullscreen {
            self.pending_zoom_resize = false;
        }
        ctx.send_viewport_cmd(ViewportCommand::Fullscreen(fullscreen));
    }

    /// Flip fullscreen through the one entry/exit path.
    fn toggle_fullscreen(&mut self, ctx: &egui::Context) {
        let fullscreen = !Self::is_fullscreen(ctx);
        self.set_fullscreen(ctx, fullscreen);
    }

    /// Leave fullscreen on `Escape`, which never enters it. The press is only
    /// acted on when nothing else consumed it first; see
    /// [`escape_leaves_fullscreen`].
    fn handle_escape_fullscreen(
        &mut self,
        ui: &Ui,
        popup_was_open: bool,
        escape_consumed_by_config: bool,
    ) {
        if !escape_leaves_fullscreen(
            Self::is_fullscreen(ui.ctx()),
            self.attribution.is_open(),
            popup_was_open,
            escape_consumed_by_config,
            self.home
                .as_ref()
                .is_some_and(|home| home.has_pending_remove()),
        ) {
            return;
        }
        let pressed = ui.input(|state| {
            state.events.iter().any(|event| {
                matches!(
                    event,
                    egui::Event::Key {
                        key: egui::Key::Escape,
                        pressed: true,
                        repeat: false,
                        ..
                    }
                )
            })
        });
        if pressed {
            self.set_fullscreen(ui.ctx(), false);
        }
    }

    fn show_menu(&mut self, ui: &mut Ui) {
        let is_mac = ui.ctx().os().is_mac();
        Panel::top("menu_bar").show(ui, |ui| {
            MenuBar::new().ui(ui, |ui| self.menu_bar_contents(ui, is_mac));
        });
    }

    /// The floating menu bar drawn over the picture in fullscreen. It never
    /// takes layout space: an [`egui::Area`] is its own layer, so revealing or
    /// hiding it cannot move or resize the frame.
    fn show_floating_menu(&mut self, ctx: &egui::Context, popup_open: bool) {
        let revealed = menu_revealed(
            true,
            ctx.pointer_hover_pos(),
            ctx.input(|input| input.modifiers.alt),
            popup_open,
            self.menu_bar_rect,
        );
        if !revealed {
            self.menu_bar_rect = None;
            return;
        }
        let is_mac = ctx.os().is_mac();
        let area = egui::Area::new(egui::Id::unique("floating_menu_bar"))
            .fixed_pos(egui::Pos2::ZERO)
            .order(egui::Order::Foreground)
            .show(ctx, |ui| {
                egui::Frame::menu(ui.style()).show(ui, |ui| {
                    ui.set_min_width(ui.available_width());
                    MenuBar::new().ui(ui, |ui| self.menu_bar_contents(ui, is_mac));
                });
            });
        self.menu_bar_rect = Some(area.response.rect);
    }

    /// The File, Control and Config menus, shared by the docked bar and the
    /// floating fullscreen bar.
    fn menu_bar_contents(&mut self, ui: &mut Ui, is_mac: bool) {
        ui.menu_button(t!("menu.file"), |ui| {
            let hint = self.shortcut_hint(HotkeyCommand::OpenRom, is_mac);
            if command_button(ui, &t!("menu.file.open"), hint, true).clicked() {
                self.request_open_rom(ui.ctx());
                ui.close();
            }

            // Home View lives in the shared menu contents, so the
            // fullscreen floating bar offers it too. Rewind Mode is
            // modal over the pad, so Home is unreachable while it runs.
            let home_enabled = !self.load.rewind_active();
            if command_button(ui, &t!("menu.file.home"), None, home_enabled).clicked() {
                self.open_home();
                ui.close();
            }

            if !self.home_library.is_empty() {
                let mut chosen = None;
                let mut cleared: Vec<PathBuf> = Vec::new();
                ui.menu_button(t!("menu.file.recent_roms"), |ui| {
                    for entry in self.home_library.entries() {
                        if ui.button(rom_display_name(&entry.path)).clicked() {
                            chosen = Some(entry.path.clone());
                            ui.close();
                        }
                    }
                    ui.separator();
                    if ui.button(t!("menu.file.clear_recent")).clicked() {
                        cleared = self.home_library.clear();
                        ui.close();
                    }
                });
                self.evict_home_thumbnails(&cleared);
                if let Some(path) = chosen {
                    self.load_path(ui.ctx(), &path);
                }
            }

            let can_save = self.load.can_save_state();
            let hint = self.shortcut_hint(HotkeyCommand::SaveState, is_mac);
            if command_button(ui, &t!("menu.file.save_state"), hint, can_save).clicked() {
                self.request_save_state();
                ui.close();
            }
            let can_load = self.load.can_load_state();
            let hint = self.shortcut_hint(HotkeyCommand::LoadState, is_mac);
            if command_button(ui, &t!("menu.file.load_state"), hint, can_load).clicked() {
                self.request_load_state(ui.ctx());
                ui.close();
            }

            let hint = self.shortcut_hint(HotkeyCommand::Exit, is_mac);
            if command_button(ui, &t!("menu.file.exit"), hint, true).clicked() {
                self.request_exit(ui.ctx());
            }
        });

        ui.menu_button(t!("menu.control"), |ui| {
            let pause_label = if self.load.is_paused() {
                t!("menu.control.resume").to_string()
            } else {
                t!("menu.control.pause").to_string()
            };
            let hint = self.shortcut_hint(HotkeyCommand::PauseResume, is_mac);
            if command_button(ui, &pause_label, hint, self.load.can_toggle_pause()).clicked() {
                self.toggle_pause();
                ui.close();
            }
            let muted = self.audio.is_muted();
            let hint = self.shortcut_hint(HotkeyCommand::Mute, is_mac);
            // `Button::selected` only tints the row; a check mark is
            // what makes the toggle state readable in a menu.
            let mute = t!("menu.control.mute");
            let label = if muted {
                format!("✔ {mute}")
            } else {
                mute.to_string()
            };
            let mut button = egui::Button::new(label);
            if let Some(hint) = hint {
                button = button.shortcut_text(hint);
            }
            if ui.add(button).clicked() {
                self.toggle_mute();
                ui.close();
            }
            ui.separator();
            let enabled = matches!(&self.load, LoadState::Running { .. });
            let hint = self.shortcut_hint(HotkeyCommand::HardReset, is_mac);
            if command_button(ui, &t!("menu.control.hard_reset"), hint, enabled).clicked() {
                self.reset_machine(ResetKind::Hard);
                ui.close();
            }
            let hint = self.shortcut_hint(HotkeyCommand::SoftReset, is_mac);
            if command_button(ui, &t!("menu.control.soft_reset"), hint, enabled).clicked() {
                self.reset_machine(ResetKind::Soft);
                ui.close();
            }
        });

        ui.menu_button(t!("menu.config"), |ui| {
            let hint = self.shortcut_hint(HotkeyCommand::OpenInput, is_mac);
            if command_button(ui, &t!("menu.config.input"), hint, true).clicked() {
                self.open_config(ConfigWindow::Input);
                ui.close();
            }
            let hint = self.shortcut_hint(HotkeyCommand::OpenHotkeys, is_mac);
            if command_button(ui, &t!("menu.config.hotkeys"), hint, true).clicked() {
                self.open_config(ConfigWindow::Hotkeys);
                ui.close();
            }
            if ui.button(t!("menu.config.rewind")).clicked() {
                self.open_config(ConfigWindow::Rewind);
                ui.close();
            }
            if ui.button(t!("menu.config.font")).clicked() {
                self.font_filter.clear();
                let current = self.font.choice();
                self.font_window.begin(current);
                ui.close();
            }
            ui.menu_button(t!("menu.config.language"), |ui| {
                for language in Language::ALL {
                    // Native labels are never translated: each entry
                    // is written in the language it selects.
                    if ui
                        .radio(self.language == language, language.native_label())
                        .clicked()
                    {
                        self.set_language(ui.ctx(), language);
                        ui.close();
                    }
                }
            });
            ui.menu_button(t!("menu.config.interface_theme"), |ui| {
                let current = self.interface_theme_config.choice();
                for choice in interface_theme::CHOICES {
                    let response =
                        ui.radio(current == choice, t!(interface_theme::label_key(choice)));
                    // The System row keeps its plain stable label; the
                    // currently resolved OS appearance (dark/light/
                    // unknown) is shown only in its hover text,
                    // following the framework's system-hover convention.
                    let response = if choice == egui::ThemePreference::System {
                        response.on_hover_text(t!(interface_theme::system_hover_key(
                            ui.ctx().system_theme()
                        )))
                    } else {
                        response
                    };
                    if response.clicked() {
                        self.set_interface_theme_preference(ui.ctx(), choice);
                        ui.close();
                    }
                }
            });
            ui.menu_button(t!("menu.config.palette"), |ui| {
                let active = self.palette.active();
                for builtin in BuiltinPalette::ALL {
                    let selection = PaletteSelection::Builtin(builtin);
                    if ui.radio(active == selection, builtin.label()).clicked() {
                        self.set_palette(selection);
                        ui.close();
                    }
                }
                ui.separator();
                // The custom entry is status, not a choice: the file
                // dialog is the only reload action.
                if let PaletteSelection::Custom(path) = &active {
                    ui.label(rom_display_name(path))
                        .on_hover_text(path.display().to_string());
                }
                if ui.button(t!("menu.config.palette.load")).clicked() {
                    let filter = t!("palette.dialog.filter").to_string();
                    if let Some(path) = rfd::FileDialog::new()
                        .add_filter(&filter, &["pal"])
                        .pick_file()
                    {
                        self.set_palette(PaletteSelection::Custom(path));
                    }
                    ui.close();
                }
                if ui.button(t!("menu.config.palette.about")).clicked() {
                    // Attribution only: it never loads or changes a palette.
                    self.attribution.open();
                    ui.close();
                }
            });
            ui.menu_button(t!("menu.config.zoom"), |ui| {
                let current = self.zoom.zoom();
                for zoom in Zoom::all() {
                    let label = match zoom {
                        Zoom::Fit => t!("menu.config.zoom.fit").into_owned(),
                        Zoom::Fixed(n) => format!("{n}×"),
                    };
                    if ui.radio(current == zoom, label).clicked() {
                        self.set_zoom(ui.ctx(), zoom);
                        ui.close();
                    }
                }
            });
            ui.menu_button(t!("menu.config.video_filter"), |ui| {
                let current = self.video_filter.filter();
                for filter in VideoFilter::ALL {
                    // The upscalers form their own group after the effects.
                    if filter == VideoFilter::Scale2x {
                        ui.separator();
                    }
                    if ui
                        .radio(current == filter, t!(filter.label_key()))
                        .clicked()
                    {
                        let outcome = self.video_filter.set(filter);
                        self.note_commit(outcome);
                        ui.close();
                    }
                }
            });
            if ui.button(t!("menu.config.audio")).clicked() {
                self.audio_window_open = true;
                ui.close();
            }
            if ui.button(t!("menu.config.gpu")).clicked() {
                self.gpu_window_open = true;
                ui.close();
            }
            let mut monitor_open = self.monitor.is_open();
            if ui
                .checkbox(&mut monitor_open, t!("menu.config.apu_monitor"))
                .changed()
            {
                self.monitor.set_open(monitor_open);
                ui.close();
            }
            let mut fullscreen = Self::is_fullscreen(ui.ctx());
            if ui
                .checkbox(&mut fullscreen, t!("menu.config.fullscreen"))
                .changed()
            {
                self.set_fullscreen(ui.ctx(), fullscreen);
                ui.close();
            }
        });
    }

    fn show_frame(
        &mut self,
        ui: &mut Ui,
        fullscreen: bool,
        render_state: Option<&egui_wgpu::RenderState>,
    ) {
        let zoom = self.zoom.zoom();
        let filter = self.video_filter.filter();
        let pixels_per_point = ui.ctx().pixels_per_point();
        // The Zapper cursor for this pass's scale (a cache hit at an
        // unchanged scale), and the per-frame clear every non-picture
        // pass starts from: only the Running branch below re-requests
        // the image, under the existing visibility predicate.
        let zapper_cursor = self.zapper_cursor_cache.image_for(pixels_per_point);
        ui.ctx().set_cursor_image(None);
        // Fullscreen is edge to edge: the default panel margin would leave an
        // 8-point border around the picture, so Fit could never fill the
        // monitor.
        let panel = if fullscreen {
            CentralPanel::no_frame()
        } else {
            CentralPanel::default()
        };
        // The status bar is hidden in fullscreen, but a halt, stop or load
        // failure still has to explain a frozen picture.
        let line = palette_status(
            self.audio.status_text(self.load.status_text()),
            self.palette.error(),
        );
        let failure = self.load.failure_text();
        let overlay = fullscreen_overlay(fullscreen, &line, failure.as_deref());
        let mut frame_area = egui::Rect::ZERO;
        let mut chosen_home: Option<home::HomeChoice> = None;
        panel.show(ui, |ui| {
            frame_area = ui.available_rect_before_wrap();
            if self.home.is_some() {
                self.displayed_frame_rect = None;
                chosen_home = self.show_home(ui);
                return;
            }
            match &self.load {
                LoadState::Running {
                    texture,
                    frame_rgba,
                    ..
                } => {
                    let rect = frame_rect(frame_area, zoom, pixels_per_point);
                    self.displayed_frame_rect = Some(rect);
                    self.displayed_frame_stamp = self.geometry_stamp;
                    // The wgpu passthrough owns its texture and samples it in
                    // this same pass (the upload precedes the callback); the
                    // egui texture is only the fallback when no callback is
                    // available.
                    let mut response = if let Some(render_state) = render_state
                        && let Some(gpu) = render_state
                            .renderer
                            .read()
                            .callback_resources
                            .get::<FrameGpu>()
                    {
                        gpu.upload(&render_state.queue, frame_rgba);
                        // Chain filters render their passes into native-size
                        // intermediates here, where the device and queue are
                        // in hand; the paint callback below only draws the
                        // final stage, which has neither.
                        gpu.execute_chain(&render_state.device, &render_state.queue, filter);
                        ui.painter().add(egui_wgpu::Callback::new_paint_callback(
                            rect,
                            FrameCallback { filter },
                        ));
                        ui.allocate_rect(rect, egui::Sense::hover())
                    } else {
                        ui.put(
                            rect,
                            Image::from_texture(texture).fit_to_exact_size(rect.size()),
                        )
                    };
                    // The Zapper cursor (ADR 0064) whenever the Zapper
                    // owns Port 2 and the pointer is over the uncovered
                    // picture (hover is what `on_hover_cursor` keys on):
                    // paused, frozen, and config-open states included, as
                    // long as the pointer is over an uncovered part of
                    // the picture. The custom OS cursor bitmap is
                    // requested under that same predicate; otherwise the
                    // per-frame clear at `show_frame` entry already
                    // cleared it (over a GUI surface, outside the
                    // picture or in its letterbox, or with the Gamepad
                    // selected), while the stock crosshair stays
                    // requested as the unsupported-backend fallback. No
                    // capture and no reticle is drawn into the picture.
                    let pointer_over_gui = ui
                        .ctx()
                        .pointer_hover_pos()
                        .is_some_and(|pos| pointer_over_gui_surface(ui.ctx(), pos));
                    if self.port2_is_zapper() && !pointer_over_gui && response.hovered() {
                        response = response.on_hover_cursor(egui::CursorIcon::Crosshair);
                        ui.ctx().set_cursor_image(Some(zapper_cursor.clone()));
                    }
                    if self.rewind_config.overlay()
                        && let (Some(text), Some(timeline)) = (
                            self.load.rewind_overlay_text(),
                            self.load.rewind_timeline_position(),
                        )
                    {
                        draw_rewind_overlay(ui, response.rect, &text, timeline);
                    }
                    if let Some(text) = &overlay {
                        draw_status_overlay(ui, response.rect, text);
                    }
                }
                LoadState::Empty { .. } => {
                    self.displayed_frame_rect = None;
                    ui.label(t!("status.no_rom_loaded"));
                    if let Some(text) = &overlay {
                        draw_status_overlay(ui, frame_area, text);
                    }
                }
            }
        });
        if let Some(choice) = chosen_home {
            // A successful load closes Home View inside the load
            // seams; a failed one leaves it open, with the failure on
            // the status bar and the tile still listed: Home tiles
            // are removed only by their Remove button (see
            // load_path_from_home).
            match choice {
                home::HomeChoice::Rom(path) => {
                    self.load_path_from_home(ui.ctx(), &path);
                }
                home::HomeChoice::Continue(path) => {
                    self.continue_autosave(ui.ctx(), &path);
                }
            }
        }
        self.apply_pending_zoom_resize(ui.ctx(), frame_area);
    }

    /// The one placeholder tile image, created lazily on the first Home
    /// View pass and shared by every tile that has no capture yet.
    fn home_placeholder_texture(&mut self, ui: &Ui) -> TextureHandle {
        if let Some(texture) = &self.home_placeholder {
            return texture.clone();
        }
        let texture = ui.ctx().load_texture(
            "home_placeholder",
            ColorImage::filled([FRAME_WIDTH, FRAME_HEIGHT], Color32::from_gray(64)),
            TextureOptions::NEAREST,
        );
        self.home_placeholder = Some(texture.clone());
        texture
    }

    /// Home View in the frame area: Back at the top left (only
    /// while a ROM is loaded — with nothing loaded there is nowhere
    /// to go back to) and the Recent Games tile grid scrolling
    /// below it. Returns a clicked tile, if any; the caller loads
    /// it after the panel closes. Back leaves and resumes a
    /// Home-caused pause.
    fn show_home(&mut self, ui: &mut Ui) -> Option<home::HomeChoice> {
        let mut chosen: Option<home::HomeChoice> = None;
        let mut back = false;
        // While a removal confirmation is up, nothing behind the
        // modal acts: the modal's backdrop should already swallow
        // those clicks, and this gate keeps that true regardless.
        let remove_pending = self
            .home
            .as_ref()
            .is_some_and(|home| home.has_pending_remove());
        ui.vertical(|ui| {
            if matches!(self.load, LoadState::Running { .. }) {
                if ui.button(t!("home.back")).clicked() && !remove_pending {
                    back = true;
                }
                ui.separator();
            }
            egui::ScrollArea::vertical().show(ui, |ui| {
                chosen = self.show_recent_games(ui);
            });
        });
        self.show_remove_confirmation(ui);
        if back {
            self.close_home(true);
            return None;
        }
        chosen
    }

    /// The modal confirmation for a pended tile removal (#413): it
    /// names the game and states that its Continue point will be
    /// deleted while the ROM file itself will not, offering Cancel
    /// and Remove. `Escape` cancels;
    /// confirming deletes only the Recent ROMs entry, its Auto
    /// Save, and its Thumbnail — never the ROM file. At most one
    /// confirmation exists at a time (see
    /// [`home::HomeState::request_remove`]); nothing behind the
    /// modal is clickable.
    fn show_remove_confirmation(&mut self, ui: &mut Ui) {
        let Some(pending) = self
            .home
            .as_ref()
            .and_then(|home| home.pending_remove.clone())
        else {
            return;
        };
        let mut cancel = false;
        let mut remove = false;
        egui::Modal::new(egui::Id::unique("home_remove_confirmation")).show(ui.ctx(), |ui| {
            ui.set_max_width(420.0);
            ui.heading(t!("home.remove_confirm.title", name = &pending.title));
            ui.separator();
            ui.label(t!("home.remove_confirm.body", name = &pending.title));
            ui.add_space(8.0);
            ui.horizontal(|ui| {
                if ui.button(t!("home.remove_confirm.cancel")).clicked() {
                    cancel = true;
                }
                if ui.button(t!("home.remove")).clicked() {
                    remove = true;
                }
            });
        });
        let escape = ui.ctx().input(|input| input.key_pressed(egui::Key::Escape));
        if cancel || escape {
            if let Some(home) = &mut self.home {
                home.cancel_remove();
            }
        } else if remove {
            let Some(pending) = self
                .home
                .as_mut()
                .and_then(home::HomeState::take_pending_remove)
            else {
                return;
            };
            self.remove_and_evict(&pending.path);
        }
    }

    /// The Recent Games grid: one tile per Recent ROMs entry, or the
    /// empty-grid text. A clicked tile is returned for the caller to
    /// load; a tile's ✕ pends a removal confirmation (see
    /// [`Self::show_remove_confirmation`]) instead of deleting at once.
    fn show_recent_games(&mut self, ui: &mut Ui) -> Option<home::HomeChoice> {
        if self.home_library.is_empty() {
            ui.label(t!("home.empty.games"));
            return None;
        }
        // The Home Library resolves ready tile descriptors before
        // rendering (stamp, primary action, buttons, thumbnail
        // snapshot): listing reads files but never mutates, and
        // the texture cache below is app state a borrow of the
        // descriptors would block. A tile whose entry has an Auto
        // Save slot (even a corrupt one — Continue then refuses
        // it, with Replay still offered) shows both buttons; one
        // without shows Replay only.
        // Descriptors are a snapshot: build them once per Home
        // session (and after each library mutation invalidates),
        // not per frame — listing re-reads and re-decodes files.
        // Taken out of `self` so the loop can borrow the app for
        // texture creation, then put back.
        let tiles = match self.home_tiles.take() {
            Some(tiles) => tiles,
            None => self.home_library.tiles(),
        };
        // While a removal confirmation is pending, tiles behind
        // the modal act on nothing (see `show_home`).
        let remove_pending = self
            .home
            .as_ref()
            .is_some_and(|home| home.has_pending_remove());
        let mut chosen = None;
        ui.horizontal_wrapped(|ui| {
            for tile in &tiles {
                let path = tile.entry_path.clone();
                let title = rom_display_name(&tile.entry_path);
                let texture =
                    self.home_thumb_texture(ui, &tile.entry_path, tile.thumbnail.as_deref());
                let action = home::tile(ui, &texture, &title, tile.stamp, tile.buttons);
                if remove_pending {
                    continue;
                }
                match action {
                    Some(home::TileAction::Open) => {
                        chosen = Some(match tile.primary {
                            TilePrimaryAction::ContinueAutoSave => home::HomeChoice::Continue(path),
                            TilePrimaryAction::LoadRomFresh => home::HomeChoice::Rom(path),
                        });
                    }
                    Some(home::TileAction::Continue) => {
                        chosen = Some(home::HomeChoice::Continue(path));
                    }
                    Some(home::TileAction::Replay) => {
                        // A deliberate fresh load from power-on through
                        // the normal Home ROM load path, Auto Save or not.
                        chosen = Some(home::HomeChoice::Rom(path));
                    }
                    Some(home::TileAction::Remove) => {
                        if let Some(home) = &mut self.home {
                            home.request_remove(path, title);
                        }
                    }
                    None => {}
                }
            }
        });
        // Put the descriptors back for the next frame, unless a
        // library mutation during this one invalidated them
        // (mutations set the cache to None via
        // `evict_home_thumbnails`; the loop itself mutates
        // nothing, so this is normally a plain restore).
        if self.home_tiles.is_none() {
            self.home_tiles = Some(tiles);
        }
        chosen
    }

    /// Grow the window to hold the selected fixed Window Zoom plus the menu
    /// and status chrome, clamped to the monitor. Fit never resizes. A window
    /// that is still too small is capped by [`frame_rect`], not clipped.
    fn apply_pending_zoom_resize(&mut self, ctx: &egui::Context, frame_area: egui::Rect) {
        if !std::mem::take(&mut self.pending_zoom_resize) {
            return;
        }
        // Fullscreen owns the viewport size; the fixed level is drawn capped
        // at the monitor instead of resizing the window under it.
        if Self::is_fullscreen(ctx) {
            return;
        }
        let Some(n) = self.zoom.zoom().fixed() else {
            return;
        };
        let points_per_pixel = n as f32 / ctx.pixels_per_point();
        let frame = egui::vec2(
            FRAME_WIDTH as f32 * points_per_pixel,
            FRAME_HEIGHT as f32 * points_per_pixel,
        );
        // Everything outside the frame: menu bar, status bar and margins.
        let viewport = ctx.input(|input| input.viewport_rect().size());
        let chrome = (viewport - frame_area.size()).max(egui::Vec2::ZERO);
        let mut desired = frame + chrome;
        if let Some(monitor) = ctx.input(|input| input.viewport().monitor_size) {
            desired.x = desired.x.min(monitor.x);
            desired.y = desired.y.min(monitor.y);
        }
        ctx.send_viewport_cmd(ViewportCommand::InnerSize(desired));
    }

    /// Feed one key event to the armed capture, or close the Hotkeys window
    /// on `Escape` when no capture is armed. Only called on a pass that
    /// started with the window open, so the key that opened it is not eaten.
    /// A gamepad capture only reacts to `Escape`; other keys belong to the
    /// keyboard cell.
    fn handle_key_capture(&mut self, ui: &Ui) {
        match self.config.capture {
            Some(CaptureRequest::Input(capture)) => {
                let Some(key) = ui.input(|state| captured_key(&state.events)) else {
                    return;
                };
                match capture.kind {
                    BindingKind::Keyboard => {
                        if let Some(notice) = controller_capture_conflict(&self.hotkeys, key) {
                            self.capture_notice = Some((capture.target, notice));
                            return;
                        }
                        match self.input.capture_key(capture.target, key) {
                            CaptureResult::Assigned => {
                                let outcome = self.input.last_commit().clone();
                                self.config.capture = None;
                                self.capture_notice = None;
                                self.note_commit(outcome);
                            }
                            CaptureResult::Cancelled => {
                                self.config.capture = None;
                                self.capture_notice = None;
                            }
                            CaptureResult::Conflict(owner) => {
                                self.capture_notice = Some((
                                    capture.target,
                                    Notice::KeyBoundToController {
                                        name: key.name().to_owned(),
                                        target: owner,
                                    },
                                ));
                            }
                        }
                    }
                    BindingKind::Gamepad => {
                        if key == egui::Key::Escape {
                            self.config.capture = None;
                            self.capture_notice = None;
                        }
                    }
                }
            }
            Some(CaptureRequest::RewindPad(_)) => {
                // Escape cancels a pad capture, like the NES gamepad cells.
                if ui.input(|state| {
                    state.events.iter().any(|event| {
                        matches!(
                            event,
                            egui::Event::Key {
                                key: egui::Key::Escape,
                                pressed: true,
                                repeat: false,
                                ..
                            }
                        )
                    })
                }) {
                    self.config.capture = None;
                    self.rewind_notice = None;
                }
            }
            Some(CaptureRequest::Hotkey(command)) => {
                let Some(hotkey) = ui.input(|state| captured_hotkey(&state.events)) else {
                    return;
                };
                let is_mac = ui.ctx().os().is_mac();
                if let Some(notice) = hotkey_capture_conflict(&self.input, hotkey, is_mac) {
                    self.hotkey_notice = Some((command, notice));
                    return;
                }
                match self.hotkeys.capture(command, hotkey) {
                    HotkeyCaptureResult::Assigned => {
                        let outcome = self.hotkeys.last_commit().clone();
                        self.config.capture = None;
                        self.hotkey_notice = None;
                        self.note_commit(outcome);
                    }
                    HotkeyCaptureResult::Cancelled => {
                        self.config.capture = None;
                        self.hotkey_notice = None;
                    }
                    HotkeyCaptureResult::Conflict(owner) => {
                        self.hotkey_notice = Some((
                            command,
                            Notice::HotkeyBoundToCommand {
                                hotkey: hotkey.format(is_mac),
                                command: owner,
                            },
                        ));
                    }
                }
            }
            Some(CaptureRequest::RewindKey(command)) => {
                let Some(key) = ui.input(|state| captured_key(&state.events)) else {
                    return;
                };
                // Escape is a normal key here: it is the Cancel default. The
                // armed cell itself cancels a capture.
                match self.rewind_config.capture_key(command, key) {
                    RewindCaptureResult::Assigned => {
                        let outcome = self.rewind_config.last_commit().clone();
                        self.config.capture = None;
                        self.rewind_notice = None;
                        self.note_commit(outcome);
                    }
                    RewindCaptureResult::Conflict(owner) => {
                        self.rewind_notice = Some((
                            command,
                            BindingKind::Keyboard,
                            Notice::RewindKeyBound {
                                key: key.name().to_owned(),
                                command: owner,
                            },
                        ));
                    }
                }
            }
            None => {
                // With no capture armed, Escape dismisses the Hotkeys window.
                if self.config.is_showing(ConfigWindow::Hotkeys)
                    && ui.input(|state| {
                        state.events.iter().any(|event| {
                            matches!(
                                event,
                                egui::Event::Key {
                                    key: egui::Key::Escape,
                                    pressed: true,
                                    repeat: false,
                                    ..
                                }
                            )
                        })
                    })
                {
                    self.config.close();
                }
            }
        }
    }

    /// Feed the first pad button pressed this pass to the armed gamepad
    /// capture. A NES-cell conflict is refused per port and names the owning
    /// NES button; a Rewind conflict names the owning Rewind command.
    fn handle_gamepad_capture(&mut self, presses: PadPresses) {
        match self.config.capture {
            Some(CaptureRequest::Input(capture)) if capture.kind.is_gamepad() => {
                let Some(pad_button) = captured_pad_button(capture.target, presses) else {
                    return;
                };
                match self.input.capture_gamepad(capture.target, pad_button) {
                    CaptureResult::Assigned => {
                        let outcome = self.input.last_commit().clone();
                        self.config.capture = None;
                        self.capture_notice = None;
                        self.note_commit(outcome);
                    }
                    CaptureResult::Cancelled => {
                        self.config.capture = None;
                        self.capture_notice = None;
                    }
                    CaptureResult::Conflict(owner) => {
                        let name = gamepad_button_name(pad_button)
                            .map(str::to_owned)
                            .unwrap_or_else(|| t!("input.that_button").into_owned());
                        self.capture_notice = Some((
                            capture.target,
                            Notice::KeyBoundToController {
                                name,
                                target: owner,
                            },
                        ));
                    }
                }
            }
            Some(CaptureRequest::RewindPad(command)) => {
                // Rewind is Controller 1 only, so only that pad's press counts.
                let Some(press) = presses[PadPort::A.index()] else {
                    return;
                };
                match self.rewind_config.capture_pad(command, press.button) {
                    RewindCaptureResult::Assigned => {
                        let outcome = self.rewind_config.last_commit().clone();
                        self.config.capture = None;
                        self.rewind_notice = None;
                        self.note_commit(outcome);
                    }
                    RewindCaptureResult::Conflict(owner) => {
                        let name = gamepad_button_name(press.button)
                            .map(str::to_owned)
                            .unwrap_or_else(|| t!("input.that_button").into_owned());
                        self.rewind_notice = Some((
                            command,
                            BindingKind::Gamepad,
                            Notice::RewindButtonBound {
                                name,
                                command: owner,
                            },
                        ));
                    }
                }
            }
            _ => {}
        }
    }

    /// The Config > Input... window: one section per controller, one row per
    /// NES button, shown side by side so the window stays short. Each port
    /// section names its connected pad and each row has a keyboard and a
    /// gamepad cell.
    fn show_input_window(&mut self, ui: &mut Ui) {
        let pad_names = self
            .gamepads
            .as_ref()
            .map(Gamepads::pad_names)
            .unwrap_or([None, None]);
        let connected_pads = self
            .gamepads
            .as_ref()
            .map(Gamepads::connected_pads)
            .unwrap_or_default();
        let gamepad_error = self.gamepad_error.clone();
        self.show_config_window(
            ui,
            ConfigWindow::Input,
            &t!("input.title"),
            |app, ui, close_requested| {
                // The same precedence banner heads the Hotkeys window.
                ui.label(t!("common.precedence_banner"));
                ui.separator();
                ui.horizontal_top(|ui| {
                    let mut column_height = 0.0;
                    for (index, port) in PadPort::ALL.into_iter().enumerate() {
                        if index > 0 {
                            // A vertical separator sized to the previous column:
                            // `ui.separator()` would stretch to the window's
                            // available height inside an auto-sized window.
                            let (rect, _) = ui.allocate_exact_size(
                                egui::vec2(8.0, column_height),
                                egui::Sense::hover(),
                            );
                            ui.painter().vline(
                                rect.center().x,
                                rect.y_range(),
                                ui.visuals().widgets.noninteractive.bg_stroke,
                            );
                        }
                        let response = ui.vertical(|ui| {
                            app.controller_section(
                                ui,
                                port,
                                &pad_names,
                                &connected_pads,
                                gamepad_error.as_deref(),
                            );
                        });
                        column_height = response.response.rect.height();
                    }
                });
                ui.separator();
                ui.horizontal(|ui| {
                    if ui.button(t!("input.reset_defaults")).clicked() {
                        let outcome = app.input.reset_defaults();
                        app.note_commit(outcome);
                        // Resetting restores the Gamepad device; push
                        // that (or any restored state) onto the machine.
                        app.apply_port2_device();
                        app.config.capture = None;
                        app.capture_notice = None;
                        app.pin_notice = None;
                    }
                    if ui.button(t!("input.close")).clicked() {
                        *close_requested = true;
                    }
                });
            },
        );
    }

    /// One controller's section in the Input window: heading, pad status and
    /// pin selector, normal and Turbo bindings, and Controller 1's Playback
    /// Speed bindings. Controller 2's section leads with its device
    /// selector; while the Zapper is selected its pad rows stay visible
    /// but disabled (their stored bindings are preserved) under a hint.
    fn controller_section(
        &mut self,
        ui: &mut Ui,
        port: PadPort,
        pad_names: &[Option<String>; PadPort::ALL.len()],
        connected_pads: &[ConnectedPad],
        gamepad_error: Option<&str>,
    ) {
        ui.heading(t!("input.controller", port = port.number()));
        let pinned_name = self.input.pin(port).map(|pin| pin.name.clone());
        match pad_status(
            pad_names[port.index()].as_deref(),
            gamepad_error,
            pinned_name.as_deref(),
        ) {
            PadStatus::Unavailable(error) => {
                ui.colored_label(Color32::RED, t!("input.gamepad_unavailable", error = error));
            }
            PadStatus::Connected(name) => {
                ui.label(t!("input.gamepad", name = name));
            }
            PadStatus::WaitingFor(name) => {
                ui.weak(t!("input.waiting_for", name = name));
            }
            PadStatus::Waiting => {
                ui.weak(t!("input.no_gamepad"));
            }
        }
        if port == PadPort::B {
            ui.horizontal(|ui| {
                ui.add_sized(
                    [96.0, 20.0],
                    egui::Label::new(t!("input.device").to_string()),
                );
                let current = self.input.port2_device();
                for device in Port2Device::ALL {
                    if ui
                        .selectable_label(device == current, device.label())
                        .clicked()
                        && device != current
                    {
                        self.set_port2_device(device);
                    }
                }
            });
            if self.port2_is_zapper() {
                ui.weak(t!("input.zapper_hint"));
            }
        }
        // While the Zapper owns Port 2 its pad rows are shown disabled:
        // nothing there can be clicked, cleared or re-armed, and the
        // stored bindings, Pad Pin and Turbo settings are preserved
        // verbatim for the switch back to Gamepad.
        let pad_rows_enabled = port == PadPort::A || !self.port2_is_zapper();
        ui.add_enabled_ui(pad_rows_enabled, |ui| {
            self.pin_selector(ui, port, connected_pads);
            for button in BUTTONS {
                self.binding_row(ui, BindingTarget::new(port, button), pad_names);
            }
            ui.add_space(4.0);
            ui.label(t!("input.turbo"));
            ui.horizontal(|ui| {
                ui.add_sized(
                    [96.0, 20.0],
                    egui::Label::new(t!("input.turbo_mode").to_string()),
                );
                let current = self.input.turbo_mode(port);
                for mode in TurboMode::ALL {
                    if ui.selectable_label(mode == current, mode.label()).clicked()
                        && mode != current
                    {
                        self.set_turbo_mode(port, mode);
                    }
                }
            });
            for button in TURBO_BUTTONS {
                self.binding_row(ui, BindingTarget::turbo(port, button), pad_names);
            }
        });
        if port == PadPort::A {
            ui.add_space(4.0);
            ui.label(t!("input.speed"));
            for kind in SpeedKind::ALL {
                self.binding_row(ui, BindingTarget::speed(kind), pad_names);
            }
        }
    }

    /// The Config > Hotkeys... window: one row per command with a clickable
    /// capture cell, Clear, and Reset Defaults. The shared config-window state
    /// pauses emulation and suppresses controller input while it is open.
    ///
    /// It stays in this file beside the Input window and the app state both
    /// drive; extracting only Hotkeys would split two parallel surfaces.
    fn show_hotkeys_window(&mut self, ui: &mut Ui) {
        let is_mac = ui.ctx().os().is_mac();
        self.show_config_window(
            ui,
            ConfigWindow::Hotkeys,
            &t!("hotkeys.title"),
            |app, ui, close_requested| {
                ui.label(t!("common.precedence_banner"));
                ui.separator();
                for command in HotkeyCommand::ALL {
                    ui.horizontal(|ui| {
                        ui.add_sized([96.0, 20.0], egui::Label::new(command.label()));
                        let armed = app.config.capture == Some(CaptureRequest::Hotkey(command));
                        let cell = if armed {
                            t!("hotkeys.press_a_key").to_string()
                        } else {
                            app.hotkeys
                                .binding(command)
                                .map(|hotkey| hotkey.format(is_mac))
                                .unwrap_or_else(|| t!("hotkeys.unbound").to_string())
                        };
                        if ui.selectable_label(armed, cell).clicked() {
                            app.config.capture = Some(CaptureRequest::Hotkey(command));
                            app.hotkey_notice = None;
                        }
                        if ui.small_button(t!("hotkeys.clear")).clicked() {
                            let outcome = app.hotkeys.clear(command);
                            app.note_commit(outcome);
                            if armed {
                                app.config.capture = None;
                            }
                            app.hotkey_notice = None;
                        }
                        if let Some((notice_command, notice)) = &app.hotkey_notice
                            && *notice_command == command
                        {
                            ui.colored_label(Color32::RED, notice.text());
                        }
                    });
                }
                ui.separator();
                ui.horizontal(|ui| {
                    if ui.button(t!("hotkeys.reset_defaults")).clicked() {
                        let outcome = app.hotkeys.reset_defaults();
                        app.note_commit(outcome);
                        app.config.capture = None;
                        app.hotkey_notice = None;
                    }
                    if ui.button(t!("hotkeys.close")).clicked() {
                        *close_requested = true;
                    }
                });
            },
        );
    }

    /// The Config > Rewind... window: enablement, depth, overlay, the memory
    /// estimate, Controller 1 pad bindings and the modal keyboard bindings.
    /// The shared config-window state pauses emulation and suppresses
    /// controller input while it is open.
    fn show_rewind_window(&mut self, ui: &mut Ui) {
        let has_pad = self
            .gamepads
            .as_ref()
            .is_some_and(|gamepads| gamepads.pad_names()[PadPort::A.index()].is_some());
        self.show_config_window(
            ui,
            ConfigWindow::Rewind,
            &t!("rewind.title"),
            |app, ui, close_requested| {
                let mut enabled = app.rewind_config.enabled();
                if ui.checkbox(&mut enabled, t!("rewind.enable")).changed() {
                    app.set_rewind_enabled(enabled);
                }
                let mut overlay = app.rewind_config.overlay();
                if ui
                    .checkbox(&mut overlay, t!("rewind.overlay_toggle"))
                    .changed()
                {
                    let outcome = app.rewind_config.set_overlay(overlay);
                    app.note_commit(outcome);
                }
                ui.horizontal(|ui| {
                    ui.label(t!("rewind.depth"));
                    let mut depth = app.rewind_config.depth_seconds();
                    let response = ui.add(
                        egui::Slider::new(&mut depth, MIN_DEPTH_SECONDS..=MAX_DEPTH_SECONDS)
                            .suffix(t!("rewind.seconds_suffix")),
                    );
                    if depth != app.rewind_config.depth_seconds() {
                        app.set_rewind_depth(depth);
                    }
                    // Like Output Gain: live while dragging, persisted once.
                    if response.drag_stopped() || response.lost_focus() {
                        let outcome = app.rewind_config.commit_depth();
                        app.note_commit(outcome);
                    }
                });
                let megabytes = app.rewind_memory_estimate() as f64 / (1024.0 * 1024.0);
                ui.label(t!(
                    "rewind.memory_estimate",
                    megabytes = format!("{megabytes:.1}")
                ));
                ui.separator();
                ui.heading(t!("rewind.pad_section"));
                for command in RewindCommand::ALL {
                    app.rewind_binding_row(ui, command, BindingKind::Gamepad, has_pad);
                }
                ui.separator();
                ui.heading(t!("rewind.keyboard_section"));
                ui.label(t!("rewind.keyboard_hint"));
                for command in RewindCommand::ALL {
                    app.rewind_binding_row(ui, command, BindingKind::Keyboard, has_pad);
                }
                ui.separator();
                ui.horizontal(|ui| {
                    if ui.button(t!("rewind.reset_defaults")).clicked() {
                        let outcome = app.rewind_config.reset_defaults();
                        app.note_commit(outcome);
                        app.config.capture = None;
                        app.rewind_notice = None;
                        app.load.set_rewind_depth(app.rewind_config.depth_seconds());
                    }
                    if ui.button(t!("rewind.close")).clicked() {
                        *close_requested = true;
                    }
                });
            },
        );
        // The depth slider persists when its interaction ends; a window
        // closed mid-interaction abandons the staged preview and puts
        // the settled depth back on the running buffer.
        if !self.config.is_showing(ConfigWindow::Rewind) && self.rewind_config.has_staged_depth() {
            self.rewind_config.cancel_depth_preview();
            self.load
                .set_rewind_depth(self.rewind_config.depth_seconds());
        }
    }

    /// Estimated Rewind Buffer bytes at the configured depth: the live
    /// buffer's own mean snapshot size when a machine runs, the nominal size
    /// otherwise.
    fn rewind_memory_estimate(&self) -> usize {
        match &self.load {
            LoadState::Running { rewind, .. } => rewind.estimated_bytes(),
            LoadState::Empty { .. } => rewind::estimated_bytes(
                self.rewind_config.capacity(),
                rewind::NOMINAL_SNAPSHOT_BYTES,
            ),
        }
    }

    /// One Rewind binding row: the command label, its pad or keyboard cell
    /// and Clear. Clicking an armed cell cancels its capture.
    fn rewind_binding_row(
        &mut self,
        ui: &mut Ui,
        command: RewindCommand,
        kind: BindingKind,
        has_pad: bool,
    ) {
        let request = kind.rewind_capture(command);
        ui.horizontal(|ui| {
            ui.add_sized([96.0, 20.0], egui::Label::new(command.label()));
            let armed = self.config.capture == Some(request);
            let bound = match kind {
                BindingKind::Keyboard => self
                    .rewind_config
                    .key_binding(command)
                    .map(|key| key.name().to_owned()),
                BindingKind::Gamepad => self
                    .rewind_config
                    .pad_binding(command)
                    .and_then(gamepad_button_name)
                    .map(str::to_owned),
            };
            let cell = if armed {
                match (kind, has_pad) {
                    (BindingKind::Keyboard, _) => t!("rewind.press_key").into_owned(),
                    (BindingKind::Gamepad, false) => t!("rewind.no_gamepad_capture").into_owned(),
                    (BindingKind::Gamepad, true) => t!("rewind.press_pad_button").into_owned(),
                }
            } else {
                bound.unwrap_or_else(|| t!("rewind.unbound").into_owned())
            };
            if ui.selectable_label(armed, cell).clicked() {
                if armed {
                    self.config.capture = None;
                } else {
                    self.config.capture = Some(request);
                }
                self.rewind_notice = None;
            }
            if ui.small_button(t!("rewind.clear")).clicked() {
                let outcome = kind.clear_rewind(&mut self.rewind_config, command);
                self.note_commit(outcome);
                if armed {
                    self.config.capture = None;
                }
                self.rewind_notice = None;
            }
            if let Some((notice_command, notice_kind, notice)) = &self.rewind_notice
                && *notice_command == command
                && *notice_kind == kind
            {
                ui.colored_label(Color32::RED, notice.text());
            }
        });
    }

    /// Draw a config window and close the shared config state when its
    /// title-bar close button or its Close button dismisses it. `body` draws
    /// the contents and may set `close_requested`.
    fn show_config_window(
        &mut self,
        ui: &mut Ui,
        window: ConfigWindow,
        title: &str,
        body: impl FnOnce(&mut Self, &mut Ui, &mut bool),
    ) {
        let mut open = self.config.is_showing(window);
        let mut close_requested = false;
        egui::Window::new(title)
            .open(&mut open)
            .collapsible(false)
            .resizable(false)
            .show(ui.ctx(), |ui| body(self, ui, &mut close_requested));
        if close_requested {
            open = false;
        }
        if !open {
            self.config.close();
        }
    }

    /// The Config > Font... window: a filter box, the installed family list,
    /// a size slider, preview text, and Cancel/Accept. The draft restyles the
    /// whole UI live; only Accept persists it.
    fn show_font_window(&mut self, ui: &mut Ui) {
        if !self.font_window.is_open() {
            return;
        }
        // Discovery is lazy: it runs the first time the window is shown and
        // the database stays cached on the app afterwards.
        let families = self.system_fonts().families();
        let mut open = true;
        let mut cancel_requested = false;
        let mut accept_requested = false;
        let mut chosen_family: Option<String> = None;
        egui::Window::new(t!("font_window.title"))
            .open(&mut open)
            .collapsible(false)
            .resizable(false)
            .show(ui.ctx(), |ui| {
                let mut size = self.font_window.draft().size;
                if ui
                    .add(
                        egui::Slider::new(&mut size, font::MIN_BASE_SIZE..=font::MAX_BASE_SIZE)
                            .text(t!("font_window.size")),
                    )
                    .changed()
                {
                    self.font_window.choose_size(size);
                    // The styles are applied at the start of the next pass.
                    ui.ctx().request_repaint();
                }
                ui.separator();
                ui.horizontal(|ui| {
                    ui.label(t!("font_window.family"));
                    ui.add(
                        egui::TextEdit::singleline(&mut self.font_filter)
                            .hint_text(t!("font_window.filter_placeholder")),
                    );
                });
                egui::ScrollArea::vertical()
                    .max_height(180.0)
                    .show(ui, |ui| {
                        for family in families
                            .iter()
                            .filter(|family| font::matches_filter(family, &self.font_filter))
                        {
                            let selected =
                                self.font_window.draft().family.as_deref() == Some(family.as_str());
                            if ui.selectable_label(selected, family).clicked() {
                                chosen_family = Some(family.clone());
                            }
                        }
                    });
                ui.separator();
                ui.label(t!("font_window.preview"));
                ui.heading(t!("font_window.preview_heading"));
                ui.label(t!("font_window.preview_body"));
                ui.small(t!("font_window.preview_small"));
                ui.monospace(t!("font_window.preview_monospace"));
                ui.separator();
                ui.horizontal(|ui| {
                    if ui.button(t!("font_window.cancel")).clicked() {
                        cancel_requested = true;
                    }
                    if ui.button(t!("font_window.accept")).clicked() {
                        accept_requested = true;
                    }
                });
            });
        if let Some(family) = chosen_family {
            self.font_window.choose_family(Some(family));
            ui.ctx().request_repaint();
        }
        // The title bar's close button behaves like Cancel: a draft is never
        // persisted by merely closing the window.
        if !open || cancel_requested {
            self.font_window.cancel();
            ui.ctx().request_repaint();
        } else if accept_requested && let Some(accepted) = self.font_window.accept() {
            let outcome = self.font.set(accepted);
            self.note_commit(outcome);
            ui.ctx().request_repaint();
        }
    }

    /// The Config > Audio... window: non-modal live playback settings. Unlike
    /// the Input/Hotkeys/Rewind windows it never pauses emulation or suppresses
    /// input, and it is independent of the APU Monitor.
    fn show_audio_window(&mut self, ui: &mut Ui) {
        if !self.audio_window_open {
            return;
        }
        let mut open = true;
        egui::Window::new(t!("audio_window.title"))
            .open(&mut open)
            .collapsible(false)
            .resizable(false)
            .default_size([360.0, 280.0])
            .show(ui.ctx(), |ui| {
                // Live while dragging (the in-memory value applies every
                // frame), persisted only when the interaction ends.
                let mut gain = self.audio_config.gain();
                let response = ui.add(
                    egui::Slider::new(&mut gain, audio::MIN_GAIN..=audio::MAX_GAIN)
                        .text(t!("audio_window.gain"))
                        .fixed_decimals(2),
                );
                if gain != self.audio_config.gain() {
                    self.audio_config.preview_gain(gain);
                }
                if response.drag_stopped() || response.lost_focus() {
                    let outcome = self.audio_config.commit_gain();
                    self.note_commit(outcome);
                }
                ui.separator();
                // The APU Sample Rate applies immediately: a running game is
                // swapped to a machine and stream at the new rate in one
                // transaction, and a failure leaves the applied rate (and so
                // this dropdown) unchanged.
                ui.horizontal(|ui| {
                    ui.label(t!("audio_window.sample_rate"));
                    let mut sample_rate = self.audio_config.sample_rate();
                    egui::ComboBox::from_id_salt("audio_sample_rate")
                        .selected_text(format!("{sample_rate} Hz"))
                        .show_ui(ui, |ui| {
                            for offered in OFFERED_SAMPLE_RATES {
                                ui.selectable_value(
                                    &mut sample_rate,
                                    offered,
                                    format!("{offered} Hz"),
                                );
                            }
                        });
                    if sample_rate != self.audio_config.sample_rate() {
                        self.set_sample_rate(sample_rate);
                    }
                });
                ui.separator();
                ui.label(t!("audio_window.stereo"));
                // The Stereo section holds both mutually exclusive strategies:
                // the core's per-channel mix and the sink-side widener.
                let mut mix = self.audio_config.stereo_mix_enabled();
                if ui
                    .checkbox(&mut mix, t!("audio_window.stereo_mix"))
                    .changed()
                {
                    self.set_stereo_effect(if mix {
                        StereoEffect::StereoMix
                    } else {
                        StereoEffect::Mono
                    });
                }
                let widener_available = !self.audio_config.stereo_mix_enabled();
                ui.add_enabled_ui(widener_available, |ui| {
                    // Toggling reopens the stream for the widener's device
                    // config; the slider applies live and persists when the
                    // interaction ends, matching Output Gain.
                    let mut enabled = self.audio_config.stereo_enabled();
                    if ui
                        .checkbox(&mut enabled, t!("audio_window.stereo_widener"))
                        .changed()
                    {
                        self.set_stereo_effect(if enabled {
                            StereoEffect::Widener
                        } else {
                            StereoEffect::Mono
                        });
                    }
                    let mut width = self.audio_config.stereo_width();
                    let response = ui.add_enabled(
                        self.audio_config.stereo_enabled(),
                        egui::Slider::new(&mut width, MIN_STEREO_WIDTH..=MAX_STEREO_WIDTH)
                            .text(t!("audio_window.stereo_width"))
                            .fixed_decimals(2),
                    );
                    if width != self.audio_config.stereo_width() {
                        self.audio_config.preview_stereo_width(width);
                        let effective = self.audio_config.effective_width();
                        self.audio.set_stereo_width(effective);
                    }
                    if response.drag_stopped() || response.lost_focus() {
                        let outcome = self.audio_config.commit_stereo_width();
                        self.note_commit(outcome);
                    }
                });
            });
        if !open {
            self.audio_window_open = false;
            // Closing mid-drag abandons the staged previews: the settled
            // gain and width apply again, with nothing written.
            self.audio_config.cancel_gain_preview();
            self.audio_config.cancel_stereo_width_preview();
            let effective = self.audio_config.effective_width();
            self.audio.set_stereo_width(effective);
        }
    }

    /// The display label of one enumerated Adapter: name, backend and
    /// device type, plus the PCI bus ID where the backend reports
    /// one (two identical models are told apart by it).
    fn adapter_label(identity: &AdapterIdentity) -> String {
        let device_type_key = device_type_label_key(identity.device_type);
        let mut label = format!(
            "{} \u{2014} {:?} \u{2014} {}",
            identity.name,
            identity.backend,
            t!(device_type_key.as_str())
        );
        if !identity.pci_bus_id.is_empty() {
            label.push_str(&format!(" \u{2014} {}", identity.pci_bus_id));
        }
        label
    }

    /// The Config > GPU... window: the Adapter Selection, saved the
    /// moment a row is clicked (there is no live preview to apply or
    /// cancel, because the device is created once at startup). Like
    /// the Audio window it is non-modal: it never pauses emulation
    /// or suppresses controller input.
    fn show_gpu_window(&mut self, ui: &mut Ui) {
        if !self.gpu_window_open {
            return;
        }
        let mut open = true;
        let mut chosen: Option<AdapterSelection> = None;
        egui::Window::new(t!("gpu_window.title"))
            .open(&mut open)
            .collapsible(false)
            .resizable(false)
            .default_size([420.0, 300.0])
            .show(ui.ctx(), |ui| {
                match &self.adapter_in_use {
                    Some(identity) => {
                        ui.label(t!(
                            "gpu_window.in_use",
                            adapter = Self::adapter_label(identity)
                        ));
                    }
                    None => {
                        ui.label(t!("gpu_window.in_use_none"));
                    }
                }
                ui.separator();
                let current = self.adapter_selection.selection().clone();
                egui::ScrollArea::vertical()
                    .max_height(220.0)
                    .show(ui, |ui| {
                        if ui
                            .radio(
                                current == AdapterSelection::Automatic,
                                t!("gpu_window.automatic"),
                            )
                            .clicked()
                        {
                            chosen = Some(AdapterSelection::Automatic);
                        }
                        for adapter in &self.adapters {
                            let selection = AdapterSelection::Explicit(adapter.identity.clone());
                            if ui
                                .radio(current == selection, Self::adapter_label(&adapter.identity))
                                .clicked()
                            {
                                chosen = Some(selection);
                            }
                        }
                    });
                let effective = chosen.clone().unwrap_or(current);
                if restart_required(
                    &effective,
                    &self.adapters,
                    self.adapter_in_use.as_ref(),
                    adapter::automatic_power_preference(),
                ) {
                    ui.separator();
                    ui.label(t!("gpu_window.restart_required"));
                }
            });
        if !open {
            self.gpu_window_open = false;
        }
        if let Some(selection) = chosen {
            let outcome = self.adapter_selection.set(selection);
            self.note_commit(outcome);
        }
    }

    /// The Config > APU Monitor... window: a non-modal, live scope that
    /// keeps emulation running (unlike the Input window). Its open state is
    /// runtime-only; closing it drops the core trace and clears history.
    fn show_apu_monitor(&mut self, ui: &mut Ui) {
        if !self.monitor.is_open() {
            return;
        }
        let mut open = true;
        egui::Window::new(t!("apu_monitor.title"))
            .open(&mut open)
            .collapsible(false)
            .resizable(true)
            .default_size([480.0, 620.0])
            .show(ui.ctx(), |ui| {
                let mut frozen = self.monitor.is_frozen();
                if ui.checkbox(&mut frozen, t!("apu_monitor.freeze")).changed() {
                    self.monitor.set_frozen(frozen);
                }
                ui.separator();
                self.draw_apu_monitor(ui);
            });
        if !open {
            self.monitor.set_open(false);
        }
    }

    /// Draw the channel graphs from the machine's active trace. Read-only:
    /// the trace serves two slices, so drawing copies nothing.
    fn draw_apu_monitor(&self, ui: &mut Ui) {
        let trace = match &self.load {
            LoadState::Running { machine, .. } => machine.mcu().apu_trace(),
            LoadState::Empty { .. } => None,
        };
        let Some(trace) = trace else {
            ui.label(t!("apu_monitor.no_trace"));
            return;
        };
        egui::ScrollArea::vertical()
            .auto_shrink([false, false])
            .show(ui, |ui| {
                for channel in ApuTraceChannel::ALL {
                    let ring = trace.channel(channel);
                    let (oldest, newest) = ring.slices();
                    draw_step_graph(ui, channel, oldest, newest);
                }
                // The mixed ring is fed from the same frames as the channel
                // rings, so all six graphs share one time window.
                let mixed = self.monitor.mixed();
                let (oldest, newest) = mixed.slices();
                debug_assert_eq!(oldest.len() + newest.len(), mixed.len());
                draw_line_graph(
                    ui,
                    &t!("apu_monitor.mixed"),
                    mixed.extremes(),
                    oldest,
                    newest,
                );
            });
    }

    /// The Pad Pin dropdown for one controller: Automatic, every connected
    /// pad, and the current pin's label even while that pad is absent.
    fn pin_selector(&mut self, ui: &mut Ui, port: PadPort, connected: &[ConnectedPad]) {
        let current = self.input.pin(port).cloned();
        let selected_text = current.as_ref().map_or_else(
            || t!("input.automatic").into_owned(),
            |pin| pad_label(&pin.name, pin.uuid),
        );
        ui.horizontal(|ui| {
            ui.label(t!("input.pad"));
            egui::ComboBox::from_id_salt(("pad_pin", port.index()))
                .selected_text(selected_text)
                .show_ui(ui, |ui| {
                    if ui
                        .selectable_label(current.is_none(), t!("input.automatic"))
                        .clicked()
                    {
                        self.change_pin(port, None);
                    }
                    for pad in connected {
                        let selected = current.as_ref().is_some_and(|pin| pin.uuid == pad.uuid);
                        let name = pad_label(&pad.name, pad.uuid);
                        let label = match pad.port {
                            Some(assigned) if assigned != port => t!(
                                "input.pad_on_controller",
                                name = name,
                                port = assigned.number()
                            )
                            .into_owned(),
                            _ => name,
                        };
                        if ui.selectable_label(selected, label).clicked() {
                            self.change_pin(
                                port,
                                Some(PadPin {
                                    uuid: pad.uuid,
                                    name: pad.name.clone(),
                                }),
                            );
                        }
                    }
                });
        });
        if let Some((notice_port, notice)) = &self.pin_notice
            && *notice_port == port
        {
            ui.colored_label(Color32::RED, notice.text());
        }
    }

    /// Apply one pin change, keeping the refusal next to the port it was made
    /// on. The adapter reconciles on the next poll, which reserves or frees
    /// the slot.
    fn change_pin(&mut self, port: PadPort, pin: Option<PadPin>) {
        match self.input.set_pin(port, pin) {
            Ok(()) => {
                self.pin_notice = None;
                let outcome = self.input.last_commit().clone();
                self.note_commit(outcome);
            }
            Err(owner) => {
                self.pin_notice = Some((port, Notice::PadPinned { port: owner }));
            }
        }
    }

    /// One NES button's row: name, keyboard cell, gamepad cell. Turbo rows
    /// reuse the cells for the Turbo slots.
    fn binding_row(
        &mut self,
        ui: &mut Ui,
        target: BindingTarget,
        pad_names: &[Option<String>; PadPort::ALL.len()],
    ) {
        ui.horizontal(|ui| {
            ui.add_sized([64.0, 20.0], egui::Label::new(target.label()));
            self.binding_cell(ui, target, BindingKind::Keyboard, pad_names);
            self.binding_cell(ui, target, BindingKind::Gamepad, pad_names);
            if let Some((notice_target, notice)) = &self.capture_notice
                && *notice_target == target
            {
                ui.colored_label(Color32::RED, notice.text());
            }
        });
    }

    /// One editable binding cell: click to arm capture, Clear to unbind. A
    /// gamepad cell only offers capture when the target port has a pad.
    fn binding_cell(
        &mut self,
        ui: &mut Ui,
        target: BindingTarget,
        kind: BindingKind,
        pad_names: &[Option<String>; PadPort::ALL.len()],
    ) {
        let armed = self.config.capture == Some(CaptureRequest::Input(Capture { target, kind }));
        let has_pad = pad_names[target.port().index()].is_some();
        let bound = match (kind, target) {
            (BindingKind::Keyboard, BindingTarget::Normal { port, button }) => self
                .input
                .keyboard_binding(port, button)
                .map(|key| key.name().to_owned()),
            (BindingKind::Keyboard, BindingTarget::Turbo { port, button }) => self
                .input
                .turbo_keyboard_binding(port, button)
                .map(|key| key.name().to_owned()),
            (BindingKind::Keyboard, BindingTarget::Speed(speed_kind)) => self
                .input
                .speed_keyboard_binding(speed_kind)
                .map(|key| key.name().to_owned()),
            (BindingKind::Gamepad, BindingTarget::Normal { port, button }) => self
                .input
                .gamepad_binding(port, button)
                .and_then(gamepad_button_name)
                .map(str::to_owned),
            (BindingKind::Gamepad, BindingTarget::Turbo { port, button }) => self
                .input
                .turbo_gamepad_binding(port, button)
                .and_then(gamepad_button_name)
                .map(str::to_owned),
            (BindingKind::Gamepad, BindingTarget::Speed(speed_kind)) => self
                .input
                .speed_gamepad_binding(speed_kind)
                .and_then(gamepad_button_name)
                .map(str::to_owned),
        };
        let cell = match kind {
            BindingKind::Keyboard if armed => t!("input.press_key").into_owned(),
            BindingKind::Gamepad if armed && !has_pad => {
                t!("input.no_gamepad_capture").into_owned()
            }
            BindingKind::Gamepad if armed => t!("input.press_pad_button").into_owned(),
            _ => bound.unwrap_or_else(|| t!("input.unbound").into_owned()),
        };
        if ui.selectable_label(armed, cell).clicked() {
            self.config.capture = Some(CaptureRequest::Input(Capture { target, kind }));
            self.capture_notice = None;
        }
        if ui.small_button(t!("input.clear")).clicked() {
            let outcome = match (kind, target) {
                (BindingKind::Keyboard, BindingTarget::Normal { port, button }) => {
                    self.input.clear_keyboard(port, button)
                }
                (BindingKind::Keyboard, BindingTarget::Turbo { port, button }) => {
                    self.input.clear_turbo_keyboard(port, button)
                }
                (BindingKind::Keyboard, BindingTarget::Speed(speed_kind)) => {
                    self.input.clear_speed_keyboard(speed_kind)
                }
                (BindingKind::Gamepad, BindingTarget::Normal { port, button }) => {
                    self.input.clear_gamepad(port, button)
                }
                (BindingKind::Gamepad, BindingTarget::Turbo { port, button }) => {
                    self.input.clear_turbo_gamepad(port, button)
                }
                (BindingKind::Gamepad, BindingTarget::Speed(speed_kind)) => {
                    self.input.clear_speed_gamepad(speed_kind)
                }
            };
            self.note_commit(outcome);
            if armed {
                self.config.capture = None;
            }
            self.capture_notice = None;
        }
    }
}

/// Why a controller key capture is refused: an unmodified hotkey already owns
/// the key. Modified hotkeys may share the base key with a controller Binding.
fn controller_capture_conflict(hotkeys: &HotkeysConfig, key: egui::Key) -> Option<Notice> {
    hotkeys
        .unmodified_owner(key)
        .map(|command| Notice::KeyBoundToHotkey {
            key: key.name().to_owned(),
            command,
        })
}

/// Why a hotkey capture is refused: an unmodified hotkey would collide with a
/// controller Binding (normal or Turbo on either port, or Player 1
/// Playback Speed). A modified hotkey is reserved for hotkeys and may
/// share the base key.
fn hotkey_capture_conflict(input: &InputConfig, hotkey: Hotkey, is_mac: bool) -> Option<Notice> {
    if hotkey.modifiers.is_modified() {
        return None;
    }
    input
        .keyboard_owner(hotkey.key)
        .map(|target| Notice::HotkeyBoundToController {
            hotkey: hotkey.format(is_mac),
            target,
        })
}

impl App for NesGuiApp {
    /// eframe runs no `ui` pass while the window is hidden or minimized, but
    /// still calls `logic` for a requested repaint: the only chance to
    /// release the idle assertion when the game is minimized.
    fn logic(&mut self, ctx: &egui::Context, frame: &mut eframe::Frame) {
        // An OS window close is an exit trigger too (issue #408):
        // capture before the close lands, whatever surface is open.
        // `on_exit` below remains the backstop.
        if ctx.input(|input| input.viewport().close_requested()) {
            self.capture_for_exit();
        }
        self.sync_idle_inhibition(frame);
    }

    /// eframe's shutdown hook: the backstop exit capture, for a
    /// window close that never passed through File > Exit.
    fn on_exit(&mut self) {
        self.capture_for_exit();
    }

    fn ui(&mut self, ui: &mut Ui, frame: &mut eframe::Frame) {
        // Derive every text style from one size before drawing: the menu bar,
        // the Font window and the status bar are separate Uis, so only a
        // global style reaches all of them. The draft previews while the Font
        // window is open; otherwise the accepted size applies.
        font::apply(
            ui.ctx(),
            self.font_window.preview_size(self.font.base_size()),
        );
        self.sync_preview_font(ui.ctx());

        // Capture only feeds from a pass that started with a config window
        // open: the click/key that opened it must not also arm or bind a cell.
        let config_was_open = self.config.is_open();
        // This pass's focus and pointer, read once: the Zapper aim
        // gate and the unfocused-input drop share the focus snapshot.
        let focused = ui.ctx().input(|state| state.focused);
        let pointer_pos = ui.ctx().pointer_hover_pos();
        self.zapper_pointer = pointer_pos;
        self.zapper_focused = focused;
        // Fullscreen hides the chrome; an OS- or window-manager-initiated
        // exit flips the viewport flag and the next pass draws it again.
        let fullscreen = Self::is_fullscreen(ui.ctx());
        // This pass's geometry and pointer-over-GUI snapshots: the
        // cached presented rect is stale (off-screen/no-fire) while
        // its stamp differs from this pass's, and the one live gate
        // closes while the pointer rests on a GUI surface.
        self.geometry_stamp = Some(FrameGeometryStamp {
            viewport: ui.ctx().viewport_rect(),
            pixels_per_point: ui.ctx().pixels_per_point(),
            zoom: self.zoom.zoom(),
            fullscreen,
        });
        self.zapper_pointer_over_gui =
            pointer_pos.is_some_and(|pos| pointer_over_gui_surface(ui.ctx(), pos));
        // Leaving fullscreen puts back the windowed size tracked on earlier
        // windowed passes, however it was left. One pass later, so the
        // viewport has already left fullscreen when the size command lands.
        if let Some(size) = self
            .windowed_size
            .observe(fullscreen, ui.ctx().viewport_rect().size())
        {
            ui.ctx().send_viewport_cmd(ViewportCommand::InnerSize(size));
        }
        // A popup open at the start of this pass consumes `Escape` when egui
        // closes it, so the same press must not also leave fullscreen.
        let popup_was_open = menu_popup_open(ui.ctx());
        // Track the primary button and pull the Zapper trigger on a
        // fresh press inside the picture. This runs before menu,
        // config and freeze handling so every pass's press/release
        // events are seen exactly once, whatever path the rest of
        // the pass takes; the firing gate itself is decided from
        // pass-start state inside.
        self.update_zapper_trigger(ui.ctx(), focused, popup_was_open);
        // The config surface that consumed `Escape` this pass, if any: the
        // decision is taken before `handle_key_capture` closes a window.
        let escape_consumed_by_config = self.config.consumes_escape();
        if fullscreen {
            self.show_floating_menu(ui.ctx(), popup_was_open);
        } else {
            self.menu_bar_rect = None;
            self.show_menu(ui);
        }

        if config_was_open {
            self.handle_key_capture(ui);
        } else {
            self.handle_hotkeys(ui);
        }
        self.handle_escape_fullscreen(ui, popup_was_open, escape_consumed_by_config);

        // No per-frame repair pass: every freeze transition (reset,
        // load, Home open/close, Rewind end) finishes its input side
        // at its own site through the freeze owner, so the derived
        // live/frozen state is already correct when input is routed.

        if !config_was_open && self.config.is_open() {
            self.handle_config_opened();
        }
        self.handle_focus_loss(focused);

        // Poll pads once per pass while a machine is loaded or a config
        // window is open (capture needs fresh pad state). Held-state diffing,
        // hotplug and disconnect releases all happen in the adapter; while the
        // window is open its edges are generated but suppressed with all other
        // emulator input.
        let capturing_pad = self.config.capture.is_some_and(CaptureRequest::wants_pad);
        let mut pad_edges = Vec::new();
        let mut turbo_edges = Vec::new();
        let mut turbo_clears = Vec::new();
        let mut speed_edges = Vec::new();
        let mut pad_rewind = gamepad::PadRewind::default();
        if (self.config.is_open() || matches!(self.load, LoadState::Running { .. }))
            && let Some(gamepads) = &mut self.gamepads
        {
            let poll = gamepads.poll(&self.input, &self.rewind_config, capturing_pad);
            pad_edges = poll.edges;
            turbo_edges = poll.turbo;
            turbo_clears = poll.turbo_clears;
            speed_edges = poll.speed;
            pad_rewind = poll.rewind;
            if capturing_pad {
                self.handle_gamepad_capture(poll.presses);
            }
        }

        if self.config.is_showing(ConfigWindow::Input) {
            self.show_input_window(ui);
        }
        if self.config.is_showing(ConfigWindow::Hotkeys) {
            self.show_hotkeys_window(ui);
        }
        if self.config.is_showing(ConfigWindow::Rewind) {
            self.show_rewind_window(ui);
        }
        self.show_font_window(ui);
        self.show_audio_window(ui);
        self.show_gpu_window(ui);
        self.show_apu_monitor(ui);
        // Enable the tap only while the monitor is open; enabling is
        // idempotent, closing drops the trace and its history.
        sync_apu_trace(&mut self.load, &self.monitor);

        let config_open = self.config.is_open();
        if config_open {
            self.aim_zapper_offscreen();
            // Suppressed input still changes pad held state. Keep the release
            // edges so closing the window cannot strand a pressed button.
            self.config.suppress(pad_edges);
            for port in turbo_clears {
                let releases = self.turbo.clear_port(port);
                self.load.forward_pad_edges(releases);
            }
            self.apply_speed_edges_while_frozen(speed_edges);
            // Continuous repaint keeps a gamepad/key capture responsive.
            ui.ctx().request_repaint();
        } else {
            if config_was_open {
                self.handle_config_closed();
            }

            // Rewind Mode is modal over Controller 1's pad and the modal
            // keys: Y or the Rewind key enters or steps, A or Commit resumes,
            // B or Cancel returns. Every other controller edge is suppressed
            // while it is active, and the pass that enters or leaves is
            // suppressed too, so the same A/B press never reaches the NES
            // controller.
            let was_rewinding = self.load.rewind_active();
            // The Rewind key also enters from normal play; Commit and Cancel
            // are dropped there by the routing.
            let key_command = self.rewind_key_command(ui);
            // Only Rewind repeats while held: Commit and Cancel are one-shot.
            let rewind_held = pad_rewind.held || (was_rewinding && self.rewind_key_held(ui));
            let rewinding = RewindInput::route(
                was_rewinding,
                self.rewind_config.enabled(),
                pad_rewind.pressed,
                key_command,
                rewind_held,
            );
            // A user Pause is a second freeze beside Rewind Mode (never
            // both at once): its pass is handled the same way, suppressing
            // every controller edge. Rewind entry refused itself above
            // via `enter_rewind`, so no RWD routing reaches the machine.
            let paused = self.load.is_paused();
            let mut handled = was_rewinding || paused || self.freeze.is_frozen();
            if was_rewinding {
                match rewinding.command {
                    Some(RewindCommand::Rewind) => {
                        self.load.step_rewind();
                    }
                    Some(RewindCommand::Commit) if self.load.commit_rewind() => {
                        self.finish_rewind();
                    }
                    Some(RewindCommand::Cancel) if self.load.cancel_rewind() => {
                        self.finish_rewind();
                    }
                    _ => {}
                }
                // Holding Y keeps scrubbing; release stops at once.
                if self.load.rewind_active() {
                    if rewinding.held {
                        self.load.hold_rewind(Instant::now());
                    } else {
                        self.load.release_rewind_hold();
                    }
                }
            } else if rewinding.enters && !self.freeze.is_frozen() && self.load.enter_rewind() {
                self.begin_rewind();
                handled = true;
            }

            if handled {
                self.aim_zapper_offscreen();
                // Frozen (Rewind Mode or user Pause): keep polling the pad
                // and forward nothing to the machine this pass. Pad losses
                // still apply (their releases may never come again); Turbo
                // engagements reconcile against the still-held state on
                // exit. A user Pause requests no repaint here — paused is
                // treated exactly like halted (no periodic repaint), so a
                // pad loss is picked up on the next event-driven pass,
                // while Rewind keeps polling for its modal commands.
                self.apply_turbo_edges_while_frozen(turbo_edges, turbo_clears);
                self.apply_speed_edges_while_frozen(speed_edges);
                if frozen_pass_repaints(was_rewinding, &self.load) {
                    ui.ctx().request_repaint();
                }
            } else {
                let key_input =
                    ui.input(|state| self.held_keys.route(&state.events, &self.input, false));
                let mut immediate = Vec::new();
                let pending = self.config.take_pending_releases();
                self.feed_edges(pending, &mut immediate);
                self.feed_edges(pad_edges, &mut immediate);
                for edge in turbo_edges {
                    self.apply_turbo_edge(edge);
                }
                self.apply_speed_edges(speed_edges);
                self.drain_key_input(key_input, &mut immediate);
                self.load.forward_pad_edges(immediate);
                self.update_zapper_aim(focused, pointer_pos);

                // Repaints are event- and display-driven; the pacer decides how many
                // emulated frames are actually due so audio production matches the
                // device consuming it. Turbo resolves per frame, never per repaint.
                let now = Instant::now();
                let speed = self.speed.multiplier();
                let due = self.pacer.steps_at(now, speed);
                self.step_frames(due, speed);
            }
        }
        // A freeze (Rewind Mode or user Pause) released held keys. Once
        // every freeze and any config pause are over, re-press the ones
        // still physically down so they work again without a new press,
        // mirroring the pad's re-poll.
        if (self.freeze.pending_key_resume() || self.pending_turbo_resume) && self.freeze.is_live()
        {
            let down = ui.input(|state| state.keys_down.clone());
            self.resume_pending_keys(|key| down.contains(&key));
        }
        // Selecting the Gamepad back after the Zapper suspended Port
        // B's keyboard Hold engagements: reconcile them against the
        // physical keys like a freeze exit (still-down resumes
        // silently, let-go disengages), once no freeze or config pause
        // owns input.
        if self.pending_zapper_turbo_resume && !self.port2_is_zapper() && !self.freeze.is_frozen() {
            self.pending_zapper_turbo_resume = false;
            let down = ui.input(|state| state.keys_down.clone());
            let mut snapshot = self
                .held_keys
                .resume_port_turbo(PadPort::B, |key| down.contains(&key));
            if let Some(gamepads) = &self.gamepads {
                let mut gamepad_snapshot = gamepads.turbo_snapshot();
                gamepad_snapshot.retain_port(PadPort::B);
                snapshot.extend(gamepad_snapshot);
            }
            self.turbo.resume_port(PadPort::B, &snapshot);
        }

        // The status bar is drawn after stepping: a `Stop`/`Halt` result sets
        // its status during the step, and the halted pass requests no further
        // repaint, so drawing it earlier would leave the old text on screen.
        // Fullscreen hides it; a halt, stop or load failure still overlays the
        // picture through `fullscreen_overlay`.
        if !fullscreen {
            Panel::bottom("status_bar").show(ui, |ui| {
                let mut status = palette_status(
                    self.audio.status_text(self.load.status_text()),
                    self.palette.error(),
                );
                if let Some(suffix) = self.turbo.status_suffix() {
                    status.push_str(&suffix);
                }
                if let Some(suffix) = self.speed.status_suffix() {
                    status.push_str(&suffix);
                }
                if let Some(notice) = &self.settings_notice {
                    status.push_str(" | ");
                    status.push_str(notice);
                }
                ui.label(status);
            });
        }

        self.show_frame(ui, fullscreen, frame.wgpu_render_state());

        if self.load.wants_repaint() && !self.config.is_open() && !self.load.rewind_active() {
            ui.ctx()
                .request_repaint_after(self.pacer.time_until_next(Instant::now()));
        }

        // Hold the OS awake exactly while gameplay runs. Stepping stops on
        // halt, config windows and Rewind Mode; `logic` covers minimized.
        self.sync_idle_inhibition(frame);

        // Drawn last so it sits above the menu bar, frame and status bar.
        self.attribution.show(ui.ctx());
    }
}

/// The translated channel name, looked up per channel in the catalog. `DMC`
/// is an abbreviation rather than a word, so both catalogs keep its value
/// verbatim.
fn channel_label(channel: ApuTraceChannel) -> String {
    let label = match channel {
        ApuTraceChannel::Pulse1 => t!("apu_monitor.channel.pulse_1"),
        ApuTraceChannel::Pulse2 => t!("apu_monitor.channel.pulse_2"),
        ApuTraceChannel::Triangle => t!("apu_monitor.channel.triangle"),
        ApuTraceChannel::Noise => t!("apu_monitor.channel.noise"),
        ApuTraceChannel::Dmc => t!("apu_monitor.channel.dmc"),
    };
    label.to_string()
}

/// The mixed graph's extremes readout: one catalog entry around the fixed
/// signed three-decimal numbers, so a translation can reorder the words.
fn extremes_readout(pair: Option<MinMax<f32>>) -> String {
    match pair {
        Some(pair) => t!(
            "apu_monitor.extremes",
            min = format_extreme(pair.min),
            max = format_extreme(pair.max)
        )
        .to_string(),
        None => t!("apu_monitor.extremes_empty").to_string(),
    }
}

/// Paint one sample-and-hold step graph over the shared rolling window.
/// Vertical scale is the channel's raw range, horizontal the full ring.
fn draw_step_graph(ui: &mut Ui, channel: ApuTraceChannel, oldest: &[u8], newest: &[u8]) {
    ui.horizontal(|ui| {
        ui.label(channel_label(channel));
        ui.label(channel.level_range());
    });
    let max = channel.max_level().max(1) as f32;
    draw_decimated(
        ui,
        oldest,
        newest,
        egui::Stroke::new(1.0, Color32::LIGHT_GREEN),
        false,
        |level: u8, rect: &egui::Rect| rect.bottom() - rect.height() * (level as f32 / max),
    );
}

/// Paint one normalized mixed-output graph over the shared rolling window.
/// The vertical axis is fixed to -1.0..=1.0, the mixer's clamped range, with
/// a faint zero line. The readout beside the label reports the signed extremes
/// of the whole ring, so it agrees with the samples the graph represents
/// rather than only the decimated columns.
fn draw_line_graph(
    ui: &mut Ui,
    label: &str,
    extremes: Option<MinMax<f32>>,
    oldest: &[f32],
    newest: &[f32],
) {
    ui.horizontal(|ui| {
        ui.label(label);
        ui.label(extremes_readout(extremes));
    });
    draw_decimated(
        ui,
        oldest,
        newest,
        egui::Stroke::new(1.0, Color32::LIGHT_BLUE),
        true,
        |sample: f32, rect: &egui::Rect| {
            // The mixer clamps to +/-1.0; clamp again so a future change
            // cannot draw outside the graph.
            rect.center().y - sample.clamp(-1.0, 1.0) * rect.height() * 0.5
        },
    );
}

/// Paint one min/max column per pixel column and carry both envelope edges
/// into the next column.
///
/// The graph width bounds the work, not the history length, and every sample
/// lands in exactly one column, so an isolated single-sample spike still
/// reaches its column's `min`/`max` pair. `y_at` maps one value to a pixel row
/// inside the graph rect.
fn draw_decimated<T: Copy + PartialOrd>(
    ui: &mut Ui,
    oldest: &[T],
    newest: &[T],
    stroke: egui::Stroke,
    zero_line: bool,
    y_at: impl Fn(T, &egui::Rect) -> f32,
) {
    let (rect, _response) = ui.allocate_exact_size(
        egui::vec2(ui.available_width(), MONITOR_GRAPH_HEIGHT),
        egui::Sense::hover(),
    );
    let painter = ui.painter_at(rect);
    painter.rect_filled(rect, 0.0, Color32::from_gray(16));
    if zero_line {
        painter.line_segment(
            [
                egui::pos2(rect.left(), rect.center().y),
                egui::pos2(rect.right(), rect.center().y),
            ],
            egui::Stroke::new(1.0, Color32::from_gray(48)),
        );
    }

    let decimated = decimate(oldest, newest, rect.width().max(1.0) as usize);
    let columns = decimated.len();
    if columns == 0 {
        return;
    }
    let x_at =
        |column: usize| rect.left() + rect.width() * ((column as f32 + 0.5) / columns as f32);

    let mut previous: Option<(f32, T, T)> = None;
    for (column, pair) in decimated.enumerate() {
        let x = x_at(column);
        painter.line_segment(
            [
                egui::pos2(x, y_at(pair.min, &rect)),
                egui::pos2(x, y_at(pair.max, &rect)),
            ],
            stroke,
        );
        if let Some((previous_x, previous_min, previous_max)) = previous {
            for value in [previous_min, previous_max] {
                painter.line_segment(
                    [
                        egui::pos2(previous_x, y_at(value, &rect)),
                        egui::pos2(x, y_at(value, &rect)),
                    ],
                    stroke,
                );
            }
        }
        previous = Some((x, pair.min, pair.max));
    }
}

#[cfg(test)]
mod e2e_tests;
#[cfg(test)]
mod tests;
