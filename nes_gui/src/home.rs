//! Home View state and tiles: the full-window library view that replaces
//! the frame area, showing only the Recent Games tile grid.
//!
//! The app (`lib.rs`) owns entering/leaving and the pause it implies;
//! this module owns the view state and the tile widgets.
//!
//! The Recent Save States feature was deleted (#412): there is no tab
//! strip and no save-state registry. A pre-existing `recent_saves.txt`
//! in the config directory is orphaned and ignored — never read and
//! never deleted by this app.

use std::path::PathBuf;

use eframe::egui::{Button, Image, Label, Rect, Sense, TextureHandle, Ui, UiBuilder, Vec2, pos2};

/// The removal asking to be confirmed: the Recent ROMs entry's path
/// and its display name (the dialog names the game). At most one
/// exists at a time while Home View is shown.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct PendingRemove {
    pub(crate) path: PathBuf,
    pub(crate) title: String,
}

/// Runtime Home View state: whether opening Home View is what paused
/// the machine. That decides whether leaving resumes it: a game
/// already paused (or halted) before Home View stays as it was.
/// Also carries the one pending tile-removal confirmation, if any.
/// Runtime-only; never persisted.
#[derive(Clone, Debug)]
pub(crate) struct HomeState {
    pub(crate) paused_by_home: bool,
    pub(crate) pending_remove: Option<PendingRemove>,
}

impl HomeState {
    pub(crate) fn new() -> Self {
        Self {
            paused_by_home: false,
            pending_remove: None,
        }
    }

    /// Ask to remove one tile: pend its confirmation. A second
    /// request while one is already pending is ignored, so at most
    /// one confirmation modal exists at a time.
    pub(crate) fn request_remove(&mut self, path: PathBuf, title: String) {
        if self.pending_remove.is_none() {
            self.pending_remove = Some(PendingRemove { path, title });
        }
    }

    /// Whether a removal confirmation is currently pending.
    pub(crate) fn has_pending_remove(&self) -> bool {
        self.pending_remove.is_some()
    }

    /// Dismiss the pending confirmation without removing anything.
    pub(crate) fn cancel_remove(&mut self) {
        self.pending_remove = None;
    }

    /// Take the pending confirmation out, e.g. to act on a confirmed
    /// removal.
    pub(crate) fn take_pending_remove(&mut self) -> Option<PendingRemove> {
        self.pending_remove.take()
    }
}

/// Home tile image size, in points: exactly the native 256x240 frame
/// size, at every window size and zoom level (#413).
pub(crate) const TILE_IMAGE_SIZE: Vec2 = Vec2::new(256.0, 240.0);

/// Edge length, in points, of the corner remove icon's hit target:
/// comfortably above a text button's height.
const REMOVE_ICON_SIZE: f32 = 28.0;

/// Inset, in points, between the tile image's top-right corner and
/// the remove icon overlaid on it.
const REMOVE_ICON_MARGIN: f32 = 4.0;

/// The always-visible corner remove glyph.
pub(crate) const REMOVE_ICON: &str = "\u{2715}";

/// Where the remove icon sits over a tile image: its top-right
/// corner, inset by [`REMOVE_ICON_MARGIN`], at a fixed
/// [`REMOVE_ICON_SIZE`] hit target.
pub(crate) fn remove_icon_rect(image_rect: Rect) -> Rect {
    Rect::from_min_size(
        pos2(
            image_rect.max.x - REMOVE_ICON_MARGIN - REMOVE_ICON_SIZE,
            image_rect.min.y + REMOVE_ICON_MARGIN,
        ),
        Vec2::splat(REMOVE_ICON_SIZE),
    )
}
/// What a clicked Home tile asks the app to load. The app keeps the
/// load seams (and their pause/registration side-effects); this view
/// only reports the choice.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) enum HomeChoice {
    Rom(PathBuf),
    /// Continue this entry's Auto Save (its captured machine state).
    Continue(PathBuf),
}

/// What the user asked for on one Home tile this pass. The app
/// owns acting on it (loading, removing the entry); this view only
/// reports it.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum TileAction {
    /// The tile's primary action: Continue when an Auto Save exists,
    /// a fresh ROM load otherwise.
    Open,
    /// Continue this tile's Auto Save (its captured moment).
    Continue,
    /// Replay this tile's ROM: a deliberate fresh load from power-on.
    Replay,
    /// Ask to remove this tile: the caller opens the confirmation
    /// dialog; nothing is deleted yet, and the underlying ROM file
    /// is never touched.
    Remove,
}

/// Which explicit Continue/Replay buttons a tile shows below its
/// datetime. A tile with an Auto Save offers both
/// (`ContinueAndReplay`); one with none offers Replay only — never a
/// disabled Continue.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum ContinueReplayButtons {
    ReplayOnly,
    ContinueAndReplay,
}

/// One Home tile: the thumbnail at exactly [`TILE_IMAGE_SIZE`]
/// (256x240 points, the native frame size) over its title, plus the
/// datetime as a `YYYY-MM-DD HH:MM` local-time line when one is
/// known — the last-loaded stamp (or the Auto Save capture time
/// when it has one) — and the explicit Continue/Replay buttons its
/// `buttons` selects. An always-visible ✕ icon button is
/// overlaid at the thumbnail's top-right corner (not hover-only,
/// with a localized tooltip): clicking it asks to remove this tile
/// and must never trigger the primary action, so the icon is laid
/// out after the image and wins whenever both report a click in
/// the same pass. The image is the primary-action target; the
/// ROM name below it is plain wrapping text. Returns the action
/// requested this pass, if any;
/// acting on `Remove` (opening the confirmation) is the caller's.
pub(crate) fn tile(
    ui: &mut Ui,
    thumbnail: &TextureHandle,
    title: &str,
    stamp: Option<u64>,
    buttons: ContinueReplayButtons,
) -> Option<TileAction> {
    let mut action = None;
    ui.vertical(|ui| {
        ui.set_width(TILE_IMAGE_SIZE.x);
        let image_response = ui.add(
            Image::from_texture(thumbnail)
                .fit_to_exact_size(TILE_IMAGE_SIZE)
                .sense(Sense::click()),
        );
        // The icon overlays the image from a child `Ui` that
        // allocates nothing in this parent: `put` on this `Ui`
        // would advance the vertical cursor to just below the
        // icon, drawing everything after it over the image.
        let mut overlay = ui.new_child(UiBuilder::new().max_rect(image_response.rect));
        let remove_response = overlay
            .put(
                remove_icon_rect(image_response.rect),
                Button::new(REMOVE_ICON).min_size(Vec2::splat(REMOVE_ICON_SIZE)),
            )
            .on_hover_text(rust_i18n::t!("home.remove_tooltip"));
        if remove_response.clicked() {
            action = Some(TileAction::Remove);
        } else if image_response.clicked() {
            action = Some(TileAction::Open);
        }
        // The ROM name is plain text, wrapping within the tile
        // width; only the image above is the primary-action target.
        ui.add(Label::new(title).wrap());
        if let Some(text) = stamp.and_then(format_local_datetime) {
            ui.label(text);
        }
        ui.horizontal(|ui| {
            if buttons == ContinueReplayButtons::ContinueAndReplay
                && ui.button(rust_i18n::t!("home.continue")).clicked()
            {
                action = Some(TileAction::Continue);
            }
            if ui.button(rust_i18n::t!("home.replay")).clicked() {
                action = Some(TileAction::Replay);
            }
        });
    });
    action
}

/// The datetime a Recent Games tile shows: the entry's Auto Save
/// capture time when it has a readable one, else its last-loaded
/// time, else no date at all (a legacy unstamped entry).
pub(crate) fn recent_game_stamp(loaded_at: Option<u64>, captured_at: Option<u64>) -> Option<u64> {
    captured_at.or(loaded_at)
}

/// Format `unix_secs` as `YYYY-MM-DD HH:MM` at a fixed UTC offset,
/// dropping seconds: the Home View date line. Pure and host-timezone
/// independent so the calendar arithmetic is unit-testable at day,
/// month, and year boundaries.
pub(crate) fn format_datetime(unix_secs: u64, utc_offset_secs: i32) -> String {
    let shifted = unix_secs as i64 + i64::from(utc_offset_secs);
    let days = shifted.div_euclid(86_400);
    let secs_of_day = shifted.rem_euclid(86_400);
    let (year, month, day) = civil_from_days(days);
    format!(
        "{year:04}-{month:02}-{day:02} {:02}:{:02}",
        secs_of_day / 3_600,
        (secs_of_day % 3_600) / 60,
    )
}

/// [`format_datetime`] at the system timezone's offset at that
/// instant; `None` only when the instant cannot be represented.
pub(crate) fn format_local_datetime(unix_secs: u64) -> Option<String> {
    Some(format_datetime(unix_secs, local_offset_secs(unix_secs)?))
}

/// The system timezone's UTC offset, in seconds, at `unix_secs`.
fn local_offset_secs(unix_secs: u64) -> Option<i32> {
    let timestamp = jiff::Timestamp::from_second(i64::try_from(unix_secs).ok()?).ok()?;
    let zoned = timestamp.to_zoned(jiff::tz::TimeZone::system());
    Some(zoned.offset().seconds())
}

/// Days since 1970-01-01 to a `(year, month, day)` civil date
/// (Howard Hinnant's algorithm); correct for negative day counts too.
fn civil_from_days(days: i64) -> (i64, u32, u32) {
    let z = days + 719_468;
    let era = if z >= 0 { z } else { z - 146_096 } / 146_097;
    let doe = (z - era * 146_097) as u64;
    let yoe = (doe - doe / 1_460 + doe / 36_524 - doe / 146_096) / 365;
    let year = yoe as i64 + era * 400;
    let doy = doe - (365 * yoe + yoe / 4 - yoe / 100);
    let mp = (5 * doy + 2) / 153;
    let day = (doy - (153 * mp + 2) / 5 + 1) as u32;
    let month = (if mp < 10 { mp + 3 } else { mp - 9 }) as u32;
    (if month <= 2 { year + 1 } else { year }, month, day)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_recent_game_shows_its_auto_save_capture_time_when_it_has_one() {
        assert_eq!(recent_game_stamp(Some(100), Some(200)), Some(200));
        assert_eq!(recent_game_stamp(None, Some(200)), Some(200));
    }

    #[test]
    fn a_recent_game_without_an_auto_save_shows_its_last_loaded_time() {
        assert_eq!(recent_game_stamp(Some(100), None), Some(100));
    }

    #[test]
    fn a_legacy_recent_game_without_either_time_shows_no_date() {
        assert_eq!(recent_game_stamp(None, None), None);
    }

    #[test]
    fn new_state_starts_without_pausing() {
        let state = HomeState::new();
        assert!(!state.paused_by_home);
        assert!(state.pending_remove.is_none());
    }

    #[test]
    fn tile_images_render_at_the_native_frame_size() {
        assert_eq!(TILE_IMAGE_SIZE, Vec2::new(256.0, 240.0));
    }

    #[test]
    fn remove_icon_sits_at_the_images_top_right_with_a_comfortable_hit_target() {
        let image = Rect::from_min_size(pos2(10.0, 20.0), TILE_IMAGE_SIZE);
        let icon = remove_icon_rect(image);
        assert_eq!(icon.width(), 28.0);
        assert_eq!(icon.height(), 28.0);
        assert_eq!(icon.max.x, image.max.x - 4.0);
        assert_eq!(icon.min.y, image.min.y + 4.0);
    }

    #[test]
    fn requesting_removal_keeps_at_most_one_pending_confirmation() {
        let mut state = HomeState::new();
        state.request_remove(PathBuf::from("a.nes"), "a.nes".to_owned());
        state.request_remove(PathBuf::from("b.nes"), "b.nes".to_owned());
        let pending = state.pending_remove.expect("one confirmation is pending");
        assert_eq!(pending.path, PathBuf::from("a.nes"));
        assert_eq!(pending.title, "a.nes");
    }

    #[test]
    fn cancelling_or_taking_removal_clears_the_pending_confirmation() {
        let mut state = HomeState::new();
        state.request_remove(PathBuf::from("a.nes"), "a.nes".to_owned());
        state.cancel_remove();
        assert!(state.pending_remove.is_none());

        state.request_remove(PathBuf::from("a.nes"), "a.nes".to_owned());
        let taken = state
            .take_pending_remove()
            .expect("a confirmation was pending");
        assert_eq!(taken.path, PathBuf::from("a.nes"));
        assert!(state.pending_remove.is_none());
    }

    #[test]
    fn datetime_drops_seconds_and_applies_the_offset() {
        assert_eq!(format_datetime(0, 0), "1970-01-01 00:00");
        assert_eq!(format_datetime(61, 0), "1970-01-01 00:01");
        assert_eq!(format_datetime(0, 8 * 3_600), "1970-01-01 08:00");
        assert_eq!(format_datetime(0, -5 * 3_600), "1969-12-31 19:00");
    }

    #[test]
    fn datetime_crosses_month_and_year_boundaries() {
        // 2026-01-01 00:30 UTC is still 2025 locally at UTC-5.
        assert_eq!(
            format_datetime(1_767_227_400, -5 * 3_600),
            "2025-12-31 19:30"
        );
        // 2026-03-01 00:00 UTC is still February at UTC-1 (2026 is
        // not a leap year, so February ends on the 28th).
        assert_eq!(format_datetime(1_772_323_200, -3_600), "2026-02-28 23:00");
        assert_eq!(format_datetime(1_772_323_200, 0), "2026-03-01 00:00");
    }
}
