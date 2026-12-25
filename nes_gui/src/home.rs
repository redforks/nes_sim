//! Home View state and tiles: the full-window library view that replaces
//! the frame area, with Recent Games and Recent Save States tabs.
//!
//! The app (`lib.rs`) owns entering/leaving and the pause it implies;
//! this module owns the view state and the tile widgets.

use std::path::{Path, PathBuf};
use std::time::UNIX_EPOCH;

use eframe::egui::{Image, Sense, TextureHandle, Ui, Vec2};

/// Which Home View tab is showing. The app starts on Recent Games.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum HomeTab {
    RecentGames,
    RecentSaves,
}

impl HomeTab {
    /// The two tabs, in display order.
    pub(crate) const ALL: [Self; 2] = [Self::RecentGames, Self::RecentSaves];

    /// The i18n key for the tab label.
    pub(crate) fn label_key(self) -> &'static str {
        match self {
            Self::RecentGames => "home.tab.recent_games",
            Self::RecentSaves => "home.tab.recent_saves",
        }
    }
}
/// Runtime Home View state: which tab is showing, and whether opening
/// Home View is what paused the machine. The latter decides whether
/// leaving resumes it: a game already paused (or halted) before Home
/// View stays as it was. Runtime-only; never persisted.
#[derive(Clone, Copy, Debug)]
pub(crate) struct HomeState {
    pub(crate) tab: HomeTab,
    pub(crate) paused_by_home: bool,
}

impl HomeState {
    pub(crate) fn new() -> Self {
        Self {
            tab: HomeTab::RecentGames,
            paused_by_home: false,
        }
    }
}

/// Fixed Home tile width, in points.
pub(crate) const TILE_WIDTH: f32 = 168.0;

/// Tile image height: [`TILE_WIDTH`] at the 256x240 frame aspect.
const TILE_IMAGE_HEIGHT: f32 = TILE_WIDTH * 240.0 / 256.0;
/// What a clicked Home tile asks the app to load. The app keeps the
/// load seams (and their pause/registration side-effects); this view
/// only reports the choice.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) enum HomeChoice {
    Rom(PathBuf),
    Save(PathBuf),
    /// Continue this entry's Auto Save (its captured machine state).
    Continue(PathBuf),
}

/// What the user asked for on one Home tile this pass. The app
/// owns acting on it (loading, removing the entry); this view only
/// reports it.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum TileAction {
    /// Load this tile's ROM or Save State (the tile's primary action:
    /// Continue when an Auto Save exists, a fresh ROM load otherwise).
    Open,
    /// Continue this tile's Auto Save (its captured moment).
    Continue,
    /// Replay this tile's ROM: a deliberate fresh load from power-on.
    Replay,
    /// Remove this tile's list entry (and its thumbnail). The
    /// underlying ROM or save file is never touched.
    Remove,
}

/// Which explicit Continue/Replay buttons a tile shows below its
/// datetime. Recent Games tiles with an Auto Save offer both
/// (`ContinueAndReplay`); one with none offers Replay only — never a
/// disabled Continue. Recent Save States tiles offer neither.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum ContinueReplayButtons {
    Hidden,
    ReplayOnly,
    ContinueAndReplay,
}

/// One Home tile: the thumbnail over its title, plus the datetime
/// as a `YYYY-MM-DD HH:MM` local-time line when one is known — the
/// last-loaded stamp on Recent Games tiles, the save file's mtime
/// on Recent Save States tiles — the explicit Continue/Replay
/// buttons its `buttons` selects, and a small always-visible Remove
/// button. The image and the title are both primary-action targets. Returns
/// the action requested this pass, if any. Removal is a plain
/// visible button (not hover-only or a context menu) so it is
/// discoverable and directly clickable.
pub(crate) fn tile(
    ui: &mut Ui,
    thumbnail: &TextureHandle,
    title: &str,
    stamp: Option<u64>,
    buttons: ContinueReplayButtons,
) -> Option<TileAction> {
    let mut action = None;
    ui.vertical(|ui| {
        ui.set_width(TILE_WIDTH);
        let image = Image::from_texture(thumbnail)
            .fit_to_exact_size(Vec2::new(TILE_WIDTH, TILE_IMAGE_HEIGHT))
            .sense(Sense::click());
        if ui.add(image).clicked() {
            action = Some(TileAction::Open);
        }
        if ui.button(title).clicked() {
            action = Some(TileAction::Open);
        }
        if let Some(text) = stamp.and_then(format_local_datetime) {
            ui.label(text);
        }
        if buttons != ContinueReplayButtons::Hidden {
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
        }
        if ui.small_button(rust_i18n::t!("home.remove")).clicked() {
            action = Some(TileAction::Remove);
        }
    });
    action
}

/// A save file's modification time in Unix seconds, when the
/// filesystem reports one. Recent Save States datetimes only:
/// Recent Games stamps come from the successful-load record, never
/// from the ROM file's mtime.
pub(crate) fn file_mtime_secs(path: &Path) -> Option<u64> {
    let modified = std::fs::metadata(path).ok()?.modified().ok()?;
    modified
        .duration_since(UNIX_EPOCH)
        .ok()
        .map(|elapsed| elapsed.as_secs())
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
    fn new_state_starts_on_recent_games_without_pausing() {
        let state = HomeState::new();
        assert_eq!(state.tab, HomeTab::RecentGames);
        assert!(!state.paused_by_home);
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

    #[test]
    fn tab_labels_are_the_spec_terms() {
        assert_eq!(HomeTab::RecentGames.label_key(), "home.tab.recent_games");
        assert_eq!(HomeTab::RecentSaves.label_key(), "home.tab.recent_saves");
        assert_eq!(HomeTab::ALL.len(), 2);
    }
}
