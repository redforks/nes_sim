//! Home View state and tiles: the full-window library view that replaces
//! the frame area, with Recent Games and Recent Save States tabs.
//!
//! The app (`lib.rs`) owns entering/leaving and the pause it implies;
//! this module owns the view state and the tile widgets.

use std::path::Path;

use eframe::egui::{Image, Sense, TextureHandle, Ui, Vec2};

use crate::session::rom_display_name;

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
/// One Recent Games tile: the thumbnail (a placeholder until capture
/// lands) over the ROM's file name. The image and the name are both
/// click targets; returns whether either was clicked this pass.
pub(crate) fn game_tile(ui: &mut Ui, thumbnail: &TextureHandle, path: &Path) -> bool {
    let mut clicked = false;
    ui.vertical(|ui| {
        ui.set_width(TILE_WIDTH);
        let image = Image::from_texture(thumbnail)
            .fit_to_exact_size(Vec2::new(TILE_WIDTH, TILE_IMAGE_HEIGHT))
            .sense(Sense::click());
        if ui.add(image).clicked() {
            clicked = true;
        }
        if ui.button(rom_display_name(path)).clicked() {
            clicked = true;
        }
    });
    clicked
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn new_state_starts_on_recent_games_without_pausing() {
        let state = HomeState::new();
        assert_eq!(state.tab, HomeTab::RecentGames);
        assert!(!state.paused_by_home);
    }

    #[test]
    fn tab_labels_are_the_spec_terms() {
        assert_eq!(HomeTab::RecentGames.label_key(), "home.tab.recent_games");
        assert_eq!(HomeTab::RecentSaves.label_key(), "home.tab.recent_saves");
        assert_eq!(HomeTab::ALL.len(), 2);
    }
}
