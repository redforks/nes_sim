//! Shared test helpers for the GUI's unit tests: temp settings stores
//! for filesystem tests, and [`loaded_configs_for_test`], the in-memory
//! config fixture behind both module tests and the `egui_kittest` e2e
//! tests (`crate::e2e_tests`).

use std::path::{Path, PathBuf};

use crate::LoadedConfigs;
use crate::adapter::AdapterSelectionConfig;
use crate::audio::AudioConfig;
use crate::autosave::AutoSaves;
use crate::font::FontConfig;
use crate::hotkeys::HotkeysConfig;
use crate::input::InputConfig;
use crate::interface_theme::InterfaceThemeConfig;
use crate::language::{Language, LanguageConfig};
use crate::palette::PaletteState;
use crate::recent::RecentRoms;
use crate::rewind_settings::RewindConfig;
use crate::thumbnails::Thumbnails;
use crate::video_filter::VideoFilterConfig;
use crate::zoom::ZoomConfig;

/// A unique settings path under the temp dir; the caller removes its
/// directory with [`cleanup`].
pub(crate) fn temp_store(tag: &str) -> PathBuf {
    std::env::temp_dir()
        .join(format!("nes_gui_settings_{}_{tag}", std::process::id()))
        .join("settings.toml")
}

/// A unique settings file under the temp dir holding `body`, cleaned by the
/// caller with [`cleanup`].
pub(crate) fn write_store(tag: &str, body: &str) -> PathBuf {
    let store = temp_store(tag);
    std::fs::create_dir_all(store.parent().unwrap()).unwrap();
    std::fs::write(&store, body).unwrap();
    store
}

pub(crate) fn cleanup(store: &Path) {
    std::fs::remove_dir_all(store.parent().unwrap()).unwrap();
}

/// In-memory configs for tests that build `NesGuiApp` without startup
/// I/O: every config at its default (so its settings `Store` path is
/// `None` and saves are no-ops), English pinned, and no gamepads.
/// Building from these via `NesGuiApp::with_loaded` touches neither the
/// filesystem nor the user's real `settings.toml`.
pub(crate) fn loaded_configs_for_test() -> LoadedConfigs {
    LoadedConfigs {
        recent: RecentRoms::default(),
        thumbnails: Thumbnails::default(),
        autosaves: AutoSaves::default(),
        input: InputConfig::default(),
        hotkeys: HotkeysConfig::default(),
        audio_config: AudioConfig::default(),
        palette: PaletteState::default(),
        font: FontConfig::default(),
        language: Language::English,
        language_config: LanguageConfig::default(),
        interface_theme_config: InterfaceThemeConfig::default(),
        rewind_config: RewindConfig::default(),
        zoom: ZoomConfig::default(),
        video_filter: VideoFilterConfig::default(),
        adapter_selection: AdapterSelectionConfig::default(),
        adapters: Vec::new(),
        adapter_in_use: None,
        gamepads: None,
        gamepad_error: None,
    }
}
