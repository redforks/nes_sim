//! The GUI Interface Theme preference: the shipped
//! [`ThemePreference`] choices (System/Dark/Light for the `nes_gui`
//! chrome only — never the NES picture, which the Video Palette
//! `ColorTheme` owns) and the [`ThemeConfig`] persisted as `[theme]`
//! in the shared `settings.toml`.
//!
//! The persisted value is the framework name spelling (`system`,
//! `dark`, `light`), never a display name or an enum debug name, so a
//! label rename cannot invalidate a saved choice. Unlike language
//! detection, nothing is ever resolved-and-saved at startup: an absent
//! or unusable saved value means System for that launch and the file
//! is left untouched; only an explicit pick writes.

use std::path::PathBuf;

use eframe::egui::{Theme, ThemePreference};
use serde::{Deserialize, Serialize};

use crate::config::{self, Store};

/// Every choice, in menu order (for the Config > Theme submenu).
pub(crate) const ALL: [ThemePreference; 3] = [
    ThemePreference::System,
    ThemePreference::Dark,
    ThemePreference::Light,
];

/// The catalog key for a choice's menu label (translated in both
/// catalogs; the persisted spelling is [`ThemePreference::name`],
/// never this key's text).
pub(crate) fn label_key(preference: ThemePreference) -> &'static str {
    match preference {
        ThemePreference::System => "menu.config.theme.system",
        ThemePreference::Dark => "menu.config.theme.dark",
        ThemePreference::Light => "menu.config.theme.light",
    }
}

/// The catalog key naming the currently detected OS appearance for
/// the System row's hover text, following the framework's own
/// system-hover convention: dark, light, or unknown when the OS
/// appearance cannot be detected. The row's label itself stays the
/// plain stable System label.
pub(crate) fn system_hover_key(system_theme: Option<Theme>) -> &'static str {
    match system_theme {
        Some(Theme::Dark) => "menu.config.theme.system_hover_dark",
        Some(Theme::Light) => "menu.config.theme.system_hover_light",
        None => "menu.config.theme.system_hover_unknown",
    }
}

/// A saved name back to a choice. Spelling is tolerant like
/// `Language::from_tag`: surrounding whitespace is trimmed and case
/// is ignored, but only the canonical names count as saved.
pub(crate) fn from_name(name: &str) -> Option<ThemePreference> {
    let name = name.trim();
    ALL.into_iter()
        .find(|preference| preference.name().eq_ignore_ascii_case(name))
}

/// The persisted theme setting: `[theme] preference`. `store` is where
/// mutations write; it is not part of the file.
#[derive(Debug, Clone, Default, PartialEq, Serialize, Deserialize)]
pub(crate) struct ThemeConfig {
    /// Saved framework name. Missing or unrecognised means System.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(crate) preference: Option<String>,
    #[serde(skip)]
    store: Store,
}

impl ThemeConfig {
    /// Load `[theme]` from the shared settings file, falling back to
    /// defaults. Writes nothing.
    pub(crate) fn load() -> Self {
        Self::load_from(config::settings_path())
    }

    /// The test seam behind [`Self::load`].
    ///
    /// A missing file or section means no saved choice. A present but
    /// unrecognised value logs a warning and means System for this
    /// launch (wrongly-typed and malformed values are already warned
    /// about by the store's section read); the saved text is left
    /// untouched either way. The store is kept so the next explicit
    /// pick writes the file.
    pub(crate) fn load_from(store: Option<PathBuf>) -> Self {
        let store = Store::at(store);
        let mut config = store
            .read_section::<Self>(&["theme"], "theme config")
            .unwrap_or_default();
        if let Some(text) = config
            .preference
            .as_deref()
            .filter(|text| from_name(text).is_none())
        {
            log::warn!(
                "unrecognised theme preference {text:?} in theme config {}; using System for this launch",
                store.path().display()
            );
        }
        config.store = store;
        config
    }

    /// The saved choice, when the stored name is one this build knows.
    pub(crate) fn saved(&self) -> Option<ThemePreference> {
        self.preference.as_deref().and_then(from_name)
    }

    /// The choice to start with: the saved one, or System when nothing
    /// usable is saved. Never persists — the resolved OS appearance is
    /// not frozen into a Dark/Light choice at first run.
    pub(crate) fn preference(&self) -> ThemePreference {
        self.saved().unwrap_or_default()
    }

    /// Choose a preference and persist it. Always writes, including an
    /// explicit System pick when nothing was previously saved.
    pub(crate) fn set(&mut self, preference: ThemePreference) {
        self.preference = Some(preference.name().to_owned());
        self.save();
    }

    fn save(&self) {
        self.store.update_section(&["theme"], self, "theme config");
    }
}

/// Apply a preference to a context at startup and on a menu pick.
/// System follows the OS appearance live with the framework's
/// Dark fallback (`Options::fallback_theme`) when the OS appearance
/// is undetectable; native window decoration sync is the framework's
/// `sync_window_theme`, left enabled.
pub(crate) fn apply(ctx: &eframe::egui::Context, preference: ThemePreference) {
    ctx.set_theme(preference);
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::path::Path;

    /// A unique store path under the temp dir, cleaned by the caller.
    fn temp_store(tag: &str) -> PathBuf {
        std::env::temp_dir()
            .join(format!("nes_gui_theme_{}_{tag}", std::process::id()))
            .join("settings.toml")
    }

    fn write_store(tag: &str, body: &str) -> PathBuf {
        let store = temp_store(tag);
        std::fs::create_dir_all(store.parent().unwrap()).unwrap();
        std::fs::write(&store, body).unwrap();
        store
    }

    fn cleanup(store: &Path) {
        // The missing-file case never creates the directory.
        let _ = std::fs::remove_dir_all(store.parent().unwrap());
    }

    #[test]
    fn names_are_the_framework_spellings_and_round_trip() {
        assert_eq!(ThemePreference::System.name(), "system");
        assert_eq!(ThemePreference::Dark.name(), "dark");
        assert_eq!(ThemePreference::Light.name(), "light");
        for preference in ALL {
            assert_eq!(from_name(preference.name()), Some(preference));
        }
        // Tolerant spelling, modelled on `Language::from_tag`: trim
        // and case-insensitive, everything else is not a saved choice.
        assert_eq!(from_name(" Dark "), Some(ThemePreference::Dark));
        assert_eq!(from_name("LIGHT"), Some(ThemePreference::Light));
        assert_eq!(from_name("auto"), None, "\"system\", not \"auto\"");
        assert_eq!(from_name(""), None);
        assert_eq!(from_name("blue"), None);
    }

    #[test]
    fn label_and_system_hover_keys_name_each_choice_and_os_appearance() {
        assert_eq!(
            label_key(ThemePreference::System),
            "menu.config.theme.system"
        );
        assert_eq!(label_key(ThemePreference::Dark), "menu.config.theme.dark");
        assert_eq!(label_key(ThemePreference::Light), "menu.config.theme.light");
        assert_eq!(
            system_hover_key(Some(Theme::Dark)),
            "menu.config.theme.system_hover_dark"
        );
        assert_eq!(
            system_hover_key(Some(Theme::Light)),
            "menu.config.theme.system_hover_light"
        );
        assert_eq!(
            system_hover_key(None),
            "menu.config.theme.system_hover_unknown"
        );
        // The catalogs resolve the menu and row labels to the
        // spec's exact English and Simplified Chinese texts.
        for (key, en, zh) in [
            ("menu.config.theme", "Theme", "主题"),
            ("menu.config.theme.system", "System", "跟随系统"),
            ("menu.config.theme.dark", "Dark", "深色"),
            ("menu.config.theme.light", "Light", "浅色"),
        ] {
            assert_eq!(rust_i18n::t!(key, locale = "en"), en, "{key} in en");
            assert_eq!(rust_i18n::t!(key, locale = "zh-CN"), zh, "{key} in zh-CN");
        }
    }

    #[test]
    fn a_missing_file_resolves_to_system_and_writes_nothing() {
        let store = temp_store("missing");

        let config = ThemeConfig::load_from(Some(store.clone()));

        assert_eq!(config.saved(), None);
        assert_eq!(config.preference(), ThemePreference::System);
        assert!(
            !store.exists(),
            "nothing is written at startup; the detected OS value is never frozen"
        );
        cleanup(&store);
    }

    #[test]
    fn each_valid_spelling_is_the_saved_choice() {
        let cases = [
            ("system", ThemePreference::System),
            ("dark", ThemePreference::Dark),
            ("light", ThemePreference::Light),
        ];
        for (spelling, expected) in cases {
            let store = write_store(
                &format!("valid-{spelling}"),
                &format!("[theme]\npreference = \"{spelling}\"\n"),
            );
            let config = ThemeConfig::load_from(Some(store.clone()));
            assert_eq!(config.saved(), Some(expected), "spelling {spelling:?}");
            assert_eq!(config.preference(), expected, "spelling {spelling:?}");
            cleanup(&store);
        }
    }

    #[test]
    fn absent_section_or_key_resolves_to_system_and_writes_nothing() {
        for (tag, body) in [
            ("absent-section", "[font]\nsize = 12.0\n"),
            ("absent-key", "[theme]\n"),
            ("absent-empty", ""),
        ] {
            let store = write_store(tag, body);
            let config = ThemeConfig::load_from(Some(store.clone()));
            assert_eq!(config.saved(), None, "{tag}");
            assert_eq!(config.preference(), ThemePreference::System, "{tag}");
            assert_eq!(
                std::fs::read_to_string(&store).unwrap(),
                body,
                "{tag}: loading writes nothing"
            );
            cleanup(&store);
        }
    }

    #[test]
    fn unrecognised_wrong_type_and_malformed_resolve_to_system_untouched() {
        for (tag, body) in [
            ("unrecognised", "[theme]\npreference = \"auto\"\n"),
            ("wrong-type", "[theme]\npreference = 5\n"),
            ("malformed", "[theme\npreference = \"dark\"\n"),
        ] {
            let store = write_store(tag, body);
            let config = ThemeConfig::load_from(Some(store.clone()));
            assert_eq!(config.saved(), None, "{tag}");
            assert_eq!(config.preference(), ThemePreference::System, "{tag}");
            assert_eq!(
                std::fs::read_to_string(&store).unwrap(),
                body,
                "{tag}: saved text is left untouched"
            );
            cleanup(&store);
        }
    }

    #[test]
    fn choosing_a_preference_writes_it_to_settings_toml() {
        let store = temp_store("roundtrip");
        let mut config = ThemeConfig::load_from(Some(store.clone()));
        config.set(ThemePreference::Dark);

        let body = std::fs::read_to_string(&store).unwrap();
        assert!(body.contains("[theme]"), "{body}");
        assert!(
            body.contains("preference = \"dark\""),
            "the framework spelling is persisted: {body}"
        );
        assert_eq!(
            ThemeConfig::load_from(Some(store.clone())).saved(),
            Some(ThemePreference::Dark)
        );
        cleanup(&store);
    }

    #[test]
    fn an_explicit_system_pick_persists_when_nothing_was_saved() {
        let store = temp_store("explicit-system");
        let mut config = ThemeConfig::load_from(Some(store.clone()));
        assert_eq!(config.saved(), None);

        config.set(ThemePreference::System);

        let body = std::fs::read_to_string(&store).unwrap();
        assert!(
            body.contains("preference = \"system\""),
            "an explicit System pick is recorded, not left absent: {body}"
        );
        assert_eq!(
            ThemeConfig::load_from(Some(store.clone())).saved(),
            Some(ThemePreference::System)
        );
        cleanup(&store);
    }

    #[test]
    fn repeated_switching_keeps_the_last_choice() {
        let store = temp_store("switching");
        let mut config = ThemeConfig::load_from(Some(store.clone()));
        for preference in [
            ThemePreference::Dark,
            ThemePreference::Light,
            ThemePreference::System,
        ] {
            config.set(preference);
        }

        assert_eq!(
            ThemeConfig::load_from(Some(store.clone())).saved(),
            Some(ThemePreference::System)
        );
        cleanup(&store);
    }

    #[test]
    fn a_theme_save_keeps_other_sections_comments_and_unknown_keys() {
        let store = write_store(
            "preserve",
            "# my settings\n\n[font]\nsize = 12.0 # big\n\n[theme]\npreference = \"dark\" # chosen\nunknown = 1\n\n[audio]\ngain = 0.5\n",
        );
        let mut config = ThemeConfig::load_from(Some(store.clone()));

        config.set(ThemePreference::Light);

        let body = std::fs::read_to_string(&store).unwrap();
        for kept in [
            "# my settings",
            "size = 12.0 # big",
            "[audio]",
            "gain = 0.5",
            "unknown = 1",
            "preference = \"light\" # chosen",
        ] {
            assert!(body.contains(kept), "{kept:?} lost from:\n{body}");
        }
        cleanup(&store);
    }

    #[test]
    fn a_refused_save_still_applies_in_memory() {
        let broken = "# keep my notes\n[theme\npreference = \"dark\"\n";
        let store = write_store("refused", broken);
        let mut config = ThemeConfig::load_from(Some(store.clone()));

        config.set(ThemePreference::Light);

        assert_eq!(config.saved(), Some(ThemePreference::Light));
        assert_eq!(
            std::fs::read_to_string(&store).unwrap(),
            broken,
            "an unparseable file is never overwritten"
        );
        assert_eq!(ThemeConfig::load_from(Some(store.clone())).saved(), None);
        cleanup(&store);
    }

    #[test]
    fn apply_sets_the_context_preference_and_resolved_theme() {
        use eframe::egui::Theme;

        for (preference, resolved) in [
            (ThemePreference::Dark, Theme::Dark),
            (ThemePreference::Light, Theme::Light),
        ] {
            let ctx = eframe::egui::Context::default();
            apply(&ctx, preference);
            assert_eq!(
                ctx.options(|options| options.theme_preference),
                preference,
                "{preference:?}"
            );
            assert_eq!(ctx.theme(), resolved, "{preference:?}");
        }
    }

    #[test]
    fn system_with_no_detectable_os_theme_falls_back_to_dark() {
        use eframe::egui::Theme;

        let ctx = eframe::egui::Context::default();
        apply(&ctx, ThemePreference::System);

        assert_eq!(
            ctx.options(|options| options.theme_preference),
            ThemePreference::System
        );
        assert_eq!(
            ctx.system_theme(),
            None,
            "a bare context has no detected OS appearance"
        );
        assert_eq!(
            ctx.theme(),
            Theme::Dark,
            "the framework fallback_theme is Dark"
        );
    }

    #[test]
    fn font_styling_applies_under_both_appearances() {
        use eframe::egui::{TextStyle, Theme};

        for preference in ALL {
            let ctx = eframe::egui::Context::default();
            apply(&ctx, preference);
            crate::font::apply(&ctx, 20.0);
            for theme in [Theme::Dark, Theme::Light] {
                let style = ctx.style_of(theme);
                assert_eq!(
                    style.text_styles[&TextStyle::Body].size,
                    20.0,
                    "{preference:?} applied, {theme:?} style"
                );
            }
        }
    }
}
