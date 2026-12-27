//! The Interface Theme preference: the shipped
//! [`ThemePreference`] choices and the [`InterfaceThemeConfig`]
//! persisted as `[theme]` in the shared `settings.toml`.
//!
//! ADR 0062 and the `nes_gui` crate guide's Interface Theme section
//! are the canonical contract; this module only owns the mechanics.

use std::path::PathBuf;

use eframe::egui::{Theme, ThemePreference};
use serde::{Deserialize, Serialize};

use crate::config::{self, CommitOutcome, Store};

/// Every choice, in menu order (for the Config > Theme submenu).
pub(crate) const CHOICES: [ThemePreference; 3] = [
    ThemePreference::System,
    ThemePreference::Dark,
    ThemePreference::Light,
];

/// The catalog key for a choice's menu label (translated in both
/// catalogs; the persisted spelling is [`ThemePreference::name`],
/// never this key's text).
pub(crate) fn label_key(choice: ThemePreference) -> &'static str {
    match choice {
        ThemePreference::System => "menu.config.interface_theme.system",
        ThemePreference::Dark => "menu.config.interface_theme.dark",
        ThemePreference::Light => "menu.config.interface_theme.light",
    }
}

/// The catalog key naming the currently detected OS appearance for
/// the System row's hover text, following the framework's own
/// system-hover convention: dark, light, or unknown when the OS
/// appearance cannot be detected. The row's label itself stays the
/// plain stable System label.
pub(crate) fn system_hover_key(system_theme: Option<Theme>) -> &'static str {
    match system_theme {
        Some(Theme::Dark) => "menu.config.interface_theme.system_hover_dark",
        Some(Theme::Light) => "menu.config.interface_theme.system_hover_light",
        None => "menu.config.interface_theme.system_hover_unknown",
    }
}

/// A saved name back to a choice. Only the exact framework
/// spellings count as saved; any other text (including case or
/// padding variants) is unrecognised and resolves to System.
pub(crate) fn from_name(name: &str) -> Option<ThemePreference> {
    CHOICES.into_iter().find(|choice| choice.name() == name)
}

/// The persisted theme setting: `[theme] preference`. `store` is where
/// mutations write; it is not part of the file.
#[derive(Debug, Clone, Default, PartialEq, Serialize, Deserialize)]
pub(crate) struct InterfaceThemeConfig {
    /// Saved framework name, persisted under the `preference` key.
    /// Missing or unrecognised means System.
    #[serde(
        default,
        skip_serializing_if = "Option::is_none",
        rename = "preference"
    )]
    pub(crate) saved_text: Option<String>,
    #[serde(skip)]
    store: Store,
}

impl InterfaceThemeConfig {
    /// Load `[theme]` from the shared settings file, falling back to
    /// defaults. Writes nothing.
    pub(crate) fn load() -> Self {
        Self::load_from(config::settings_path())
    }

    /// The test seam behind [`Self::load`].
    ///
    /// A missing file or section means no saved choice. A present but
    /// unrecognised value warns once per path and means System for this
    /// launch (wrongly-typed and malformed values are already warned
    /// about by the store's section read); the saved text is left
    /// untouched either way. The store is kept so the next explicit
    /// pick writes the file.
    pub(crate) fn load_from(store: Option<PathBuf>) -> Self {
        let store = Store::at(store);
        let mut config = store
            .read_section::<Self>(&["theme"], "interface theme config")
            .unwrap_or_default();
        if let Some(text) = config
            .saved_text
            .as_deref()
            .filter(|text| from_name(text).is_none())
        {
            store.warn_once(format!(
                "unrecognised interface theme preference {text:?} in interface theme config {}; using System for this launch",
                store.path().display()
            ));
        }
        config.store = store;
        config
    }

    /// The saved choice, when the stored name is one this build knows.
    pub(crate) fn saved_choice(&self) -> Option<ThemePreference> {
        self.saved_text.as_deref().and_then(from_name)
    }

    /// The choice to start with: the saved one, or System when nothing
    /// usable is saved. Never persists — the resolved OS appearance is
    /// not frozen into a Dark/Light choice at first run.
    pub(crate) fn choice(&self) -> ThemePreference {
        self.saved_choice().unwrap_or_default()
    }

    /// Commit a choice, including an explicit System pick when
    /// nothing was previously saved, and return its outcome: the
    /// in-memory choice applies either way, but a refused or failed
    /// save (see ADR 0062's malformed-file exception) is
    /// `AppliedOnly`, not silently lost. Re-picking the saved choice
    /// is `Unchanged` and writes nothing.
    pub(crate) fn set(&mut self, choice: ThemePreference) -> CommitOutcome {
        if self.saved_choice() == Some(choice) {
            return CommitOutcome::Unchanged;
        }
        self.saved_text = Some(choice.name().to_owned());
        self.commit()
    }

    fn commit(&self) -> CommitOutcome {
        self.store
            .commit_section(&["theme"], self, "interface theme config")
    }
}

/// Apply a preference to a context at startup and on a menu pick.
/// System follows the OS appearance live with the framework's
/// Dark fallback (`Options::fallback_theme`) when the OS appearance
/// is undetectable; native window decoration sync is the framework's
/// `sync_window_theme`, left enabled.
pub(crate) fn apply_to_context(ctx: &eframe::egui::Context, choice: ThemePreference) {
    ctx.set_theme(choice);
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::test_support::{cleanup, temp_store, write_store};

    #[test]
    fn names_are_the_framework_spellings_and_round_trip() {
        assert_eq!(ThemePreference::System.name(), "system");
        assert_eq!(ThemePreference::Dark.name(), "dark");
        assert_eq!(ThemePreference::Light.name(), "light");
        for choice in CHOICES {
            assert_eq!(from_name(choice.name()), Some(choice));
        }
        // Exact spelling only: case or padding variants are not
        // saved choices (see ADR 0062).
        assert_eq!(from_name(" Dark "), None);
        assert_eq!(from_name("Dark"), None);
        assert_eq!(from_name("LIGHT"), None);
        assert_eq!(from_name(" system"), None);
        assert_eq!(from_name("auto"), None, "\"system\", not \"auto\"");
        assert_eq!(from_name(""), None);
        assert_eq!(from_name("blue"), None);
    }

    #[test]
    fn label_and_system_hover_keys_name_each_choice_and_os_appearance() {
        assert_eq!(
            label_key(ThemePreference::System),
            "menu.config.interface_theme.system"
        );
        assert_eq!(
            label_key(ThemePreference::Dark),
            "menu.config.interface_theme.dark"
        );
        assert_eq!(
            label_key(ThemePreference::Light),
            "menu.config.interface_theme.light"
        );
        assert_eq!(
            system_hover_key(Some(Theme::Dark)),
            "menu.config.interface_theme.system_hover_dark"
        );
        assert_eq!(
            system_hover_key(Some(Theme::Light)),
            "menu.config.interface_theme.system_hover_light"
        );
        assert_eq!(
            system_hover_key(None),
            "menu.config.interface_theme.system_hover_unknown"
        );
        // The catalogs resolve the menu and row labels to the
        // spec's exact English and Simplified Chinese texts.
        for (key, en, zh) in [
            ("menu.config.interface_theme", "Theme", "主题"),
            ("menu.config.interface_theme.system", "System", "跟随系统"),
            ("menu.config.interface_theme.dark", "Dark", "深色"),
            ("menu.config.interface_theme.light", "Light", "浅色"),
            (
                "menu.config.interface_theme.system_hover_dark",
                "The current system theme is: dark",
                "当前系统主题为深色。",
            ),
            (
                "menu.config.interface_theme.system_hover_light",
                "The current system theme is: light",
                "当前系统主题为浅色。",
            ),
            (
                "menu.config.interface_theme.system_hover_unknown",
                "The system theme is unknown.",
                "系统主题未知。",
            ),
        ] {
            assert_eq!(rust_i18n::t!(key, locale = "en"), en, "{key} in en");
            assert_eq!(rust_i18n::t!(key, locale = "zh-CN"), zh, "{key} in zh-CN");
        }
        // Every hover key resolves to a distinct, non-empty string
        // in each catalog, so the hover never repeats one line or
        // falls back to the key itself.
        let hover_keys = [
            system_hover_key(None),
            system_hover_key(Some(Theme::Dark)),
            system_hover_key(Some(Theme::Light)),
        ];
        for locale in ["en", "zh-CN"] {
            let texts: Vec<String> = hover_keys
                .iter()
                .map(|key| rust_i18n::t!(*key, locale = locale).into_owned())
                .collect();
            assert!(
                texts.iter().all(|text| !text.is_empty()),
                "{locale}: {texts:?}"
            );
            let distinct: std::collections::HashSet<&String> = texts.iter().collect();
            assert_eq!(
                distinct.len(),
                texts.len(),
                "{locale}: hover texts distinct: {texts:?}"
            );
        }
    }

    #[test]
    fn a_missing_file_resolves_to_system_and_writes_nothing() {
        let store = temp_store("interface-theme-missing");

        let config = InterfaceThemeConfig::load_from(Some(store.clone()));

        assert_eq!(config.saved_choice(), None);
        assert_eq!(config.choice(), ThemePreference::System);
        assert!(
            !store.exists(),
            "nothing is written at startup; the detected OS value is never frozen"
        );
        // The shared cleanup requires the directory; nothing created it.
        if store.parent().unwrap().exists() {
            cleanup(&store);
        }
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
                &format!("interface-theme-valid-{spelling}"),
                &format!("[theme]\npreference = \"{spelling}\"\n"),
            );
            let config = InterfaceThemeConfig::load_from(Some(store.clone()));
            assert_eq!(
                config.saved_choice(),
                Some(expected),
                "spelling {spelling:?}"
            );
            assert_eq!(config.choice(), expected, "spelling {spelling:?}");
            cleanup(&store);
        }
    }

    #[test]
    fn absent_section_or_key_resolves_to_system_and_writes_nothing() {
        for (tag, body) in [
            ("interface-theme-absent-section", "[font]\nsize = 12.0\n"),
            ("interface-theme-absent-key", "[theme]\n"),
            ("interface-theme-absent-empty", ""),
        ] {
            let store = write_store(tag, body);
            let config = InterfaceThemeConfig::load_from(Some(store.clone()));
            assert_eq!(config.saved_choice(), None, "{tag}");
            assert_eq!(config.choice(), ThemePreference::System, "{tag}");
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
            (
                "interface-theme-unrecognised",
                "[theme]\npreference = \"auto\"\n",
            ),
            ("interface-theme-upper", "[theme]\npreference = \"LIGHT\"\n"),
            (
                "interface-theme-padded",
                "[theme]\npreference = \" Dark \"\n",
            ),
            ("interface-theme-wrong-type", "[theme]\npreference = 5\n"),
            (
                "interface-theme-malformed",
                "[theme\npreference = \"dark\"\n",
            ),
        ] {
            let store = write_store(tag, body);
            let config = InterfaceThemeConfig::load_from(Some(store.clone()));
            assert_eq!(config.saved_choice(), None, "{tag}");
            assert_eq!(config.choice(), ThemePreference::System, "{tag}");
            assert_eq!(
                std::fs::read_to_string(&store).unwrap(),
                body,
                "{tag}: saved text is left untouched"
            );
            cleanup(&store);
        }
    }

    #[test]
    fn choosing_a_choice_writes_it_to_settings_toml() {
        let store = temp_store("interface-theme-roundtrip");
        let mut config = InterfaceThemeConfig::load_from(Some(store.clone()));
        assert_eq!(
            config.set(ThemePreference::Dark),
            CommitOutcome::Persisted,
            "a written pick reports persisted"
        );
        assert_eq!(
            config.set(ThemePreference::Dark),
            CommitOutcome::Unchanged,
            "re-picking the saved choice writes nothing"
        );

        let body = std::fs::read_to_string(&store).unwrap();
        assert!(body.contains("[theme]"), "{body}");
        assert!(
            body.contains("preference = \"dark\""),
            "the framework spelling is persisted: {body}"
        );
        assert_eq!(
            InterfaceThemeConfig::load_from(Some(store.clone())).saved_choice(),
            Some(ThemePreference::Dark)
        );
        cleanup(&store);
    }

    #[test]
    fn an_explicit_system_pick_persists_when_nothing_was_saved() {
        let store = temp_store("interface-theme-explicit-system");
        let mut config = InterfaceThemeConfig::load_from(Some(store.clone()));
        assert_eq!(config.saved_choice(), None);

        assert_eq!(
            config.set(ThemePreference::System),
            CommitOutcome::Persisted,
            "an explicit System pick reports persisted"
        );

        let body = std::fs::read_to_string(&store).unwrap();
        assert!(
            body.contains("preference = \"system\""),
            "an explicit System pick is recorded, not left absent: {body}"
        );
        assert_eq!(
            InterfaceThemeConfig::load_from(Some(store.clone())).saved_choice(),
            Some(ThemePreference::System)
        );
        cleanup(&store);
    }

    #[test]
    fn repeated_switching_keeps_the_last_choice() {
        let store = temp_store("interface-theme-switching");
        let mut config = InterfaceThemeConfig::load_from(Some(store.clone()));
        for choice in [
            ThemePreference::Dark,
            ThemePreference::Light,
            ThemePreference::System,
        ] {
            config.set(choice);
        }

        assert_eq!(
            InterfaceThemeConfig::load_from(Some(store.clone())).saved_choice(),
            Some(ThemePreference::System)
        );
        cleanup(&store);
    }

    #[test]
    fn an_interface_theme_save_keeps_other_sections_comments_and_unknown_keys() {
        let store = write_store(
            "interface-theme-preserve",
            "# my settings\n\n[font]\nsize = 12.0 # big\n\n[theme]\npreference = \"dark\" # chosen\nunknown = 1\n\n[audio]\ngain = 0.5\n",
        );
        let mut config = InterfaceThemeConfig::load_from(Some(store.clone()));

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
    fn a_pick_on_an_unparseable_file_applies_session_only_and_reports_not_persisted() {
        // The malformed-file exception (ADR 0062): the file is
        // untouched by design, the pick applies for this session
        // only, and `set` reports that nothing persisted.
        let broken = "# keep my notes\n[theme\npreference = \"dark\"\n";
        let store = write_store("interface-theme-refused", broken);
        let mut config = InterfaceThemeConfig::load_from(Some(store.clone()));

        assert!(
            matches!(
                config.set(ThemePreference::Light),
                CommitOutcome::AppliedOnly(_)
            ),
            "a refused save reports applied-only"
        );

        assert_eq!(config.saved_choice(), Some(ThemePreference::Light));
        assert_eq!(
            std::fs::read_to_string(&store).unwrap(),
            broken,
            "an unparseable file is never overwritten"
        );
        assert_eq!(
            InterfaceThemeConfig::load_from(Some(store.clone())).saved_choice(),
            None
        );
        cleanup(&store);
    }

    #[test]
    fn apply_to_context_sets_the_context_choice_and_resolved_theme() {
        use eframe::egui::Theme;

        for (choice, resolved) in [
            (ThemePreference::Dark, Theme::Dark),
            (ThemePreference::Light, Theme::Light),
        ] {
            let ctx = eframe::egui::Context::default();
            apply_to_context(&ctx, choice);
            assert_eq!(
                ctx.options(|options| options.theme_preference),
                choice,
                "{choice:?}"
            );
            assert_eq!(ctx.theme(), resolved, "{choice:?}");
        }
    }

    #[test]
    fn system_with_no_detectable_os_theme_falls_back_to_dark() {
        use eframe::egui::Theme;

        let ctx = eframe::egui::Context::default();
        apply_to_context(&ctx, ThemePreference::System);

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

        for choice in CHOICES {
            let ctx = eframe::egui::Context::default();
            apply_to_context(&ctx, choice);
            crate::font::apply(&ctx, 20.0);
            for theme in [Theme::Dark, Theme::Light] {
                let style = ctx.style_of(theme);
                assert_eq!(
                    style.text_styles[&TextStyle::Body].size,
                    20.0,
                    "{choice:?} applied, {theme:?} style"
                );
            }
        }
    }
}
