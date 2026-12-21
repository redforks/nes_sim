//! The GUI interface language: the shipped [`Language`] choices, how a locale
//! string maps to one, and the versioned [`LanguageConfig`] persisted as
//! `language.json`.
//!
//! The persisted value is always a BCP 47 tag (`en`, `zh-CN`), never a display
//! name or an enum debug name, so a catalog rename cannot invalidate a saved
//! choice. Detection runs only when nothing usable is saved.

use std::path::PathBuf;

use serde::{Deserialize, Serialize};

use crate::config::{self, Store, Versioned};

/// Schema version written by this build.
pub(crate) const LANGUAGE_CONFIG_VERSION: u32 = 1;

/// File name under the app config dir, beside `font.json`.
const LANGUAGE_CONFIG_FILE: &str = "language.json";

/// One interface language the GUI ships.
///
/// The variant set is the whole choice: adding a language is one variant, one
/// catalog and one row in [`Language::ALL`].
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Language {
    English,
    SimplifiedChinese,
}

impl Language {
    /// Every shipped choice, in menu order.
    pub(crate) const ALL: [Language; 2] = [Language::English, Language::SimplifiedChinese];

    /// The stable BCP 47 tag: what is persisted and handed to the i18n runtime.
    pub(crate) fn tag(self) -> &'static str {
        match self {
            Language::English => "en",
            Language::SimplifiedChinese => "zh-CN",
        }
    }

    /// The language's own name, shown in the menu and never translated.
    pub(crate) fn native_label(self) -> &'static str {
        match self {
            Language::English => "English",
            Language::SimplifiedChinese => "简体中文",
        }
    }

    /// A saved tag back to a choice. Only canonical tags count as saved:
    /// anything else is treated as no choice so detection runs.
    pub(crate) fn from_tag(tag: &str) -> Option<Self> {
        let tag = tag.trim();
        Self::ALL
            .into_iter()
            .find(|language| language.tag().eq_ignore_ascii_case(tag))
    }

    /// The choice a locale string implies: any `zh*` language maps to
    /// Simplified Chinese (the only Chinese shipped), everything else,
    /// including empty and malformed tags, to English.
    pub(crate) fn from_locale(locale: &str) -> Self {
        // POSIX locales use underscores and may carry an encoding or modifier;
        // only the language subtag decides.
        let locale = locale.trim().replace('_', "-");
        let language = locale.split('-').next().unwrap_or("");
        // Any language subtag starting with `zh` selects Chinese: the region,
        // script and encoding do not matter, and `zhfoo` is still a zh tag.
        if language
            .get(..2)
            .is_some_and(|prefix| prefix.eq_ignore_ascii_case("zh"))
        {
            Language::SimplifiedChinese
        } else {
            Language::English
        }
    }

    /// The language to start with: an explicit saved choice always wins,
    /// otherwise the OS locale decides, and an absent one means English.
    pub(crate) fn resolve(saved: Option<Self>, os_locale: Option<&str>) -> Self {
        saved.unwrap_or_else(|| os_locale.map(Self::from_locale).unwrap_or(Self::English))
    }

    /// Whether this language needs CJK glyph coverage.
    pub(crate) fn needs_cjk_fallback(self) -> bool {
        matches!(self, Language::SimplifiedChinese)
    }
}

/// The versioned language setting as persisted. `store` is where mutations
/// write; it is not part of the file.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub(crate) struct LanguageConfig {
    pub(crate) version: u32,
    /// Saved BCP 47 tag. Missing or unsupported means no saved choice.
    #[serde(default)]
    pub(crate) language: Option<String>,
    #[serde(skip)]
    store: Store,
}

impl Default for LanguageConfig {
    fn default() -> Self {
        Self {
            version: LANGUAGE_CONFIG_VERSION,
            language: None,
            store: Store::default(),
        }
    }
}

impl LanguageConfig {
    /// Load `language.json` from the app config dir, falling back to defaults.
    pub(crate) fn load() -> Self {
        Self::load_from(config::config_dir().map(|dir| dir.join(LANGUAGE_CONFIG_FILE)))
    }

    /// The test seam behind [`Self::load`].
    ///
    /// A missing, unreadable, corrupt or unsupported-version file yields
    /// defaults with a logged warning. The store is kept so the next change
    /// repairs the file.
    fn load_from(store: Option<PathBuf>) -> Self {
        let store = Store::at(store);
        let Some(body) = store.read("language config") else {
            return Self {
                store,
                ..Self::default()
            };
        };
        Self::from_json(&body, store)
    }

    /// Parse a persisted config, degrading to "no saved choice" on any
    /// failure.
    fn from_json(body: &str, store: Store) -> Self {
        match store.parse_versioned::<Self>(body, "language config", LANGUAGE_CONFIG_VERSION) {
            Versioned::Current(config) => Self { store, ..config },
            Versioned::Older | Versioned::Unusable => Self {
                store,
                ..Self::default()
            },
        }
    }

    /// The saved choice, when the stored tag is one this build supports.
    pub(crate) fn saved(&self) -> Option<Language> {
        self.language.as_deref().and_then(Language::from_tag)
    }

    /// Choose a language and persist it.
    pub(crate) fn set(&mut self, language: Language) {
        self.language = Some(language.tag().to_owned());
        self.save();
    }

    /// The language to start with: a saved choice always wins; otherwise the
    /// OS locale decides and the detected choice is saved once, so a later
    /// locale change cannot flip the interface.
    pub(crate) fn resolve(&mut self, os_locale: Option<&str>) -> Language {
        let saved = self.saved();
        let language = Language::resolve(saved, os_locale);
        if saved.is_none() {
            self.set(language);
        }
        language
    }

    fn save(&self) {
        self.store.write(self, "language config");
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::collections::BTreeMap;
    use std::path::Path;

    /// A unique store path under the temp dir, cleaned by the caller.
    fn temp_store(tag: &str) -> PathBuf {
        std::env::temp_dir()
            .join(format!("nes_gui_language_{}_{tag}", std::process::id()))
            .join(LANGUAGE_CONFIG_FILE)
    }

    fn write_store(tag: &str, body: &str) -> PathBuf {
        let store = temp_store(tag);
        std::fs::create_dir_all(store.parent().unwrap()).unwrap();
        std::fs::write(&store, body).unwrap();
        store
    }

    fn cleanup(store: &Path) {
        std::fs::remove_dir_all(store.parent().unwrap()).unwrap();
    }

    #[test]
    fn locale_mapping_is_table_driven() {
        use Language::{English, SimplifiedChinese};

        let cases = [
            ("zh-CN", SimplifiedChinese),
            ("zh-TW", SimplifiedChinese),
            ("zh-Hans", SimplifiedChinese),
            ("zh", SimplifiedChinese),
            ("zh_CN.UTF-8", SimplifiedChinese),
            ("en-US", English),
            ("fr-FR", English),
            ("ZH-tw", SimplifiedChinese),
            ("zhfoo", SimplifiedChinese),
            ("en", English),
            ("", English),
            ("not a locale", English),
            ("中文", English),
        ];
        for (locale, expected) in cases {
            assert_eq!(Language::from_locale(locale), expected, "locale {locale:?}");
        }
    }

    #[test]
    fn tags_and_labels_are_stable() {
        assert_eq!(Language::English.tag(), "en");
        assert_eq!(Language::SimplifiedChinese.tag(), "zh-CN");
        assert_eq!(Language::English.native_label(), "English");
        assert_eq!(Language::SimplifiedChinese.native_label(), "简体中文");

        for language in Language::ALL {
            assert_eq!(Language::from_tag(language.tag()), Some(language));
        }
        assert_eq!(
            Language::from_tag("zh-cn"),
            Some(Language::SimplifiedChinese)
        );
        assert_eq!(
            Language::from_tag("zh-TW"),
            None,
            "only canonical tags are saved choices"
        );
        assert_eq!(Language::from_tag(""), None);
    }

    #[test]
    fn a_saved_choice_wins_over_the_os_locale() {
        assert_eq!(
            Language::resolve(Some(Language::English), Some("zh-CN")),
            Language::English
        );
        assert_eq!(
            Language::resolve(Some(Language::SimplifiedChinese), Some("en-US")),
            Language::SimplifiedChinese
        );
    }

    #[test]
    fn without_a_saved_choice_the_os_locale_decides() {
        assert_eq!(
            Language::resolve(None, Some("zh-TW")),
            Language::SimplifiedChinese
        );
        assert_eq!(Language::resolve(None, Some("fr-FR")), Language::English);
        assert_eq!(Language::resolve(None, None), Language::English);
    }

    #[test]
    fn resolve_saves_the_detected_choice_only_once() {
        let store = temp_store("resolve");
        let mut config = LanguageConfig::load_from(Some(store.clone()));

        assert_eq!(config.resolve(Some("zh-TW")), Language::SimplifiedChinese);
        assert_eq!(
            LanguageConfig::load_from(Some(store.clone())).saved(),
            Some(Language::SimplifiedChinese),
            "the detected choice is persisted on first run"
        );

        let mut config = LanguageConfig::load_from(Some(store.clone()));
        assert_eq!(
            config.resolve(Some("en-US")),
            Language::SimplifiedChinese,
            "a saved choice wins over the OS locale"
        );
        cleanup(&store);
    }

    #[test]
    fn only_chinese_needs_the_cjk_fallback() {
        assert!(!Language::English.needs_cjk_fallback());
        assert!(Language::SimplifiedChinese.needs_cjk_fallback());
    }

    #[test]
    fn a_missing_file_has_no_saved_choice_and_keeps_the_store() {
        let store = temp_store("missing");

        let mut config = LanguageConfig::load_from(Some(store.clone()));
        assert_eq!(config.saved(), None);

        // The next change repairs the file, which only works if the store
        // survived the failed load.
        config.set(Language::SimplifiedChinese);
        assert_eq!(
            LanguageConfig::load_from(Some(store.clone())).saved(),
            Some(Language::SimplifiedChinese)
        );
        cleanup(&store);
    }

    #[test]
    fn the_current_schema_round_trips_the_tag() {
        let store = temp_store("roundtrip");
        let mut config = LanguageConfig::load_from(Some(store.clone()));
        config.set(Language::SimplifiedChinese);

        let body = std::fs::read_to_string(&store).unwrap();
        assert!(
            body.contains("\"zh-CN\""),
            "the tag is persisted, not a name: {body}"
        );
        assert_eq!(
            LanguageConfig::load_from(Some(store.clone())).saved(),
            Some(Language::SimplifiedChinese)
        );
        cleanup(&store);
    }

    #[test]
    fn repeated_switching_keeps_the_last_choice() {
        let store = temp_store("switching");
        let mut config = LanguageConfig::load_from(Some(store.clone()));
        for language in [
            Language::SimplifiedChinese,
            Language::English,
            Language::SimplifiedChinese,
        ] {
            config.set(language);
        }

        let reloaded = LanguageConfig::load_from(Some(store.clone()));
        assert_eq!(reloaded.saved(), Some(Language::SimplifiedChinese));
        // A restart on a different OS locale does not override the choice.
        assert_eq!(
            Language::resolve(reloaded.saved(), Some("en-US")),
            Language::SimplifiedChinese
        );
        cleanup(&store);
    }

    #[test]
    fn the_current_schema_without_the_optional_language_field_has_no_saved_choice() {
        // At version 1 `Versioned::Older` is unreachable (there is no version
        // 1..1), so this is the current schema with a missing optional field,
        // not an older schema.
        let store = write_store("missing-field", r#"{"version":1}"#);

        assert_eq!(LanguageConfig::load_from(Some(store.clone())).saved(), None);
        cleanup(&store);
    }

    #[test]
    fn a_corrupt_file_has_no_saved_choice() {
        let store = write_store("corrupt", "{ not json");

        assert_eq!(LanguageConfig::load_from(Some(store.clone())).saved(), None);
        cleanup(&store);
    }

    #[test]
    fn versions_the_build_cannot_use_have_no_saved_choice() {
        // Version 0 is below the first schema and 99 is a future one; both are
        // `Versioned::Unusable`, so detection runs instead of trusting them.
        for (tag, version) in [("version-zero", 0), ("future-version", 99)] {
            let body = format!(r#"{{"version":{version},"language":"zh-CN"}}"#);
            let store = write_store(tag, &body);

            assert_eq!(
                LanguageConfig::load_from(Some(store.clone())).saved(),
                None,
                "version {version}"
            );
            cleanup(&store);
        }
    }

    #[test]
    fn an_unsupported_tag_has_no_saved_choice() {
        let store = write_store("unsupported", r#"{"version":1,"language":"fr-FR"}"#);

        assert_eq!(LanguageConfig::load_from(Some(store.clone())).saved(), None);
        cleanup(&store);
    }

    /// The flat subset the catalogs use: `key: "value"` lines, comments and
    /// blanks ignored. Kept here instead of adding a YAML dependency.
    fn catalog(body: &str) -> BTreeMap<String, String> {
        body.lines()
            .map(str::trim)
            .filter(|line| !line.is_empty() && !line.starts_with('#'))
            .map(|line| {
                let (key, value) = line.split_once(':').expect("a catalog line has a key");
                (
                    key.trim().to_owned(),
                    value.trim().trim_matches('"').to_owned(),
                )
            })
            .collect()
    }

    #[test]
    fn the_runtime_resolves_zh_cn_and_falls_back_to_english() {
        use std::collections::HashMap;
        use std::sync::OnceLock;

        use rust_i18n::SimpleBackend;
        use rust_i18n::t;

        let chinese = catalog(include_str!("../locales/zh-CN.yml"));
        assert_eq!(
            t!("menu.config.language", locale = "zh-CN"),
            chinese["menu.config.language"],
            "zh-CN.yml is embedded and resolved at runtime"
        );

        // Both catalogs are kept in parity, so the embedded data never has a
        // key that is missing from zh-CN but present in English. A test-only
        // English backend under its own namespace exercises exactly that
        // case: zh-CN misses, the English fallback answers with English text,
        // and the raw key never reaches the UI.
        static PROBE: OnceLock<SimpleBackend> = OnceLock::new();
        let probe = PROBE.get_or_init(|| {
            let mut backend = SimpleBackend::new();
            backend.add_translations(
                "en".into(),
                // The extension's namespace prefixes every key it serves.
                HashMap::from([("test.fallback_probe".into(), "English fallback".into())]),
            );
            backend
        });
        crate::_rust_i18n_extend(probe, "test");
        assert_eq!(t!("fallback_probe", locale = "zh-CN"), "English fallback");
    }

    #[test]
    fn both_catalogs_have_the_same_keys_and_no_empty_values() {
        let english = catalog(include_str!("../locales/en.yml"));
        let chinese = catalog(include_str!("../locales/zh-CN.yml"));

        assert_eq!(english["_version"], "1");
        assert_eq!(chinese["_version"], "1");
        assert_eq!(
            english.keys().collect::<Vec<_>>(),
            chinese.keys().collect::<Vec<_>>(),
            "every catalog key must exist in both languages"
        );
        for (name, catalog) in [("en", &english), ("zh-CN", &chinese)] {
            for (key, value) in catalog {
                assert!(
                    !value.trim().is_empty(),
                    "{name}.yml has an empty value for {key}"
                );
                assert!(
                    !["TODO", "TBD", "FIXME"]
                        .iter()
                        .any(|marker| value.contains(marker)),
                    "{name}.yml still has a placeholder for {key}: {value}"
                );
            }
        }
    }
}
