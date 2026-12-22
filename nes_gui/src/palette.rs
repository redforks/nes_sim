//! The GUI's video palette choice: the builtin catalog, the persisted
//! [`PaletteSelection`] and the [`Palette`] runtime state.
//!
//! Only NES video is affected. The APU monitor and the GUI chrome keep their
//! own colors, and the palette is deliberately not part of a machine snapshot:
//! restoring a save state must not recolor the game.
//!
//! The selection is one string in the shared `settings.toml`:
//! `[palette] selection = "builtin:<id>"`. Labels are never persisted, so a
//! catalog label can change or translate without invalidating a saved choice.

use std::fmt;
use std::path::PathBuf;

use nes_core::nes::ppu::palette::ColorTheme;
use rust_i18n::t;
use serde::{Deserialize, Serialize};

use crate::config::{self, Store};

/// The prefix of a builtin selection.
const BUILTIN_PREFIX: &str = "builtin:";

/// The attribution body of the About Builtin Palettes message box.
///
/// Deliberately English in every locale: it is a credit and copyright
/// statement, and a translation could alter what it says. Only the menu item
/// and the dialog title are localized.
const ATTRIBUTION: &str = "Builtin NES palettes by Firebrandx (FBX):\n\
Digital Prime, Magnum, Smooth V2 and NES Classic.\n\n\
Source: https://www.firebrandx.com/nespalettes.html\n\n\
Palette copyright belongs to the original author.";

/// The title and body of the About Builtin Palettes message box. The title
/// follows the interface language; the body never does.
fn attribution() -> (String, &'static str) {
    (t!("palette.about.title").to_string(), ATTRIBUTION)
}

/// Show the native attribution message box. Reading it changes no palette
/// state, so the active Video Palette is untouched.
pub(crate) fn show_attribution() {
    let (title, body) = attribution();
    rfd::MessageDialog::new()
        .set_title(title)
        .set_description(body)
        .set_level(rfd::MessageLevel::Info)
        .show();
}

/// One Video Palette shipped inside the GUI.
///
/// The variant set is the catalog: adding a palette is one variant, one
/// embedded payload and one row in [`BuiltinPalette::ALL`]. The stable ID is
/// persisted; the label is not.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub(crate) enum BuiltinPalette {
    #[default]
    Default,
    DigitalPrime,
    Magnum,
    SmoothV2,
    NesClassic,
}

impl BuiltinPalette {
    /// Every builtin, in menu order.
    pub(crate) const ALL: [BuiltinPalette; 5] = [
        BuiltinPalette::Default,
        BuiltinPalette::DigitalPrime,
        BuiltinPalette::Magnum,
        BuiltinPalette::SmoothV2,
        BuiltinPalette::NesClassic,
    ];

    /// The stable kebab-case ID: what a selection stores.
    pub(crate) fn id(self) -> &'static str {
        match self {
            Self::Default => "default",
            Self::DigitalPrime => "digital-prime",
            Self::Magnum => "magnum",
            Self::SmoothV2 => "smooth-v2",
            Self::NesClassic => "nes-classic",
        }
    }

    /// The catalog key for the translatable label.
    pub(crate) fn label_key(self) -> &'static str {
        match self {
            Self::Default => "palette.builtin.default",
            Self::DigitalPrime => "palette.builtin.digital_prime",
            Self::Magnum => "palette.builtin.magnum",
            Self::SmoothV2 => "palette.builtin.smooth_v2",
            Self::NesClassic => "palette.builtin.nes_classic",
        }
    }

    /// The current-language label.
    pub(crate) fn label(self) -> String {
        t!(self.label_key()).to_string()
    }

    /// The 64 RGB triples, embedded at compile time.
    pub(crate) fn payload(self) -> &'static [u8; 192] {
        match self {
            Self::Default => include_bytes!("../assets/palettes/default.pal"),
            Self::DigitalPrime => include_bytes!("../assets/palettes/digital-prime.pal"),
            Self::Magnum => include_bytes!("../assets/palettes/magnum.pal"),
            Self::SmoothV2 => include_bytes!("../assets/palettes/smooth-v2.pal"),
            Self::NesClassic => include_bytes!("../assets/palettes/nes-classic.pal"),
        }
    }

    /// The Video Palette as the core color theme.
    pub(crate) fn theme(self) -> ColorTheme {
        ColorTheme::load_from_pal_buf(self.payload())
    }

    /// The builtin named by a stable ID.
    pub(crate) fn from_id(id: &str) -> Result<Self, PaletteError> {
        Self::ALL
            .into_iter()
            .find(|builtin| builtin.id() == id)
            .ok_or_else(|| PaletteError::UnknownBuiltin(id.to_owned()))
    }
}

/// The persisted choice of Video Palette, as a typed value.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum PaletteSelection {
    Builtin(BuiltinPalette),
}

impl Default for PaletteSelection {
    fn default() -> Self {
        Self::Builtin(BuiltinPalette::default())
    }
}

impl PaletteSelection {
    /// The stable text stored in `settings.toml`.
    pub(crate) fn encode(self) -> String {
        match self {
            Self::Builtin(builtin) => format!("{BUILTIN_PREFIX}{}", builtin.id()),
        }
    }

    /// Decode a saved selection. Unknown prefixes, an empty ID and an unknown
    /// builtin ID are distinct, explicit failures.
    pub(crate) fn parse(text: &str) -> Result<Self, PaletteError> {
        let text = text.trim();
        let Some(id) = text.strip_prefix(BUILTIN_PREFIX) else {
            return Err(PaletteError::MalformedSelection(text.to_owned()));
        };
        if id.is_empty() {
            return Err(PaletteError::MalformedSelection(text.to_owned()));
        }
        Ok(Self::Builtin(BuiltinPalette::from_id(id)?))
    }

    /// The core color theme for the selection. Building it can only fail when
    /// a future selection kind (a custom file) cannot be read.
    pub(crate) fn resolve(self) -> Result<ColorTheme, PaletteError> {
        match self {
            Self::Builtin(builtin) => Ok(builtin.theme()),
        }
    }
}

/// Why a saved or picked palette could not be used.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum PaletteError {
    /// The saved text is not a well-formed selection.
    MalformedSelection(String),
    /// A `builtin:` selection named an ID not in the catalog.
    UnknownBuiltin(String),
}

impl PaletteError {
    /// The current-language reason for the status bar.
    pub(crate) fn reason(&self) -> String {
        match self {
            Self::MalformedSelection(text) => {
                t!("palette.error.malformed_selection", selection = text).to_string()
            }
            Self::UnknownBuiltin(id) => t!("palette.error.unknown_builtin", id = id).to_string(),
        }
    }
}

impl fmt::Display for PaletteError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::MalformedSelection(text) => {
                write!(f, "malformed palette selection {text:?}")
            }
            Self::UnknownBuiltin(id) => write!(f, "unknown builtin palette {id:?}"),
        }
    }
}

/// The persisted `[palette]` table: one selection string.
///
/// `store` is where mutations write; it is not part of the file.
#[derive(Debug, Clone, Default, PartialEq, Serialize, Deserialize)]
pub(crate) struct PaletteConfig {
    /// Saved selection text (`builtin:<id>`). Missing means no saved choice.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    selection: Option<String>,
    #[serde(skip)]
    store: Store,
}

impl PaletteConfig {
    /// The test seam behind [`Self::load`]. A missing file or section means no
    /// saved choice; the store is kept so the next change writes the file.
    pub(crate) fn load_from(store: Option<PathBuf>) -> Self {
        let store = Store::at(store);
        let mut config = store
            .read_section::<Self>(&["palette"], "palette config")
            .unwrap_or_default();
        config.store = store;
        config
    }

    /// The saved text exactly as written, even when it does not parse.
    pub(crate) fn saved_selection(&self) -> Option<&str> {
        self.selection.as_deref()
    }

    /// Persist one valid selection.
    fn set(&mut self, selection: PaletteSelection) {
        self.selection = Some(selection.encode());
        self.store
            .update_section(&["palette"], self, "palette config");
    }
}

/// The palette in effect: the saved choice when it resolves, otherwise the
/// default, plus why a saved choice was rejected.
#[derive(Debug, Default)]
pub(crate) struct Palette {
    config: PaletteConfig,
    active: PaletteSelection,
    error: Option<PaletteError>,
}

impl Palette {
    /// Load the saved selection. A malformed or unknown saved ID keeps its
    /// text on disk, renders the default and records the reason.
    pub(crate) fn load() -> Self {
        Self::load_from(config::settings_path())
    }

    /// The test seam behind [`Self::load`].
    pub(crate) fn load_from(store: Option<PathBuf>) -> Self {
        let config = PaletteConfig::load_from(store);
        let (active, error) = match config.saved_selection() {
            None => (PaletteSelection::default(), None),
            Some(text) => match PaletteSelection::parse(text) {
                Ok(selection) => (selection, None),
                Err(error) => {
                    log::warn!("cannot use saved palette selection {text:?}: {error}");
                    (PaletteSelection::default(), Some(error))
                }
            },
        };
        Self {
            config,
            active,
            error,
        }
    }

    /// The selection driving the picture.
    pub(crate) fn active(&self) -> PaletteSelection {
        self.active
    }

    /// Why the last saved or picked selection failed, until a later success.
    pub(crate) fn error(&self) -> Option<&PaletteError> {
        self.error.as_ref()
    }

    /// The color theme for the active selection.
    pub(crate) fn theme(&self) -> ColorTheme {
        self.active
            .resolve()
            .expect("the active selection is always resolvable")
    }

    /// Choose a palette. The choice is persisted only after it resolves; a
    /// failure keeps the previous selection and palette and records the
    /// reason.
    pub(crate) fn select(
        &mut self,
        selection: PaletteSelection,
    ) -> Result<ColorTheme, PaletteError> {
        match selection.resolve() {
            Ok(theme) => {
                self.config.set(selection);
                self.active = selection;
                self.error = None;
                Ok(theme)
            }
            Err(error) => {
                log::warn!("cannot apply palette selection {selection:?}: {error}");
                self.error = Some(error.clone());
                Err(error)
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::collections::HashSet;
    use std::path::Path;

    /// A unique store path under the temp dir, cleaned by the caller.
    fn temp_store(tag: &str) -> PathBuf {
        std::env::temp_dir()
            .join(format!("nes_gui_palette_{}_{tag}", std::process::id()))
            .join("settings.toml")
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
    fn builtin_ids_and_labels_are_unique() {
        let ids: HashSet<_> = BuiltinPalette::ALL.iter().map(|p| p.id()).collect();
        assert_eq!(ids.len(), BuiltinPalette::ALL.len(), "duplicate builtin ID");
        let labels: HashSet<_> = BuiltinPalette::ALL.iter().map(|p| p.label()).collect();
        assert_eq!(
            labels.len(),
            BuiltinPalette::ALL.len(),
            "duplicate builtin label"
        );
    }

    #[test]
    fn every_embedded_payload_is_one_192_byte_palette() {
        for builtin in BuiltinPalette::ALL {
            assert_eq!(
                builtin.payload().len(),
                192,
                "{} must hold 64 RGB triples",
                builtin.id()
            );
        }
    }

    #[test]
    fn first_run_and_the_default_selection_are_nes_default() {
        assert_eq!(BuiltinPalette::ALL[0], BuiltinPalette::Default);
        assert_eq!(
            PaletteSelection::default(),
            PaletteSelection::Builtin(BuiltinPalette::Default)
        );
        assert_eq!(
            Palette::load_from(None).active(),
            PaletteSelection::Builtin(BuiltinPalette::Default)
        );
        assert_ne!(
            PaletteSelection::default(),
            PaletteSelection::Builtin(BuiltinPalette::DigitalPrime),
            "Digital Prime must not become the default"
        );
    }

    #[test]
    fn selection_text_round_trips_for_every_builtin() {
        for builtin in BuiltinPalette::ALL {
            let selection = PaletteSelection::Builtin(builtin);
            assert_eq!(PaletteSelection::parse(&selection.encode()), Ok(selection));
        }
    }

    #[test]
    fn unknown_ids_and_malformed_text_fail_explicitly() {
        assert_eq!(
            PaletteSelection::parse("builtin:nope"),
            Err(PaletteError::UnknownBuiltin("nope".to_owned()))
        );
        for text in [
            "",
            "   ",
            "default",
            "builtin:",
            "file:/tmp/custom.pal",
            "other:default",
        ] {
            assert!(
                matches!(
                    PaletteSelection::parse(text),
                    Err(PaletteError::MalformedSelection(_))
                ),
                "{text:?} must be malformed"
            );
        }
        assert!(
            PaletteSelection::parse("  builtin:magnum  ").is_ok(),
            "surrounding whitespace is harmless"
        );
    }

    #[test]
    fn every_builtin_resolves_to_a_theme() {
        for builtin in BuiltinPalette::ALL {
            assert!(PaletteSelection::Builtin(builtin).resolve().is_ok());
        }
    }

    #[test]
    fn a_missing_section_means_the_default() {
        let path = temp_store("missing");
        let palette = Palette::load_from(Some(path));

        assert_eq!(palette.active(), PaletteSelection::default());
        assert_eq!(palette.config.saved_selection(), None);
        assert_eq!(palette.error(), None);
    }

    #[test]
    fn the_settings_section_round_trips_through_a_temporary_file() {
        let path = temp_store("round-trip");
        let mut config = PaletteConfig::load_from(Some(path.clone()));
        config.set(PaletteSelection::Builtin(BuiltinPalette::Magnum));

        let body = std::fs::read_to_string(&path).unwrap();
        assert!(body.contains("[palette]"), "{body}");
        assert!(body.contains("selection = \"builtin:magnum\""), "{body}");

        let reloaded = PaletteConfig::load_from(Some(path.clone()));
        assert_eq!(reloaded.saved_selection(), Some("builtin:magnum"));
        assert_eq!(
            Palette::load_from(Some(path.clone())).active(),
            PaletteSelection::Builtin(BuiltinPalette::Magnum)
        );
        cleanup(&path);
    }

    #[test]
    fn saving_preserves_unrelated_sections() {
        let path = write_store(
            "preserve",
            "# settings\n[language]\ntag = \"zh-CN\"\n\n[palette]\nselection = \"builtin:default\" # keep\n",
        );

        PaletteConfig::load_from(Some(path.clone()))
            .set(PaletteSelection::Builtin(BuiltinPalette::NesClassic));

        let body = std::fs::read_to_string(&path).unwrap();
        assert!(body.contains("[language]"), "{body}");
        assert!(body.contains("tag = \"zh-CN\""), "{body}");
        assert!(
            body.contains("selection = \"builtin:nes-classic\" # keep"),
            "{body}"
        );
        cleanup(&path);
    }

    #[test]
    fn an_unknown_saved_id_is_kept_and_falls_back_to_the_default() {
        let path = write_store(
            "unknown",
            "[palette]\nselection = \"builtin:does-not-exist\"\n",
        );

        let palette = Palette::load_from(Some(path.clone()));

        assert_eq!(palette.active(), PaletteSelection::default());
        assert_eq!(
            palette.error(),
            Some(&PaletteError::UnknownBuiltin("does-not-exist".to_owned()))
        );
        assert_eq!(
            palette.config.saved_selection(),
            Some("builtin:does-not-exist"),
            "the bad text is kept so a fixed build can use it"
        );
        assert!(
            std::fs::read_to_string(&path)
                .unwrap()
                .contains("builtin:does-not-exist"),
            "loading never rewrites the saved selection"
        );
        cleanup(&path);
    }

    #[test]
    fn a_malformed_saved_text_is_kept_and_reported() {
        let path = write_store("malformed", "[palette]\nselection = \"not a selection\"\n");

        let palette = Palette::load_from(Some(path.clone()));

        assert_eq!(palette.active(), PaletteSelection::default());
        assert!(
            matches!(palette.error(), Some(PaletteError::MalformedSelection(_))),
            "{:?}",
            palette.error()
        );
        assert_eq!(palette.config.saved_selection(), Some("not a selection"));
        cleanup(&path);
    }

    #[test]
    fn the_attribution_credits_the_author_the_four_builtins_and_the_source() {
        let (_, body) = attribution();

        assert!(body.contains("Firebrandx (FBX)"), "{body}");
        for name in ["Digital Prime", "Magnum", "Smooth V2", "NES Classic"] {
            assert!(body.contains(name), "{name} is not credited in: {body}");
        }
        assert!(
            body.contains("https://www.firebrandx.com/nespalettes.html"),
            "{body}"
        );
        assert!(
            body.contains("Palette copyright belongs to the original author"),
            "{body}"
        );
    }

    #[test]
    fn the_attribution_title_is_localized_but_the_body_is_not() {
        let (_, body) = attribution();
        let english = t!("palette.about.title", locale = "en").to_string();
        let chinese = t!("palette.about.title", locale = "zh-CN").to_string();

        assert_ne!(english, chinese, "the dialog title must be translated");
        assert!(has_cjk(&chinese), "{chinese}");
        assert!(
            !has_cjk(body),
            "the attribution body must stay English: {body}"
        );
    }

    /// Whether the text contains a CJK character (Han, CJK punctuation or a
    /// full-width form), the visible mark of a translated Chinese string.
    fn has_cjk(text: &str) -> bool {
        text.chars().any(|c| {
            matches!(c,
                '\u{3000}'..='\u{303f}' | '\u{4e00}'..='\u{9fff}' | '\u{ff00}'..='\u{ffef}')
        })
    }

    #[test]
    fn a_successful_selection_clears_the_error_and_persists() {
        let path = write_store("recover", "[palette]\nselection = \"builtin:nope\"\n");
        let mut palette = Palette::load_from(Some(path.clone()));
        assert!(palette.error().is_some());

        palette
            .select(PaletteSelection::Builtin(BuiltinPalette::SmoothV2))
            .expect("a builtin always resolves");

        assert_eq!(palette.error(), None);
        assert_eq!(
            palette.active(),
            PaletteSelection::Builtin(BuiltinPalette::SmoothV2)
        );
        assert!(
            std::fs::read_to_string(&path)
                .unwrap()
                .contains("builtin:smooth-v2")
        );
        cleanup(&path);
    }
}
