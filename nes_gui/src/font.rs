//! The GUI's global font setting: one base text size and an optional system
//! font family, persisted as `font.json`, plus the pure egui text-style and
//! font-definition derivations that apply them.
//!
//! Only egui text styles and font definitions are derived. The pixel scale is
//! never touched, so the emulator image and the layout keep their size while
//! text grows, shrinks or changes typeface.

use std::collections::BTreeMap;
use std::path::PathBuf;
use std::sync::Arc;

use eframe::egui::{self, FontData, FontDefinitions, FontFamily, FontId, TextStyle};
use serde::{Deserialize, Serialize};

use crate::input::config_dir;

/// Schema version written by this build. The family field shipped with the
/// first version as an optional default, so the family picker needs no bump.
pub(crate) const FONT_CONFIG_VERSION: u32 = 1;

/// File name under the app config dir, beside `input.json`.
const FONT_CONFIG_FILE: &str = "font.json";

/// Body text size before any setting is touched (egui's `FontId::default`).
pub(crate) const DEFAULT_BASE_SIZE: f32 = 14.0;

/// Slider bounds; a persisted size outside them is clamped on load.
pub(crate) const MIN_BASE_SIZE: f32 = 8.0;
pub(crate) const MAX_BASE_SIZE: f32 = 32.0;

/// Key of the chosen family's face in egui's `font_data`.
pub(crate) const USER_FONT_KEY: &str = "user-font";

/// Small text relative to body: egui's 9px small against its 13px body.
const SMALL_RATIO: f32 = 0.75;
/// Heading relative to body: egui's 18px heading against its 13px body.
const HEADING_RATIO: f32 = 1.4;

fn default_base_size() -> f32 {
    DEFAULT_BASE_SIZE
}

/// The versioned font setting as persisted. `store` is where mutations write;
/// it is not part of the file.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub(crate) struct FontConfig {
    pub(crate) version: u32,
    /// Chosen family; `None` keeps egui's built-in font. Preserved across runs
    /// so the family picker can adopt it without a schema bump.
    #[serde(default)]
    pub(crate) family: Option<String>,
    #[serde(default = "default_base_size")]
    pub(crate) base_size: f32,
    #[serde(skip)]
    store: Option<PathBuf>,
}

impl Default for FontConfig {
    fn default() -> Self {
        Self {
            version: FONT_CONFIG_VERSION,
            family: None,
            base_size: DEFAULT_BASE_SIZE,
            store: None,
        }
    }
}

/// Two configs are equal when their persisted contents are: the store path is
/// where they live, not what they mean.
impl PartialEq for FontConfig {
    fn eq(&self, other: &Self) -> bool {
        self.version == other.version
            && self.family == other.family
            && self.base_size == other.base_size
    }
}

impl FontConfig {
    /// Load `font.json` from the app config dir, falling back to defaults.
    pub(crate) fn load() -> Self {
        Self::load_from(config_dir().map(|dir| dir.join(FONT_CONFIG_FILE)))
    }

    /// The test seam behind [`Self::load`].
    ///
    /// A missing, unreadable, corrupt or unsupported-version file yields
    /// defaults with a logged warning. The store is kept so the next change
    /// repairs the file.
    fn load_from(store: Option<PathBuf>) -> Self {
        let Some(path) = store else {
            return Self::default();
        };
        let body = match std::fs::read_to_string(&path) {
            Ok(body) => body,
            Err(error) => {
                log::warn!(
                    "cannot read font config {} ({error}); using defaults",
                    path.display()
                );
                return Self::defaults_at(path);
            }
        };
        Self::from_json(&body, path)
    }

    /// Parse a persisted config, degrading to defaults on any failure.
    fn from_json(body: &str, store: PathBuf) -> Self {
        match serde_json::from_str::<VersionProbe>(body) {
            Ok(probe) if probe.version == FONT_CONFIG_VERSION => {
                match serde_json::from_str::<Self>(body) {
                    Ok(mut config) => {
                        config.store = Some(store);
                        config.sanitize();
                        config
                    }
                    Err(error) => {
                        log::warn!(
                            "cannot parse font config {} ({error}); using defaults",
                            store.display()
                        );
                        Self::defaults_at(store)
                    }
                }
            }
            Ok(probe) => {
                log::warn!(
                    "unsupported font config version {} in {}; using defaults",
                    probe.version,
                    store.display()
                );
                Self::defaults_at(store)
            }
            Err(error) => {
                log::warn!(
                    "cannot parse font config {} ({error}); using defaults",
                    store.display()
                );
                Self::defaults_at(store)
            }
        }
    }

    /// Defaults that still know where to persist the next mutation.
    fn defaults_at(store: PathBuf) -> Self {
        Self {
            store: Some(store),
            ..Self::default()
        }
    }

    /// The body size the whole GUI derives from.
    pub(crate) fn base_size(&self) -> f32 {
        self.base_size
    }

    /// The saved family, even when it is no longer installed: the picker keeps
    /// it so reinstalling the font restores the choice.
    pub(crate) fn family(&self) -> Option<&str> {
        self.family.as_deref()
    }

    /// The setting as the Font window edits it.
    pub(crate) fn choice(&self) -> FontChoice {
        FontChoice {
            size: self.base_size,
            family: self.family.clone(),
        }
    }

    /// Change size and family together and persist once.
    pub(crate) fn set(&mut self, size: f32, family: Option<String>) {
        self.base_size = clamp_size(size);
        self.family = family.filter(|family| !family.trim().is_empty());
        self.save();
    }

    /// Repair values the UI cannot honour: a size outside the slider range or
    /// a non-finite one, and an empty family that means "built-in".
    fn sanitize(&mut self) {
        self.base_size = clamp_size(self.base_size);
        if self
            .family
            .as_deref()
            .is_some_and(|family| family.trim().is_empty())
        {
            self.family = None;
        }
    }

    /// Write the setting back. Failures are logged, not surfaced: the
    /// in-memory size still applies for this session.
    fn save(&self) {
        let Some(store) = &self.store else {
            return;
        };
        if let Some(parent) = store.parent()
            && let Err(error) = std::fs::create_dir_all(parent)
        {
            log::warn!(
                "cannot create font config dir {}: {error}",
                parent.display()
            );
            return;
        }
        let body = match serde_json::to_string_pretty(self) {
            Ok(body) => body,
            Err(error) => {
                log::warn!("cannot serialize font config: {error}");
                return;
            }
        };
        if let Err(error) = std::fs::write(store, body) {
            log::warn!("cannot write font config {}: {error}", store.display());
        }
    }
}

/// Smallest shape needed to decide whether the schema is one we understand,
/// so a future version's changed fields still report "unsupported version"
/// instead of a parse error.
#[derive(Deserialize)]
struct VersionProbe {
    version: u32,
}

/// Clamp to the slider range and repair a non-finite value.
fn clamp_size(size: f32) -> f32 {
    if size.is_finite() {
        size.clamp(MIN_BASE_SIZE, MAX_BASE_SIZE)
    } else {
        DEFAULT_BASE_SIZE
    }
}

/// The egui text styles derived from one base size: Body, Button and
/// Monospace are the base, Small is 3/4 of it and Heading 7/5.
pub(crate) fn text_styles(base_size: f32) -> BTreeMap<TextStyle, FontId> {
    let base = clamp_size(base_size);
    BTreeMap::from([
        (TextStyle::Small, FontId::proportional(base * SMALL_RATIO)),
        (TextStyle::Body, FontId::proportional(base)),
        (TextStyle::Button, FontId::proportional(base)),
        (TextStyle::Monospace, FontId::monospace(base)),
        (
            TextStyle::Heading,
            FontId::proportional(base * HEADING_RATIO),
        ),
    ])
}

/// Install the derived styles into both egui themes, so the menu bar, every
/// window and the status bar share one size.
pub(crate) fn apply(ctx: &egui::Context, base_size: f32) {
    let styles = text_styles(base_size);
    // Both themes: egui keeps a dark and a light style and either may be shown.
    ctx.all_styles_mut(|style| {
        style.text_styles.extend(styles.clone());
    });
}

/// One installed face as the dedupe sees it: the family it belongs to,
/// whether it is the normal weight and style, and an opaque handle the caller
/// uses to load it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct FaceCandidate<'a, Id> {
    pub(crate) family: &'a str,
    pub(crate) normal: bool,
    pub(crate) id: Id,
}

/// One entry per family, sorted by family name: the first normal face seen,
/// or the first face when the family has no normal face.
///
/// A family is listed once because egui text styles carry no weight or style,
/// so a bold-only pick would not render as bold anyway.
pub(crate) fn dedupe_families<'a, Id: Copy>(
    faces: impl IntoIterator<Item = FaceCandidate<'a, Id>>,
) -> Vec<(&'a str, Id)> {
    let mut chosen: BTreeMap<&'a str, (Id, bool)> = BTreeMap::new();
    for face in faces {
        if let Some((id, normal)) = chosen.get_mut(face.family) {
            if !*normal && face.normal {
                *id = face.id;
                *normal = true;
            }
        } else {
            chosen.insert(face.family, (face.id, face.normal));
        }
    }
    chosen
        .into_iter()
        .map(|(family, (id, _))| (family, id))
        .collect()
}

/// One installed face ready for egui: the file's bytes and the face index
/// inside them (non-zero for a face in a TrueType collection).
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct LoadedFace {
    pub(crate) bytes: Vec<u8>,
    pub(crate) index: u32,
}

/// egui font definitions with the chosen face first in both families and the
/// built-in fonts kept after it as fallback, so a glyph the chosen font lacks
/// still renders. Without a face this is exactly egui's default.
///
/// Every family entry names a font that is in `font_data`: egui panics at
/// layout time on a dangling name.
pub(crate) fn definitions(face: Option<LoadedFace>) -> FontDefinitions {
    let mut definitions = FontDefinitions::default();
    let Some(face) = face else {
        return definitions;
    };
    let mut data = FontData::from_owned(face.bytes);
    data.index = face.index;
    definitions
        .font_data
        .insert(USER_FONT_KEY.to_owned(), Arc::new(data));
    // Both families: egui has no separate "UI" family, and the status bar and
    // dialogs use Monospace for some text.
    for family in [FontFamily::Proportional, FontFamily::Monospace] {
        if let Some(entries) = definitions.families.get_mut(&family) {
            entries.insert(0, USER_FONT_KEY.to_owned());
        }
    }
    definitions
}

/// Whether a family survives the picker's filter: a case-insensitive
/// substring match, with a blank filter matching everything.
pub(crate) fn matches_filter(family: &str, filter: &str) -> bool {
    let filter = filter.trim();
    filter.is_empty() || family.to_lowercase().contains(&filter.to_lowercase())
}

/// The installed system fonts, discovered once and cached by the caller.
///
/// fontdb stays inside this type: the rest of the GUI only sees family names
/// and [`LoadedFace`], so tests never touch the live font set.
pub(crate) struct SystemFonts {
    db: fontdb::Database,
}

impl SystemFonts {
    /// Scan the platform font directories. Only called when a family is
    /// actually needed, so a user who never opens the picker pays nothing.
    pub(crate) fn load() -> Self {
        let mut db = fontdb::Database::new();
        db.load_system_fonts();
        Self { db }
    }

    /// Every installed family once, sorted by name.
    pub(crate) fn families(&self) -> Vec<String> {
        dedupe_families(self.candidates())
            .into_iter()
            .map(|(family, _)| family.to_owned())
            .collect()
    }

    /// The preferred face of one family, ready for egui. `None` when the
    /// family is no longer installed.
    pub(crate) fn face(&self, family: &str) -> Option<LoadedFace> {
        let (_, id) = dedupe_families(self.candidates())
            .into_iter()
            .find(|(name, _)| *name == family)?;
        self.db.with_face_data(id, |bytes, index| LoadedFace {
            bytes: bytes.to_vec(),
            index,
        })
    }

    fn candidates(&self) -> impl Iterator<Item = FaceCandidate<'_, fontdb::ID>> {
        self.db.faces().filter_map(|face| {
            let family = face.families.first()?.0.as_str();
            (!family.is_empty()).then(|| FaceCandidate {
                family,
                normal: face.weight == fontdb::Weight::NORMAL
                    && face.style == fontdb::Style::Normal,
                id: face.id,
            })
        })
    }
}

/// The size and family the Font window edits.
#[derive(Debug, Clone, PartialEq)]
pub(crate) struct FontChoice {
    pub(crate) size: f32,
    pub(crate) family: Option<String>,
}

impl Default for FontChoice {
    fn default() -> Self {
        Self {
            size: DEFAULT_BASE_SIZE,
            family: None,
        }
    }
}

/// The Config > Font... window's pure state: whether it is open, the choice it
/// previews, and the choice in effect when it opened.
///
/// Transitions only return what the caller should apply; persisting an
/// accepted choice is [`FontConfig::set`], so the dialog logic is testable
/// without egui or any installed font.
#[derive(Debug, Clone, Default, PartialEq)]
pub(crate) struct FontWindow {
    open: bool,
    draft: FontChoice,
    previous: FontChoice,
}

impl FontWindow {
    pub(crate) fn is_open(&self) -> bool {
        self.open
    }

    /// The choice the controls show.
    pub(crate) fn draft(&self) -> &FontChoice {
        &self.draft
    }

    /// The size to render the UI with this pass: the draft while the window is
    /// open, otherwise the accepted size.
    pub(crate) fn preview_size(&self, accepted: f32) -> f32 {
        if self.open { self.draft.size } else { accepted }
    }

    /// The family to render the UI with this pass, same rule as the size.
    pub(crate) fn preview_family(&self, accepted: Option<&str>) -> Option<String> {
        if self.open {
            self.draft.family.clone()
        } else {
            accepted.map(str::to_owned)
        }
    }

    /// Open on the current choice; the draft starts equal to it so Cancel has
    /// something to restore.
    pub(crate) fn begin(&mut self, current: FontChoice) {
        self.open = true;
        self.draft = FontChoice {
            size: clamp_size(current.size),
            family: current.family,
        };
        self.previous = self.draft.clone();
    }

    /// Move the size slider: preview only, nothing persisted.
    pub(crate) fn choose_size(&mut self, size: f32) {
        self.draft.size = clamp_size(size);
    }

    /// Pick a family: preview only, nothing persisted.
    pub(crate) fn choose_family(&mut self, family: Option<String>) {
        self.draft.family = family;
    }

    /// Close discarding the draft. Returns the choice to restore, if open.
    pub(crate) fn cancel(&mut self) -> Option<FontChoice> {
        if !self.open {
            return None;
        }
        self.open = false;
        self.draft = self.previous.clone();
        Some(self.previous.clone())
    }

    /// Close keeping the draft. Returns the choice to persist when it changed.
    pub(crate) fn accept(&mut self) -> Option<FontChoice> {
        if !self.open {
            return None;
        }
        self.open = false;
        (self.draft != self.previous).then(|| self.draft.clone())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::path::Path;

    /// A unique store path under the temp dir, cleaned by the caller.
    fn temp_store(tag: &str) -> PathBuf {
        std::env::temp_dir()
            .join(format!("nes_gui_font_{}_{tag}", std::process::id()))
            .join(FONT_CONFIG_FILE)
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

    fn size(styles: &BTreeMap<TextStyle, FontId>, style: TextStyle) -> f32 {
        styles[&style].size
    }

    #[test]
    fn defaults_are_14_and_the_builtin_family() {
        let config = FontConfig::default();

        assert_eq!(config.version, FONT_CONFIG_VERSION);
        assert_eq!(config.base_size(), 14.0);
        assert_eq!(config.family, None);
    }

    #[test]
    fn a_missing_file_yields_defaults_and_keeps_the_store() {
        let store = temp_store("missing");

        let mut config = FontConfig::load_from(Some(store.clone()));
        assert_eq!(config.base_size(), DEFAULT_BASE_SIZE);
        assert_eq!(config.family, None);

        // The next change repairs the file, which only works if the store
        // survived the failed load.
        config.set(18.0, None);
        assert_eq!(FontConfig::load_from(Some(store.clone())).base_size(), 18.0);
        cleanup(&store);
    }

    #[test]
    fn a_corrupt_file_yields_defaults() {
        let store = write_store("corrupt", "{ not json");

        assert_eq!(
            FontConfig::load_from(Some(store.clone())).base_size(),
            DEFAULT_BASE_SIZE
        );
        cleanup(&store);
    }

    #[test]
    fn an_unsupported_version_yields_defaults() {
        let store = write_store("version", r#"{"version":99,"base_size":20.0}"#);

        assert_eq!(
            FontConfig::load_from(Some(store.clone())).base_size(),
            DEFAULT_BASE_SIZE
        );
        cleanup(&store);
    }

    #[test]
    fn round_trip_keeps_size_and_family() {
        let store = temp_store("roundtrip");
        let mut config = FontConfig::load_from(Some(store.clone()));
        config.set(20.0, Some("Some Installed Family".to_owned()));

        let reloaded = FontConfig::load_from(Some(store.clone()));

        assert_eq!(reloaded.base_size(), 20.0);
        assert_eq!(reloaded.family.as_deref(), Some("Some Installed Family"));
        cleanup(&store);
    }

    #[test]
    fn unknown_fields_and_missing_optionals_still_load() {
        let store = write_store(
            "lenient",
            r#"{"version":1,"base_size":18.0,"from_a_future_build":true}"#,
        );
        let config = FontConfig::load_from(Some(store.clone()));
        assert_eq!(config.base_size(), 18.0);
        assert_eq!(config.family, None);
        cleanup(&store);

        let store = write_store("no_size", r#"{"version":1}"#);
        assert_eq!(
            FontConfig::load_from(Some(store.clone())).base_size(),
            DEFAULT_BASE_SIZE,
            "a missing size takes the default"
        );
        cleanup(&store);
    }

    #[test]
    fn persisted_sizes_outside_the_range_are_clamped() {
        let store = write_store("clamp", r#"{"version":1,"base_size":999.0}"#);
        assert_eq!(
            FontConfig::load_from(Some(store.clone())).base_size(),
            MAX_BASE_SIZE
        );
        cleanup(&store);

        assert_eq!(clamp_size(f32::NAN), DEFAULT_BASE_SIZE);
        assert_eq!(clamp_size(-5.0), MIN_BASE_SIZE);
    }

    #[test]
    fn an_empty_family_means_the_builtin_font() {
        let mut config = FontConfig {
            family: Some("   ".to_owned()),
            ..FontConfig::default()
        };

        config.sanitize();

        assert_eq!(config.family, None);
    }

    #[test]
    fn text_styles_scale_from_the_base() {
        let styles = text_styles(20.0);

        assert_eq!(size(&styles, TextStyle::Body), 20.0);
        assert_eq!(size(&styles, TextStyle::Button), 20.0);
        assert_eq!(size(&styles, TextStyle::Monospace), 20.0);
        assert_eq!(size(&styles, TextStyle::Small), 15.0);
        assert!((size(&styles, TextStyle::Heading) - 28.0).abs() < 0.001);
        assert_eq!(
            styles[&TextStyle::Body].family,
            egui::FontFamily::Proportional
        );
        assert_eq!(
            styles[&TextStyle::Monospace].family,
            egui::FontFamily::Monospace
        );
    }

    #[test]
    fn text_styles_repair_an_unusable_base() {
        assert_eq!(
            size(&text_styles(f32::NAN), TextStyle::Body),
            DEFAULT_BASE_SIZE
        );
        assert_eq!(size(&text_styles(1000.0), TextStyle::Body), MAX_BASE_SIZE);
    }

    #[test]
    fn apply_reaches_every_style_without_touching_the_pixel_scale() {
        let ctx = egui::Context::default();
        let scale = ctx.pixels_per_point();

        apply(&ctx, 20.0);

        let style = ctx.style_of(egui::Theme::Dark);
        assert_eq!(style.text_styles[&TextStyle::Body].size, 20.0);
        assert_eq!(style.text_styles[&TextStyle::Button].size, 20.0);
        assert_eq!(style.text_styles[&TextStyle::Monospace].size, 20.0);
        assert_eq!(style.text_styles[&TextStyle::Small].size, 15.0);
        assert_eq!(ctx.pixels_per_point(), scale, "the image is never scaled");
    }

    fn choice(size: f32, family: Option<&str>) -> FontChoice {
        FontChoice {
            size,
            family: family.map(str::to_owned),
        }
    }

    fn face(family: &str, normal: bool, id: u32) -> FaceCandidate<'_, u32> {
        FaceCandidate { family, normal, id }
    }

    #[test]
    fn family_dedupe_prefers_the_normal_face() {
        let chosen = dedupe_families([
            face("Alpha", false, 1),
            face("Alpha", true, 2),
            face("Beta", false, 3),
        ]);

        assert_eq!(chosen, vec![("Alpha", 2), ("Beta", 3)]);
    }

    #[test]
    fn family_dedupe_falls_back_to_the_first_face() {
        let chosen = dedupe_families([face("Alpha", false, 1), face("Alpha", false, 2)]);

        assert_eq!(chosen, vec![("Alpha", 1)]);
    }

    #[test]
    fn family_dedupe_keeps_the_first_normal_face() {
        let chosen = dedupe_families([face("Alpha", true, 1), face("Alpha", true, 2)]);

        assert_eq!(chosen, vec![("Alpha", 1)]);
    }

    #[test]
    fn family_dedupe_lists_each_family_once_even_when_interleaved() {
        let chosen = dedupe_families([
            face("Beta", false, 1),
            face("Alpha", false, 2),
            face("Beta", true, 3),
        ]);

        assert_eq!(chosen, vec![("Alpha", 2), ("Beta", 3)]);
    }

    #[test]
    fn definitions_without_a_face_are_the_defaults() {
        assert_eq!(definitions(None), FontDefinitions::default());
    }

    #[test]
    fn definitions_put_the_chosen_face_first_in_both_families() {
        let defaults = FontDefinitions::default();

        let definitions = definitions(Some(LoadedFace {
            bytes: vec![1, 2, 3],
            index: 2,
        }));

        assert_eq!(
            definitions.font_data[USER_FONT_KEY].index, 2,
            "the TTC face index reaches egui"
        );
        for family in [FontFamily::Proportional, FontFamily::Monospace] {
            let entries = &definitions.families[&family];
            assert_eq!(entries.first(), Some(&USER_FONT_KEY.to_owned()));
            for name in &defaults.families[&family] {
                assert!(
                    entries.contains(name),
                    "the built-in {name} stays as fallback"
                );
            }
        }
    }

    #[test]
    fn definitions_never_name_a_font_that_is_not_installed() {
        let definitions = definitions(Some(LoadedFace {
            bytes: vec![1, 2, 3],
            index: 0,
        }));

        for entries in definitions.families.values() {
            for name in entries {
                assert!(
                    definitions.font_data.contains_key(name),
                    "{name} would panic egui at layout time"
                );
            }
        }
    }

    #[test]
    fn the_filter_is_a_case_insensitive_substring() {
        assert!(matches_filter("DejaVu Sans", "dejavu"));
        assert!(matches_filter("DejaVu Sans", "  SANS "));
        assert!(!matches_filter("DejaVu Sans", "mono"));
        assert!(matches_filter("Anything", ""), "a blank filter matches all");
    }

    #[test]
    fn a_saved_family_that_is_gone_falls_back_silently_and_is_kept() {
        let store = write_store(
            "missing_family",
            r#"{"version":1,"base_size":16.0,"family":"No Such Family"}"#,
        );

        let config = FontConfig::load_from(Some(store.clone()));

        assert_eq!(config.family(), Some("No Such Family"));
        assert_eq!(
            definitions(None),
            FontDefinitions::default(),
            "an uninstalled family installs the built-in font"
        );
        cleanup(&store);
    }

    #[test]
    fn begin_opens_on_the_current_choice() {
        let mut window = FontWindow::default();

        window.begin(choice(16.0, Some("Some Family")));

        assert!(window.is_open());
        assert_eq!(window.draft(), &choice(16.0, Some("Some Family")));
        assert_eq!(window.preview_size(14.0), 16.0);
        assert_eq!(window.preview_family(None), Some("Some Family".to_owned()));
    }

    #[test]
    fn choose_previews_without_closing() {
        let mut window = FontWindow::default();
        window.begin(choice(16.0, Some("Alpha")));

        window.choose_size(22.0);
        window.choose_family(Some("Beta".to_owned()));

        assert!(window.is_open());
        assert_eq!(window.preview_size(14.0), 22.0);
        assert_eq!(window.preview_family(None), Some("Beta".to_owned()));
    }

    #[test]
    fn cancel_restores_the_choice_in_effect() {
        let mut window = FontWindow::default();
        window.begin(choice(16.0, Some("Alpha")));
        window.choose_size(30.0);
        window.choose_family(Some("Beta".to_owned()));

        assert_eq!(window.cancel(), Some(choice(16.0, Some("Alpha"))));

        assert!(!window.is_open());
        assert_eq!(window.preview_size(16.0), 16.0);
        assert_eq!(
            window.preview_family(Some("Alpha")),
            Some("Alpha".to_owned())
        );
        assert_eq!(
            window.cancel(),
            None,
            "a closed window has nothing to restore"
        );
    }

    #[test]
    fn accept_offers_the_chosen_choice_for_persistence() {
        let mut window = FontWindow::default();
        window.begin(choice(16.0, Some("Alpha")));
        window.choose_size(22.0);
        window.choose_family(Some("Beta".to_owned()));

        assert_eq!(window.accept(), Some(choice(22.0, Some("Beta"))));

        assert!(!window.is_open());
        assert_eq!(window.accept(), None);
    }

    #[test]
    fn accepting_an_unchanged_choice_persists_nothing() {
        let mut window = FontWindow::default();
        window.begin(choice(16.0, Some("Alpha")));

        assert_eq!(window.accept(), None);
    }

    #[test]
    fn accept_persists_through_the_config_store() {
        let store = temp_store("accept_persists");
        let mut config = FontConfig::load_from(Some(store.clone()));
        let mut window = FontWindow::default();
        window.begin(config.choice());
        window.choose_size(22.0);
        window.choose_family(Some("Beta".to_owned()));

        if let Some(accepted) = window.accept() {
            config.set(accepted.size, accepted.family);
        }

        let reloaded = FontConfig::load_from(Some(store.clone()));
        assert_eq!(reloaded.base_size(), 22.0);
        assert_eq!(reloaded.family(), Some("Beta"));
        cleanup(&store);
    }

    #[test]
    fn cancel_leaves_the_store_untouched() {
        let store = write_store(
            "cancel_persists",
            r#"{"version":1,"base_size":16.0,"family":"Alpha"}"#,
        );
        let before = std::fs::read_to_string(&store).unwrap();
        let config = FontConfig::load_from(Some(store.clone()));
        let mut window = FontWindow::default();
        window.begin(config.choice());
        window.choose_size(30.0);
        window.choose_family(Some("Beta".to_owned()));

        assert_eq!(window.cancel(), Some(choice(16.0, Some("Alpha"))));

        assert_eq!(std::fs::read_to_string(&store).unwrap(), before);
        assert_eq!(config.base_size(), 16.0);
        assert_eq!(config.family(), Some("Alpha"));
        cleanup(&store);
    }
}
