//! The GUI's global font setting: one base text size and an optional system
//! font family, persisted as `[font]` in the shared `settings.toml`, plus the
//! pure egui text-style and font-definition derivations that apply them.
//!
//! Only egui text styles and font definitions are derived. The pixel scale is
//! never touched, so the emulator image and the layout keep their size while
//! text grows, shrinks or changes typeface.

use std::collections::BTreeMap;
use std::path::PathBuf;
use std::sync::Arc;

use eframe::egui::{self, FontData, FontDefinitions, FontFamily, FontId, TextStyle};
use serde::{Deserialize, Serialize};

use crate::config::{self, CommitOutcome, Store};

/// Body text size before any setting is touched: egui's own default body
/// style, so a first run looks exactly as it did before this setting existed.
pub(crate) const DEFAULT_BASE_SIZE: f32 = 13.0;

/// Slider bounds; a persisted size outside them is clamped on load.
pub(crate) const MIN_BASE_SIZE: f32 = 8.0;
pub(crate) const MAX_BASE_SIZE: f32 = 32.0;

/// Key of the chosen family's face in egui's `font_data`.
pub(crate) const USER_FONT_KEY: &str = "user-font";

/// Key of the CJK fallback face, appended behind the chosen family.
pub(crate) const CJK_FALLBACK_FONT_KEY: &str = "cjk-fallback-font";

/// Family-name fragments of fonts that cover Han characters, best first.
/// fontdb exposes no glyph-coverage query, so discovery is a name heuristic;
/// the list only orders preferences, any hit is usable.
const CJK_FAMILIES: &[&str] = &[
    "noto sans cjk",
    "source han sans",
    "noto serif cjk",
    "source han serif",
    "noto sans sc",
    "noto sans tc",
    "noto sans jp",
    "noto sans kr",
    "noto serif sc",
    "noto serif tc",
    "noto serif jp",
    "noto serif kr",
    "sarasa",
    "lxgw",
    "wenquanyi",
    "source han",
    "pingfang",
    "hiragino sans",
    "hiragino mincho",
    "microsoft yahei",
    "microsoft jhenghei",
    "simhei",
    "simsun",
    "nsimsun",
    "songti",
    "heiti",
    "kaiti",
    "fangsong",
    "mingliu",
    "pmingliu",
    "yu gothic",
    "yu mincho",
    "meiryo",
    "ms gothic",
    "ms mincho",
    "droid sans fallback",
    "ar pl uming",
    "ar pl ukai",
    "unifont",
];

/// Small text relative to body: egui's 9px small against its 13px body.
const SMALL_RATIO: f32 = 9.0 / 13.0;
/// Heading relative to body: egui's 18px heading against its 13px body.
const HEADING_RATIO: f32 = 18.0 / 13.0;

fn default_base_size() -> f32 {
    DEFAULT_BASE_SIZE
}

/// The font setting as persisted in `[font]`. `store` is where mutations
/// write; it is not part of the file.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub(crate) struct FontConfig {
    /// Base text size, persisted as `size`. Missing takes the default;
    /// out-of-range and non-finite values are repaired on load.
    #[serde(rename = "size", default = "default_base_size")]
    pub(crate) base_size: f32,
    /// Chosen family; `None` (an omitted key) keeps egui's built-in font.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(crate) family: Option<String>,
    #[serde(skip)]
    store: Store,
}

impl Default for FontConfig {
    fn default() -> Self {
        Self {
            base_size: DEFAULT_BASE_SIZE,
            family: None,
            store: Store::default(),
        }
    }
}

impl FontConfig {
    /// Load `[font]` from the shared settings file, falling back to defaults.
    pub(crate) fn load() -> Self {
        Self::load_from(config::settings_path())
    }

    /// The test seam behind [`Self::load`].
    ///
    /// A missing file or section yields defaults; an invalid section defaults
    /// only itself with a logged warning. The store is kept so the next
    /// change writes the file.
    pub(crate) fn load_from(store: Option<PathBuf>) -> Self {
        let store = Store::at(store);
        let mut config = store
            .read_section::<Self>(&["font"], "font config")
            .unwrap_or_default();
        config.store = store;
        config.sanitize();
        config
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

    /// Commit size and family together as one logical change: validate
    /// (clamp the size, an empty family means built-in), apply in
    /// memory, persist the changed shape once, and report the outcome.
    /// An unchanged choice writes nothing.
    pub(crate) fn set(&mut self, choice: FontChoice) -> CommitOutcome {
        let size = clamp_size(choice.size);
        let family = choice.family.filter(|family| !family.trim().is_empty());
        if size == self.base_size && family == self.family {
            return CommitOutcome::Unchanged;
        }
        self.base_size = size;
        self.family = family;
        self.commit()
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

    /// Persist the current choice through the shared commit. Choosing
    /// the built-in font (no family) removes the old `family` leaf as
    /// part of the same commit, so obsolete-key cleanup is not a
    /// separate path.
    fn commit(&self) -> CommitOutcome {
        let remove: &[&[&str]] = if self.family.is_none() {
            &[&["family"]]
        } else {
            &[]
        };
        self.store
            .commit_section_removing(&["font"], self, remove, "font config")
    }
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
/// Monospace are the base, Small is 9/13 of it and Heading 18/13, exactly
/// egui's own proportions.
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

/// egui font definitions with the chosen face first in both families, the
/// optional CJK fallback right behind it, and the built-in fonts kept after
/// both as fallback, so a glyph neither face has still renders. Without any
/// face this is exactly egui's default.
///
/// Every family entry names a font that is in `font_data`: egui panics at
/// layout time on a dangling name.
pub(crate) fn definitions(
    face: Option<LoadedFace>,
    cjk_fallback: Option<LoadedFace>,
) -> FontDefinitions {
    let mut definitions = FontDefinitions::default();
    let mut order = Vec::new();
    for (key, face) in [(USER_FONT_KEY, face), (CJK_FALLBACK_FONT_KEY, cjk_fallback)] {
        let Some(face) = face else { continue };
        let mut data = FontData::from_owned(face.bytes);
        data.index = face.index;
        definitions.font_data.insert(key.to_owned(), Arc::new(data));
        order.push(key.to_owned());
    }
    // Both families: egui has no separate "UI" family, and the status bar and
    // dialogs use Monospace for some text. Fallback is list order, so the
    // chosen face stays primary for Latin text.
    for family in [FontFamily::Proportional, FontFamily::Monospace] {
        if let Some(entries) = definitions.families.get_mut(&family) {
            for (position, key) in order.iter().enumerate() {
                entries.insert(position, key.clone());
            }
        }
    }
    definitions
}

/// How preferred a family is as CJK fallback: the position of the first
/// matching fragment, or `None` when the name is not a known CJK family.
fn cjk_rank(family: &str) -> Option<usize> {
    let family = family.to_lowercase();
    CJK_FAMILIES
        .iter()
        .position(|candidate| family.contains(candidate))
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

    /// A CJK-capable system face for Chinese text, or `None` when no known
    /// CJK family is installed. Discovered by family name (fontdb has no
    /// coverage query) and cached by the caller.
    pub(crate) fn cjk_fallback(&self) -> Option<LoadedFace> {
        let (_, id) = dedupe_families(self.candidates())
            .into_iter()
            .filter_map(|(family, id)| cjk_rank(family).map(|rank| (rank, id)))
            .min_by_key(|(rank, _)| *rank)?;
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
        self.shown(accepted, self.draft.size)
    }

    /// The family to render the UI with this pass, same rule as the size. It
    /// borrows instead of cloning, because it runs every pass.
    pub(crate) fn preview_family<'a>(&'a self, accepted: Option<&'a str>) -> Option<&'a str> {
        self.shown(accepted, self.draft.family.as_deref())
    }

    /// What the UI shows this pass: the draft while the window is open,
    /// otherwise the accepted value.
    fn shown<T>(&self, accepted: T, draft: T) -> T {
        if self.open { draft } else { accepted }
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

    fn size(styles: &BTreeMap<TextStyle, FontId>, style: TextStyle) -> f32 {
        styles[&style].size
    }

    #[test]
    fn the_default_size_leaves_egui_looking_unchanged() {
        assert_eq!(
            text_styles(DEFAULT_BASE_SIZE),
            egui::style::default_text_styles(),
            "a first run must render exactly egui's own text styles"
        );
    }

    #[test]
    fn defaults_are_eguis_body_size_and_the_builtin_family() {
        let config = FontConfig::default();

        assert_eq!(config.base_size(), 13.0);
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
        config.set(choice(18.0, None));
        assert_eq!(FontConfig::load_from(Some(store.clone())).base_size(), 18.0);
        cleanup(&store);
    }

    #[test]
    fn a_corrupt_file_yields_defaults() {
        let store = write_store("corrupt", "[font\nsize = 20.0\n");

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
        config.set(choice(20.0, Some("Some Installed Family")));

        let body = std::fs::read_to_string(&store).unwrap();
        assert!(body.contains("[font]"), "{body}");
        assert!(body.contains("size = 20.0"), "{body}");
        assert!(
            body.contains("family = \"Some Installed Family\""),
            "{body}"
        );
        let reloaded = FontConfig::load_from(Some(store.clone()));
        assert_eq!(reloaded.base_size(), 20.0);
        assert_eq!(reloaded.family.as_deref(), Some("Some Installed Family"));
        cleanup(&store);
    }

    #[test]
    fn choosing_the_builtin_font_omits_the_family_key() {
        let store = temp_store("builtin");
        let mut config = FontConfig::load_from(Some(store.clone()));
        config.set(choice(20.0, Some("Some Installed Family")));

        config.set(choice(20.0, None));

        let body = std::fs::read_to_string(&store).unwrap();
        assert!(!body.contains("family"), "{body}");
        assert!(body.contains("size = 20.0"), "{body}");
        assert_eq!(FontConfig::load_from(Some(store.clone())).family, None);
        cleanup(&store);
    }

    #[test]
    fn font_json_is_not_read() {
        let store = temp_store("legacy");
        std::fs::create_dir_all(store.parent().unwrap()).unwrap();
        std::fs::write(
            store.parent().unwrap().join("font.json"),
            r#"{"version":1,"base_size":22.0,"family":"Alpha"}"#,
        )
        .unwrap();

        let config = FontConfig::load_from(Some(store.clone()));

        assert_eq!(config.base_size(), DEFAULT_BASE_SIZE);
        assert_eq!(config.family, None);
        cleanup(&store);
    }

    #[test]
    fn unknown_fields_and_missing_optionals_still_load() {
        let store = write_store(
            "lenient",
            "[font]\nsize = 18.0\nfrom_a_future_build = true\n",
        );
        let config = FontConfig::load_from(Some(store.clone()));
        assert_eq!(config.base_size(), 18.0);
        assert_eq!(config.family, None);
        cleanup(&store);

        let store = write_store("no_size", "[font]\n");
        assert_eq!(
            FontConfig::load_from(Some(store.clone())).base_size(),
            DEFAULT_BASE_SIZE,
            "a missing size takes the default"
        );
        cleanup(&store);
    }

    #[test]
    fn persisted_sizes_outside_the_range_are_clamped() {
        let store = write_store("clamp", "[font]\nsize = 999.0\n");
        assert_eq!(
            FontConfig::load_from(Some(store.clone())).base_size(),
            MAX_BASE_SIZE
        );
        cleanup(&store);

        let store = write_store("clamp-low", "[font]\nsize = -5.0\n");
        assert_eq!(
            FontConfig::load_from(Some(store.clone())).base_size(),
            MIN_BASE_SIZE
        );
        cleanup(&store);

        let store = write_store("clamp-nan", "[font]\nsize = nan\n");
        assert_eq!(
            FontConfig::load_from(Some(store.clone())).base_size(),
            DEFAULT_BASE_SIZE,
            "a non-finite size has no bound to clamp to"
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

        let store = write_store("blank_family", "[font]\nfamily = \"   \"\n");
        assert_eq!(FontConfig::load_from(Some(store.clone())).family, None);
        cleanup(&store);
    }

    #[test]
    fn text_styles_scale_from_the_base() {
        let styles = text_styles(20.0);

        assert_eq!(size(&styles, TextStyle::Body), 20.0);
        assert_eq!(size(&styles, TextStyle::Button), 20.0);
        assert_eq!(size(&styles, TextStyle::Monospace), 20.0);
        assert!((size(&styles, TextStyle::Small) - 20.0 * 9.0 / 13.0).abs() < 0.001);
        assert!((size(&styles, TextStyle::Heading) - 20.0 * 18.0 / 13.0).abs() < 0.001);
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
        assert!((style.text_styles[&TextStyle::Small].size - 20.0 * 9.0 / 13.0).abs() < 0.001);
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
        assert_eq!(definitions(None, None), FontDefinitions::default());
    }

    #[test]
    fn definitions_put_the_chosen_face_first_in_both_families() {
        let defaults = FontDefinitions::default();

        let definitions = definitions(
            Some(LoadedFace {
                bytes: vec![1, 2, 3],
                index: 2,
            }),
            None,
        );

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
    fn the_cjk_fallback_follows_the_chosen_face_in_both_families() {
        let definitions = definitions(
            Some(LoadedFace {
                bytes: vec![1, 2, 3],
                index: 0,
            }),
            Some(LoadedFace {
                bytes: vec![4, 5, 6],
                index: 1,
            }),
        );

        assert_eq!(definitions.font_data[CJK_FALLBACK_FONT_KEY].index, 1);
        for family in [FontFamily::Proportional, FontFamily::Monospace] {
            let entries = &definitions.families[&family];
            assert_eq!(entries[0], USER_FONT_KEY, "the chosen face stays primary");
            assert_eq!(
                entries[1], CJK_FALLBACK_FONT_KEY,
                "the fallback sits right behind it"
            );
        }
    }

    #[test]
    fn the_cjk_fallback_alone_precedes_the_builtins_in_both_families() {
        let defaults = FontDefinitions::default();
        let definitions = definitions(
            None,
            Some(LoadedFace {
                bytes: vec![4, 5, 6],
                index: 0,
            }),
        );

        for family in [FontFamily::Proportional, FontFamily::Monospace] {
            let entries = &definitions.families[&family];
            assert_eq!(entries.first(), Some(&CJK_FALLBACK_FONT_KEY.to_owned()));
            for name in &defaults.families[&family] {
                assert!(entries.contains(name), "the built-in {name} stays");
            }
        }
    }

    #[test]
    fn without_a_fallback_nothing_is_appended() {
        let definitions = definitions(
            Some(LoadedFace {
                bytes: vec![1, 2, 3],
                index: 0,
            }),
            None,
        );

        assert!(!definitions.font_data.contains_key(CJK_FALLBACK_FONT_KEY));
        for entries in definitions.families.values() {
            assert!(!entries.contains(&CJK_FALLBACK_FONT_KEY.to_owned()));
        }
    }

    #[test]
    fn cjk_ranking_prefers_known_cjk_families() {
        assert_eq!(cjk_rank("Noto Sans CJK SC"), Some(0));
        assert!(cjk_rank("PingFang SC").unwrap() > cjk_rank("Noto Sans CJK SC").unwrap());
        assert_eq!(cjk_rank("DejaVu Sans"), None);
    }

    #[test]
    fn definitions_never_name_a_font_that_is_not_installed() {
        let definitions = definitions(
            Some(LoadedFace {
                bytes: vec![1, 2, 3],
                index: 0,
            }),
            None,
        );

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
            "[font]\nsize = 16.0\nfamily = \"No Such Family\"\n",
        );

        let config = FontConfig::load_from(Some(store.clone()));

        assert_eq!(config.family(), Some("No Such Family"));
        assert_eq!(
            definitions(None, None),
            FontDefinitions::default(),
            "an uninstalled family installs the built-in font"
        );
        cleanup(&store);
    }

    #[test]
    fn a_font_save_keeps_other_sections_comments_and_unknown_keys() {
        let store = write_store(
            "preserve",
            "# my settings\n\n[font]\nunknown = \"keep\" # font note\n\n[language]\ntag = \"en\" # chosen\n\n[audio]\ngain = 0.5\n",
        );
        let mut config = FontConfig::load_from(Some(store.clone()));

        config.set(choice(20.0, Some("Alpha")));

        let body = std::fs::read_to_string(&store).unwrap();
        for kept in [
            "# my settings",
            "unknown = \"keep\" # font note",
            "tag = \"en\" # chosen",
            "[audio]",
            "gain = 0.5",
            "size = 20.0",
            "family = \"Alpha\"",
        ] {
            assert!(body.contains(kept), "{kept:?} lost from:\n{body}");
        }
        cleanup(&store);
    }

    #[test]
    fn another_sections_write_does_not_disturb_the_font() {
        let store = temp_store("isolation");
        let mut config = FontConfig::load_from(Some(store.clone()));
        config.set(choice(20.0, Some("Alpha")));

        #[derive(Serialize)]
        struct Language {
            tag: &'static str,
        }
        Store::at(Some(store.clone())).update_section(
            &["language"],
            &Language { tag: "zh-CN" },
            "language config",
        );

        let reloaded = FontConfig::load_from(Some(store.clone()));
        assert_eq!(reloaded.base_size(), 20.0);
        assert_eq!(reloaded.family.as_deref(), Some("Alpha"));
        cleanup(&store);
    }

    #[test]
    fn begin_opens_on_the_current_choice() {
        let mut window = FontWindow::default();

        window.begin(choice(16.0, Some("Some Family")));

        assert!(window.is_open());
        assert_eq!(window.draft(), &choice(16.0, Some("Some Family")));
        assert_eq!(window.preview_size(14.0), 16.0);
        assert_eq!(window.preview_family(None), Some("Some Family"));
    }

    #[test]
    fn choose_previews_without_closing() {
        let mut window = FontWindow::default();
        window.begin(choice(16.0, Some("Alpha")));

        window.choose_size(22.0);
        window.choose_family(Some("Beta".to_owned()));

        assert!(window.is_open());
        assert_eq!(window.preview_size(14.0), 22.0);
        assert_eq!(window.preview_family(None), Some("Beta"));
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
        assert_eq!(window.preview_family(Some("Alpha")), Some("Alpha"));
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
            config.set(accepted);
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
            "[font]\nsize = 16.0\nfamily = \"Alpha\"\n",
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
