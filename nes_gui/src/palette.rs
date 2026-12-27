//! The GUI's video palette choice: the builtin catalog, the persisted
//! [`PaletteSelection`] and the [`PaletteState`] runtime state.
//!
//! Only NES video is affected. The APU monitor and the GUI chrome keep their
//! own colors, and the palette is deliberately not part of a machine snapshot:
//! restoring a save state must not recolor the game.
//!
//! The selection is one string in the shared `settings.toml`:
//! `[palette] selection = "builtin:<id>"` or `"file:<path>"`. Labels are never
//! persisted, so a catalog label can change or translate without invalidating
//! a saved choice.

use std::fmt;
use std::path::{Path, PathBuf};

use eframe::egui;
use nes_core::nes::ppu::palette::ColorTheme;
use rust_i18n::t;
use serde::{Deserialize, Serialize};

use crate::config::{self, CommitOutcome, Store};

/// The prefix of a builtin selection.
const BUILTIN_PREFIX: &str = "builtin:";

/// One Video Palette payload: 64 RGB triples, the raw `.pal` layout.
const PALETTE_LEN: usize = 192;

/// The bytes of one Video Palette, named so the length is spelled once.
type PalettePayload = [u8; PALETTE_LEN];

/// The attribution body of the About Builtin Palettes modal.
///
/// Deliberately English in every locale: it is a credit and copyright
/// statement, and a translation could alter what it says. Only the menu item
/// and the dialog title are localized.
const ATTRIBUTION: &str = "Builtin NES palettes by Firebrandx (FBX):\n\
Digital Prime, Magnum, Smooth V2 and NES Classic.\n\n\
Source: https://www.firebrandx.com/nespalettes.html\n\n\
Palette copyright belongs to the original author.";

/// The title and body of the About Builtin Palettes modal. The title
/// follows the interface language; the body never does.
fn attribution() -> (String, &'static str) {
    (t!("palette.about.title").to_string(), ATTRIBUTION)
}

/// The About Builtin Palettes modal: its open state and its rendering.
///
/// Drawn with egui rather than a native message box. `rfd`'s Linux
/// xdg-portal backend implements a message box by spawning `zenity`, which is
/// not guaranteed to be installed, and silently returns when it is missing.
/// The attribution is plain text, so the app's own toolkit is enough.
#[derive(Debug, Default)]
pub(crate) struct AttributionDialog {
    open: bool,
}

impl AttributionDialog {
    /// Open the dialog on the next frame.
    pub(crate) fn open(&mut self) {
        self.open = true;
    }

    /// Whether the dialog is showing.
    pub(crate) fn is_open(&self) -> bool {
        self.open
    }

    /// Draw the modal while it is open. Reading it changes no palette state,
    /// so the active Video Palette is untouched.
    pub(crate) fn show(&mut self, ctx: &egui::Context) {
        if !self.is_open() {
            return;
        }
        let (title, body) = attribution();
        let response =
            egui::Modal::new(egui::Id::unique("about_builtin_palettes")).show(ctx, |ui| {
                ui.set_max_width(420.0);
                ui.heading(title);
                ui.separator();
                ui.label(body);
                ui.add_space(8.0);
                ui.button(t!("palette.about.close")).clicked()
            });
        if response.inner
            || response.backdrop_response.clicked()
            || ctx.input(|input| input.key_pressed(egui::Key::Escape))
        {
            self.open = false;
        }
    }
}

/// The prefix of a custom selection: the rest is the `.pal` file path.
const CUSTOM_PREFIX: &str = "file:";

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
    pub(crate) fn payload(self) -> &'static PalettePayload {
        match self {
            Self::Default => include_bytes!("../assets/palettes/default.pal"),
            Self::DigitalPrime => include_bytes!("../assets/palettes/digital-prime.pal"),
            Self::Magnum => include_bytes!("../assets/palettes/magnum.pal"),
            Self::SmoothV2 => include_bytes!("../assets/palettes/smooth-v2.pal"),
            Self::NesClassic => include_bytes!("../assets/palettes/nes-classic.pal"),
        }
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
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum PaletteSelection {
    Builtin(BuiltinPalette),
    /// A raw 192-byte `.pal` file the user picked. The path is referenced,
    /// never copied: the file stays under the user's control.
    Custom(PathBuf),
}

impl Default for PaletteSelection {
    fn default() -> Self {
        Self::Builtin(BuiltinPalette::default())
    }
}

impl PaletteSelection {
    /// The stable text stored in `settings.toml`.
    pub(crate) fn encode(&self) -> String {
        match self {
            Self::Builtin(builtin) => format!("{BUILTIN_PREFIX}{}", builtin.id()),
            Self::Custom(path) => format!("{CUSTOM_PREFIX}{}", path.to_string_lossy()),
        }
    }

    /// Decode a saved selection. Unknown prefixes, an empty ID or path and an
    /// unknown builtin ID are distinct, explicit failures.
    pub(crate) fn parse(text: &str) -> Result<Self, PaletteError> {
        let text = text.trim();
        if let Some(id) = text.strip_prefix(BUILTIN_PREFIX) {
            if id.is_empty() {
                return Err(PaletteError::MalformedSelection(text.to_owned()));
            }
            return Ok(Self::Builtin(BuiltinPalette::from_id(id)?));
        }
        if let Some(path) = text.strip_prefix(CUSTOM_PREFIX) {
            if path.is_empty() {
                return Err(PaletteError::MalformedSelection(text.to_owned()));
            }
            return Ok(Self::Custom(PathBuf::from(path)));
        }
        Err(PaletteError::MalformedSelection(text.to_owned()))
    }

    /// Read the payload this selection renders with. A custom file is read
    /// here, so callers decide when a file is (re)loaded.
    fn load_payload(&self) -> Result<PalettePayload, PaletteError> {
        match self {
            Self::Builtin(builtin) => Ok(*builtin.payload()),
            Self::Custom(path) => read_custom_palette(path),
        }
    }
}

/// Read and validate one custom `.pal` file: exactly 192 raw bytes.
fn read_custom_palette(path: &Path) -> Result<PalettePayload, PaletteError> {
    let bytes = match std::fs::read(path) {
        Ok(bytes) => bytes,
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => {
            return Err(PaletteError::NotFound(path.to_path_buf()));
        }
        Err(error) => {
            return Err(PaletteError::Unreadable {
                path: path.to_path_buf(),
                cause: error.to_string(),
            });
        }
    };
    let len = bytes.len();
    bytes.try_into().map_err(|_| PaletteError::InvalidLength {
        path: path.to_path_buf(),
        len,
    })
}

/// Why a saved or picked palette could not be used.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum PaletteError {
    /// The saved text is not a well-formed selection.
    MalformedSelection(String),
    /// A `builtin:` selection named an ID not in the catalog.
    UnknownBuiltin(String),
    /// A `file:` selection names a path that does not exist.
    NotFound(PathBuf),
    /// The custom file exists but cannot be read (a directory, permissions).
    Unreadable { path: PathBuf, cause: String },
    /// The custom file is not exactly [`PALETTE_LEN`] bytes.
    InvalidLength { path: PathBuf, len: usize },
}

impl PaletteError {
    /// The current-language reason for the status bar.
    pub(crate) fn reason(&self) -> String {
        match self {
            Self::MalformedSelection(text) => {
                t!("palette.error.malformed_selection", selection = text).to_string()
            }
            Self::UnknownBuiltin(id) => t!("palette.error.unknown_builtin", id = id).to_string(),
            Self::NotFound(path) => {
                t!("palette.error.not_found", path = path.display().to_string()).to_string()
            }
            Self::Unreadable { path, .. } => t!(
                "palette.error.unreadable",
                path = path.display().to_string()
            )
            .to_string(),
            Self::InvalidLength { path, len } => t!(
                "palette.error.invalid_length",
                path = path.display().to_string(),
                len = len
            )
            .to_string(),
        }
    }
}

impl fmt::Display for PaletteError {
    /// The localized reason, plus the raw cause `reason` leaves out.
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(&self.reason())?;
        if let Self::Unreadable { cause, .. } = self {
            write!(f, " ({cause})")?;
        }
        Ok(())
    }
}

/// The persisted `[palette]` table: one selection string.
///
/// `store` is where mutations write; it is not part of the file.
#[derive(Debug, Clone, Default, PartialEq, Serialize, Deserialize)]
pub(crate) struct PaletteConfig {
    /// Saved selection text (`builtin:<id>` or `file:<path>`). Missing means
    /// no saved choice.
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

    /// Commit one valid selection and report the outcome; picking
    /// the already-saved selection is `Unchanged` and writes nothing.
    fn commit(&mut self, selection: &PaletteSelection) -> CommitOutcome {
        let encoded = selection.encode();
        if self.selection.as_deref() == Some(encoded.as_str()) {
            return CommitOutcome::Unchanged;
        }
        self.selection = Some(encoded);
        self.store
            .commit_section(&["palette"], self, "palette config")
    }
}

/// The palette in effect: the saved choice when it resolves, otherwise the
/// default, plus why a saved choice was rejected.
///
/// The active payload is cached at load/selection time on purpose: editing a
/// custom `.pal` file on disk must not recolor the game until it is picked
/// again or the app restarts.
#[derive(Debug)]
pub(crate) struct PaletteState {
    config: PaletteConfig,
    active: PaletteSelection,
    /// The bytes the active selection resolved to, cached.
    payload: PalettePayload,
    error: Option<PaletteError>,
}

impl Default for PaletteState {
    fn default() -> Self {
        Self {
            config: PaletteConfig::default(),
            active: PaletteSelection::default(),
            payload: *BuiltinPalette::Default.payload(),
            error: None,
        }
    }
}

impl PaletteState {
    /// Load the saved selection. A malformed or unresolvable saved selection
    /// keeps its text on disk, renders the default and records the reason.
    pub(crate) fn load() -> Self {
        Self::load_from(config::settings_path())
    }

    /// The test seam behind [`Self::load`].
    pub(crate) fn load_from(store: Option<PathBuf>) -> Self {
        let config = PaletteConfig::load_from(store);
        let mut palette = Self {
            config,
            ..Self::default()
        };
        let Some(text) = palette.config.saved_selection() else {
            return palette;
        };
        let resolved = PaletteSelection::parse(text).and_then(|selection| {
            let payload = selection.load_payload()?;
            Ok((selection, payload))
        });
        match resolved {
            Ok((selection, payload)) => {
                palette.active = selection;
                palette.payload = payload;
            }
            Err(error) => {
                log::warn!("cannot use saved palette selection {text:?}: {error}");
                palette.error = Some(error);
            }
        }
        palette
    }

    /// The selection driving the picture.
    pub(crate) fn active(&self) -> PaletteSelection {
        self.active.clone()
    }

    /// Why the last saved or picked selection failed, until a later success.
    pub(crate) fn error(&self) -> Option<&PaletteError> {
        self.error.as_ref()
    }

    /// The color theme for the active selection, from the cached payload.
    /// This is the one place a theme is built.
    pub(crate) fn theme(&self) -> ColorTheme {
        ColorTheme::load_from_pal_buf(&self.payload)
    }

    /// Choose a palette as one commit: the file is read (again) first,
    /// so an unresolvable selection is rejected before anything applies
    /// or is written (the `Err` is the `Rejected` arm of the shared
    /// outcome) and keeps the previous selection and palette. On
    /// success the choice applies and persists, and the tuple reports
    /// the persistence outcome (`Persisted`, `AppliedOnly` when the
    /// write was refused, or `Unchanged`).
    pub(crate) fn select(
        &mut self,
        selection: PaletteSelection,
    ) -> Result<(ColorTheme, CommitOutcome), PaletteError> {
        match selection.load_payload() {
            Ok(payload) => {
                let outcome = self.config.commit(&selection);
                self.active = selection;
                self.payload = payload;
                self.error = None;
                Ok((self.theme(), outcome))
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
    use crate::config::test_support::{cleanup, temp_store, write_store};
    use std::collections::HashSet;
    use std::path::Path;

    /// A unique directory under the temp dir for one test's `.pal` files.
    fn temp_dir(tag: &str) -> PathBuf {
        std::env::temp_dir().join(format!("nes_gui_pal_file_{}_{tag}", std::process::id()))
    }

    /// Write `bytes` as a custom palette file and return its path.
    fn write_pal(tag: &str, bytes: &[u8]) -> PathBuf {
        let dir = temp_dir(tag);
        std::fs::create_dir_all(&dir).unwrap();
        let path = dir.join("custom.pal");
        std::fs::write(&path, bytes).unwrap();
        path
    }

    fn cleanup_pal(path: &Path) {
        std::fs::remove_dir_all(path.parent().unwrap()).unwrap();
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
                PALETTE_LEN,
                "{} must hold 64 RGB triples",
                builtin.id()
            );
        }
    }

    #[test]
    fn the_nes_default_builtin_matches_the_core_default() {
        // The GUI embeds its own copy so the builtin catalog stays
        // self-contained. If nes_core's default palette changes, the copy in
        // nes_gui/assets/palettes/default.pal must be updated to match.
        assert_eq!(
            BuiltinPalette::Default.payload().as_slice(),
            include_bytes!("../../nes_core/src/nes/ppu/default.pal").as_slice(),
            "the GUI NES Default payload must be the core default palette"
        );
    }

    #[test]
    fn first_run_and_the_default_selection_are_nes_default() {
        assert_eq!(BuiltinPalette::ALL[0], BuiltinPalette::Default);
        assert_eq!(
            PaletteSelection::default(),
            PaletteSelection::Builtin(BuiltinPalette::Default)
        );
        assert_eq!(
            PaletteState::load_from(None).active(),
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
        for text in ["", "   ", "default", "builtin:", "file:", "other:default"] {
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
    fn custom_selection_text_round_trips() {
        let selection = PaletteSelection::Custom(PathBuf::from("/tmp/my colors.pal"));
        assert_eq!(selection.encode(), "file:/tmp/my colors.pal");
        assert_eq!(PaletteSelection::parse(&selection.encode()), Ok(selection));
    }

    #[test]
    fn a_missing_section_means_the_default() {
        let path = temp_store("palette-missing");
        let palette = PaletteState::load_from(Some(path));

        assert_eq!(palette.active(), PaletteSelection::default());
        assert_eq!(palette.config.saved_selection(), None);
        assert_eq!(palette.error(), None);
    }

    #[test]
    fn the_settings_section_round_trips_through_a_temporary_file() {
        let path = temp_store("round-trip");
        let mut config = PaletteConfig::load_from(Some(path.clone()));
        config.commit(&PaletteSelection::Builtin(BuiltinPalette::Magnum));

        let body = std::fs::read_to_string(&path).unwrap();
        assert!(body.contains("[palette]"), "{body}");
        assert!(body.contains("selection = \"builtin:magnum\""), "{body}");

        let reloaded = PaletteConfig::load_from(Some(path.clone()));
        assert_eq!(reloaded.saved_selection(), Some("builtin:magnum"));
        assert_eq!(
            PaletteState::load_from(Some(path.clone())).active(),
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
            .commit(&PaletteSelection::Builtin(BuiltinPalette::NesClassic));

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

        let palette = PaletteState::load_from(Some(path.clone()));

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

        let palette = PaletteState::load_from(Some(path.clone()));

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

    /// Every text run egui emitted this frame, concatenated.
    fn rendered_text(output: &egui::FullOutput) -> String {
        fn collect(shape: &egui::Shape, out: &mut String) {
            match shape {
                egui::Shape::Text(text) => {
                    out.push_str(text.galley.text());
                    out.push('\n');
                }
                egui::Shape::Vec(shapes) => {
                    for shape in shapes {
                        collect(shape, out);
                    }
                }
                _ => {}
            }
        }
        let mut out = String::new();
        for clipped in &output.shapes {
            collect(&clipped.shape, &mut out);
        }
        out
    }

    #[test]
    fn the_attribution_modal_renders_its_credit_only_while_open() {
        let ctx = egui::Context::default();
        let mut dialog = AttributionDialog::default();
        assert!(!dialog.is_open());

        let mut closed = ctx.run_pass(egui::RawInput::default(), |ctx| dialog.show(ctx));
        assert!(!rendered_text(&closed).contains("Firebrandx"));
        closed.textures_delta.clear();

        dialog.open();
        assert!(dialog.is_open());
        // An area settles its size on the first pass and paints on the next.
        let mut first = ctx.run_pass(egui::RawInput::default(), |ctx| dialog.show(ctx));
        first.textures_delta.clear();
        let mut open = ctx.run_pass(egui::RawInput::default(), |ctx| dialog.show(ctx));
        open.textures_delta.clear();
        let text = rendered_text(&open);
        assert!(text.contains("Firebrandx (FBX)"), "{text}");
        assert!(
            text.contains("https://www.firebrandx.com/nespalettes.html"),
            "{text}"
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
        let mut palette = PaletteState::load_from(Some(path.clone()));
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

    #[test]
    fn a_valid_custom_file_applies_and_persists() {
        let store = temp_store("custom-apply");
        let bytes: PalettePayload = std::array::from_fn(|i| (i % 251) as u8);
        let pal = write_pal("apply", &bytes);
        let mut palette = PaletteState::load_from(Some(store.clone()));

        palette
            .select(PaletteSelection::Custom(pal.clone()))
            .expect("a 192-byte file is valid");

        assert_eq!(palette.active(), PaletteSelection::Custom(pal.clone()));
        assert_eq!(palette.payload, bytes);
        assert_eq!(palette.error(), None);
        let body = std::fs::read_to_string(&store).unwrap();
        assert!(
            body.contains(&format!("selection = \"file:{}\"", pal.display())),
            "{body}"
        );
        cleanup_pal(&pal);
        cleanup(&store);
    }

    #[test]
    fn a_custom_selection_round_trips_through_a_temporary_settings_file() {
        let store = temp_store("custom-round-trip");
        let selection = PaletteSelection::Custom(PathBuf::from("/tmp/my colors.pal"));

        let mut config = PaletteConfig::load_from(Some(store.clone()));
        config.commit(&selection);

        let body = std::fs::read_to_string(&store).unwrap();
        assert!(
            body.contains("selection = \"file:/tmp/my colors.pal\""),
            "{body}"
        );
        assert_eq!(
            PaletteConfig::load_from(Some(store.clone())).saved_selection(),
            Some("file:/tmp/my colors.pal")
        );
        cleanup(&store);
    }

    #[test]
    fn a_saved_custom_file_is_active_at_startup() {
        let store = temp_store("custom-startup");
        let bytes = [9u8; PALETTE_LEN];
        let pal = write_pal("startup", &bytes);
        std::fs::create_dir_all(store.parent().unwrap()).unwrap();
        std::fs::write(
            &store,
            format!("[palette]\nselection = \"file:{}\"\n", pal.display()),
        )
        .unwrap();

        let palette = PaletteState::load_from(Some(store.clone()));

        assert_eq!(palette.active(), PaletteSelection::Custom(pal.clone()));
        assert_eq!(palette.payload, bytes);
        assert_eq!(palette.error(), None);
        cleanup_pal(&pal);
        cleanup(&store);
    }

    #[test]
    fn a_missing_custom_file_is_rejected() {
        let path = temp_dir("missing").join("absent.pal");

        let Err(error) = PaletteSelection::Custom(path.clone()).load_payload() else {
            panic!("rejected");
        };

        assert_eq!(error, PaletteError::NotFound(path));
    }

    #[test]
    fn an_unreadable_custom_path_is_rejected() {
        // A directory is the portable "cannot read this as a file" case.
        let dir = temp_dir("unreadable");
        std::fs::create_dir_all(&dir).unwrap();

        let Err(error) = PaletteSelection::Custom(dir.clone()).load_payload() else {
            panic!("rejected");
        };

        assert!(
            matches!(&error, PaletteError::Unreadable { path, .. } if path == &dir),
            "{error:?}"
        );
        std::fs::remove_dir_all(&dir).unwrap();
    }

    #[test]
    fn short_and_long_custom_files_are_rejected() {
        for (tag, len) in [("short", 191), ("long", 193)] {
            let path = write_pal(tag, &vec![0u8; len]);
            let Err(error) = PaletteSelection::Custom(path.clone()).load_payload() else {
                panic!("rejected");
            };
            assert_eq!(
                error,
                PaletteError::InvalidLength {
                    path: path.clone(),
                    len
                }
            );
            cleanup_pal(&path);
        }
    }

    #[test]
    fn a_bad_saved_custom_file_renders_the_default_and_keeps_the_selection() {
        let store = temp_store("custom-bad-startup");
        let missing = temp_dir("bad-startup").join("gone.pal");
        let saved = format!("file:{}", missing.display());
        std::fs::create_dir_all(store.parent().unwrap()).unwrap();
        std::fs::write(&store, format!("[palette]\nselection = \"{saved}\"\n")).unwrap();

        let palette = PaletteState::load_from(Some(store.clone()));

        assert_eq!(palette.active(), PaletteSelection::default());
        assert_eq!(palette.payload, *BuiltinPalette::Default.payload());
        assert_eq!(palette.error(), Some(&PaletteError::NotFound(missing)));
        assert_eq!(palette.config.saved_selection(), Some(saved.as_str()));
        cleanup(&store);
    }

    #[test]
    fn re_picking_the_same_path_reloads_it_from_disk() {
        let store = temp_store("custom-repick");
        let pal = write_pal("repick", &[1u8; PALETTE_LEN]);
        let mut palette = PaletteState::load_from(Some(store.clone()));
        palette
            .select(PaletteSelection::Custom(pal.clone()))
            .unwrap();

        std::fs::write(&pal, [2u8; PALETTE_LEN]).unwrap();
        assert_eq!(
            palette.payload, [1u8; PALETTE_LEN],
            "editing the file does not reload it"
        );

        palette
            .select(PaletteSelection::Custom(pal.clone()))
            .expect("picking the same path reads it again");
        assert_eq!(palette.payload, [2u8; PALETTE_LEN]);
        cleanup_pal(&pal);
        cleanup(&store);
    }

    #[test]
    fn a_failed_custom_pick_keeps_the_previous_palette_and_selection() {
        let store = temp_store("custom-keep");
        let good = write_pal("keep-good", &[3u8; PALETTE_LEN]);
        let bad = write_pal("keep-bad", &[0u8; 10]);
        let mut palette = PaletteState::load_from(Some(store.clone()));
        palette
            .select(PaletteSelection::Custom(good.clone()))
            .unwrap();

        let Err(error) = palette.select(PaletteSelection::Custom(bad)) else {
            panic!("a 10-byte file is rejected");
        };

        assert!(matches!(error, PaletteError::InvalidLength { len: 10, .. }));
        assert_eq!(palette.active(), PaletteSelection::Custom(good.clone()));
        assert_eq!(palette.payload, [3u8; PALETTE_LEN]);
        assert!(palette.error().is_some());
        assert!(
            std::fs::read_to_string(&store)
                .unwrap()
                .contains(&format!("file:{}", good.display()))
        );

        palette
            .select(PaletteSelection::Builtin(BuiltinPalette::Magnum))
            .expect("a builtin always resolves");
        assert_eq!(palette.error(), None, "a later success clears the reason");
        cleanup_pal(&good);
        cleanup(&store);
    }
}
