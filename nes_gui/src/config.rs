//! Shared persistence for the GUI's settings.
//!
//! Every GUI preference is moving into one `settings.toml`; [`Store`] owns
//! parsing and writing that document so comments, formatting, unknown keys and
//! sections a build does not know all survive. The versioned JSON scaffolding
//! (`read`, `parse_versioned`, `write`) stays until each settings module has
//! moved off its own `*.json` file.

use std::path::{Path, PathBuf};

use serde::{Deserialize, Serialize, de::DeserializeOwned};
use toml_edit::{DocumentMut, InlineTable, Item, Table, Value};

/// The platform app config dir, when the platform has one. Every GUI setting
/// lives here, in the shared [`SETTINGS_FILE`] or (until each module moves) in
/// its legacy JSON file, beside the Recent ROMs list.
pub(crate) fn config_dir() -> Option<PathBuf> {
    directories::ProjectDirs::from("", "", "nes_gui").map(|dirs| dirs.config_dir().to_path_buf())
}

/// The one settings file all GUI preferences are persisted in.
pub(crate) const SETTINGS_FILE: &str = "settings.toml";

/// The shared settings file in the app config dir, when the platform has one.
pub(crate) fn settings_path() -> Option<PathBuf> {
    config_dir().map(|dir| dir.join(SETTINGS_FILE))
}

/// Where one settings file lives.
///
/// Two stores are always equal: the path is where a config lives, not what it
/// means, so a config's derived equality ignores it.
#[derive(Debug, Clone, Default)]
pub(crate) struct Store {
    path: Option<PathBuf>,
}

impl PartialEq for Store {
    fn eq(&self, _other: &Self) -> bool {
        true
    }
}

impl Eq for Store {}

/// One versioned config body, classified against the version this build
/// writes.
#[derive(Debug)]
pub(crate) enum Versioned<T> {
    /// The body is the current schema.
    Current(T),
    /// The body is an older schema (version 1 up to the current one) that the
    /// caller may migrate.
    Older,
    /// Unreadable, corrupt or not a version this build can use: take defaults.
    Unusable,
}

/// Smallest shape needed to decide whether the schema is one we understand,
/// so a future version's changed fields still report "unsupported version"
/// instead of a parse error.
#[derive(Deserialize)]
struct VersionProbe {
    version: u32,
}

/// The shared settings document as a save sees it. A parse failure is kept
/// apart from a missing file because a save must never overwrite a file it
/// cannot parse.
enum SettingsDocument {
    Missing,
    Loaded(DocumentMut),
    Unusable,
}

/// Walk `section` from the document root. `Ok(None)` is a missing section
/// (defaults); `Err` is a malformed one, where an intermediate key is not a
/// table.
fn section_item<'a>(
    mut item: &'a Item,
    section: &[&str],
) -> Result<Option<&'a Item>, &'static str> {
    for key in section {
        let Some(table) = item.as_table() else {
            return Err("a parent section is not a table");
        };
        match table.get(key) {
            Some(next) => item = next,
            None => return Ok(None),
        }
    }
    Ok(Some(item))
}

/// The table at `section`, creating missing tables on the way. `None` when an
/// existing key on the path is not a table: the save refuses rather than
/// destroying the hand edit.
fn section_table_mut<'a>(table: &'a mut Table, section: &[&str]) -> Option<&'a mut Table> {
    let Some((key, rest)) = section.split_first() else {
        return Some(table);
    };
    if !table.contains_key(key) {
        let mut child = Table::new();
        // Only the final table owns a header; parents exist to hold it.
        child.set_implicit(!rest.is_empty());
        table.insert(key, Item::Table(child));
    }
    section_table_mut(table.get_mut(key)?.as_table_mut()?, rest)
}

/// Merge `incoming` into `existing` leaf by leaf: keys the value omits keep
/// their old item (and comment), keys it carries are set in place.
fn merge_table(existing: &mut Table, incoming: Table) {
    for (key, value) in incoming {
        match existing.get_mut(&key) {
            Some(old) => merge_item(old, value),
            None => {
                existing.insert(&key, value);
            }
        }
    }
}

/// Set one item, recursing into tables and keeping the old value's comment
/// and spacing when the new one is a value. A changed kind replaces it whole.
fn merge_item(existing: &mut Item, incoming: Item) {
    match (existing, incoming) {
        (Item::Table(old), Item::Table(new)) => merge_table(old, new),
        (old, mut new) => {
            let decor = old.as_value().map(|value| value.decor().clone());
            if let (Some(decor), Some(value)) = (decor, new.as_value_mut()) {
                *value.decor_mut() = decor;
            }
            *old = new;
        }
    }
}

/// Delete the leaf at `path` from `table`, then every table on the path that
/// the deletion left empty. Unknown leaves are never touched.
fn remove_leaf(table: &mut Table, path: &[&str]) -> bool {
    let Some((key, rest)) = path.split_first() else {
        return false;
    };
    if rest.is_empty() {
        return table.remove(key).is_some();
    }
    let (removed, empty) = {
        let Some(item) = table.get_mut(key) else {
            return false;
        };
        let removed = match item {
            Item::Table(child) => remove_leaf(child, rest),
            Item::Value(Value::InlineTable(child)) => remove_inline_leaf(child, rest),
            _ => false,
        };
        let empty = match item {
            Item::Table(child) => child.is_empty(),
            Item::Value(Value::InlineTable(child)) => child.is_empty(),
            _ => false,
        };
        (removed, empty)
    };
    if removed && empty {
        table.remove(key);
    }
    removed
}

/// [`remove_leaf`] for a hand-written inline table.
fn remove_inline_leaf(table: &mut InlineTable, path: &[&str]) -> bool {
    let Some((key, rest)) = path.split_first() else {
        return false;
    };
    if rest.is_empty() {
        return table.remove(key).is_some();
    }
    let (removed, empty) = {
        let Some(item) = table.get_mut(key) else {
            return false;
        };
        let removed = match item {
            Value::InlineTable(child) => remove_inline_leaf(child, rest),
            _ => false,
        };
        let empty = matches!(item, Value::InlineTable(child) if child.is_empty());
        (removed, empty)
    };
    if removed && empty {
        table.remove(key);
    }
    removed
}

/// Turn inline tables into ordinary tables so a nested map persists as
/// `[parent.child]` headers rather than `child = { ... }` values. The two are
/// equal TOML, but the table form is what the settings schema documents and
/// what hand editing expects.
fn normalize_tables(table: &mut Table) {
    for (_, item) in table.iter_mut() {
        if let Item::Value(Value::InlineTable(inline)) = item {
            *item = Item::Table(inline.clone().into_table());
        }
        match item {
            Item::Table(child) => normalize_tables(child),
            Item::ArrayOfTables(array) => array.iter_mut().for_each(normalize_tables),
            _ => {}
        }
    }
}

impl Store {
    /// A store at an explicit path: the test seam. `None` keeps the config in
    /// memory only.
    pub(crate) fn at(path: Option<PathBuf>) -> Self {
        Self { path }
    }

    /// The persisted path, or an empty path when there is none.
    pub(crate) fn path(&self) -> &Path {
        self.path.as_deref().unwrap_or_else(|| Path::new(""))
    }

    /// The settings document, parsed. A missing file is [`SettingsDocument::Missing`]
    /// (an empty document to a save); an unreadable or unparseable one is
    /// [`SettingsDocument::Unusable`] after one warning, so every section can
    /// fall back independently.
    fn settings(&self, name: &str) -> SettingsDocument {
        let Some(path) = self.path.as_ref() else {
            return SettingsDocument::Missing;
        };
        match std::fs::read_to_string(path) {
            Ok(body) => match body.parse::<DocumentMut>() {
                Ok(document) => SettingsDocument::Loaded(document),
                Err(error) => {
                    log::warn!(
                        "cannot parse {name} {} ({error}); using defaults",
                        path.display()
                    );
                    SettingsDocument::Unusable
                }
            },
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => SettingsDocument::Missing,
            Err(error) => {
                log::warn!(
                    "cannot read {name} {} ({error}); using defaults",
                    path.display()
                );
                SettingsDocument::Unusable
            }
        }
    }

    /// Read the table at `section` into `T`.
    ///
    /// A missing section, an absent store or a file that does not parse yields
    /// `None`, which callers treat as their default. A section that exists but
    /// cannot be deserialized logs and defaults only itself, leaving the other
    /// sections readable.
    pub(crate) fn read_section<T: DeserializeOwned>(
        &self,
        section: &[&str],
        name: &str,
    ) -> Option<T> {
        let SettingsDocument::Loaded(document) = self.settings(name) else {
            return None;
        };
        let item = match section_item(document.as_item(), section) {
            Ok(Some(item)) => item,
            Ok(None) => return None,
            Err(reason) => {
                log::warn!(
                    "cannot read {} from {name} {} ({reason}); using defaults",
                    section.join("."),
                    self.path().display()
                );
                return None;
            }
        };
        let Some(table) = item.as_table() else {
            log::warn!(
                "cannot read {} from {name} {} (not a table); using defaults",
                section.join("."),
                self.path().display()
            );
            return None;
        };
        match toml_edit::de::from_document::<T>(DocumentMut::from(table.clone())) {
            Ok(value) => Some(value),
            Err(error) => {
                log::warn!(
                    "cannot read {} from {name} {} ({error}); using defaults",
                    section.join("."),
                    self.path().display()
                );
                None
            }
        }
    }

    /// Merge `value` into the table at `section`, leaf by leaf.
    ///
    /// The document is read first and written back, so comments, formatting,
    /// unknown keys and every other section survive. Keys the value omits are
    /// left as they are; a key that exists keeps its comment. A file that
    /// cannot be parsed is never overwritten: the save is refused after a
    /// warning, while the caller's in-memory value still applies. Write
    /// failures are only logged too. Nothing is written when the merged
    /// document is unchanged.
    pub(crate) fn update_section<T: Serialize + ?Sized>(
        &self,
        section: &[&str],
        value: &T,
        name: &str,
    ) {
        self.update_section_removing(section, value, &[], name);
    }

    /// Merge `value` into the table at `section` like [`Self::update_section`],
    /// then delete each leaf named by `remove`.
    ///
    /// A removal path is relative to `section` (`&["Mute", "ctrl"]` removes
    /// `ctrl` from `[section.Mute]`). Missing paths are ignored, and a table
    /// left empty by the deletions is removed. Only the named leaves are
    /// touched, so unknown keys, comments and other sections survive. The
    /// section itself is kept even when empty, so an "everything unbound"
    /// save still reads back as empty rather than as a missing section (which
    /// means defaults).
    pub(crate) fn update_section_removing<T: Serialize + ?Sized>(
        &self,
        section: &[&str],
        value: &T,
        remove: &[&[&str]],
        name: &str,
    ) {
        let Some(path) = self.path.as_ref() else {
            return;
        };
        let (mut document, original) = match self.settings(name) {
            SettingsDocument::Missing => (DocumentMut::new(), String::new()),
            SettingsDocument::Loaded(document) => {
                let original = document.to_string();
                (document, original)
            }
            SettingsDocument::Unusable => return,
        };
        let mut incoming = match toml_edit::ser::to_document(value) {
            Ok(document) => document.into_table(),
            Err(error) => {
                log::warn!("cannot serialize {name}: {error}");
                return;
            }
        };
        normalize_tables(&mut incoming);
        if incoming.is_empty() && remove.is_empty() {
            return;
        }
        let Some(table) = section_table_mut(document.as_table_mut(), section) else {
            log::warn!(
                "cannot update {name} {}: a parent section is not a table",
                section.join(".")
            );
            return;
        };
        merge_table(table, incoming);
        for leaf in remove {
            remove_leaf(table, leaf);
        }

        let body = document.to_string();
        if body == original {
            return;
        }
        if let Some(parent) = path.parent()
            && let Err(error) = std::fs::create_dir_all(parent)
        {
            log::warn!("cannot create {name} dir {}: {error}", parent.display());
            return;
        }
        if let Err(error) = std::fs::write(path, body) {
            log::warn!("cannot write {name} {}: {error}", path.display());
        }
    }

    /// Remove one leaf `key` from the table at `section`, leaving its
    /// siblings, comments, unknown keys and every other section as they are.
    ///
    /// [`Self::update_section`] merges, so a value that disappears from the
    /// serialized form (an omitted optional field) would keep its old entry.
    /// This is the smallest explicit counterpart: a missing store, file,
    /// section or key is a no-op, and an unparseable file is never rewritten.
    pub(crate) fn remove_section_key(&self, section: &[&str], key: &str, name: &str) {
        let Some(path) = self.path.as_ref() else {
            return;
        };
        let (mut document, original) = match self.settings(name) {
            SettingsDocument::Missing => return,
            SettingsDocument::Loaded(document) => {
                let original = document.to_string();
                (document, original)
            }
            SettingsDocument::Unusable => return,
        };
        let mut table = document.as_table_mut();
        for part in section {
            match table.get_mut(part).and_then(Item::as_table_mut) {
                Some(next) => table = next,
                None => return,
            }
        }
        if table.remove(key).is_none() {
            return;
        }
        let body = document.to_string();
        if body == original {
            return;
        }
        if let Err(error) = std::fs::write(path, body) {
            log::warn!("cannot write {name} {}: {error}", path.display());
        }
    }

    /// The file body, or `None` when there is no store or it cannot be read.
    /// A read failure is logged as `name`.
    pub(crate) fn read(&self, name: &str) -> Option<String> {
        let path = self.path.as_ref()?;
        match std::fs::read_to_string(path) {
            Ok(body) => Some(body),
            Err(error) => {
                log::warn!(
                    "cannot read {name} {} ({error}); using defaults",
                    path.display()
                );
                None
            }
        }
    }

    /// Parse `body` as version `version` of `T`, logging with `name`.
    pub(crate) fn parse_versioned<T: DeserializeOwned>(
        &self,
        body: &str,
        name: &str,
        version: u32,
    ) -> Versioned<T> {
        let path = self.path();
        match serde_json::from_str::<VersionProbe>(body) {
            Ok(probe) if probe.version == version => match serde_json::from_str::<T>(body) {
                Ok(value) => Versioned::Current(value),
                Err(error) => {
                    log::warn!(
                        "cannot parse {name} {} ({error}); using defaults",
                        path.display()
                    );
                    Versioned::Unusable
                }
            },
            Ok(probe) if probe.version >= 1 && probe.version < version => Versioned::Older,
            Ok(probe) => {
                log::warn!(
                    "unsupported {name} version {} in {}; using defaults",
                    probe.version,
                    path.display()
                );
                Versioned::Unusable
            }
            Err(error) => {
                log::warn!(
                    "cannot parse {name} {} ({error}); using defaults",
                    path.display()
                );
                Versioned::Unusable
            }
        }
    }

    /// Write `value` back. Failures are logged, not surfaced: the in-memory
    /// value still applies for this session.
    pub(crate) fn write<T: Serialize>(&self, value: &T, name: &str) {
        let Some(store) = &self.path else {
            return;
        };
        if let Some(parent) = store.parent()
            && let Err(error) = std::fs::create_dir_all(parent)
        {
            log::warn!("cannot create {name} dir {}: {error}", parent.display());
            return;
        }
        let body = match serde_json::to_string_pretty(value) {
            Ok(body) => body,
            Err(error) => {
                log::warn!("cannot serialize {name}: {error}");
                return;
            }
        };
        if let Err(error) = std::fs::write(store, body) {
            log::warn!("cannot write {name} {}: {error}", store.display());
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde::{Deserialize, Serialize};

    /// A stand-in for one settings table; the Store tests never depend on a
    /// real settings module.
    #[derive(Debug, Default, PartialEq, Serialize, Deserialize)]
    struct Sample {
        #[serde(default)]
        tag: Option<String>,
        #[serde(default)]
        size: Option<f32>,
    }

    /// A unique store path under the temp dir, cleaned by the caller.
    fn temp_store(tag: &str) -> PathBuf {
        std::env::temp_dir()
            .join(format!("nes_gui_config_{}_{tag}", std::process::id()))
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
    fn reads_one_section_into_a_typed_value() {
        let store = write_store(
            "read",
            "# a comment\ntag = \"stray\"\n\n[language]\ntag = \"zh-CN\"\n\n[font]\nsize = 12.0\n",
        );

        let language =
            Store::at(Some(store.clone())).read_section::<Sample>(&["language"], "test config");
        assert_eq!(
            language,
            Some(Sample {
                tag: Some("zh-CN".to_owned()),
                size: None,
            })
        );
        cleanup(&store);
    }

    #[test]
    fn updates_one_section_and_creates_it_when_missing() {
        let store = temp_store("update");
        let value = Sample {
            tag: Some("zh-CN".to_owned()),
            size: None,
        };

        Store::at(Some(store.clone())).update_section(&["language"], &value, "test config");

        let body = std::fs::read_to_string(&store).unwrap();
        assert!(body.contains("[language]"), "{body}");
        assert!(body.contains("tag = \"zh-CN\""), "{body}");
        cleanup(&store);
    }

    #[test]
    fn updating_keeps_comments_unknown_keys_and_other_sections() {
        let store = write_store(
            "preserve",
            "# top comment\n\n[font]\nsize = 12.0 # keep this\nunknown = \"keep\"\n\n[language]\ntag = \"en\" # language comment\nfuture = \"keep\"\n\n[audio]\ngain = 0.5\n",
        );
        let value = Sample {
            tag: Some("zh-CN".to_owned()),
            size: None,
        };

        Store::at(Some(store.clone())).update_section(&["language"], &value, "test config");

        let body = std::fs::read_to_string(&store).unwrap();
        assert!(body.contains("# top comment"), "{body}");
        assert!(body.contains("size = 12.0 # keep this"), "{body}");
        assert!(body.contains("unknown = \"keep\""), "{body}");
        assert!(
            body.contains("tag = \"zh-CN\" # language comment"),
            "{body}"
        );
        assert!(body.contains("[audio]"), "{body}");
        assert!(body.contains("gain = 0.5"), "{body}");
        cleanup(&store);
    }

    #[test]
    fn updating_refuses_to_overwrite_an_unparseable_file() {
        let broken = "# my notes\n[language\ntag = \"en\"\n";
        let store = write_store("refuse", broken);
        let value = Sample {
            tag: Some("zh-CN".to_owned()),
            size: None,
        };

        Store::at(Some(store.clone())).update_section(&["language"], &value, "test config");

        assert_eq!(std::fs::read_to_string(&store).unwrap(), broken);
        cleanup(&store);
    }

    #[test]
    fn updating_with_removals_deletes_only_the_named_leaves() {
        let store = write_store(
            "remove",
            "[language]\ntag = \"en\" # keep\nsize = 12.0\nkeep = \"yes\"\n",
        );
        let value = Sample {
            tag: Some("zh-CN".to_owned()),
            size: None,
        };

        Store::at(Some(store.clone())).update_section_removing(
            &["language"],
            &value,
            &[&["size"]],
            "test config",
        );

        let body = std::fs::read_to_string(&store).unwrap();
        assert!(body.contains("tag = \"zh-CN\" # keep"), "{body}");
        assert!(!body.contains("size"), "{body}");
        assert!(body.contains("keep = \"yes\""), "{body}");
        cleanup(&store);
    }

    #[test]
    fn a_table_left_empty_by_removals_is_removed() {
        let store = write_store(
            "prune",
            "[hotkeys.Mute]\nkey = \"M\"\n\n[hotkeys.Exit]\nkey = \"Q\"\n",
        );
        let empty = std::collections::BTreeMap::<&str, &str>::new();

        Store::at(Some(store.clone())).update_section_removing(
            &["hotkeys"],
            &empty,
            &[&["Mute", "key"]],
            "test config",
        );

        let body = std::fs::read_to_string(&store).unwrap();
        assert!(!body.contains("[hotkeys.Mute]"), "{body}");
        assert!(body.contains("[hotkeys.Exit]"), "{body}");
        cleanup(&store);
    }

    #[test]
    fn updates_and_reads_a_nested_section() {
        let store = temp_store("nested");
        let value = Sample {
            tag: Some("Z".to_owned()),
            size: None,
        };

        Store::at(Some(store.clone())).update_section(
            &["input", "port1", "keyboard"],
            &value,
            "test config",
        );

        let body = std::fs::read_to_string(&store).unwrap();
        assert!(body.contains("[input.port1.keyboard]"), "{body}");
        assert_eq!(
            Store::at(Some(store.clone()))
                .read_section::<Sample>(&["input", "port1", "keyboard"], "test config"),
            Some(value)
        );
        cleanup(&store);
    }

    #[test]
    fn an_unchanged_update_writes_nothing() {
        let store = temp_store("lazy");

        Store::at(Some(store.clone())).update_section(
            &["language"],
            &Sample::default(),
            "test config",
        );

        assert!(
            !store.exists(),
            "the file is created only when a value changes"
        );
        if store.exists() {
            cleanup(&store);
        }
    }

    #[test]
    fn missing_sections_yield_defaults() {
        let store = write_store("missing", "[font]\nsize = 12.0\n");

        assert_eq!(
            Store::at(Some(store.clone())).read_section::<Sample>(&["language"], "test config"),
            None
        );
        cleanup(&store);
    }

    #[test]
    fn a_whole_file_syntax_error_defaults_every_section() {
        let path = write_store("whole-error", "[language\ntag = \"en\"\n");
        let store = Store::at(Some(path.clone()));
        assert_eq!(
            store.read_section::<Sample>(&["language"], "test config"),
            None
        );
        assert_eq!(store.read_section::<Sample>(&["font"], "test config"), None);
        cleanup(&path);
    }

    #[test]
    fn one_invalid_section_defaults_only_itself() {
        let path = write_store(
            "section-error",
            "[language]\ntag = 5\n\n[font]\nsize = 12.0\n",
        );
        let store = Store::at(Some(path.clone()));
        assert_eq!(
            store.read_section::<Sample>(&["language"], "test config"),
            None
        );
        assert_eq!(
            store.read_section::<Sample>(&["font"], "test config"),
            Some(Sample {
                tag: None,
                size: Some(12.0),
            })
        );
        cleanup(&path);
    }

    #[test]
    fn removing_a_leaf_key_keeps_comments_unknown_keys_and_other_sections() {
        let store = write_store(
            "remove",
            "# top comment\n\n[font]\nsize = 12.0 # keep this\nfamily = \"Alpha\"\nunknown = \"keep\"\n\n[language]\ntag = \"en\"\n",
        );

        Store::at(Some(store.clone())).remove_section_key(&["font"], "family", "test config");

        let body = std::fs::read_to_string(&store).unwrap();
        assert!(!body.contains("family"), "{body}");
        assert!(body.contains("# top comment"), "{body}");
        assert!(body.contains("size = 12.0 # keep this"), "{body}");
        assert!(body.contains("unknown = \"keep\""), "{body}");
        assert!(body.contains("tag = \"en\""), "{body}");
        cleanup(&store);
    }

    #[test]
    fn removing_a_missing_key_or_section_writes_nothing() {
        let path = write_store("remove-missing", "[font]\nsize = 12.0\n");
        let before = std::fs::read_to_string(&path).unwrap();
        let store = Store::at(Some(path.clone()));

        store.remove_section_key(&["font"], "family", "test config");
        store.remove_section_key(&["audio"], "gain", "test config");

        assert_eq!(std::fs::read_to_string(&path).unwrap(), before);
        cleanup(&path);
    }

    #[test]
    fn removing_refuses_to_rewrite_an_unparseable_file() {
        let broken = "# my notes\n[font\nsize = 12.0\n";
        let path = write_store("remove-refuse", broken);

        Store::at(Some(path.clone())).remove_section_key(&["font"], "family", "test config");

        assert_eq!(std::fs::read_to_string(&path).unwrap(), broken);
        cleanup(&path);
    }
}
