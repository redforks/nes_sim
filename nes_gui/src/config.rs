//! Shared persistence for the GUI's settings.
//!
//! Every GUI preference is moving into one `settings.toml`; [`Store`] owns
//! parsing and writing that document so comments, formatting, unknown keys and
//! sections a build does not know all survive.

use std::collections::HashSet;
use std::path::{Path, PathBuf};
use std::sync::{Mutex, OnceLock};

use serde::{Serialize, de::DeserializeOwned};
use toml_edit::{DocumentMut, InlineTable, Item, Table, Value};

/// The platform app config dir, when the platform has one. Every GUI setting
/// lives here, in the shared [`SETTINGS_FILE`], beside the Recent ROMs
/// list's own text file and the thumbnail/Auto Save stores (ADR 0061).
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

/// The one outcome every GUI setting commit returns (#435): whether a
/// proposed change was persisted, applied only for this session, left
/// unchanged, or rejected before it applied. Modules own validation and
/// normalization; the store owns the merge-write. `AppliedOnly` keeps the
/// in-memory value working for the session (the existing save-failure
/// policy) but never masquerades as durable; `Rejected` means nothing
/// was applied or written, and carries the reason.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum CommitOutcome {
    /// The changed shape was written to the settings file.
    Persisted,
    /// The value applies in memory for this session, but the write was
    /// refused or failed; the reason is carried for the status line.
    AppliedOnly(String),
    /// The proposed value already matched, so nothing was written.
    Unchanged,
    /// Validation or a failed live apply rejected the change before it
    /// took effect; nothing was written and the old value stands.
    Rejected(String),
}

impl CommitOutcome {
    /// Whether this commit is persisted (or already was, unchanged).
    #[cfg(test)]
    pub(crate) fn is_persisted(&self) -> bool {
        matches!(self, Self::Persisted | Self::Unchanged)
    }

    /// The reason a commit that needs a status-line warning carries:
    /// `AppliedOnly` and `Rejected` carry one; `Persisted` and
    /// `Unchanged` report `None` (no warning). Callers localize the
    /// framing around the reason; the store's reasons are diagnostic.
    #[cfg(test)]
    pub(crate) fn refusal_reason(&self) -> Option<&str> {
        match self {
            Self::AppliedOnly(reason) | Self::Rejected(reason) => Some(reason),
            Self::Persisted | Self::Unchanged => None,
        }
    }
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

/// The table at `section`, creating missing tables on the way. An existing
/// inline table on the path is rewritten as a regular table, so a nested save
/// stays standard TOML. `None` when an existing key on the path is not a
/// table: the save refuses rather than destroying the hand edit.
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
    let (mut key_decor, item) = table.get_key_value_mut(key)?;
    if let Item::Value(Value::InlineTable(inline)) = item {
        let mut table = inline.clone().into_table();
        // The inline form's trailing spacing belongs to the value form; a
        // table header starts clean, keeping any leading comment.
        keep_prefix_only(table.decor_mut());
        keep_prefix_only(key_decor.leaf_decor_mut());
        *item = Item::Table(table);
    }
    section_table_mut(item.as_table_mut()?, rest)
}

/// Drop a decor's suffix (the spacing around an inline value) and keep its
/// prefix, where a leading comment lives.
fn keep_prefix_only(decor: &mut toml_edit::Decor) {
    *decor = match decor.prefix().cloned() {
        Some(prefix) => toml_edit::Decor::new(prefix, ""),
        None => toml_edit::Decor::default(),
    };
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
/// and spacing when the new one is a value. A hand-written inline table is
/// merged as a table and rewritten in table form, so its unknown keys survive
/// and nested output stays standard TOML. A changed kind replaces it whole.
fn merge_item(existing: &mut Item, incoming: Item) {
    match incoming {
        Item::Table(new) => match existing {
            Item::Table(old) => merge_table(old, new),
            Item::Value(Value::InlineTable(old)) => {
                let mut table = old.clone().into_table();
                merge_table(&mut table, new);
                *existing = Item::Table(table);
            }
            _ => *existing = Item::Table(new),
        },
        Item::Value(Value::InlineTable(new)) => match existing {
            Item::Value(Value::InlineTable(old)) => merge_inline_table(old, new),
            Item::Table(old) => merge_table(old, new.into_table()),
            _ => *existing = Item::Value(Value::InlineTable(new)),
        },
        mut new => {
            let decor = existing.as_value().map(|value| value.decor().clone());
            if let (Some(decor), Some(value)) = (decor, new.as_value_mut()) {
                *value.decor_mut() = decor;
            }
            *existing = new;
        }
    }
}

/// [`merge_table`] for a hand-written inline table: unknown keys stay, known
/// keys are set in place, and nested inline tables merge recursively.
fn merge_inline_table(existing: &mut InlineTable, incoming: InlineTable) {
    for (key, value) in incoming {
        match existing.get_mut(&key) {
            Some(old) => match (old, value) {
                (Value::InlineTable(old), Value::InlineTable(new)) => merge_inline_table(old, new),
                (old, mut new) => {
                    *new.decor_mut() = old.decor().clone();
                    *old = new;
                }
            },
            None => {
                existing.insert(&key, value);
            }
        }
    }
}

/// Remove the leaf at `path` under `table`, then drop every table the removal
/// left empty on the way back up. `table` itself is never removed. Unknown
/// leaves are never touched. Returns whether something was removed.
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

/// Whether `path`'s whole-file failure was already reported this process.
///
/// Every settings section reads the same document at startup, so without this
/// one broken file would log one warning per section. The first reader warns;
/// later ones only fall back. Per-section semantic errors are not affected:
/// they name one section and stay separate.
fn already_warned(path: &Path) -> bool {
    static WARNED: OnceLock<Mutex<HashSet<PathBuf>>> = OnceLock::new();
    let warned = WARNED.get_or_init(|| Mutex::new(HashSet::new()));
    let mut warned = warned
        .lock()
        .unwrap_or_else(|poisoned| poisoned.into_inner());
    !warned.insert(path.to_path_buf())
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

    /// Log `message` at most once per path per process, sharing the
    /// whole-file warning gate ([`already_warned`]). A store with no
    /// path has no identity to dedupe by, so it always logs.
    pub(crate) fn warn_once(&self, message: String) {
        if let Some(path) = self.path.as_ref()
            && already_warned(path)
        {
            return;
        }
        log::warn!("{message}");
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
                    self.warn_once(format!(
                        "cannot parse {name} {} ({error}); using defaults",
                        path.display()
                    ));
                    SettingsDocument::Unusable
                }
            },
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => SettingsDocument::Missing,
            Err(error) => {
                self.warn_once(format!(
                    "cannot read {name} {} ({error}); using defaults",
                    path.display()
                ));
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
    ///
    /// Merge `value` into `section` as one commit and report its
    /// [`CommitOutcome`]; see [`Self::commit_section_removing`] for the
    /// removal form. This is the write every setting module's commit
    /// goes through: UI callers never invoke it directly.
    pub(crate) fn commit_section<T: Serialize + ?Sized>(
        &self,
        section: &[&str],
        value: &T,
        name: &str,
    ) -> CommitOutcome {
        self.commit_section_removing(section, value, &[], name)
    }

    /// [`Self::commit_section`] with leaf removals applied first.
    pub(crate) fn commit_section_removing<T: Serialize + ?Sized>(
        &self,
        section: &[&str],
        value: &T,
        remove: &[&[&str]],
        name: &str,
    ) -> CommitOutcome {
        self.update_section_removing_outcome(section, value, remove, name)
    }

    /// Returns whether the value is persisted after the call: `true`
    /// when the merged document was written or already matched (a
    /// no-op), `false` when the save was refused or failed (no path,
    /// an unusable file, a serialization error, or a write failure).
    /// Kept for internal seeding paths; setting commits use
    /// [`Self::commit_section`] and its typed outcome.
    #[cfg(test)]
    pub(crate) fn update_section<T: Serialize + ?Sized>(
        &self,
        section: &[&str],
        value: &T,
        name: &str,
    ) -> bool {
        self.update_section_removing(section, value, &[], name)
    }

    /// Merge `value` into the table at `section` like [`Self::update_section`],
    /// then delete each path in `remove` (relative to `section`) that still
    /// exists, pruning tables the deletions leave empty.
    ///
    /// A removal path is relative to `section` (`&["Mute", "ctrl"]` removes
    /// `ctrl` from `[section.Mute]`). Missing paths are ignored. Only the named
    /// leaves are touched, so unknown keys, comments and other sections
    /// survive. The section itself is kept even when empty, so an "everything
    /// unbound" save still reads back as empty rather than as a missing
    /// section (which means defaults).
    #[cfg(test)]
    pub(crate) fn update_section_removing<T: Serialize + ?Sized>(
        &self,
        section: &[&str],
        value: &T,
        remove: &[&[&str]],
        name: &str,
    ) -> bool {
        self.commit_section_removing(section, value, remove, name)
            .is_persisted()
    }

    fn update_section_removing_outcome<T: Serialize + ?Sized>(
        &self,
        section: &[&str],
        value: &T,
        remove: &[&[&str]],
        name: &str,
    ) -> CommitOutcome {
        let Some(path) = self.path.as_ref() else {
            return CommitOutcome::AppliedOnly(format!("no settings file for {name}"));
        };
        let (mut document, original) = match self.settings(name) {
            SettingsDocument::Missing => (DocumentMut::new(), String::new()),
            SettingsDocument::Loaded(document) => {
                let original = document.to_string();
                (document, original)
            }
            SettingsDocument::Unusable => {
                return CommitOutcome::AppliedOnly(format!(
                    "settings file {} could not be parsed and was left untouched",
                    path.display()
                ));
            }
        };
        let mut incoming = match toml_edit::ser::to_document(value) {
            Ok(document) => document.into_table(),
            Err(error) => {
                log::warn!("cannot serialize {name}: {error}");
                return CommitOutcome::AppliedOnly(format!("cannot serialize {name}: {error}"));
            }
        };
        normalize_tables(&mut incoming);
        if incoming.is_empty() && remove.is_empty() {
            // Nothing to merge or remove: an all-default value must not
            // create a section (or the file) just to write an empty table.
            // The document already matches, so it counts as persisted.
            return CommitOutcome::Unchanged;
        }
        if incoming.is_empty() && !matches!(section_item(document.as_item(), section), Ok(Some(_)))
        {
            // A pure removal from a section that is not there changes
            // nothing, and must not create the section on the way.
            return CommitOutcome::Unchanged;
        }
        let Some(table) = section_table_mut(document.as_table_mut(), section) else {
            let reason = format!(
                "cannot update {} {}: a parent section is not a table",
                section.join("."),
                path.display()
            );
            log::warn!("{reason}");
            return CommitOutcome::AppliedOnly(reason);
        };
        // Remove first, then merge: a merge can insert a deliberately empty
        // table (an explicitly unbound group), and a removal of its last old
        // leaf would otherwise prune it right back away.
        for path in remove {
            remove_leaf(table, path);
        }
        merge_table(table, incoming);

        let body = document.to_string();
        if body == original {
            return CommitOutcome::Unchanged;
        }
        if let Some(parent) = path.parent()
            && let Err(error) = std::fs::create_dir_all(parent)
        {
            let reason = format!("cannot create {name} dir {}: {error}", parent.display());
            log::warn!("{reason}");
            return CommitOutcome::AppliedOnly(reason);
        }
        if let Err(error) = std::fs::write(path, body) {
            let reason = format!("cannot write {name} {}: {error}", path.display());
            log::warn!("{reason}");
            return CommitOutcome::AppliedOnly(reason);
        }
        CommitOutcome::Persisted
    }
}

/// Temp-settings helpers shared by the settings modules' tests.
#[cfg(test)]
pub(crate) mod test_support {
    use std::path::{Path, PathBuf};

    /// A unique store path under the temp dir, cleaned by the caller.
    pub(crate) fn temp_store(tag: &str) -> PathBuf {
        std::env::temp_dir()
            .join(format!("nes_gui_settings_{}_{tag}", std::process::id()))
            .join("settings.toml")
    }

    pub(crate) fn write_store(tag: &str, body: &str) -> PathBuf {
        let store = temp_store(tag);
        std::fs::create_dir_all(store.parent().unwrap()).unwrap();
        std::fs::write(&store, body).unwrap();
        store
    }

    pub(crate) fn cleanup(store: &Path) {
        std::fs::remove_dir_all(store.parent().unwrap()).unwrap();
    }
}

#[cfg(test)]
mod tests {
    use super::test_support::{cleanup, temp_store, write_store};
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
            "remove-leaves",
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
            "prune-hotkey",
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
    fn merging_into_an_inline_table_keeps_its_unknown_keys() {
        let store = write_store(
            "inline-merge",
            "[hotkeys]\n# mute row\nMute = { key = \"M\", future = \"keep\" }\n",
        );
        let value = std::collections::BTreeMap::from([(
            "Mute",
            std::collections::BTreeMap::from([("key", "J")]),
        )]);

        Store::at(Some(store.clone())).update_section(&["hotkeys"], &value, "test config");

        let body = std::fs::read_to_string(&store).unwrap();
        assert!(body.contains("# mute row"), "{body}");
        assert!(body.contains("future = \"keep\""), "{body}");
        assert!(body.contains("key = \"J\""), "{body}");
        assert!(
            !body.contains('{'),
            "the row is rewritten as a regular table: {body}"
        );
        cleanup(&store);
    }

    #[test]
    fn an_inline_section_is_updated_as_a_table() {
        let store = write_store("inline-section", "font = { size = 12.0 }\n");
        let value = Sample {
            tag: Some("Noto Sans".to_owned()),
            size: Some(14.0),
        };

        Store::at(Some(store.clone())).update_section(&["font"], &value, "test config");

        let body = std::fs::read_to_string(&store).unwrap();
        assert!(body.contains("[font]"), "{body}");
        assert!(body.contains("size = 14.0"), "{body}");
        assert!(body.contains("tag = \"Noto Sans\""), "{body}");
        assert!(!body.contains("font = {"), "{body}");
        assert_eq!(
            Store::at(Some(store.clone())).read_section::<Sample>(&["font"], "test config"),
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

    /// A logger that records every message, so a test can count warnings.
    struct RecordingLogger;

    static MESSAGES: Mutex<Vec<String>> = Mutex::new(Vec::new());

    impl log::Log for RecordingLogger {
        fn enabled(&self, _: &log::Metadata) -> bool {
            true
        }

        fn log(&self, record: &log::Record) {
            MESSAGES.lock().unwrap().push(record.args().to_string());
        }

        fn flush(&self) {}
    }

    /// Install [`RecordingLogger`] for this test process. Tests run in
    /// parallel and share it, so a test only counts messages naming its own
    /// unique temp path.
    fn record_logs() {
        static LOGGER: RecordingLogger = RecordingLogger;
        let _ = log::set_logger(&LOGGER);
        log::set_max_level(log::LevelFilter::Warn);
    }

    #[test]
    fn a_whole_file_syntax_error_is_warned_about_once() {
        record_logs();
        let path = write_store("warn-once", "[language\ntag = \"en\"\n");
        let store = Store::at(Some(path.clone()));

        store.read_section::<Sample>(&["language"], "test config");
        store.read_section::<Sample>(&["font"], "test config");

        let named = path.display().to_string();
        let warnings = MESSAGES
            .lock()
            .unwrap()
            .iter()
            .filter(|message| message.contains(&named))
            .count();
        assert_eq!(warnings, 1, "one warning for the whole broken file");
        cleanup(&path);
    }

    #[test]
    fn warn_once_fires_once_per_path() {
        record_logs();
        let path = write_store(
            "interface-theme-warn-once-gate",
            "[theme]\npreference = \"auto\"\n",
        );
        let other = write_store(
            "interface-theme-warn-once-other",
            "[theme]\npreference = \"auto\"\n",
        );
        let store = Store::at(Some(path.clone()));
        let message = format!("probe warning for {}", path.display());

        store.warn_once(message.clone());
        store.warn_once(message);
        Store::at(Some(other.clone())).warn_once(format!("probe warning for {}", other.display()));

        let named = path.display().to_string();
        let warnings = MESSAGES
            .lock()
            .unwrap()
            .iter()
            .filter(|message| message.contains(&named))
            .count();
        assert_eq!(warnings, 1, "the same path warns only once");
        let other_named = other.display().to_string();
        let other_warnings = MESSAGES
            .lock()
            .unwrap()
            .iter()
            .filter(|message| message.contains(&other_named))
            .count();
        assert_eq!(other_warnings, 1, "a different path warns independently");
        cleanup(&path);
        cleanup(&other);
    }

    #[test]
    fn update_section_reports_whether_it_persisted() {
        let store_path = temp_store("interface-theme-persist-report");
        let value = Sample {
            tag: Some("zh-CN".to_owned()),
            size: None,
        };
        assert!(
            Store::at(Some(store_path.clone())).update_section(
                &["language"],
                &value,
                "test config"
            ),
            "a written update reports persisted"
        );

        let broken = "[language\ntag = \"en\"\n";
        let broken_path = write_store("interface-theme-persist-refused", broken);
        assert!(
            !Store::at(Some(broken_path.clone())).update_section(
                &["language"],
                &value,
                "test config"
            ),
            "a refused update reports not persisted"
        );
        assert_eq!(std::fs::read_to_string(&broken_path).unwrap(), broken);
        cleanup(&store_path);
        cleanup(&broken_path);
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
            "remove-font",
            "# top comment\n\n[font]\nsize = 12.0 # keep this\nfamily = \"Alpha\"\nunknown = \"keep\"\n\n[language]\ntag = \"en\"\n",
        );

        Store::at(Some(store.clone())).update_section_removing(
            &["font"],
            &Sample::default(),
            &[&["family"]],
            "test config",
        );

        let body = std::fs::read_to_string(&store).unwrap();
        assert!(!body.contains("family"), "{body}");
        assert!(body.contains("# top comment"), "{body}");
        assert!(body.contains("size = 12.0 # keep this"), "{body}");
        assert!(body.contains("unknown = \"keep\""), "{body}");
        assert!(body.contains("tag = \"en\""), "{body}");
        cleanup(&store);
    }

    #[test]
    fn removing_a_leaf_keeps_unknown_keys_comments_and_other_sections() {
        let store = write_store(
            "remove-language",
            "# my settings\n\n[language]\ntag = \"en\" # chosen\nfuture = \"keep\"\n\n[font]\nsize = 12.0\n",
        );

        Store::at(Some(store.clone())).update_section_removing(
            &["language"],
            &Sample::default(),
            &[&["tag"]],
            "test config",
        );

        let body = std::fs::read_to_string(&store).unwrap();
        assert!(!body.contains("tag = "), "the cleared leaf is gone: {body}");
        assert!(body.contains("future = \"keep\""), "{body}");
        assert!(body.contains("# my settings"), "{body}");
        assert!(body.contains("size = 12.0"), "{body}");
        cleanup(&store);
    }

    #[test]
    fn removing_a_missing_key_or_section_writes_nothing() {
        let path = write_store("remove-missing", "[font]\nsize = 12.0\n");
        let before = std::fs::read_to_string(&path).unwrap();
        let store = Store::at(Some(path.clone()));

        store.update_section_removing(&["font"], &Sample::default(), &[&["family"]], "test config");
        store.update_section_removing(&["audio"], &Sample::default(), &[&["gain"]], "test config");

        assert_eq!(std::fs::read_to_string(&path).unwrap(), before);
        cleanup(&path);
    }

    #[test]
    fn removing_refuses_to_rewrite_an_unparseable_file() {
        let broken = "# my notes\n[font\nsize = 12.0\n";
        let path = write_store("remove-refuse", broken);

        Store::at(Some(path.clone())).update_section_removing(
            &["font"],
            &Sample::default(),
            &[&["family"]],
            "test config",
        );

        assert_eq!(std::fs::read_to_string(&path).unwrap(), broken);
        cleanup(&path);
    }

    #[test]
    fn removing_the_last_leaf_prunes_the_empty_tables_but_not_their_unknown_keys() {
        let store = write_store(
            "prune-input",
            "[input.port1.keyboard]\na = \"Z\"\n\n[input.port2.keyboard]\nb = \"X\"\nfuture = \"keep\"\n",
        );

        Store::at(Some(store.clone())).update_section_removing(
            &["input"],
            &Sample::default(),
            &[&["port1", "keyboard", "a"], &["port2", "keyboard", "b"]],
            "test config",
        );

        let body = std::fs::read_to_string(&store).unwrap();
        assert!(
            !body.contains("[input.port1]"),
            "the empty port is pruned: {body}"
        );
        assert!(
            body.contains("[input.port2.keyboard]"),
            "a table with an unknown key survives: {body}"
        );
        assert!(body.contains("future = \"keep\""), "{body}");
        cleanup(&store);
    }

    #[test]
    fn commit_reports_persisted_then_unchanged_without_rewriting() {
        let store = temp_store("commit-outcomes");
        let value = Sample {
            tag: Some("zh-CN".to_owned()),
            size: None,
        };
        let handle = Store::at(Some(store.clone()));

        assert_eq!(
            handle.commit_section(&["language"], &value, "test config"),
            CommitOutcome::Persisted
        );
        let written = std::fs::read_to_string(&store).unwrap();
        assert_eq!(
            handle.commit_section(&["language"], &value, "test config"),
            CommitOutcome::Unchanged,
            "the same value again is already persisted, so no write"
        );
        assert_eq!(std::fs::read_to_string(&store).unwrap(), written);
        cleanup(&store);
    }

    #[test]
    fn commit_refuses_an_unparseable_file_as_applied_only_and_keeps_it_byte_identical() {
        let broken = "# my notes\n[language\ntag = \"en\"\n";
        let store = write_store("commit-refused", broken);
        let value = Sample {
            tag: Some("zh-CN".to_owned()),
            size: None,
        };

        let outcome =
            Store::at(Some(store.clone())).commit_section(&["language"], &value, "test config");

        assert!(
            matches!(outcome, CommitOutcome::AppliedOnly(_)),
            "{outcome:?}"
        );
        assert!(outcome.refusal_reason().is_some());
        assert_eq!(std::fs::read_to_string(&store).unwrap(), broken);
        cleanup(&store);
    }

    #[test]
    fn commit_without_a_path_is_applied_only() {
        let value = Sample {
            tag: Some("zh-CN".to_owned()),
            size: None,
        };
        let outcome = Store::at(None).commit_section(&["language"], &value, "test config");
        assert!(
            matches!(outcome, CommitOutcome::AppliedOnly(_)),
            "{outcome:?}"
        );
    }

    #[test]
    fn commit_removal_reports_persisted_and_preserves_unknown_keys() {
        let store = write_store(
            "commit-removal",
            "[font] # font comment\nsize = 12.0\nfamily = \"X\" # obsolete\nfuture = \"keep\"\n",
        );
        let handle = Store::at(Some(store.clone()));

        let outcome = handle.commit_section_removing(
            &["font"],
            &Sample::default(),
            &[&["family"]],
            "test config",
        );

        assert_eq!(outcome, CommitOutcome::Persisted);
        let body = std::fs::read_to_string(&store).unwrap();
        assert!(!body.contains("family"), "{body}");
        assert!(body.contains("future = \"keep\""), "{body}");
        assert!(body.contains("size = 12.0"), "{body}");
        cleanup(&store);
    }
}
