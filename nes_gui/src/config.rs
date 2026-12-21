//! Shared persistence for the GUI's versioned JSON settings files.
//!
//! `input.json`, `font.json`, `audio.json`, `hotkeys.json` and
//! `language.json` differ in their
//! schema and migration policy but not in how they are read, version-probed
//! and written, so that scaffolding lives here once.

use std::path::{Path, PathBuf};

use serde::{Deserialize, Serialize, de::DeserializeOwned};

/// The platform app config dir, when the platform has one. Every GUI settings
/// file (`input.json`, `font.json`, `audio.json`, `hotkeys.json`,
/// `language.json`) and the Recent ROMs list live here.
pub(crate) fn config_dir() -> Option<PathBuf> {
    directories::ProjectDirs::from("", "", "nes_gui").map(|dirs| dirs.config_dir().to_path_buf())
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
