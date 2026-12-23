//! Shared filesystem helpers for the GUI's unit tests.

use std::path::{Path, PathBuf};

/// A unique settings path under the temp dir; the caller removes its
/// directory with [`cleanup`].
pub(crate) fn temp_store(tag: &str) -> PathBuf {
    std::env::temp_dir()
        .join(format!("nes_gui_settings_{}_{tag}", std::process::id()))
        .join("settings.toml")
}

/// A unique settings file under the temp dir holding `body`, cleaned by the
/// caller with [`cleanup`].
pub(crate) fn write_store(tag: &str, body: &str) -> PathBuf {
    let store = temp_store(tag);
    std::fs::create_dir_all(store.parent().unwrap()).unwrap();
    std::fs::write(&store, body).unwrap();
    store
}

pub(crate) fn cleanup(store: &Path) {
    std::fs::remove_dir_all(store.parent().unwrap()).unwrap();
}
