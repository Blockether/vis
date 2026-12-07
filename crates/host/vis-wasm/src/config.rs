//! Configuration records in the browser OPFS store.

use crate::SqliteStore;
use serde_json::json;
use std::{path::Path, rc::Rc};
use vis_config::{ConfigError, ConfigFiles, ConfigFuture, ConfigPaths, FileEdit, FileSet};
use vis_core::{
    services::{Configuration, SettingHost},
    store::StoreError,
};

struct BrowserConfigFiles(SqliteStore);

impl ConfigFiles for BrowserConfigFiles {
    fn read(&self, paths: ConfigPaths) -> ConfigFuture<'_, FileSet> {
        Box::pin(async move {
            let records = self
                .0
                .rpc(json!({"op":"config", "paths":paths.all()}))
                .await;
            let mut records = records.map_err(file_error)?;
            let decode = |_| ConfigError::Io;
            Ok(FileSet {
                text: serde_json::from_value(records["text"].take()).map_err(decode)?,
                decoded: serde_json::from_value(records["decoded"].take()).map_err(decode)?,
                // OPFS records have no symlinks.
                overlay_alias: overlay_alias(&paths),
            })
        })
    }

    fn write(&self, paths: ConfigPaths, expected: FileSet, edit: FileEdit) -> ConfigFuture<'_, ()> {
        Box::pin(async move {
            let path = Path::new(&edit.path);
            let state = Path::new(&paths.home).join("state.yml");
            if path != state {
                if overlay_alias(&paths) {
                    return Err(ConfigError::Alias);
                }
                if path.parent() != paths.overlay_dir().as_deref().map(Path::new) {
                    return Err(ConfigError::Io);
                }
            }
            self.0
                .rpc(
                    json!({"op":"config", "paths":paths.all(), "expected":expected.text,
                "edit":{"path":edit.path, "text":edit.text}}),
                )
                .await
                .map_err(file_error)?;
            Ok(())
        })
    }
}

fn file_error(error: StoreError) -> ConfigError {
    match error {
        StoreError::Conflict => ConfigError::Conflict,
        _ => ConfigError::Io,
    }
}

fn overlay_alias(paths: &ConfigPaths) -> bool {
    paths
        .overlay_dir()
        .is_some_and(|p| Path::new(&p) == Path::new(&paths.home))
}

// There are no local extension callbacks or filesystem grants in the browser.
struct BrowserSettingHost;
impl SettingHost for BrowserSettingHost {}

pub(crate) fn configuration(store: SqliteStore) -> Configuration {
    Configuration {
        files: Rc::new(BrowserConfigFiles(store)),
        paths: ConfigPaths {
            home: "/.vis".into(),
            root: None,
        },
        settings: Rc::new(BrowserSettingHost),
    }
}
