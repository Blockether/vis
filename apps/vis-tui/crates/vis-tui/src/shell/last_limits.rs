//! Last local quota reading for the first frame while the live report loads.

use serde::{Deserialize, Serialize};
use serde_json::Value;
use std::{
    fs,
    hash::{DefaultHasher, Hash, Hasher},
    path::PathBuf,
};
use tempfile::NamedTempFile;
use vis_tui_wire::{Target, target::vis_home};

#[derive(Clone, Hash, Serialize, Deserialize, PartialEq)]
struct Context {
    gateway: String,
    directory: PathBuf,
    database: Option<PathBuf>,
}

#[derive(Serialize, Deserialize)]
struct Reading {
    context: Context,
    provider: String,
    fetched: u64,
    cells: Value,
}

#[derive(Default)]
pub struct LastLimits {
    path: PathBuf,
    context: Option<Context>,
    reading: Option<Reading>,
}

impl LastLimits {
    pub fn open(target: &Target) -> Self {
        if !target.is_local() {
            return Self::default();
        }
        let Ok(directory) = std::env::current_dir() else {
            return Self::default();
        };
        let context = Context {
            gateway: target.base_url().into(),
            directory,
            database: std::env::var_os("VIS_DB_PATH").map(PathBuf::from),
        };
        Self::load(vis_home().join("tui"), context)
    }

    fn load(dir: PathBuf, context: Context) -> Self {
        let mut key = DefaultHasher::new();
        context.hash(&mut key);
        let path = dir.join(format!("last-limits-{:016x}.json", key.finish()));
        let reading = fs::read(&path)
            .ok()
            .and_then(|bytes| serde_json::from_slice::<Reading>(&bytes).ok())
            .filter(|r| r.context == context);
        Self {
            path,
            context: Some(context),
            reading,
        }
    }

    pub fn remember(&mut self, provider: &str, report: &Value) {
        let Some(context) = &self.context else { return };
        let Some(fetched) = report["fetched_at_ms"].as_u64() else {
            return;
        };
        if report["status"] != "ok"
            || report["dynamic"]["limits"]
                .as_array()
                .is_none_or(Vec::is_empty)
        {
            self.reading = None;
            let _ = fs::remove_file(&self.path);
            return;
        }
        let row = Reading {
            context: context.clone(),
            provider: provider.to_owned(),
            fetched,
            cells: report["dynamic"]["limits"].clone(),
        };
        if let Some(dir) = self.path.parent()
            && fs::create_dir_all(dir).is_ok()
            && let Ok(mut file) = NamedTempFile::new_in(dir)
            && serde_json::to_writer(&mut file, &row).is_ok()
        {
            let _ = file.persist(&self.path);
        }
        self.reading = Some(row);
    }

    pub fn report(&self, provider: Option<&str>, now: u64) -> Option<Value> {
        let r = self.reading.as_ref()?;
        let age = now.checked_sub(r.fetched)?;
        if age > 15 * 60_000 || provider.is_some_and(|p| p != r.provider) {
            return None;
        }
        Some(serde_json::json!({"dynamic":{"limits":r.cells},"last_reading":true}))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn restart_shows_only_a_recent_reading_for_the_same_context_and_provider() {
        let root = tempfile::tempdir().unwrap();
        let context = Context {
            directory: root.path().into(),
            database: None,
            gateway: "local".into(),
        };
        let open = || LastLimits::load(root.path().into(), context.clone());
        let mut cache = open();
        assert!(cache.report(None, 1000).is_none());
        cache.remember(
            "p",
            &json!({"status":"ok","fetched_at_ms":1000,"dynamic":{"limits":[{"used":42}]}}),
        );
        let cache = open();
        assert_eq!(
            cache.report(None, 1100).unwrap()["dynamic"]["limits"][0]["used"],
            42
        );
        assert!(cache.report(Some("other"), 1100).is_none());
        assert!(cache.report(None, 901001).is_none());
        let mut other = context.clone();
        other.directory = root.path().join("other");
        assert!(
            LastLimits::load(root.path().into(), other)
                .report(None, 1100)
                .is_none()
        );
        open().remember(
            "p",
            &json!({"status":"unauthenticated","fetched_at_ms":1200}),
        );
        assert!(open().report(None, 1200).is_none());
    }
}
