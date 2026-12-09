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
    readings: std::collections::BTreeMap<String, Reading>,
    latest: Option<String>,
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
        let legacy = fs::read(path)
            .ok()
            .and_then(|b| serde_json::from_slice::<Reading>(&b).ok())
            .filter(|r| r.context == context);
        let mut key = DefaultHasher::new();
        (&context.gateway, &context.database).hash(&mut key);
        let path = dir.join(format!("limits-{:016x}", key.finish()));
        let mut cache = Self {
            path,
            context: Some(context.clone()),
            ..Self::default()
        };
        for file in fs::read_dir(&cache.path).into_iter().flatten().flatten() {
            if let Some(row) = fs::read(file.path())
                .ok()
                .and_then(|b| serde_json::from_slice::<Reading>(&b).ok())
                && row.context.gateway == context.gateway
                && row.context.database == context.database
            {
                cache.insert(row);
            }
        }
        if let Some(row) = legacy
            && !cache.readings.contains_key(&row.provider)
        {
            cache.save(row);
        }
        cache
    }

    fn insert(&mut self, row: Reading) {
        if self
            .latest
            .as_ref()
            .and_then(|p| self.readings.get(p))
            .is_none_or(|last| last.fetched <= row.fetched)
        {
            self.latest = Some(row.provider.clone());
        }
        self.readings.insert(row.provider.clone(), row);
    }

    fn save(&mut self, row: Reading) {
        let mut key = DefaultHasher::new();
        row.provider.hash(&mut key);
        if fs::create_dir_all(&self.path).is_ok()
            && let Ok(mut file) = NamedTempFile::new_in(&self.path)
            && serde_json::to_writer(&mut file, &row).is_ok()
        {
            let _ = file.persist(self.path.join(format!("{:016x}.json", key.finish())));
        }
        self.insert(row);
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
            return;
        }
        let row = Reading {
            context: context.clone(),
            provider: provider.to_owned(),
            fetched,
            cells: report["dynamic"]["limits"].clone(),
        };
        self.save(row);
    }

    pub fn report(&self, provider: Option<&str>) -> Option<Value> {
        let r = self.readings.get(provider.or(self.latest.as_deref())?)?;
        Some(serde_json::json!({"dynamic":{"limits":r.cells},"last_reading":true}))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn last_readings_survive_restart_project_changes_and_failed_refreshes() {
        let root = tempfile::tempdir().unwrap();
        let context = Context {
            directory: root.path().into(),
            database: None,
            gateway: "local".into(),
        };
        let open = || LastLimits::load(root.path().into(), context.clone());
        let mut cache = open();
        assert!(cache.report(None).is_none());
        cache.remember(
            "p",
            &json!({"status":"ok","fetched_at_ms":1000,"dynamic":{"limits":[{"used":42}]}}),
        );
        let cache = open();
        assert_eq!(
            cache.report(None).unwrap()["dynamic"]["limits"][0]["used"],
            42
        );
        assert!(cache.report(Some("other")).is_none());

        let mut other = context.clone();
        other.directory = root.path().join("other");
        assert!(
            LastLimits::load(root.path().into(), other)
                .report(None)
                .is_some()
        );
        open().remember(
            "p",
            &json!({"status":"unauthenticated","fetched_at_ms":1200}),
        );
        assert!(open().report(None).is_some());
    }
}
