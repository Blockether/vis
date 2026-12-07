//! View snapshots for this host. Do not write to the View journals of earlier Vis versions.

use std::{
    fs, io,
    path::{Path, PathBuf},
};
use vis_codec::id::is_uuid;
use vis_core::views::ViewRecord;
use vis_store_sqlite as db;

pub(crate) struct ViewStore(PathBuf);

impl ViewStore {
    pub(crate) fn new(home: &Path) -> Self {
        Self(home.join("gateway").join("rust-views"))
    }

    fn scope(&self, sid: Option<&str>) -> Option<PathBuf> {
        match sid {
            None => Some(self.0.join("machine")),
            Some(id) if is_uuid(id) => Some(self.0.join(id.to_ascii_lowercase())),
            Some(_) => None,
        }
    }

    pub(crate) fn get(&self, sid: Option<&str>, id: &str) -> db::Result<Option<ViewRecord>> {
        let Some(dir) = self.scope(sid).filter(|_| is_uuid(id)) else {
            return Ok(None);
        };
        let mut path = dir.join(id.to_ascii_lowercase());
        path.set_extension("json");
        match fs::read(&path) {
            Ok(bytes) => {
                let row: ViewRecord = serde_json::from_slice(&bytes)?;
                Ok(
                    (row.view["id"].as_str() == Some(id) && row.view["session_id"].as_str() == sid)
                        .then_some(row),
                )
            }
            Err(err) if err.kind() == io::ErrorKind::NotFound => Ok(None),
            Err(err) => Err(err.into()),
        }
    }

    pub(crate) fn list(&self, sid: Option<&str>) -> db::Result<Vec<ViewRecord>> {
        let Some(dir) = self.scope(sid) else {
            return Ok(Vec::new());
        };
        let children = match fs::read_dir(dir) {
            Ok(children) => children,
            Err(err) if err.kind() == io::ErrorKind::NotFound => return Ok(Vec::new()),
            Err(err) => return Err(err.into()),
        };
        let mut rows = Vec::new();
        for child in children {
            let child = child?;
            let path = child.path();
            if path.extension().and_then(|part| part.to_str()) == Some("json")
                && let Some(id) = path.file_stem().and_then(|part| part.to_str())
                && let Some(row) = self.get(sid, id)?
            {
                rows.push(row);
            }
        }
        Ok(rows)
    }

    pub(crate) fn note(
        &self,
        sid: &str,
        id: &str,
        title: Option<String>,
        text: Option<String>,
    ) -> db::Result<()> {
        use serde_json::{Value, json};
        let dir = self
            .scope(Some(sid))
            .ok_or(db::Error::Invalid("Invalid View session ID."))?;
        let target = dir.join("page-notes.json");
        let mut rows: Vec<Value> = match fs::read(&target) {
            Ok(bytes) => serde_json::from_slice(&bytes).unwrap_or_default(),
            Err(err) if err.kind() == io::ErrorKind::NotFound => Vec::new(),
            Err(err) => return Err(err.into()),
        };
        rows.retain(|row| row["id"] != id);
        if let Some(text) = text {
            rows.push(json!({"id":id,"title":title,"agent_note":text}));
        }
        let first = rows.len().saturating_sub(8);
        fs::create_dir_all(&dir)?;
        let temporary = dir.join(format!(".page-notes.{}.tmp", std::process::id()));
        let result = (|| {
            let file = fs::File::create(&temporary)?;
            serde_json::to_writer(&file, rows.get(first..).unwrap_or_default())?;
            file.sync_all()?;
            fs::rename(&temporary, target)?;
            Ok(())
        })();
        if result.is_err() {
            let _ = fs::remove_file(temporary);
        }
        result
    }

    pub(crate) fn put(&self, row: &ViewRecord) -> db::Result<()> {
        let id = row.view["id"]
            .as_str()
            .filter(|id| is_uuid(id))
            .ok_or(db::Error::Invalid("Invalid View ID."))?;
        let dir = self
            .scope(row.view["session_id"].as_str())
            .ok_or(db::Error::Invalid("Invalid View session ID."))?;
        fs::create_dir_all(&dir)?;
        let id = id.to_ascii_lowercase();
        let target = dir.join(format!("{id}.json"));
        let temp = dir.join(format!(".{id}.{}.tmp", std::process::id()));
        let mut file = fs::File::create(&temp)?;
        let result = (|| {
            serde_json::to_writer(&mut file, row)?;
            file.sync_all()?;
            drop(file);
            fs::rename(&temp, target)?;
            Ok(())
        })();
        if result.is_err() {
            let _ = fs::remove_file(temp);
        }
        result
    }
}
