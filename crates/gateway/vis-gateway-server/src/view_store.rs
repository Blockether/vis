//! View snapshots for this host. Do not write to the View journals of earlier Vis versions.

use serde::{Deserialize, Serialize};
use serde_json::json;
use std::{
    collections::VecDeque,
    fs, io,
    path::{Path, PathBuf},
    sync::{Arc, Weak},
    time::{Duration, Instant},
};
use vis_codec::id::is_uuid;
use vis_contract::{ids::SessionId, open::or_default};
use vis_gateway_core::views::ViewRecord;
use vis_store as db;

/// Local writes and evictions invalidate the turn's notes immediately.
/// For external changes, recheck the directory on the first input at least
/// 30 seconds after the last lookup started. Cache hits never reset the timer.
pub(crate) struct NotesRevision {
    revision: Weak<()>,
    checked_at: Instant,
}

impl NotesRevision {
    pub(crate) fn new(revision: Weak<()>, checked_at: Instant) -> Self {
        Self {
            revision,
            checked_at,
        }
    }

    pub(crate) fn is_current(&self, now: Instant) -> bool {
        self.revision.strong_count() > 0
            && now.duration_since(self.checked_at) < Duration::from_secs(30)
    }
}

struct CachedNotes {
    sid: String,
    fingerprint: u64,
    revision: Arc<()>,
    rows: Vec<serde_json::Value>,
}

fn notes_fingerprint(dir: &Path) -> io::Result<u64> {
    use std::hash::{DefaultHasher, Hash, Hasher};

    let children = match fs::read_dir(dir) {
        Ok(children) => children,
        Err(err) if err.kind() == io::ErrorKind::NotFound => return Ok(0),
        Err(err) => return Err(err),
    };
    let mut fingerprint = 0;
    for child in children {
        let path = child?.path();
        let Some(stem) = path.file_stem().and_then(|part| part.to_str()) else {
            continue;
        };
        if path.extension().is_none_or(|ext| ext != "json")
            || (stem != "page-notes" && !is_uuid(stem))
        {
            continue;
        }
        let meta = match fs::metadata(&path) {
            Ok(meta) => meta,
            Err(err) if err.kind() == io::ErrorKind::NotFound => continue,
            Err(err) => return Err(err),
        };
        let mut hash = DefaultHasher::new();
        stem.hash(&mut hash);
        meta.len().hash(&mut hash);
        meta.modified()?.hash(&mut hash);
        #[cfg(unix)]
        {
            use std::os::unix::fs::MetadataExt;
            (meta.dev(), meta.ino(), meta.ctime(), meta.ctime_nsec()).hash(&mut hash);
        }
        #[cfg(not(unix))]
        meta.created().ok().hash(&mut hash);
        // Directory iteration order can change between lookups.
        fingerprint ^= hash.finish();
    }
    Ok(fingerprint)
}

/// The note of a page in `page-notes.json`.
#[derive(Serialize, Deserialize)]
struct PageNote {
    id: String,
    #[serde(default, deserialize_with = "or_default")]
    title: Option<String>,
    agent_note: String,
}

/// A note for the model.
#[derive(Serialize)]
struct Note {
    kind: &'static str,
    id: String,
    title: Option<String>,
    agent_note: String,
}

/// The notes of the pages in `file`. An entry of another shape is left out.
fn read_pages(file: &Path) -> db::Result<Vec<PageNote>> {
    let rows: Vec<serde_json::Value> = match fs::read(file) {
        Ok(bytes) => serde_json::from_slice(&bytes)?,
        Err(err) if err.kind() == io::ErrorKind::NotFound => Vec::new(),
        Err(err) => return Err(err.into()),
    };
    let rows = rows.into_iter().map(serde_json::from_value);
    Ok(rows.filter_map(Result::ok).collect())
}

fn session(row: &ViewRecord) -> Option<&str> {
    row.view.session_id.as_ref().map(SessionId::as_str)
}

pub(crate) struct ViewStore {
    root: PathBuf,
    notes: VecDeque<CachedNotes>,
}

impl ViewStore {
    pub(crate) fn new(home: &Path) -> Self {
        Self {
            root: home.join("gateway").join("rust-views"),
            notes: VecDeque::new(),
        }
    }

    fn scope(&self, sid: Option<&str>) -> Option<PathBuf> {
        match sid {
            None => Some(self.root.join("machine")),
            Some(id) if is_uuid(id) => Some(self.root.join(id.to_ascii_lowercase())),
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
                let row: ViewRecord = match serde_json::from_slice(&bytes) {
                    Ok(row) => row,
                    // A file of another shape hides one view, not the others.
                    Err(err) if err.is_data() => return Ok(None),
                    Err(err) => return Err(err.into()),
                };
                let is_asked = row.view.id == id && session(&row) == sid;
                Ok(is_asked.then_some(row))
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

    pub(crate) fn invalidate(&mut self, sid: &str) {
        // UUID case aliases share a directory, but get checks the exact session ID.
        self.notes
            .retain(|entry| !entry.sid.eq_ignore_ascii_case(sid));
    }

    /// Only the worker owns a strong reference. A queued reply cannot keep
    /// a revision current after a write or eviction.
    pub(crate) fn app_notes(
        &mut self,
        sid: &str,
    ) -> db::Result<(Weak<()>, Vec<serde_json::Value>)> {
        let Some(dir) = self.scope(Some(sid)) else {
            return Ok((Weak::new(), Vec::new()));
        };
        let index = self.notes.iter().position(|entry| entry.sid == sid);
        let cached = index.and_then(|index| self.notes.remove(index));
        let fingerprint = notes_fingerprint(&dir)?;
        let entry = match cached {
            Some(entry) if entry.fingerprint == fingerprint => entry,
            _ => CachedNotes {
                sid: sid.to_owned(),
                fingerprint,
                revision: Arc::new(()),
                rows: self.read_notes(sid, &dir)?,
            },
        };
        let reply = (Arc::downgrade(&entry.revision), entry.rows.clone());
        self.notes.push_front(entry);
        self.notes.truncate(db::CONTEXT_CACHE_SESSIONS);
        Ok(reply)
    }

    /// Only notes from this session enter the model context, never the view tree.
    fn read_notes(&self, sid: &str, dir: &Path) -> db::Result<Vec<serde_json::Value>> {
        let pages = read_pages(&dir.join("page-notes.json"))?;
        let apps = self.list(Some(sid))?.into_iter().filter(|row| {
            row.result.is_none() && row.view.is_app() && row.view.is_archived != Some(true)
        });
        let apps = apps.filter_map(|row| {
            let note = row.view.agent_note?;
            Some(Note {
                kind: "app",
                id: row.view.id,
                title: Some(row.view.title),
                agent_note: note,
            })
        });
        let pages = pages.into_iter().map(|page| Note {
            kind: "page",
            id: page.id,
            title: page.title,
            agent_note: page.agent_note,
        });
        let mut notes: Vec<_> = pages.chain(apps).collect();
        notes.sort_by(|a, b| a.id.cmp(&b.id));
        Ok(notes.iter().map(|note| json!(note)).collect())
    }

    pub(crate) fn note(
        &mut self,
        sid: &str,
        id: &str,
        title: Option<String>,
        text: Option<String>,
    ) -> db::Result<()> {
        self.invalidate(sid);
        let dir = self
            .scope(Some(sid))
            .ok_or(db::Error::Invalid("Invalid View session ID."))?;
        let target = dir.join("page-notes.json");
        let mut rows = read_pages(&target)?;
        rows.retain(|row| row.id != id);
        if let Some(agent_note) = text {
            rows.push(PageNote {
                id: id.to_owned(),
                title,
                agent_note,
            });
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

    pub(crate) fn migrate_visualization(
        &self,
        store: &dyn db::Store,
        sid: &str,
        aid: &str,
    ) -> db::Result<serde_json::Value> {
        let Some(dir) = self.scope(Some(sid)).filter(|_| is_uuid(aid)) else {
            return Ok(serde_json::json!({}));
        };
        let file = dir.join("visualizations").join(format!("{aid}.json"));
        let bytes = match fs::read(&file) {
            Ok(bytes) => bytes,
            Err(err) if err.kind() == io::ErrorKind::NotFound => return Ok(serde_json::json!({})),
            Err(err) => return Err(err.into()),
        };
        let state = serde_json::from_slice(&bytes)?;
        store.save_attachment_meta(sid, aid, "visualization", &state)?;
        let _ = fs::remove_file(file);
        Ok(state)
    }

    pub(crate) fn put(&mut self, row: &ViewRecord) -> db::Result<()> {
        let sid = session(row);
        if let Some(sid) = sid {
            self.invalidate(sid);
        }
        let id = Some(row.view.id.as_str()).filter(|id| is_uuid(id));
        let id = id.ok_or(db::Error::Invalid("Invalid View ID."))?;
        let dir = self.scope(sid);
        let dir = dir.ok_or(db::Error::Invalid("Invalid View session ID."))?;
        Self::write_snapshot(&dir, id, row)
    }

    fn write_snapshot(dir: &Path, id: &str, row: &impl serde::Serialize) -> db::Result<()> {
        fs::create_dir_all(dir)?;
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

/// An open app with a note for the model.
#[cfg(test)]
pub(crate) fn noted_app(id: &str, sid: &str, note: &str) -> ViewRecord {
    use vis_contract::view::{LiveView, Placement};
    let mut view = LiveView::new(id.into(), "App".into(), vec!["web".into()], vec![], 0, 1, 0);
    view.session_id = Some(sid.into());
    view.placement = Some(Placement::Attachment);
    view.agent_note = Some(note.into());
    ViewRecord {
        owner: vis_gateway_core::views::Owner::Extension("build".into()),
        view,
        result: None,
        reload: None,
        logs: Default::default(),
    }
}

/// A stored file of another shape hides its view and no other one.
#[cfg(test)]
#[test]
fn a_view_file_of_another_shape_does_not_hide_the_others() {
    use crate::server::NativeRandom;
    use vis_gateway_core::ports::Random;

    let home = std::env::temp_dir().join(format!("vis-views-{}", NativeRandom.uuid().unwrap()));
    let mut store = ViewStore::new(&home);
    let sid = "aaaaaaaa-0000-4000-8000-000000000001";
    let (good, bad) = (
        "bbbbbbbb-0000-4000-8000-000000000002",
        "cccccccc-0000-4000-8000-000000000003",
    );
    store.put(&noted_app(good, sid, "app")).unwrap();
    let mut row = json!(noted_app(bad, sid, "app"));
    row["view"]["nodes"] = "none".into();
    let dir = store.scope(Some(sid)).unwrap();
    ViewStore::write_snapshot(&dir, bad, &row).unwrap();
    assert!(store.get(Some(sid), bad).unwrap().is_none());
    let rows = store.list(Some(sid)).unwrap();
    assert_eq!(rows.len(), 1);
    assert_eq!(rows[0].view.id, good);
    // One optional field of another shape is left out.
    row["view"]["nodes"] = json!([]);
    row["view"]["icon"] = json!({"name":7});
    ViewStore::write_snapshot(&dir, bad, &row).unwrap();
    let loaded = store.get(Some(sid), bad).unwrap().unwrap();
    assert_eq!(loaded.view.agent_note.as_deref(), Some("app"));
    fs::remove_dir_all(home).unwrap();
}

#[cfg(test)]
#[test]
fn cached_notes_follow_external_writes_and_deletion() {
    use crate::server::NativeRandom;
    use vis_gateway_core::ports::Random;

    let home = std::env::temp_dir().join(format!("vis-notes-{}", NativeRandom.uuid().unwrap()));
    let mut reader = ViewStore::new(&home);
    let mut writer = ViewStore::new(&home);
    let sid = "aaaaaaaa-0000-4000-8000-000000000001";
    let start = Instant::now();
    let (empty, _) = reader.app_notes(sid).unwrap();
    let turn = NotesRevision::new(empty.clone(), start);
    writer.note(sid, "page", None, Some("old".into())).unwrap();
    // An external writer cannot drop the reader's strong reference.
    assert!(turn.is_current(start + Duration::from_secs(29)));
    let due = start + Duration::from_secs(30);
    assert!(!turn.is_current(due));
    let (old, rows) = reader.app_notes(sid).unwrap();
    assert!(empty.upgrade().is_none());
    assert_eq!(rows[0]["agent_note"], "old");
    writer.note(sid, "page", None, Some("new".into())).unwrap();
    let (new, rows) = reader.app_notes(sid).unwrap();
    assert!(old.upgrade().is_none());
    assert_eq!(rows[0]["agent_note"], "new");
    assert!(new.ptr_eq(&reader.app_notes(sid).unwrap().0));
    let turn = NotesRevision::new(new.clone(), due);
    assert!(turn.is_current(due));
    let dir = writer.scope(Some(sid)).unwrap();
    fs::remove_file(dir.join("page-notes.json")).unwrap();
    assert!(reader.app_notes(sid).unwrap().1.is_empty());
    assert!(new.upgrade().is_none());
    assert!(!turn.is_current(due));

    let id = "bbbbbbbb-0000-4000-8000-000000000002";
    let mut row = noted_app(id, sid, "app");
    writer.put(&row).unwrap();
    assert_eq!(reader.app_notes(sid).unwrap().1[0]["agent_note"], "app");
    row.view.agent_note = Some("web".into());
    writer.put(&row).unwrap();
    assert_eq!(reader.app_notes(sid).unwrap().1[0]["agent_note"], "web");
    fs::remove_dir_all(home).unwrap();
    assert!(reader.app_notes(sid).unwrap().1.is_empty());
}

#[test]
fn visualization_choices_survive_reopen_without_becoming_model_notes() {
    use crate::server::NativeRandom;
    use vis_gateway_core::ports::Random;
    let home = std::env::temp_dir().join(format!("vis-preview-{}", NativeRandom.uuid().unwrap()));
    let sid = "aaaaaaaa-0000-4000-8000-000000000001";
    let aid = "aaaaaaaa-0000-4000-8000-000000000002";
    use db::{AttachmentStore, IterationStore, SessionStore, TurnStore};
    let store = vis_store_sqlite::SqliteStore::open(&home).unwrap();
    store
        .session_create(&db::NewSession {
            id: Some(sid.into()),
            root: "/work".into(),
            ..Default::default()
        })
        .unwrap();
    let turn = store
        .turn_create(&db::NewTurn {
            session_id: sid.into(),
            ..Default::default()
        })
        .unwrap();
    let iteration = store
        .iteration_append(&db::NewIteration {
            turn_id: turn,
            attachments: vec![db::NewAttachment {
                id: Some(aid.into()),
                filename: Some("music.visualize.html".into()),
                media_type: "text/html".into(),
                base64: Some("YWJj".into()),
                ..Default::default()
            }],
            ..Default::default()
        })
        .unwrap();
    let choices = serde_json::json!({"edits":[
        {"variant":1},
        {"variant":1,"path":"button#play","label":"Play","comment":"Use green"}
    ]});
    let mut views = ViewStore::new(&home);
    let dir = views.scope(Some(sid)).unwrap().join("visualizations");
    ViewStore::write_snapshot(&dir, aid, &choices).unwrap();
    let before = store.iteration_attachments_meta(&iteration).unwrap();
    assert_eq!(
        views.migrate_visualization(&store, sid, aid).unwrap(),
        choices
    );
    assert!(!dir.join(format!("{aid}.json")).exists());
    drop(store);
    let store = vis_store_sqlite::SqliteStore::open(&home).unwrap();
    assert_eq!(
        store.attachment_meta(sid, aid, "visualization").unwrap(),
        Some(choices.clone())
    );
    assert_eq!(
        store.attachment_meta(aid, aid, "visualization").unwrap(),
        None
    );
    assert!(
        store
            .save_attachment_meta(aid, aid, "visualization", &choices)
            .is_err()
    );
    let cleared = serde_json::json!({"edits":[]});
    store
        .save_attachment_meta(sid, aid, "visualization", &cleared)
        .unwrap();
    assert_eq!(
        store.attachment_meta(sid, aid, "visualization").unwrap(),
        Some(cleared)
    );
    assert_eq!(
        store.iteration_attachments_meta(&iteration).unwrap(),
        before
    );
    assert_eq!(store.attachment_bytes(aid).unwrap().unwrap(), b"abc");
    assert!(views.app_notes(sid).unwrap().1.is_empty());
    assert!(views.list(Some(sid)).unwrap().is_empty());
    drop(store);
    fs::remove_dir_all(home).unwrap();
}
