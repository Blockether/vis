//! Raw generation-27 rows in the VISJ1 snapshot tree. Remap local keys on restore.
use crate::{
    Error, Result, SqliteStore, new_id, now_ms, one, rows, sessions::latest_state,
    turns::latest_turn,
};
use rusqlite::{Connection, params, params_from_iter, types::Value as Sql};
use std::collections::BTreeMap;
use vis_codec::storage::StoredValue as S;

const INVALID: Error = Error::Invalid("The session snapshot tree is damaged");
const INCOMPLETE: Error = Error::Invalid("An attachment payload is not readable");

use crate::snapshot_plan::{Fields, Invalid, Plan, s, set, text, value};

impl From<Invalid> for Error {
    fn from(Invalid(reason): Invalid) -> Self {
        Self::Invalid(reason)
    }
}

fn map(entries: impl IntoIterator<Item = (impl Into<String>, S)>) -> S {
    S::Map(
        entries
            .into_iter()
            .map(|(key, value)| (S::Keyword(None, key.into()), value))
            .collect(),
    )
}

fn row_map(db: &Connection, sql: &str, id: &str) -> Result<Vec<Fields>> {
    let mut statement = db.prepare_cached(sql)?;
    let cols = statement
        .column_names()
        .map(str::to_owned)
        .collect::<Vec<_>>();
    let rows = statement.query_map([id], |row| {
        cols.iter()
            .enumerate()
            .map(|(i, col)| {
                let val = match row.get::<_, Sql>(i)? {
                    Sql::Null => S::Null,
                    Sql::Integer(n) => S::Integer(n),
                    Sql::Real(n) => S::F64(n.to_bits()),
                    Sql::Text(s) => S::String(s),
                    Sql::Blob(b) => S::Bytes(b),
                };
                Ok((col.clone(), val))
            })
            .collect::<rusqlite::Result<Fields>>()
    })?;
    Ok(rows.collect::<rusqlite::Result<Vec<_>>>()?)
}

fn one_row(db: &Connection, sql: &str, id: &str) -> Result<Fields> {
    row_map(db, sql, id)?.pop().ok_or(INVALID)
}

fn raw_attachment(mut row: Fields, blobs: &mut BTreeMap<String, S>, limit: usize) -> Result<S> {
    let raw = match value(&row, "bytes") {
        S::Bytes(data) => Some(data.as_slice()),
        _ => None,
    };
    let raw = vis_codec::attachment::unpack(raw, text(&row, "storage_codec"), limit)
        .map_err(|_| INCOMPLETE)?
        .ok_or(INCOMPLETE)?
        .into_owned();
    let sha = vis_codec::etag::sha256_hex(&raw);
    blobs.entry(sha.clone()).or_insert(S::Bytes(raw));
    row.insert("bytes_sha256".into(), S::String(sha));
    row.insert("bytes".into(), S::Null);
    row.insert("storage_uri".into(), S::Null);
    row.insert("storage_codec".into(), S::String("raw".into()));
    Ok(map(row))
}

impl SqliteStore {
    pub fn snapshot_tree(&self, sid: &str, limit: usize) -> Result<Option<S>> {
        self.read(|db| {
            let Some(state_id) = latest_state(db, sid)? else { return Ok(None) };
            let unsupported = one(db,"SELECT 1 FROM session_agent WHERE leader_id=?1 OR session_id=?1 LIMIT 1",[sid],|r| r.get::<_,i64>(0))?.is_some();
            if unsupported { return Err(Error::Invalid("A managed session tree is not available for snapshot export.")); }
            if one(db, "SELECT 1 FROM activity_history WHERE session_soul_id=?1 LIMIT 1", [sid], |r| r.get::<_, i64>(0))?.is_some() {
                return Err(Error::Invalid("Activity history is not available for snapshot export."));
            }
            let soul = one_row(db,"SELECT * FROM session_soul WHERE id=?1",sid)?;
            let mut state = one_row(db,"SELECT * FROM session_state WHERE id=?1",&state_id)?;
            for k in ["prompt_cache_state","prompt_cache_expires_at","workspace_id"] { state.remove(k); }
            let settings = row_map(db,"SELECT setting_id,value FROM session_setting WHERE owner_id=?1 ORDER BY setting_id",sid)?;
            let ids = rows(db,"SELECT q.id FROM session_turn_soul q JOIN session_state s ON q.session_state_id=s.id WHERE s.session_soul_id=?1 ORDER BY s.version,q.position",[sid],|r| r.get::<_,String>(0))?;
            let mut turns = Vec::new();
            let mut blobs = BTreeMap::new();
            for id in ids {
                let soul = one_row(db,"SELECT * FROM session_turn_soul WHERE id=?1",&id)?;
                if text(&soul,"request_kind") == Some("council") {
                    return Err(Error::Invalid("Council history is not available for snapshot export."));
                }
                let (state, iterations) = if let Some(state_id) = latest_turn(db,&id)? {
                    let state = one_row(db,"SELECT * FROM session_turn_state WHERE id=?1",&state_id)?;
                    let iterations = row_map(db,"SELECT * FROM session_turn_iteration WHERE session_turn_state_id=?1 ORDER BY position",&state_id)?;
                    (map(state),iterations.into_iter().map(map).collect())
                } else { (S::Null, Vec::new()) };
                let attachments = row_map(db,"SELECT * FROM session_attachment WHERE session_turn_soul_id=?1 ORDER BY position,id",&id)?
                    .into_iter().map(|row| raw_attachment(row,&mut blobs,limit)).collect::<Result<Vec<_>>>()?;
                turns.push(map([("soul",map(soul)),("state",state),("iterations", S::Vector(iterations)),("attachments",S::Vector(attachments)),("council-later-entry-ids",S::Vector(vec![]))]));
            }
            let session = map([("soul",map(soul)),("state",map(state)),("parent-id",S::Null),
                ("settings",S::Vector(settings.into_iter().map(map).collect())),("agent",S::Null),
                ("turns",S::Vector(turns)),("histories",map([] as [(&str,S);0]))]);
            Ok(Some(map([("root-id",S::String(sid.into())),("sessions",S::Vector(vec![session])),
                ("council",map([("entries",S::Vector(vec![])),("pings",S::Vector(vec![]))])),
                ("blobs", S::Map(blobs.into_iter().map(|(hash,data)| (S::String(hash),data)).collect()))])))
        })
    }
}

#[derive(Debug)]
pub struct RestoreSnapshot {
    pub root: String,
    pub group_id: Option<String>,
    pub key: Option<String>,
    pub sha256: String,
    pub is_atif: bool,
}

fn sql_value(value: S) -> Result<Sql> {
    Ok(match value {
        S::Null => Sql::Null,
        S::Bool(v) => Sql::Integer(i64::from(v)),
        S::String(v) => Sql::Text(v),
        S::Integer(v) => Sql::Integer(v),
        S::F64(v) => Sql::Real(f64::from_bits(v)),
        S::I8(v) => Sql::Integer(v.into()),
        S::I16(v) => Sql::Integer(v.into()),
        S::I32(v) => Sql::Integer(v.into()),
        S::Bytes(v) => Sql::Blob(v),
        _ => return Err(INVALID),
    })
}

fn insert(db: &Connection, table: &'static str, mut row: Fields) -> Result<()> {
    // SQL identifiers come only from the actual schema, never from the file.
    let statement = db.prepare_cached(&format!("SELECT * FROM {table} LIMIT 0"))?;
    let mut columns = Vec::new();
    let mut values = Vec::new();
    for key in statement.column_names() {
        if let Some(val) = row.remove(key) {
            columns.push(key);
            values.push(sql_value(val)?);
        }
    }
    let names = columns.join(",");
    let binds = vec!["?"; columns.len()].join(",");
    drop(statement);
    db.execute(
        &format!("INSERT INTO {table} ({names}) VALUES ({binds})"),
        params_from_iter(values),
    )?;
    Ok(())
}

impl SqliteStore {
    pub fn restore_snapshot(&self, tree: &S, input: &RestoreSnapshot) -> Result<(String, bool)> {
        let plan = Plan::read(tree)?;
        self.write(|db| {
            if let Some(key) = &input.key
                && let Some(id) = one(db,"SELECT id FROM session_soul WHERE owner_id='local' AND json_extract(imported_from,'$.key')=?1",[key],|r| r.get(0))? {
                return Ok((id,false));
            }
            let now = now_ms();
            let (sid, state_id, workspace) = (new_id(db)?,new_id(db)?,new_id(db)?);
            let mut imported = serde_json::json!({"session_id":plan.original});
            if input.is_atif {
                imported["atif_sha256"] = serde_json::json!(input.sha256);
                if let Some(model) = plan.atif_model_name() {
                    imported["atif_model_name"] = serde_json::json!(model);
                }
            } else {
                imported["snapshot_sha256"] = serde_json::json!(input.sha256);
            }
            if let Some(key) = &input.key { imported["key"] = serde_json::json!(key); }
            let group = input.group_id.as_ref().and_then(|id| db.query_row("SELECT project_id FROM session_group WHERE id=?1",[id],|r| r.get::<_,String>(0)).ok().map(|project| (id,project)));
            let position = group.as_ref().map(|(_,project)| db.query_row("SELECT coalesce(max(project_position)+1,0) FROM session_soul WHERE project_id=?1",[project],|r|r.get::<_,i64>(0))).transpose()?.unwrap_or_default();
            let mut target_soul = plan.soul();
            set(&mut target_soul,&[("id",s(&sid)),("claimed_at",S::Integer(now)),("owner_id",s("local")),("imported_from",s(&imported.to_string()))]);
            if let Some((id,project)) = group { set(&mut target_soul,&[("group_id",s(id)),("project_id",s(&project)),("project_position",S::Integer(position))]); }
            insert(db,"session_soul",target_soul)?;
            db.execute("INSERT INTO workspace (id,repo_id,root,created_at) VALUES (?1,?2,?3,?4)",params![workspace,vis_codec::etag::sha256_hex(input.root.as_bytes()),input.root,now])?;
            let mut target_state = plan.state();
            if input.is_atif {
                target_state.entry("llm_root_model".into()).or_insert_with(|| s(""));
            }
            set(&mut target_state,&[("id",s(&state_id)),("session_soul_id",s(&sid)),("workspace_id",s(&workspace)),("version",S::Integer(0))]);
            insert(db,"session_state",target_state)?;
            plan.turns(&state_id, || new_id(db), |table, row| insert(db, table, row))?;
            // Restored history does not set permissions or imported executable settings.
            Ok((sid,true))
        })
    }
}
