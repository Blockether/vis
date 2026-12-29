//! Raw store rows as a JSON snapshot tree. Remap local keys on restore.
use crate::{
    Error, Result, SqliteStore,
    columns::{Cells, text as sql_text},
    messages::STEP_INPUT,
    one, packed_json, rows,
    sessions::latest_state,
    snapshot_restore::Plan,
    turns::latest_turn,
    types::RestoreSnapshot,
};
use rusqlite::{Connection, types::Value as Sql};
use serde_json::{Map, Value as S, json};
use std::collections::BTreeMap;

const INVALID: Error = Error::Invalid("The session snapshot tree is damaged");
const INCOMPLETE: Error = Error::Invalid("An attachment payload is not readable");

/// The cells of a row by the names of their columns, in the order of the names.
type Fields = BTreeMap<String, S>;

fn text<'a>(row: &'a Fields, key: &str) -> Option<&'a str> {
    row.get(key).and_then(S::as_str)
}

fn map(entries: impl IntoIterator<Item = (impl Into<String>, S)>) -> S {
    S::Object(
        entries
            .into_iter()
            .map(|(key, value)| (key.into(), value))
            .collect::<Map<_, _>>(),
    )
}

fn row_map(db: &Connection, sql: &str, id: &str) -> Result<Vec<Fields>> {
    let mut statement = db.prepare_cached(sql)?;
    let cols = statement
        .column_names()
        .map(str::to_owned)
        .collect::<Vec<_>>();
    let rows = statement.query_map([id], |row| {
        let mut cells = Cells::new(row);
        cols.iter()
            .map(|col| {
                let val = match cells.get::<Sql>()? {
                    Sql::Null => S::Null,
                    Sql::Integer(n) => json!(n),
                    Sql::Real(n) => json!(n),
                    Sql::Text(s) => S::String(s),
                    Sql::Blob(b) if col == "tool_calls" => {
                        let raw = packed_json::unpack(&b).map_err(|e| cells.refuse(e))?;
                        S::String(String::from_utf8(raw).map_err(|e| cells.refuse(e))?)
                    }
                    Sql::Blob(b) => S::String(vis_codec::base64::base64_encode(&b)),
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
    let raw = text(&row, "bytes").and_then(vis_codec::base64::base64_decode);
    let raw = vis_codec::attachment::unpack(raw.as_deref(), text(&row, "storage_codec"), limit)
        .map_err(|_| INCOMPLETE)?
        .ok_or(INCOMPLETE)?
        .into_owned();
    let sha = vis_codec::etag::sha256_hex(&raw);
    blobs
        .entry(sha.clone())
        .or_insert_with(|| S::String(vis_codec::base64::base64_encode(&raw)));
    row.insert("bytes_sha256".into(), S::String(sha));
    row.insert("bytes".into(), S::Null);
    row.insert("storage_uri".into(), S::Null);
    row.insert("storage_codec".into(), S::String("raw".into()));
    Ok(map(row))
}

impl SqliteStore {
    pub(crate) fn snapshot_tree(&self, sid: &str, limit: usize) -> vis_store::Result<Option<S>> {
        self.read(|db| {
            let Some(state_id) = latest_state(db, sid)? else { return Ok(None) };
            let unsupported = one(db,"SELECT 1 FROM session_agent WHERE leader_id=?1 OR session_id=?1 LIMIT 1",[sid],|r| r.get::<_,i64>(0))?.is_some();
            if unsupported { return Err(Error::Invalid("A managed session tree is not available for snapshot export.")); }
            if one(db, "SELECT 1 FROM activity_history WHERE session_soul_id=?1 LIMIT 1", [sid], |r| r.get::<_, i64>(0))?.is_some() {
                return Err(Error::Invalid("Activity history is not available for snapshot export."));
            }
            let soul = one_row(db,"SELECT * FROM session_soul WHERE id=?1",sid)?;
            let mut state = one_row(db,"SELECT * FROM session_state WHERE id=?1",state_id.as_str())?;
            for k in ["prompt_cache_state","prompt_cache_expires_at","root_id"] { state.remove(k); }
            let settings = row_map(db,"SELECT setting_id,value FROM session_setting WHERE owner_id=?1 ORDER BY setting_id",sid)?;
            let ids = rows(db,"SELECT q.id FROM session_turn_soul q JOIN session_state s ON q.session_state_id=s.id WHERE s.session_soul_id=?1 ORDER BY s.version,q.position",[sid],|r| r.get::<_,String>(0))?;
            let mut turns = Vec::new();
            let mut blobs = BTreeMap::new();
            for id in ids {
                let mut soul = one_row(db,"SELECT * FROM session_turn_soul WHERE id=?1",&id)?;
                // The file keeps the text of a turn and of a step in these fields. It names no author.
                let (request, display) = one(db,"SELECT content,display_content FROM session_message WHERE turn_id=?1 AND position=1",[&id],
                    |r| Ok((r.get::<_,Option<String>>(0)?, r.get::<_,Option<String>>(1)?)))?.unwrap_or_default();
                soul.extend([("user_request", json!(request)), ("display_request", json!(display)), ("council_entry_id", S::Null)]
                    .map(|(name, value)| (name.to_owned(), value)));
                if text(&soul,"request_kind") == Some("council") {
                    // Keep the messages, not live links into the source Council.
                    let first = crate::turns::read_council(db, &id)?.ok_or(INVALID)?;
                    let contents: Vec<_> = first.entries.as_ref().map_or_else(
                        || vec![first.content.as_str()],
                        |entries| entries.iter().map(|entry| entry.content.as_str()).collect(),
                    );
                    let request = contents.iter().map(|content| format!("[Council] {content}"))
                        .collect::<Vec<_>>().join("\n\n");
                    soul.insert("request_kind".into(), S::String("user".into()));
                    soul.insert("user_request".into(), S::String(request));
                }
                let steps = match latest_turn(db,&id)? {
                    Some(state_id) => crate::steps::state_steps(db,&state_id)?
                        .into_iter()
                        .map(|(call, record)| map([("iteration_id", json!(call)), ("step", json!(record))]))
                        .collect(),
                    None => Vec::new(),
                };
                let (state, iterations) = if let Some(state_id) = latest_turn(db,&id)? {
                    let state = one_row(db,"SELECT * FROM session_turn_state WHERE id=?1",state_id.as_str())?;
                    let iterations = row_map(db,sql_text!("SELECT i.*,",STEP_INPUT," user_input FROM session_turn_iteration i WHERE i.session_turn_state_id=?1 ORDER BY i.position"),state_id.as_str())?;
                    (map(state),iterations.into_iter().map(map).collect())
                } else { (S::Null, Vec::new()) };
                // Keep the exported fields stable. Private viewer keys stay on this gateway.
                let attachments = row_map(db,sql_text!("SELECT a.*,
                    json_extract(live.value,'$.view_id') view_id,
                    json_extract(live.value,'$.invocation_id') live_invocation_id,
                    json_extract(live.value,'$.activity_id') live_activity_id,
                    json_extract(transcript.value,'$.text') transcription,
                    json_extract(transcript.value,'$.segments') transcription_segments,
                    json_extract(transcript.value,'$.status') transcription_status
                    FROM session_attachment a ",crate::attachments::METADATA,
                    " WHERE a.session_turn_soul_id=?1 ORDER BY a.position,a.id"),&id)?
                    .into_iter().map(|row| raw_attachment(row,&mut blobs,limit)).collect::<Result<Vec<_>>>()?;
                turns.push(map([("soul",map(soul)),("state",state),("iterations", S::Array(iterations)),("steps", S::Array(steps)),("attachments",S::Array(attachments)),("council-later-entry-ids",S::Array(vec![]))]));
            }
            let session = map([("soul",map(soul)),("state",map(state)),("parent-id",S::Null),
                ("settings",S::Array(settings.into_iter().map(map).collect())),("agent",S::Null),
                ("turns",S::Array(turns)),("histories",map([] as [(&str,S);0]))]);
            Ok(Some(map([("root-id",S::String(sid.into())),("sessions",S::Array(vec![session])),
                ("council",map([("entries",S::Array(vec![])),("pings",S::Array(vec![]))])),
                ("blobs", map(blobs))])))
        })
    }

    pub(crate) fn restore_snapshot(
        &self,
        tree: &S,
        input: &RestoreSnapshot,
    ) -> vis_store::Result<(String, bool)> {
        let plan = Plan::read(tree)?;
        self.write(|db| plan.restore(db, input))
    }
}
