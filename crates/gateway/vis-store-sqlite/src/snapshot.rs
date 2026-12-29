//! Write a session as a snapshot tree: its table rows as they are, and the bytes of its files.
use crate::{
    Error, Result, SqliteStore,
    columns::text as sql_text,
    messages::STEP_INPUT,
    one, packed_json, rows,
    sessions::latest_state,
    snapshot_restore::{INCOMPLETE, INVALID, Plan, SoulCells, cells},
    turns::{latest_turn, read_council},
    types::RestoreSnapshot,
};
use rusqlite::{
    Connection, Error as Damaged,
    types::{Type, ValueRef},
};
use serde::Serialize;
use serde_json::Value;
use std::collections::BTreeMap;
use vis_codec::etag::sha256_hex;
use vis_contract::{
    base64::base64_encode,
    open::{self, fields_of},
    snapshot::{Attachment, Council, Row, Session, Setting, Step, Tree, Turn},
    turns::RequestKind,
};

fn cell(source: &rusqlite::Row<'_>, place: usize, column: &str) -> rusqlite::Result<Value> {
    fn damaged(place: usize, error: impl std::error::Error + Send + Sync + 'static) -> Damaged {
        Damaged::FromSqlConversionFailure(place, Type::Blob, Box::new(error))
    }
    Ok(match source.get_ref(place)? {
        ValueRef::Null => Value::Null,
        ValueRef::Integer(number) => number.into(),
        ValueRef::Real(number) => number.into(),
        ValueRef::Text(_) => source.get::<_, String>(place)?.into(),
        ValueRef::Blob(frame) if column == "tool_calls" => {
            let text = packed_json::unpack(frame).map_err(|error| damaged(place, error))?;
            let text = String::from_utf8(text).map_err(|error| damaged(place, error))?;
            text.into()
        }
        // The bytes of a file have their own place in the tree.
        ValueRef::Blob(_) if column == "bytes" => Value::Null,
        ValueRef::Blob(bytes) => base64_encode(bytes).into(),
    })
}

/// Read each row of `sql` as it is, with its columns in the order of their names.
fn each_row(
    db: &Connection,
    sql: &str,
    id: &str,
    mut add: impl FnMut(Row, &rusqlite::Row<'_>) -> Result<()>,
) -> Result<()> {
    let mut statement = db.prepare_cached(sql)?;
    let names = statement.column_names().map(str::to_owned);
    let mut columns: Vec<_> = names.enumerate().collect();
    columns.sort_unstable_by(|(_, a), (_, b)| a.cmp(b));
    let mut found = statement.query([id])?;
    while let Some(source) = found.next()? {
        let cells = columns.iter();
        let cells = cells.map(|(place, name)| Ok((name.clone(), cell(source, *place, name)?)));
        add(cells.collect::<rusqlite::Result<Row>>()?, source)?;
    }
    Ok(())
}

fn all_rows(db: &Connection, sql: &str, id: &str) -> Result<Vec<Row>> {
    let mut all = Vec::new();
    each_row(db, sql, id, |row, _| {
        all.push(row);
        Ok(())
    })?;
    Ok(all)
}

fn one_row(db: &Connection, sql: &str, id: &str) -> Result<Row> {
    all_rows(db, sql, id)?.pop().ok_or(INVALID)
}

/// Refuse a session whose history needs more than its own rows.
fn check(db: &Connection, sid: &str) -> Result<()> {
    let has = |sql| Ok::<_, Error>(one(db, sql, [sid], |r| r.get::<_, i64>(0))?.is_some());
    if has("SELECT 1 FROM session_agent WHERE leader_id=?1 OR session_id=?1 LIMIT 1")? {
        return Err(Error::Invalid(
            "A managed session tree is not available for snapshot export.",
        ));
    }
    Ok(())
}

/// The row of a turn. The file keeps the text of its request in it, and names no author.
fn turn_soul(db: &Connection, id: &str) -> Result<Row> {
    let mut soul = one_row(
        db,
        "SELECT q.*,m.content user_request,m.display_content display_request,NULL council_entry_id
         FROM session_turn_soul q LEFT JOIN session_message m ON m.turn_id=q.id AND m.position=1
         WHERE q.id=?1",
        id,
    )?;
    let SoulCells { request_kind, .. } = cells(&soul)?;
    if request_kind == Some("council") {
        // Keep the messages, not live links into the source Council.
        let first = read_council(db, id)?.ok_or(INVALID)?;
        let mut request = String::new();
        let mut add = |content: &str| {
            let space = if request.is_empty() { "" } else { "\n\n" };
            request.extend([space, "[Council] ", content]);
        };
        match &first.entries {
            Some(entries) => entries.iter().for_each(|entry| add(&entry.content)),
            None => add(&first.content),
        }
        let request = RequestCells {
            request_kind: RequestKind::User,
            user_request: &request,
        };
        open::write_fields(&mut soul, request);
    }
    Ok(soul)
}

/// The request of a turn that a Council message started.
#[derive(Serialize)]
struct RequestCells<'a> {
    request_kind: RequestKind,
    user_request: &'a str,
}

/// Where the bytes of a file are. The snapshot has them in `Tree::blobs`.
#[derive(Serialize)]
struct FileCells<'a> {
    bytes_sha256: &'a str,
    storage_uri: Option<&'a str>,
    storage_codec: &'static str,
}

/// The files of a turn. Private viewer keys stay on this gateway.
fn files(
    db: &Connection,
    turn: &str,
    blobs: &mut BTreeMap<String, String>,
    limit: usize,
) -> Result<Vec<Attachment>> {
    const FILES: &str = sql_text!(
        "SELECT a.*,NULL bytes_sha256,
        json_extract(live.value,'$.view_id') view_id,
        json_extract(live.value,'$.invocation_id') live_invocation_id,
        json_extract(transcript.value,'$.text') transcription,
        json_extract(transcript.value,'$.segments') transcription_segments,
        json_extract(transcript.value,'$.status') transcription_status
        FROM session_attachment a ",
        crate::attachments::METADATA,
        " WHERE a.session_turn_soul_id=?1 ORDER BY a.position,a.id"
    );
    let mut files = Vec::new();
    each_row(db, FILES, turn, |mut row, source| {
        let (stored, codec) = (source.get_ref("bytes")?, source.get_ref("storage_codec")?);
        let stored = stored.as_blob_or_null().map_err(|_| INCOMPLETE)?;
        let codec = codec.as_str_or_null().map_err(|_| INCOMPLETE)?;
        let bytes = vis_codec::attachment::unpack(stored, codec, limit);
        let bytes = bytes.map_err(|_| INCOMPLETE)?.ok_or(INCOMPLETE)?;
        let sha = sha256_hex(&bytes);
        let cells = FileCells {
            bytes_sha256: &sha,
            storage_uri: None,
            storage_codec: "raw",
        };
        open::write_fields(&mut row, cells);
        blobs.entry(sha).or_insert_with(|| base64_encode(&bytes));
        files.push(Attachment(row));
        Ok(())
    })?;
    Ok(files)
}

fn turn(
    db: &Connection,
    id: &str,
    blobs: &mut BTreeMap<String, String>,
    limit: usize,
) -> Result<Turn> {
    const RUN: &str = "SELECT * FROM session_turn_state WHERE id=?1";
    const ITERATIONS: &str = sql_text!(
        "SELECT i.*,",
        STEP_INPUT,
        " user_input FROM session_turn_iteration i WHERE i.session_turn_state_id=?1 ORDER BY i.position"
    );
    let mut turn = Turn {
        soul: turn_soul(db, id)?,
        attachments: files(db, id, blobs, limit)?,
        ..Turn::default()
    };
    if let Some(state) = latest_turn(db, id)? {
        let steps = crate::steps::state_steps(db, &state)?.into_iter();
        let steps = steps.map(|(iteration_id, record)| Step {
            iteration_id,
            step: fields_of(record),
        });
        turn.steps = steps.collect();
        turn.state = Some(one_row(db, RUN, state.as_str())?);
        turn.iterations = all_rows(db, ITERATIONS, state.as_str())?;
    }
    Ok(turn)
}

/// The session `sid` with all that a file keeps of it.
fn tree(db: &Connection, sid: &str, limit: usize) -> Result<Option<Tree>> {
    let Some(state) = latest_state(db, sid)? else {
        return Ok(None);
    };
    check(db, sid)?;
    let soul = one_row(db, "SELECT * FROM session_soul WHERE id=?1", sid)?;
    let mut state = one_row(
        db,
        "SELECT * FROM session_state WHERE id=?1",
        state.as_str(),
    )?;
    let private = ["prompt_cache_state", "prompt_cache_expires_at", "root_id"];
    state.retain(|column, _| !private.contains(&column.as_str()));
    let settings = rows(
        db,
        "SELECT setting_id,value FROM session_setting WHERE owner_id=?1 ORDER BY setting_id",
        [sid],
        |r| {
            Ok(Setting {
                setting_id: r.get(0)?,
                value: r.get(1)?,
            })
        },
    )?;
    let ids = rows(
        db,
        "SELECT q.id FROM session_turn_soul q JOIN session_state s ON q.session_state_id=s.id
         WHERE s.session_soul_id=?1 ORDER BY s.version,q.position",
        [sid],
        |r| r.get::<_, String>(0),
    )?;
    let mut blobs = BTreeMap::new();
    let turns = ids.iter().map(|id| turn(db, id, &mut blobs, limit));
    let turns = turns.collect::<Result<_>>()?;
    Ok(Some(Tree {
        root_id: sid.into(),
        sessions: vec![Session {
            soul,
            state,
            settings,
            turns,
            ..Session::default()
        }],
        council: Some(Council::default()),
        blobs,
    }))
}

impl SqliteStore {
    pub(crate) fn snapshot_tree(&self, sid: &str, limit: usize) -> vis_store::Result<Option<Tree>> {
        self.read(|db| tree(db, sid, limit))
    }

    pub(crate) fn restore_snapshot(
        &self,
        tree: Tree,
        input: &RestoreSnapshot,
    ) -> vis_store::Result<(String, bool)> {
        let plan = Plan::read(tree)?;
        self.write(|db| plan.restore(db, input))
    }
}
