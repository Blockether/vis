//! Restore the session of a snapshot file, with fresh local ids.
//!
//! A row of the file names the columns that its table had. The restore takes those that the table
//! still has, and gives its own value to a column that names something of this gateway.
use crate::{
    Error, Result, execute_cached, navigation, new_id, now_ms, one, roots,
    types::{LiveOwner, NewAttachment, PackedJson, RestoreSnapshot, TurnStatus},
};
use rusqlite::{
    Connection, ToSql, params, params_from_iter,
    types::{Null, ToSqlOutput, ValueRef},
};
use serde::{Deserialize, Deserializer, Serialize, de::IgnoredAny};
use serde_json::{Map, Value};
use std::{borrow::Cow, collections::BTreeMap};
use vis_contract::{
    foreign,
    steps::{StepRecord, StepStatus},
};

const INVALID: Error = Error::Invalid("The session snapshot tree is damaged");
const INCOMPLETE: Error = Error::Invalid("An attachment payload is not readable");

/// The cells of a row by the names of their columns.
type Row = Map<String, Value>;
/// The value that the restore gives to a column in place of the one in the file.
type Own<'a> = (&'a str, &'a dyn ToSql);

/// The payload of a snapshot file.
#[derive(Deserialize)]
struct Tree {
    #[serde(rename = "root-id")]
    root_id: String,
    sessions: Vec<Session>,
    council: Option<Council>,
    /// The bytes of each file in base64, by their SHA-256.
    blobs: BTreeMap<String, String>,
}

#[derive(Deserialize)]
struct Council {
    entries: Vec<IgnoredAny>,
}

#[derive(Deserialize)]
struct Session {
    soul: Row,
    state: Row,
    /// Only a member of a team has one.
    #[serde(rename = "parent-id")]
    parent: Option<IgnoredAny>,
    /// The model that an ATIF file names.
    #[serde(rename = "atif-model-name")]
    model_name: Option<String>,
    #[serde(default, deserialize_with = "foreign::fields")]
    histories: Option<Row>,
    turns: Vec<Turn>,
}

#[derive(Deserialize)]
struct Turn {
    soul: Row,
    state: Option<Row>,
    /// A turn without a state has none.
    iterations: Option<Vec<Row>>,
    steps: Option<Vec<Step>>,
    attachments: Vec<Row>,
}

#[derive(Deserialize)]
struct Step {
    #[serde(deserialize_with = "record")]
    step: StepRecord,
    iteration_id: Option<String>,
}

fn record<'de, D: Deserializer<'de>>(from: D) -> std::result::Result<StepRecord, D::Error> {
    let record = StepRecord::read(Value::deserialize(from)?);
    record.ok_or_else(|| serde::de::Error::custom("not a step"))
}

/// The cells of a row that the restore reads itself.
fn cells<'a, T: Deserialize<'a>>(row: &'a Row) -> Result<T> {
    T::deserialize(row).map_err(|_| INVALID)
}

#[derive(Deserialize)]
struct SoulCells<'a> {
    request_kind: Option<&'a str>,
    user_request: Option<&'a str>,
    display_request: Option<&'a str>,
    created_at: Option<i64>,
}

#[derive(Deserialize)]
struct RunCells<'a> {
    id: Option<&'a str>,
    status: Option<&'a str>,
    /// The JSON of the messages that a step took.
    user_input: Option<&'a str>,
}

impl RunCells<'_> {
    /// The state of a run that no gateway runs any more.
    fn closed(&self) -> Option<&'static str> {
        let is_running = self.status == Some(TurnStatus::Running.as_str());
        is_running.then_some(TurnStatus::Interrupted.as_str())
    }
}

/// One message that a step took.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Message<'a> {
    #[serde(borrow, deserialize_with = "foreign::word")]
    request: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "foreign::word")]
    display_request: Option<Cow<'a, str>>,
    attachment_previews: Option<Value>,
    #[serde(borrow, deserialize_with = "foreign::word")]
    queued_turn_id: Option<Cow<'a, str>>,
}

#[derive(Deserialize)]
#[serde(transparent)]
struct Messages<'a>(#[serde(borrow, deserialize_with = "foreign::rows")] Vec<Message<'a>>);

#[derive(Deserialize)]
struct FileCells<'a> {
    bytes_sha256: Option<&'a str>,
    session_turn_iteration_id: Option<&'a str>,
    media_type: Option<&'a str>,
    view_id: Option<&'a str>,
    live_invocation_id: Option<&'a str>,
    live_activity_id: Option<&'a str>,
    transcription: Option<&'a str>,
    /// The JSON of the segments.
    transcription_segments: Option<&'a str>,
    transcription_status: Option<&'a str>,
}

impl FileCells<'_> {
    /// The parts of a file that are in another table.
    fn metadata(&self) -> Result<NewAttachment> {
        let segments = self.transcription_segments.map(serde_json::from_str);
        let segments: Option<Value> = segments.transpose()?;
        Ok(NewAttachment {
            media_type: self.media_type.ok_or(INVALID)?.into(),
            view_id: self.view_id.map(str::to_owned),
            owner: self.live_invocation_id.map(|id| LiveOwner {
                invocation_id: id.into(),
                activity_id: self.live_activity_id.map(str::to_owned),
            }),
            transcription: self.transcription.map(str::to_owned),
            transcription_segments: segments.and_then(|rows| serde_json::from_value(rows).ok()),
            transcription_status: self.transcription_status.map(str::to_owned),
            ..NewAttachment::default()
        })
    }
}

/// Where an imported session comes from: a snapshot or an ATIF file.
#[derive(Serialize)]
struct Imported<'a> {
    session_id: &'a str,
    #[serde(skip_serializing_if = "Option::is_none")]
    atif_sha256: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    atif_model_name: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    snapshot_sha256: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    key: Option<&'a str>,
}

/// The session that an earlier import with `key` made.
fn imported_as(db: &Connection, key: &str) -> Result<Option<String>> {
    one(
        db,
        "SELECT id FROM session_soul WHERE owner_id='local' AND json_extract(imported_from,'$.key')=?1",
        [key],
        |r| r.get(0),
    )
}

/// The session of a file that this gateway can restore.
pub(crate) struct Plan {
    /// The ID that the session has in the file.
    original: String,
    session: Session,
    files: BTreeMap<String, Vec<u8>>,
}

impl Plan {
    pub(crate) fn read(tree: &Value) -> Result<Self> {
        let tree = Tree::deserialize(tree).map_err(|_| INVALID)?;
        let mut sessions = tree.sessions.into_iter();
        let Some(mut session) = sessions.next() else {
            return Err(Error::Invalid("The session snapshot has no sessions"));
        };
        if sessions.next().is_some() {
            return Err(Error::Invalid(
                "Managed session trees are not supported in snapshot import.",
            ));
        }
        let id = session.soul.get("id").and_then(Value::as_str);
        if session.parent.is_some() || id != Some(&tree.root_id) {
            return Err(INVALID);
        }
        let mut files = BTreeMap::new();
        for (sha, data) in tree.blobs {
            let bytes = vis_codec::base64::base64_decode(&data);
            let bytes = bytes.filter(|bytes| vis_codec::etag::sha256_hex(bytes) == sha);
            files.insert(sha, bytes.ok_or(INVALID)?);
        }
        if session
            .histories
            .take()
            .is_some_and(|rows| !rows.is_empty())
        {
            return Err(Error::Invalid(
                "Activity history is not supported in snapshot import.",
            ));
        }
        if tree
            .council
            .is_some_and(|council| !council.entries.is_empty())
        {
            return Err(Error::Invalid(
                "Council history is not supported in snapshot import.",
            ));
        }
        Ok(Self {
            original: tree.root_id,
            session,
            files,
        })
    }

    fn origin<'a>(&'a self, input: &'a RestoreSnapshot) -> Imported<'a> {
        let digest = Some(input.sha256.as_str());
        let model_name = self.session.model_name.as_deref();
        Imported {
            session_id: &self.original,
            atif_sha256: digest.filter(|_| input.is_atif),
            atif_model_name: model_name.filter(|_| input.is_atif),
            snapshot_sha256: digest.filter(|_| !input.is_atif),
            key: input.key.as_deref(),
        }
    }

    /// Add the session. The answer has its ID, and false when a session with the key is there.
    pub(crate) fn restore(
        &self,
        db: &Connection,
        input: &RestoreSnapshot,
    ) -> Result<(String, bool)> {
        if let Some(key) = &input.key
            && let Some(id) = imported_as(db, key)?
        {
            return Ok((id, false));
        }
        let (sid, state_id) = (new_id(db)?, new_id(db)?);
        let imported = vis_codec::json::to_string(&self.origin(input))?;
        // Restored history does not set permissions or imported executable settings.
        insert(
            db,
            "session_soul",
            &self.session.soul,
            Some(&[
                "channel",
                "runtime_id",
                "llm_pref_model",
                "llm_pref_provider",
                "goal",
                "created_at",
                "origin",
            ]),
            &[
                ("id", &sid),
                ("claimed_at", &now_ms()),
                ("owner_id", &"local"),
                ("imported_from", &imported),
            ],
        )?;
        let root_id = roots::insert_root(db, &input.root)?;
        let mut own: Vec<Own<'_>> = vec![
            ("id", &state_id),
            ("session_soul_id", &sid),
            ("root_id", &root_id),
            ("version", &0),
        ];
        if input.is_atif && !self.session.state.contains_key("llm_root_model") {
            own.push(("llm_root_model", &""));
        }
        insert(
            db,
            "session_state",
            &self.session.state,
            Some(&["title", "llm_root_model", "llm_root_provider", "created_at"]),
            &own,
        )?;
        for (position, turn) in (1..).zip(&self.session.turns) {
            Restored::new(db, turn)?.add(&state_id, position, &self.files)?;
        }
        if let Some(group) = &input.space_id {
            navigation::add_to_group(db, group, &sid)?;
        }
        Ok((sid, true))
    }
}

/// A turn of the file on its way to the store.
struct Restored<'a> {
    db: &'a Connection,
    turn: &'a Turn,
    id: String,
    /// The messages that the turn has so far.
    messages: usize,
    /// The new ID of each model call, by its ID in the file.
    iterations: BTreeMap<String, String>,
}

impl<'a> Restored<'a> {
    fn new(db: &'a Connection, turn: &'a Turn) -> Result<Self> {
        Ok(Self {
            db,
            turn,
            id: new_id(db)?,
            messages: 0,
            iterations: BTreeMap::new(),
        })
    }

    fn add(
        mut self,
        session_state: &str,
        position: i64,
        files: &BTreeMap<String, Vec<u8>>,
    ) -> Result<()> {
        let soul: SoulCells<'_> = cells(&self.turn.soul)?;
        if soul.request_kind == Some("council") {
            return Err(Error::Invalid(
                "Council history is not supported in snapshot import.",
            ));
        }
        let own: &[Own<'_>] = &[
            ("id", &self.id),
            ("session_state_id", &session_state),
            ("position", &position),
        ];
        insert(self.db, "session_turn_soul", &self.turn.soul, None, own)?;
        let first = Message {
            request: soul.user_request.map(Cow::Borrowed),
            display_request: soul.display_request.map(Cow::Borrowed),
            ..Message::default()
        };
        self.message(None, &first, soul.created_at)?;
        if let Some(state) = &self.turn.state {
            self.run(state)?;
        }
        for file in &self.turn.attachments {
            self.file(file, files)?;
        }
        Ok(())
    }

    /// The file names no author that this gateway can check.
    fn message(&mut self, step: Option<&str>, sent: &Message<'_>, at: Option<i64>) -> Result<()> {
        self.messages = self.messages.saturating_add(1);
        let previews = sent.attachment_previews.as_ref().map(Value::to_string);
        execute_cached(
            self.db,
            "INSERT INTO session_message(id,turn_id,position,iteration_id,author_kind,content,display_content,attachments,queued_turn_id,created_at)
             VALUES(?1,?2,?3,?4,'unknown',?5,?6,?7,?8,?9)",
            params![
                new_id(self.db)?,
                self.id,
                self.messages,
                step,
                sent.request,
                sent.display_request,
                previews,
                sent.queued_turn_id,
                at
            ],
        )?;
        Ok(())
    }

    /// Add the run of the turn: its state, its model calls and its steps.
    fn run(&mut self, state: &Row) -> Result<()> {
        let id = new_id(self.db)?;
        let closed = cells::<RunCells<'_>>(state)?.closed();
        let mut own: Vec<Own<'_>> = vec![
            ("id", &id),
            ("session_turn_soul_id", &self.id),
            ("version", &0),
            ("forked_from_session_turn_state_id", &Null),
        ];
        if let Some(status) = &closed {
            own.push(("status", status));
        }
        insert(self.db, "session_turn_state", state, None, &own)?;
        let iterations = self.turn.iterations.as_ref().ok_or(INVALID)?;
        for (position, row) in (1..).zip(iterations) {
            self.iteration(&id, position, row)?;
        }
        for step in self.turn.steps.iter().flatten() {
            self.step(&id, step)?;
        }
        Ok(())
    }

    fn iteration(&mut self, state: &str, position: i64, row: &Row) -> Result<()> {
        let run: RunCells<'_> = cells(row)?;
        let closed = run.closed();
        let original = run.id.ok_or(INVALID)?.to_owned();
        let id = new_id(self.db)?;
        if self.iterations.insert(original, id.clone()).is_some() {
            return Err(INVALID);
        }
        let mut own: Vec<Own<'_>> = vec![
            ("id", &id),
            ("session_turn_state_id", &state),
            ("position", &position),
        ];
        if let Some(status) = &closed {
            own.push(("status", status));
        }
        insert(self.db, "session_turn_iteration", row, None, &own)?;
        let input = run.user_input.unwrap_or("[]");
        let input: Messages<'_> = serde_json::from_str(input).map_err(|_| INVALID)?;
        for sent in &input.0 {
            self.message(Some(&id), sent, None)?;
        }
        Ok(())
    }

    fn step(&self, state: &str, source: &Step) -> Result<()> {
        let mut record = source.step.clone();
        crate::steps::closed(&mut record, StepStatus::Interrupted);
        record.step.move_to(&self.id);
        execute_cached(
            self.db,
            "INSERT INTO session_turn_step(session_turn_state_id,position,revision,status,view,iteration_id,updated_at)
             VALUES(?1,?2,?3,?4,?5,?6,0)",
            params![
                state,
                record.step.position,
                record.step.revision,
                record.step.status.wire(),
                vis_codec::json::to_string(&record)?,
                self.new_iteration(source.iteration_id.as_deref())?
            ],
        )?;
        Ok(())
    }

    /// The new ID of a model call that a row names.
    fn new_iteration(&self, original: Option<&str>) -> Result<Option<&str>> {
        let id = original.map(|id| self.iterations.get(id).ok_or(INVALID));
        Ok(id.transpose()?.map(String::as_str))
    }

    fn file(&self, row: &Row, files: &BTreeMap<String, Vec<u8>>) -> Result<()> {
        let file: FileCells<'_> = cells(row)?;
        let bytes = file.bytes_sha256.and_then(|sha| files.get(sha));
        let bytes = bytes.ok_or(INCOMPLETE)?;
        let id = new_id(self.db)?;
        let iteration = self.new_iteration(file.session_turn_iteration_id)?;
        let input = file.metadata()?;
        let own: &[Own<'_>] = &[
            ("id", &id),
            ("session_turn_soul_id", &self.id),
            ("session_turn_iteration_id", &iteration),
            ("storage_uri", &Null),
            ("storage_codec", &"raw"),
            ("size_bytes", &bytes.len()),
            ("compaction_pending", &0),
            ("bytes", bytes),
        ];
        insert(self.db, "session_attachment", row, None, own)?;
        crate::attachments::insert_metadata(self.db, &id, &input)
    }
}

/// Add `row` to `table`. With `only`, no other column of the file is taken.
fn insert(
    db: &Connection,
    table: &'static str,
    row: &Row,
    only: Option<&[&str]>,
    own: &[Own<'_>],
) -> Result<()> {
    // SQL identifiers come only from the actual schema, never from the file.
    let statement = db.prepare_cached(&format!("SELECT * FROM {table} LIMIT 0"))?;
    let mut columns = Vec::new();
    let mut cells = Vec::new();
    for column in statement.column_names() {
        let own = own.iter().find(|(name, _)| *name == column);
        let given = || {
            row.get(column)
                .filter(|_| only.is_none_or(|only| only.contains(&column)))
        };
        let cell = match (own, column) {
            (Some((_, value)), _) => Some(value.to_sql()?),
            (None, "tool_calls") => given().map(packed).transpose()?,
            (None, _) => given().map(cell).transpose()?,
        };
        if let Some(cell) = cell {
            columns.push(column);
            cells.push(cell);
        }
    }
    let (names, binds) = (columns.join(","), vec!["?"; columns.len()].join(","));
    db.execute(
        &format!("INSERT INTO {table} ({names}) VALUES ({binds})"),
        params_from_iter(cells),
    )?;
    Ok(())
}

fn cell(value: &Value) -> Result<ToSqlOutput<'_>> {
    Ok(ToSqlOutput::Borrowed(match value {
        Value::Null => ValueRef::Null,
        Value::Bool(value) => ValueRef::Integer(i64::from(*value)),
        Value::String(text) => ValueRef::Text(text.as_bytes()),
        Value::Number(number) => match number.as_i64() {
            Some(value) => ValueRef::Integer(value),
            None => ValueRef::Real(number.as_f64().ok_or(INVALID)?),
        },
        Value::Array(_) | Value::Object(_) => return Err(INVALID),
    }))
}

/// The tool calls of a model call. The table packs a long text.
fn packed(value: &Value) -> Result<ToSqlOutput<'_>> {
    let Value::String(text) = value else {
        return cell(value);
    };
    let frame = PackedJson::frame(text.as_bytes());
    frame.map_or_else(|| cell(value), |frame| Ok(frame.into()))
}
