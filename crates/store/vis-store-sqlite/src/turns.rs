pub(crate) use crate::sql::CHAIN;
use crate::sql::{self, ORDER, TURN_JOIN};
use crate::{
    Error, Result, SqliteStore, blob_json, new_id, now_ms, one, payload, rows,
    sessions::latest_state,
};
use rusqlite::{Connection, Row, params};
use serde::{Deserialize, Serialize};
use serde_json::Value;
use std::collections::BTreeMap;

mod context_cache;

#[derive(Clone, Copy, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum TurnStatus {
    Running,
    #[default]
    #[serde(alias = "success")]
    Done,
    Error,
    #[serde(alias = "cancelled")]
    Interrupted,
}

impl TurnStatus {
    pub(crate) fn as_str(self) -> &'static str {
        match self {
            Self::Running => "running",
            Self::Done => "done",
            Self::Error => "error",
            Self::Interrupted => "interrupted",
        }
    }
    pub(crate) fn read(row: &Row<'_>, column: &str) -> rusqlite::Result<Self> {
        let status: String = row.get(column)?;
        match status.as_str() {
            "running" => Ok(Self::Running),
            "done" => Ok(Self::Done),
            "error" => Ok(Self::Error),
            "interrupted" => Ok(Self::Interrupted),
            _ => Err(rusqlite::Error::InvalidQuery),
        }
    }
}

#[derive(Clone, Copy, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum RequestKind {
    #[default]
    User,
    Council,
}

#[derive(Clone, Debug, Default, Deserialize, PartialEq, Serialize)]
pub struct NewTurn {
    pub id: Option<String>,
    pub session_id: String,
    pub user_request: Option<String>,
    pub status: Option<TurnStatus>,
    #[serde(default)]
    pub request_kind: RequestKind,
    pub council_entry_id: Option<i64>,
    #[serde(default)]
    pub council_later_entry_ids: Vec<i64>,
    #[serde(default)]
    pub attachments: Vec<crate::NewAttachment>,
}

#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub struct Tokens {
    pub input: Option<i64>,
    pub input_regular: Option<i64>,
    pub cache_created: Option<i64>,
    pub cached: Option<i64>,
    pub output: Option<i64>,
    pub reasoning: Option<i64>,
}
impl Tokens {
    pub(crate) fn regular(&self) -> i64 {
        self.input_regular.unwrap_or_else(|| {
            self.input
                .unwrap_or_default()
                .saturating_sub(self.cache_created.unwrap_or_default())
                .saturating_sub(self.cached.unwrap_or_default())
                .max(0)
        })
    }
}

#[derive(Clone, Debug, Default, Deserialize, PartialEq, Serialize)]
pub struct TurnCost {
    pub total_cost: Option<f64>,
    pub provider: Option<String>,
    pub model: Option<String>,
}

#[derive(Clone, Debug, Default, Deserialize, PartialEq, Serialize)]
pub struct FinishTurn {
    pub status: Option<TurnStatus>,
    pub iteration_count: Option<i64>,
    pub duration_ms: Option<i64>,
    pub tokens: Option<Tokens>,
    pub cost: Option<TurnCost>,
    pub content: Option<Value>,
    pub error: Option<Value>,
    pub ctx: Option<Value>,
    pub prior_outcome: Option<String>,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct TurnMeta {
    pub id: String,
    pub position: i64,
    pub status: TurnStatus,
    pub created_at: i64,
    pub request_kind: RequestKind,
}

#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub struct CouncilTurn {
    pub entry_id: i64,
    pub thread_id: i64,
    pub content: String,
    pub title: Option<String>,
    pub author_session_id: String,
    pub source: String,
    pub reply_required: bool,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub entries: Option<Vec<CouncilTurn>>,
}

#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub struct Turn {
    #[serde(flatten)]
    pub meta: TurnMeta,
    #[serde(rename = "type")]
    pub kind: String,
    pub session_state_id: String,
    pub user_request: Option<String>,
    pub iteration_count: i64,
    pub duration_ms: i64,
    pub input_tokens: i64,
    pub input_regular_tokens: i64,
    pub input_cache_write_tokens: i64,
    pub input_cache_read_tokens: i64,
    pub output_tokens: i64,
    pub output_reasoning_tokens: i64,
    pub total_cost: f64,
    pub content: Value,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub error: Option<Value>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub council: Option<CouncilTurn>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub provider: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub model: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub prior_outcome: Option<String>,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct TurnState {
    pub state_id: String,
    pub version: i64,
    pub forked_from_session_turn_state_id: Option<String>,
    pub status: TurnStatus,
    pub prior_outcome: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub provider: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub model: Option<String>,
    pub created_at: i64,
    pub iteration_count: i64,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct TurnId {
    pub id: String,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct TurnWindow {
    pub total: i64,
    pub offset: i64,
    pub turns: Vec<TurnId>,
}

#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub struct TurnHistory {
    pub turn_pos: usize,
    pub session_turn_id: String,
    pub created_at: i64,
    pub user_request: Option<String>,
    pub status: TurnStatus,
    pub iteration_count: i64,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub content: Option<Value>,
}

pub(crate) const LATEST_TURN: &str =
    "SELECT id FROM session_turn_state WHERE session_turn_soul_id=?1 ORDER BY version DESC LIMIT 1";

const FULL:&str="q.*,ts.status,ts.iteration_count,ts.duration_ms,ts.input_tokens,ts.input_regular_tokens,ts.input_cache_write_tokens,
    ts.input_cache_read_tokens,ts.output_tokens,ts.output_reasoning_tokens,ts.total_cost_usd,ts.content_json,ts.error,ts.llm_root_provider,
    ts.llm_root_model,ts.prior_outcome";

pub(crate) fn latest_turn(db: &Connection, id: &str) -> Result<Option<String>> {
    one(db, LATEST_TURN, [id], |r| r.get(0))
}

fn meta(r: &Row<'_>) -> rusqlite::Result<TurnMeta> {
    let kind: String = r.get("request_kind")?;
    Ok(TurnMeta {
        id: r.get("id")?,
        position: r.get("position")?,
        status: TurnStatus::read(r, "status")?,
        created_at: r.get("created_at")?,
        request_kind: if kind == "user" {
            RequestKind::User
        } else {
            RequestKind::Council
        },
    })
}

fn turn_row(r: &Row<'_>) -> rusqlite::Result<Turn> {
    let canonical: Option<String> = crate::blob_text(r, "content_json")?;
    let content = canonical
        .map(|text| {
            serde_json::from_str(&text).map_err(|e| crate::column_error(r, "content_json", e))
        })
        .transpose()?
        .unwrap_or(Value::Array(Vec::new()));
    Ok(Turn {
        meta: meta(r)?,
        kind: "turn".into(),
        session_state_id: r.get("session_state_id")?,
        user_request: crate::blob_text(r, "user_request")?,
        iteration_count: r.get("iteration_count")?,
        duration_ms: r.get("duration_ms")?,
        input_tokens: r.get("input_tokens")?,
        input_regular_tokens: r.get("input_regular_tokens")?,
        input_cache_write_tokens: r.get("input_cache_write_tokens")?,
        input_cache_read_tokens: r.get("input_cache_read_tokens")?,
        output_tokens: r.get("output_tokens")?,
        output_reasoning_tokens: r.get("output_reasoning_tokens")?,
        total_cost: r.get("total_cost_usd")?,
        content,
        error: blob_json(r, "error")?,
        council: None,
        provider: r.get("llm_root_provider")?,
        model: r.get("llm_root_model")?,
        prior_outcome: r.get("prior_outcome")?,
    })
}

fn council(db: &Connection, turn: &mut Turn) -> Result<()> {
    if turn.meta.request_kind == RequestKind::User {
        return Ok(());
    }
    turn.council = read_council(db, &turn.meta.id)?;
    Ok(())
}

pub(crate) fn read_council(db: &Connection, id: &str) -> Result<Option<CouncilTurn>> {
    let mut entries=rows(db,"SELECT e.id,coalesce(e.thread_id,e.id),vis_text(e.content),e.title,e.author_sid,e.source,e.reply_required FROM
        (SELECT council_entry_id,1 AS position FROM session_turn_soul WHERE id=?1 UNION ALL SELECT council_entry_id,position FROM session_turn_council_entry WHERE session_turn_soul_id=?1) q
        JOIN council_entry e ON e.id=q.council_entry_id ORDER BY q.position",[id],|r| Ok(CouncilTurn {entry_id:r.get(0)?,thread_id:r.get(1)?,content:r.get(2)?,title:r.get(3)?,author_session_id:r.get(4)?,source:r.get(5)?,reply_required:r.get(6)?,entries:None}))?;
    if let Some(first) = entries.first().cloned() {
        return Ok(Some(CouncilTurn {
            entries: (entries.len() > 1).then(|| std::mem::take(&mut entries)),
            ..first
        }));
    }
    Ok(None)
}

fn full_turns(db: &Connection, sql: &str, params: impl rusqlite::Params) -> Result<Vec<Turn>> {
    let mut turns = rows(db, sql, params, turn_row)?;
    for turn in &mut turns {
        council(db, turn)?;
    }
    Ok(turns)
}

/// The newest turn IDs of a session, oldest first, along its branch chain.
fn recent_turn_ids(db: &Connection, id: &str, limit: i64) -> Result<Vec<String>> {
    let mut turns = Vec::new();
    let mut remaining = limit.max(0);
    let mut state = one(db, sql::LATEST_STATE, [id], |r| r.get::<_, String>(0))?;
    while let Some(current) = state.filter(|_| remaining > 0) {
        let chunk = rows(
            db,
            "SELECT q.id FROM session_turn_soul q WHERE q.session_state_id=?1
             AND EXISTS (SELECT 1 FROM session_turn_state s WHERE s.session_turn_soul_id=q.id)
             ORDER BY q.position DESC LIMIT ?2",
            params![&current, remaining],
            |r| r.get::<_, String>(0),
        )?;
        remaining = remaining.saturating_sub(i64::try_from(chunk.len()).unwrap_or(i64::MAX));
        turns.extend(chunk);
        if remaining == 0 {
            break;
        }
        state = one(
            db,
            "SELECT parent_state_id FROM session_state WHERE id=?1",
            [&current],
            |r| r.get(0),
        )?
        .flatten();
    }
    turns.reverse();
    Ok(turns)
}

const ACTIVE_TURN: &str = "SELECT 1
    FROM session_turn_state r INDEXED BY idx_session_turn_state_running
    CROSS JOIN session_turn_soul q ON q.id=r.session_turn_soul_id
    CROSS JOIN session_state x ON x.id=q.session_state_id
    WHERE r.status='running' AND x.session_soul_id=?1
      AND NOT EXISTS (SELECT 1 FROM session_turn_state s
          WHERE s.session_turn_soul_id=r.session_turn_soul_id AND s.version>r.version)
    LIMIT 1";

pub(crate) fn require_idle(db: &Connection, session: &str) -> Result<()> {
    let active = one(db, ACTIVE_TURN, [session], |r| r.get::<_, i64>(0))?;
    if active.is_some() {
        return Err(Error::Invalid("turn-already-running"));
    }
    Ok(())
}

pub(crate) fn create_on(db: &Connection, input: &NewTurn, now: i64) -> Result<String> {
    let user_request = payload::pack(&Value::String(
        input.user_request.clone().unwrap_or_default(),
    ))?;
    let id = input.id.clone().map_or_else(|| new_id(db), Ok)?;
    let parent = latest_state(db, &input.session_id)?.ok_or(Error::Invalid("session-not-found"))?;
    let state = new_id(db)?;
    for (position, entry) in input.council_later_entry_ids.iter().enumerate() {
        crate::execute_cached(
            db,
            "INSERT INTO session_turn_council_entry(session_turn_soul_id,position,council_entry_id) VALUES (?1,?2,?3)",
            params![id, position + 2, entry],
        )?;
    }
    crate::execute_cached(db, "INSERT INTO session_turn_soul(id,session_state_id,position,user_request,request_kind,council_entry_id,created_at)
        VALUES (?1,?2,(SELECT coalesce(max(position)+1,1) FROM session_turn_soul WHERE session_state_id=?2),?3,?4,?5,?6)",
        params![id,parent,user_request,match input.request_kind{ RequestKind::User=>"user",RequestKind::Council=>"council" },input.council_entry_id,now])?;
    crate::execute_cached(
        db,
        "INSERT INTO session_turn_state(id,session_turn_soul_id,version,status,created_at) VALUES(?1,?2,0,?3,?4)",
        params![
            state,
            id,
            input.status.unwrap_or(TurnStatus::Running).as_str(),
            now
        ],
    )?;
    if input.id.is_some() {
        crate::execute_cached(
            db,
            "DELETE FROM gateway_pending_turn WHERE turn_id=?1 AND kind='queued'",
            [&id],
        )?;
    }
    crate::attachments::insert_batch(db, &id, None, &input.attachments, now)?;
    Ok(id)
}

impl SqliteStore {
    pub fn turn_run_is_active(&self, turn: &str, state: &str) -> Result<bool> {
        self.read(|db| {
            Ok(one(db, &format!("SELECT 1 FROM session_turn_state WHERE id=({LATEST_TURN}) AND id=?2 AND status='running'"), params![turn, state], |r|r.get::<_,i64>(0))?.is_some())
        })
    }

    pub fn turn_create(&self, input: &NewTurn) -> Result<String> {
        self.write(|db| create_on(db, input, now_ms()))
    }

    pub fn turn_retry(
        &self,
        id: &str,
        status: Option<TurnStatus>,
        provider: Option<&str>,
        model: Option<&str>,
    ) -> Result<Option<String>> {
        self.write(|db| {
            let Some(parent)=latest_turn(db,id)? else{return Ok(None)};
            let state=new_id(db)?;
            db.execute("INSERT INTO session_turn_state(id,session_turn_soul_id,version,forked_from_session_turn_state_id,status,llm_root_provider,llm_root_model,created_at)
                SELECT ?1,session_turn_soul_id,version+1,id,?2,?3,?4,?5 FROM session_turn_state WHERE id=?6",
                params![state,status.unwrap_or(TurnStatus::Running).as_str(),provider,model,now_ms(),parent])?;
            Ok(Some(state))
        })
    }

    pub fn turn_finish(&self, id: &str, finish: &FinishTurn) -> Result<bool> {
        self.finish_turn(id, None, finish)
    }

    pub fn turn_finish_run(&self, id: &str, state: &str, finish: &FinishTurn) -> Result<bool> {
        self.finish_turn(id, Some(state), finish)
    }

    /// Finish a turn run and, in the same transaction, remove its pending row
    /// and its replay aggregates. A failed removal does not undo the finish; it
    /// is returned as the second value.
    pub fn turn_finish_run_and_forget(
        &self,
        id: &str,
        state: &str,
        finish: &FinishTurn,
        replay: &crate::AggregateFilter,
    ) -> Result<(bool, Option<Error>)> {
        let (delete, values) = crate::aggregates::delete_sql(replay)?;
        let mut forgot = None;
        let written = self.finish_turn_with(id, Some(state), finish, &mut |db| {
            db.execute_batch("SAVEPOINT forget")?;
            let removed = db
                .execute("DELETE FROM gateway_pending_turn WHERE turn_id=?1", [id])
                .and_then(|_| db.execute(&delete, rusqlite::params_from_iter(&values)));
            match removed {
                Ok(_) => db.execute_batch("RELEASE forget")?,
                Err(error) => {
                    db.execute_batch("ROLLBACK TO forget; RELEASE forget")?;
                    forgot = Some(error.into());
                }
            }
            Ok(())
        })?;
        Ok((written, forgot))
    }

    fn finish_turn(&self, id: &str, expected: Option<&str>, finish: &FinishTurn) -> Result<bool> {
        self.finish_turn_with(id, expected, finish, &mut |_| Ok(()))
    }

    fn finish_turn_with(
        &self,
        id: &str,
        expected: Option<&str>,
        finish: &FinishTurn,
        after: &mut dyn FnMut(&Connection) -> Result<()>,
    ) -> Result<bool> {
        let content = finish
            .content
            .as_ref()
            .map(|value| serde_json::to_string(value).map(Value::String))
            .transpose()?
            .as_ref()
            .map(payload::pack)
            .transpose()?;
        let error = finish.error.as_ref().map(payload::pack).transpose()?;
        let t = finish.tokens.clone().unwrap_or_default();
        let cost = finish.cost.as_ref();
        self.write(|db| {
            let Some(state)=latest_turn(db,id)? else{return Ok(false)};
            if expected.is_some_and(|expected| expected != state) {return Ok(false);}
            let ctx=finish.ctx.as_ref().map(|value| {
                let current=one(db,"SELECT ctx FROM session_turn_state WHERE id=?1",[&state],|r|blob_json(r,"ctx"))?.flatten();
                let merged=preserve_fold(current.as_ref(),value);
                payload::pack_string_keys(&merged)
            }).transpose()?;
            let updated=crate::execute_cached(db, "UPDATE session_turn_state SET status=?2,iteration_count=coalesce(?3,iteration_count),duration_ms=coalesce(?4,duration_ms),
                input_tokens=CASE WHEN ?5 THEN ?6 ELSE input_tokens END,input_regular_tokens=CASE WHEN ?5 THEN ?7 ELSE input_regular_tokens END,
                input_cache_write_tokens=CASE WHEN ?5 THEN ?8 ELSE input_cache_write_tokens END,input_cache_read_tokens=CASE WHEN ?5 THEN ?9 ELSE input_cache_read_tokens END,
                output_tokens=CASE WHEN ?5 THEN ?10 ELSE output_tokens END,output_reasoning_tokens=CASE WHEN ?5 THEN ?11 ELSE output_reasoning_tokens END,
                total_cost_usd=coalesce(?12,total_cost_usd),llm_root_provider=coalesce(?13,llm_root_provider),llm_root_model=coalesce(?14,llm_root_model),
                content_json=coalesce(?15,content_json),error=coalesce(?16,error),ctx=coalesce(?17,ctx),prior_outcome=coalesce(?18,prior_outcome)
                WHERE id=?1 AND status='running'",params![state,finish.status.unwrap_or_default().as_str(),finish.iteration_count,finish.duration_ms,finish.tokens.is_some(),t.input.unwrap_or_default(),t.regular(),t.cache_created.unwrap_or_default(),t.cached.unwrap_or_default(),t.output.unwrap_or_default(),t.reasoning.unwrap_or_default(),cost.map(|c|c.total_cost.unwrap_or_default()),cost.and_then(|c|c.provider.as_ref()),cost.and_then(|c|c.model.as_ref()),content,error,ctx,finish.prior_outcome])?!=0;
            if updated {
                after(db)?;
            }
            Ok(updated)
        })
    }

    pub fn turn_states(&self, id: &str) -> Result<Vec<TurnState>> {
        self.read(|db| rows(db,"SELECT s.id,s.version,s.forked_from_session_turn_state_id,s.status,s.prior_outcome,s.llm_root_provider,s.llm_root_model,s.created_at,
            (SELECT count(*) FROM session_turn_iteration i WHERE i.session_turn_state_id=s.id) FROM session_turn_state s WHERE s.session_turn_soul_id=?1 ORDER BY s.version",[id],|r|Ok(TurnState {state_id:r.get(0)?,version:r.get(1)?,forked_from_session_turn_state_id:r.get(2)?,status:TurnStatus::read(r,"status")?,prior_outcome:r.get(4)?,provider:r.get(5)?,model:r.get(6)?,created_at:r.get(7)?,iteration_count:r.get(8)?})))
    }

    pub fn turns_by_status(&self, status: TurnStatus) -> Result<Vec<Turn>> {
        self.read(|db| {
            full_turns(
                db,
                &format!("SELECT {FULL} FROM session_turn_soul q {TURN_JOIN} WHERE ts.status=?1"),
                [status.as_str()],
            )
        })
    }

    pub fn session_turns(&self, id: &str) -> Result<Vec<Turn>> {
        self.read(|db| full_turns(db,&format!("{CHAIN} SELECT {FULL} FROM chain c CROSS JOIN session_turn_soul q ON q.session_state_id=c.id {TURN_JOIN} {ORDER}"),[id]))
    }

    pub fn session_turns_meta(&self, id: &str) -> Result<Vec<TurnMeta>> {
        self.read(|db| rows(db, &sql::turn_meta(), [id], meta))
    }

    pub fn session_turn(&self, id: &str, turn: &str) -> Result<Option<Turn>> {
        self.read(|db| {
            let mut row=one(db,&format!("{CHAIN} SELECT {FULL} FROM chain c JOIN session_turn_soul q ON q.session_state_id=c.id {TURN_JOIN} WHERE q.id=?2"),params![id,turn],turn_row)?;
            if let Some(turn)=&mut row{ council(db,turn)?; }
            Ok(row)
        })
    }

    pub fn session_read_turns(&self, id: &str, turns: &[String]) -> Result<BTreeMap<String, Turn>> {
        self.read(|db| {
            let mut result=BTreeMap::new();
            for chunk in turns.chunks(500) {
                let ids=serde_json::to_string(chunk)?;
                for turn in full_turns(db,&format!("{CHAIN} SELECT {FULL} FROM chain c JOIN session_turn_soul q ON q.session_state_id=c.id {TURN_JOIN} WHERE q.id IN (SELECT value FROM json_each(?2))"),params![id,ids])? {
                    result.insert(turn.meta.id.clone(),turn);
                }
            }
            Ok(result)
        })
    }

    /// Read the transcript tail without counting all of its turns.
    pub fn session_recent_turn_ids(&self, id: &str, limit: i64) -> Result<Vec<String>> {
        self.read(|db| recent_turn_ids(db, id, limit))
    }

    pub fn session_turn_window(
        &self,
        id: &str,
        limit: i64,
        offset: Option<i64>,
    ) -> Result<TurnWindow> {
        let eligible = "FROM chain c CROSS JOIN session_turn_soul q ON q.session_state_id=c.id WHERE EXISTS (SELECT 1 FROM session_turn_state s WHERE s.session_turn_soul_id=q.id)";
        self.read(|db| {
            let result=if let Some(offset)=offset {
                rows(db,&format!("{CHAIN}, ordered AS (SELECT q.id,row_number() OVER ({ORDER})-1 ordinal {eligible}),
                    total(n) AS (SELECT count(*) FROM ordered),bounds(n,start) AS (SELECT n,min(max(0,?3),n) FROM total)
                    SELECT n,start,id FROM bounds LEFT JOIN ordered ON ordinal>=start AND ordinal<start+max(0,?2) ORDER BY ordinal"),params![id,limit,offset],read_window)?
            } else {
                rows(db,&format!("{CHAIN}, total(n) AS (SELECT count(*) {eligible}),page AS (SELECT q.id,c.depth,q.position,q.created_at {eligible}
                    ORDER BY c.depth,q.position DESC,q.created_at DESC LIMIT max(0,?2)) SELECT n,max(0,n-max(0,?2)),page.id FROM total LEFT JOIN page ON true
                    ORDER BY page.depth DESC,page.position,page.created_at"),params![id,limit],read_window)?
            };
            let (total,offset)=result.first().map_or((0,0),|(total,offset,_)|(*total,*offset));
            Ok(TurnWindow {total,offset,turns:result.into_iter().filter_map(|(_,_,id)|id.map(|id|TurnId{id})).collect()})
        })
    }
}

impl SqliteStore {
    pub fn session_transcript(&self, id: &str) -> Result<Vec<crate::TranscriptRow>> {
        self.read(|db| {
            let turns=full_turns(db,&format!("{CHAIN} SELECT {FULL} FROM chain c CROSS JOIN session_turn_soul q ON q.session_state_id=c.id {TURN_JOIN} {ORDER}"),[id])?;
            let ids=turns.iter().map(|t|t.meta.id.clone()).collect::<Vec<_>>();
            let mut steps=crate::iterations::turns_iterations_on(db,&ids,crate::IterationReadOptions{request_health:false})?;
            Ok(turns.into_iter().map(|turn| {
                let iterations=steps.remove(&turn.meta.id).unwrap_or_default();
                crate::TranscriptRow {turn,iterations}
            }).collect())
        })
    }

    pub fn turn_history(&self, id: &str) -> Result<Vec<TurnHistory>> {
        self.read(|db| turn_history_on(db, id))
    }
}

pub(crate) const HISTORY_FIELDS: &str = "q.id,q.created_at,ts.status,q.user_request,ts.content_json,
    (SELECT count(*) FROM session_turn_iteration WHERE session_turn_state_id=ts.id) iteration_count";

pub(crate) fn turn_history_on(db: &Connection, id: &str) -> Result<Vec<TurnHistory>> {
    let mut result = rows(
        db,
        &format!(
            "{CHAIN} SELECT {HISTORY_FIELDS} FROM chain c
        JOIN session_turn_soul q ON q.session_state_id=c.id {TURN_JOIN} {ORDER}"
        ),
        [id],
        read_history,
    )?;
    for (i, row) in result.iter_mut().enumerate() {
        row.turn_pos = i;
    }
    Ok(result)
}

pub(crate) fn read_history(r: &Row<'_>) -> rusqlite::Result<TurnHistory> {
    let content: Option<Value> = crate::blob_text(r, "content_json")?
        .map(|s| serde_json::from_str(&s))
        .transpose()
        .map_err(|e| crate::column_error(r, "content_json", e))?;
    Ok(TurnHistory {
        turn_pos: 0,
        session_turn_id: r.get("id")?,
        created_at: r.get("created_at")?,
        user_request: crate::blob_text(r, "user_request")?,
        status: TurnStatus::read(r, "status")?,
        iteration_count: r.get("iteration_count")?,
        content: content.filter(|v| !v.is_null() && !v.as_array().is_some_and(Vec::is_empty)),
    })
}

fn read_window(row: &Row<'_>) -> rusqlite::Result<(i64, i64, Option<String>)> {
    Ok((row.get(0)?, row.get(1)?, row.get(2)?))
}

fn fold_revision(value: &Value) -> i64 {
    value
        .get("session_summaries_revision")
        .and_then(Value::as_i64)
        .unwrap_or_default()
}

fn preserve_fold(current: Option<&Value>, value: &Value) -> Value {
    let mut next = value.clone();
    if let Some(current) = current.filter(|old| fold_revision(old) > fold_revision(value))
        && let Some(map) = next.as_object_mut()
    {
        for key in ["session_summaries", "session_summaries_revision"] {
            if let Some(previous) = current.get(key) {
                map.insert(key.into(), previous.clone());
            }
        }
    }
    next
}

const LATEST_CONTEXT: &str = "branch_context AS MATERIALIZED (
    SELECT depth,(SELECT (SELECT s.ctx FROM session_turn_state s
          WHERE s.session_turn_soul_id=q.id AND s.ctx IS NOT NULL ORDER BY s.version DESC LIMIT 1) AS ctx
        FROM session_turn_soul q WHERE q.session_state_id=c.id AND ctx IS NOT NULL
        ORDER BY q.position DESC LIMIT 1) AS ctx FROM chain c
    ) SELECT ctx FROM branch_context WHERE ctx IS NOT NULL ORDER BY depth LIMIT 1";

/// The latest turn's context scope and served model, without a transcript count.
#[derive(Debug)]
pub struct ContextTail {
    pub position: i64,
    pub iteration: i64,
    pub provider: Option<String>,
    pub model: Option<String>,
}

const CONTEXT_TAIL: &str = "tails AS (
    SELECT depth,(SELECT q.id FROM session_turn_soul q WHERE q.session_state_id=c.id
      AND EXISTS(SELECT 1 FROM session_turn_state WHERE session_turn_soul_id=q.id)
      ORDER BY q.position DESC LIMIT 1) AS id FROM chain c
    ), tail AS (SELECT id FROM tails WHERE id IS NOT NULL ORDER BY depth LIMIT 1)
    SELECT q.position,ts.llm_root_provider,ts.llm_root_model,
        coalesce((SELECT max(position) FROM session_turn_iteration WHERE session_turn_state_id=ts.id),1)
    FROM tail JOIN session_turn_soul q ON q.id=tail.id";

impl SqliteStore {
    pub fn session_context_tail(&self, sid: &str) -> Result<Option<ContextTail>> {
        self.read(|db| {
            one(
                db,
                &format!("{CHAIN}, {CONTEXT_TAIL} {TURN_JOIN}"),
                [sid],
                |r| {
                    Ok(ContextTail {
                        position: r.get(0)?,
                        provider: r.get(1)?,
                        model: r.get(2)?,
                        iteration: r.get(3)?,
                    })
                },
            )
        })
    }
}

impl SqliteStore {
    /// Update the context of exactly this running version. Its first write keeps
    /// prior session facts, also when the previous turn saved a fold checkpoint.
    /// A null value removes that fact.
    pub fn turn_merge_ctx(
        &self,
        turn: &str,
        state: &str,
        fields: serde_json::Map<String, Value>,
    ) -> Result<bool> {
        self.write(|db| {
            let saved = one(
                db,
                &format!(
                    "SELECT st.session_soul_id, ts.ctx FROM session_turn_state ts
                JOIN session_turn_soul q ON q.id=ts.session_turn_soul_id
                JOIN session_state st ON st.id=q.session_state_id
                WHERE ts.id=({LATEST_TURN}) AND ts.id=?2 AND ts.status='running'"
                ),
                params![turn, state],
                |r| Ok((r.get::<_, String>(0)?, blob_json(r, "ctx")?)),
            )?;
            let Some((sid, saved)) = saved else {
                return Ok(false);
            };
            let saved = match saved {
                Some(value) => value,
                None => context_cache::latest(db, &sid)?.unwrap_or(Value::Null),
            };
            let mut merged = match saved {
                Value::Object(map) => map,
                _ => serde_json::Map::new(),
            };
            for (key, value) in &fields {
                if value.is_null() {
                    merged.shift_remove(key);
                } else {
                    merged.insert(key.clone(), value.clone());
                }
            }
            let blob = payload::pack_string_keys(&Value::Object(merged))?;
            Ok(db.execute(
                "UPDATE session_turn_state SET ctx=?2 WHERE id=?1",
                params![state, blob],
            )? != 0)
        })
    }

    pub fn turn_checkpoint_ctx(&self, turn: &str, state: &str, ctx: &Value) -> Result<bool> {
        self.write(|db| {
            let saved=one(db,&format!("SELECT ctx FROM session_turn_state WHERE id=({LATEST_TURN}) AND id=?2 AND status='running'"),params![turn,state],|r|blob_json(r,"ctx"))?;
            if !matches!(saved,Some(ref old) if fold_revision(ctx)>old.as_ref().map_or(0,fold_revision)) {return Ok(false);}
            let blob=payload::pack_string_keys(ctx)?;
            Ok(db.execute("UPDATE session_turn_state SET ctx=?2 WHERE id=?1",params![state,blob])?!=0)
        })
    }

    pub fn session_latest_ctx(&self, id: &str) -> Result<Option<Value>> {
        self.writer_snapshot(|db| context_cache::latest(db, id))
    }

    pub fn session_ctx_history(&self, id: &str) -> Result<Vec<(i64, Value)>> {
        self.read(|db| Ok(rows(db,&format!("{CHAIN} SELECT q.position,ts.ctx FROM chain c CROSS JOIN session_turn_soul q ON q.session_state_id=c.id
            {TURN_JOIN} WHERE ts.ctx IS NOT NULL {ORDER}"),[id],|r|Ok((r.get(0)?,blob_json(r,"ctx")?)))?.into_iter().filter_map(|(pos,ctx)|ctx.map(|ctx|(pos,ctx))).collect()))
    }
}

#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub struct LatestChildTurn {
    pub total: i64,
    pub turn: Option<ChildTurn>,
}
#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub struct ChildTurn {
    pub id: String,
    pub created_at: i64,
    pub status: TurnStatus,
    pub content: Value,
    pub duration_ms: i64,
    pub provider: Option<String>,
    pub model: Option<String>,
}
impl SqliteStore {
    pub fn latest_child_turn(&self, sid: &str) -> Result<LatestChildTurn> {
        self.read(|db|{
            let sql=format!("{CHAIN}, eligible AS (SELECT q.id,q.created_at,c.depth,q.position FROM chain c CROSS JOIN session_turn_soul q ON q.session_state_id=c.id WHERE EXISTS(SELECT 1 FROM session_turn_state s WHERE s.session_turn_soul_id=q.id)), latest AS (SELECT * FROM eligible ORDER BY depth,position DESC,created_at DESC LIMIT 1) SELECT (SELECT count(*) FROM eligible) total,q.id,q.created_at,ts.status,ts.content_json,ts.duration_ms,ts.llm_root_provider,ts.llm_root_model FROM (SELECT 1) LEFT JOIN latest q ON TRUE LEFT JOIN session_turn_state ts ON ts.id=(SELECT id FROM session_turn_state WHERE session_turn_soul_id=q.id ORDER BY version DESC LIMIT 1)");
            Ok(db.query_row(&sql,[sid],|r|{
                let turn=if let Some(id)=r.get::<_,Option<String>>(1)? {
                    let text=crate::blob_text(r,"content_json")?;
                    let content=text.map(|s|serde_json::from_str(&s).map_err(|e|crate::column_error(r,"content_json",e))).transpose()?.unwrap_or_else(||Value::Array(Vec::new()));
                    Some(ChildTurn{id,created_at:r.get(2)?,status:TurnStatus::read(r,"status")?,content,duration_ms:r.get::<_,Option<i64>>(5)?.unwrap_or_default(),provider:r.get(6)?,model:r.get(7)?})
                }else{None};
                Ok(LatestChildTurn{total:r.get(0)?,turn})
            })?)
        })
    }
}

#[cfg(test)]
mod prompt_queries {
    use super::*;
    use rusqlite::StatementStatus::VmStep;

    #[test]
    fn prompt_tip_reads_do_not_scan_settled_history() {
        let store = SqliteStore::memory().unwrap();
        let workspace = store
            .workspace_insert(&crate::NewWorkspace {
                root: "/workspace".into(),
                repo_id: "repo".into(),
                ..Default::default()
            })
            .unwrap();
        let sid = store
            .session_create(&crate::NewSession {
                workspace_id: workspace.id,
                ..Default::default()
            })
            .unwrap();
        let measure = || {
            store
                .read(|db| {
                    let mut counts = Vec::new();
                    for sql in [
                        format!("{CHAIN}, {CONTEXT_TAIL} {TURN_JOIN}"),
                        format!("{CHAIN}, {LATEST_CONTEXT}"),
                    ] {
                        let mut stmt = db.prepare(&sql)?;
                        stmt.query_row([&sid], |_| Ok(()))?;
                        counts.push(stmt.get_status(VmStep));
                    }
                    Ok(counts)
                })
                .unwrap()
        };
        let mut early = vec![];
        for n in 1..=500 {
            let tid = store
                .turn_create(&NewTurn {
                    session_id: sid.clone(),
                    ..Default::default()
                })
                .unwrap();
            store
                .turn_finish(
                    &tid,
                    &FinishTurn {
                        status: Some(TurnStatus::Done),
                        ctx: Some(serde_json::json!({"value":n})),
                        ..Default::default()
                    },
                )
                .unwrap();
            if n == 10 {
                early = measure();
            }
        }
        assert_eq!(
            store.session_context_tail(&sid).unwrap().unwrap().position,
            500
        );
        assert_eq!(
            store.session_latest_ctx(&sid).unwrap().unwrap()["value"],
            500
        );
        assert_eq!(early, measure());
    }

    #[test]
    fn idle_check_skips_settled_turns_and_older_running_attempts() {
        let store = SqliteStore::memory().unwrap();
        store.write(|db| {
            db.execute_batch(
                "INSERT INTO session_soul(id,created_at) VALUES('session',0);
                INSERT INTO workspace(id,repo_id,root,created_at) VALUES('work','repo','/',0);
                INSERT INTO session_state(id,session_soul_id,workspace_id,version,created_at)
                VALUES('branch','session','work',0,0);
                INSERT INTO session_turn_soul(id,session_state_id,position,created_at)
                VALUES('retried','branch',1,0);
                INSERT INTO session_turn_state(id,session_turn_soul_id,version,status,created_at)
                VALUES('older','retried',0,'running',0),('current','retried',1,'done',0);",
            )?;
            let vm_steps = |db: &Connection| -> Result<i32> {
                let mut stmt = db.prepare(ACTIVE_TURN)?;
                assert!(!stmt.exists(["session"])?);
                Ok(stmt.get_status(VmStep))
            };
            let before = vm_steps(db)?;
            db.execute_batch(
                "WITH RECURSIVE n(i) AS (SELECT 2 UNION ALL SELECT i+1 FROM n WHERE i<600)
                INSERT INTO session_turn_soul(id,session_state_id,position,created_at)
                SELECT 'turn-'||i,'branch',i,0 FROM n;
                INSERT INTO session_turn_state(id,session_turn_soul_id,version,status,created_at)
                SELECT 'settled-'||position,id,0,'done',0 FROM session_turn_soul WHERE position>=2;",
            )?;
            assert_eq!(before, vm_steps(db)?);
            require_idle(db, "session")?;
            db.execute("UPDATE session_turn_state SET status='running' WHERE id='current'", [])?;
            assert!(matches!(require_idle(db, "session"), Err(Error::Invalid("turn-already-running"))));
            Ok(())
        }).unwrap();
    }
}
