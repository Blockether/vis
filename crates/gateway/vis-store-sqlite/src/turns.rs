pub(crate) use crate::sql::CHAIN;
use crate::sql::{self, ORDER, TURN_JOIN};
use crate::types::*;
use crate::{
    Error, Result, SqliteStore, json_col, new_id, now_ms, one, payload, rows,
    sessions::latest_state,
};
use rusqlite::{Connection, Row, params};
use serde_json::Value;
use std::collections::BTreeMap;
use vis_contract::{
    content::Block,
    gateway::{RequestKind, StepStatus, TurnCouncil, TurnCouncilEntry},
    nullable::Nullable,
};

mod events;
mod facts;
mod sources;
#[cfg(test)]
mod summary_tests;
pub(crate) use facts::pressure_stale;

fn fold_head(db: &Connection, sid: &str) -> Result<FoldHead> {
    Ok((facts::revision(db, sid)?, events::latest(db, sid)?.0))
}

/// Keep the longest prefix of new that occurs in order in old.
pub(crate) fn fold_diff(old: &[Value], new: &[Value]) -> (Vec<usize>, Vec<Value>) {
    let mut removed = Vec::new();
    let mut added = new.iter().peekable();
    for (index, value) in old.iter().enumerate() {
        if added.next_if_eq(&value).is_none() {
            removed.push(index);
        }
    }
    (removed, added.cloned().collect())
}

pub(crate) const LATEST_TURN: &str =
    "SELECT id FROM session_turn_state WHERE session_turn_soul_id=?1 ORDER BY version DESC LIMIT 1";

const FULL: &str = concat!("q.*,", crate::messages::request!(), " user_request,
    (SELECT display_content FROM session_message WHERE turn_id=q.id AND position=1) display_request,ts.status,ts.iteration_count,ts.duration_ms,ts.input_tokens,ts.input_regular_tokens,ts.input_cache_write_tokens,
    ts.input_cache_read_tokens,ts.output_tokens,ts.output_reasoning_tokens,ts.total_cost_usd,ts.content_json,ts.error,ts.llm_root_provider,
    ts.llm_root_model,ts.prior_outcome");

pub(crate) fn latest_turn(db: &Connection, id: &str) -> Result<Option<TurnStateId>> {
    one(db, LATEST_TURN, [id], |r| {
        Ok(TurnStateId::new(r.get::<_, String>(0)?))
    })
}

/// The latest attempt of a turn.
pub(crate) struct LatestRun {
    pub state: TurnStateId,
    is_running: bool,
    /// The session of the turn. No other session reads its turns: a fork has a copy.
    pub owner: String,
}

impl LatestRun {
    /// Whether `expected` still runs. Without it, any attempt is good.
    pub fn accepts(&self, expected: Option<&TurnStateId>) -> bool {
        expected.is_none_or(|state| *state == self.state && self.is_running)
    }
}

pub(crate) fn latest_run(db: &Connection, turn: &str) -> Result<Option<LatestRun>> {
    one(
        db,
        &format!(
            "SELECT ts.id,ts.status='running',st.session_soul_id
             FROM session_turn_state ts JOIN session_turn_soul q ON q.id=ts.session_turn_soul_id
             JOIN session_state st ON st.id=q.session_state_id WHERE ts.id=({LATEST_TURN})"
        ),
        [turn],
        |r| {
            Ok(LatestRun {
                state: TurnStateId::new(r.get::<_, String>(0)?),
                is_running: r.get(1)?,
                owner: r.get(2)?,
            })
        },
    )
}

fn meta(r: &Row<'_>) -> rusqlite::Result<TurnMeta> {
    Ok(TurnMeta {
        id: r.get("id")?,
        position: r.get("position")?,
        status: crate::turn_status(r, "status")?,
        created_at: r.get("created_at")?,
        request_kind: request_kind(r)?,
    })
}

fn turns_meta_on(db: &Connection, ids: &[String]) -> Result<BTreeMap<String, Vec<TurnMeta>>> {
    let wanted = serde_json::to_string(ids)?;
    let mut found = BTreeMap::<String, Vec<TurnMeta>>::new();
    for (id, turn) in rows(db, sql::TURN_METAS, [wanted], |r| {
        Ok((r.get::<_, String>("sid")?, meta(r)?))
    })? {
        found.entry(id).or_default().push(turn);
    }
    Ok(found)
}

fn turn_summaries_on(db: &Connection, ids: &[String]) -> Result<BTreeMap<String, TurnSummary>> {
    let wanted = serde_json::to_string(ids)?;
    let mut found = rows(db, sql::TURN_SUMMARIES, [wanted], |r| {
        let summary = TurnSummary {
            turn_count: r.get("turn_count")?,
            answer_count: r.get("answer_count")?,
            last_status: crate::latest_turn_status(r, "status")?,
            newest_turn_at: r.get("newest_turn_at")?,
        };
        Ok((r.get("sid")?, summary))
    })?
    .into_iter()
    .collect::<BTreeMap<String, _>>();
    let rest: Vec<String> = ids
        .iter()
        .filter(|id| !found.contains_key(*id))
        .cloned()
        .collect();
    if !rest.is_empty() {
        let mut turns = turns_meta_on(db, &rest)?;
        for id in rest {
            let summary = summary(&turns.remove(&id).unwrap_or_default());
            found.insert(id, summary);
        }
    }
    Ok(found)
}

/// Count turns in the order of the transcript.
fn summary(turns: &[TurnMeta]) -> TurnSummary {
    let mut total = TurnSummary::default();
    for turn in turns {
        total.turn_count = total.turn_count.saturating_add(1);
        total.newest_turn_at = total.newest_turn_at.max(Some(turn.created_at));
        if turn.request_kind == RequestKind::User {
            total.last_status = Some(turn.status);
            let answers = i64::from(turn.status != TurnStatus::Running);
            total.answer_count = total.answer_count.saturating_add(answers);
        }
    }
    total
}

fn request_kind(r: &Row<'_>) -> rusqlite::Result<RequestKind> {
    let kind: String = r.get("request_kind")?;
    Ok(if kind == RequestKind::User.wire() {
        RequestKind::User
    } else {
        RequestKind::Council
    })
}

/// The stored answer of a turn. `None` when it stored none. An older gateway saved the text of
/// an ended goal without an ID.
fn answer(r: &Row<'_>) -> rusqlite::Result<Option<Vec<Block>>> {
    let text = crate::blob_text(r, "content_json")?;
    let content: Option<Value> = text
        .map(|text| serde_json::from_str(&text))
        .transpose()
        .map_err(|error| crate::column_error(r, "content_json", error))?;
    let mut blocks = content.and_then(Block::read_all);
    for block in blocks.iter_mut().flatten() {
        if let Block::Prose { id, .. } = block
            && id.is_empty()
        {
            *id = goal_note_id(r.get_ref("id")?.as_str()?);
        }
    }
    Ok(blocks)
}

fn prior_outcome(r: &Row<'_>) -> rusqlite::Result<Option<PriorOutcome>> {
    let text: Option<String> = r.get("prior_outcome")?;
    Ok(text.and_then(|text| text.parse().ok()))
}

fn turn_row(r: &Row<'_>) -> rusqlite::Result<Turn> {
    Ok(Turn {
        meta: meta(r)?,
        kind: "turn".into(),
        session_state_id: SessionStateId::new(r.get::<_, String>("session_state_id")?),
        user_request: crate::blob_text(r, "user_request")?,
        display_request: r.get("display_request")?,
        iteration_count: r.get("iteration_count")?,
        duration_ms: r.get("duration_ms")?,
        input_tokens: r.get("input_tokens")?,
        input_regular_tokens: r.get("input_regular_tokens")?,
        input_cache_write_tokens: r.get("input_cache_write_tokens")?,
        input_cache_read_tokens: r.get("input_cache_read_tokens")?,
        output_tokens: r.get("output_tokens")?,
        output_reasoning_tokens: r.get("output_reasoning_tokens")?,
        total_cost: r.get("total_cost_usd")?,
        content: answer(r)?.unwrap_or_default(),
        error: json_col(r, "error")?,
        council: None,
        provider: r.get("llm_root_provider")?,
        model: r.get("llm_root_model")?,
        prior_outcome: prior_outcome(r)?,
    })
}

fn council(db: &Connection, turn: &mut Turn) -> Result<()> {
    if turn.meta.request_kind == RequestKind::User {
        return Ok(());
    }
    turn.council = read_council(db, &turn.meta.id)?;
    Ok(())
}

pub(crate) fn read_council(db: &Connection, id: &str) -> Result<Option<TurnCouncil>> {
    let mut entries=rows(db,"SELECT e.id,coalesce(e.thread_id,e.id),e.content,e.title,e.author_sid,e.source,e.reply_required,
        (SELECT st.title FROM session_state st WHERE st.session_soul_id=e.author_sid ORDER BY st.version DESC LIMIT 1) FROM
        session_message q JOIN council_entry e ON e.id=q.council_entry_id WHERE q.turn_id=?1 ORDER BY q.position",[id],council_entry)?;
    let Some(first) = entries.first().cloned() else {
        return Ok(None);
    };
    Ok(Some(TurnCouncil {
        entry_id: first.entry_id,
        thread_id: first.thread_id,
        author_session_id: first.author_session_id,
        author_title: first.author_title,
        source: first.source,
        title: first.title,
        content: first.content,
        reply_required: first.reply_required,
        note: first.note,
        entries: (entries.len() > 1).then(|| std::mem::take(&mut entries)),
    }))
}

fn council_entry(r: &Row<'_>) -> rusqlite::Result<TurnCouncilEntry> {
    Ok(TurnCouncilEntry {
        author: None,
        entry_id: r.get(0)?,
        thread_id: r.get(1)?,
        content: r.get(2)?,
        title: Nullable::from(r.get::<_, Option<String>>(3)?),
        author_session_id: r.get::<_, String>(4)?.into(),
        source: r.get(5)?,
        reply_required: r.get(6)?,
        author_title: r.get(7)?,
        note: None,
    })
}

fn full_turns(db: &Connection, sql: &str, params: impl rusqlite::Params) -> Result<Vec<Turn>> {
    let mut turns = rows(db, sql, params, turn_row)?;
    for turn in &mut turns {
        council(db, turn)?;
    }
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
        return Err(Error::Conflict(Conflict::TurnRunning));
    }
    Ok(())
}

pub(crate) fn create_on(db: &Connection, input: &NewTurn, now: i64) -> Result<String> {
    create_with_owner(db, input, now).map(|(id, _)| id)
}

fn create_with_owner<'a>(
    db: &Connection,
    input: &'a NewTurn,
    now: i64,
) -> Result<(String, Option<&'a str>)> {
    let id = input.id.clone().map_or_else(|| new_id(db), Ok)?;
    let parent = latest_state(db, &input.session_id)?.ok_or(Error::Invalid("session-not-found"))?;
    let state = new_id(db)?;
    crate::execute_cached(db, "INSERT INTO session_turn_soul(id,session_state_id,position,request_kind,created_at)
        VALUES (?1,?2,(SELECT coalesce(max(position)+1,1) FROM session_turn_soul WHERE session_state_id=?2),?3,?4)",
        params![id,parent.as_str(),input.request_kind.wire(),now])?;
    crate::messages::start(db, &id, input, now)?;
    crate::execute_cached(
        db,
        "INSERT INTO session_turn_state(id,session_turn_soul_id,version,status,created_at) VALUES(?1,?2,0,?3,?4)",
        params![
            state.as_str(),
            id,
            input.status.unwrap_or(TurnStatus::Running).as_str(),
            now
        ],
    )?;
    // A caller-supplied ID can consume a queue row from another session.
    let owner = if input.id.is_some()
        && let Some(queued) = one(
            db,
            "DELETE FROM gateway_pending_turn WHERE turn_id=?1 AND kind='queued' RETURNING session_id",
            [&id],
            |r| r.get::<_, String>(0),
        )?
        && queued != input.session_id
    {
        None
    } else {
        Some(input.session_id.as_str())
    };
    crate::attachments::insert_batch(db, &id, None, &input.attachments, now)?;
    Ok((id, owner))
}

impl SqliteStore {
    fn write_fact<T: Default>(
        &self,
        turn: &str,
        state: &TurnStateId,
        mut save: impl FnMut(&Connection, &str) -> Result<T>,
    ) -> vis_store::Result<T> {
        self.write_scoped(|db| {
            let Some(sid) = facts::active_session(db, turn, state)? else {
                return Ok((T::default(), None));
            };
            Ok((save(db, &sid)?, Some(sid.into())))
        })
    }

    pub fn turn_retry(
        &self,
        id: &str,
        status: Option<TurnStatus>,
        provider: Option<&str>,
        model: Option<&str>,
    ) -> vis_store::Result<Option<TurnStateId>> {
        self.write(|db| {
            let Some(parent)=latest_turn(db,id)? else{return Ok(None)};
            let state=TurnStateId::new(new_id(db)?);
            db.execute("INSERT INTO session_turn_state(id,session_turn_soul_id,version,forked_from_session_turn_state_id,status,llm_root_provider,llm_root_model,created_at)
                SELECT ?1,session_turn_soul_id,version+1,id,?2,?3,?4,?5 FROM session_turn_state WHERE id=?6",
                params![state.as_str(),status.unwrap_or(TurnStatus::Running).as_str(),provider,model,now_ms(),parent.as_str()])?;
            Ok(Some(state))
        })
    }

    fn finish_turn(
        &self,
        id: &str,
        expected: Option<&TurnStateId>,
        finish: &FinishTurn,
    ) -> vis_store::Result<bool> {
        self.finish_turn_with(id, expected, finish, &mut |_| Ok(()))
    }

    fn finish_turn_with(
        &self,
        id: &str,
        expected: Option<&TurnStateId>,
        finish: &FinishTurn,
        after: &mut dyn FnMut(&Connection) -> Result<()>,
    ) -> vis_store::Result<bool> {
        let content = finish.content.as_ref().map(payload::pack).transpose()?;
        let error = finish.error.as_ref().map(payload::pack).transpose()?;
        let t = finish.tokens.clone().unwrap_or_default();
        let cost = finish.cost.as_ref();
        self.write_scoped(|db| {
            let Some(LatestRun { state, owner, .. })=latest_run(db,id)? else{return Ok((false,None))};
            if expected.is_some_and(|expected| *expected != state) {return Ok((false,None));}
            let updated=crate::execute_cached(db, "UPDATE session_turn_state SET status=?2,iteration_count=coalesce(?3,iteration_count),duration_ms=coalesce(?4,duration_ms),
                input_tokens=CASE WHEN ?5 THEN ?6 ELSE input_tokens END,input_regular_tokens=CASE WHEN ?5 THEN ?7 ELSE input_regular_tokens END,
                input_cache_write_tokens=CASE WHEN ?5 THEN ?8 ELSE input_cache_write_tokens END,input_cache_read_tokens=CASE WHEN ?5 THEN ?9 ELSE input_cache_read_tokens END,
                output_tokens=CASE WHEN ?5 THEN ?10 ELSE output_tokens END,output_reasoning_tokens=CASE WHEN ?5 THEN ?11 ELSE output_reasoning_tokens END,
                total_cost_usd=coalesce(?12,total_cost_usd),llm_root_provider=coalesce(?13,llm_root_provider),llm_root_model=coalesce(?14,llm_root_model),
                llm_root_account=coalesce(?18,llm_root_account),
                content_json=coalesce(?15,content_json),error=coalesce(?16,error),prior_outcome=coalesce(?17,prior_outcome)
                WHERE id=?1 AND status='running'",params![state.as_str(),finish.status.unwrap_or_default().as_str(),finish.iteration_count,finish.duration_ms,finish.tokens.is_some(),t.input.unwrap_or_default(),t.regular(),t.cache_created.unwrap_or_default(),t.cached.unwrap_or_default(),t.output.unwrap_or_default(),t.reasoning.unwrap_or_default(),cost.map(|c|c.total_cost.unwrap_or_default()),cost.and_then(|c|c.provider.as_ref()),cost.and_then(|c|c.model.as_ref()),content,error,finish.prior_outcome.map(PriorOutcome::as_str),cost.and_then(|c|c.account.as_ref())])?!=0;
            if updated {
                // Cancellation can drop ASR before the last file. No transcript will follow.
                crate::execute_cached(db, "INSERT OR IGNORE INTO session_attachment_meta(attachment_id,key,value)
                    SELECT id,'transcription',json_object('status','unavailable') FROM session_attachment WHERE session_turn_soul_id=?1
                    AND session_turn_iteration_id IS NULL AND media_type GLOB 'audio/*'", [id])?;
                // A run can end without the step that it closes: nothing stays open.
                let status = match finish.status.unwrap_or_default() {
                    TurnStatus::Error => StepStatus::Failed,
                    TurnStatus::Interrupted if finish.prior_outcome == Some(PriorOutcome::Cancelled) => StepStatus::Cancelled,
                    TurnStatus::Done => StepStatus::Done,
                    TurnStatus::Running | TurnStatus::Interrupted => StepStatus::Interrupted,
                };
                crate::steps::close(db, status, &state)?;
                after(db)?;
            }
            Ok((updated, Some(owner.into())))
        })
    }
}

impl SqliteStore {
    pub fn session_transcript(&self, id: &str) -> vis_store::Result<Vec<TranscriptRow>> {
        self.read(|db| {
            let turns=full_turns(db,&format!("{CHAIN} SELECT {FULL} FROM chain c CROSS JOIN session_turn_soul q ON q.session_state_id=c.id {TURN_JOIN} {ORDER}"),[id])?;
            let ids=turns.iter().map(|t|t.meta.id.clone()).collect::<Vec<_>>();
            let mut steps=crate::iterations::turns_iterations_on(db,&ids,IterationReadOptions{request_health:false},None)?;
            Ok(turns.into_iter().map(|turn| {
                let iterations=steps.remove(&turn.meta.id).unwrap_or_default();
                TranscriptRow {turn,iterations}
            }).collect())
        })
    }
}

pub(crate) const HISTORY_FIELDS: &str = concat!("q.id,q.created_at,ts.status,", crate::messages::request!(), " user_request,q.request_kind,ts.content_json,
    (SELECT council_entry_id FROM session_message WHERE turn_id=q.id AND position=1) council_entry_id,
    (SELECT author_session_id FROM session_message WHERE turn_id=q.id AND position=1) council_author,
    ", crate::messages::request!(), " LIKE '/%' AND EXISTS(SELECT 1 FROM session_turn_iteration i WHERE i.session_turn_state_id=ts.id
        AND i.llm_actual_provider IS NULL AND i.code LIKE '/%') is_local_command,
    (SELECT count(*) FROM session_turn_iteration WHERE session_turn_state_id=ts.id) iteration_count");

pub(crate) fn history_sql() -> String {
    format!(
        "{CHAIN} SELECT {HISTORY_FIELDS} FROM chain c
        CROSS JOIN session_turn_soul q ON q.session_state_id=c.id {TURN_JOIN} {ORDER}"
    )
}

pub(crate) fn turn_history_on(db: &Connection, id: &str) -> Result<Vec<TurnHistory>> {
    let mut result = rows(db, &history_sql(), [id], read_history)?;
    for (i, row) in result.iter_mut().enumerate() {
        row.turn_pos = i;
    }
    Ok(result)
}

pub(crate) fn read_history(r: &Row<'_>) -> rusqlite::Result<TurnHistory> {
    Ok(TurnHistory {
        request_kind: request_kind(r)?,
        council: r
            .get::<_, Option<i64>>("council_entry_id")?
            .map(|id| {
                let author: Option<String> = r.get("council_author")?;
                Ok::<_, rusqlite::Error>((id, author.unwrap_or_default()))
            })
            .transpose()?,
        is_local_command: r.get("is_local_command")?,
        turn_pos: 0,
        session_turn_id: r.get("id")?,
        created_at: r.get("created_at")?,
        user_request: crate::blob_text(r, "user_request")?,
        status: crate::turn_status(r, "status")?,
        iteration_count: r.get("iteration_count")?,
        content: answer(r)?.filter(|blocks| !blocks.is_empty()),
    })
}

fn read_window(row: &Row<'_>) -> rusqlite::Result<(i64, i64, Option<String>)> {
    Ok((row.get(0)?, row.get(1)?, row.get(2)?))
}

/// The newest turn with a run, from the nearest state of the chain that has one.
macro_rules! tail {
    () => {
        "tails AS (
    SELECT depth,(SELECT q.id FROM session_turn_soul q WHERE q.session_state_id=c.id
      AND EXISTS(SELECT 1 FROM session_turn_state WHERE session_turn_soul_id=q.id)
      ORDER BY q.position DESC LIMIT 1) AS id FROM chain c
    ), tail AS (SELECT id FROM tails WHERE id IS NOT NULL ORDER BY depth LIMIT 1)"
    };
}
const CONTEXT_TAIL: &str = concat!(
    tail!(),
    " SELECT q.position,ts.llm_root_provider,ts.llm_root_model,
        coalesce((SELECT max(position) FROM session_turn_iteration WHERE session_turn_state_id=ts.id),1)
    FROM tail JOIN session_turn_soul q ON q.id=tail.id"
);
/// The route of the newest turn, when it started after the last model choice.
const ROUTE_TAIL: &str = concat!(
    tail!(),
    " SELECT ts.llm_root_provider,ts.llm_root_account,ts.llm_root_model
    FROM tail JOIN session_turn_soul q ON q.id=tail.id"
);

impl SqliteStore {
    pub fn latest_child_turn(&self, sid: &str) -> vis_store::Result<LatestChildTurn> {
        self.read(|db|{
            let sql=format!("{CHAIN}, eligible AS (SELECT q.id,q.created_at,c.depth,q.position FROM chain c CROSS JOIN session_turn_soul q ON q.session_state_id=c.id WHERE EXISTS(SELECT 1 FROM session_turn_state s WHERE s.session_turn_soul_id=q.id)), latest AS (SELECT * FROM eligible ORDER BY depth,position DESC,created_at DESC LIMIT 1) SELECT (SELECT count(*) FROM eligible) total,q.id,q.created_at,ts.status,ts.content_json,ts.duration_ms,ts.llm_root_provider,ts.llm_root_model FROM (SELECT 1) LEFT JOIN latest q ON TRUE LEFT JOIN session_turn_state ts ON ts.id=(SELECT id FROM session_turn_state WHERE session_turn_soul_id=q.id ORDER BY version DESC LIMIT 1)");
            Ok(db.query_row(&sql,[sid],|r|{
                let turn=if let Some(id)=r.get::<_,Option<String>>(1)? {
                    let content=answer(r)?.unwrap_or_default();
                    Some(ChildTurn{id,created_at:r.get(2)?,status:crate::turn_status(r,"status")?,content,duration_ms:r.get::<_,Option<i64>>(5)?.unwrap_or_default(),provider:r.get(6)?,model:r.get(7)?})
                }else{None};
                Ok(LatestChildTurn{total:r.get(0)?,turn})
            })?)
        })
    }
}

impl TurnStore for SqliteStore {
    fn message_authors(
        &self,
        session: &str,
        turns: &[String],
    ) -> vis_store::Result<BTreeMap<String, MessageAuthors>> {
        if turns.is_empty() {
            return Ok(BTreeMap::new());
        }
        self.read(|db| {
            let sql = format!(
                "{CHAIN} SELECT m.turn_id,m.position,m.queued_turn_id,m.council_entry_id,
                    m.author_person_id,m.author_session_id
                FROM json_each(?2) ids JOIN session_turn_soul q ON q.id=ids.value
                JOIN chain c ON c.id=q.session_state_id JOIN session_message m ON m.turn_id=q.id"
            );
            let mut query = db.prepare_cached(&sql)?;
            let mut rows = query.query(params![session, serde_json::to_string(turns)?])?;
            let mut result = BTreeMap::<String, MessageAuthors>::new();
            while let Some(row) = rows.next()? {
                let authors = result.entry(row.get(0)?).or_default();
                let author = match (
                    row.get::<_, Option<String>>(4)?,
                    row.get::<_, Option<String>>(5)?,
                ) {
                    (Some(id), None) => MessageAuthors::member(session, &id),
                    (None, Some(id)) => MessageAuthors::agent(session, &id),
                    _ => vis_contract::gateway::MessageAuthor::Unknown,
                };
                if row.get::<_, i64>(1)? == 1 {
                    authors.initial = author.clone();
                }
                if let Some(entry) = row.get(3)? {
                    authors.council.insert(entry, author.clone());
                }
                if let Some(queued) = row.get(2)? {
                    authors.queued.insert(queued, author);
                }
            }
            Ok(result)
        })
    }

    fn model_history_slice(
        &self,
        sid: &str,
        current: &str,
        old: Option<&HistoryCursor>,
    ) -> vis_store::Result<HistorySlice> {
        SqliteStore::model_history_slice(self, sid, current, old)
    }

    fn turn_run_is_active(&self, turn: &str, state: &TurnStateId) -> vis_store::Result<bool> {
        self.read(|db| {
            Ok(one(db, &format!("SELECT 1 FROM session_turn_state WHERE id=({LATEST_TURN}) AND id=?2 AND status='running'"), params![turn, state.as_str()], |r|r.get::<_,i64>(0))?.is_some())
        })
    }

    fn turn_run_is_session_tip(
        &self,
        sid: &str,
        turn: &str,
        state: &TurnStateId,
    ) -> vis_store::Result<bool> {
        self.read(|db| Ok(facts::active_session(db, turn, state)?.as_deref() == Some(sid)))
    }

    fn turn_create(&self, input: &NewTurn) -> vis_store::Result<String> {
        self.write_scoped(|db| {
            let (id, owner) = create_with_owner(db, input, now_ms())?;
            Ok((id, owner.map(Into::into)))
        })
    }

    fn turn_finish(&self, id: &str, finish: &FinishTurn) -> vis_store::Result<bool> {
        self.finish_turn(id, None, finish)
    }

    fn turn_finish_run(
        &self,
        id: &str,
        state: &TurnStateId,
        finish: &FinishTurn,
    ) -> vis_store::Result<bool> {
        self.finish_turn(id, Some(state), finish)
    }

    /// Finish a turn run and, in the same transaction, remove its pending row
    /// and its replay aggregates. A failed removal does not undo the finish; it
    /// is returned as the second value.
    fn turn_finish_run_and_forget(
        &self,
        id: &str,
        state: &TurnStateId,
        finish: &FinishTurn,
        replay: &AggregateFilter,
    ) -> vis_store::Result<(bool, Option<vis_store::Error>)> {
        let (delete, values) = crate::aggregates::delete_sql(replay)?;
        let mut forgot = None;
        let written = self.finish_turn_with(id, Some(state), finish, &mut |db| {
            db.execute_batch("SAVEPOINT forget")?;
            let removed = db
                .execute("DELETE FROM gateway_pending_turn WHERE turn_id=?1", [id])
                .map_err(Error::from)
                .and_then(|_| {
                    crate::execute_cached(db, &delete, rusqlite::params_from_iter(&values))
                });
            match removed {
                Ok(_) => db.execute_batch("RELEASE forget")?,
                Err(error) => {
                    db.execute_batch("ROLLBACK TO forget; RELEASE forget")?;
                    forgot = Some(vis_store::Error::from(error));
                }
            }
            Ok(())
        })?;
        Ok((written, forgot))
    }

    fn turn_states(&self, id: &str) -> vis_store::Result<Vec<TurnState>> {
        self.read(|db| rows(db,"SELECT s.id,s.version,s.forked_from_session_turn_state_id,s.status,s.prior_outcome,s.llm_root_provider,s.llm_root_model,s.created_at,
            (SELECT count(*) FROM session_turn_iteration i WHERE i.session_turn_state_id=s.id) FROM session_turn_state s WHERE s.session_turn_soul_id=?1 ORDER BY s.version",[id],|r|Ok(TurnState {state_id:TurnStateId::new(r.get::<_,String>(0)?),version:r.get(1)?,forked_from_session_turn_state_id:r.get::<_,Option<String>>(2)?.map(TurnStateId::new),status:crate::turn_status(r,"status")?,prior_outcome:prior_outcome(r)?,provider:r.get(5)?,model:r.get(6)?,created_at:r.get(7)?,iteration_count:r.get(8)?})))
    }

    fn session_turns(&self, id: &str) -> vis_store::Result<Vec<Turn>> {
        self.read(|db| full_turns(db,&format!("{CHAIN} SELECT {FULL} FROM chain c CROSS JOIN session_turn_soul q ON q.session_state_id=c.id {TURN_JOIN} {ORDER}"),[id]))
    }

    fn session_turns_meta(&self, id: &str) -> vis_store::Result<Vec<TurnMeta>> {
        self.read(|db| rows(db, &sql::turn_meta(), [id], meta))
    }

    fn sessions_turns_meta(
        &self,
        ids: &[String],
    ) -> vis_store::Result<BTreeMap<String, Vec<TurnMeta>>> {
        self.read(|db| turns_meta_on(db, ids))
    }

    fn sessions_turn_summary(
        &self,
        ids: &[String],
    ) -> vis_store::Result<BTreeMap<String, TurnSummary>> {
        self.read(|db| turn_summaries_on(db, ids))
    }

    fn session_turn(&self, id: &str, turn: &str) -> vis_store::Result<Option<Turn>> {
        self.read(|db| {
            let mut row=one(db,&format!("{CHAIN} SELECT {FULL} FROM chain c JOIN session_turn_soul q ON q.session_state_id=c.id {TURN_JOIN} WHERE q.id=?2"),params![id,turn],turn_row)?;
            if let Some(turn)=&mut row{ council(db,turn)?; }
            Ok(row)
        })
    }

    fn session_read_turns(
        &self,
        id: &str,
        turns: &[String],
    ) -> vis_store::Result<BTreeMap<String, Turn>> {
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

    fn session_turn_window(
        &self,
        id: &str,
        limit: i64,
        offset: Option<i64>,
    ) -> vis_store::Result<TurnWindow> {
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

    fn turn_history(&self, id: &str) -> vis_store::Result<Vec<TurnHistory>> {
        self.read(|db| turn_history_on(db, id))
    }

    fn session_context_tail(&self, sid: &str) -> vis_store::Result<Option<ContextTail>> {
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

    fn session_pinned(&self, sid: &str) -> vis_store::Result<bool> {
        self.read(|db| {
            Ok(one(
                db,
                "SELECT 1 FROM session_soul WHERE id=?1 AND llm_pref_at IS NOT NULL
                    AND coalesce(llm_pref_model,'')<>''",
                [sid],
                |r| r.get::<_, i64>(0),
            )?
            .is_some())
        })
    }

    fn session_route(&self, sid: &str) -> vis_store::Result<Option<TurnRoute>> {
        self.read(|db| {
            let route = one(
                db,
                &format!(
                    "{CHAIN}, {ROUTE_TAIL} {TURN_JOIN}
                    WHERE q.created_at > coalesce((SELECT llm_pref_at FROM session_soul WHERE id=?1),0)"
                ),
                [sid],
                |r| Ok((r.get(0)?, r.get(1)?, r.get(2)?)),
            )?;
            Ok(route.and_then(|(provider, account, model): (Option<String>, _, Option<String>)| {
                Some(TurnRoute {
                    provider: provider?,
                    account,
                    model: model?,
                })
            }))
        })
    }

    fn context_revision(&self, sid: &str) -> vis_store::Result<Option<(u64, u64)>> {
        Ok(Some(self.session_revision(sid)?))
    }

    fn fold_snapshot(&self, sid: &str) -> vis_store::Result<(FoldHead, FoldFacts)> {
        self.read(|db| {
            let head = fold_head(db, sid)?;
            let facts = FoldFacts {
                revision: head.0,
                intents: Value::Array(events::replay(db, sid)?),
            };
            Ok((head, facts))
        })
    }

    fn fold_head(&self, sid: &str) -> vis_store::Result<FoldHead> {
        self.read(|db| fold_head(db, sid))
    }

    fn append_fold(
        &self,
        turn: &str,
        state: &TurnStateId,
        expected: FoldHead,
        removed: &[usize],
        intent: &Value,
    ) -> vis_store::Result<Option<FoldHead>> {
        self.write_fact(turn, state, |db, sid| {
            let (id, count) = events::latest(db, sid)?;
            if (facts::revision(db, sid)?, id) != expected {
                return Ok(None);
            }
            if !intent.is_object() {
                return Err(Error::Invalid("Fold intent must be an object."));
            }
            events::record(
                db,
                state,
                expected.0,
                count,
                removed,
                std::slice::from_ref(intent),
            )?;
            let revision = expected
                .0
                .checked_add(1)
                .ok_or(Error::Invalid("Fold revision overflow."))?;
            let event = u64::try_from(db.last_insert_rowid())
                .map_err(|_| Error::Invalid("Invalid fold event ID."))?;
            Ok(Some((revision, event)))
        })
    }

    fn save_folds(
        &self,
        turn: &str,
        state: &TurnStateId,
        prior_revision: u64,
        intents: &Value,
    ) -> vis_store::Result<bool> {
        self.write_fact(turn, state, |db, sid| {
            if facts::revision(db, sid)? != prior_revision {
                return Ok(false);
            }
            let new = intents
                .as_array()
                .ok_or(Error::Invalid("Fold intents must be an array."))?;
            let old = events::replay(db, sid)?;
            let (removed, added) = fold_diff(&old, new);
            events::record(db, state, prior_revision, old.len(), &removed, &added)
        })
    }

    fn session_pressure(&self, sid: &str) -> vis_store::Result<PressureFacts> {
        self.read(|db| facts::pressure(db, sid))
    }

    fn save_pressure(
        &self,
        turn: &str,
        state: &TurnStateId,
        measurement: &Value,
    ) -> vis_store::Result<bool> {
        self.write_fact(turn, state, |db, sid| {
            if measurement.get("projected_input_tokens").is_some() {
                return Err(Error::Invalid("A projection is not a measurement."));
            }
            let current = facts::pressure(db, sid)?;
            if !current.stale && current.measurement.as_ref() == Some(measurement) {
                return Ok(true);
            }
            crate::execute_cached(
                db,
                "UPDATE session_turn_state SET pressure_measurement=?2,pressure_stale=0 WHERE id=?1",
                params![state.as_str(), payload::pack(measurement)?],
            )?;
            Ok(true)
        })
    }

    fn session_reinspections(
        &self,
        sid: &str,
    ) -> vis_store::Result<serde_json::Map<String, Value>> {
        self.read(|db| facts::reinspections(db, sid))
    }

    fn save_reinspection(
        &self,
        turn: &str,
        state: &TurnStateId,
        attachment: &str,
        iteration: u64,
    ) -> vis_store::Result<bool> {
        self.write_fact(turn, state, |db, _| {
            let mut shown = facts::local_reinspections(db, state)?;
            let old = shown.get(attachment);
            if old.and_then(|scope| facts::owned_iteration(scope, turn, state)) == Some(iteration) {
                return Ok(true);
            }
            let mut scope = serde_json::Map::new();
            scope.insert("turn_id".into(), turn.into());
            scope.insert("state_id".into(), state.as_str().into());
            scope.insert("iteration".into(), iteration.into());
            if let Some(old) = old
                && let facts::Show::Done(previous) = facts::resolve_show(db, old, turn, state)?
            {
                scope.insert(
                    "previous".into(),
                    serde_json::json!({
                        "turn_id":turn,"state_id":state,"iteration":previous
                    }),
                );
            }
            shown.insert(attachment.into(), Value::Object(scope));
            crate::execute_cached(
                db,
                "UPDATE session_turn_state SET image_reinspections=?2 WHERE id=?1",
                params![state.as_str(), payload::pack(&Value::Object(shown))?],
            )?;
            Ok(true)
        })
    }
}

#[cfg(test)]
mod prompt_queries {
    use super::*;
    use rusqlite::StatementStatus::VmStep;

    #[test]
    fn consuming_another_sessions_queue_row_clears_the_single_owner() {
        let store = SqliteStore::memory().unwrap();
        let session = || {
            store
                .session_create(&NewSession {
                    root: "/work".into(),
                    ..Default::default()
                })
                .unwrap()
        };
        let sid = session();
        let other = session();
        store.write(|db| {
            for (id, queued, expected) in [
                ("local", &sid, Some(sid.as_str())),
                ("foreign", &other, None),
            ] {
                db.execute(
                    "INSERT INTO gateway_pending_turn(turn_id,session_id,kind,position,payload,updated_at)
                     VALUES(?1,?2,'queued',0,'{}',0)",
                    params![id, queued],
                )?;
                let input = NewTurn {
                    id: Some(id.into()),
                    session_id: sid.clone(),
                    ..Default::default()
                };
                assert_eq!(create_with_owner(db, &input, 0)?.1, expected);
            }
            Ok(())
        }).unwrap();
    }

    #[test]
    fn prompt_tip_reads_do_not_scan_settled_history() {
        let store = SqliteStore::memory().unwrap();
        let sid = store
            .session_create(&crate::NewSession {
                root: "/work".into(),
                ..Default::default()
            })
            .unwrap();
        let measure = || {
            store
                .read(|db| {
                    let mut counts = Vec::new();
                    for sql in [
                        format!("{CHAIN}, {CONTEXT_TAIL} {TURN_JOIN}"),
                        facts::latest_sql("pressure_measurement"),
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
            let state = store.turn_states(&tid).unwrap()[0].state_id.clone();
            assert!(
                store
                    .save_pressure(&tid, &state, &serde_json::json!({"value":n}))
                    .unwrap()
            );
            store
                .turn_finish(
                    &tid,
                    &FinishTurn {
                        status: Some(TurnStatus::Done),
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
            store.session_pressure(&sid).unwrap().measurement.unwrap()["value"],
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
                INSERT INTO session_root(id,root,created_at) VALUES('work','/',0);
                INSERT INTO session_state(id,session_soul_id,root_id,version,created_at)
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
            assert!(matches!(require_idle(db, "session"), Err(Error::Conflict(vis_store::Conflict::TurnRunning))));
            Ok(())
        }).unwrap();
    }
}
