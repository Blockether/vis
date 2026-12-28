use crate::columns::{Cells, Columns, Select, columns, select, text};
pub(crate) use crate::sql::CHAIN;
use crate::sql::{ORDER, TURN_JOIN};
use crate::types::*;
use crate::{
    Error, Result, SqliteStore, latest_turn_status, messages::REQUEST, new_id, now_ms, one,
    payload, rows, sessions::latest_state, turn_status,
};
use rusqlite::{Connection, Row, params};
use serde_json::Value;
use std::collections::BTreeMap;
use vis_contract::{
    content::Block,
    context::Utilization,
    foreign,
    nullable::Nullable,
    steps::StepStatus,
    turns::{RequestKind, TurnCouncil, TurnCouncilEntry},
};

mod events;
mod facts;
mod sources;
#[cfg(test)]
mod summary_tests;
pub(crate) use facts::{Shown, pressure_stale};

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

pub(crate) fn latest_turn(db: &Connection, id: &str) -> Result<Option<TurnStateId>> {
    one(db, LATEST_TURN, [id], |r| Cells::new(r).id())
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

const RUN: Columns<LatestRun> = columns!(LatestRun {
    state: "ts.id" => Cells::id,
    is_running: "ts.status='running'",
    owner: "st.session_soul_id",
});
const LATEST_RUN: Select<LatestRun> = select!(
    RUN,
    "FROM session_turn_state ts JOIN session_turn_soul q ON q.id=ts.session_turn_soul_id
     JOIN session_state st ON st.id=q.session_state_id WHERE ts.id=(",
    LATEST_TURN,
    ")"
);

pub(crate) fn latest_run(db: &Connection, turn: &str) -> Result<Option<LatestRun>> {
    LATEST_RUN.one(db, [turn])
}

const META: Columns<TurnMeta> = columns!(TurnMeta {
    id: "q.id",
    position: "q.position",
    status: "ts.status" => turn_status,
    created_at: "q.created_at",
    request_kind: "q.request_kind" => request_kind,
});
/// Each turn of the branch in chain `c`. `CROSS JOIN` reads the turns of these states only.
const BRANCH: &str = "FROM chain c CROSS JOIN session_turn_soul q ON q.session_state_id=c.id ";
pub(crate) const METAS: Select<TurnMeta> = select!(CHAIN => META, BRANCH, TURN_JOIN, " ", ORDER);

const META_OF_SESSION: Columns<(String, TurnMeta)> = columns!(("c.sid", META.list => META.read));
/// `METAS` of each session in a JSON array.
const METAS_OF_SESSIONS: Select<(String, TurnMeta)> = select!(
    "WITH RECURSIVE chain(sid,id,parent_state_id,depth) AS (
        SELECT w.value,s.id,s.parent_state_id,0 FROM json_each(?1) w CROSS JOIN session_state s
            ON s.id=(SELECT id FROM session_state WHERE session_soul_id=w.value ORDER BY version DESC LIMIT 1)
        UNION ALL SELECT c.sid,s.id,s.parent_state_id,c.depth+1
            FROM chain c CROSS JOIN session_state s ON s.id=c.parent_state_id)"
        => META_OF_SESSION,
    BRANCH,
    TURN_JOIN,
    " ",
    ORDER
);

fn turns_meta_on(db: &Connection, ids: &[String]) -> Result<BTreeMap<String, Vec<TurnMeta>>> {
    let wanted = serde_json::to_string(ids)?;
    let mut found = BTreeMap::<String, Vec<TurnMeta>>::new();
    for (id, turn) in METAS_OF_SESSIONS.all(db, [wanted])? {
        found.entry(id).or_default().push(turn);
    }
    Ok(found)
}

const SUMMARY: Columns<TurnSummary> = columns!(TurnSummary {
    turn_count: "coalesce(t.turn_count,0)",
    answer_count: "coalesce(t.answer_count,0)",
    last_status: "(SELECT (SELECT status FROM session_turn_state WHERE session_turn_soul_id=q.id ORDER BY version DESC LIMIT 1)
        FROM session_turn_soul q WHERE q.session_state_id=x.id AND q.request_kind='user' ORDER BY q.position DESC LIMIT 1)"
        => latest_turn_status,
    newest_turn_at: "(SELECT max(created_at) FROM session_turn_soul WHERE session_state_id=x.id)",
});
const SUMMARY_OF_SESSION: Columns<(String, TurnSummary)> =
    columns!(("w.value", SUMMARY.list => SUMMARY.read));
/// The summary of each session in a JSON array. A session with one state has the counts of
/// its statistics row, so its turns stay unread. The other sessions have no row here: the
/// statistics count all branches, and an imported turn can be without a state.
pub(crate) const SUMMARIES: Select<(String, TurnSummary)> = select!(
    SUMMARY_OF_SESSION,
    "FROM json_each(?1) w CROSS JOIN session_soul s ON s.id=w.value
     CROSS JOIN session_state x ON x.session_soul_id=s.id
     LEFT JOIN session_turn_stats t ON t.session_soul_id=s.id
     WHERE s.imported_from IS NULL AND x.parent_state_id IS NULL
     AND NOT EXISTS (SELECT 1 FROM session_state o WHERE o.session_soul_id=s.id AND o.id<>x.id)"
);

fn turn_summaries_on(db: &Connection, ids: &[String]) -> Result<BTreeMap<String, TurnSummary>> {
    let wanted = serde_json::to_string(ids)?;
    let known = SUMMARIES.all(db, [wanted])?;
    let mut found: BTreeMap<_, _> = known.into_iter().collect();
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

fn request_kind(cells: &mut Cells<'_>) -> rusqlite::Result<RequestKind> {
    let is_user = cells.text()? == Some(RequestKind::User.wire());
    Ok(if is_user {
        RequestKind::User
    } else {
        RequestKind::Council
    })
}

/// The ID of a turn and its stored answer. `None` when it stored none. An older gateway saved the
/// text of an ended goal without an ID.
fn answer(cells: &mut Cells<'_>) -> rusqlite::Result<Option<Vec<Block>>> {
    let turn = cells.text()?.unwrap_or_default();
    let mut blocks = cells.json_or(Block::read_all)?;
    for block in blocks.iter_mut().flatten() {
        if let Block::Prose { id, .. } = block
            && id.is_empty()
        {
            *id = goal_note_id(turn);
        }
    }
    Ok(blocks)
}

fn content(cells: &mut Cells<'_>) -> rusqlite::Result<Vec<Block>> {
    Ok(answer(cells)?.unwrap_or_default())
}

fn prior_outcome(cells: &mut Cells<'_>) -> rusqlite::Result<Option<PriorOutcome>> {
    Ok(cells.text()?.and_then(|text| text.parse().ok()))
}

const TURN: Columns<Turn> = columns!(Turn {
    meta: META.list => META.read,
    session_state_id: "q.session_state_id" => Cells::id,
    user_request: REQUEST,
    display_request: "(SELECT display_content FROM session_message WHERE turn_id=q.id AND position=1)",
    iteration_count: "ts.iteration_count",
    duration_ms: "ts.duration_ms",
    input_tokens: "ts.input_tokens",
    input_regular_tokens: "ts.input_regular_tokens",
    input_cache_write_tokens: "ts.input_cache_write_tokens",
    input_cache_read_tokens: "ts.input_cache_read_tokens",
    output_tokens: "ts.output_tokens",
    output_reasoning_tokens: "ts.output_reasoning_tokens",
    total_cost: "ts.total_cost_usd",
    content: "q.id,ts.content_json" => content,
    error: "ts.error" => Cells::json,
    provider: "ts.llm_root_provider",
    model: "ts.llm_root_model",
    prior_outcome: "ts.prior_outcome" => prior_outcome,
} with { kind: "turn".into(), council: None });
/// The turns of the branch in chain `c` that a condition names.
const NAMED: &str = "FROM chain c JOIN session_turn_soul q ON q.session_state_id=c.id ";
const TURNS: Select<Turn> = select!(CHAIN => TURN, BRANCH, TURN_JOIN, " ", ORDER);
const TURN_BY_ID: Select<Turn> = select!(CHAIN => TURN, NAMED, TURN_JOIN, " WHERE q.id=?2");
const TURNS_BY_ID: Select<Turn> = select!(
    CHAIN => TURN,
    NAMED,
    TURN_JOIN,
    " WHERE q.id IN (SELECT value FROM json_each(?2))"
);

fn council(db: &Connection, turn: &mut Turn) -> Result<()> {
    if turn.meta.request_kind == RequestKind::User {
        return Ok(());
    }
    turn.council = read_council(db, &turn.meta.id)?;
    Ok(())
}

pub(crate) fn read_council(db: &Connection, id: &str) -> Result<Option<TurnCouncil>> {
    let mut entries = COUNCIL_OF_TURN.all(db, [id])?;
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

const COUNCIL: Columns<TurnCouncilEntry> = columns!(TurnCouncilEntry {
    entry_id: "e.id",
    thread_id: "coalesce(e.thread_id,e.id)",
    content: "e.content",
    title: "e.title" => title,
    author_session_id: "e.author_sid" => Cells::id,
    source: "e.source",
    reply_required: "e.reply_required",
    author_title: "(SELECT st.title FROM session_state st WHERE st.session_soul_id=e.author_sid
        ORDER BY st.version DESC LIMIT 1)",
} with { author: None, note: None });
const COUNCIL_OF_TURN: Select<TurnCouncilEntry> = select!(
    COUNCIL,
    "FROM session_message q JOIN council_entry e ON e.id=q.council_entry_id
     WHERE q.turn_id=?1 ORDER BY q.position"
);

fn title(cells: &mut Cells<'_>) -> rusqlite::Result<Nullable<String>> {
    cells.get::<Option<String>>().map(Nullable::from)
}

fn full_turns(
    db: &Connection,
    turns: &Select<Turn>,
    params: impl rusqlite::Params,
) -> Result<Vec<Turn>> {
    let mut turns = turns.all(db, params)?;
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
            let turns = full_turns(db, &TURNS, [id])?;
            let ids = turns.iter().map(|t| t.meta.id.clone()).collect::<Vec<_>>();
            let mut steps = crate::iterations::turns_iterations_on(
                db,
                &ids,
                IterationReadOptions {
                    request_health: false,
                },
                None,
            )?;
            Ok(turns
                .into_iter()
                .map(|turn| {
                    let iterations = steps.remove(&turn.meta.id).unwrap_or_default();
                    TranscriptRow { turn, iterations }
                })
                .collect())
        })
    }
}

const IS_LOCAL_COMMAND: &str = text!(
    REQUEST,
    " LIKE '/%' AND EXISTS(SELECT 1 FROM session_turn_iteration i WHERE i.session_turn_state_id=ts.id
        AND i.llm_actual_provider IS NULL AND i.code LIKE '/%')"
);
pub(crate) const HISTORY: Columns<TurnHistory> = columns!(TurnHistory {
    request_kind: "q.request_kind" => request_kind,
    council: "(SELECT council_entry_id FROM session_message WHERE turn_id=q.id AND position=1),
        (SELECT author_session_id FROM session_message WHERE turn_id=q.id AND position=1)" => council_author,
    is_local_command: IS_LOCAL_COMMAND,
    session_turn_id: "q.id",
    created_at: "q.created_at",
    user_request: REQUEST,
    status: "ts.status" => turn_status,
    iteration_count: "(SELECT count(*) FROM session_turn_iteration WHERE session_turn_state_id=ts.id)",
    content: "q.id,ts.content_json" => shown_answer,
} with { turn_pos: 0 });
pub(crate) const HISTORY_OF_SESSION: Select<TurnHistory> =
    select!(CHAIN => HISTORY, BRANCH, TURN_JOIN, " ", ORDER);

/// The Council entry that started a turn, and its author.
fn council_author(cells: &mut Cells<'_>) -> rusqlite::Result<Option<(i64, String)>> {
    let entry: Option<i64> = cells.get()?;
    let author: Option<String> = cells.get()?;
    Ok(entry.map(|entry| (entry, author.unwrap_or_default())))
}

fn shown_answer(cells: &mut Cells<'_>) -> rusqlite::Result<Option<Vec<Block>>> {
    Ok(answer(cells)?.filter(|blocks| !blocks.is_empty()))
}

pub(crate) fn turn_history_on(db: &Connection, id: &str) -> Result<Vec<TurnHistory>> {
    let mut result = HISTORY_OF_SESSION.all(db, [id])?;
    for (i, row) in result.iter_mut().enumerate() {
        row.turn_pos = i;
    }
    Ok(result)
}

fn read_window(row: &Row<'_>) -> rusqlite::Result<(i64, i64, Option<String>)> {
    Ok((row.get(0)?, row.get(1)?, row.get(2)?))
}

/// The newest turn with a run, from the nearest state of the chain that has one.
const TAIL: &str = text!(
    CHAIN,
    ", tails AS (
    SELECT depth,(SELECT q.id FROM session_turn_soul q WHERE q.session_state_id=c.id
      AND EXISTS(SELECT 1 FROM session_turn_state WHERE session_turn_soul_id=q.id)
      ORDER BY q.position DESC LIMIT 1) AS id FROM chain c
    ), tail AS (SELECT id FROM tails WHERE id IS NOT NULL ORDER BY depth LIMIT 1)"
);
const TAIL_FROM: &str = "FROM tail JOIN session_turn_soul q ON q.id=tail.id ";
const CONTEXT: Columns<ContextTail> = columns!(ContextTail {
    position: "q.position",
    provider: "ts.llm_root_provider",
    model: "ts.llm_root_model",
    iteration: "coalesce((SELECT max(position) FROM session_turn_iteration WHERE session_turn_state_id=ts.id),1)",
});
const CONTEXT_TAIL: Select<ContextTail> = select!(TAIL => CONTEXT, TAIL_FROM, TURN_JOIN);
const ROUTE: Columns<(Option<TurnRoute>,)> =
    columns!(("ts.llm_root_provider,ts.llm_root_account,ts.llm_root_model" => route));
/// The route of the newest turn, when it started after the last model choice.
const ROUTE_TAIL: Select<(Option<TurnRoute>,)> = select!(
    TAIL => ROUTE,
    TAIL_FROM,
    TURN_JOIN,
    " WHERE q.created_at > coalesce((SELECT llm_pref_at FROM session_soul WHERE id=?1),0)"
);

fn route(cells: &mut Cells<'_>) -> rusqlite::Result<Option<TurnRoute>> {
    let provider: Option<String> = cells.get()?;
    let (account, model): (_, Option<String>) = (cells.get()?, cells.get()?);
    Ok(provider.zip(model).map(|(provider, model)| TurnRoute {
        provider,
        account,
        model,
    }))
}

const CHILD: Columns<ChildTurn> = columns!(ChildTurn {
    id: "q.id",
    created_at: "q.created_at",
    status: "ts.status" => turn_status,
    content: "q.id,ts.content_json" => content,
    duration_ms: "ts.duration_ms",
    provider: "ts.llm_root_provider",
    model: "ts.llm_root_model",
});
const NEWEST_CHILD: Columns<(i64, ChildTurn)> =
    columns!(("(SELECT count(*) FROM eligible)", CHILD.list => CHILD.read));
/// The number of the turns with a run, and the newest one. No row without such a turn.
const NEWEST_CHILD_TURN: Select<(i64, ChildTurn)> = select!(
    CHAIN,
    ", eligible AS (SELECT q.id,q.created_at,c.depth,q.position FROM chain c
        CROSS JOIN session_turn_soul q ON q.session_state_id=c.id
        WHERE EXISTS(SELECT 1 FROM session_turn_state s WHERE s.session_turn_soul_id=q.id)),
     latest AS (SELECT * FROM eligible ORDER BY depth,position DESC,created_at DESC LIMIT 1)"
        => NEWEST_CHILD,
    "FROM latest q ",
    TURN_JOIN
);

impl SqliteStore {
    pub fn latest_child_turn(&self, sid: &str) -> vis_store::Result<LatestChildTurn> {
        self.read(|db| {
            let (total, turn) = NEWEST_CHILD_TURN.one(db, [sid])?.unzip();
            Ok(LatestChildTurn {
                total: total.unwrap_or_default(),
                turn,
            })
        })
    }
}

/// Add the sender of one message row to the senders of its turn.
fn add_author(row: &Row<'_>, session: &str, authors: &mut MessageAuthors) -> rusqlite::Result<()> {
    let author = match (
        row.get::<_, Option<String>>(4)?,
        row.get::<_, Option<String>>(5)?,
    ) {
        (Some(id), None) => MessageAuthors::member(session, &id),
        (None, Some(id)) => MessageAuthors::agent(session, &id),
        _ => vis_contract::turns::MessageAuthor::Unknown,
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
    Ok(())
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
            const SENDERS: &str = text!(
                CHAIN,
                " SELECT m.turn_id,m.position,m.queued_turn_id,m.council_entry_id,
                    m.author_person_id,m.author_session_id
                FROM json_each(?2) ids JOIN session_turn_soul q ON q.id=ids.value
                JOIN chain c ON c.id=q.session_state_id JOIN session_message m ON m.turn_id=q.id"
            );
            let mut query = db.prepare_cached(SENDERS)?;
            let mut rows = query.query(params![session, serde_json::to_string(turns)?])?;
            let mut result = BTreeMap::<String, MessageAuthors>::new();
            while let Some(row) = rows.next()? {
                add_author(row, session, result.entry(row.get(0)?).or_default())?;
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
            const ACTIVE: &str = text!(
                "SELECT 1 FROM session_turn_state WHERE id=(",
                LATEST_TURN,
                ") AND id=?2 AND status='running'"
            );
            Ok(one(db, ACTIVE, params![turn, state.as_str()], |_| Ok(()))?.is_some())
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
    /// and its saved model steps. A failed removal does not undo the finish; it
    /// is returned as the second value.
    fn turn_finish_run_and_forget(
        &self,
        id: &str,
        sid: &str,
        state: &TurnStateId,
        finish: &FinishTurn,
    ) -> vis_store::Result<(bool, Option<vis_store::Error>)> {
        let mut forgot = None;
        let written = self.finish_turn_with(id, Some(state), finish, &mut |db| {
            db.execute_batch("SAVEPOINT forget")?;
            let removed = db
                .execute("DELETE FROM gateway_pending_turn WHERE turn_id=?1", [id])
                .map_err(Error::from)
                .and_then(|_| {
                    crate::aggregates::delete(db, &AggregateFilter::parked_steps(sid, state))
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
        const STATE: Columns<TurnState> = columns!(TurnState {
            state_id: "s.id" => Cells::id,
            version: "s.version",
            forked_from_session_turn_state_id: "s.forked_from_session_turn_state_id" => Cells::id_or_none,
            status: "s.status" => turn_status,
            prior_outcome: "s.prior_outcome" => prior_outcome,
            provider: "s.llm_root_provider",
            model: "s.llm_root_model",
            created_at: "s.created_at",
            iteration_count: "(SELECT count(*) FROM session_turn_iteration i WHERE i.session_turn_state_id=s.id)",
        });
        const STATES: Select<TurnState> = select!(
            STATE,
            "FROM session_turn_state s WHERE s.session_turn_soul_id=?1 ORDER BY s.version"
        );
        self.read(|db| STATES.all(db, [id]))
    }

    fn session_turns(&self, id: &str) -> vis_store::Result<Vec<Turn>> {
        self.read(|db| full_turns(db, &TURNS, [id]))
    }

    fn session_turns_meta(&self, id: &str) -> vis_store::Result<Vec<TurnMeta>> {
        self.read(|db| METAS.all(db, [id]))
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
            let mut row = TURN_BY_ID.one(db, [id, turn])?;
            if let Some(turn) = &mut row {
                council(db, turn)?;
            }
            Ok(row)
        })
    }

    fn session_read_turns(
        &self,
        id: &str,
        turns: &[String],
    ) -> vis_store::Result<BTreeMap<String, Turn>> {
        self.read(|db| {
            let mut result = BTreeMap::new();
            for chunk in turns.chunks(500) {
                let ids = serde_json::to_string(chunk)?;
                for turn in full_turns(db, &TURNS_BY_ID, params![id, ids])? {
                    result.insert(turn.meta.id.clone(), turn);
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
        const ELIGIBLE: &str =
            "FROM chain c CROSS JOIN session_turn_soul q ON q.session_state_id=c.id
            WHERE EXISTS (SELECT 1 FROM session_turn_state s WHERE s.session_turn_soul_id=q.id)";
        const FROM_START: &str = text!(
            CHAIN,
            ", ordered AS (SELECT q.id,row_number() OVER (", ORDER, ")-1 ordinal ", ELIGIBLE, "),
            total(n) AS (SELECT count(*) FROM ordered),bounds(n,start) AS (SELECT n,min(max(0,?3),n) FROM total)
            SELECT n,start,id FROM bounds LEFT JOIN ordered ON ordinal>=start AND ordinal<start+max(0,?2) ORDER BY ordinal"
        );
        const FROM_END: &str = text!(
            CHAIN,
            ", total(n) AS (SELECT count(*) ",
            ELIGIBLE,
            "),page AS (SELECT q.id,c.depth,q.position,q.created_at ",
            ELIGIBLE,
            " ORDER BY c.depth,q.position DESC,q.created_at DESC LIMIT max(0,?2))
            SELECT n,max(0,n-max(0,?2)),page.id FROM total LEFT JOIN page ON true
            ORDER BY page.depth DESC,page.position,page.created_at"
        );
        self.read(|db| {
            let result = if let Some(offset) = offset {
                rows(db, FROM_START, params![id, limit, offset], read_window)?
            } else {
                rows(db, FROM_END, params![id, limit], read_window)?
            };
            let (total, offset) = result
                .first()
                .map_or((0, 0), |(total, offset, _)| (*total, *offset));
            Ok(TurnWindow {
                total,
                offset,
                turns: result
                    .into_iter()
                    .filter_map(|(_, _, id)| id.map(|id| TurnId { id }))
                    .collect(),
            })
        })
    }

    fn turn_history(&self, id: &str) -> vis_store::Result<Vec<TurnHistory>> {
        self.read(|db| turn_history_on(db, id))
    }

    fn session_context_tail(&self, sid: &str) -> vis_store::Result<Option<ContextTail>> {
        self.read(|db| CONTEXT_TAIL.one(db, [sid]))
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
        self.read(|db| Ok(ROUTE_TAIL.one(db, [sid])?.and_then(|(route,)| route)))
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
        measurement: &Utilization,
    ) -> vis_store::Result<bool> {
        self.write_fact(turn, state, |db, sid| {
            if measurement.projected_input_tokens.is_some() {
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
    ) -> vis_store::Result<BTreeMap<String, Reinspection>> {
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
            let old: Shown = shown.get(attachment).map(foreign::view).unwrap_or_default();
            if old.owned_iteration(turn, state) == Some(iteration) {
                return Ok(true);
            }
            let mut scope = Shown::new(turn, state, iteration);
            if let facts::Show::Done(previous) = facts::resolve_show(db, &old, turn, state)? {
                scope.previous = Some(Box::new(Shown::new(turn, state, previous)));
            }
            shown.insert(attachment.into(), serde_json::json!(scope));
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

    pub(super) fn measured(tokens: u64) -> Utilization {
        Utilization {
            latest_measured_input_tokens: Some(tokens),
            ..Utilization::default()
        }
    }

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
                    for sql in [CONTEXT_TAIL.sql, facts::PRESSURE_MEASUREMENT] {
                        let mut stmt = db.prepare(sql)?;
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
            assert!(store.save_pressure(&tid, &state, &measured(n)).unwrap());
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
            store.session_pressure(&sid).unwrap().measurement,
            Some(measured(500))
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
