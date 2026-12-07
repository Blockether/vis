use crate::{Result, SqliteStore, blob_json, one, rows, turns::LATEST_TURN};
use rusqlite::{Connection, Row, params};
use serde::{Deserialize, Serialize};
use serde_json::Value;
use std::collections::BTreeMap;

#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub struct TurnStats {
    pub turn_count: i64,
    pub answer_count: i64,
    pub is_latest_turn_interrupted: bool,
    pub is_latest_turn_failed: bool,
    pub latest_turn_at: Option<i64>,
}

#[derive(Clone, Debug, Default, Deserialize, PartialEq, Serialize)]
pub struct SessionUsage {
    pub turn_count: i64,
    pub iteration_count: i64,
    pub duration_ms: i64,
    pub input_tokens: i64,
    pub input_regular_tokens: i64,
    pub input_cache_write_tokens: i64,
    pub input_cache_read_tokens: i64,
    pub output_tokens: i64,
    pub output_reasoning_tokens: i64,
    pub cost_usd: f64,
    pub prompt_cache_reusable_tokens: i64,
    pub prompt_cache_reused_tokens: i64,
    pub prompt_cache_sample_count: i64,
    pub prompt_cache_estimated_sample_count: i64,
    pub prompt_cache_rebuild_count: i64,
    pub prompt_cache_expired_count: i64,
    pub tool_call_count: i64,
    pub tool_failure_count: i64,
    pub fold_count: i64,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub first_turn_at: Option<i64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub last_turn_at: Option<i64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub provider: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub model: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub health: Option<RequestHealth>,
}

#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub struct RequestHealth {
    pub last_request_tokens: i64,
    pub call: i64,
    pub turn: i64,
    pub iteration: i64,
    pub measured_at: i64,
    pub stale: bool,
    #[serde(flatten)]
    pub details: BTreeMap<String, Value>,
}

#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub struct RequestUsage {
    pub position: i64,
    pub input_tokens: i64,
}

#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub struct PreviousRequestUsage {
    pub last_request_tokens: i64,
    pub last_request_turn_id: String,
    pub last_request_turn_position: i64,
    pub last_request_iteration: i64,
}

#[derive(Clone, Debug, Default, Deserialize, PartialEq, Serialize)]
pub struct SubagentUsage {
    pub agent_count: i64,
    pub active_count: i64,
    pub iteration_count: i64,
    pub input_tokens: i64,
    pub output_tokens: i64,
    pub cost_usd: f64,
}

#[derive(Clone, Debug, Default, Deserialize, PartialEq, Serialize)]
pub struct ExtensionUsage {
    pub session_count: i64,
    pub iteration_count: i64,
    pub input_tokens: i64,
    pub output_tokens: i64,
    pub cost_usd: f64,
}

const STATS: &str = "SELECT s.session_soul_id,s.turn_count,s.answer_count,s.last_status,s.latest_turn_at FROM session_turn_stats s";
const SCOPE:&str="WITH eligible AS (SELECT s.id,q.position,q.created_at,s.duration_ms,s.llm_root_provider,s.llm_root_model
    FROM session_state st CROSS JOIN session_turn_soul q ON q.session_state_id=st.id
    CROSS JOIN session_turn_state s ON s.id=(SELECT id FROM session_turn_state WHERE session_turn_soul_id=q.id ORDER BY version DESC LIMIT 1)
    WHERE st.session_soul_id=?1 AND (st.parent_state_id IS NOT NULL OR q.created_at>=st.created_at))";
const CALLS: &str =
    "FROM eligible e CROSS JOIN session_turn_iteration i ON i.session_turn_state_id=e.id";
const DESCENDANTS:&str="WITH RECURSIVE tree(id) AS (VALUES(?1) UNION
    SELECT s.id FROM tree t CROSS JOIN session_state st ON st.session_soul_id=t.id CROSS JOIN session_soul s ON s.parent_state_id=st.id UNION
    SELECT a.session_id FROM tree t CROSS JOIN session_agent a ON a.parent_id=t.id)";
const DESCENDANT_CALLS:&str="CROSS JOIN session_state st ON st.session_soul_id=c.id CROSS JOIN session_turn_soul q ON q.session_state_id=st.id
    CROSS JOIN session_turn_state s ON s.id=(SELECT id FROM session_turn_state WHERE session_turn_soul_id=q.id ORDER BY version DESC LIMIT 1)
    CROSS JOIN session_turn_iteration i ON i.session_turn_state_id=s.id";

fn stats(r: &Row<'_>) -> rusqlite::Result<TurnStats> {
    let status: Option<String> = r.get(3)?;
    Ok(TurnStats {
        turn_count: r.get(1)?,
        answer_count: r.get(2)?,
        is_latest_turn_interrupted: status.as_deref() == Some("interrupted"),
        is_latest_turn_failed: status.as_deref() == Some("error"),
        latest_turn_at: r.get(4)?,
    })
}

fn health(db: &Connection, sid: &str) -> Result<Option<RequestHealth>> {
    let measured=one(db,&format!("{SCOPE} SELECT i.input_tokens,i.request_health,e.position,i.position,i.created_at {CALLS}
        WHERE i.input_tokens>0 ORDER BY e.position DESC,i.position DESC LIMIT 1"),[sid],|r|Ok((r.get(0)?,blob_json(r,"request_health")?,r.get::<_,i64>(2)?,r.get::<_,i64>(3)?,r.get(4)?)))?;
    let Some((tokens, details, turn, iteration, measured_at)) = measured else {
        return Ok(None);
    };
    let (call, calls, latest) = db.query_row(
        &format!(
            "{SCOPE} SELECT coalesce(sum(e.position<?2 OR (e.position=?2 AND i.position<=?3)),0),
        count(*),(SELECT max(position) FROM eligible) {CALLS}"
        ),
        params![sid, turn, iteration],
        |r| {
            Ok((
                r.get::<_, i64>(0)?,
                r.get::<_, i64>(1)?,
                r.get::<_, i64>(2)?,
            ))
        },
    )?;
    let mut details: BTreeMap<String, Value> = details
        .and_then(|v| v.as_object().cloned())
        .unwrap_or_default()
        .into_iter()
        .collect();
    if let Some(Value::Array(warms)) = details.remove("cache-warms") {
        let warms = warms
            .into_iter()
            .map(|mut warm| {
                if let Some(fields) = warm.as_object_mut() {
                    for (stored, wire) in [("created-at", "created_at"), ("cost-usd", "cost_usd")] {
                        if let Some(value) = fields.remove(stored) {
                            fields.insert(wire.into(), value);
                        }
                    }
                }
                warm
            })
            .collect();
        details.insert("cache_warms".into(), Value::Array(warms));
    }
    if let Some(Value::String(digest)) = details.remove("roots-digest") {
        let roots = one(
            db,
            "SELECT roots FROM request_roots WHERE digest=?1",
            [digest],
            |r| blob_json(r, "roots"),
        )?
        .flatten()
        .unwrap_or(Value::Array(Vec::new()));
        details.insert("roots".into(), roots);
    }
    Ok(Some(RequestHealth {
        last_request_tokens: tokens,
        call,
        turn,
        iteration,
        measured_at,
        stale: latest > turn || calls > call,
        details,
    }))
}

impl SqliteStore {
    pub fn session_turn_stats(&self, sid: &str) -> Result<Option<TurnStats>> {
        self.read(|db| {
            one(
                db,
                &format!("{STATS} WHERE s.session_soul_id=?1"),
                [sid],
                stats,
            )
        })
    }

    pub fn all_session_turn_stats(&self, listed_only: bool) -> Result<BTreeMap<String, TurnStats>> {
        let sql = if listed_only {
            format!(
                "{STATS} JOIN session_soul u ON u.id=s.session_soul_id WHERE u.parent_state_id IS NULL AND u.claimed_at IS NOT NULL"
            )
        } else {
            STATS.into()
        };
        self.read(|db| {
            Ok(rows(db, &sql, [], |r| Ok((r.get(0)?, stats(r)?)))?
                .into_iter()
                .collect())
        })
    }

    pub fn session_usage(&self, sid: &str, include_empty: bool) -> Result<Option<SessionUsage>> {
        self.read(|db| {
            let (turn_count,duration_ms,first_turn_at,last_turn_at)=db.query_row(&format!("{SCOPE} SELECT count(*),coalesce(sum(duration_ms),0),min(created_at),max(created_at) FROM eligible"),[sid],|r|Ok((r.get::<_,i64>(0)?,r.get(1)?,r.get(2)?,r.get(3)?)))?;
            if turn_count==0 && !include_empty{return Ok(None);}
            let latest=one(db,&format!("{SCOPE} SELECT llm_root_provider,llm_root_model FROM eligible WHERE llm_root_model IS NOT NULL ORDER BY created_at DESC LIMIT 1"),[sid],|r|Ok((r.get(0)?,r.get(1)?)))?.unwrap_or_default();
            let mut usage=db.query_row(&format!("{SCOPE} SELECT count(*),coalesce(sum(i.input_tokens),0),coalesce(sum(i.input_regular_tokens),0),
                coalesce(sum(i.input_cache_write_tokens),0),coalesce(sum(i.input_cache_read_tokens),0),coalesce(sum(i.output_tokens),0),coalesce(sum(i.output_reasoning_tokens),0),
                coalesce(sum(i.cost_usd),0),coalesce(sum(i.prompt_cache_reusable_tokens),0),coalesce(sum(min(i.prompt_cache_reusable_tokens,i.input_cache_read_tokens)),0),
                coalesce(sum(i.prompt_cache_reusable_tokens>0),0),coalesce(sum(i.prompt_cache_reusable_tokens>0 AND i.prompt_cache_continuity IN ('rewrite','cache-context-changed')),0),
                coalesce(sum(i.prompt_cache_continuity='rewrite'),0),coalesce(sum(i.prompt_cache_continuity='expired'),0),
                coalesce(sum(i.tool_call_count),0),coalesce(sum(i.tool_failure_count),0),coalesce(sum(i.fold_count),0) {CALLS}"),[sid],|r|Ok(SessionUsage {
                    turn_count, duration_ms, first_turn_at, last_turn_at, provider:latest.0, model:latest.1,
                    iteration_count:r.get(0)?,input_tokens:r.get(1)?,input_regular_tokens:r.get(2)?,input_cache_write_tokens:r.get(3)?,input_cache_read_tokens:r.get(4)?,output_tokens:r.get(5)?,output_reasoning_tokens:r.get(6)?,cost_usd:r.get(7)?,prompt_cache_reusable_tokens:r.get(8)?,prompt_cache_reused_tokens:r.get(9)?,prompt_cache_sample_count:r.get(10)?,prompt_cache_estimated_sample_count:r.get(11)?,prompt_cache_rebuild_count:r.get(12)?,prompt_cache_expired_count:r.get(13)?,tool_call_count:r.get(14)?,tool_failure_count:r.get(15)?,fold_count:r.get(16)?,health:None,
                }))?;
            usage.health=health(db,sid)?;
            Ok(Some(usage))
        })
    }

    pub fn session_fold_count(&self, sid: &str) -> Result<i64> {
        self.read(|db| {
            Ok(db.query_row(
                &format!("{SCOPE} SELECT coalesce(sum(i.fold_count),0) {CALLS}"),
                [sid],
                |r| r.get(0),
            )?)
        })
    }

    pub fn turn_latest_request_usage(&self, id: &str) -> Result<Option<RequestUsage>> {
        self.read(|db| one(db,&format!("SELECT position,input_tokens FROM session_turn_iteration WHERE session_turn_state_id=({LATEST_TURN})
            AND input_tokens>0 ORDER BY position DESC LIMIT 1"),[id],|r|Ok(RequestUsage{position:r.get(0)?,input_tokens:r.get(1)?})))
    }

    pub fn previous_session_request_usage(
        &self,
        sid: &str,
        current_turn: Option<&str>,
    ) -> Result<Option<PreviousRequestUsage>> {
        self.read(|db| one(db,"WITH RECURSIVE walk(next_state_id,hit) AS (
            SELECT (SELECT id FROM session_state WHERE session_soul_id=?1 ORDER BY version DESC LIMIT 1),NULL
            UNION ALL SELECT st.parent_state_id,(SELECT i.rowid FROM session_turn_soul q CROSS JOIN session_turn_iteration i ON i.rowid=(
                SELECT j.rowid FROM session_turn_iteration j WHERE j.session_turn_state_id=(SELECT s.id FROM session_turn_state s
                WHERE s.session_turn_soul_id=q.id ORDER BY s.version DESC LIMIT 1) AND j.input_tokens>0 ORDER BY j.position DESC LIMIT 1)
                WHERE q.session_state_id=st.id AND (?2 IS NULL OR q.id<>?2) ORDER BY q.position DESC LIMIT 1)
            FROM walk w CROSS JOIN session_state st ON st.id=w.next_state_id WHERE w.hit IS NULL)
            SELECT q.id,q.position,i.position,i.input_tokens FROM walk w CROSS JOIN session_turn_iteration i ON i.rowid=w.hit
            CROSS JOIN session_turn_state s ON s.id=i.session_turn_state_id CROSS JOIN session_turn_soul q ON q.id=s.session_turn_soul_id WHERE w.hit IS NOT NULL",
            params![sid,current_turn],|r|Ok(PreviousRequestUsage{last_request_turn_id:r.get(0)?,last_request_turn_position:r.get(1)?,last_request_iteration:r.get(2)?,last_request_tokens:r.get(3)?})))
    }

    pub fn session_subagent_usage(&self, sid: &str) -> Result<Option<SubagentUsage>> {
        self.read(|db| {
            let usage=db.query_row(&format!("{DESCENDANTS}, children AS (SELECT a.session_id id,a.status,a.inherited_turns FROM tree t
                CROSS JOIN session_agent a ON a.session_id=t.id WHERE t.id<>?1)
                SELECT (SELECT count(*) FROM children),(SELECT count(*) FROM children WHERE status IN ('queued','running')),
                count(i.id),coalesce(sum(i.input_tokens),0),coalesce(sum(i.output_tokens),0),coalesce(sum(i.cost_usd),0)
                FROM children c {DESCENDANT_CALLS} WHERE st.parent_state_id IS NOT NULL OR q.position>c.inherited_turns"),[sid],|r|Ok(SubagentUsage{
                    agent_count:r.get(0)?,active_count:r.get(1)?,iteration_count:r.get(2)?,input_tokens:r.get(3)?,output_tokens:r.get(4)?,cost_usd:r.get(5)?}))?;
            Ok((usage.agent_count>0).then_some(usage))
        })
    }

    pub fn session_extension_usage(&self, sid: &str) -> Result<Option<ExtensionUsage>> {
        self.read(|db| {
            let usage=db.query_row(&format!("{DESCENDANTS}, children AS (SELECT t.id FROM tree t WHERE t.id<>?1 AND NOT EXISTS (SELECT 1 FROM session_agent WHERE session_id=t.id))
                SELECT (SELECT count(*) FROM children),count(i.id),coalesce(sum(i.input_tokens),0),coalesce(sum(i.output_tokens),0),coalesce(sum(i.cost_usd),0)
                FROM children c {DESCENDANT_CALLS} WHERE st.parent_state_id IS NOT NULL OR q.created_at>=st.created_at"),[sid],|r|Ok(ExtensionUsage{
                    session_count:r.get(0)?,iteration_count:r.get(1)?,input_tokens:r.get(2)?,output_tokens:r.get(3)?,cost_usd:r.get(4)?}))?;
            Ok((usage.session_count>0).then_some(usage))
        })
    }
}
