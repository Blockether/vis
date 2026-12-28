use crate::sql::{CHAIN, TURN_JOIN};
use crate::types::*;
use crate::{Result, SqliteStore, json_col, one, rows, turns::LATEST_TURN};
use rusqlite::{Connection, Row, params};
use serde_json::Value;
use std::collections::BTreeMap;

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
// A cancelled summary may have no iteration. The terminal total includes
// recorded calls and cache warms, which are accounted for separately.
const COST: &str = "coalesce(sum(i.cost_usd),0) + (
    SELECT coalesce(sum(max(0,s.total_cost_usd
        - (SELECT coalesce(sum(step.cost_usd),0) FROM session_turn_iteration step
           WHERE step.session_turn_state_id=s.id)
        - (SELECT coalesce(sum(json_extract(w.value,'$.cost-usd')),0)
           FROM session_turn_iteration step CROSS JOIN json_each(step.request_health,'$.cache-warms') w
           WHERE step.session_turn_state_id=s.id))),0)
    FROM eligible e JOIN session_turn_state s ON s.id=e.id
    WHERE s.status IN ('interrupted','error') AND s.total_cost_usd>0)";
const CHILD_TURNS:&str="SELECT s.id FROM children c CROSS JOIN session_state st ON st.session_soul_id=c.id CROSS JOIN session_turn_soul q ON q.session_state_id=st.id
    CROSS JOIN session_turn_state s ON s.id=(SELECT id FROM session_turn_state WHERE session_turn_soul_id=q.id ORDER BY version DESC LIMIT 1)";

// Seek the newest measured turn on each branch, then its last positive iteration.
const LAST_MEASUREMENT: &str = "WITH RECURSIVE walk(next_state_id,hit) AS (
            SELECT (SELECT id FROM session_state WHERE session_soul_id=?1 ORDER BY version DESC LIMIT 1),NULL
            UNION ALL SELECT st.parent_state_id,(
                SELECT i.rowid FROM session_turn_iteration i INDEXED BY idx_iteration_measured
                WHERE i.input_tokens>0 AND i.session_turn_state_id=(
                    SELECT s.id FROM session_turn_state s WHERE s.session_turn_soul_id=(
                        SELECT c.turn_id FROM session_turn_contribution c INDEXED BY idx_turn_measured
                        WHERE c.measured_branch=st.id AND (?2 IS NULL OR c.turn_id<>?2)
                        ORDER BY c.position DESC LIMIT 1)
                    ORDER BY s.version DESC LIMIT 1)
                ORDER BY i.position DESC LIMIT 1)
            FROM walk w CROSS JOIN session_state st ON st.id=w.next_state_id WHERE w.hit IS NULL)";
const MEASURED_CALL: &str = "FROM walk w CROSS JOIN session_turn_iteration i ON i.rowid=w.hit
            CROSS JOIN session_turn_state s ON s.id=i.session_turn_state_id CROSS JOIN session_turn_soul q ON q.id=s.session_turn_soul_id WHERE w.hit IS NOT NULL";

fn stats(r: &Row<'_>) -> rusqlite::Result<TurnStats> {
    let status = crate::latest_turn_status(r, 3)?;
    Ok(TurnStats {
        turn_count: r.get(1)?,
        answer_count: r.get(2)?,
        is_latest_turn_interrupted: status == Some(TurnStatus::Interrupted),
        is_latest_turn_failed: status == Some(TurnStatus::Error),
        latest_turn_at: r.get(4)?,
    })
}

/// The calls beside a measured request, with the keys of the wire. A stored cache warm has
/// `created-at` and `cost-usd`, and so has an emergency summary of an older gateway.
fn side_calls(mut calls: Vec<Value>) -> Value {
    for fields in calls.iter_mut().filter_map(Value::as_object_mut) {
        for (stored, wire) in [("created-at", "created_at"), ("cost-usd", "cost_usd")] {
            if let Some(value) = fields.remove(stored) {
                fields.insert(wire.into(), value);
            }
        }
    }
    calls.into()
}

fn health_details(db: &Connection, details: Option<&Value>) -> Result<BTreeMap<String, Value>> {
    let mut details: BTreeMap<String, Value> = details
        .and_then(Value::as_object)
        .cloned()
        .unwrap_or_default()
        .into_iter()
        .collect();
    for (stored, wire) in [
        ("cache-warms", "cache_warms"),
        ("emergency_summaries", "emergency_summaries"),
    ] {
        if let Some(Value::Array(calls)) = details.remove(stored) {
            details.insert(wire.into(), side_calls(calls));
        }
    }
    if let Some(Value::String(digest)) = details.remove("roots-digest") {
        let roots = one(
            db,
            "SELECT roots FROM request_roots WHERE digest=?1",
            [digest],
            |r| json_col(r, "roots"),
        )?
        .flatten()
        .unwrap_or(Value::Array(Vec::new()));
        details.insert("roots".into(), roots);
    }
    Ok(details)
}

/// The number of the call at a turn position and step of a branch, and whether a later one exists.
pub(crate) fn calls_around_sql() -> String {
    format!(
        "{CHAIN} SELECT count(i.id) FILTER (WHERE (-c.depth,q.position,i.position)
                   <= (-m.depth,?3,?4)),
           max((-c.depth,q.position,coalesce(i.position,0)) > (-m.depth,?3,?4))
         FROM chain m CROSS JOIN chain c
         CROSS JOIN session_state st ON st.id=c.id
         CROSS JOIN session_turn_soul q ON q.session_state_id=c.id
         {TURN_JOIN}
         LEFT JOIN session_turn_iteration i ON i.session_turn_state_id=ts.id
         WHERE m.id=?2 AND (st.parent_state_id IS NOT NULL OR q.created_at>=st.created_at)"
    )
}

fn health(db: &Connection, sid: &str) -> Result<Option<RequestHealth>> {
    let measured = one(
        db,
        &format!(
            "{LAST_MEASUREMENT} SELECT i.input_tokens,i.request_health,q.position,i.position,
             i.created_at,q.session_state_id {MEASURED_CALL}
             AND EXISTS (SELECT 1 FROM session_state st WHERE st.id=q.session_state_id
                 AND (st.parent_state_id IS NOT NULL OR q.created_at>=st.created_at))"
        ),
        params![sid, Option::<String>::None],
        |r| {
            Ok((
                r.get(0)?,
                json_col(r, "request_health")?,
                r.get::<_, i64>(2)?,
                r.get::<_, i64>(3)?,
                r.get(4)?,
                r.get::<_, String>(5)?,
            ))
        },
    )?;
    let Some((tokens, details, turn, iteration, measured_at, branch)) = measured else {
        return Ok(None);
    };
    // Positions start over on each branch. Empty later turns also age the reading.
    let (call, later) = db.query_row(
        &calls_around_sql(),
        params![sid, branch, turn, iteration],
        |r| Ok((r.get(0)?, r.get::<_, bool>(1)?)),
    )?;
    let details = health_details(db, details.as_ref())?;
    let folded = crate::turns::pressure_stale(db, sid)?;
    Ok(Some(RequestHealth {
        last_request_tokens: tokens,
        call,
        turn,
        iteration,
        measured_at,
        stale: folded || later,
        details,
    }))
}

impl SqliteStore {
    pub fn turn_latest_request_usage(&self, id: &str) -> vis_store::Result<Option<RequestUsage>> {
        self.read(|db| one(db,&format!("SELECT position,input_tokens FROM session_turn_iteration INDEXED BY idx_iteration_measured WHERE session_turn_state_id=({LATEST_TURN})
            AND input_tokens>0 ORDER BY position DESC LIMIT 1"),[id],|r|Ok(RequestUsage{position:r.get(0)?,input_tokens:r.get(1)?})))
    }

    pub fn previous_session_request_usage(
        &self,
        sid: &str,
        current_turn: Option<&str>,
    ) -> vis_store::Result<Option<PreviousRequestUsage>> {
        self.read(|db| one(db,&format!("{LAST_MEASUREMENT} SELECT q.id,q.position,i.position,i.input_tokens {MEASURED_CALL}"),
            params![sid,current_turn],|r|Ok(PreviousRequestUsage{last_request_turn_id:r.get(0)?,last_request_turn_position:r.get(1)?,last_request_iteration:r.get(2)?,last_request_tokens:r.get(3)?})))
    }
}

impl UsageStore for SqliteStore {
    fn session_turn_stats(&self, sid: &str) -> vis_store::Result<Option<TurnStats>> {
        self.read(|db| {
            one(
                db,
                &format!("{STATS} WHERE s.session_soul_id=?1"),
                [sid],
                stats,
            )
        })
    }

    fn all_session_turn_stats(
        &self,
        listed_only: bool,
    ) -> vis_store::Result<BTreeMap<String, TurnStats>> {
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

    fn session_last_measurement(&self, sid: &str) -> vis_store::Result<Option<(i64, Value)>> {
        self.read(|db| {
            let item = one(
                db,
                &format!(
                    "{LAST_MEASUREMENT} SELECT i.input_tokens,i.request_health {MEASURED_CALL}"
                ),
                params![sid, Option::<String>::None],
                |r| Ok((r.get(0)?, json_col(r, "request_health")?)),
            )?;
            Ok(item.and_then(|(tokens, health)| Some((tokens, health?))))
        })
    }

    fn session_usage(
        &self,
        sid: &str,
        include_empty: bool,
    ) -> vis_store::Result<Option<SessionUsage>> {
        self.read(|db| {
            let (turn_count,duration_ms,first_turn_at,last_turn_at)=db.query_row(&format!("{SCOPE} SELECT count(*),coalesce(sum(duration_ms),0),min(created_at),max(created_at) FROM eligible"),[sid],|r|Ok((r.get::<_,i64>(0)?,r.get(1)?,r.get(2)?,r.get(3)?)))?;
            if turn_count==0 && !include_empty{return Ok(None);}
            let latest=one(db,&format!("{SCOPE} SELECT llm_root_provider,llm_root_model FROM eligible WHERE llm_root_model IS NOT NULL ORDER BY created_at DESC LIMIT 1"),[sid],|r|Ok((r.get(0)?,r.get(1)?)))?.unwrap_or_default();
            let mut usage=db.query_row(&format!("{SCOPE} SELECT count(*),coalesce(sum(i.input_tokens),0),coalesce(sum(i.input_regular_tokens),0),
                coalesce(sum(i.input_cache_write_tokens),0),coalesce(sum(i.input_cache_read_tokens),0),coalesce(sum(i.output_tokens),0),coalesce(sum(i.output_reasoning_tokens),0),
                {COST},coalesce(sum(i.prompt_cache_reusable_tokens),0),coalesce(sum(min(i.prompt_cache_reusable_tokens,i.input_cache_read_tokens)),0),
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

    fn session_subagent_usage(&self, sid: &str) -> vis_store::Result<Option<SubagentUsage>> {
        self.read(|db| {
            let usage=db.query_row(&format!("{DESCENDANTS}, children AS (SELECT a.session_id id,a.status,a.inherited_turns FROM tree t
                CROSS JOIN session_agent a ON a.session_id=t.id WHERE t.id<>?1),
                eligible AS ({CHILD_TURNS} WHERE st.parent_state_id IS NOT NULL OR q.position>c.inherited_turns)
                SELECT (SELECT count(*) FROM children),(SELECT count(*) FROM children WHERE status IN ('queued','running')),
                count(i.id),coalesce(sum(i.input_tokens),0),coalesce(sum(i.output_tokens),0),{COST} {CALLS}"),[sid],|r|Ok(SubagentUsage{
                    agent_count:r.get(0)?,active_count:r.get(1)?,iteration_count:r.get(2)?,input_tokens:r.get(3)?,output_tokens:r.get(4)?,cost_usd:r.get(5)?}))?;
            Ok((usage.agent_count>0).then_some(usage))
        })
    }

    fn session_extension_usage(&self, sid: &str) -> vis_store::Result<Option<ExtensionUsage>> {
        self.read(|db| {
            let usage=db.query_row(&format!("{DESCENDANTS}, children AS (SELECT t.id FROM tree t WHERE t.id<>?1 AND NOT EXISTS (SELECT 1 FROM session_agent WHERE session_id=t.id)),
                eligible AS ({CHILD_TURNS} WHERE st.parent_state_id IS NOT NULL OR q.created_at>=st.created_at)
                SELECT (SELECT count(*) FROM children),count(i.id),coalesce(sum(i.input_tokens),0),coalesce(sum(i.output_tokens),0),{COST} {CALLS}"),[sid],|r|Ok(ExtensionUsage{
                    session_count:r.get(0)?,iteration_count:r.get(1)?,input_tokens:r.get(2)?,output_tokens:r.get(3)?,cost_usd:r.get(4)?}))?;
            Ok((usage.session_count>0).then_some(usage))
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use rusqlite::StatementStatus::VmStep;
    use vis_contract::sessions::{EmergencySummary, SummaryTokens};

    #[test]
    fn failed_turn_keeps_request_details_and_excludes_warms_from_cost() {
        let store = SqliteStore::memory().unwrap();
        let sid = store
            .session_create(&NewSession {
                root: "/work".into(),
                ..Default::default()
            })
            .unwrap();
        let turn = store
            .turn_create(&NewTurn {
                session_id: sid.clone(),
                status: Some(TurnStatus::Running),
                ..Default::default()
            })
            .unwrap();
        store
            .iteration_append(&NewIteration {
                turn_id: turn.clone(),
                tokens: Some(Tokens {
                    input: Some(12),
                    ..Default::default()
                }),
                cost_usd: Some(0.25),
                request_health: Some(serde_json::json!({
                    "roots": ["root"],
                    "cache-warms": [{"cost-usd": 0.125, "created-at": 42}]
                })),
                ..Default::default()
            })
            .unwrap();
        let finish = FinishTurn {
            status: Some(TurnStatus::Error),
            cost: Some(TurnCost {
                total_cost: Some(0.875),
                ..Default::default()
            }),
            ..Default::default()
        };
        assert!(store.turn_finish(&turn, &finish).unwrap());
        let usage = store.session_usage(&sid, false).unwrap().unwrap();
        assert!((usage.cost_usd - 0.75).abs() < f64::EPSILON);
        let details = usage.health.unwrap().details;
        assert_eq!(details["roots"], serde_json::json!(["root"]));
        assert_eq!(
            details["cache_warms"],
            serde_json::json!([{"cost_usd": 0.125, "created_at": 42}])
        );
    }

    /// Databases have both texts. The keys of the wire type are the keys of the new one.
    #[test]
    fn an_emergency_summary_reads_in_its_old_and_its_new_text() {
        let store = SqliteStore::memory().unwrap();
        let stored = r#"{"emergency_summaries":[
            {"cost-usd":0.0015,"created-at":7,"model":"m","provider":"p","tokens":{"input":400,"output":20}},
            {"cost_usd":0.0015,"created_at":7,"model":"m","provider":"p","tokens":{"input":400,"output":20}}]}"#;
        let stored: Value = serde_json::from_str(stored).unwrap();
        let details = store.read(|db| health_details(db, Some(&stored))).unwrap();
        let summaries: Vec<EmergencySummary> =
            serde_json::from_value(details["emergency_summaries"].clone()).unwrap();
        let summary = EmergencySummary {
            created_at: 7,
            provider: "p".into(),
            model: "m".into(),
            tokens: SummaryTokens::new(400, 20),
            cost_usd: Some(0.0015),
        };
        assert_eq!(summaries, [summary.clone(), summary.clone()]);
        assert_eq!(serde_json::json!(summary), stored["emergency_summaries"][1]);
    }

    #[test]
    fn measurement_work_is_bounded_across_zero_token_turns_and_iterations() {
        let store = SqliteStore::memory().unwrap();
        let sid = store
            .session_create(&NewSession {
                root: "/work".into(),
                ..Default::default()
            })
            .unwrap();
        let create = || {
            store
                .turn_create(&NewTurn {
                    session_id: sid.clone(),
                    status: Some(TurnStatus::Done),
                    ..Default::default()
                })
                .unwrap()
        };
        let append = |turn: &str, input| {
            store
                .iteration_append(&NewIteration {
                    turn_id: turn.into(),
                    tokens: Some(Tokens {
                        input: Some(input),
                        ..Default::default()
                    }),
                    ..Default::default()
                })
                .unwrap()
        };
        let steps = |expected: Option<i64>| {
            store
                .read(|db| {
                    let mut stmt = db.prepare(&format!(
                        "{LAST_MEASUREMENT} SELECT i.input_tokens,i.request_health {MEASURED_CALL}"
                    ))?;
                    let tokens = stmt
                        .query_map(params![sid, Option::<String>::None], |r| r.get::<_, i64>(0))?
                        .next()
                        .transpose()?;
                    assert_eq!(tokens, expected);
                    Ok(stmt.get_status(VmStep))
                })
                .unwrap()
        };
        let first = create();
        append(&first, 0);
        let empty = steps(None);
        let measured = append(&first, 17);
        let hit = steps(Some(17));
        for _ in 0..256 {
            append(&first, 0);
            append(&create(), 0);
        }
        assert_eq!(steps(Some(17)), hit);
        store
            .write(|db| {
                db.execute(
                    "DELETE FROM session_turn_iteration WHERE id=?1",
                    [&measured],
                )?;
                Ok(())
            })
            .unwrap();
        assert_eq!(steps(None), empty);
    }

    #[test]
    fn last_measurement_skips_empty_history_and_sees_running_attempts() {
        let store = SqliteStore::memory().unwrap();
        let sid = store
            .session_create(&NewSession {
                root: "/work".into(),
                ..Default::default()
            })
            .unwrap();
        let create = |status| {
            store
                .turn_create(&NewTurn {
                    session_id: sid.clone(),
                    status: Some(status),
                    ..Default::default()
                })
                .unwrap()
        };
        let steps = || {
            store
                .read(|db| {
                    let mut stmt = db.prepare(&format!(
                        "{LAST_MEASUREMENT} SELECT i.input_tokens,i.request_health {MEASURED_CALL}"
                    ))?;
                    assert!(!stmt.exists(params![sid, Option::<String>::None])?);
                    Ok(stmt.get_status(VmStep))
                })
                .unwrap()
        };
        create(TurnStatus::Done);
        let before = steps();
        for _ in 0..500 {
            create(TurnStatus::Done);
        }
        assert_eq!(before, steps());

        let turn = create(TurnStatus::Running);
        let health = serde_json::json!({"model_input_limit":100});
        store
            .iteration_append(&NewIteration {
                turn_id: turn.clone(),
                tokens: Some(Tokens {
                    input: Some(12),
                    ..Default::default()
                }),
                request_health: Some(health.clone()),
                ..Default::default()
            })
            .unwrap();
        assert_eq!(
            store.session_last_measurement(&sid).unwrap(),
            Some((12, health))
        );
        store.turn_retry(&turn, None, None, None).unwrap();
        assert_eq!(store.session_last_measurement(&sid).unwrap(), None);
    }
}
