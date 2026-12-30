use crate::columns::{Cells, Columns, Select, columns, select};
use crate::iterations::health as stored_health;
use crate::sql::{CHAIN, TURN_JOIN};
use crate::types::*;
use crate::{Result, SqliteStore, latest_turn_status, turns::LATEST_TURN};
use rusqlite::{Connection, params};
use std::collections::BTreeMap;
use vis_contract::usage::{RequestHealth, StoredHealth};
use vis_store::{Measurement, with_shares};

const STATS: Columns<TurnStats> = columns!(TurnStats {
    turn_count: "s.turn_count",
    answer_count: "s.answer_count",
    is_latest_turn_interrupted: "s.last_status" => is_interrupted,
    is_latest_turn_failed: "s.last_status" => is_failed,
    latest_turn_at: "s.latest_turn_at",
});
const STATS_OF: Columns<(String, TurnStats)> =
    columns!(("s.session_soul_id", STATS.list => STATS.read));
const STATS_BY_ID: Select<TurnStats> = select!(
    STATS,
    "FROM session_turn_stats s WHERE s.session_soul_id=?1"
);
const ALL_STATS: Select<(String, TurnStats)> = select!(STATS_OF, "FROM session_turn_stats s");
const LISTED_STATS: Select<(String, TurnStats)> = select!(
    STATS_OF,
    "FROM session_turn_stats s JOIN session_soul u ON u.id=s.session_soul_id
     WHERE u.parent_state_id IS NULL AND u.claimed_at IS NOT NULL"
);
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
        - (SELECT coalesce(sum(json_extract(w.value,'$.cost_usd')),0)
           FROM session_turn_iteration step CROSS JOIN json_each(step.request_health,'$.cache_warms') w
           WHERE step.session_turn_state_id=s.id))),0)
    FROM eligible e JOIN session_turn_state s ON s.id=e.id
    WHERE s.status IN ('interrupted','error') AND s.total_cost_usd>0)";
const CHILD_TURNS:&str="SELECT s.id FROM children c CROSS JOIN session_state st ON st.session_soul_id=c.id CROSS JOIN session_turn_soul q ON q.session_state_id=st.id
    CROSS JOIN session_turn_state s ON s.id=(SELECT id FROM session_turn_state WHERE session_turn_soul_id=q.id ORDER BY version DESC LIMIT 1)";

// Seek the newest measured owner turn on each branch, then its last positive iteration.
const LAST_MEASUREMENT: &str = "WITH RECURSIVE walk(next_state_id,hit) AS (
            SELECT (SELECT id FROM session_state WHERE session_soul_id=?1 ORDER BY version DESC LIMIT 1),NULL
            UNION ALL SELECT st.parent_state_id,(
                SELECT i.rowid FROM session_turn_iteration i INDEXED BY idx_iteration_measured
                WHERE i.input_tokens>0 AND i.session_turn_state_id=(
                    SELECT s.id FROM session_turn_state s WHERE s.session_turn_soul_id=(
                        SELECT c.turn_id FROM session_turn_contribution c INDEXED BY idx_turn_measured
                        CROSS JOIN session_turn_soul q ON q.id=c.turn_id
                        WHERE c.measured_branch=st.id AND NOT q.from_space
                          AND (?2 IS NULL OR c.turn_id<>?2)
                        ORDER BY c.position DESC LIMIT 1)
                    ORDER BY s.version DESC LIMIT 1)
                ORDER BY i.position DESC LIMIT 1)
            FROM walk w CROSS JOIN session_state st ON st.id=w.next_state_id WHERE w.hit IS NULL)";
const MEASURED_CALL: &str = "FROM walk w CROSS JOIN session_turn_iteration i ON i.rowid=w.hit
            CROSS JOIN session_turn_state s ON s.id=i.session_turn_state_id CROSS JOIN session_turn_soul q ON q.id=s.session_turn_soul_id WHERE w.hit IS NOT NULL";

fn is_interrupted(cells: &mut Cells<'_>) -> rusqlite::Result<bool> {
    Ok(latest_turn_status(cells)? == Some(TurnStatus::Interrupted))
}

fn is_failed(cells: &mut Cells<'_>) -> rusqlite::Result<bool> {
    Ok(latest_turn_status(cells)? == Some(TurnStatus::Error))
}

/// The ordinal of an owner call and whether a later owner turn or call exists.
const AROUND: Columns<(u64, bool)> = columns!((
    "count(i.id) FILTER (WHERE (-c.depth,q.position,i.position) <= (-m.depth,?3,?4))",
    "max((-c.depth,q.position,coalesce(i.position,0)) > (-m.depth,?3,?4))",
));
pub(crate) const CALLS_AROUND: Select<(u64, bool)> = select!(
    CHAIN => AROUND,
    "FROM chain m CROSS JOIN chain c
     CROSS JOIN session_state st ON st.id=c.id
     CROSS JOIN session_turn_soul q ON q.session_state_id=c.id ",
    TURN_JOIN,
    " LEFT JOIN session_turn_iteration i ON i.session_turn_state_id=ts.id
     WHERE m.id=?2 AND NOT q.from_space AND (st.parent_state_id IS NOT NULL OR q.created_at>=st.created_at)"
);

/// The last measured call, and the branch of its turn.
struct MeasuredCall {
    input_tokens: u64,
    details: Option<StoredHealth>,
    turn: u64,
    iteration: u64,
    measured_at: u64,
    branch: String,
}

const MEASURED: Columns<MeasuredCall> = columns!(MeasuredCall {
    input_tokens: "i.input_tokens",
    details: "i.request_health" => stored_health,
    turn: "q.position",
    iteration: "i.position",
    measured_at: "i.created_at",
    branch: "q.session_state_id",
});
const LAST_OWN_CALL: Select<MeasuredCall> = select!(
    LAST_MEASUREMENT => MEASURED,
    MEASURED_CALL,
    " AND EXISTS (SELECT 1 FROM session_state st WHERE st.id=q.session_state_id
         AND (st.parent_state_id IS NOT NULL OR q.created_at>=st.created_at))"
);

fn health(db: &Connection, sid: &str) -> Result<Option<RequestHealth>> {
    let Some(last) = LAST_OWN_CALL.one(db, params![sid, Option::<String>::None])? else {
        return Ok(None);
    };
    // Positions start over on each branch. Empty later turns also age the reading.
    let around = params![sid, last.branch, last.turn, last.iteration];
    let (call, later) = CALLS_AROUND.one(db, around)?.unwrap_or_default();
    let mut saved = last.details.unwrap_or_default();
    if let Some(digest) = saved.roots_digest.take() {
        saved.roots = Some(crate::iterations::roots(db, &digest)?);
    }
    let folded = crate::turns::pressure_stale(db, sid)?;
    let measurement = Measurement {
        input_tokens: last.input_tokens,
        call,
        turn: last.turn,
        iteration: last.iteration,
        measured_at: last.measured_at,
        is_stale: folded || later,
        saved,
    };
    Ok(Some(measurement.health()))
}

impl SqliteStore {
    pub fn turn_latest_request_usage(&self, id: &str) -> vis_store::Result<Option<RequestUsage>> {
        const LATEST: Select<RequestUsage> = select!(
            columns!(RequestUsage {
                position: "position",
                input_tokens: "input_tokens"
            }),
            "FROM session_turn_iteration INDEXED BY idx_iteration_measured WHERE session_turn_state_id=(",
            LATEST_TURN,
            ") AND input_tokens>0 ORDER BY position DESC LIMIT 1"
        );
        self.read(|db| LATEST.one(db, [id]))
    }

    pub fn previous_session_request_usage(
        &self,
        sid: &str,
        current_turn: Option<&str>,
    ) -> vis_store::Result<Option<PreviousRequestUsage>> {
        const PREVIOUS: Columns<PreviousRequestUsage> = columns!(PreviousRequestUsage {
            last_request_tokens: "i.input_tokens",
            last_request_turn_id: "q.id",
            last_request_turn_position: "q.position",
            last_request_iteration: "i.position",
        });
        const LAST: Select<PreviousRequestUsage> =
            select!(LAST_MEASUREMENT => PREVIOUS, MEASURED_CALL);
        self.read(|db| LAST.one(db, params![sid, current_turn]))
    }
}

const TOTALS: Columns<UsageTotals> = columns!(UsageTotals {
    iteration_count: "count(*)",
    input_tokens: "coalesce(sum(i.input_tokens),0)",
    input_regular_tokens: "coalesce(sum(i.input_regular_tokens),0)",
    input_cache_write_tokens: "coalesce(sum(i.input_cache_write_tokens),0)",
    input_cache_read_tokens: "coalesce(sum(i.input_cache_read_tokens),0)",
    output_tokens: "coalesce(sum(i.output_tokens),0)",
    output_reasoning_tokens: "coalesce(sum(i.output_reasoning_tokens),0)",
    cost_usd: COST,
    prompt_cache_reusable_tokens: "coalesce(sum(i.prompt_cache_reusable_tokens),0)",
    prompt_cache_reused_tokens: "coalesce(sum(min(i.prompt_cache_reusable_tokens,i.input_cache_read_tokens)),0)",
    prompt_cache_sample_count: "coalesce(sum(i.prompt_cache_reusable_tokens>0),0)",
    prompt_cache_estimated_sample_count: "coalesce(sum(i.prompt_cache_reusable_tokens>0
        AND i.prompt_cache_continuity IN ('rewrite','cache-context-changed')),0)",
    prompt_cache_rebuild_count: "coalesce(sum(i.prompt_cache_continuity='rewrite'),0)",
    prompt_cache_expired_count: "coalesce(sum(i.prompt_cache_continuity='expired'),0)",
    tool_call_count: "coalesce(sum(i.tool_call_count),0)",
    tool_failure_count: "coalesce(sum(i.tool_failure_count),0)",
    fold_count: "coalesce(sum(i.fold_count),0)",
} with {
    turn_count: 0,
    duration_ms: 0,
    first_turn_at: None,
    last_turn_at: None,
    provider: None,
    model: None,
    health: None,
    subagents: None,
    extensions: None,
    cache_read_share_percent: None,
    reusable_prefix_coverage_percent: None,
    reusable_prefix_estimated: false,
    total_cost_usd: 0.0,
});
const TOTALS_OF_SESSION: Select<UsageTotals> = select!(SCOPE => TOTALS, CALLS);
/// The number of the turns, their time, and the start of the first and of the last one.
type Turns = (i64, i64, Option<i64>, Option<i64>);
const TURNS: Columns<Turns> = columns!((
    "count(*)",
    "coalesce(sum(duration_ms),0)",
    "min(created_at)",
    "max(created_at)",
));
const TURNS_OF_SESSION: Select<Turns> = select!(SCOPE => TURNS, "FROM eligible");
const ROUTE: Columns<(Option<String>, Option<String>)> =
    columns!(("llm_root_provider", "llm_root_model"));
const LAST_ROUTE: Select<(Option<String>, Option<String>)> = select!(
    SCOPE => ROUTE,
    "FROM eligible WHERE llm_root_model IS NOT NULL ORDER BY created_at DESC LIMIT 1"
);

const SUBAGENTS: Columns<SubagentUsage> = columns!(SubagentUsage {
    agent_count: "(SELECT count(*) FROM children)",
    active_count: "(SELECT count(*) FROM children WHERE status IN ('queued','running'))",
    iteration_count: "count(i.id)",
    input_tokens: "coalesce(sum(i.input_tokens),0)",
    output_tokens: "coalesce(sum(i.output_tokens),0)",
    cost_usd: COST,
});
const SUBAGENTS_OF_SESSION: Select<SubagentUsage> = select!(
    DESCENDANTS,
    ", children AS (SELECT a.session_id id,a.status,a.inherited_turns FROM tree t
        CROSS JOIN session_agent a ON a.session_id=t.id WHERE t.id<>?1),
     eligible AS (",
    CHILD_TURNS,
    " WHERE st.parent_state_id IS NOT NULL OR q.position>c.inherited_turns)" => SUBAGENTS,
    CALLS
);
const EXTENSIONS: Columns<ExtensionUsage> = columns!(ExtensionUsage {
    session_count: "(SELECT count(*) FROM children)",
    iteration_count: "count(i.id)",
    input_tokens: "coalesce(sum(i.input_tokens),0)",
    output_tokens: "coalesce(sum(i.output_tokens),0)",
    cost_usd: COST,
});
const EXTENSIONS_OF_SESSION: Select<ExtensionUsage> = select!(
    DESCENDANTS,
    ", children AS (SELECT t.id FROM tree t
        WHERE t.id<>?1 AND NOT EXISTS (SELECT 1 FROM session_agent WHERE session_id=t.id)),
     eligible AS (",
    CHILD_TURNS,
    " WHERE st.parent_state_id IS NOT NULL OR q.created_at>=st.created_at)" => EXTENSIONS,
    CALLS
);

impl UsageStore for SqliteStore {
    fn session_turn_stats(&self, sid: &str) -> vis_store::Result<Option<TurnStats>> {
        self.read(|db| STATS_BY_ID.one(db, [sid]))
    }

    fn all_session_turn_stats(
        &self,
        listed_only: bool,
    ) -> vis_store::Result<BTreeMap<String, TurnStats>> {
        let stats = if listed_only { LISTED_STATS } else { ALL_STATS };
        self.read(|db| Ok(stats.all(db, [])?.into_iter().collect()))
    }

    fn session_last_measurement(
        &self,
        sid: &str,
    ) -> vis_store::Result<Option<(i64, StoredHealth)>> {
        const DETAILS: Columns<(i64, Option<StoredHealth>)> =
            columns!(("i.input_tokens", "i.request_health" => stored_health));
        const LAST: Select<(i64, Option<StoredHealth>)> =
            select!(LAST_MEASUREMENT => DETAILS, MEASURED_CALL);
        self.read(|db| {
            let last = LAST.one(db, params![sid, Option::<String>::None])?;
            Ok(last.and_then(|(tokens, health)| Some((tokens, health?))))
        })
    }

    fn session_usage(
        &self,
        sid: &str,
        include_empty: bool,
    ) -> vis_store::Result<Option<UsageTotals>> {
        self.read(|db| {
            let turns = TURNS_OF_SESSION.one(db, [sid])?.unwrap_or_default();
            let (turn_count, duration_ms, first_turn_at, last_turn_at) = turns;
            if turn_count == 0 && !include_empty {
                return Ok(None);
            }
            let (provider, model) = LAST_ROUTE.one(db, [sid])?.unwrap_or_default();
            let mut usage = UsageTotals {
                turn_count,
                duration_ms,
                first_turn_at,
                last_turn_at,
                provider,
                model,
                ..TOTALS_OF_SESSION.one(db, [sid])?.unwrap_or_default()
            };
            usage.health = health(db, sid)?;
            usage.total_cost_usd = usage.cost_usd;
            Ok(Some(with_shares(usage)))
        })
    }

    fn session_subagent_usage(&self, sid: &str) -> vis_store::Result<Option<SubagentUsage>> {
        self.read(|db| {
            let usage = SUBAGENTS_OF_SESSION.one(db, [sid])?;
            Ok(usage.filter(|usage| usage.agent_count > 0))
        })
    }

    fn session_extension_usage(&self, sid: &str) -> vis_store::Result<Option<ExtensionUsage>> {
        self.read(|db| {
            let usage = EXTENSIONS_OF_SESSION.one(db, [sid])?;
            Ok(usage.filter(|usage| usage.session_count > 0))
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use rusqlite::StatementStatus::VmStep;
    use vis_contract::usage::{HealthRoot, SideCall, SideCallTokens};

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
        let warm = SideCall {
            created_at: 42,
            provider: "p".into(),
            model: "m".into(),
            tokens: SideCallTokens::new(0, 0),
            cost_usd: Some(0.125),
        };
        store
            .iteration_append(&NewIteration {
                turn_id: turn.clone(),
                tokens: Some(Tokens {
                    input: Some(12),
                    ..Default::default()
                }),
                cost_usd: Some(0.25),
                request_health: Some(StoredHealth {
                    roots: Some(vec![HealthRoot::new("/linked".into())]),
                    cache_warms: vec![warm.clone()],
                    ..StoredHealth::default()
                }),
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
        let health = usage.health.unwrap();
        assert_eq!(health.roots, Some(vec![HealthRoot::new("/linked".into())]));
        assert_eq!(health.cache_warms, Some(vec![warm]));
    }

    #[test]
    fn space_calls_do_not_measure_owner_context_but_count_in_usage() {
        let store = SqliteStore::memory().unwrap();
        let sid = store
            .session_create(&NewSession {
                root: "/work".into(),
                ..Default::default()
            })
            .unwrap();
        let measured = |from_space, input, limit| {
            let turn = store
                .turn_create(&NewTurn {
                    session_id: sid.clone(),
                    from_space,
                    status: Some(TurnStatus::Running),
                    ..Default::default()
                })
                .unwrap();
            store
                .iteration_append(&NewIteration {
                    turn_id: turn.clone(),
                    tokens: Some(Tokens {
                        input: Some(input),
                        ..Default::default()
                    }),
                    request_health: Some(StoredHealth {
                        model_input_limit: Some(limit),
                        ..Default::default()
                    }),
                    cost_usd: Some(0.125),
                    ..Default::default()
                })
                .unwrap();
            turn
        };
        measured(true, 23, 1000);
        assert_eq!(store.session_last_measurement(&sid).unwrap(), None);
        let space_only = store.session_usage(&sid, false).unwrap().unwrap();
        assert_eq!(space_only.input_tokens, 23);
        assert!(space_only.health.is_none());

        let owner = measured(false, 12, 100);
        let shared = measured(true, 45, 2000);
        let usage = store.session_usage(&sid, false).unwrap().unwrap();
        assert_eq!(usage.turn_count, 3);
        assert_eq!(usage.iteration_count, 3);
        assert_eq!(usage.input_tokens, 80);
        assert!((usage.cost_usd - 0.375).abs() < f64::EPSILON);
        let health = usage.health.unwrap();
        assert_eq!(health.last_request_tokens, 12);
        assert_eq!(health.model_input_limit, Some(100));
        assert_eq!(health.call, 1);
        assert!(!health.stale);

        let (tokens, measurement) = store.session_last_measurement(&sid).unwrap().unwrap();
        assert_eq!(tokens, 12);
        assert_eq!(measurement.model_input_limit, Some(100));
        assert_eq!(
            store
                .previous_session_request_usage(&sid, None)
                .unwrap()
                .unwrap()
                .last_request_turn_id,
            owner
        );
        assert_eq!(
            store
                .turn_latest_request_usage(&shared)
                .unwrap()
                .unwrap()
                .input_tokens,
            45
        );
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
        let health = StoredHealth {
            model_input_limit: Some(100),
            ..StoredHealth::default()
        };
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
