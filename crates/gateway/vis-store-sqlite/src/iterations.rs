use crate::columns::{Cells, Columns, Select, columns, select};
use crate::types::*;
use crate::{
    Result, SqliteStore,
    messages::STEP_INPUT,
    new_id, now_ms, one, packed_json, payload, rows, turn_status,
    turns::{latest_run, latest_turn},
};
use rusqlite::{Connection, params};
use serde::Deserialize;
use std::collections::{BTreeMap, BTreeSet, btree_map::Entry};
use vis_codec::etag::sha256_hex;
use vis_contract::{
    calls::StoredCall,
    council::{CouncilOrigin, CouncilPublication},
    foreign,
    open::fitting_rows,
    steps::StepUserInput,
    usage::{HealthRoot, StoredHealth},
};

fn link_council_source(
    db: &Connection,
    publications: &[CouncilPublication],
    turn: &str,
    state: &TurnStateId,
    iteration: &str,
) -> Result<()> {
    let ids: BTreeSet<_> = publications.iter().map(|entry| entry.entry_id).collect();
    for id in ids {
        let source: Option<CouncilOrigin> = one(
            db,
            "SELECT source_ref FROM council_entry WHERE id=?1 AND source='host'",
            [id],
            |r| Cells::new(r).json(),
        )?
        .flatten();
        if let Some(mut source) = source
            && source.session_turn_soul_id.as_deref() == Some(turn)
            && source.session_turn_state_id.as_deref() == Some(state.as_str())
        {
            source.session_turn_iteration_id = Some(iteration.into());
            db.execute(
                "UPDATE council_entry SET source_ref=?1 WHERE id=?2",
                params![payload::pack(&source)?, id],
            )?;
        }
    }
    Ok(())
}

/// A saved model call. Each query gives `?1`: whether the reader wants the request health.
const ITERATION: Columns<Iteration> = columns!(Iteration {
    id: "i.id",
    position: "i.position",
    status: "i.status" => turn_status,
    created_at: "i.created_at",
    code: "i.code",
    forms: "i.code,i.tool_calls" => calls,
    thinking: "i.llm_thinking",
    assistant_prose: "i.llm_assistant_prose" => prose,
    duration_ms: "i.eval_duration_ms",
    llm_full_duration_ms: "i.llm_full_duration_ms",
    finished_at: "i.finished_at",
    user_input: STEP_INPUT => user_input,
    request_health: "CASE WHEN ?1 THEN i.request_health END" => health,
    provider: "i.llm_actual_provider",
    model: "i.llm_actual_model",
    llm_selected_provider: "i.llm_selected_provider",
    llm_selected_model: "i.llm_selected_model",
    llm_actual_provider: "i.llm_actual_provider",
    llm_actual_model: "i.llm_actual_model",
    is_llm_fallback: "i.is_llm_fallback",
    is_returned_empty_code: "i.is_llm_returned_empty_code",
    input_tokens: "coalesce(i.input_tokens,0)",
    input_regular_tokens: "coalesce(i.input_regular_tokens,0)",
    input_cache_write_tokens: "coalesce(i.input_cache_write_tokens,0)",
    input_cache_read_tokens: "coalesce(i.input_cache_read_tokens,0)",
    output_tokens: "coalesce(i.output_tokens,0)",
    output_reasoning_tokens: "coalesce(i.output_reasoning_tokens,0)",
    cost_usd: "coalesce(i.cost_usd,0.0)",
    prompt_cache_reusable_tokens: "i.prompt_cache_reusable_tokens",
    prompt_cache_continuity: "i.prompt_cache_continuity",
} with { kind: "iteration".into(), llm_routing: None });
const OF_STATE: Select<Iteration> = select!(
    ITERATION,
    "FROM session_turn_iteration i WHERE i.session_turn_state_id=?2 ORDER BY i.position"
);
const BY_ID: Select<Iteration> = select!(
    ITERATION,
    "FROM session_turn_iteration i WHERE i.id IN (SELECT value FROM json_each(?2))"
);

/// The calls of a model call. `code` has the code of the only one.
fn calls(cells: &mut Cells<'_>) -> rusqlite::Result<Vec<StoredCall>> {
    let code = cells.text()?.unwrap_or_default();
    let mut calls = cells.packed(StoredCall::read_all)?.unwrap_or_default();
    if let [call] = calls.as_mut_slice() {
        call.src.get_or_insert_with(|| code.to_owned());
    }
    Ok(calls)
}

fn prose(cells: &mut Cells<'_>) -> rusqlite::Result<Option<String>> {
    let prose = cells.text()?.filter(|text| !text.trim().is_empty());
    Ok(prose.map(str::to_owned))
}

fn route(provider: Option<String>, model: Option<String>) -> Option<ModelRoute> {
    (provider.is_some() || model.is_some()).then_some(ModelRoute { provider, model })
}

fn routing_summary(
    selected: Option<ModelRoute>,
    actual: Option<ModelRoute>,
    fallback: bool,
) -> Option<Routing> {
    (selected.is_some() || actual.is_some() || fallback).then_some(Routing {
        selected,
        actual,
        fallback,
    })
}

/// The five columns of a route.
fn routing(cells: &mut Cells<'_>) -> rusqlite::Result<Option<Routing>> {
    let selected = route(cells.get()?, cells.get()?);
    let actual = route(cells.get()?, cells.get()?);
    Ok(routing_summary(selected, actual, cells.get()?))
}

/// The request health of a step. A row that is not an object reads as empty.
pub(crate) fn health(cells: &mut Cells<'_>) -> rusqlite::Result<Option<StoredHealth>> {
    cells.parse(foreign::read)
}

/// The roots of a digest. Equal roots of many steps are one row.
pub(crate) fn roots(db: &Connection, digest: &str) -> Result<Vec<HealthRoot>> {
    #[derive(Deserialize)]
    #[serde(transparent)]
    struct Saved(#[serde(deserialize_with = "fitting_rows")] Vec<HealthRoot>);
    let saved = one(
        db,
        "SELECT roots FROM request_roots WHERE digest=?1",
        [digest],
        |r| Cells::new(r).json::<Saved>(),
    )?;
    Ok(saved.flatten().map_or_else(Vec::new, |saved| saved.0))
}

fn add_details(db: &Connection, iterations: &mut [Iteration]) -> Result<()> {
    let mut known = BTreeMap::new();
    for it in iterations {
        if let Some(health) = &mut it.request_health
            && let Some(digest) = health.roots_digest.take()
        {
            let shared = match known.entry(digest) {
                Entry::Occupied(shared) => shared.into_mut(),
                Entry::Vacant(place) => {
                    let shared = roots(db, place.key())?;
                    place.insert(shared)
                }
            };
            health.roots = Some(shared.clone());
        }
        it.llm_routing = routing_summary(
            route(
                it.llm_selected_provider.clone(),
                it.llm_selected_model.clone(),
            ),
            route(it.provider.clone(), it.model.clone()),
            it.is_llm_fallback,
        );
    }
    Ok(())
}

fn in_state(
    db: &Connection,
    id: &TurnStateId,
    options: IterationReadOptions,
) -> Result<Vec<Iteration>> {
    let mut found = OF_STATE.all(db, params![options.request_health, id.as_str()])?;
    add_details(db, &mut found)?;
    Ok(found)
}

pub(crate) fn latest_for_turn(
    db: &Connection,
    id: &str,
    options: IterationReadOptions,
) -> Result<Vec<Iteration>> {
    latest_turn(db, id)?.map_or_else(|| Ok(Vec::new()), |state| in_state(db, &state, options))
}

fn request_health(db: &Connection, input: &NewIteration) -> Result<Option<String>> {
    let Some(mut health) = input.request_health.clone() else {
        return Ok(None);
    };
    let tokens = input.tokens.as_ref().and_then(|tokens| tokens.input);
    if tokens.unwrap_or_default() <= 0 {
        // Without a measured input only what happened beside the call has a meaning.
        let beside = StoredHealth {
            cache_warms: health.cache_warms,
            fold_events: health.fold_events,
            ..StoredHealth::default()
        };
        let is_empty = beside == StoredHealth::default();
        return (!is_empty).then(|| payload::pack(&beside)).transpose();
    }
    if let Some(roots) = health.roots.take_if(|roots| !roots.is_empty()) {
        let roots = payload::pack(&roots)?;
        let digest = sha256_hex(roots.as_ref());
        db.execute(
            "INSERT INTO request_roots(digest,roots) VALUES (?1,?2) ON CONFLICT(digest) DO NOTHING",
            params![digest, roots],
        )?;
        health.roots_digest = Some(digest);
    }
    Ok(Some(payload::pack(&health)?))
}

/// The position of the next model call. A step that a stop left without a saved call gets an
/// empty row first, so that `t1/i2` names one step in every table.
fn next_position(db: &Connection, state: &TurnStateId, step: Option<i64>, now: i64) -> Result<i64> {
    let mut next = one(
        db,
        "SELECT coalesce(max(position),0)+1 FROM session_turn_iteration WHERE session_turn_state_id=?1",
        [state.as_str()],
        |r| r.get::<_, i64>(0),
    )?
    .unwrap_or(1);
    while step.is_some_and(|step| next < step) {
        crate::execute_cached(
            db,
            "INSERT INTO session_turn_iteration(id,session_turn_state_id,position,status,code,created_at,finished_at)
             VALUES(?1,?2,?3,'interrupted','',?4,?4)",
            params![new_id(db)?, state.as_str(), next, now],
        )?;
        next += 1;
    }
    Ok(next)
}

impl SqliteStore {
    fn append_iteration(
        &self,
        input: &NewIteration,
        packed: &PackedForms,
        expected: Option<&TurnStateId>,
        replay: Option<&ReplayStep>,
    ) -> vis_store::Result<Option<String>> {
        let prose = input.assistant_prose.as_deref().unwrap_or_default().trim();
        let thinking = input.thinking.as_deref().unwrap_or_default().trim();
        let tokens = input.tokens.clone().unwrap_or_default();
        let routing = input.llm_routing.as_ref();
        let selected = routing.and_then(|r| r.selected.as_ref());
        let actual = routing.and_then(|r| r.actual.as_ref());
        let status = if input.answer.is_none() && input.error.is_some() {
            TurnStatus::Error
        } else {
            TurnStatus::Done
        };
        self.write_scoped(|db| {
            let now=now_ms();
            let id=input.id.clone().map_or_else(||new_id(db),Ok)?;
            let Some(run)=latest_run(db,&input.turn_id)?.filter(|run|run.accepts(expected)) else{return Ok((None,None))};
            let state=run.state;
            let health=request_health(db,input)?;
            let published = &input.council_publications;
            let publications = (!published.is_empty()).then(|| payload::pack(published)).transpose()?;
            // The first routed step names the turn's route at once, so a restart keeps its account.
            if let Some(actual)=actual.filter(|r|r.provider.is_some()) {
                crate::execute_cached(db, "UPDATE session_turn_state SET llm_root_provider=?2,llm_root_model=?3,llm_root_account=?4
                    WHERE id=?1 AND NOT EXISTS(SELECT 1 FROM session_turn_iteration WHERE session_turn_state_id=?1 AND llm_actual_provider IS NOT NULL)",
                    params![state.as_str(),actual.provider,actual.model,input.llm_account])?;
            }
            let position=next_position(db,&state,input.step_position,now)?;
            crate::execute_cached(db, "INSERT INTO session_turn_iteration (id,session_turn_state_id,position,status,code,tool_calls,llm_thinking,llm_assistant_prose,
                created_at,finished_at,eval_duration_ms,llm_full_duration_ms,input_tokens,input_regular_tokens,input_cache_write_tokens,input_cache_read_tokens,output_tokens,output_reasoning_tokens,cost_usd,
                llm_selected_provider,llm_selected_model,llm_actual_provider,llm_actual_model,is_llm_fallback,is_llm_returned_empty_code,
                council_publications,request_health,prompt_cache_reusable_tokens,prompt_cache_continuity,
                tool_call_count,tool_failure_count,fold_count)
                VALUES(?1,?2,?31,?3,?4,?5,?6,?7,
                ?8,?8,?9,?10,?11,?12,?13,?14,?15,?16,?17,?18,?19,?20,?21,?22,?23,?24,?25,?26,?27,?28,?29,?30)",
                params![id,state.as_str(),status.as_str(),packed.code,packed.forms.as_ref().map(packed_json::column),thinking,prose,now,input.duration_ms,input.llm_full_duration_ms.unwrap_or_default(),
                    tokens.input,tokens.regular(),tokens.cache_created,tokens.cached,tokens.output,tokens.reasoning,input.cost_usd,
                    selected.and_then(|r|r.provider.as_ref()),selected.and_then(|r|r.model.as_ref()),actual.and_then(|r|r.provider.as_ref()),actual.and_then(|r|r.model.as_ref()),
                    routing.is_some_and(|r|r.fallback),input.returned_empty_code,publications,health,
                    input.prompt_cache_reusable_tokens,input.prompt_cache_continuity,packed.calls,packed.failures,packed.folds,
                    position])?;
            // A running turn sums its steps as they land, so readers see live totals.
            let warm_cost = cache_warm_cost(input.request_health.as_ref());
            let step_cost = input.cost_usd.filter(|cost| cost.is_finite() && *cost >= 0.0).unwrap_or_default();
            crate::execute_cached(db, "UPDATE session_turn_state SET iteration_count=coalesce(iteration_count,0)+1,
                input_tokens=coalesce(input_tokens,0)+?2,input_regular_tokens=coalesce(input_regular_tokens,0)+?3,
                input_cache_write_tokens=coalesce(input_cache_write_tokens,0)+?4,input_cache_read_tokens=coalesce(input_cache_read_tokens,0)+?5,
                output_tokens=coalesce(output_tokens,0)+?6,output_reasoning_tokens=coalesce(output_reasoning_tokens,0)+?7,
                total_cost_usd=coalesce(total_cost_usd,0)+?8 WHERE id=?1 AND status='running'",
                params![state.as_str(),tokens.input.unwrap_or_default(),tokens.regular(),tokens.cache_created.unwrap_or_default(),tokens.cached.unwrap_or_default(),
                    tokens.output.unwrap_or_default(),tokens.reasoning.unwrap_or_default(),step_cost+warm_cost])?;
            crate::messages::deliver(db,&input.turn_id,&id,input.user_input.as_deref().unwrap_or_default(),now)?;
            crate::attachments::insert_batch(db,&input.turn_id,Some(&id),&input.attachments,now)?;
            if let Some(position) = input.step_position {
                crate::steps::link(db, &state, position, Some(&id))?;
            }
            link_council_source(db, published, &input.turn_id, &state, &id)?;
            if let Some(replay) = replay { crate::aggregates::put_replay(db, replay)?; }
            Ok((Some(id), Some(run.owner.into())))
        })
    }

    pub fn iterations_exact(
        &self,
        ids: &[String],
        options: IterationReadOptions,
    ) -> vis_store::Result<BTreeMap<String, Iteration>> {
        self.read(|db| {
            let mut found = BTreeMap::new();
            for batch in ids.chunks(500) {
                let mut iterations = BY_ID.all(
                    db,
                    params![options.request_health, serde_json::to_string(batch)?],
                )?;
                add_details(db, &mut iterations)?;
                found.extend(iterations.into_iter().map(|it| (it.id.clone(), it)));
            }
            Ok(found)
        })
    }
}

/// Cache warm cost that a step's request health carries.
fn cache_warm_cost(health: Option<&StoredHealth>) -> f64 {
    let warms = health.map_or(&[][..], |health| &health.cache_warms);
    let costs = warms.iter().filter_map(|warm| warm.cost_usd);
    let cost = costs
        .filter(|cost| cost.is_finite() && *cost >= 0.0)
        .sum::<f64>();
    if cost.is_finite() { cost } else { 0.0 }
}

const OF_TURN: Columns<(String, Iteration)> =
    columns!(("wanted.turn", ITERATION.list => ITERATION.read));
/// The latest attempt of each turn in the JSON array `?2`, from the newest `?3` model calls on and
/// back to the last call with text. All calls when `?3` is 0.
const OF_TURNS: Select<(String, Iteration)> = select!(
    "WITH latest AS MATERIALIZED (SELECT value turn,(SELECT id FROM session_turn_state
         WHERE session_turn_soul_id=value ORDER BY version DESC LIMIT 1) state FROM json_each(?2)),
     wanted AS MATERIALIZED (SELECT turn,state,CASE WHEN ?3<1 THEN 0 ELSE coalesce(
         (SELECT o.position FROM session_turn_iteration o WHERE o.session_turn_state_id=state
          AND o.position<=(SELECT position FROM session_turn_iteration
              WHERE session_turn_state_id=state ORDER BY position DESC LIMIT 1 OFFSET ?3-1)
          AND (trim(o.llm_assistant_prose,char(9,10,11,12,13,32))<>''
               OR EXISTS(SELECT 1 FROM session_message m WHERE m.iteration_id=o.id))
          ORDER BY o.position DESC LIMIT 1),0) END first FROM latest)" => OF_TURN,
    "FROM wanted CROSS JOIN session_turn_iteration i ON i.session_turn_state_id=wanted.state
     WHERE i.position>=wanted.first ORDER BY i.position"
);

pub(crate) fn turns_iterations_on(
    db: &Connection,
    ids: &[String],
    options: IterationReadOptions,
    newest: Option<usize>,
) -> Result<BTreeMap<String, Vec<Iteration>>> {
    let newest = newest.map_or(0, |count| i64::try_from(count).unwrap_or(i64::MAX));
    let mut found: BTreeMap<String, Vec<Iteration>> =
        ids.iter().map(|id| (id.clone(), Vec::new())).collect();
    for batch in ids.chunks(500) {
        let requested = serde_json::to_string(batch)?;
        let data = OF_TURNS.all(db, params![options.request_health, requested, newest])?;
        let (turns, mut iterations): (Vec<_>, Vec<_>) = data.into_iter().unzip();
        add_details(db, &mut iterations)?;
        for (id, it) in turns.into_iter().zip(iterations) {
            let group = found.entry(id).or_default();
            if group.last().is_none_or(|prev| prev.position < it.position) {
                group.push(it);
            }
        }
    }
    Ok(found)
}

const REPLAY: Columns<ReplayIteration> = columns!(ReplayIteration {
    position: "i.position",
    forms: "i.code,i.tool_calls" => calls,
    assistant_prose: "i.llm_assistant_prose" => prose,
    user_input: STEP_INPUT => delivered,
} with { is_unfinished: false });
const REPLAY_OF_TURN: Columns<(String, ReplayIteration)> =
    columns!(("wanted.value", REPLAY.list => REPLAY.read));
const LATEST_CALLS: &str = "FROM json_each(?1) wanted JOIN session_turn_iteration i ON i.session_turn_state_id=(
        SELECT id FROM session_turn_state WHERE session_turn_soul_id=wanted.value ORDER BY version DESC LIMIT 1)";
const REPLAY_OF_TURNS: Select<(String, ReplayIteration)> = select!(
    REPLAY_OF_TURN,
    LATEST_CALLS,
    " WHERE i.tool_calls IS NOT NULL OR i.llm_assistant_prose<>''
      OR EXISTS(SELECT 1 FROM session_message m WHERE m.iteration_id=i.id)"
);

/// Read what a later model request replays of the latest attempt: each saved model call,
/// and each step that the turn left before its model call was saved.
pub(crate) fn replay_iterations_on(
    db: &Connection,
    ids: &[String],
) -> Result<BTreeMap<String, Vec<ReplayIteration>>> {
    let mut found = crate::steps::unfinished_on(db, ids)?;
    for batch in ids.chunks(500) {
        let requested = serde_json::to_string(batch)?;
        for (id, step) in REPLAY_OF_TURNS.all(db, [requested])? {
            found.entry(id).or_default().push(step);
        }
    }
    Ok(in_order(found))
}

/// The messages of a step. The column holds the JSON of `StepUserInput`.
pub(crate) fn user_input(cells: &mut Cells<'_>) -> rusqlite::Result<Option<Vec<StepUserInput>>> {
    cells.rows_or(StepUserInput::read)
}

fn delivered(cells: &mut Cells<'_>) -> rusqlite::Result<Vec<StepUserInput>> {
    Ok(user_input(cells)?.unwrap_or_default())
}

const DELIVERED: Columns<ReplayIteration> = columns!(ReplayIteration {
    position: "i.position",
    user_input: STEP_INPUT => delivered,
} with { forms: Vec::new(), assistant_prose: None, is_unfinished: false });
const DELIVERED_OF_TURN: Columns<(String, ReplayIteration)> =
    columns!(("wanted.value", DELIVERED.list => DELIVERED.read));
const DELIVERED_OF_TURNS: Select<(String, ReplayIteration)> = select!(
    DELIVERED_OF_TURN,
    LATEST_CALLS,
    " WHERE EXISTS(SELECT 1 FROM session_message m WHERE m.iteration_id=i.id)"
);

/// Read the messages that the user sent into each turn, without code or output.
pub(crate) fn delivered_input_on(
    db: &Connection,
    ids: &[String],
) -> Result<BTreeMap<String, Vec<ReplayIteration>>> {
    let mut found = crate::steps::unfinished_on(db, ids)?;
    for step in found.values_mut().flatten() {
        step.forms.clear();
        step.assistant_prose = None;
    }
    for batch in ids.chunks(500) {
        let requested = serde_json::to_string(batch)?;
        for (id, step) in DELIVERED_OF_TURNS.all(db, [requested])? {
            found.entry(id).or_default().push(step);
        }
    }
    Ok(in_order(found))
}

fn in_order(
    mut found: BTreeMap<String, Vec<ReplayIteration>>,
) -> BTreeMap<String, Vec<ReplayIteration>> {
    for steps in found.values_mut() {
        steps.sort_by_key(|step| step.position);
    }
    found
}

/// The counters and the route of a model call, without its payload columns.
const USAGE: Columns<IterationUsage> = columns!(IterationUsage {
    id: "i.id",
    position: "i.position",
    status: "i.status" => turn_status,
    input_tokens: "coalesce(i.input_tokens,0)",
    input_cache_write_tokens: "coalesce(i.input_cache_write_tokens,0)",
    input_cache_read_tokens: "coalesce(i.input_cache_read_tokens,0)",
    output_tokens: "coalesce(i.output_tokens,0)",
    output_reasoning_tokens: "coalesce(i.output_reasoning_tokens,0)",
    cost_usd: "coalesce(i.cost_usd,0.0)",
    cache_warm_cost_usd: "(SELECT coalesce(sum(json_extract(w.value,'$.cost-usd')),0)
        FROM json_each(i.request_health,'$.cache-warms') w)",
    finished_at: "i.finished_at",
    llm_full_duration_ms: "i.llm_full_duration_ms",
    llm_routing: "i.llm_selected_provider,i.llm_selected_model,i.llm_actual_provider,i.llm_actual_model,
        i.is_llm_fallback" => routing,
});
const LATEST_STATES: &str = "s.session_turn_soul_id IN (SELECT value FROM json_each(?1)) AND s.version=(
        SELECT max(x.version) FROM session_turn_state x WHERE x.session_turn_soul_id=s.session_turn_soul_id)";
const USAGE_OF_TURN: Columns<(String, IterationUsage)> =
    columns!(("s.session_turn_soul_id", USAGE.list => USAGE.read));
const USAGE_OF_TURNS: Select<(String, IterationUsage)> = select!(
    USAGE_OF_TURN,
    "FROM session_turn_state s JOIN session_turn_iteration i ON i.session_turn_state_id=s.id WHERE ",
    LATEST_STATES,
    " ORDER BY i.position"
);

const MEASURES: Columns<TurnMeasures> = columns!(TurnMeasures {
    input_tokens: "CAST(total(max(input_tokens,0)) AS INTEGER)",
    model_ms: "CAST(total(llm_full_duration_ms) FILTER (WHERE llm_full_duration_ms>0) AS INTEGER)",
    model_output_tokens: "CAST(total(max(output_tokens,0)) FILTER (WHERE llm_full_duration_ms>0) AS INTEGER)",
} with { last: None });
const MEASURES_OF_STATE: Select<TurnMeasures> = select!(
    MEASURES,
    "FROM session_turn_iteration WHERE session_turn_state_id=?1"
);
const LAST_MEASURED: Columns<(u64, Option<StoredHealth>)> =
    columns!(("input_tokens", "request_health" => health));
const LAST_MEASURED_OF_STATE: Select<(u64, Option<StoredHealth>)> = select!(
    LAST_MEASURED,
    "FROM session_turn_iteration WHERE session_turn_state_id=?1 AND input_tokens>0
     ORDER BY position DESC LIMIT 1"
);

const META: Columns<IterationMeta> = columns!(IterationMeta {
    id: "i.id",
    position: "i.position",
    status: "i.status" => turn_status,
    created_at: "i.created_at",
    provider: "i.llm_actual_provider",
    model: "i.llm_actual_model",
    is_local_command_candidate: "i.llm_actual_provider IS NULL
        AND ltrim(i.code,char(9)||char(10)||char(13)||' ') LIKE '/%'",
    replay_revision: "coalesce(r.revision,(SELECT revision FROM session_turn_replay_revision WHERE id=-1))",
});
const META_OF_TURN: Columns<(String, IterationMeta)> =
    columns!(("s.session_turn_soul_id", META.list => META.read));
const META_OF_TURNS: Select<(String, IterationMeta)> = select!(
    META_OF_TURN,
    "FROM session_turn_iteration i JOIN session_turn_state s ON s.id=i.session_turn_state_id
     LEFT JOIN session_turn_replay_revision r ON r.turn_state_id=s.id WHERE ",
    LATEST_STATES,
    " ORDER BY i.position"
);

impl IterationStore for SqliteStore {
    fn iteration_append(&self, input: &NewIteration) -> vis_store::Result<String> {
        self.append_iteration(input, &PackedForms::new(input)?, None, None)?
            .ok_or(Error::Invalid("turn-not-found"))
    }

    fn iteration_append_run(
        &self,
        input: &NewIteration,
        state: &TurnStateId,
    ) -> vis_store::Result<Option<String>> {
        self.append_iteration(input, &PackedForms::new(input)?, Some(state), None)
    }

    /// Commit the model replay data with the client-visible iteration.
    fn iteration_append_checkpoint(
        &self,
        input: &NewIteration,
        forms: &PackedForms,
        state: &TurnStateId,
        replay: &ReplayStep,
    ) -> vis_store::Result<Option<String>> {
        self.append_iteration(input, forms, Some(state), Some(replay))
    }

    fn turn_iterations(
        &self,
        id: &str,
        options: IterationReadOptions,
    ) -> vis_store::Result<Vec<Iteration>> {
        self.read(|db| latest_for_turn(db, id, options))
    }

    fn turns_iterations(
        &self,
        ids: &[String],
        options: IterationReadOptions,
        newest: Option<usize>,
    ) -> vis_store::Result<BTreeMap<String, Vec<Iteration>>> {
        self.read(|db| turns_iterations_on(db, ids, options, newest))
    }

    /// Latest-attempt counters and routing, without reading payload columns.
    fn turns_iteration_usage(
        &self,
        ids: &[String],
    ) -> vis_store::Result<BTreeMap<String, Vec<IterationUsage>>> {
        let mut result = ids
            .iter()
            .map(|id| (id.clone(), Vec::new()))
            .collect::<BTreeMap<_, _>>();
        if ids.is_empty() {
            return Ok(result);
        }
        let ids = serde_json::to_string(ids)?;
        self.read(|db| {
            for (id, step) in USAGE_OF_TURNS.all(db, [ids])? {
                result.entry(id).or_default().push(step);
            }
            Ok(result)
        })
    }

    fn turn_measures(&self, id: &str) -> vis_store::Result<TurnMeasures> {
        self.read(|db| {
            let Some(state) = latest_turn(db, id)? else {
                return Ok(TurnMeasures::default());
            };
            let measures = MEASURES_OF_STATE.one(db, [state.as_str()])?;
            let last = LAST_MEASURED_OF_STATE.one(db, [state.as_str()])?;
            Ok(TurnMeasures {
                last: last.and_then(|(input, health)| Some((input, health?))),
                ..measures.unwrap_or_default()
            })
        })
    }

    fn turns_block_counts(
        &self,
        ids: &[String],
    ) -> vis_store::Result<BTreeMap<String, BlockCounts>> {
        self.read(|db| {
            let mut found: BTreeMap<String, BlockCounts> =
                ids.iter().map(|id| (id.clone(), BlockCounts::default())).collect();
            for batch in ids.chunks(500) {
                let counted = rows(
                    db,
                    "SELECT s.session_turn_soul_id,
                        coalesce(sum(CASE WHEN i.tool_calls IS NULL THEN 0 ELSE max(i.tool_call_count,1) END),0),
                        coalesce(sum(i.tool_failure_count),0)
                     FROM session_turn_state s JOIN session_turn_iteration i ON i.session_turn_state_id=s.id
                     WHERE s.session_turn_soul_id IN (SELECT value FROM json_each(?1)) AND s.version=(SELECT max(x.version) FROM session_turn_state x WHERE x.session_turn_soul_id=s.session_turn_soul_id)
                     GROUP BY s.session_turn_soul_id",
                    [serde_json::to_string(batch)?],
                    |r| Ok((r.get::<_, String>(0)?, BlockCounts { blocks: r.get(1)?, failed: r.get(2)? })),
                )?;
                found.extend(counted);
            }
            Ok(found)
        })
    }

    fn iterations_meta(
        &self,
        ids: &[String],
    ) -> vis_store::Result<BTreeMap<String, Vec<IterationMeta>>> {
        self.read(|db| {
            let mut found: BTreeMap<String, Vec<IterationMeta>> =
                ids.iter().map(|id| (id.clone(), Vec::new())).collect();
            for batch in ids.chunks(500) {
                for (turn, it) in META_OF_TURNS.all(db, [serde_json::to_string(batch)?])? {
                    let group = found.entry(turn).or_default();
                    if group.last().is_none_or(|prev| prev.position < it.position) {
                        group.push(it);
                    }
                }
            }
            Ok(found)
        })
    }
}
