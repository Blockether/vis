use crate::one;
use crate::types::*;
use crate::{
    Result, SqliteStore, blob_text, json_col, new_id, now_ms, packed_json, payload, rows,
    turns::latest_turn,
};
use rusqlite::{Connection, Row, params};
use serde_json::Value;
use std::collections::{BTreeMap, BTreeSet};
use vis_codec::etag::sha256_hex;

fn link_council_source(
    db: &Connection,
    publications: &Value,
    turn: &str,
    state: &str,
    iteration: &str,
) -> Result<()> {
    let ids: BTreeSet<_> = publications
        .as_array()
        .into_iter()
        .flatten()
        .filter_map(|row| row["entry_id"].as_i64())
        .collect();
    for id in ids {
        let source = one(
            db,
            "SELECT source_ref FROM council_entry WHERE id=?1 AND source='host'",
            [id],
            |r| json_col(r, "source_ref"),
        )?
        .flatten();
        if let Some(mut source) = source
            && source["session_turn_soul_id"] == turn
            && source["session_turn_state_id"] == state
        {
            source["session_turn_iteration_id"] = iteration.into();
            db.execute(
                "UPDATE council_entry SET source_ref=?1 WHERE id=?2",
                params![payload::pack(&source)?, id],
            )?;
        }
    }
    Ok(())
}

const DISPLAY:&str="i.id,i.session_turn_state_id,i.position,i.status,i.created_at,i.finished_at,i.code,i.tool_calls,i.user_input,
    i.council_publications,i.llm_thinking,i.llm_assistant_prose,i.eval_duration_ms,i.llm_full_duration_ms,
    i.llm_selected_provider,i.llm_selected_model,i.llm_actual_provider,i.llm_actual_model,i.is_llm_fallback,i.is_llm_returned_empty_code,
    i.input_tokens,i.input_regular_tokens,i.input_cache_write_tokens,i.input_cache_read_tokens,i.output_tokens,i.output_reasoning_tokens,i.cost_usd,
    i.prompt_cache_reusable_tokens,i.prompt_cache_continuity";

fn iteration_forms(r: &Row<'_>, code: &str) -> rusqlite::Result<Option<Vec<Value>>> {
    let mut forms = packed_json::json(r, "tool_calls")?.and_then(|value| {
        if let Value::Array(forms) = value {
            Some(forms)
        } else {
            None
        }
    });
    if let Some(forms) = &mut forms
        && forms.len() == 1
        && let Some(form) = forms.first_mut().and_then(Value::as_object_mut)
    {
        form.entry("src")
            .or_insert_with(|| Value::String(code.to_owned()));
    }
    Ok(forms)
}

fn assistant_prose(r: &Row<'_>) -> rusqlite::Result<Option<String>> {
    Ok(blob_text(r, "llm_assistant_prose")?.filter(|s| !s.trim().is_empty()))
}

fn iteration(r: &Row<'_>) -> rusqlite::Result<Iteration> {
    let code = blob_text(r, "code")?.unwrap_or_default();
    let forms = iteration_forms(r, &code)?;
    let assistant_prose = assistant_prose(r)?;
    let provider: Option<String> = r.get("llm_actual_provider")?;
    let model: Option<String> = r.get("llm_actual_model")?;
    Ok(Iteration {
        id: r.get("id")?,
        kind: "iteration".into(),
        position: r.get("position")?,
        status: crate::turn_status(r, "status")?,
        created_at: r.get("created_at")?,
        code,
        forms,
        thinking: blob_text(r, "llm_thinking")?,
        assistant_prose,
        duration_ms: r.get("eval_duration_ms")?,
        llm_full_duration_ms: r.get("llm_full_duration_ms")?,
        finished_at: r.get("finished_at")?,
        user_input: json_col(r, "user_input")?,
        council_publications: json_col(r, "council_publications")?,
        request_health: json_col(r, "request_health")?,
        llm_actual_provider: provider.clone(),
        llm_actual_model: model.clone(),
        provider,
        model,
        llm_selected_provider: r.get("llm_selected_provider")?,
        llm_selected_model: r.get("llm_selected_model")?,
        llm_routing: None,
        is_llm_fallback: r.get("is_llm_fallback")?,
        is_returned_empty_code: r.get("is_llm_returned_empty_code")?,
        input_tokens: r.get::<_, Option<i64>>("input_tokens")?.unwrap_or_default(),
        input_regular_tokens: r
            .get::<_, Option<i64>>("input_regular_tokens")?
            .unwrap_or_default(),
        input_cache_write_tokens: r
            .get::<_, Option<i64>>("input_cache_write_tokens")?
            .unwrap_or_default(),
        input_cache_read_tokens: r
            .get::<_, Option<i64>>("input_cache_read_tokens")?
            .unwrap_or_default(),
        output_tokens: r
            .get::<_, Option<i64>>("output_tokens")?
            .unwrap_or_default(),
        output_reasoning_tokens: r
            .get::<_, Option<i64>>("output_reasoning_tokens")?
            .unwrap_or_default(),
        cost_usd: r.get::<_, Option<f64>>("cost_usd")?.unwrap_or_default(),
        prompt_cache_reusable_tokens: r.get("prompt_cache_reusable_tokens")?,
        prompt_cache_continuity: r.get("prompt_cache_continuity")?,
    })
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

fn add_details(db: &Connection, iterations: &mut [Iteration]) -> Result<()> {
    if iterations.is_empty() {
        return Ok(());
    }
    let mut roots = BTreeMap::new();
    for batch in iterations.chunks(500) {
        let digests = serde_json::to_string(
            &batch
                .iter()
                .filter_map(|i| i.request_health.as_ref()?.get("roots-digest")?.as_str())
                .collect::<BTreeSet<_>>(),
        )?;
        if digests != "[]" {
            roots.extend(rows(db,"SELECT digest,roots FROM request_roots WHERE digest IN (SELECT value FROM json_each(?1))",[digests],|r|Ok((r.get::<_,String>(0)?,json_col(r,"roots")?.unwrap_or(Value::Array(Vec::new())))))?);
        }
    }
    for it in iterations {
        if let Some(health) = it.request_health.as_mut().and_then(Value::as_object_mut)
            && let Some(Value::String(digest)) = health.remove("roots-digest")
        {
            health.insert(
                "roots".into(),
                roots
                    .get(&digest)
                    .cloned()
                    .unwrap_or(Value::Array(Vec::new())),
            );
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

fn select(request_health: bool) -> String {
    format!(
        "{DISPLAY},{} AS request_health",
        if request_health {
            "i.request_health"
        } else {
            "NULL"
        }
    )
}

fn in_state(db: &Connection, id: &str, options: IterationReadOptions) -> Result<Vec<Iteration>> {
    let mut found = rows(
        db,
        &format!(
            "SELECT {} FROM session_turn_iteration i WHERE i.session_turn_state_id=?1 ORDER BY i.position",
            select(options.request_health)
        ),
        [id],
        iteration,
    )?;
    add_details(db, &mut found)?;
    Ok(found)
}

pub(crate) fn latest_for_turn(
    db: &Connection,
    id: &str,
    options: IterationReadOptions,
) -> Result<Vec<Iteration>> {
    match latest_turn(db, id)? {
        Some(state) => in_state(db, &state, options),
        None => Ok(Vec::new()),
    }
}

fn stored_forms(input: &NewIteration) -> (String, Vec<Value>) {
    let preflight = !input.forms.is_empty()
        && input.forms.iter().all(|f| {
            f.get("src")
                .and_then(Value::as_str)
                .is_some_and(|s| s.trim_start().starts_with("(vis/preflight-error"))
        });
    let code = if preflight {
        String::new()
    } else {
        input.code.clone()
    };
    let mut forms = input.forms.clone();
    if forms.len() == 1
        && let Some(form) = forms.first_mut().and_then(Value::as_object_mut)
        && form.get("src").and_then(Value::as_str) == Some(&code)
    {
        form.remove("src");
    }
    (code, forms)
}

fn request_health(db: &Connection, input: &NewIteration) -> Result<Option<String>> {
    let Some(mut health) = input.request_health.clone() else {
        return Ok(None);
    };
    if input
        .tokens
        .as_ref()
        .and_then(|t| t.input)
        .unwrap_or_default()
        <= 0
    {
        let Some(fields) = health.as_object_mut() else {
            return Ok(None);
        };
        fields.retain(|key, value| {
            matches!(key.as_str(), "cache-warms" | "fold_events")
                && value.as_array().is_some_and(|items| !items.is_empty())
        });
        return (!fields.is_empty())
            .then(|| payload::pack(&health))
            .transpose();
    }
    if let Some(obj) = health.as_object_mut()
        && obj
            .get("roots")
            .and_then(Value::as_array)
            .is_some_and(|v| !v.is_empty())
        && let Some(roots) = obj.remove("roots")
    {
        let roots = payload::pack(&roots)?;
        let digest = sha256_hex(roots.as_ref());
        db.execute(
            "INSERT INTO request_roots(digest,roots) VALUES (?1,?2) ON CONFLICT(digest) DO NOTHING",
            params![digest, roots],
        )?;
        obj.insert("roots-digest".into(), digest.into());
    }
    Ok(Some(payload::pack(&health)?))
}

/// The position of the next model call. A step that a stop left without a saved call gets an
/// empty row first, so that `t1/i2` names one step in every table.
fn next_position(db: &Connection, state: &str, step: Option<i64>, now: i64) -> Result<i64> {
    let mut next = one(
        db,
        "SELECT coalesce(max(position),0)+1 FROM session_turn_iteration WHERE session_turn_state_id=?1",
        [state],
        |r| r.get::<_, i64>(0),
    )?
    .unwrap_or(1);
    while step.is_some_and(|step| next < step) {
        crate::execute_cached(
            db,
            "INSERT INTO session_turn_iteration(id,session_turn_state_id,position,status,code,created_at,finished_at)
             VALUES(?1,?2,?3,'interrupted','',?4,?4)",
            params![new_id(db)?, state, next, now],
        )?;
        next += 1;
    }
    Ok(next)
}

impl SqliteStore {
    fn append_iteration(
        &self,
        input: &NewIteration,
        expected: Option<&str>,
        replay: Option<&NewAggregate>,
    ) -> vis_store::Result<Option<String>> {
        let (code, forms) = stored_forms(input);
        let (mut calls, mut failures, mut folds) = (0, 0, 0);
        for f in &forms {
            if f.get("vis/tool-name")
                .or_else(|| f.get("tool_name"))
                .and_then(Value::as_str)
                .is_some_and(|s| !s.trim().is_empty())
            {
                calls += 1;
                if f.get("error")
                    .is_some_and(|v| !v.is_null() && v != &Value::Bool(false))
                    || ["timeout?", "is_timeout"]
                        .iter()
                        .any(|key| f.get(key) == Some(&Value::Bool(true)))
                    || f.get("success?") == Some(&Value::Bool(false))
                {
                    failures += 1;
                }
            }
            folds += f
                .get("vis/fold-count")
                .and_then(Value::as_i64)
                .unwrap_or_default()
                .max(0);
        }
        let forms = (!forms.is_empty())
            .then(|| packed_json::pack(&Value::Array(forms)))
            .transpose()?;
        let prose = input.assistant_prose.as_deref().unwrap_or_default().trim();
        let thinking = input
            .thinking
            .as_deref()
            .unwrap_or_default()
            .trim()
            .to_owned();
        let tokens = input.tokens.clone().unwrap_or_default();
        let routing = input.llm_routing.as_ref();
        let selected = routing.and_then(|r| r.selected.as_ref());
        let actual = routing.and_then(|r| r.actual.as_ref());
        let status = if input.answer.is_none() && input.error.is_some() {
            "error"
        } else {
            "done"
        };
        self.write(|db| {
            let now=now_ms();
            let id=input.id.clone().map_or_else(||new_id(db),Ok)?;
            let Some(state)=latest_turn(db,&input.turn_id)? else{return Ok(None)};
            if let Some(expected)=expected
                && (state != expected || one(db,"SELECT 1 FROM session_turn_state WHERE id=?1 AND status='running'",[&state],|r|r.get::<_,i64>(0))?.is_none())
            {
                return Ok(None);
            }
            let health=request_health(db,input)?;
            // The first routed step names the turn's route at once, so a restart keeps its account.
            if let Some(actual)=actual.filter(|r|r.provider.is_some()) {
                crate::execute_cached(db, "UPDATE session_turn_state SET llm_root_provider=?2,llm_root_model=?3,llm_root_account=?4
                    WHERE id=?1 AND NOT EXISTS(SELECT 1 FROM session_turn_iteration WHERE session_turn_state_id=?1 AND llm_actual_provider IS NOT NULL)",
                    params![state,actual.provider,actual.model,input.llm_account])?;
            }
            let position=next_position(db,&state,input.step_position,now)?;
            crate::execute_cached(db, "INSERT INTO session_turn_iteration (id,session_turn_state_id,position,status,code,tool_calls,llm_thinking,llm_assistant_prose,
                created_at,finished_at,eval_duration_ms,llm_full_duration_ms,input_tokens,input_regular_tokens,input_cache_write_tokens,input_cache_read_tokens,output_tokens,output_reasoning_tokens,cost_usd,
                llm_selected_provider,llm_selected_model,llm_actual_provider,llm_actual_model,is_llm_fallback,is_llm_returned_empty_code,
                user_input,council_publications,request_health,prompt_cache_reusable_tokens,prompt_cache_continuity,
                tool_call_count,tool_failure_count,fold_count)
                VALUES(?1,?2,?32,?3,?4,?5,?6,?7,
                ?8,?8,?9,?10,?11,?12,?13,?14,?15,?16,?17,?18,?19,?20,?21,?22,?23,?24,?25,?26,?27,?28,?29,?30,?31)",
                params![id,state,status,code,forms,thinking,prose,now,input.duration_ms,input.llm_full_duration_ms.unwrap_or_default(),
                    tokens.input,tokens.regular(),tokens.cache_created,tokens.cached,tokens.output,tokens.reasoning,input.cost_usd,
                    selected.and_then(|r|r.provider.as_ref()),selected.and_then(|r|r.model.as_ref()),actual.and_then(|r|r.provider.as_ref()),actual.and_then(|r|r.model.as_ref()),
                    routing.is_some_and(|r|r.fallback),input.returned_empty_code,input.user_input.as_ref().map(payload::pack).transpose()?,input.council_publications.as_ref().map(payload::pack).transpose()?,health,
                    input.prompt_cache_reusable_tokens,input.prompt_cache_continuity,calls,failures,folds,
                    position])?;
            // A running turn sums its steps as they land, so readers see live totals.
            let warm_cost = cache_warm_cost(input.request_health.as_ref());
            let step_cost = input.cost_usd.filter(|cost| cost.is_finite() && *cost >= 0.0).unwrap_or_default();
            crate::execute_cached(db, "UPDATE session_turn_state SET iteration_count=coalesce(iteration_count,0)+1,
                input_tokens=coalesce(input_tokens,0)+?2,input_regular_tokens=coalesce(input_regular_tokens,0)+?3,
                input_cache_write_tokens=coalesce(input_cache_write_tokens,0)+?4,input_cache_read_tokens=coalesce(input_cache_read_tokens,0)+?5,
                output_tokens=coalesce(output_tokens,0)+?6,output_reasoning_tokens=coalesce(output_reasoning_tokens,0)+?7,
                total_cost_usd=coalesce(total_cost_usd,0)+?8 WHERE id=?1 AND status='running'",
                params![state,tokens.input.unwrap_or_default(),tokens.regular(),tokens.cache_created.unwrap_or_default(),tokens.cached.unwrap_or_default(),
                    tokens.output.unwrap_or_default(),tokens.reasoning.unwrap_or_default(),step_cost+warm_cost])?;
            crate::attachments::insert_batch(db,&input.turn_id,Some(&id),&input.attachments,now)?;
            if let Some(position) = input.step_position {
                crate::steps::link(db, &state, position, Some(&id))?;
            }
            if let Some(publications) = &input.council_publications {
                link_council_source(db, publications, &input.turn_id, &state, &id)?;
            }
            if let Some(replay) = replay { crate::aggregates::put(db, replay, false)?; }
            Ok(Some(id))
        })
    }

    pub fn iterations_exact(
        &self,
        ids: &[String],
        options: IterationReadOptions,
    ) -> vis_store::Result<BTreeMap<String, Iteration>> {
        self.read(|db| {
            let mut found=BTreeMap::new();
            for batch in ids.chunks(500) {
                let mut iterations=rows(db,&format!("SELECT {} FROM session_turn_iteration i WHERE i.id IN (SELECT value FROM json_each(?1))",select(options.request_health)),[serde_json::to_string(batch)?],iteration)?;
                add_details(db,&mut iterations)?;
                found.extend(iterations.into_iter().map(|it|(it.id.clone(),it)));
            }
            Ok(found)
        })
    }
}

/// Cache warm cost that a step's request health carries.
fn cache_warm_cost(health: Option<&Value>) -> f64 {
    let cost = health
        .and_then(|health| health["cache-warms"].as_array())
        .map_or(0.0, |warms| {
            warms
                .iter()
                .filter_map(|warm| warm["cost-usd"].as_f64())
                .filter(|cost| cost.is_finite() && *cost >= 0.0)
                .sum()
        });
    if cost.is_finite() { cost } else { 0.0 }
}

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
        let data = rows(
            db,
            &format!(
                "WITH latest AS MATERIALIZED (SELECT value turn,(SELECT id FROM session_turn_state
                     WHERE session_turn_soul_id=value ORDER BY version DESC LIMIT 1) state FROM json_each(?1)),
                 wanted AS MATERIALIZED (SELECT turn,state,CASE WHEN ?2<1 THEN 0 ELSE coalesce(
                     (SELECT o.position FROM session_turn_iteration o WHERE o.session_turn_state_id=state
                      AND o.position<=(SELECT position FROM session_turn_iteration
                          WHERE session_turn_state_id=state ORDER BY position DESC LIMIT 1 OFFSET ?2-1)
                      AND (trim(o.llm_assistant_prose,char(9,10,11,12,13,32))<>''
                           OR o.user_input NOT IN ('','[]','null'))
                      ORDER BY o.position DESC LIMIT 1),0) END first FROM latest)
                 SELECT {},wanted.turn FROM wanted
                 CROSS JOIN session_turn_iteration i ON i.session_turn_state_id=wanted.state
                 WHERE i.position>=wanted.first ORDER BY i.position",
                select(options.request_health)
            ),
            params![requested, newest],
            |r| Ok((r.get::<_, String>("turn")?, iteration(r)?)),
        )?;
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

/// Read what a later model request replays of the latest attempt: each saved model call,
/// and each step that the turn left before its model call was saved.
pub(crate) fn replay_iterations_on(
    db: &Connection,
    ids: &[String],
) -> Result<BTreeMap<String, Vec<ReplayIteration>>> {
    let mut found = crate::steps::unfinished_on(db, ids)?;
    for batch in ids.chunks(500) {
        let requested = serde_json::to_string(batch)?;
        for (id, step) in rows(db, "SELECT wanted.value, i.position, i.code, i.tool_calls, i.llm_assistant_prose, i.user_input
            FROM json_each(?1) wanted JOIN session_turn_iteration i ON i.session_turn_state_id=(
                SELECT id FROM session_turn_state WHERE session_turn_soul_id=wanted.value ORDER BY version DESC LIMIT 1
            ) WHERE i.tool_calls IS NOT NULL OR i.user_input IS NOT NULL OR i.llm_assistant_prose<>''", [requested], |r| {
                let code = blob_text(r, "code")?.unwrap_or_default();
                Ok((r.get::<_, String>(0)?, ReplayIteration {
                    position: r.get("position")?,
                    forms: iteration_forms(r, &code)?.unwrap_or_default(),
                    assistant_prose: assistant_prose(r)?,
                    user_input: user_input(r)?,
                    is_unfinished: false,
                }))
            })? {
            found.entry(id).or_default().push(step);
        }
    }
    Ok(in_order(found))
}

fn user_input(r: &Row<'_>) -> rusqlite::Result<Vec<Value>> {
    Ok(match json_col(r, "user_input")? {
        Some(Value::Array(rows)) => rows,
        _ => Vec::new(),
    })
}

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
        for (id, step) in rows(db, "SELECT wanted.value, i.position, i.user_input
            FROM json_each(?1) wanted JOIN session_turn_iteration i ON i.session_turn_state_id=(
                SELECT id FROM session_turn_state WHERE session_turn_soul_id=wanted.value ORDER BY version DESC LIMIT 1
            ) WHERE i.user_input IS NOT NULL", [requested], |r| {
                Ok((r.get::<_, String>(0)?, ReplayIteration {
                    position: r.get("position")?,
                    user_input: user_input(r)?,
                    ..ReplayIteration::default()
                }))
            })? {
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

impl IterationStore for SqliteStore {
    fn iteration_append(&self, input: &NewIteration) -> vis_store::Result<String> {
        self.append_iteration(input, None, None)?
            .ok_or(Error::Invalid("turn-not-found"))
    }

    fn iteration_append_run(
        &self,
        input: &NewIteration,
        state: &str,
    ) -> vis_store::Result<Option<String>> {
        self.append_iteration(input, Some(state), None)
    }

    /// Commit the model replay data with the client-visible iteration.
    fn iteration_append_checkpoint(
        &self,
        input: &NewIteration,
        state: &str,
        replay: &NewAggregate,
    ) -> vis_store::Result<Option<String>> {
        self.append_iteration(input, Some(state), Some(replay))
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
            let data = rows(db,"SELECT s.session_turn_soul_id,i.id,i.position,i.status,i.input_tokens,
                i.input_cache_write_tokens,i.input_cache_read_tokens,i.output_tokens,i.output_reasoning_tokens,i.cost_usd,
                (SELECT coalesce(sum(json_extract(w.value,'$.cost-usd')),0) FROM json_each(i.request_health,'$.cache-warms') w) cache_warm_cost_usd,
                i.finished_at,i.llm_full_duration_ms,
                i.llm_selected_provider,i.llm_selected_model,i.llm_actual_provider,i.llm_actual_model,i.is_llm_fallback
                FROM session_turn_state s JOIN session_turn_iteration i ON i.session_turn_state_id=s.id
                WHERE s.session_turn_soul_id IN (SELECT value FROM json_each(?1)) AND s.version=(SELECT max(x.version) FROM session_turn_state x WHERE x.session_turn_soul_id=s.session_turn_soul_id)
                ORDER BY i.position",[ids],|r|Ok((r.get::<_,String>("session_turn_soul_id")?,IterationUsage {
                    id:r.get("id")?,position:r.get("position")?,status:crate::turn_status(r,"status")?,
                    input_tokens:r.get::<_,Option<i64>>("input_tokens")?.unwrap_or_default(),input_cache_write_tokens:r.get::<_,Option<i64>>("input_cache_write_tokens")?.unwrap_or_default(),
                    input_cache_read_tokens:r.get::<_,Option<i64>>("input_cache_read_tokens")?.unwrap_or_default(),output_tokens:r.get::<_,Option<i64>>("output_tokens")?.unwrap_or_default(),
                    output_reasoning_tokens:r.get::<_,Option<i64>>("output_reasoning_tokens")?.unwrap_or_default(),cost_usd:r.get::<_,Option<f64>>("cost_usd")?.unwrap_or_default(),
                    cache_warm_cost_usd:r.get("cache_warm_cost_usd")?,
                    finished_at:r.get("finished_at")?,llm_full_duration_ms:r.get("llm_full_duration_ms")?,
                    llm_routing:routing_summary(route(r.get("llm_selected_provider")?,r.get("llm_selected_model")?),route(r.get("llm_actual_provider")?,r.get("llm_actual_model")?),r.get("is_llm_fallback")?),
                })))?;
            for (id,step) in data {
                result.entry(id).or_default().push(step);
            }
            Ok(result)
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
            let mut found:BTreeMap<String,Vec<IterationMeta>>=ids.iter().map(|id|(id.clone(),Vec::new())).collect();
            for batch in ids.chunks(500) {
                for (turn,it) in rows(db,"SELECT i.id,i.position,i.status,i.created_at,i.llm_actual_provider,i.llm_actual_model,
                    CASE WHEN i.llm_actual_provider IS NULL AND ltrim(i.code,char(9)||char(10)||char(13)||' ') LIKE '/%' THEN 1 ELSE 0 END,
                    coalesce(r.revision,(SELECT revision FROM session_turn_replay_revision WHERE id=-1)),s.session_turn_soul_id
                    FROM session_turn_iteration i JOIN session_turn_state s ON s.id=i.session_turn_state_id LEFT JOIN session_turn_replay_revision r ON r.turn_state_id=s.id
                    WHERE s.session_turn_soul_id IN (SELECT value FROM json_each(?1)) AND s.version=(SELECT max(x.version) FROM session_turn_state x WHERE x.session_turn_soul_id=s.session_turn_soul_id) ORDER BY i.position",
                    [serde_json::to_string(batch)?],|r| Ok((r.get::<_,String>(8)?,IterationMeta {id:r.get(0)?,position:r.get(1)?,status:crate::turn_status(r,"status")?,created_at:r.get(3)?,provider:r.get(4)?,model:r.get(5)?,is_local_command_candidate:r.get(6)?,replay_revision:r.get(7)?})))? {
                    let group=found.entry(turn).or_default();
                    if group.last().is_none_or(|prev|prev.position<it.position){group.push(it);}
                }
            }
            Ok(found)
        })
    }
}
