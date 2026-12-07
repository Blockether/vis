use crate::one;
use crate::{
    Error, Result, SqliteStore, Tokens, Turn, TurnStatus, blob_json, blob_text, json_col, new_id,
    now_ms, payload, rows, turns::latest_turn,
};
use rusqlite::{Connection, Row, params};
use serde::{Deserialize, Serialize};
use serde_json::Value;
use sha2::{Digest, Sha256};
use std::collections::{BTreeMap, BTreeSet};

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
            |r| blob_json(r, "source_ref"),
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

#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub struct ModelRoute {
    pub provider: Option<String>,
    pub model: Option<String>,
}

#[derive(Clone, Debug, Default, Deserialize, PartialEq, Serialize)]
pub struct Routing {
    pub selected: Option<ModelRoute>,
    pub actual: Option<ModelRoute>,
    #[serde(default)]
    pub fallback: bool,
    #[serde(default)]
    pub trace: Vec<Value>,
}

#[derive(Clone, Debug, Default, Deserialize, PartialEq, Serialize)]
pub struct NewIteration {
    pub id: Option<String>,
    pub turn_id: String,
    pub code: String,
    #[serde(default)]
    pub forms: Vec<Value>,
    pub thinking: Option<String>,
    pub assistant_prose: Option<String>,
    pub answer: Option<Value>,
    pub error: Option<Value>,
    pub duration_ms: Option<i64>,
    pub llm_full_duration_ms: Option<i64>,
    pub tokens: Option<Tokens>,
    pub cost_usd: Option<f64>,
    pub llm_routing: Option<Routing>,
    pub user_input: Option<Value>,
    pub council_input: Option<Value>,
    pub council_publications: Option<Value>,
    pub request_health: Option<Value>,
    pub presentation_content: Option<Value>,
    pub presentation_status: Option<String>,
    pub presentation_repair: Option<Value>,
    pub prompt_cache_reusable_tokens: Option<i64>,
    pub prompt_cache_continuity: Option<String>,
    #[serde(default)]
    pub returned_empty_code: bool,
    #[serde(default)]
    pub attachments: Vec<crate::NewAttachment>,
}

#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub struct Iteration {
    pub id: String,
    #[serde(rename = "type")]
    pub kind: String,
    pub position: i64,
    pub status: TurnStatus,
    pub created_at: i64,
    pub code: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub forms: Option<Vec<Value>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub thinking: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub assistant_prose: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub duration_ms: Option<i64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub llm_full_duration_ms: Option<i64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub finished_at: Option<i64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub user_input: Option<Value>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub council_input: Option<Value>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub council_publications: Option<Value>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub request_health: Option<Value>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub presentation_content: Option<Value>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub presentation_status: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub presentation_repair: Option<Value>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub provider: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub model: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub llm_selected_provider: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub llm_selected_model: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub llm_actual_provider: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub llm_actual_model: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub llm_routing: Option<Routing>,
    pub is_llm_fallback: bool,
    pub is_returned_empty_code: bool,
    pub input_tokens: i64,
    pub input_regular_tokens: i64,
    pub input_cache_write_tokens: i64,
    pub input_cache_read_tokens: i64,
    pub output_tokens: i64,
    pub output_reasoning_tokens: i64,
    pub cost_usd: f64,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub prompt_cache_reusable_tokens: Option<i64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub prompt_cache_continuity: Option<String>,
}

#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub struct IterationUsage {
    pub id: String,
    pub position: i64,
    pub status: TurnStatus,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub forms: Option<Vec<Value>>,
    pub input_tokens: i64,
    pub input_cache_write_tokens: i64,
    pub input_cache_read_tokens: i64,
    pub output_tokens: i64,
    pub output_reasoning_tokens: i64,
    pub cost_usd: f64,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub llm_routing: Option<Routing>,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct IterationMeta {
    pub id: String,
    pub position: i64,
    pub status: TurnStatus,
    pub created_at: i64,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub provider: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub model: Option<String>,
    pub is_local_command_candidate: bool,
    pub replay_revision: String,
}

#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub struct TurnTrace {
    pub iterations: Vec<Iteration>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub prefix_revision: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub trace_revision: Option<String>,
}

#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub struct TranscriptRow {
    #[serde(flatten)]
    pub turn: Turn,
    pub iterations: Vec<Iteration>,
}

#[derive(Clone, Copy, Debug, Deserialize, Serialize)]
pub struct IterationReadOptions {
    pub request_health: bool,
}
impl Default for IterationReadOptions {
    fn default() -> Self {
        Self {
            request_health: true,
        }
    }
}

const DISPLAY:&str="i.id,i.session_turn_state_id,i.position,i.status,i.created_at,i.finished_at,i.code,i.tool_calls,i.user_input,
    i.council_input,i.council_publications,i.llm_thinking,i.llm_assistant_prose,i.llm_assistant_raw,
    i.presentation_content,i.presentation_status,i.presentation_repair,i.eval_duration_ms,i.llm_full_duration_ms,
    i.llm_selected_provider,i.llm_selected_model,i.llm_actual_provider,i.llm_actual_model,i.is_llm_fallback,i.is_llm_returned_empty_code,
    i.input_tokens,i.input_regular_tokens,i.input_cache_write_tokens,i.input_cache_read_tokens,i.output_tokens,i.output_reasoning_tokens,i.cost_usd,
    i.prompt_cache_reusable_tokens,i.prompt_cache_continuity";

/// The fields a later model request can replay. Trace and usage readers use `Iteration`.
#[derive(Debug)]
pub struct ReplayIteration {
    pub position: i64,
    pub forms: Vec<Value>,
    pub assistant_prose: Option<String>,
}

fn iteration_forms(r: &Row<'_>, code: &str) -> rusqlite::Result<Option<Vec<Value>>> {
    let mut forms = blob_json(r, "tool_calls")?.and_then(|value| {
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
    Ok(match blob_text(r, "llm_assistant_raw")? {
        Some(raw) => Some(raw),
        None => blob_text(r, "llm_assistant_prose")?.filter(|s| !s.trim().is_empty()),
    })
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
        status: TurnStatus::read(r, "status")?,
        created_at: r.get("created_at")?,
        code,
        forms,
        thinking: blob_text(r, "llm_thinking")?,
        assistant_prose,
        duration_ms: r.get("eval_duration_ms")?,
        llm_full_duration_ms: r.get("llm_full_duration_ms")?,
        finished_at: r.get("finished_at")?,
        user_input: blob_json(r, "user_input")?,
        council_input: blob_json(r, "council_input")?,
        council_publications: blob_json(r, "council_publications")?,
        request_health: blob_json(r, "request_health")?,
        presentation_content: blob_json(r, "presentation_content")?,
        presentation_status: r.get("presentation_status")?,
        presentation_repair: blob_json(r, "presentation_repair")?,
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

fn routing_trace(
    db: &Connection,
    ids: impl Iterator<Item = String>,
) -> Result<BTreeMap<String, Vec<Value>>> {
    let mut traces = BTreeMap::<String, Vec<Value>>::new();
    let ids = serde_json::to_string(&ids.collect::<Vec<_>>())?;
    for (id,event) in rows(db,"SELECT session_turn_iteration_id,event_json FROM llm_routing_event WHERE session_turn_iteration_id IN
        (SELECT value FROM json_each(?1)) ORDER BY position",[ids],|r|Ok((r.get(0)?,json_col(r,"event_json")?.unwrap_or(Value::Null))))? {
        traces.entry(id).or_default().push(event);
    }
    Ok(traces)
}

fn route(provider: Option<String>, model: Option<String>) -> Option<ModelRoute> {
    (provider.is_some() || model.is_some()).then_some(ModelRoute { provider, model })
}

fn set_trace(routing: &mut Option<Routing>, trace: Vec<Value>) {
    if !trace.is_empty() {
        routing.get_or_insert_with(Routing::default).trace = trace;
    }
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
        trace: Vec::new(),
    })
}

fn add_details(db: &Connection, iterations: &mut [Iteration]) -> Result<()> {
    if iterations.is_empty() {
        return Ok(());
    }
    let mut events = routing_trace(db, iterations.iter().map(|i| i.id.clone()))?;
    let mut roots = BTreeMap::new();
    for batch in iterations.chunks(500) {
        let digests = serde_json::to_string(
            &batch
                .iter()
                .filter_map(|i| i.request_health.as_ref()?.get("roots-digest")?.as_str())
                .collect::<BTreeSet<_>>(),
        )?;
        if digests != "[]" {
            roots.extend(rows(db,"SELECT digest,roots FROM request_roots WHERE digest IN (SELECT value FROM json_each(?1))",[digests],|r|Ok((r.get::<_,String>(0)?,blob_json(r,"roots")?.unwrap_or(Value::Array(Vec::new())))))?);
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
        set_trace(
            &mut it.llm_routing,
            events.remove(&it.id).unwrap_or_default(),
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

fn in_state(
    db: &Connection,
    id: &str,
    before: Option<i64>,
    options: IterationReadOptions,
) -> Result<Vec<Iteration>> {
    let mut found = rows(
        db,
        &format!(
            "SELECT {} FROM session_turn_iteration i WHERE i.session_turn_state_id=?1 AND (?2 IS NULL OR i.position<=?2) ORDER BY i.position",
            select(options.request_health)
        ),
        params![id, before],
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
        Some(state) => in_state(db, &state, None, options),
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

fn request_health(db: &Connection, input: &NewIteration) -> Result<Option<Vec<u8>>> {
    let Some(mut health) = input.request_health.clone() else {
        return Ok(None);
    };
    if input
        .tokens
        .as_ref()
        .and_then(|t| t.input)
        .unwrap_or_default()
        <= 0
        && !health
            .get("cache-warms")
            .and_then(Value::as_array)
            .is_some_and(|v| !v.is_empty())
    {
        return Ok(None);
    }
    if let Some(obj) = health.as_object_mut()
        && obj
            .get("roots")
            .and_then(Value::as_array)
            .is_some_and(|v| !v.is_empty())
        && let Some(roots) = obj.remove("roots")
    {
        let roots = payload::pack(&roots)?;
        let digest = format!("{:x}", Sha256::digest(&roots));
        db.execute(
            "INSERT INTO request_roots(digest,roots) VALUES (?1,?2) ON CONFLICT(digest) DO NOTHING",
            params![digest, roots],
        )?;
        obj.insert("roots-digest".into(), digest.into());
    }
    Ok(Some(payload::pack(&health)?))
}

fn add_events(db: &Connection, id: &str, routing: &Routing, now: i64) -> Result<()> {
    for (position, event) in routing.trace.iter().enumerate() {
        let event_id = event
            .get("event/id")
            .and_then(Value::as_str)
            .map(str::to_owned)
            .map_or_else(|| new_id(db), Ok)?;
        let string = |key| event.get(key).and_then(Value::as_str);
        let number = |key| event.get(key).and_then(Value::as_i64);
        db.execute("INSERT INTO llm_routing_event(id,session_turn_iteration_id,position,event_type,provider,model,from_provider,from_model,to_provider,to_model,
            status,reason,error,attempt,delay_ms,elapsed_ms,at_ms,event_json,created_at)
            VALUES(?1,?2,?3,?4,?5,?6,?7,?8,?9,?10,?11,?12,?13,?14,?15,?16,?17,?18,?19)",
            params![event_id,id,position,string("event/type").unwrap_or(""),string("provider"),string("model"),string("from-provider"),string("from-model"),string("to-provider"),string("to-model"),number("status"),string("reason"),string("error"),number("attempt"),number("delay-ms"),number("elapsed-ms"),number("at-ms"),serde_json::to_string(event)?,now])?;
    }
    Ok(())
}

impl SqliteStore {
    pub fn iteration_append(&self, input: &NewIteration) -> Result<String> {
        self.append_iteration(input, None, None)?
            .ok_or(Error::Invalid("turn-not-found"))
    }

    pub fn iteration_append_run(
        &self,
        input: &NewIteration,
        state: &str,
    ) -> Result<Option<String>> {
        self.append_iteration(input, Some(state), None)
    }

    /// Commit the model replay data with the client-visible iteration.
    pub fn iteration_append_checkpoint(
        &self,
        input: &NewIteration,
        state: &str,
        replay: &crate::NewAggregate,
    ) -> Result<Option<String>> {
        self.append_iteration(input, Some(state), Some(replay))
    }

    fn append_iteration(
        &self,
        input: &NewIteration,
        expected: Option<&str>,
        replay: Option<&crate::NewAggregate>,
    ) -> Result<Option<String>> {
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
        let code = payload::pack(&code.into())?;
        let forms = (!forms.is_empty())
            .then(|| payload::pack(&Value::Array(forms)))
            .transpose()?;
        let prose = input.assistant_prose.as_deref().unwrap_or_default();
        let prose_raw = input
            .presentation_content
            .as_ref()
            .map(|_| payload::pack(&prose.into()))
            .transpose()?;
        let projection = input.presentation_content.as_ref().map(|value| {
            if let Some(text) = value.as_str() {
                return text.to_owned();
            }
            value
                .as_array()
                .into_iter()
                .flatten()
                .filter_map(|b| b.get("text").and_then(Value::as_str))
                .collect::<Vec<_>>()
                .join("\n")
        });
        let prose = payload::pack(&projection.as_deref().unwrap_or(prose.trim()).into())?;
        let thinking = payload::pack(&input.thinking.as_deref().unwrap_or_default().trim().into())?;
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
            crate::execute_cached(db, "INSERT INTO session_turn_iteration (id,session_turn_state_id,position,status,code,tool_calls,llm_thinking,llm_assistant_prose,llm_assistant_raw,
                created_at,finished_at,eval_duration_ms,llm_full_duration_ms,input_tokens,input_regular_tokens,input_cache_write_tokens,input_cache_read_tokens,output_tokens,output_reasoning_tokens,cost_usd,
                llm_selected_provider,llm_selected_model,llm_actual_provider,llm_actual_model,is_llm_fallback,is_llm_returned_empty_code,
                user_input,council_input,council_publications,request_health,presentation_content,presentation_status,presentation_repair,prompt_cache_reusable_tokens,prompt_cache_continuity,
                tool_call_count,tool_failure_count,fold_count)
                VALUES(?1,?2,(SELECT coalesce(max(position)+1,1) FROM session_turn_iteration WHERE session_turn_state_id=?2),?3,?4,?5,?6,?7,?8,
                ?9,?9,?10,?11,?12,?13,?14,?15,?16,?17,?18,?19,?20,?21,?22,?23,?24,?25,?26,?27,?28,?29,?30,?31,?32,?33,?34,?35,?36)",
                params![id,state,status,code,forms,thinking,prose,prose_raw,now,input.duration_ms,input.llm_full_duration_ms.unwrap_or_default(),
                    tokens.input,tokens.regular(),tokens.cache_created,tokens.cached,tokens.output,tokens.reasoning,input.cost_usd,
                    selected.and_then(|r|r.provider.as_ref()),selected.and_then(|r|r.model.as_ref()),actual.and_then(|r|r.provider.as_ref()),actual.and_then(|r|r.model.as_ref()),
                    routing.is_some_and(|r|r.fallback),input.returned_empty_code,input.user_input.as_ref().map(payload::pack).transpose()?,input.council_input.as_ref().map(payload::pack).transpose()?,input.council_publications.as_ref().map(payload::pack).transpose()?,health,
                    input.presentation_content.as_ref().map(payload::pack).transpose()?,input.presentation_status,input.presentation_repair.as_ref().map(payload::pack).transpose()?,input.prompt_cache_reusable_tokens,input.prompt_cache_continuity,calls,failures,folds])?;
            if expected.is_some() && let Some(warms) = input.request_health.as_ref()
                .and_then(|health| health["cache-warms"].as_array())
            {
                let warm_cost = warms.iter().filter_map(|warm| warm["cost-usd"].as_f64())
                    .filter(|cost| cost.is_finite() && *cost >= 0.0).sum::<f64>();
                if warm_cost.is_finite() && warm_cost > 0.0 {
                    // A running turn carries only warm cost here. Finish adds the model calls.
                    crate::execute_cached(db, "UPDATE session_turn_state SET total_cost_usd=coalesce(total_cost_usd,0)+?1 WHERE id=?2",
                        params![warm_cost,state])?;
                }
            }
            if let Some(routing)=routing{add_events(db,&id,routing,now)?;}
            crate::attachments::insert_batch(db,&input.turn_id,Some(&id),&input.attachments,now)?;
            if let Some(publications) = &input.council_publications {
                link_council_source(db, publications, &input.turn_id, &state, &id)?;
            }
            if let Some(replay) = replay { crate::aggregates::put(db, replay, false)?; }
            Ok(Some(id))
        })
    }

    pub fn turn_iterations(
        &self,
        id: &str,
        options: IterationReadOptions,
    ) -> Result<Vec<Iteration>> {
        self.read(|db| latest_for_turn(db, id, options))
    }

    pub fn turns_iterations(
        &self,
        ids: &[String],
        options: IterationReadOptions,
    ) -> Result<BTreeMap<String, Vec<Iteration>>> {
        self.read(|db| turns_iterations_on(db, ids, options))
    }

    /// Latest-attempt counters, routing, and the tool forms used to compute usage.
    /// Does not read the code, answer, or request health.
    pub fn turns_iteration_usage(
        &self,
        ids: &[String],
    ) -> Result<BTreeMap<String, Vec<IterationUsage>>> {
        let mut result = ids
            .iter()
            .map(|id| (id.clone(), Vec::new()))
            .collect::<BTreeMap<_, _>>();
        if ids.is_empty() {
            return Ok(result);
        }
        let ids = serde_json::to_string(ids)?;
        self.read(|db| {
            let data = rows(db,"SELECT s.session_turn_soul_id,i.id,i.position,i.status,i.tool_calls,i.input_tokens,
                i.input_cache_write_tokens,i.input_cache_read_tokens,i.output_tokens,i.output_reasoning_tokens,i.cost_usd,
                i.llm_selected_provider,i.llm_selected_model,i.llm_actual_provider,i.llm_actual_model,i.is_llm_fallback
                FROM session_turn_state s JOIN session_turn_iteration i ON i.session_turn_state_id=s.id
                WHERE s.session_turn_soul_id IN (SELECT value FROM json_each(?1)) AND s.version=(SELECT max(x.version) FROM session_turn_state x WHERE x.session_turn_soul_id=s.session_turn_soul_id)
                ORDER BY i.position",[ids],|r|Ok((r.get::<_,String>("session_turn_soul_id")?,IterationUsage {
                    id:r.get("id")?,position:r.get("position")?,status:TurnStatus::read(r,"status")?,forms:blob_json(r,"tool_calls")?.and_then(|v|match v {Value::Array(forms)=>Some(forms),_=>None}),
                    input_tokens:r.get::<_,Option<i64>>("input_tokens")?.unwrap_or_default(),input_cache_write_tokens:r.get::<_,Option<i64>>("input_cache_write_tokens")?.unwrap_or_default(),
                    input_cache_read_tokens:r.get::<_,Option<i64>>("input_cache_read_tokens")?.unwrap_or_default(),output_tokens:r.get::<_,Option<i64>>("output_tokens")?.unwrap_or_default(),
                    output_reasoning_tokens:r.get::<_,Option<i64>>("output_reasoning_tokens")?.unwrap_or_default(),cost_usd:r.get::<_,Option<f64>>("cost_usd")?.unwrap_or_default(),
                    llm_routing:routing_summary(route(r.get("llm_selected_provider")?,r.get("llm_selected_model")?),route(r.get("llm_actual_provider")?,r.get("llm_actual_model")?),r.get("is_llm_fallback")?),
                })))?;
            if !data.is_empty() {
                let mut traces=routing_trace(db,data.iter().map(|(_,i)|i.id.clone()))?;
                for (id,mut step) in data {
                    set_trace(&mut step.llm_routing,traces.remove(&step.id).unwrap_or_default());
                    result.entry(id).or_default().push(step);
                }
            }
            Ok(result)
        })
    }

    pub fn iterations_exact(
        &self,
        ids: &[String],
        options: IterationReadOptions,
    ) -> Result<BTreeMap<String, Iteration>> {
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

    pub fn iterations_meta(&self, ids: &[String]) -> Result<BTreeMap<String, Vec<IterationMeta>>> {
        self.read(|db| {
            let mut found:BTreeMap<String,Vec<IterationMeta>>=ids.iter().map(|id|(id.clone(),Vec::new())).collect();
            for batch in ids.chunks(500) {
                for (turn,it) in rows(db,"SELECT i.id,i.position,i.status,i.created_at,i.llm_actual_provider,i.llm_actual_model,
                    CASE WHEN i.llm_actual_provider IS NULL AND ltrim(vis_text(i.code),char(9)||char(10)||char(13)||' ') LIKE '/%' THEN 1 ELSE 0 END,
                    coalesce(r.revision,(SELECT revision FROM session_turn_replay_revision WHERE id=-1)),s.session_turn_soul_id
                    FROM session_turn_iteration i JOIN session_turn_state s ON s.id=i.session_turn_state_id LEFT JOIN session_turn_replay_revision r ON r.turn_state_id=s.id
                    WHERE s.session_turn_soul_id IN (SELECT value FROM json_each(?1)) AND s.version=(SELECT max(x.version) FROM session_turn_state x WHERE x.session_turn_soul_id=s.session_turn_soul_id) ORDER BY i.position",
                    [serde_json::to_string(batch)?],|r| Ok((r.get::<_,String>(8)?,IterationMeta {id:r.get(0)?,position:r.get(1)?,status:TurnStatus::read(r,"status")?,created_at:r.get(3)?,provider:r.get(4)?,model:r.get(5)?,is_local_command_candidate:r.get(6)?,replay_revision:r.get(7)?})))? {
                    let group=found.entry(turn).or_default();
                    if group.last().is_none_or(|prev|prev.position<it.position){group.push(it);}
                }
            }
            Ok(found)
        })
    }

    /// Highest saved iteration position in the latest attempt, or none before its first reply.
    pub fn turn_last_iteration_position(&self, id: &str) -> Result<Option<i64>> {
        self.read(|db| {
            let Some(state) = latest_turn(db, id)? else {
                return Ok(None);
            };
            Ok(db.query_row(
                "SELECT max(position) FROM session_turn_iteration WHERE session_turn_state_id=?1",
                [state],
                |r| r.get(0),
            )?)
        })
    }

    pub fn turn_trace(
        &self,
        id: &str,
        before: Option<usize>,
        revision: Option<&str>,
    ) -> Result<TurnTrace> {
        self.read(|db| {
            let state=latest_turn(db,id)?;
            let steps=if let (Some(state),Some(_))=(&state,revision){rows(db,"SELECT id,position FROM session_turn_iteration WHERE session_turn_state_id=?1 ORDER BY position",[state],|r|Ok((r.get::<_,String>(0)?,r.get::<_,i64>(1)?)))?}else{Vec::new()};
            let current=revision.map(|_| trace_revision(&steps)).transpose()?;
            let position=before.filter(|_|revision.is_some() && current.as_deref()==revision).and_then(|count|count.checked_sub(1)).and_then(|index|steps.get(index)).map(|step|step.1);
            let iterations=state.as_deref().map(|state|in_state(db,state,position,IterationReadOptions{request_health:false})).transpose()?.unwrap_or_default();
            let (prefix_revision,trace_revision)=if position.is_some(){(current,None)}else{(None,current)};
            Ok(TurnTrace {iterations,prefix_revision,trace_revision})
        })
    }
}

pub(crate) fn turns_iterations_on(
    db: &Connection,
    ids: &[String],
    options: IterationReadOptions,
) -> Result<BTreeMap<String, Vec<Iteration>>> {
    let mut found: BTreeMap<String, Vec<Iteration>> =
        ids.iter().map(|id| (id.clone(), Vec::new())).collect();
    for batch in ids.chunks(500) {
        let requested = serde_json::to_string(batch)?;
        let data=rows(db,&format!("SELECT {},s.session_turn_soul_id FROM session_turn_state s JOIN session_turn_iteration i ON i.session_turn_state_id=s.id
            WHERE s.session_turn_soul_id IN (SELECT value FROM json_each(?1)) AND s.version=(SELECT max(x.version) FROM session_turn_state x WHERE x.session_turn_soul_id=s.session_turn_soul_id) ORDER BY i.position",select(options.request_health)),[requested],|r|Ok((r.get::<_,String>("session_turn_soul_id")?,iteration(r)?)))?;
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

fn trace_revision(steps: &[(String, i64)]) -> Result<String> {
    let text = serde_json::to_vec(&steps.iter().map(|(id, _)| id).collect::<Vec<_>>())?;
    Ok(format!("{:x}", Sha256::digest(text)))
}

impl SqliteStore {
    pub fn latest_turn_prose(&self, id: &str) -> Result<Option<String>> {
        self.read(|db|one(db,"SELECT vis_text(i.llm_assistant_prose) FROM session_turn_iteration i WHERE i.session_turn_state_id=(SELECT id FROM session_turn_state WHERE session_turn_soul_id=?1 ORDER BY version DESC LIMIT 1) AND vis_text(i.llm_assistant_prose)<>'' ORDER BY i.position DESC LIMIT 1",[id],|r|r.get(0)))
    }
    pub fn turn_published_after(&self, id: &str, position: i64) -> Result<bool> {
        self.read(|db|Ok(db.query_row("SELECT EXISTS(SELECT 1 FROM session_turn_iteration i WHERE i.session_turn_state_id=(SELECT id FROM session_turn_state WHERE session_turn_soul_id=?1 ORDER BY version DESC LIMIT 1) AND i.council_publications IS NOT NULL AND i.position>?2)",params![id,position],|r|r.get(0))?))
    }
    pub fn latest_session_notes(
        &self,
        since: &BTreeMap<String, i64>,
    ) -> Result<BTreeMap<String, String>> {
        let since = serde_json::to_string(since)?;
        const NOTES:&str="WITH RECURSIVE chain(sid,since,id,parent_id,depth) AS (
            SELECT wanted.key,wanted.value,s.id,s.parent_state_id,0 FROM json_each(?1) wanted JOIN session_state s
              ON s.id=(SELECT id FROM session_state WHERE session_soul_id=wanted.key ORDER BY version DESC LIMIT 1)
            UNION ALL SELECT c.sid,c.since,s.id,s.parent_state_id,c.depth+1 FROM chain c JOIN session_state s ON s.id=c.parent_id
          ), latest AS (
            SELECT c.sid,q.id,row_number() OVER (PARTITION BY c.sid ORDER BY c.depth,q.position DESC,q.created_at DESC) rank
            FROM chain c JOIN session_turn_soul q ON q.session_state_id=c.id WHERE q.created_at>=c.since
              AND EXISTS(SELECT 1 FROM session_turn_state s WHERE s.session_turn_soul_id=q.id)
          ) SELECT sid,(SELECT vis_text(i.llm_assistant_prose) FROM session_turn_iteration i WHERE i.session_turn_state_id=(
            SELECT id FROM session_turn_state WHERE session_turn_soul_id=latest.id ORDER BY version DESC LIMIT 1
          ) AND vis_text(i.llm_assistant_prose)<>'' ORDER BY i.position DESC LIMIT 1) prose FROM latest WHERE rank=1";
        self.read(|db| {
            Ok(rows(db, NOTES, [&since], |r| {
                Ok((r.get::<_, String>(0)?, r.get::<_, Option<String>>(1)?))
            })?
            .into_iter()
            .filter_map(|(id, prose)| Some((id, prose?)))
            .collect())
        })
    }
}

/// Read only iterations with tool forms from the latest attempt.
pub(crate) fn replay_iterations_on(
    db: &Connection,
    ids: &[String],
) -> Result<BTreeMap<String, Vec<ReplayIteration>>> {
    let mut found = BTreeMap::<String, Vec<ReplayIteration>>::new();
    for batch in ids.chunks(500) {
        let requested = serde_json::to_string(batch)?;
        for (id, step) in rows(db, "SELECT wanted.value, i.position, i.code, i.tool_calls, i.llm_assistant_raw, i.llm_assistant_prose
            FROM json_each(?1) wanted JOIN session_turn_iteration i ON i.session_turn_state_id=(
                SELECT id FROM session_turn_state WHERE session_turn_soul_id=wanted.value ORDER BY version DESC LIMIT 1
            ) WHERE i.tool_calls IS NOT NULL ORDER BY i.position", [requested], |r| {
                let code = blob_text(r, "code")?.unwrap_or_default();
                Ok((r.get::<_, String>(0)?, ReplayIteration {
                    position: r.get("position")?,
                    forms: iteration_forms(r, &code)?.unwrap_or_default(),
                    assistant_prose: assistant_prose(r)?,
                }))
            })? {
            let group = found.entry(id).or_default();
            if group.last().is_none_or(|last| last.position < step.position) {
                group.push(step);
            }
        }
    }
    Ok(found)
}
