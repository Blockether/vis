//! Read saved turns without loading a provider or a runtime.
use super::{SqliteStore, activity, artifacts, statement, turn_attachments};
use crate::sql;
use serde_json::{Value, json};
use std::collections::HashMap;
use vis_core::store::{
    StoreError::Failed, StoreResult, TranscriptPage, TranscriptQuery, TranscriptTurn,
};

fn document(text: &str) -> StoreResult<Value> {
    use vis_codec::storage::{parse_document, to_json};
    parse_document(text.as_bytes())
        .and_then(to_json)
        .map_err(|_| Failed)
}

#[cfg(feature = "browser-turns")]
type Spend = vis_model::pricing::Breakdown;

// Keep the prices seen by this worker. Do not recalculate old usage at a new rate.
#[cfg(feature = "browser-turns")]
#[derive(Debug, Default)]
pub(crate) struct LiveCost(std::collections::VecDeque<(String, String, Option<Spend>)>);

#[cfg(feature = "browser-turns")]
impl LiveCost {
    pub(crate) fn begin(&mut self, sid: &str, tid: &str) {
        if self.0.len() >= 256 {
            self.0.pop_front();
        }
        self.0.push_back((sid.into(), tid.into(), None));
    }

    pub(crate) fn add(&mut self, sid: &str, tid: &str, step: Spend) {
        if let Some((_, _, total)) = self.0.iter_mut().find(|(s, t, _)| s == sid && t == tid) {
            total.get_or_insert_with(Spend::default).add(step);
        }
    }

    pub(crate) fn forget(&mut self, sid: &str) {
        self.0.retain(|(session, _, _)| session != sid);
    }

    fn get(&self, sid: &str, tid: &str) -> Option<Spend> {
        self.0
            .iter()
            .find(|(s, t, _)| s == sid && t == tid)
            .and_then(|(_, _, amount)| *amount)
    }
}

const SAVED: &str = "q.id,q.position,q.request_kind,q.created_at,q.session_state_id,ts.status,ts.iteration_count,ts.duration_ms,ts.input_tokens,ts.input_regular_tokens,
    ts.input_cache_write_tokens,ts.input_cache_read_tokens,ts.output_tokens,ts.output_reasoning_tokens,ts.total_cost_usd AS total_cost,ts.prior_outcome,
    ts.llm_root_provider AS provider,ts.llm_root_model AS model,vis_text(q.user_request) AS user_request,vis_text(ts.content_json) AS content";

pub(crate) fn saved_query(tid: Option<&str>, sid: &str, limit: i64, offset: i64) -> Value {
    let filter = if tid.is_some() {
        "WHERE q.id=?4"
    } else {
        "AND ?4 IS NULL"
    };
    statement(
        &format!(
            "{} SELECT {SAVED} FROM chain c JOIN session_turn_soul q ON q.session_state_id=c.id {} {filter} {} LIMIT ?2 OFFSET ?3",
            sql::CHAIN,
            sql::TURN_JOIN,
            sql::ORDER
        ),
        json!([sid, limit, offset, tid]),
    )
}

pub(crate) fn decode_rows(rows: &mut Value) -> StoreResult<Vec<Value>> {
    rows.as_array_mut()
        .ok_or(Failed)?
        .iter_mut()
        .map(|row| {
            let mut row = row.take();
            row["type"] = json!("turn");
            row["council"] = Value::Null;
            let content = row["content"].take();
            row["content"] = match content.as_str() {
                Some(text) => serde_json::from_str(text).map_err(|_| Failed)?,
                None => json!([]),
            };
            if let Some(fields) = row.as_object_mut() {
                for k in ["provider", "model", "prior_outcome"] {
                    if fields.get(k).is_some_and(Value::is_null) {
                        fields.remove(k);
                    }
                }
            }
            Ok(row)
        })
        .collect()
}

pub(crate) async fn saved(
    store: &SqliteStore,
    sid: &str,
    tid: Option<&str>,
) -> StoreResult<Vec<Value>> {
    let mut rows = store.queries(&[saved_query(tid, sid, -1, 0)]).await?;
    decode_rows(&mut rows[0])
}

#[cfg(feature = "browser-turns")]
pub(crate) async fn prompt_tail(
    store: &SqliteStore,
    sid: &str,
    tid: &str,
) -> StoreResult<(Option<u64>, Vec<Value>)> {
    let mut result = store.queries(&[
        statement(&format!("{} SELECT q.position FROM chain c JOIN session_turn_soul q ON q.session_state_id=c.id {} WHERE q.id=?2", sql::CHAIN, sql::TURN_JOIN), json!([sid, tid])),
        statement(&format!("{} SELECT ts.status,vis_text(q.user_request) AS user_request,vis_text(ts.content_json) AS content
            FROM chain c JOIN session_turn_soul q ON q.session_state_id=c.id {} ORDER BY c.depth,q.position DESC,q.created_at DESC LIMIT 32", sql::CHAIN, sql::TURN_JOIN), json!([sid])),
    ]).await?;
    let mut rows = result.as_array_mut().ok_or(Failed)?.iter_mut();
    let position = rows
        .next()
        .and_then(|value| value.get(0))
        .and_then(|value| value.get("position"))
        .and_then(Value::as_u64);
    let tail = decode_rows(rows.next().ok_or(Failed)?)?;
    Ok((position, tail))
}

pub(crate) fn public_turn(sid: &str, row: Value) -> Value {
    let status = match row["status"].as_str() {
        Some("running") => "streaming",
        Some("done") if row["prior_outcome"] == "suspended" => "suspended",
        Some("done") => "completed",
        Some("interrupted") => "cancelled",
        _ => "failed",
    };
    let mut cost = json!({"total_cost":row["total_cost"]});
    for key in ["provider", "model"] {
        if let Some(value) = row.get(key) {
            cost[key] = value.clone();
        }
    }
    let time = |key| row[key].as_i64().unwrap_or_default();
    json!({"turn_id":row["id"],"position":row["position"],"session_id":sid,"role":"assistant",
        "status":status,"request":row["user_request"],"request_kind":row["request_kind"],"council":null,
        "content":row["content"],"iteration_count":row["iteration_count"],"duration_ms":row["duration_ms"],
        "created_at":row["created_at"],"completed_at":time("created_at").saturating_add(time("duration_ms")),
        "cost":cost,"tokens":{"input":row["input_tokens"],"input_regular":row["input_regular_tokens"],
        "cache_created":row["input_cache_write_tokens"],"cached":row["input_cache_read_tokens"],
        "output":row["output_tokens"],"reasoning":row["output_reasoning_tokens"]}})
}

pub(super) async fn detail(
    store: &SqliteStore,
    sid: String,
    tid: String,
) -> StoreResult<Option<Value>> {
    let Some(row) = saved(store, &sid, Some(&tid)).await?.into_iter().next() else {
        return Ok(None);
    };
    let mut turn = public_turn(&sid, row);
    if turn["status"] != "streaming" {
        turn["confidence"] = Value::Null;
        let rates = store.query("WITH active AS (SELECT id,error FROM session_turn_state
            WHERE session_turn_soul_id=?1 ORDER BY version DESC LIMIT 1),
            calls AS (SELECT i.* FROM session_turn_iteration i JOIN active s ON i.session_turn_state_id=s.id)
            SELECT vis_doc((SELECT error FROM active)) error,
                sum(llm_full_duration_ms) FILTER (WHERE llm_full_duration_ms>0) ms,
                sum(output_tokens) FILTER (WHERE llm_full_duration_ms>0) n,
                sum(input_tokens) total_input,
                (SELECT input_tokens FROM calls WHERE input_tokens>0 ORDER BY position DESC LIMIT 1) last_input,
                (SELECT vis_doc(request_health) FROM calls WHERE input_tokens>0 ORDER BY position DESC LIMIT 1) health
            FROM calls",json!([tid])).await?;
        let stats = &rates[0];
        turn["error"] = stats["error"]
            .as_str()
            .map(document)
            .transpose()?
            .unwrap_or_default();
        let rate = stats["ms"]
            .as_u64()
            .zip(stats["n"].as_u64())
            .and_then(|(time, output)| {
                (time > 0 && output > 0).then(|| output as f64 * 1000.0 / time as f64)
            });
        vis_core::turns::terminal_fields(&mut turn, rate);
        #[cfg(feature = "browser-turns")]
        if let Some(health) = stats["health"].as_str().map(document).transpose()? {
            turn["utilization"] = vis_engine::request_health::utilization(
                &health,
                stats["last_input"].as_u64().unwrap_or_default(),
                stats["total_input"].as_u64().unwrap_or_default(),
            );
        }
        #[cfg(feature = "browser-turns")]
        if let Some(amount) = store.cost.borrow().get(&sid, &tid) {
            amount.fields(&mut turn["cost"]);
        }
        // A live completion has its own presentation IDs. The transcript keeps
        // the saved IDs. Do not look up events before checking turn ownership.
        let terminal = match turn["status"].as_str() {
            Some("cancelled") => "turn.cancelled",
            Some("failed") => "turn.failed",
            _ => "turn.completed",
        };
        let rows = store.sidecar(&[statement(
            "WITH history AS (SELECT seq,row FROM event_row WHERE sid=?1 AND json_extract(row,'$.turn_id')=?2)
             SELECT (SELECT json_extract(row,'$.content') FROM history WHERE json_extract(row,'$.type')=?3 ORDER BY seq DESC LIMIT 1) content,
                    (SELECT seq FROM history WHERE json_extract(row,'$.type')='turn.started' ORDER BY seq LIMIT 1) start_seq,
                    (SELECT row FROM history WHERE json_extract(row,'$.type')='turn.started' ORDER BY seq DESC LIMIT 1) started",
            json!([sid,tid,terminal]),
        )]).await?;
        let event = &rows[0][0];
        if let Some(content) = event["content"].as_str() {
            turn["content"] = serde_json::from_str(content).map_err(|_| Failed)?;
        }
        if let Some(started) = event["started"].as_str() {
            let start: Value = serde_json::from_str(started).map_err(|_| Failed)?;
            turn["event_start_seq"] = event["start_seq"].clone();
            for key in ["started_at", "idempotency_key"] {
                if let Some(value) = start.get(key) {
                    turn[key] = value.clone();
                }
            }
            #[cfg(feature = "browser-turns")]
            if let Some(preview) = turn["request"]
                .as_str()
                .and_then(|s| vis_engine::queue::request_previews(s).request)
            {
                turn["request_preview"] = json!(preview);
            }
        }
    }

    Ok(Some(turn))
}

const ITERATION: &str = "i.id,i.position,i.status,i.created_at,i.finished_at,
        coalesce(vis_text(i.code),'') code,vis_text(i.llm_thinking) thinking,
        vis_text(coalesce(i.llm_assistant_raw,i.llm_assistant_prose)) assistant_prose,
        vis_doc(i.tool_calls) forms,vis_doc(i.presentation_content) presentation_content,
        vis_doc(i.presentation_repair) presentation_repair,vis_doc(i.user_input) user_input,
        vis_doc(i.council_input) council_input,vis_doc(i.council_publications) council_publications,
        i.presentation_status,i.eval_duration_ms duration_ms,i.llm_full_duration_ms,
        i.llm_actual_provider provider,i.llm_actual_model model,i.llm_selected_provider,i.llm_selected_model,
        i.is_llm_fallback,i.is_llm_returned_empty_code is_returned_empty_code,
        coalesce(i.input_tokens,0) input_tokens,coalesce(i.input_regular_tokens,0) input_regular_tokens,
        coalesce(i.input_cache_write_tokens,0) input_cache_write_tokens,
        coalesce(i.input_cache_read_tokens,0) input_cache_read_tokens,coalesce(i.output_tokens,0) output_tokens,
        coalesce(i.output_reasoning_tokens,0) output_reasoning_tokens,coalesce(i.cost_usd,0.0) cost_usd,
        i.prompt_cache_reusable_tokens,i.prompt_cache_continuity,
        (SELECT CASE WHEN count(*)>0 THEN json_group_array(json(event_json) ORDER BY position) END
         FROM llm_routing_event WHERE session_turn_iteration_id=i.id) llm_routing_trace";

/// Return the latest attempt, or a prefix if its iteration IDs still match.
pub(super) async fn trace(
    store: &SqliteStore,
    sid: String,
    tid: String,
    prefix: Option<(usize, String)>,
) -> StoreResult<Value> {
    let mut rows = store.query(&format!("{} SELECT {ITERATION}
        FROM chain c JOIN session_turn_soul q ON q.session_state_id=c.id {}
        LEFT JOIN session_turn_iteration i ON i.session_turn_state_id=ts.id WHERE q.id=?2 ORDER BY i.position",sql::CHAIN,sql::TURN_JOIN),json!([sid,tid])).await?;
    if rows.is_empty() {
        return Ok(json!({"iterations":[]}));
    }
    rows.retain(|row| row["id"].is_string());
    let mut reply = json!({});
    if let Some((count, expected)) = prefix {
        let ids = rows
            .iter()
            .filter_map(|row| row["id"].as_str())
            .collect::<Vec<_>>();
        let bytes = serde_json::to_vec(&ids).map_err(|_| Failed)?;
        let revision = vis_codec::etag::sha256_hex(&bytes);
        if count > 0 && count <= rows.len() && expected == revision {
            rows.truncate(count);
            reply["prefix_revision"] = json!(revision);
        } else {
            reply["trace_revision"] = json!(revision);
        }
    }
    if !rows.is_empty() {
        let gallery = artifacts::turn(store, &sid, &tid).await?;
        for row in &mut rows {
            let id = row["id"].clone();
            iteration(row)?;
            if let Some(items) = gallery.get(id.as_str().ok_or(Failed)?) {
                row["attachments"] = json!(items);
            }
        }
        activity::hydrate(store, &sid, &mut rows).await?;
    }
    reply["iterations"] = json!(rows);
    Ok(reply)
}

fn iteration(row: &mut Value) -> StoreResult<()> {
    let fields = row.as_object_mut().ok_or(Failed)?;
    fields.retain(|_, value| !value.is_null());
    fields.insert("type".into(), json!("iteration"));
    if let Some(trace) = fields.get_mut("llm_routing_trace") {
        *trace = serde_json::from_str(trace.as_str().ok_or(Failed)?).map_err(|_| Failed)?;
    }
    for key in [
        "forms",
        "presentation_content",
        "presentation_repair",
        "user_input",
        "council_input",
        "council_publications",
    ] {
        if let Some(encoded) = fields.get_mut(key) {
            *encoded = document(encoded.as_str().ok_or(Failed)?)?;
        }
    }
    if let Some(forms) = fields.get_mut("forms").and_then(Value::as_array_mut) {
        for form in forms.iter_mut().filter_map(Value::as_object_mut) {
            form.shift_remove("stdout_preview");
            form.shift_remove("model_text");
        }
        if forms.is_empty() {
            fields.shift_remove("forms");
        }
    }
    for key in ["is_llm_fallback", "is_returned_empty_code"] {
        let enabled = fields.get(key).and_then(Value::as_i64) == Some(1);
        fields.insert(key.into(), json!(enabled));
    }
    if let Some(code) = fields.get("code").cloned()
        && let Some(forms) = fields.get_mut("forms").and_then(Value::as_array_mut)
        && let [form] = forms.as_mut_slice()
        && let Some(form) = form.as_object_mut()
    {
        form.entry("src").or_insert(code);
    }
    if fields.contains_key("presentation_content") {
        fields.shift_remove("assistant_prose");
    }
    for (short, full) in [
        ("provider", "llm_actual_provider"),
        ("model", "llm_actual_model"),
    ] {
        if let Some(value) = fields.get(short).cloned() {
            fields.insert(full.into(), value);
        }
    }
    for (prefix, provider, model) in [
        ("llm_actual", "provider", "model"),
        (
            "llm_selected",
            "llm_selected_provider",
            "llm_selected_model",
        ),
    ] {
        let (provider, model) = (fields.get(provider), fields.get(model));
        if provider.is_some() || model.is_some() {
            fields.insert(prefix.into(), json!({"provider":provider,"model":model}));
        }
    }
    if fields
        .get("thinking")
        .and_then(Value::as_str)
        .is_none_or(|s| s.trim().is_empty())
    {
        fields.insert("thinking".into(), Value::Null);
    }
    Ok(())
}

// Limit the totals to the current version of each turn owned by this session.
const USAGE_SCOPE: &str = "WITH eligible AS (SELECT s.id,q.position,q.created_at,s.duration_ms,s.llm_root_provider,s.llm_root_model
    FROM session_state st CROSS JOIN session_turn_soul q ON q.session_state_id=st.id
    CROSS JOIN session_turn_state s ON s.id=(SELECT id FROM session_turn_state WHERE session_turn_soul_id=q.id ORDER BY version DESC LIMIT 1)
    WHERE st.session_soul_id=?1 AND (st.parent_state_id IS NOT NULL OR q.created_at>=st.created_at))";
const CALLS: &str =
    "FROM eligible e CROSS JOIN session_turn_iteration i ON i.session_turn_state_id=e.id";

pub(crate) async fn usage(store: &SqliteStore, sid: String) -> StoreResult<Option<Value>> {
    let rows = store.queries(&[
        statement(&format!("{USAGE_SCOPE} SELECT count(*) turn_count,coalesce(sum(duration_ms),0) duration_ms,min(created_at) first_turn_at,max(created_at) last_turn_at FROM eligible"), json!([sid])),
        statement(&format!("{USAGE_SCOPE} SELECT llm_root_provider provider,llm_root_model model FROM eligible WHERE llm_root_model IS NOT NULL ORDER BY created_at DESC LIMIT 1"), json!([sid])),
        statement(&format!("{USAGE_SCOPE} SELECT count(*) iteration_count,coalesce(sum(i.input_tokens),0) input_tokens,coalesce(sum(i.input_regular_tokens),0) input_regular_tokens,
            coalesce(sum(i.input_cache_write_tokens),0) input_cache_write_tokens,coalesce(sum(i.input_cache_read_tokens),0) input_cache_read_tokens,
            coalesce(sum(i.output_tokens),0) output_tokens,coalesce(sum(i.output_reasoning_tokens),0) output_reasoning_tokens,coalesce(sum(i.cost_usd),0.0) cost_usd,
            coalesce(sum(i.prompt_cache_reusable_tokens),0) prompt_cache_reusable_tokens,coalesce(sum(min(i.prompt_cache_reusable_tokens,i.input_cache_read_tokens)),0) prompt_cache_reused_tokens,
            coalesce(sum(i.prompt_cache_reusable_tokens>0),0) prompt_cache_sample_count,
            coalesce(sum(i.prompt_cache_reusable_tokens>0 AND i.prompt_cache_continuity IN ('rewrite','cache-context-changed')),0) prompt_cache_estimated_sample_count,
            coalesce(sum(i.prompt_cache_continuity='rewrite'),0) prompt_cache_rebuild_count,coalesce(sum(i.prompt_cache_continuity='expired'),0) prompt_cache_expired_count,
            coalesce(sum(i.tool_call_count),0) tool_call_count,coalesce(sum(i.tool_failure_count),0) tool_failure_count,coalesce(sum(i.fold_count),0) fold_count {CALLS}"), json!([sid])),
        statement(&format!("{USAGE_SCOPE}, calls AS (SELECT i.input_tokens,i.request_health,i.created_at,e.position AS turn,i.position AS iteration,
            row_number() OVER (ORDER BY e.position,i.position) call,count(*) OVER () total {CALLS})
            SELECT input_tokens last_request_tokens,turn,iteration,created_at measured_at,call,vis_doc(request_health) details,
            (call<total OR turn<(SELECT max(position) FROM eligible)) stale FROM calls WHERE input_tokens>0 ORDER BY call DESC LIMIT 1"), json!([sid])),
    ]).await?;
    if rows[0][0]["turn_count"].as_i64().ok_or(Failed)? == 0 {
        return Ok(None);
    }
    let mut usage = serde_json::Map::new();
    for index in 0..=2 {
        if let Some(fields) = rows[index][0].as_object() {
            usage.extend(
                fields
                    .iter()
                    .filter(|(_, v)| !v.is_null())
                    .map(|(k, v)| (k.clone(), v.clone())),
            );
        }
    }
    if let Some(fields) = rows[3][0].as_object() {
        let details = fields
            .get("details")
            .and_then(Value::as_str)
            .map(document)
            .transpose()?;
        let mut health = details
            .and_then(|v| v.as_object().cloned())
            .unwrap_or_default();
        if let Some(Value::String(digest)) = health.shift_remove("roots-digest") {
            let roots = store
                .query(
                    "SELECT vis_doc(roots) AS doc FROM request_roots WHERE digest=?1",
                    json!([digest]),
                )
                .await?;
            let roots = roots
                .first()
                .and_then(|row| row["doc"].as_str())
                .map(document)
                .transpose()?
                .unwrap_or_else(|| json!([]));
            health.insert("roots".into(), roots);
        }
        health.extend(
            fields
                .iter()
                .filter(|(k, _)| *k != "details")
                .map(|(k, v)| (k.clone(), v.clone())),
        );
        health.insert(
            "stale".into(),
            json!(fields.get("stale").and_then(Value::as_i64) == Some(1)),
        );
        usage.insert("health".into(), Value::Object(health));
    }
    if let Some(cost) = usage.get("cost_usd").cloned() {
        usage.insert("total_cost_usd".into(), cost);
    }
    Ok(Some(Value::Object(usage)))
}

pub(super) async fn transcript(
    store: &SqliteStore,
    sid: String,
    query: TranscriptQuery,
) -> StoreResult<TranscriptPage> {
    let rows = store.queries(&[statement(&format!("{} SELECT count(*) n FROM chain c JOIN session_turn_soul q ON q.session_state_id=c.id {}",sql::CHAIN,sql::TURN_JOIN),json!([sid]))]).await?;
    let total = rows[0][0]["n"].as_i64().ok_or(Failed)?;
    let limit = query.limit.unwrap_or(total).clamp(0, total);
    let offset = query.offset.unwrap_or(total - limit).clamp(0, total);
    let mut result = store
        .queries(&[saved_query(None, &sid, limit, offset)])
        .await?;
    let turns = decode_rows(&mut result[0])?;
    let ids = turns
        .iter()
        .map(|row| row["id"].as_str().map(str::to_owned).ok_or(Failed))
        .collect::<StoreResult<Vec<_>>>()?;
    let mut by_turn = HashMap::<_, Vec<_>>::new();
    if !ids.is_empty() {
        let mut steps = store
            .query(
                &format!(
                    "{} SELECT q.id tid,{ITERATION}
            FROM chain c JOIN session_turn_soul q ON q.session_state_id=c.id {}
            JOIN session_turn_iteration i ON i.session_turn_state_id=ts.id
            WHERE q.id IN (SELECT value FROM json_each(?2)) ORDER BY i.position",
                    sql::CHAIN,
                    sql::TURN_JOIN
                ),
                json!([sid, json!(ids).to_string()]),
            )
            .await?;
        let mut gallery = artifacts::turns(store, &sid, json!(ids)).await?;
        for row in &mut steps {
            iteration(row)?;
            if let Some(items) = row["id"].as_str().and_then(|id| gallery.remove(id)) {
                row["attachments"] = json!(items);
            }
        }
        activity::hydrate(store, &sid, &mut steps).await?;
        for mut row in steps {
            let tid = row
                .as_object_mut()
                .ok_or(Failed)?
                .shift_remove("tid")
                .and_then(|v| v.as_str().map(str::to_owned))
                .ok_or(Failed)?;
            by_turn.entry(tid).or_default().push(row);
        }
    }
    let max_inline = match query.attachments {
        vis_core::store::TranscriptAttachments::Descriptors => Some(-1),
        vis_core::store::TranscriptAttachments::InlineSmall => Some(256 * 1024),
        vis_core::store::TranscriptAttachments::Full => None,
    };
    let mut attachments = turn_attachments::read(store, &sid, &ids, None, max_inline).await?;
    let rows = turns
        .into_iter()
        .zip(ids.iter())
        .map(|(mut fields, id)| {
            if let Some(fields) = fields.as_object_mut()
                && fields.get("council").is_some_and(Value::is_null)
            {
                fields.shift_remove("council");
            }
            let request = fields
                .as_object_mut()
                .and_then(|row| row.shift_remove("user_request"));
            if let Some(request) = request {
                fields["request"] = request;
            }
            if let Some(items) = attachments.remove(id) {
                fields["attachments"] = json!(items);
            }
            TranscriptTurn {
                id: id.clone(),
                fields,
                iterations: by_turn.remove(id).unwrap_or_default(),
            }
        })
        .collect();
    Ok(TranscriptPage {
        total,
        offset,
        rows,
    })
}
