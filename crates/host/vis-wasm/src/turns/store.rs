//! Browser writes use the same schema generation and payload encoding as native.
use crate::{
    SqliteStore,
    ports::{BrowserClock, BrowserRandom},
    sql,
    sqlite::{
        statement,
        turn_read::{public_turn, saved},
    },
};
use serde_json::{Value, json};
use vis_core::{
    ports::{Clock, Random},
    store::{StoreError::Failed, StoreResult},
};
use vis_engine::{
    driver::{Record, Run},
    queue::{HoldReason, SessionQueue, Status, Turn},
};

pub(super) fn document(value: Value) -> String {
    json!({"version":1,"value":value}).to_string()
}

pub(super) async fn save_queue(
    store: &SqliteStore,
    sid: &str,
    queue: &SessionQueue,
    launch: Option<&str>,
) -> StoreResult<()> {
    commit_queue(store, sid, queue, launch, &[]).await
}

pub(super) async fn commit_queue(
    store: &SqliteStore,
    sid: &str,
    queue: &SessionQueue,
    launch: Option<&str>,
    sent: &[&Turn],
) -> StoreResult<()> {
    let now = BrowserClock.wall_ms();
    let mut statements = vec![
        statement(
            "DELETE FROM gateway_pending_turn WHERE session_id=?1 AND kind='queued'",
            json!([sid]),
        ),
        statement(
            "DELETE FROM gateway_queue_hold WHERE session_id=?1",
            json!([sid]),
        ),
    ];
    if let Some(reason) = queue.hold_reason() {
        statements.push(statement("INSERT INTO gateway_queue_hold(session_id,payload,updated_at) VALUES(?1,vis_pack_doc(?2),?3)",json!([sid,document(json!({"reason":reason})),now])));
    }
    for (position, turn) in queue.queued().enumerate() {
        statements.push(statement("INSERT INTO gateway_pending_turn(turn_id,session_id,kind,position,payload,updated_at) VALUES (?1,?2,'queued',?3,vis_pack_doc(?4),?5)",json!([turn.turn_id,sid,position,document(json!({"turn":turn,"input":turn.input})),now])));
    }
    for turn in sent {
        if let Some(key) = &turn.presentation.idempotency_key {
            statements.push(launch_receipt(sid, turn, key, now)?);
        }
    }
    // Claim and remove a queued row in the same commit, before provider I/O.
    if let Some(turn) = launch.and_then(|id| queue.get(id)) {
        statements.extend(start(sid, turn)?);
        if let Some(key) = &turn.presentation.idempotency_key {
            statements.push(launch_receipt(sid, turn, key, now)?);
        }
        if let Some(entry) = turn.council_entry_id {
            statements.push(super::team::bind(sid, &turn.turn_id, entry));
        }
        statements.extend(super::attachments::inserts(sid, turn, now)?);
    }
    store.queries(&statements).await?;
    Ok(())
}

const RECEIPT_OWNER: &str = "com.blockether.vis.internal.gateway.state";
const LAUNCHED: &str = r#""rust-launched-turn""#;

fn launch_receipt(sid: &str, turn: &Turn, key: &str, now: u64) -> StoreResult<Value> {
    Ok(statement("INSERT INTO extension_aggregate(id,extension_id,aggregate_key,kind,index_data,content,session_soul_id,created_at,updated_at)
        VALUES(?1,?2,?3,?4,?5,vis_pack_doc(?6),?7,?8,?8)",
        json!([BrowserRandom.uuid().ok_or(Failed)?, RECEIPT_OWNER, json!(turn.turn_id).to_string(), LAUNCHED,
            json!({"idempotency_key":key}).to_string(), document(super::turn_wire(turn)), sid, now])))
}

pub(super) async fn receipt(
    store: &SqliteStore,
    sid: &str,
    key: &str,
) -> StoreResult<Option<Value>> {
    let rows = store.queries(&[statement("SELECT vis_doc(content) body FROM extension_aggregate
        WHERE extension_id=?1 AND kind=?2 AND session_soul_id=?3 AND json_extract(index_data,'$.idempotency_key')=?4
        ORDER BY updated_at DESC LIMIT 1", json!([RECEIPT_OWNER, LAUNCHED, sid, key]))]).await?;
    let Some(row) = rows[0].get(0) else {
        return Ok(None);
    };
    let mut doc: Value =
        serde_json::from_str(row["body"].as_str().ok_or(Failed)?).map_err(|_| Failed)?;
    let mut receipt = doc["value"].take();
    let tid = receipt["turn_id"].as_str().ok_or(Failed)?;
    if let Some(row) = saved(store, sid, Some(tid)).await?.into_iter().next()
        && let (Some(out), Value::Object(current)) =
            (receipt.as_object_mut(), public_turn(sid, row))
    {
        out.extend(current);
    }
    Ok(Some(receipt))
}

fn start(sid: &str, turn: &Turn) -> StoreResult<[Value; 2]> {
    let id = &turn.turn_id;
    let state = BrowserRandom.uuid().ok_or(Failed)?;
    let now = BrowserClock.wall_ms();
    Ok([
        statement(&format!("INSERT INTO session_turn_soul(id,session_state_id,position,user_request,request_kind,council_entry_id,created_at)
            SELECT ?2,p.id,(SELECT coalesce(max(position)+1,1) FROM session_turn_soul WHERE session_state_id=p.id),vis_pack_text(?3),?4,?5,?6 FROM ({}) p",sql::LATEST_STATE),json!([sid,id,turn.presentation.request,turn.request_kind,turn.council_entry_id,now])),
        statement("INSERT INTO session_turn_state(id,session_turn_soul_id,version,status,created_at) VALUES(?1,?2,0,'running',?3)",json!([state,id,now])),
    ])
}

pub(super) async fn load_queue(
    store: &SqliteStore,
    sid: &str,
) -> StoreResult<(Vec<Turn>, Option<HoldReason>)> {
    let rows = store.queries(&[
        statement("SELECT vis_doc(payload) doc FROM gateway_pending_turn WHERE session_id=?1 AND kind='queued' ORDER BY position",json!([sid])),
        statement("SELECT vis_doc(payload) doc FROM gateway_queue_hold WHERE session_id=?1",json!([sid])),
    ]).await?;
    let turns = rows[0]
        .as_array()
        .ok_or(Failed)?
        .iter()
        .map(|row| {
            let mut row: Value =
                serde_json::from_str(row["doc"].as_str().ok_or(Failed)?).map_err(|_| Failed)?;
            let mut turn: Turn =
                serde_json::from_value(row["value"]["turn"].take()).map_err(|_| Failed)?;
            turn.input =
                serde_json::from_value(row["value"]["input"].take()).map_err(|_| Failed)?;
            Ok(turn)
        })
        .collect::<StoreResult<Vec<_>>>()?;
    let reason = rows[1][0]["doc"]
        .as_str()
        .map(|wire| {
            let doc: Value = serde_json::from_str(wire).map_err(|_| Failed)?;
            Ok(if doc["value"]["reason"] == "turn_interrupted" {
                HoldReason::TurnInterrupted
            } else {
                HoldReason::TurnFailed
            })
        })
        .transpose()?;
    Ok((turns, reason))
}

pub(super) async fn orphans(store: &SqliteStore, keep: &str) -> StoreResult<Vec<(String, String)>> {
    let rows = store.queries(&[statement("SELECT q.id AS tid,s.session_soul_id AS sid FROM session_turn_state r
        JOIN session_turn_soul q ON q.id=r.session_turn_soul_id JOIN session_state s ON s.id=q.session_state_id
        WHERE r.status='running' AND q.id NOT IN (SELECT value FROM json_each(?1))",json!([keep]))]).await?;
    rows[0]
        .as_array()
        .ok_or(Failed)?
        .iter()
        .map(|row| {
            Ok((
                row["sid"].as_str().ok_or(Failed)?.into(),
                row["tid"].as_str().ok_or(Failed)?.into(),
            ))
        })
        .collect()
}

pub(super) async fn recover(store: &SqliteStore, keep: &str) -> StoreResult<()> {
    let message = "Warning: Turn interrupted - the server was restarted before this answer could finalize. Re-send the message to retry.";
    store.queries(&[
        statement("INSERT OR IGNORE INTO gateway_queue_hold(session_id,payload,updated_at)
            SELECT DISTINCT p.session_id,vis_pack_doc(?1),?2 FROM gateway_pending_turn p
            JOIN session_state s ON s.session_soul_id=p.session_id
            JOIN session_turn_soul q ON q.session_state_id=s.id
            JOIN session_turn_state r ON r.session_turn_soul_id=q.id
            WHERE p.kind='queued' AND r.status='running' AND q.id NOT IN (SELECT value FROM json_each(?3))",
            json!([document(json!({"reason":HoldReason::TurnInterrupted})),BrowserClock.wall_ms(),keep])),
        statement("UPDATE session_turn_state SET status='interrupted',prior_outcome='cancelled',
            content_json=vis_pack_text(json_array(json_object('id','block_'||vis_uuid(),'type','error','code','turn_interrupted','message',?2,'retryable',json('true')))) WHERE status='running'
          AND session_turn_soul_id NOT IN (SELECT value FROM json_each(?1))",json!([keep,message])),
        statement("DELETE FROM gateway_pending_turn WHERE kind='parked' AND owner_pid IS NULL",json!([])),
        statement("UPDATE council_ping AS p SET state='interrupted' WHERE state IN ('pending','delivered')
            AND EXISTS (SELECT 1 FROM council_entry e WHERE e.id=p.entry_id AND e.reply_required=1)
            AND EXISTS (SELECT 1 FROM session_turn_state t WHERE t.session_turn_soul_id=p.activation_id AND t.status='interrupted')",json!([])),
        statement("UPDATE session_agent SET status='cancelled',finished_at=?1 WHERE status IN ('queued','running','waiting')",json!([BrowserClock.wall_ms()])),
    ]).await?;
    Ok(())
}

pub(super) async fn record(
    host: &super::BrowserTurnHost,
    run: &Run,
    record: Record,
    pricing: &Value,
    health: Option<super::MeasuredRequest>,
    outputs: Vec<super::attachments::Published>,
) -> StoreResult<bool> {
    let store = &host.store;
    let id = &run.turn_id;
    let write = match record {
        Record::Start(_) => {
            // Admission already created the row.
            store.cost.borrow_mut().begin(&run.session_id, id);
            return Ok(true);
        }
        Record::Step(step) => {
            let iteration = BrowserRandom.uuid().ok_or(Failed)?;
            let thinking = step.thinking();
            let forms = step.stored_forms();
            let code = step
                .forms
                .iter()
                .map(|f| f.code.as_str())
                .collect::<Vec<_>>()
                .join("\n\n");
            let fallback = step.is_llm_fallback();
            let events = step.routing_events();
            let route = step.assistant.origin;
            let amount = step
                .usage
                .as_ref()
                .and_then(|usage| vis_model::pricing::price(pricing, usage));
            let cost = amount
                .map(vis_model::pricing::Breakdown::total)
                .unwrap_or_default();
            let usage = step.usage.unwrap_or_default();
            let now = BrowserClock.wall_ms();
            let encoded_health = health
                .as_ref()
                .map(|h| {
                    use vis_codec::storage::{from_json, json_document};
                    json_document(&from_json(&h.fields, true))
                })
                .transpose()
                .map_err(|_| Failed)?;
            let mut writes = vec![statement("INSERT INTO session_turn_iteration(id,session_turn_state_id,position,status,created_at,finished_at,
                code,tool_calls,llm_thinking,presentation_content,presentation_status,llm_actual_provider,llm_actual_model,llm_assistant_prose,
                input_tokens,input_regular_tokens,input_cache_write_tokens,input_cache_read_tokens,output_tokens,output_reasoning_tokens,tool_call_count,tool_failure_count,cost_usd,
                eval_duration_ms,llm_full_duration_ms,is_llm_returned_empty_code,llm_selected_provider,llm_selected_model,is_llm_fallback,
                request_health,prompt_cache_reusable_tokens,prompt_cache_continuity)
                SELECT ?2,id,?3,'done',?4,?4,vis_pack_text(?5),vis_pack_doc(?6),vis_pack_text(?7),vis_pack_doc(?8),?9,?10,?11,vis_pack_text(?20),?12,?13,?14,?15,?16,?17,?18,?19,?21,?22,?23,?24,?25,?26,?27,vis_pack_doc(?28),?29,?30
                FROM session_turn_state WHERE session_turn_soul_id=?1 AND version=0 AND status='running' RETURNING id",
                json!([id,iteration,step.position,now,code,document(json!(forms)),thinking,
                    step.presentation.as_ref().map(|a|document(json!(a))),Option::<String>::None,
                    route.as_ref().map(|r|&r.provider),route.as_ref().map(|r|&r.model),usage.input,usage.regular_input(),usage.cache_write,usage.cache_read,usage.output,usage.reasoning,forms.len(),
                    step.forms.iter().filter(|f| f.result.error.is_some()).count(),step.assistant_prose,cost,step.duration_ms,step.model_duration_ms,
                    i64::from(step.forms.is_empty() && step.error.is_none()),
                    step.selected_route.as_ref().map(|r|&r.provider),step.selected_route.as_ref().map(|r|&r.model),
                    i64::from(fallback),encoded_health,
                    health.as_ref().map(|h|h.reusable),health.as_ref().map(|h|h.continuity)]))];
            for (position, mut event) in events.into_iter().enumerate() {
                let event_id = BrowserRandom.uuid().ok_or(Failed)?;
                if event.get("event/id").is_none() && event.get("at-ms").is_some() {
                    event["event/id"] = json!(event_id);
                }
                writes.push(statement(r#"INSERT INTO llm_routing_event(id,session_turn_iteration_id,position,event_type,
                    provider,model,from_provider,from_model,to_provider,to_model,status,reason,error,attempt,delay_ms,elapsed_ms,at_ms,event_json,created_at)
                    SELECT coalesce(?4->>'$."event/id"',?2),id,?3,?4->>'$."event/type"',?4->>'$.provider',?4->>'$.model',
                    ?4->>'$.from-provider',?4->>'$.from-model',?4->>'$.to-provider',?4->>'$.to-model',?4->>'$.status',
                    ?4->>'$.reason',?4->>'$.error',?4->>'$.attempt',?4->>'$.delay-ms',?4->>'$.elapsed-ms',?4->>'$.at-ms',?4,?5
                    FROM session_turn_iteration WHERE id=?1"#,json!([iteration,event_id,position,event.to_string(),now])));
            }
            writes.extend(super::attachments::image_inserts(
                id,
                &iteration,
                now,
                step.generated_images,
            )?);
            writes.extend(super::attachments::output_inserts(
                &run.session_id,
                id,
                &iteration,
                now,
                outputs,
            ));
            let written = store.queries(&writes).await?[0][0]["id"].is_string();
            if written && let Some(amount) = amount {
                store.cost.borrow_mut().add(&run.session_id, id, amount);
            }
            return Ok(written);
        }
        Record::End {
            outcome,
            completed_at,
        } => {
            let (status, prior) = match outcome.status {
                Status::Cancelled => ("interrupted", Some("cancelled")),
                Status::Failed => ("error", None),
                Status::Suspended => ("done", Some("suspended")),
                _ => ("done", None),
            };
            statement("UPDATE session_turn_state SET status=?2,iteration_count=?3,content_json=vis_pack_text(?4),prior_outcome=?5,error=vis_pack_doc(?6),duration_ms=max(0,?7-created_at),
                (input_tokens,input_regular_tokens,input_cache_write_tokens,input_cache_read_tokens,output_tokens,output_reasoning_tokens)=
                    (SELECT coalesce(sum(input_tokens),0),coalesce(sum(input_regular_tokens),0),coalesce(sum(input_cache_write_tokens),0),
                        coalesce(sum(input_cache_read_tokens),0),coalesce(sum(output_tokens),0),coalesce(sum(output_reasoning_tokens),0)
                    FROM session_turn_iteration WHERE session_turn_state_id=session_turn_state.id),
                total_cost_usd=coalesce((SELECT sum(cost_usd) FROM session_turn_iteration WHERE session_turn_state_id=session_turn_state.id),total_cost_usd),
                (llm_root_provider,llm_root_model)=(SELECT llm_actual_provider,llm_actual_model FROM session_turn_iteration
                    WHERE session_turn_state_id=session_turn_state.id AND llm_actual_model IS NOT NULL ORDER BY position LIMIT 1)
                WHERE session_turn_soul_id=?1 AND version=0 AND status='running'
                RETURNING id,status,input_tokens,output_tokens,total_cost_usd,duration_ms",json!([id,status,outcome.iteration_count,json!(outcome.content).to_string(),prior,outcome.error.map(|message|document(json!({"message":message}))),completed_at]))
        }
        Record::Park { .. } => return Ok(false),
    };
    let rows = store.queries(&[write]).await?;
    if rows[0][0]["id"].is_string() {
        host.events.record_turn(&run.session_id, &rows[0][0]);
        Ok(true)
    } else {
        Ok(false)
    }
}
