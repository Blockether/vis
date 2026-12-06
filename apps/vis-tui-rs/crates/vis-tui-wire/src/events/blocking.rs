//! A blocking turn has its own cursor and retry budget, independent of the mirror.

use super::{Frames, IDLE_WAIT, activity::Receipts, next_cursor, open, reconnect_delay};
use crate::{
    Client, Error,
    model::{
        QUEUE_MIRROR_EVENTS, TERMINAL_TURN_EVENTS, TURN_METADATA_KEYS, TURN_SETTLED_STATUSES,
        TURN_WAIT_REASONS,
    },
};
use serde_json::{Value, json};
use tokio::time::{Instant, sleep, timeout_at};

const MAX_RECONNECTS: u32 = 5;

#[derive(Debug, thiserror::Error)]
pub enum WaitError {
    #[error("Lost connection to the gateway daemon before the turn finished.")]
    Disconnected,
    #[error(transparent)]
    Gateway(#[from] Error),
}

/// Start at zero, then reconnect from the last delivered frame, including
/// skipped sibling frames. Dropping this future closes its current feed.
pub async fn wait_for_turn<F: Future<Output = ()>>(
    client: &Client,
    session: &str,
    turn: &str,
    mut forward: impl FnMut(Value) -> F,
) -> Result<Value, WaitError> {
    let mut cursor = 0;
    for attempt in 0..=MAX_RECONNECTS {
        match read(client, session, turn, &mut cursor, &mut forward).await {
            Ok(Some((event, row))) => {
                let row = if row.is_some() || wait_reason(&event) == Some("turn-deleted") {
                    row
                } else {
                    read_turn(client, session, turn).await?
                };
                return Ok(settlement(event, row, turn));
            }
            Ok(None) | Err(Error::Transport { .. } | Error::Status { .. }) => {
                if attempt < MAX_RECONNECTS {
                    sleep(reconnect_delay(attempt)).await;
                }
            }
            Err(error) => return Err(error.into()),
        }
    }
    Err(WaitError::Disconnected)
}

async fn read<F: Future<Output = ()>>(
    client: &Client,
    session: &str,
    turn: &str,
    cursor: &mut i64,
    forward: &mut impl FnMut(Value) -> F,
) -> Result<Option<(Value, Option<Value>)>, Error> {
    let Some(mut response) = open(client, Some(&format!("{session}:{cursor}"))).await? else {
        return Ok(None);
    };
    let mut frames = Frames::default();
    let mut receipts = Receipts::default();
    let mut deadline = Instant::now() + IDLE_WAIT;
    while let Ok(Ok(Some(chunk))) = timeout_at(deadline, response.chunk()).await {
        for byte in chunk {
            if matches!(byte, b'\r' | b'\n') {
                deadline = Instant::now() + IDLE_WAIT;
            }
            let Some(mut event) = frames.push(byte) else {
                continue;
            };
            if event["session_id"].as_str() != Some(session) {
                continue;
            }
            receipts.decode(&mut event);
            let next = next_cursor(*cursor, &mut event);
            let own = event["turn_id"] == turn;
            let kind = event["type"].as_str().unwrap_or_default();
            let elided = kind == "event.elided";
            if elided || kind == "subscription.ready" {
                let rewind = event["is_repair"] == true;
                let probe = if elided {
                    own || event["turn_id"].is_null()
                } else {
                    rewind || event["current_turn_id"] != turn
                };
                if elided || rewind {
                    forward(event).await;
                }
                if probe
                    && let Some(row) = read_turn(client, session, turn).await?
                    && row["status"]
                        .as_str()
                        .is_some_and(|s| TURN_SETTLED_STATUSES.contains(&s))
                {
                    let event = json!({"type":"turn.completed", "turn_id":turn, "status":row["status"],
                        "into_turn_id":row["into_turn_id"], "iteration":row["iteration"]});
                    *cursor = next;
                    return Ok(Some((event, Some(row))));
                }
            } else if own && TERMINAL_TURN_EVENTS.contains(&kind) {
                *cursor = next;
                return Ok(Some((event, None)));
            } else if own && let Some(reason) = wait_reason(&event) {
                if reason == "turn-deleted" {
                    *cursor = next;
                    return Ok(Some((event, None)));
                }
                if TURN_SETTLED_STATUSES.contains(&reason) {
                    event["status"] = json!(reason);
                    event["type"] = json!("turn.completed");
                    *cursor = next;
                    return Ok(Some((event, None)));
                }
                forward(event).await;
            } else if own || QUEUE_MIRROR_EVENTS.contains(&kind) {
                forward(event).await;
            }
            *cursor = next;
        }
    }
    Ok(None)
}

fn wait_reason(event: &Value) -> Option<&'static str> {
    TURN_WAIT_REASONS
        .iter()
        .find_map(|&(kind, reason)| (event["type"] == kind).then_some(reason))
}

async fn read_turn(client: &Client, session: &str, turn: &str) -> Result<Option<Value>, Error> {
    match client.state_turn(session, turn).await {
        Err(Error::Status {
            status: reqwest::StatusCode::NOT_FOUND,
            ..
        }) => Ok(None),
        result => result.map(Some),
    }
}

fn settlement(event: Value, row: Option<Value>, turn: &str) -> Value {
    if wait_reason(&event) == Some("turn-deleted") {
        return json!({"turn_id":turn, "status":"deleted"});
    }
    let mut result = row.unwrap_or_else(|| json!({}));
    if !result.is_object() {
        result = json!({});
    }
    for &key in TURN_METADATA_KEYS {
        if !event[key].is_null() {
            result[key] = event[key].clone();
        }
    }
    if result["content"].as_array().is_none_or(Vec::is_empty) {
        result["content"] = event["content"]
            .as_array()
            .cloned()
            .map(Value::Array)
            .unwrap_or_else(|| json!([]));
    }
    let status = event["status"]
        .as_str()
        .unwrap_or(match event["type"].as_str() {
            Some("turn.failed") => "failed",
            Some("turn.cancelled") => "cancelled",
            _ => "completed",
        });
    result["turn_id"] = json!(turn);
    result["status"] = json!(status);
    if result["iteration_count"].is_null() {
        result["iteration_count"] = json!(1);
    }
    if status == "sent" {
        result["into_turn_id"] = event["into_turn_id"].clone();
        result["iteration"] = event["iteration"].clone();
    }
    if status == "failed" || event["type"] == "turn.failed" {
        let error = result["content"]
            .as_array()
            .into_iter()
            .flatten()
            .find_map(|block| {
                (block["type"] == "error")
                    .then(|| block["message"].as_str())
                    .flatten()
            })
            .or_else(|| event["error"].as_str())
            .unwrap_or("turn failed");
        result["error"] = json!(error);
    }
    result
}
