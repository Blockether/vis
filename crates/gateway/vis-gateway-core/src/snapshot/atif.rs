//! Read ATIF JSON as history, never as executable state or permissions.
use super::too_large;
use crate::ApiError;
use serde_json::{Value, json};
use vis_contract::calls::StoredCall;

fn invalid(reason: &str) -> ApiError {
    let text = format!("Invalid ATIF: {reason}");
    ApiError::new(400, "invalid-atif", text.clone()).public(text)
}

fn fields<const N: usize>(entries: [(&str, Value); N]) -> Value {
    Value::Object(pairs(entries).into_iter().collect())
}

fn pairs<const N: usize>(entries: [(&str, Value); N]) -> Vec<(String, Value)> {
    entries
        .into_iter()
        .map(|(key, value)| (key.to_owned(), value))
        .collect()
}

fn s(text: impl Into<String>) -> Value {
    Value::String(text.into())
}

fn int(n: i64) -> Value {
    json!(n)
}

fn objects<'a>(value: &'a Value, name: &str) -> Result<&'a [Value], ApiError> {
    if value.is_null() {
        return Ok(&[]);
    }
    value
        .as_array()
        .filter(|rows| rows.iter().all(Value::is_object))
        .map(Vec::as_slice)
        .ok_or_else(|| invalid(&format!("{name} must be an array of objects.")))
}

fn text(value: &Value) -> String {
    match value {
        Value::String(value) => value.clone(),
        Value::Null => String::new(),
        Value::Array(parts) => parts
            .iter()
            .filter_map(|p| p["text"].as_str())
            .collect::<Vec<_>>()
            .join("\n"),
        value => value.to_string(),
    }
}

fn nonblank(value: &Value) -> Option<&str> {
    value.as_str().filter(|v| !v.trim().is_empty())
}

fn optional_text(value: &Value) -> Value {
    value.as_str().map_or(Value::Null, s)
}

// ATIF times are UTC instants. Invalid or absent times keep the session time.
fn timestamp(value: &Value) -> Option<i64> {
    let (date, time) = value.as_str()?.strip_suffix('Z')?.split_once('T')?;
    if date.len() != 10 {
        return None;
    }
    let y: i64 = date.get(..4)?.parse().ok()?;
    let m: i64 = date.get(5..7)?.parse().ok()?;
    let d: i64 = date.get(8..)?.parse().ok()?;
    let leap = |y: i64| y % 4 == 0 && (y % 100 != 0 || y % 400 == 0);
    let days = [0, 31, 59, 90, 120, 151, 181, 212, 243, 273, 304, 334, 365];
    let dash = |at: usize| date.as_bytes().get(at) == Some(&b'-');
    if !dash(4) || !dash(7) || !(1..=12).contains(&m) {
        return None;
    }
    let m = m as usize;
    let (Some(&before), Some(&end)) = (days.get(m - 1), days.get(m)) else {
        return None;
    };
    if !(1..=end - before + i64::from(m == 2 && leap(y))).contains(&d) {
        return None;
    }
    let (clock, fraction) = time.split_once('.').unwrap_or((time, "0"));
    let colon = |at: usize| clock.as_bytes().get(at) == Some(&b':');
    if clock.len() != 8 || !colon(2) || !colon(5) {
        return None;
    }
    let h: i64 = clock.get(..2)?.parse().ok()?;
    let min: i64 = clock.get(3..5)?.parse().ok()?;
    let sec: i64 = clock.get(6..)?.parse().ok()?;
    if !(0..24).contains(&h)
        || !(0..60).contains(&min)
        || !(0..60).contains(&sec)
        || fraction.is_empty()
        || fraction.len() > 9
        || !fraction.bytes().all(|b| b.is_ascii_digit())
    {
        return None;
    }
    let ms = fraction
        .bytes()
        .chain([b'0'; 3])
        .take(3)
        .fold(0, |n, b| n * 10 + i64::from(b - b'0'));
    let to_year = |y: i64| {
        365 * y + (y - 1).div_euclid(4) - (y - 1).div_euclid(100) + (y - 1).div_euclid(400)
    };
    let day = to_year(y) - to_year(1970) + before + i64::from(m > 2 && leap(y)) + d - 1;
    Some(((day * 24 + h) * 3600 + min * 60 + sec) * 1000 + ms)
}

const TOKENS: &[(&str, &str)] = &[
    ("input_tokens", "prompt_tokens"),
    ("input_cache_read_tokens", "cached_tokens"),
    ("input_cache_write_tokens", "cache_creation_tokens"),
    ("output_tokens", "completion_tokens"),
    ("output_reasoning_tokens", "reasoning_tokens"),
];

fn integer(value: &Value, name: &str) -> Result<Option<i64>, ApiError> {
    if value.is_null() {
        return Ok(None);
    }
    value
        .as_i64()
        .filter(|n| *n >= 0)
        .map(Some)
        .ok_or_else(|| invalid(&format!("{name} must be a non-negative integer.")))
}

fn cost(value: &Value) -> Result<Option<f64>, ApiError> {
    if value.is_null() {
        return Ok(None);
    }
    value
        .as_f64()
        .filter(|n| *n >= 0.0 && n.is_finite())
        .map(Some)
        .ok_or_else(|| invalid("cost_usd must be a non-negative number."))
}

fn stored_calls(step: &Value) -> Result<Vec<StoredCall>, ApiError> {
    let calls = objects(&step["tool_calls"], "tool_calls")?;
    let observations = objects(&step["observation"]["results"], "results")?;
    let mut by_call = std::collections::BTreeMap::<_, Vec<_>>::new();
    for observation in observations {
        if let Some(id) = observation["source_call_id"].as_str() {
            by_call.entry(id).or_default().push(observation);
        }
    }
    let read = |call: &Value| {
        let id = nonblank(&call["tool_call_id"]);
        let observed = id.and_then(|id| by_call.remove(id)).unwrap_or_default();
        stored_call(call, &observed)
    };
    calls.iter().map(read).collect()
}

fn stored_call(call: &Value, observed: &[&Value]) -> Result<StoredCall, ApiError> {
    let id = nonblank(&call["tool_call_id"]);
    let name = nonblank(&call["function_name"]);
    let arguments = &call["arguments"];
    let (Some(id), Some(name), true) = (id, name, arguments.is_object()) else {
        return Err(invalid(
            "a tool call needs an id, a function name, and an arguments object.",
        ));
    };
    let extra = &call["extra"];
    let is_timeout = extra["is_timeout"] == true;
    let output = observed.iter().filter_map(|row| row.get("content"));
    let output = output.map(text).collect::<Vec<_>>().join("\n");
    let code = arguments["code"].as_str();
    let error = extra.get("error").or_else(|| {
        let mut errors = observed.iter().filter_map(|row| row["extra"].get("error"));
        errors.next()
    });
    let error = error.map(|error| text(error.get("message").unwrap_or(error)));
    Ok(StoredCall {
        src: Some(code.map_or_else(|| format!("{name} {arguments}"), str::to_owned)),
        tool_call_id: Some(id.to_owned()),
        tool_name: Some(name.to_owned()),
        stdout: Some(output.clone()),
        error: error.or_else(|| is_timeout.then(|| "The tool call timed out.".into())),
        is_timeout,
        is_repaired: extra["is_repaired"] == true,
        repaired_source: extra["repaired_source"].as_str().map(str::to_owned),
        atif_output: Some(output),
        atif_stdout_chars: integer(&extra["stdout_chars"], "stdout_chars")?
            .and_then(|chars| chars.try_into().ok()),
        ..StoredCall::default()
    })
}

fn row(user: &Value, steps: &[&Value], now: i64, pos: usize) -> Result<Value, ApiError> {
    let created = timestamp(&user["timestamp"]).unwrap_or(now);
    let mut finished = created;
    let mut iterations = Vec::new();
    let mut total = [0_i64; 6];
    let mut billed = 0.0;
    let mut answer = None;
    let mut final_answer = None;
    for step in steps {
        let metrics = &step["metrics"];
        let extra = &step["extra"];
        let cost = cost(&metrics["cost_usd"])?;
        billed += cost.unwrap_or_default();
        if extra["is_cache_warm"] == true {
            continue;
        }
        let time = timestamp(&step["timestamp"]).unwrap_or(created);
        let end = integer(&extra["finished_at"], "finished_at")?.unwrap_or(time);
        finished = finished.max(end);
        let calls = stored_calls(step)?;
        let failures = calls.iter().filter(|call| call.error.is_some()).count();
        let message = text(&step["message"]);
        let code = calls
            .iter()
            .filter_map(|call| call.src.as_deref())
            .collect::<Vec<_>>()
            .join("\n");
        let count = calls.len() as i64;
        let mut iteration = pairs([
            ("id", s(iterations.len().to_string())),
            (
                "status",
                s(if failures != 0 || extra.get("error").is_some() {
                    "error"
                } else {
                    "done"
                }),
            ),
            ("llm_actual_provider", optional_text(&extra["provider"])),
            ("llm_actual_model", optional_text(&step["model_name"])),
            ("llm_thinking", s(text(&step["reasoning_content"]))),
            ("llm_assistant_prose", s(message.clone())),
            (
                "tool_calls",
                if calls.is_empty() {
                    Value::Null
                } else {
                    s(json!(calls).to_string())
                },
            ),
            ("tool_call_count", int(count)),
            ("tool_failure_count", int(failures as i64)),
            ("code", s(code)),
            ("created_at", int(time)),
            ("finished_at", int(end)),
            ("cost_usd", cost.map_or(Value::Null, |v| json!(v))),
        ]);
        let mut counts = [None; 6];
        for ((i, (field, key)), count) in TOKENS.iter().enumerate().zip(counts.iter_mut()) {
            let parent = if matches!(i, 2 | 4) {
                &metrics["extra"]
            } else {
                metrics
            };
            *count = integer(&parent[key], key)?;
            iteration.push(((*field).to_owned(), count.map_or(Value::Null, int)));
        }
        counts[5] = counts[0].map(|n| {
            n.saturating_sub(counts[1].unwrap_or_default())
                .saturating_sub(counts[2].unwrap_or_default())
                .max(0)
        });
        iteration.push((
            "input_regular_tokens".to_owned(),
            counts[5].map_or(Value::Null, int),
        ));
        for (total, count) in total.iter_mut().zip(counts) {
            *total = total.saturating_add(count.unwrap_or_default());
        }
        iterations.push(Value::Object(iteration.into_iter().collect()));
        if extra["is_final"] == true {
            final_answer = Some(message.clone());
        }
        answer = Some(message);
    }
    if !billed.is_finite() {
        return Err(invalid("total cost must be finite."));
    }
    let content = match final_answer.or(answer).filter(|s| !s.trim().is_empty()) {
        Some(answer) => {
            json!([{"id":format!("block_atif-{pos}"),"type":"prose","markdown":answer}])
        }
        None => json!([]),
    };
    Ok(fields([
        (
            "soul",
            fields([
                ("created_at", int(created)),
                ("user_request", s(text(&user["message"]))),
            ]),
        ),
        (
            "state",
            fields([
                ("created_at", int(created)),
                ("status", s("done")),
                ("prior_outcome", s("complete")),
                ("content_json", s(content.to_string())),
                ("iteration_count", int(iterations.len() as i64)),
                ("duration_ms", int(finished.saturating_sub(created))),
                ("total_cost_usd", json!(billed)),
                ("input_tokens", int(total[0])),
                ("input_cache_read_tokens", int(total[1])),
                ("input_cache_write_tokens", int(total[2])),
                ("output_tokens", int(total[3])),
                ("output_reasoning_tokens", int(total[4])),
                ("input_regular_tokens", int(total[5])),
            ]),
        ),
        ("iterations", Value::Array(iterations)),
        ("attachments", Value::Array(vec![])),
    ]))
}

/// Decode a bounded ATIF JSON document into a snapshot tree for history-only restore.
/// `now` is the fallback Unix timestamp in milliseconds, supplied by the host.
pub fn decode_atif(bytes: &[u8], now: i64, limit: usize) -> Result<Value, ApiError> {
    if bytes.len() > limit {
        return Err(too_large("The session snapshot exceeds the size limit"));
    }
    let document: Value =
        serde_json::from_slice(bytes).map_err(|_| invalid("the body is not valid JSON."))?;
    if !document["schema_version"]
        .as_str()
        .is_some_and(|version| version.starts_with("ATIF-"))
    {
        return Err(invalid(
            "the body must be an object with an ATIF schema_version.",
        ));
    }
    let steps = objects(&document["steps"], "steps")?;
    let first = steps
        .first()
        .ok_or_else(|| invalid("steps must not be empty."))?;
    let name = nonblank(&document["agent"]["name"])
        .ok_or_else(|| invalid("the agent must have a name."))?;
    if !objects(&document["subagent_trajectories"], "subagent_trajectories")?.is_empty() {
        return Err(invalid("import of subagent trajectories is not supported."));
    }
    let created = timestamp(&document["extra"]["started_at"])
        .or_else(|| timestamp(&first["timestamp"]))
        .unwrap_or(now);
    let title = nonblank(&document["extra"]["title"])
        .map_or_else(|| format!("ATIF: {name}"), str::to_owned);
    let mut turns = Vec::new();
    let mut user = &Value::Null;
    let mut agent_steps = Vec::new();
    for step in steps.iter().filter(|s| s["is_copied_context"] != true) {
        match step["source"].as_str() {
            Some("system") => {}
            Some("user") => {
                if !user.is_null() || !agent_steps.is_empty() {
                    turns.push(row(user, &agent_steps, created, turns.len() + 1)?);
                }
                user = step;
                agent_steps.clear();
            }
            Some("agent") => agent_steps.push(step),
            _ => return Err(invalid("the step source must be user, agent, or system.")),
        }
    }
    if !user.is_null() || !agent_steps.is_empty() {
        turns.push(row(user, &agent_steps, created, turns.len() + 1)?);
    }
    let source = document["session_id"].as_str().unwrap_or("atif");
    Ok(fields([
        ("root-id", s(source)),
        ("blobs", fields([])),
        (
            "sessions",
            Value::Array(vec![fields([
                (
                    "soul",
                    fields([
                        ("id", s(source)),
                        ("channel", s("tui")),
                        ("created_at", int(created)),
                    ]),
                ),
                (
                    "state",
                    fields([("title", s(title)), ("created_at", int(created))]),
                ),
                ("turns", Value::Array(turns)),
                (
                    "atif-model-name",
                    document["agent"]["model_name"]
                        .as_str()
                        .map_or(Value::Null, s),
                ),
            ])]),
        ),
    ]))
}
