//! Read ATIF JSON as history, never as executable state or permissions.
use super::too_large;
use crate::{ApiError, http::unwritten, tool_output, trace_run, views::Sent};
use serde::{Deserialize, Deserializer, Serialize, de::IgnoredAny};
use serde_json::{Map, Value};
use std::collections::BTreeMap;
use vis_contract::{
    calls::StoredCall,
    content::Block,
    foreign::{self, filled, given, object},
    ids::{BlockId, StepId},
    nullable::Nullable,
    open::fields_of,
    snapshot::{self, Session, Tree, Turn},
    steps::{Step as Shown, StepBlock, StepRecord, StepStatus},
};

/// A list of objects. Nothing when the JSON has another shape.
struct Rows<T>(Option<Vec<T>>);

impl<T> Default for Rows<T> {
    fn default() -> Self {
        Self(Some(Vec::new()))
    }
}

impl<'de, T: Default + Deserialize<'de>> Deserialize<'de> for Rows<T> {
    fn deserialize<D: Deserializer<'de>>(from: D) -> Result<Self, D::Error> {
        Ok(match Value::deserialize(from)? {
            Value::Null => Self::default(),
            Value::Array(rows) if rows.iter().all(Value::is_object) => {
                Self(Some(rows.into_iter().map(foreign::view).collect()))
            }
            _ => Self(None),
        })
    }
}

impl<T> Rows<T> {
    fn checked(self, name: &str) -> Result<Vec<T>, ApiError> {
        let wrong = || invalid(&format!("{name} must be an array of objects."));
        self.0.ok_or_else(wrong)
    }
}

/// The keys of a trajectory that Vis reads. A key of another type counts as absent, or refuses
/// the trajectory where a wrong value would make a wrong history.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Document {
    schema_version: Sent<String>,
    session_id: Sent<String>,
    #[serde(deserialize_with = "object")]
    agent: Agent,
    steps: Rows<Step>,
    subagent_trajectories: Rows<IgnoredAny>,
    #[serde(deserialize_with = "object")]
    extra: DocumentExtra,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Agent {
    #[serde(deserialize_with = "filled")]
    name: Option<String>,
    model_name: Sent<String>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct DocumentExtra {
    #[serde(deserialize_with = "filled")]
    title: Option<String>,
    started_at: Sent<String>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Step {
    source: Sent<String>,
    timestamp: Sent<String>,
    is_copied_context: Sent<bool>,
    model_name: Sent<String>,
    message: Value,
    reasoning_content: Value,
    tool_calls: Rows<Call>,
    #[serde(deserialize_with = "object")]
    observation: Observation,
    #[serde(deserialize_with = "object")]
    metrics: Metrics,
    #[serde(deserialize_with = "object")]
    extra: StepExtra,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct StepExtra {
    provider: Sent<String>,
    finished_at: Sent<i64>,
    is_cache_warm: Sent<bool>,
    is_final: Sent<bool>,
    #[serde(deserialize_with = "given")]
    error: Option<Value>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Metrics {
    cost_usd: Sent<f64>,
    prompt_tokens: Sent<i64>,
    cached_tokens: Sent<i64>,
    completion_tokens: Sent<i64>,
    #[serde(deserialize_with = "object")]
    extra: MetricsExtra,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct MetricsExtra {
    cache_creation_tokens: Sent<i64>,
    reasoning_tokens: Sent<i64>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Call {
    #[serde(deserialize_with = "filled")]
    tool_call_id: Option<String>,
    #[serde(deserialize_with = "filled")]
    function_name: Option<String>,
    #[serde(deserialize_with = "foreign::fields")]
    arguments: Option<Map<String, Value>>,
    #[serde(deserialize_with = "object")]
    extra: CallExtra,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct CallExtra {
    is_timeout: Sent<bool>,
    is_repaired: Sent<bool>,
    repaired_source: Sent<String>,
    stdout_chars: Sent<i64>,
    #[serde(deserialize_with = "given")]
    error: Option<Value>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Observation {
    results: Rows<Observed>,
}

/// What a tool call gave back.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Observed {
    source_call_id: Sent<String>,
    #[serde(deserialize_with = "given")]
    content: Option<Value>,
    #[serde(deserialize_with = "object")]
    extra: ObservedExtra,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct ObservedExtra {
    #[serde(deserialize_with = "given")]
    error: Option<Value>,
}

/// The cells that a trajectory gives to the row of a session.
#[derive(Serialize)]
struct SessionSoul<'a> {
    id: &'a str,
    channel: &'static str,
    created_at: i64,
}

#[derive(Serialize)]
struct SessionState {
    title: String,
    created_at: i64,
}

#[derive(Serialize)]
struct TurnSoul {
    created_at: i64,
    user_request: String,
}

#[derive(Serialize)]
struct TurnState {
    created_at: i64,
    status: &'static str,
    prior_outcome: &'static str,
    content_json: String,
    iteration_count: usize,
    duration_ms: i64,
    total_cost_usd: f64,
    #[serde(flatten)]
    tokens: Tokens,
}

#[derive(Serialize)]
struct Iteration {
    id: String,
    status: &'static str,
    llm_actual_provider: Option<String>,
    llm_actual_model: Option<String>,
    llm_thinking: String,
    llm_assistant_prose: String,
    tool_calls: Option<String>,
    tool_call_count: usize,
    tool_failure_count: usize,
    code: String,
    created_at: i64,
    finished_at: i64,
    cost_usd: Option<f64>,
    #[serde(flatten)]
    tokens: Tokens,
    #[serde(skip)]
    is_failed: bool,
    #[serde(skip)]
    calls: Vec<StoredCall>,
}

#[derive(Clone, Copy, Serialize)]
struct Tokens {
    input_tokens: Option<i64>,
    input_cache_read_tokens: Option<i64>,
    input_cache_write_tokens: Option<i64>,
    output_tokens: Option<i64>,
    output_reasoning_tokens: Option<i64>,
    /// The input that no cache served.
    input_regular_tokens: Option<i64>,
}

impl Tokens {
    const ZERO: Self = Self {
        input_tokens: Some(0),
        input_cache_read_tokens: Some(0),
        input_cache_write_tokens: Some(0),
        output_tokens: Some(0),
        output_reasoning_tokens: Some(0),
        input_regular_tokens: Some(0),
    };

    fn read(metrics: &Metrics) -> Result<Self, ApiError> {
        let extra = &metrics.extra;
        let input = integer(&metrics.prompt_tokens, "prompt_tokens")?;
        let read = integer(&metrics.cached_tokens, "cached_tokens")?;
        let written = integer(&extra.cache_creation_tokens, "cache_creation_tokens")?;
        let regular = input.map(|input| {
            input
                .saturating_sub(read.unwrap_or_default())
                .saturating_sub(written.unwrap_or_default())
                .max(0)
        });
        Ok(Self {
            input_tokens: input,
            input_cache_read_tokens: read,
            input_cache_write_tokens: written,
            output_tokens: integer(&metrics.completion_tokens, "completion_tokens")?,
            output_reasoning_tokens: integer(&extra.reasoning_tokens, "reasoning_tokens")?,
            input_regular_tokens: regular,
        })
    }

    /// The sums. An absent count adds nothing.
    fn plus(self, more: Self) -> Self {
        let sum = |total: Option<i64>, count: Option<i64>| {
            let total = total.unwrap_or_default();
            Some(total.saturating_add(count.unwrap_or_default()))
        };
        Self {
            input_tokens: sum(self.input_tokens, more.input_tokens),
            input_cache_read_tokens: sum(
                self.input_cache_read_tokens,
                more.input_cache_read_tokens,
            ),
            input_cache_write_tokens: sum(
                self.input_cache_write_tokens,
                more.input_cache_write_tokens,
            ),
            output_tokens: sum(self.output_tokens, more.output_tokens),
            output_reasoning_tokens: sum(
                self.output_reasoning_tokens,
                more.output_reasoning_tokens,
            ),
            input_regular_tokens: sum(self.input_regular_tokens, more.input_regular_tokens),
        }
    }
}

fn invalid(reason: &str) -> ApiError {
    let text = format!("Invalid ATIF: {reason}");
    ApiError::new(400, "invalid-atif", text.clone()).public(text)
}

fn is_true(flag: &Sent<bool>) -> bool {
    flag.value() == Some(&true)
}

/// The text of a message: plain, or the texts of its parts.
fn text(value: &Value) -> String {
    #[derive(Default, Deserialize)]
    #[serde(default)]
    struct Part {
        text: Sent<String>,
    }
    match value {
        Value::String(value) => value.clone(),
        Value::Null => String::new(),
        Value::Array(parts) => {
            let parts = parts.iter().map(foreign::view);
            let texts = parts.filter_map(|part: Part| part.text.into_value());
            texts.collect::<Vec<_>>().join("\n")
        }
        Value::Bool(_) | Value::Number(_) | Value::Object(_) => value.to_string(),
    }
}

/// The text of an error: plain, or in its `message`.
fn error_text(error: &Value) -> String {
    #[derive(Default, Deserialize)]
    #[serde(default)]
    struct Fault {
        #[serde(deserialize_with = "given")]
        message: Option<Value>,
    }
    let fault: Fault = foreign::view(error);
    text(fault.message.as_ref().unwrap_or(error))
}

// ATIF times are UTC instants. Invalid or absent times keep the session time.
fn timestamp(text: &Sent<String>) -> Option<i64> {
    let (date, time) = text.value()?.strip_suffix('Z')?.split_once('T')?;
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

fn integer(sent: &Sent<i64>, name: &str) -> Result<Option<i64>, ApiError> {
    match sent {
        Sent::Absent | Sent::Null => Ok(None),
        Sent::Value(n) if *n >= 0 => Ok(Some(*n)),
        Sent::Value(_) | Sent::Wrong => {
            Err(invalid(&format!("{name} must be a non-negative integer.")))
        }
    }
}

fn cost(sent: &Sent<f64>) -> Result<Option<f64>, ApiError> {
    match sent {
        Sent::Absent | Sent::Null => Ok(None),
        Sent::Value(n) if *n >= 0.0 && n.is_finite() => Ok(Some(*n)),
        Sent::Value(_) | Sent::Wrong => Err(invalid("cost_usd must be a non-negative number.")),
    }
}

fn stored_calls(calls: Rows<Call>, observation: Observation) -> Result<Vec<StoredCall>, ApiError> {
    let calls = calls.checked("tool_calls")?;
    let mut by_call = BTreeMap::<_, Vec<_>>::new();
    for observed in observation.results.checked("results")? {
        if let Sent::Value(id) = &observed.source_call_id {
            by_call.entry(id.clone()).or_default().push(observed);
        }
    }
    let read = |call: Call| {
        let id = call.tool_call_id.as_ref();
        let observed = id.and_then(|id| by_call.remove(id)).unwrap_or_default();
        stored_call(call, &observed)
    };
    calls.into_iter().map(read).collect()
}

/// The arguments of a tool that runs code.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Code {
    #[serde(deserialize_with = "foreign::string")]
    code: Option<String>,
}

fn stored_call(call: Call, observed: &[Observed]) -> Result<StoredCall, ApiError> {
    let (Some(id), Some(name), Some(arguments)) =
        (call.tool_call_id, call.function_name, call.arguments)
    else {
        return Err(invalid(
            "a tool call needs an id, a function name, and an arguments object.",
        ));
    };
    let extra = call.extra;
    let is_timeout = is_true(&extra.is_timeout);
    let output = observed.iter().filter_map(|row| row.content.as_ref());
    let output = output.map(text).collect::<Vec<_>>().join("\n");
    let Code { code } = foreign::view(&arguments);
    let mut errors = observed.iter().filter_map(|row| row.extra.error.as_ref());
    let error = extra.error.as_ref().or_else(|| errors.next());
    let error = error.map(error_text);
    Ok(StoredCall {
        src: Some(code.unwrap_or_else(|| format!("{name} {}", Value::Object(arguments)))),
        tool_call_id: Some(id),
        tool_name: Some(name),
        stdout: Some(output.clone()),
        error: error.or_else(|| is_timeout.then(|| "The tool call timed out.".into())),
        is_timeout,
        is_repaired: is_true(&extra.is_repaired),
        repaired_source: extra.repaired_source.into_value(),
        atif_output: Some(output),
        atif_stdout_chars: integer(&extra.stdout_chars, "stdout_chars")?
            .and_then(|chars| chars.try_into().ok()),
        ..StoredCall::default()
    })
}

fn iteration(step: Step, id: usize, created: i64) -> Result<Iteration, ApiError> {
    let created_at = timestamp(&step.timestamp).unwrap_or(created);
    let finished_at = integer(&step.extra.finished_at, "finished_at")?;
    let calls = stored_calls(step.tool_calls, step.observation)?;
    let failures = calls.iter().filter(|call| call.error.is_some()).count();
    let code = calls.iter().filter_map(|call| call.src.as_deref());
    let is_failed = failures != 0 || step.extra.error.is_some();
    Ok(Iteration {
        id: id.to_string(),
        status: if is_failed { "error" } else { "done" },
        llm_actual_provider: step.extra.provider.into_value(),
        llm_actual_model: step.model_name.into_value(),
        llm_thinking: text(&step.reasoning_content),
        llm_assistant_prose: text(&step.message),
        tool_calls: (!calls.is_empty())
            .then(|| vis_codec::json::to_string(&calls))
            .transpose()
            .map_err(unwritten)?,
        tool_call_count: calls.len(),
        tool_failure_count: failures,
        code: code.collect::<Vec<_>>().join("\n"),
        created_at,
        finished_at: finished_at.unwrap_or(created_at),
        cost_usd: cost(&step.metrics.cost_usd)?,
        tokens: Tokens::read(&step.metrics)?,
        is_failed,
        calls,
    })
}

/// The transcript step that a model call shows. The restore gives it the ID of its turn.
fn shown(row: &Iteration, position: u64) -> Shown {
    let filled = |text: &String| Some(text.clone()).filter(|text| !text.trim().is_empty());
    let status = |is_failed| {
        if is_failed {
            StepStatus::Failed
        } else {
            StepStatus::Done
        }
    };
    let id = StepId::at("", position);
    let blocks = row.calls.iter().zip(0..).map(|(call, index)| {
        let output = call.stdout.as_deref();
        StepBlock {
            code: call.src.clone().map_or(Nullable::Null, Nullable::Value),
            tool_call_id: call.tool_call_id.clone(),
            stdout: output.map(|output| tool_output::inline(output).0.into()),
            error: call.error.clone(),
            ..StepBlock::new(BlockId::at(&id, index), index, status(call.error.is_some()))
        }
    });
    let blocks = blocks.collect();
    Shown {
        thinking: filled(&row.llm_thinking),
        assistant_prose: filled(&row.llm_assistant_prose),
        llm_model: row.llm_actual_model.clone(),
        ..Shown::new(id, position, 1, status(row.is_failed), blocks)
    }
}

/// The transcript steps of a turn, each with its model call.
fn shown_steps(rows: &[Iteration]) -> Vec<snapshot::Step> {
    let mut steps: Vec<_> = rows
        .iter()
        .zip(1..)
        .map(|(row, at)| shown(row, at))
        .collect();
    trace_run::assign(&mut steps);
    let named = rows.iter().zip(steps);
    let named = named.map(|(row, step)| snapshot::Step {
        iteration_id: Some(row.id.clone()),
        step: fields_of(StepRecord::from(step)),
    });
    named.collect()
}

fn turn(user: Option<&Step>, steps: Vec<Step>, now: i64, pos: usize) -> Result<Turn, ApiError> {
    let created_at = user.and_then(|user| timestamp(&user.timestamp));
    let created_at = created_at.unwrap_or(now);
    let mut finished = created_at;
    let mut iterations = Vec::new();
    let mut tokens = Tokens::ZERO;
    let mut billed = 0.0;
    let mut answer = "";
    let mut has_final = false;
    let mut finals = Vec::new();
    for step in steps {
        billed += cost(&step.metrics.cost_usd)?.unwrap_or_default();
        if is_true(&step.extra.is_cache_warm) {
            continue;
        }
        finals.push(is_true(&step.extra.is_final));
        let row = iteration(step, iterations.len(), created_at)?;
        finished = finished.max(row.finished_at);
        tokens = tokens.plus(row.tokens);
        iterations.push(row);
    }
    // The last final message is the answer, else the last message.
    for (row, is_final) in iterations.iter().zip(finals) {
        if is_final || !has_final {
            answer = &row.llm_assistant_prose;
            has_final = is_final;
        }
    }
    if !billed.is_finite() {
        return Err(invalid("total cost must be finite."));
    }
    let content = if answer.trim().is_empty() {
        Vec::new()
    } else {
        let (id, markdown) = (format!("block_atif-{pos}"), answer.to_owned());
        vec![Block::Prose { id, markdown }]
    };
    Ok(Turn {
        soul: fields_of(TurnSoul {
            created_at,
            user_request: user.map(|user| text(&user.message)).unwrap_or_default(),
        }),
        state: Some(fields_of(TurnState {
            created_at,
            status: "done",
            prior_outcome: "complete",
            content_json: vis_codec::json::to_string(&content).map_err(unwritten)?,
            iteration_count: iterations.len(),
            duration_ms: finished.saturating_sub(created_at),
            total_cost_usd: billed,
            tokens,
        })),
        steps: shown_steps(&iterations),
        iterations: iterations.into_iter().map(fields_of).collect(),
        ..Turn::default()
    })
}

fn turns(steps: Vec<Step>, created: i64) -> Result<Vec<Turn>, ApiError> {
    let mut turns = Vec::new();
    let mut user: Option<Step> = None;
    let mut agent = Vec::new();
    for step in steps {
        if is_true(&step.is_copied_context) {
            continue;
        }
        match step.source.value().map(String::as_str) {
            Some("system") => {}
            Some("user") => {
                if user.is_some() || !agent.is_empty() {
                    let steps = std::mem::take(&mut agent);
                    turns.push(turn(user.as_ref(), steps, created, turns.len() + 1)?);
                }
                user = Some(step);
            }
            Some("agent") => agent.push(step),
            _ => return Err(invalid("the step source must be user, agent, or system.")),
        }
    }
    if user.is_some() || !agent.is_empty() {
        turns.push(turn(user.as_ref(), agent, created, turns.len() + 1)?);
    }
    Ok(turns)
}

/// Decode a bounded ATIF JSON document into a snapshot tree for history-only restore.
/// `now` is the fallback Unix timestamp in milliseconds, supplied by the host.
pub fn decode_atif(bytes: &[u8], now: i64, limit: usize) -> Result<Tree, ApiError> {
    if bytes.len() > limit {
        return Err(too_large("The session snapshot exceeds the size limit"));
    }
    let json = std::str::from_utf8(bytes).ok();
    let document = json.and_then(|json| foreign::read::<Document>(json).ok());
    let document = document.ok_or_else(|| invalid("the body is not valid JSON."))?;
    let version = document.schema_version.value();
    if !version.is_some_and(|version| version.starts_with("ATIF-")) {
        return Err(invalid(
            "the body must be an object with an ATIF schema_version.",
        ));
    }
    let steps = document.steps.checked("steps")?;
    let first = steps.first();
    let first = first.ok_or_else(|| invalid("steps must not be empty."))?;
    let name = document.agent.name;
    let name = name.ok_or_else(|| invalid("the agent must have a name."))?;
    let children = document.subagent_trajectories;
    if !children.checked("subagent_trajectories")?.is_empty() {
        return Err(invalid("import of subagent trajectories is not supported."));
    }
    let extra = document.extra;
    let created_at = timestamp(&extra.started_at).or_else(|| timestamp(&first.timestamp));
    let created_at = created_at.unwrap_or(now);
    let id = document.session_id.into_value();
    let id = id.unwrap_or_else(|| "atif".into());
    let session = Session {
        soul: fields_of(SessionSoul {
            id: &id,
            channel: "tui",
            created_at,
        }),
        state: fields_of(SessionState {
            title: extra.title.unwrap_or_else(|| format!("ATIF: {name}")),
            created_at,
        }),
        turns: turns(steps, created_at)?,
        atif_model_name: document.agent.model_name.into_value(),
        ..Session::default()
    };
    Ok(Tree {
        root_id: id,
        sessions: vec![session],
        ..Tree::default()
    })
}
