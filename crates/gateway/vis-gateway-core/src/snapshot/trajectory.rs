//! Project stored session history into ATIF without a host dependency.
use crate::{ApiError, store::Session};
use serde::{Deserialize, Serialize};
use serde_json::{Value, json};
use vis_contract::{calls::StoredCall, content::Block};

#[derive(Debug)]
pub struct Budget {
    limit: usize,
    calls: usize,
    bytes: usize,
}

/// One turn of a stored session.
#[derive(Debug)]
pub struct StoredTurn {
    pub position: i64,
    pub created_at: i64,
    pub request: Option<String>,
    pub files: Vec<File>,
    pub answer: Vec<Block>,
    pub input_tokens: i64,
    pub output_tokens: i64,
    pub cached_tokens: i64,
    pub calls: Vec<ModelCall>,
}

/// One model call of a turn, with its tool calls.
#[derive(Debug)]
pub struct ModelCall {
    pub position: i64,
    pub created_at: i64,
    pub finished_at: Option<i64>,
    pub provider: Option<String>,
    pub model: Option<String>,
    pub thinking: Option<String>,
    pub prose: Option<String>,
    pub metrics: Metrics,
    pub warms: Vec<CacheWarm>,
    pub files: Vec<File>,
    pub calls: Vec<StoredCall>,
}

#[derive(Debug, Serialize)]
pub struct Metrics {
    pub prompt_tokens: i64,
    pub completion_tokens: i64,
    pub cached_tokens: i64,
    pub cost_usd: f64,
    pub extra: ExtraMetrics,
}

#[derive(Debug, Serialize)]
pub struct ExtraMetrics {
    pub cache_creation_tokens: i64,
    pub reasoning_tokens: i64,
}

/// An attachment that a person can see.
#[derive(Debug, Serialize)]
pub struct File {
    pub filename: Option<String>,
    pub media_type: String,
    pub size_bytes: i64,
}

/// A request that only kept the prompt cache warm, as the request health of a model call has it.
#[derive(Debug, Deserialize)]
#[serde(rename_all = "kebab-case")]
pub struct CacheWarm {
    created_at: Option<i64>,
    provider: Option<String>,
    model: Option<String>,
    cost_usd: Option<f64>,
    #[serde(default)]
    tokens: WarmTokens,
}

#[derive(Debug, Default, Deserialize)]
struct WarmTokens {
    input: Option<u64>,
    output: Option<u64>,
    cached: Option<u64>,
    cache_created: Option<u64>,
}

/// A finished trajectory: the ATIF file of a session.
#[derive(Debug, Serialize)]
pub struct Document {
    schema_version: &'static str,
    session_id: String,
    trajectory_id: String,
    agent: Agent,
    steps: Vec<Value>,
    final_metrics: Totals,
    extra: SessionExtra,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    subagent_trajectories: Vec<Self>,
}

#[derive(Debug, Serialize)]
struct Agent {
    name: &'static str,
    version: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    model_name: Option<String>,
    #[serde(skip_serializing_if = "AgentExtra::is_empty")]
    extra: AgentExtra,
}

#[derive(Debug, Serialize)]
struct AgentExtra {
    #[serde(skip_serializing_if = "Option::is_none")]
    provider: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    parent_session_id: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    depth: Option<usize>,
}

impl AgentExtra {
    const fn is_empty(&self) -> bool {
        self.provider.is_none() && self.parent_session_id.is_none() && self.depth.is_none()
    }
}

#[derive(Debug, Serialize)]
struct Totals {
    total_steps: usize,
    total_prompt_tokens: i64,
    total_completion_tokens: i64,
    total_cached_tokens: i64,
    total_cost_usd: f64,
}

#[derive(Debug, Serialize)]
struct SessionExtra {
    started_at: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    title: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    last_activity_at: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    cwd: Option<String>,
}

/// A step that has only a message: a request of the user, or an answer without a model call.
#[derive(Serialize)]
struct MessageStep {
    step_id: usize,
    source: Source,
    message: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    timestamp: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    extra: Option<Attached>,
}

#[derive(Serialize)]
#[serde(rename_all = "snake_case")]
enum Source {
    User,
    Agent,
}

#[derive(Serialize)]
struct Attached {
    attachments: Vec<File>,
}

/// A step of a model call.
#[derive(Serialize)]
struct CallStep<'a> {
    step_id: usize,
    source: Source,
    message: String,
    timestamp: String,
    extra: CallStepExtra,
    metrics: &'a Metrics,
    #[serde(skip_serializing_if = "Option::is_none")]
    model_name: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    reasoning_content: Option<String>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    tool_calls: Vec<ToolCall<'a>>,
    #[serde(skip_serializing_if = "Observation::is_empty")]
    observation: Observation,
}

#[derive(Serialize)]
struct CallStepExtra {
    iteration: i64,
    is_final: bool,
    finished_at: i64,
    #[serde(skip_serializing_if = "Option::is_none")]
    provider: Option<String>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    attachments: Vec<File>,
}

#[derive(Serialize)]
struct ToolCall<'a> {
    tool_call_id: String,
    function_name: &'a str,
    arguments: Arguments,
    extra: ToolCallExtra<'a>,
}

#[derive(Serialize)]
struct Arguments {
    code: String,
}

#[derive(Serialize)]
struct ToolCallExtra<'a> {
    r#ref: String,
    is_repaired: bool,
    is_timeout: bool,
    #[serde(skip_serializing_if = "Option::is_none")]
    error: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    repaired_source: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    stdout_chars: Option<u64>,
}

#[derive(Default, Serialize)]
struct Observation {
    results: Vec<Observed>,
}

impl Observation {
    const fn is_empty(&self) -> bool {
        self.results.is_empty()
    }
}

#[derive(Serialize)]
struct Observed {
    source_call_id: String,
    content: String,
}

/// A step that only kept the prompt cache warm.
#[derive(Serialize)]
struct WarmStep<'a> {
    step_id: usize,
    source: Source,
    message: &'static str,
    extra: WarmExtra<'a>,
    #[serde(skip_serializing_if = "Option::is_none")]
    timestamp: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    model_name: Option<&'a str>,
    #[serde(skip_serializing_if = "WarmMetrics::is_empty")]
    metrics: WarmMetrics,
}

#[derive(Serialize)]
struct WarmExtra<'a> {
    is_cache_warm: bool,
    #[serde(skip_serializing_if = "Option::is_none")]
    provider: Option<&'a str>,
}

#[derive(PartialEq, Default, Serialize)]
struct WarmMetrics {
    #[serde(skip_serializing_if = "Option::is_none")]
    prompt_tokens: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    completion_tokens: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    cached_tokens: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    extra: Option<CacheCreated>,
    #[serde(skip_serializing_if = "Option::is_none")]
    cost_usd: Option<f64>,
}

impl WarmMetrics {
    fn is_empty(&self) -> bool {
        *self == Self::default()
    }
}

#[derive(PartialEq, Serialize)]
struct CacheCreated {
    cache_creation_tokens: u64,
}

#[derive(Debug)]
pub struct Trajectory<'a> {
    session: &'a Session,
    steps: Vec<Value>,
    tokens: [i64; 3],
    cost: f64,
    latest: Option<i64>,
    model: Option<String>,
    provider: Option<String>,
}

impl<'a> Trajectory<'a> {
    pub fn new(session: &'a Session) -> Self {
        Self {
            session,
            steps: Vec::new(),
            tokens: [0; 3],
            cost: 0.0,
            latest: None,
            model: session.model.clone(),
            provider: session.provider.clone(),
        }
    }

    pub fn turn(&mut self, budget: &mut Budget, turn: StoredTurn) -> Result<(), ApiError> {
        let tokens = [turn.input_tokens, turn.output_tokens, turn.cached_tokens];
        for (total, count) in self.tokens.iter_mut().zip(tokens) {
            *total = total.saturating_add(count);
        }
        let answer = markdown(&turn.answer);
        if let Some(request) = &turn.request {
            let user = MessageStep {
                step_id: self.steps.len() + 1,
                source: Source::User,
                message: clip(request),
                timestamp: Some(iso_timestamp(turn.created_at)),
                extra: (!turn.files.is_empty()).then_some(Attached {
                    attachments: turn.files,
                }),
            };
            budget.step(&mut self.steps, json!(user))?;
            self.latest = Some(turn.created_at);
        }
        let count = turn.calls.len();
        for (call, index) in turn.calls.into_iter().zip(1..) {
            let is_final = index == count && !answer.is_empty();
            let answer = is_final.then_some(answer.as_str());
            self.model_call(budget, turn.position, call, answer)?;
        }
        if count == 0 && !answer.is_empty() {
            let step = MessageStep {
                step_id: self.steps.len() + 1,
                source: Source::Agent,
                message: clip(&answer),
                timestamp: None,
                extra: None,
            };
            budget.step(&mut self.steps, json!(step))?;
        }
        Ok(())
    }

    /// Add a model call. The last one of a turn has the answer.
    fn model_call(
        &mut self,
        budget: &mut Budget,
        turn: i64,
        call: ModelCall,
        answer: Option<&str>,
    ) -> Result<(), ApiError> {
        for warm in &call.warms {
            let step = warm.step(self.steps.len() + 1);
            self.cost += warm.cost().unwrap_or_default();
            budget.step(&mut self.steps, json!(step))?;
        }
        if self.provider.is_none() {
            self.provider.clone_from(&call.provider);
        }
        if self.model.is_none() {
            self.model.clone_from(&call.model);
        }
        let message = answer.or(call.prose.as_deref()).unwrap_or_default();
        let thought = call.thinking.filter(|text| !text.is_empty());
        let (tool_calls, observation) = budget.tools(&call.calls, turn, call.position);
        let step = CallStep {
            step_id: self.steps.len() + 1,
            source: Source::Agent,
            message: clip(message),
            timestamp: iso_timestamp(call.created_at),
            extra: CallStepExtra {
                iteration: call.position,
                is_final: answer.is_some(),
                finished_at: call.finished_at.unwrap_or(call.created_at),
                provider: call.provider,
                attachments: call.files,
            },
            metrics: &call.metrics,
            model_name: call.model,
            reasoning_content: thought.map(|thought| clip(&thought)),
            tool_calls,
            observation,
        };
        budget.step(&mut self.steps, json!(step))?;
        self.latest = Some(call.created_at);
        self.cost += call.metrics.cost_usd;
        Ok(())
    }

    pub fn finish(
        mut self,
        budget: &mut Budget,
        version: &str,
        cwd: Option<&str>,
        parent: Option<Parent<'_>>,
    ) -> Result<Document, ApiError> {
        if self.steps.is_empty() {
            let step = MessageStep {
                step_id: 1,
                source: Source::User,
                message: clip(parent.as_ref().map_or("", |a| a.task)),
                timestamp: None,
                extra: None,
            };
            budget.step(&mut self.steps, json!(step))?;
        }
        let session = self.session;
        let [input, output, cached] = self.tokens;
        Ok(Document {
            schema_version: "ATIF-v1.8",
            session_id: session.id.clone(),
            trajectory_id: session.id.clone(),
            agent: Agent {
                name: "vis",
                version: version.into(),
                model_name: self.model,
                extra: AgentExtra {
                    provider: self.provider,
                    parent_session_id: parent.as_ref().map(|info| info.id.into()),
                    depth: parent.map(|info| info.depth),
                },
            },
            final_metrics: Totals {
                total_steps: self.steps.len(),
                total_prompt_tokens: input,
                total_completion_tokens: output,
                total_cached_tokens: cached,
                total_cost_usd: self.cost,
            },
            steps: self.steps,
            extra: SessionExtra {
                started_at: iso_timestamp(session.created_at),
                title: session.title.clone(),
                last_activity_at: self.latest.map(iso_timestamp),
                cwd: cwd.map(str::to_owned),
            },
            subagent_trajectories: Vec::new(),
        })
    }
}

#[derive(Debug)]
pub struct Parent<'a> {
    pub id: &'a str,
    pub task: &'a str,
    pub depth: usize,
}

impl Document {
    /// Add the trajectories of the subagents, with their costs.
    pub fn add_children(&mut self, children: Vec<Self>) {
        for child in &children {
            self.final_metrics.total_cost_usd += child.final_metrics.total_cost_usd;
        }
        self.subagent_trajectories = children;
    }
}

impl CacheWarm {
    fn cost(&self) -> Option<f64> {
        self.cost_usd
            .filter(|cost| cost.is_finite() && *cost >= 0.0)
    }

    fn step(&self, id: usize) -> WarmStep<'_> {
        WarmStep {
            step_id: id,
            source: Source::Agent,
            message: "",
            extra: WarmExtra {
                is_cache_warm: true,
                provider: self.provider.as_deref(),
            },
            timestamp: self.created_at.map(iso_timestamp),
            model_name: self.model.as_deref(),
            metrics: WarmMetrics {
                prompt_tokens: self.tokens.input,
                completion_tokens: self.tokens.output,
                cached_tokens: self.tokens.cached,
                extra: self
                    .tokens
                    .cache_created
                    .map(|cache_creation_tokens| CacheCreated {
                        cache_creation_tokens,
                    }),
                cost_usd: self.cost(),
            },
        }
    }
}

pub(crate) fn check_size(bytes: usize, limit: usize) -> Result<(), ApiError> {
    if bytes > limit {
        return Err(super::too_large("The ATIF export exceeds the size limit."));
    }
    Ok(())
}

impl Budget {
    pub fn new(limit: usize) -> Self {
        Self {
            limit,
            calls: 0,
            bytes: 0,
        }
    }

    fn step(&mut self, steps: &mut Vec<Value>, step: Value) -> Result<(), ApiError> {
        self.bytes = self
            .bytes
            .saturating_add(vis_codec::wire::canonical_json_len(&step));
        check_size(self.bytes, self.limit)?;
        steps.push(step);
        Ok(())
    }

    fn tools<'a>(
        &mut self,
        rows: &'a [StoredCall],
        turn: i64,
        iteration: i64,
    ) -> (Vec<ToolCall<'a>>, Observation) {
        let mut calls = Vec::new();
        let mut observation = Observation::default();
        for (call, index) in rows.iter().take(128).zip(1..) {
            let Some(name) = &call.tool_name else {
                continue;
            };
            self.calls += 1;
            let id = format!("vis-{}", self.calls);
            let stdout = call.stdout.as_deref();
            let chars = call.atif_stdout_chars;
            let code = call.src.as_deref().unwrap_or_default();
            calls.push(ToolCall {
                tool_call_id: id.clone(),
                function_name: name,
                arguments: Arguments { code: clip(code) },
                extra: ToolCallExtra {
                    r#ref: format!("t{turn}/i{iteration}/f{index}"),
                    is_repaired: call.is_repaired,
                    is_timeout: call.is_timeout,
                    error: call.error.as_deref(),
                    repaired_source: call.repaired_source.as_deref(),
                    stdout_chars: chars.or_else(|| Some(stdout?.chars().count() as u64)),
                },
            });
            let shown = [stdout, call.error.as_deref()].into_iter().flatten();
            let shown = shown.filter(|text| !text.trim().is_empty());
            let output = call.atif_output.clone();
            let output = output.unwrap_or_else(|| shown.collect::<Vec<_>>().join("\n"));
            observation.results.push(Observed {
                source_call_id: id,
                content: clip(&output),
            });
        }
        (calls, observation)
    }
}

fn clip(value: &str) -> String {
    value.chars().take(32_768).collect()
}
fn markdown(answer: &[Block]) -> String {
    let shown = answer.iter().filter_map(|block| match block {
        Block::Prose { markdown, .. } | Block::Visual { markdown, .. } => Some(markdown.as_str()),
        Block::Speech { .. }
        | Block::Conversation { .. }
        | Block::Silence { .. }
        | Block::Code(_)
        | Block::Tool(_)
        | Block::Reasoning(_)
        | Block::Error(_)
        | Block::Attachment { .. }
        | Block::Notice { .. } => None,
    });
    shown.collect::<Vec<_>>().join("\n")
}
pub fn iso_timestamp(ms: i64) -> String {
    let ms = ms.clamp(0, 253_402_300_799_999) as u64;
    format!(
        "{}T{:02}:{:02}:{:02}.{:03}Z",
        utc_date(ms),
        ms / 3_600_000 % 24,
        ms / 60_000 % 60,
        ms / 1000 % 60,
        ms % 1000
    )
}

pub fn utc_date(ms: u64) -> String {
    let mut days = ms / 86_400_000;
    let mut year = 1970;
    let leap = |y| y % 4 == 0 && (y % 100 != 0 || y % 400 == 0);
    loop {
        let count = if leap(year) { 366 } else { 365 };
        if days < count {
            break;
        }
        days -= count;
        year += 1;
    }
    let mut month = 1;
    for count in [
        31,
        if leap(year) { 29 } else { 28 },
        31,
        30,
        31,
        30,
        31,
        31,
        30,
        31,
        30,
        31,
    ] {
        if days < count {
            break;
        }
        days -= count;
        month += 1;
    }
    format!("{year:04}-{month:02}-{:02}", days + 1)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn snapshot_budget_accepts_steps_past_32_mib() {
        let mut budget = Budget::new(32 * 1024 * 1024 + 18);
        budget.bytes = 32 * 1024 * 1024;
        let mut steps = Vec::new();
        budget.step(&mut steps, json!({"message":"last"})).unwrap();
        assert_eq!(budget.bytes, budget.limit);
        assert_eq!(
            budget.step(&mut steps, Value::Null).unwrap_err().status,
            413
        );
        assert_eq!(steps.len(), 1);
    }
}
