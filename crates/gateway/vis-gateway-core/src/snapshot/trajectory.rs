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

/// A finished trajectory.
#[derive(Debug)]
pub struct Document {
    pub json: Value,
    cost: f64,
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
            let mut user = json!({"step_id":self.steps.len()+1,"source":"user","message":clip(request),"timestamp":iso_timestamp(turn.created_at)});
            if !turn.files.is_empty() {
                user["extra"] = json!({"attachments":turn.files});
            }
            budget.step(&mut self.steps, user)?;
            self.latest = Some(turn.created_at);
        }
        let count = turn.calls.len();
        for (call, index) in turn.calls.into_iter().zip(1..) {
            let is_final = index == count && !answer.is_empty();
            let answer = is_final.then_some(answer.as_str());
            self.model_call(budget, turn.position, call, answer)?;
        }
        if count == 0 && !answer.is_empty() {
            let step =
                json!({"step_id":self.steps.len()+1,"source":"agent","message":clip(&answer)});
            budget.step(&mut self.steps, step)?;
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
            budget.step(&mut self.steps, step)?;
        }
        let mut extra = json!({"iteration":call.position,"is_final":answer.is_some(),"finished_at":call.finished_at.unwrap_or(call.created_at)});
        if let Some(provider) = call.provider {
            extra["provider"] = json!(provider);
            self.provider.get_or_insert(provider);
        }
        if !call.files.is_empty() {
            extra["attachments"] = json!(call.files);
        }
        let message = answer.or(call.prose.as_deref()).unwrap_or_default();
        let mut step = json!({"step_id":self.steps.len()+1,"source":"agent","message":clip(message),
            "timestamp":iso_timestamp(call.created_at),"extra":extra,"metrics":call.metrics});
        if let Some(model) = call.model {
            step["model_name"] = json!(model);
            self.model.get_or_insert(model);
        }
        if let Some(thought) = call.thinking.filter(|text| !text.is_empty()) {
            step["reasoning_content"] = clip(&thought).into();
        }
        budget.tools(&mut step, &call.calls, turn, call.position);
        budget.step(&mut self.steps, step)?;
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
            budget.step(&mut self.steps, json!({"step_id":1,"source":"user","message":clip(parent.as_ref().map_or("", |a| a.task))}))?;
        }
        let mut agent = json!({"name":"vis","version":version});
        if let Some(model) = self.model {
            agent["model_name"] = model.into();
        }
        let mut agent_extra = json!({});
        if let Some(provider) = self.provider {
            agent_extra["provider"] = provider.into();
        }
        if let Some(info) = parent {
            agent_extra["parent_session_id"] = info.id.into();
            agent_extra["depth"] = json!(info.depth);
        }
        if agent_extra != json!({}) {
            agent["extra"] = agent_extra;
        }
        let session = self.session;
        let mut extra = json!({"started_at":iso_timestamp(session.created_at)});
        if let Some(title) = &session.title {
            extra["title"] = json!(title);
        }
        if let Some(when) = self.latest {
            extra["last_activity_at"] = iso_timestamp(when).into();
        }
        if let Some(root) = cwd {
            extra["cwd"] = root.into();
        }
        let [input, output, cached] = self.tokens;
        let totals = json!({"total_steps":self.steps.len(),"total_prompt_tokens":input,
            "total_completion_tokens":output,"total_cached_tokens":cached,"total_cost_usd":self.cost});
        Ok(Document {
            json: json!({"schema_version":"ATIF-v1.8","session_id":session.id,"trajectory_id":session.id,
                "agent":agent,"steps":self.steps,"final_metrics":totals,"extra":extra}),
            cost: self.cost,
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
        if children.is_empty() {
            return;
        }
        for child in &children {
            self.cost += child.cost;
        }
        self.json["final_metrics"]["total_cost_usd"] = json!(self.cost);
        self.json["subagent_trajectories"] = children.into_iter().map(|child| child.json).collect();
    }
}

impl CacheWarm {
    fn cost(&self) -> Option<f64> {
        self.cost_usd
            .filter(|cost| cost.is_finite() && *cost >= 0.0)
    }

    fn step(&self, id: usize) -> Value {
        let mut step =
            json!({"step_id":id,"source":"agent","message":"","extra":{"is_cache_warm":true}});
        if let Some(at) = self.created_at {
            step["timestamp"] = iso_timestamp(at).into();
        }
        if let Some(model) = &self.model {
            step["model_name"] = json!(model);
        }
        if let Some(provider) = &self.provider {
            step["extra"]["provider"] = json!(provider);
        }
        for (count, name) in [
            (self.tokens.input, "prompt_tokens"),
            (self.tokens.output, "completion_tokens"),
            (self.tokens.cached, "cached_tokens"),
        ] {
            if let Some(count) = count {
                step["metrics"][name] = count.into();
            }
        }
        if let Some(count) = self.tokens.cache_created {
            step["metrics"]["extra"]["cache_creation_tokens"] = count.into();
        }
        if let Some(cost) = self.cost() {
            step["metrics"]["cost_usd"] = cost.into();
        }
        step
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

    fn tools(&mut self, step: &mut Value, rows: &[StoredCall], turn: i64, iteration: i64) {
        let mut calls = Vec::new();
        let mut results = Vec::new();
        for (call, index) in rows.iter().take(128).zip(1..) {
            let Some(name) = &call.tool_name else {
                continue;
            };
            self.calls += 1;
            let id = format!("vis-{}", self.calls);
            let mut extra = json!({
                "ref":format!("t{turn}/i{iteration}/f{index}"),
                "is_repaired":call.is_repaired,
                "is_timeout":call.is_timeout,
            });
            if let Some(error) = &call.error {
                extra["error"] = json!(error);
            }
            if let Some(source) = &call.repaired_source {
                extra["repaired_source"] = json!(source);
            }
            let stdout = call.stdout.as_deref();
            let chars = call.atif_stdout_chars;
            if let Some(chars) = chars.or_else(|| Some(stdout?.chars().count() as u64)) {
                extra["stdout_chars"] = json!(chars);
            }
            let code = call.src.as_deref().unwrap_or_default();
            calls.push(json!({"tool_call_id":id,"function_name":name,"arguments":{"code":clip(code)},"extra":extra}));
            let shown = [stdout, call.error.as_deref()].into_iter().flatten();
            let shown = shown.filter(|text| !text.trim().is_empty());
            let output = call.atif_output.clone();
            let output = output.unwrap_or_else(|| shown.collect::<Vec<_>>().join("\n"));
            results.push(json!({"source_call_id":id,"content":clip(&output)}));
        }
        if !calls.is_empty() {
            step["tool_calls"] = calls.into();
            step["observation"] = json!({"results":results});
        }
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
