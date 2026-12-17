//! Project stored session history into ATIF without a host dependency.
use crate::{ApiError, store::Session};
use serde_json::{Value, json};

#[derive(Debug)]
pub struct Budget {
    limit: usize,
    calls: usize,
    bytes: usize,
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

    pub fn turn(
        &mut self,
        budget: &mut Budget,
        row: &Value,
        steps: &[Value],
    ) -> Result<(), ApiError> {
        let n = |key| row[key].as_i64().unwrap_or_default();
        for (total, key) in
            self.tokens
                .iter_mut()
                .zip(["input_tokens", "output_tokens", "input_cache_read_tokens"])
        {
            *total = total.saturating_add(n(key));
        }
        let answer = text_content(&row["content"]);
        let when = n("created_at");
        if let Some(request) = row["request"].as_str() {
            let mut user = json!({"step_id":self.steps.len()+1,"source":"user","message":clip(request),"timestamp":iso_timestamp(when)});
            let attachments = attachment_descriptions(&row["attachments"]);
            if !attachments.is_empty() {
                user["extra"] = json!({"attachments":attachments});
            }
            budget.step(&mut self.steps, user)?;
            self.latest = Some(when);
        }
        for (i, it) in steps.iter().enumerate() {
            for warm in it["request_health"]["cache-warms"]
                .as_array()
                .into_iter()
                .flatten()
            {
                let step = cache_warm_step(self.steps.len() + 1, warm);
                self.cost += step["metrics"]["cost_usd"].as_f64().unwrap_or_default();
                budget.step(&mut self.steps, step)?;
            }
            let is_final = i + 1 == steps.len() && !answer.is_empty();
            let display = if is_final {
                &answer
            } else {
                it["assistant_prose"].as_str().unwrap_or_default()
            };
            let m = |key| it[key].as_i64().unwrap_or_default();
            let cost = it["cost_usd"].as_f64().unwrap_or_default();
            let created = m("created_at");
            let position = m("position");
            let mut extra = json!({"iteration":position,"is_final":is_final,"finished_at_ms":it["finished_at"].as_i64().unwrap_or(created)});
            if let Some(p) = it["llm_actual_provider"]
                .as_str()
                .or(it["provider"].as_str())
            {
                extra["provider"] = json!(p);
                self.provider.get_or_insert_with(|| p.into());
            }
            let attachments = attachment_descriptions(&it["attachments"]);
            if !attachments.is_empty() {
                extra["attachments"] = json!(attachments);
            }
            let mut step = json!({"step_id":self.steps.len()+1,"source":"agent","message":clip(display),"timestamp":iso_timestamp(created),"extra":extra,
                "metrics":{"prompt_tokens":m("input_tokens"),"completion_tokens":m("output_tokens"),"cached_tokens":m("input_cache_read_tokens"),
                "cost_usd":cost,"extra":{"cache_creation_tokens":m("input_cache_write_tokens"),"reasoning_tokens":m("output_reasoning_tokens")}}});
            if let Some(model) = it["llm_actual_model"].as_str().or(it["model"].as_str()) {
                step["model_name"] = json!(model);
                self.model.get_or_insert_with(|| model.into());
            }
            if let Some(thought) = it["thinking"].as_str().filter(|s| !s.is_empty()) {
                step["reasoning_content"] = clip(thought).into();
            }
            budget.tools(
                &mut step,
                it["forms"]
                    .as_array()
                    .map(Vec::as_slice)
                    .unwrap_or_default(),
                n("position"),
                position,
            );
            budget.step(&mut self.steps, step)?;
            self.latest = Some(created);
            self.cost += cost;
        }
        if steps.is_empty() && !answer.is_empty() {
            let step =
                json!({"step_id":self.steps.len()+1,"source":"agent","message":clip(&answer)});
            budget.step(&mut self.steps, step)?;
        }
        Ok(())
    }

    pub fn finish(
        mut self,
        budget: &mut Budget,
        version: &str,
        cwd: Option<&str>,
        parent: Option<Parent<'_>>,
    ) -> Result<Value, ApiError> {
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
        Ok(
            json!({"schema_version":"ATIF-v1.8","session_id":session.id,"trajectory_id":session.id,
            "agent":agent,"steps":self.steps,"final_metrics":totals,"extra":extra}),
        )
    }
}

#[derive(Debug)]
pub struct Parent<'a> {
    pub id: &'a str,
    pub task: &'a str,
    pub depth: usize,
}

pub fn add_children(result: &mut Value, children: Vec<Value>) {
    if !children.is_empty() {
        let total = children.iter().fold(
            result["final_metrics"]["total_cost_usd"]
                .as_f64()
                .unwrap_or_default(),
            |cost, child| {
                cost + child["final_metrics"]["total_cost_usd"]
                    .as_f64()
                    .unwrap_or_default()
            },
        );
        result["final_metrics"]["total_cost_usd"] = json!(total);
        result["subagent_trajectories"] = children.into();
    }
}

fn cache_warm_step(id: usize, warm: &Value) -> Value {
    let mut step =
        json!({"step_id":id,"source":"agent","message":"","extra":{"is_cache_warm":true}});
    if let Some(at) = warm["created-at"].as_i64() {
        step["timestamp"] = iso_timestamp(at).into();
    }
    if let Some(model) = warm["model"].as_str() {
        step["model_name"] = model.into();
    }
    if let Some(provider) = warm["provider"].as_str() {
        step["extra"]["provider"] = provider.into();
    }
    for (from, to) in [
        ("input", "prompt_tokens"),
        ("output", "completion_tokens"),
        ("cached", "cached_tokens"),
    ] {
        if let Some(tokens) = warm["tokens"][from].as_u64() {
            step["metrics"][to] = tokens.into();
        }
    }
    if let Some(tokens) = warm["tokens"]["cache_created"].as_u64() {
        step["metrics"]["extra"]["cache_creation_tokens"] = tokens.into();
    }
    if let Some(cost) = warm["cost-usd"]
        .as_f64()
        .filter(|cost| cost.is_finite() && *cost >= 0.0)
    {
        step["metrics"]["cost_usd"] = cost.into();
    }
    step
}

fn attachment_descriptions(rows: &Value) -> Vec<Value> {
    rows.as_array().into_iter().flatten().filter_map(|row| {
        let info = row.get("info").unwrap_or(row);
        if info["audience"] == "model" { return None; }
        let size = info.get("size").or_else(|| info.get("size_bytes"));
        Some(json!({"filename":info["filename"],"media_type":info["media_type"],"size_bytes":size}))
    }).collect()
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

    fn tools(&mut self, step: &mut Value, forms: &[Value], turn: i64, iteration: i64) {
        let mut calls = Vec::new();
        let mut results = Vec::new();
        for (index, f) in forms.iter().take(128).enumerate() {
            let Some(name) = f["tool_name"].as_str() else {
                continue;
            };
            self.calls += 1;
            let id = format!("vis-{}", self.calls);
            let args = f["source"]
                .as_str()
                .or(f["src"].as_str())
                .or(f["code"].as_str())
                .unwrap_or_default();
            let envelope = &f["envelope"];
            let mut extra = json!({
                "ref":envelope["ref"].as_str().map_or_else(|| format!("t{turn}/i{iteration}/f{}", index + 1), str::to_owned),
                "is_repaired":f["is_repaired"] == true || envelope["is_repaired"] == true,
                "is_timeout":f["is_timeout"] == true || envelope["is_timeout"] == true,
            });
            for key in ["status", "started_at_ms", "finished_at_ms"] {
                if let Some(value) = envelope.get(key) {
                    extra[key] = value.clone();
                }
            }
            for key in ["error", "repaired_source"] {
                if let Some(value) = f.get(key) {
                    extra[key] = value.clone();
                }
            }
            let stdout = f["stdout"].as_str();
            if let Some(chars) = f["atif_stdout_chars"]
                .as_u64()
                .or_else(|| stdout.map(|s| s.chars().count() as u64))
            {
                extra["stdout_chars"] = json!(chars);
            }
            calls.push(json!({"tool_call_id":id,"function_name":name,"arguments":{"code":clip(args)},"extra":extra}));
            let error = f["error"].as_str().or(f["error"]["message"].as_str());
            let output = f["atif_output"]
                .as_str()
                .map(str::to_owned)
                .unwrap_or_else(|| {
                    [stdout, error]
                        .into_iter()
                        .flatten()
                        .filter(|s| !s.trim().is_empty())
                        .collect::<Vec<_>>()
                        .join("\n")
                });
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
fn text_content(value: &Value) -> String {
    value
        .as_array()
        .into_iter()
        .flatten()
        .filter_map(|block| {
            block["markdown"].as_str().or_else(|| {
                (block["type"] == "text")
                    .then(|| block["text"].as_str())
                    .flatten()
            })
        })
        .collect::<Vec<_>>()
        .join("\n")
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
