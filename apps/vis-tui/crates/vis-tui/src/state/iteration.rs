//! One iteration model for the live feed and the saved trace.

use serde_json::{Map, Value};
use std::collections::{BTreeMap, BTreeSet};

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum IterationStatus {
    #[default]
    Ok,
    Error,
    Running,
    Cancelled,
    Timeout,
}

impl IterationStatus {
    pub fn glyph(self) -> &'static str {
        match self {
            Self::Ok => "✓",
            Self::Error => "✗",
            Self::Running => "⟳",
            Self::Cancelled => "✕",
            Self::Timeout => "△",
        }
    }
}

#[derive(Clone, Debug, Default, PartialEq)]
pub struct Form {
    pub position: usize,
    pub scope: Option<String>,
    pub code: Option<String>,
    pub stdout: Option<String>,
    pub error: Option<Value>,
    pub activity: Option<Value>,
    pub duration_ms: Option<i64>,
    pub started_at_ms: Option<i64>,
    pub success: Option<bool>,
    pub silent: bool,
    /// Gateway display fields (for example `display_code`, `display_language`).
    pub display: Map<String, Value>,
}

impl Form {
    fn patch(&mut self, data: &Value) {
        let Some(fields) = data.as_object() else {
            return;
        };
        for (key, value) in fields {
            // Transport and output fields are not display overrides. Preserve
            // other fields, including new display fields from the gateway.
            if !value.is_null()
                && !matches!(
                    key.as_str(),
                    "schema"
                        | "type"
                        | "seq"
                        | "ts"
                        | "session_id"
                        | "turn_id"
                        | "position"
                        | "created_at"
                        | "iteration"
                        | "form_index"
                        | "src"
                        | "source"
                        | "code"
                        | "scope"
                        | "stdout"
                        | "error"
                        | "duration_ms"
                        | "activity"
                        | "started_at_ms"
                        | "silent"
                )
            {
                self.display.insert(key.clone(), value.clone());
            }
        }
        if let Some(code) = string(&data["src"])
            .or_else(|| string(&data["source"]))
            .or_else(|| string(&data["code"]))
        {
            self.code = Some(code);
        }
        if let Some(scope) = string(&data["scope"]) {
            self.scope = Some(scope);
        }
        if let Some(started) = data["started_at_ms"].as_i64() {
            self.started_at_ms = Some(started);
        }
    }

    fn result(&mut self, data: &Value) {
        self.patch(data);
        self.stdout = string(&data["stdout"]);
        self.error = present(&data["error"]);
        if let Some(activity) = present(&data["activity"]) {
            self.activity = Some(activity);
        }
        self.duration_ms = data["duration_ms"].as_i64().or_else(|| {
            let start = data["envelope"]["started_at_ms"].as_i64()?;
            data["envelope"]["finished_at_ms"]
                .as_i64()?
                .checked_sub(start)
        });
        self.success = Some(self.error.is_none());
        self.silent = self.error.is_none() && data["silent"] == true;
    }

    pub fn display_str(&self, key: &str) -> Option<&str> {
        self.display.get(key)?.as_str()
    }
}

#[derive(Clone, Debug, Default, PartialEq)]
pub struct IterationEntry {
    pub id: Option<String>,
    pub position: usize,
    pub scope: Option<String>,
    pub thinking: Option<String>,
    pub assistant_prose: Option<String>,
    pub content_stream: Option<String>,
    pub presentation: Vec<Value>,
    pub code: Option<String>,
    pub forms: Vec<Form>,
    pub status: IterationStatus,
    pub duration_ms: i64,
    pub error: Option<Value>,
    pub attachments: Vec<Value>,
    pub user_input: Vec<Value>,
    pub provider_fallbacks: Vec<Value>,
    pub progress: Option<Progress>,
    pub done: bool,
    /// The run of the step, from the gateway: `{"head": <position>, "kind": "steps" | "error"}`.
    pub run: Option<Value>,
}

#[derive(Clone, Debug, PartialEq)]
pub struct Progress {
    pub phase: ProgressPhase,
    pub data: Value,
    pub received_ms: u64,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ProgressPhase {
    ExtensionReadiness,
    AttachmentTranscription,
    ProviderCall,
    ProviderWait,
    RunningBlock,
    ResponseParse,
    BashRun,
    BashBackground,
    Tool,
}

#[derive(Clone, Debug, PartialEq)]
pub enum Chunk {
    Reasoning(String),
    Prose(String),
    Content(String),
    Presentation(Value),
    Preview(Value),
    FormStart {
        index: usize,
        data: Value,
    },
    FormActivity {
        index: usize,
        activity: Value,
    },
    FormResult {
        index: usize,
        data: Value,
    },
    Final(Value),
    Error {
        thinking: Option<String>,
        error: Option<Value>,
    },
    Retry {
        error: Value,
        route: Value,
        received_ms: u64,
    },
    Input(Vec<Value>),
    Progress(Progress),
}

#[derive(Clone, Debug, PartialEq)]
pub struct CompareEntry {
    pub position: usize,
    pub scope: Option<String>,
    pub thinking: Option<String>,
    pub assistant_prose: Option<String>,
    pub code: Option<String>,
    pub status: IterationStatus,
    pub duration_ms: i64,
    pub error: Option<Value>,
}

impl IterationEntry {
    pub fn compare_entry(&self) -> CompareEntry {
        CompareEntry {
            position: self.position,
            scope: self.scope.clone(),
            thinking: self.thinking.clone(),
            assistant_prose: self.assistant_prose.clone(),
            code: self.code.clone(),
            status: self.status,
            duration_ms: self.duration_ms,
            error: self.error.clone(),
        }
    }

    fn derive(&mut self, error: Option<Value>) {
        self.scope = self
            .forms
            .iter()
            .find_map(|f| f.scope.as_deref().and_then(block_scope).map(str::to_owned));
        let code = self
            .forms
            .iter()
            .filter_map(|f| f.code.as_deref())
            .map(str::trim)
            .filter(|s| !s.is_empty())
            .collect::<Vec<_>>()
            .join("\n");
        self.code = (!code.is_empty()).then_some(code);
        self.duration_ms = self
            .forms
            .iter()
            .filter_map(|f| f.duration_ms)
            .fold(0_i64, i64::saturating_add);
        self.error = error.or_else(|| self.forms.iter().find_map(|f| f.error.clone()));
        self.status = if self.error.is_some() {
            IterationStatus::Error
        } else if self
            .forms
            .iter()
            .any(|f| f.started_at_ms.is_some() && f.success.is_none())
        {
            IterationStatus::Running
        } else {
            IterationStatus::Ok
        };
    }

    pub fn remove_answer_prose(&mut self, answer: &[Value]) {
        let matches = |s: &str| {
            answer.iter().any(|block| {
                let markdown = match block["type"].as_str() {
                    Some("prose" | "visual") => block["markdown"].as_str(),
                    Some("conversation") => block["text"].as_str(),
                    _ => None,
                };
                markdown.is_some_and(|text| !text.trim().is_empty() && s.trim() == text.trim())
            })
        };
        if self.assistant_prose.as_deref().is_some_and(matches) {
            self.assistant_prose = None;
        }
        if self.content_stream.as_deref().is_some_and(matches) {
            self.content_stream = None;
        }
        self.presentation.retain(|block| {
            block["id"].is_null() || !answer.iter().any(|a| a["id"] == block["id"])
        });
    }
}

pub fn block_scope(scope: &str) -> Option<&str> {
    let scope = scope.trim();
    let block = match scope.rsplit_once('/') {
        Some((block, tail)) if tail.starts_with(['f', 'b', 'c']) => block.trim(),
        _ => scope,
    };
    (!block.is_empty()).then_some(block)
}

fn visible_thinking(value: &Value) -> Option<String> {
    clean(value.as_str()?).filter(|s| {
        s != "[provider returned encrypted reasoning; plaintext reasoning is unavailable]"
    })
}

pub(crate) fn string(value: &Value) -> Option<String> {
    value.as_str().map(str::to_owned)
}
pub(crate) fn present(value: &Value) -> Option<Value> {
    (!value.is_null()).then(|| value.clone())
}
pub(crate) fn array(value: &Value) -> Vec<Value> {
    value.as_array().cloned().unwrap_or_default()
}
fn clean(s: &str) -> Option<String> {
    let s = s.trim();
    (!s.is_empty()).then(|| s.to_owned())
}

fn presentation_markdown(blocks: &[Value]) -> Option<String> {
    let text = blocks
        .iter()
        .filter_map(|block| match block["type"].as_str() {
            Some("conversation") => block["text"].as_str(),
            Some("visual" | "prose") => block["markdown"].as_str(),
            _ => None,
        })
        .collect::<Vec<_>>()
        .join("\n\n");
    clean(&text)
}

pub(crate) fn user_input(rows: &Value) -> Vec<Value> {
    array(rows)
        .into_iter()
        .filter(|row| row["request"].as_str().is_some_and(|s| !s.is_empty()))
        .collect()
}

/// The saved transcript projection uses the same form and iteration types as live chunks.
pub fn resume(rows: &[Value], produced_answer: bool) -> Vec<IterationEntry> {
    if rows.iter().any(|row| {
        array(&row["forms"])
            .iter()
            .any(|f| f["tag"] == "user-slash")
    }) {
        return Vec::new();
    }
    rows.iter()
        .enumerate()
        .map(|(index, row)| resume_entry(row, produced_answer && index + 1 == rows.len()))
        .collect()
}

pub fn resume_entry(row: &Value, produced_answer: bool) -> IterationEntry {
    let mut envelopes = array(&row["forms"]);
    if envelopes.is_empty()
        && (row["code"].as_str().is_some_and(|s| !s.trim().is_empty()) || !row["error"].is_null())
    {
        envelopes.push(row.clone());
    }
    let default_answer = envelopes.len().saturating_sub(1);
    let answer = row["answer_position"]
        .as_u64()
        .and_then(|n| usize::try_from(n).ok())
        .unwrap_or(default_answer);
    let mut forms: Vec<_> = envelopes
        .iter()
        .enumerate()
        .filter_map(|(position, data)| {
            let mut form = Form {
                position,
                ..Form::default()
            };
            form.result(data);
            form.started_at_ms = None;
            if let Some(code) = &form.code {
                form.display
                    .entry("display_code")
                    .or_insert_with(|| Value::String(code.clone()));
            }
            let code = form.code.as_deref().unwrap_or_default().trim_start();
            let visible_segments = data["render_segments"]
                .as_array()
                .is_some_and(|segments| segments.iter().any(|s| s["kind"] == "code"));
            (!code.starts_with("(vis/preflight-error")
                && data["is_preflight"] != true
                && !(produced_answer
                    && position == answer
                    && !visible_segments
                    && code.contains("done(")))
            .then_some(form)
        })
        .collect();
    let mut missing = forms.iter_mut().filter(|f| {
        f.duration_ms.is_none()
            && !f
                .code
                .as_deref()
                .is_some_and(|s| s.trim_start().starts_with("done("))
    });
    if let Some(form) = missing.next()
        && missing.next().is_none()
    {
        form.duration_ms = row["duration_ms"].as_i64();
    }
    let presentation = array(&row["presentation_content"]);
    let mut entry = IterationEntry {
        id: string(&row["id"]),
        position: row["position"]
            .as_u64()
            .and_then(|p| usize::try_from(p.saturating_sub(1)).ok())
            .unwrap_or_default(),
        thinking: visible_thinking(&row["thinking"]),
        assistant_prose: if row["presentation_content"].is_array() {
            presentation_markdown(&presentation)
        } else {
            row["assistant_prose"].as_str().and_then(clean)
        },
        presentation,
        forms,
        attachments: array(&row["attachments"]),
        user_input: user_input(&row["user_input"]),
        provider_fallbacks: array(&row["llm_routing_trace"]),
        run: present(&row["run"]),
        ..IterationEntry::default()
    };
    entry.derive(None);
    entry
}

#[derive(Clone, Debug, Default, PartialEq)]
pub struct Trace {
    entries: BTreeMap<usize, LiveEntry>,
    repaired: Vec<IterationEntry>,
}

#[derive(Clone, Debug, Default, PartialEq)]
struct LiveEntry {
    entry: IterationEntry,
    forms: BTreeMap<usize, Form>,
    hidden: BTreeSet<usize>,
    error: Option<Value>,
}

impl Trace {
    pub fn replace_open_step(&mut self, before: usize) {
        self.entries
            .retain(|position, entry| *position < before && entry.entry.done);
        self.repaired.retain(|entry| entry.position < before);
    }

    pub fn entries(&self) -> Vec<IterationEntry> {
        let mut out: BTreeMap<_, _> = self
            .repaired
            .iter()
            .cloned()
            .map(|entry| (entry.position, entry))
            .collect();
        for (position, live) in &self.entries {
            let mut entry = live.entry.clone();
            if let Some(saved) = out.get(position) {
                merge_repaired(&mut entry, saved);
            }
            out.insert(*position, entry);
        }
        out.into_values().collect()
    }

    pub fn repair(&mut self, saved: Vec<IterationEntry>) {
        if saved.is_empty() {
            return;
        }
        let mut entries: BTreeMap<_, _> = self
            .repaired
            .drain(..)
            .map(|entry| (entry.position, entry))
            .collect();
        for mut entry in saved {
            if let Some(before) = entries.get(&entry.position) {
                merge_repaired(&mut entry, before);
            }
            entries.insert(entry.position, entry);
        }
        self.repaired = entries.into_values().collect();
    }

    pub fn apply(&mut self, position: usize, chunk: Chunk) {
        let live = self.entries.entry(position).or_default();
        live.entry.position = position;
        live.apply(chunk);
    }

    /// Keep the run that the gateway gave to the live step.
    pub fn set_run(&mut self, position: usize, run: Value) {
        let live = self.entries.entry(position).or_default();
        live.entry.position = position;
        live.entry.run = Some(run);
    }
}

fn merge_repaired(current: &mut IterationEntry, saved: &IterationEntry) {
    fn prefix(current: &mut Option<String>, saved: &Option<String>) {
        if let Some(saved) = saved
            && current.as_ref().is_none_or(|now| saved.starts_with(now))
        {
            *current = Some(saved.clone());
        }
    }
    prefix(&mut current.thinking, &saved.thinking);
    prefix(&mut current.content_stream, &saved.content_stream);
    prefix(&mut current.assistant_prose, &saved.assistant_prose);
    let mut forms: BTreeMap<_, _> = saved
        .forms
        .iter()
        .cloned()
        .map(|form| (form.position, form))
        .collect();
    for form in &current.forms {
        let keep_settled = forms
            .get(&form.position)
            .is_some_and(|prior| prior.success.is_some() && form.success.is_none());
        if !keep_settled {
            forms.insert(form.position, form.clone());
        }
    }
    current.forms = forms.into_values().collect();
    if current.presentation.is_empty() {
        current.presentation.clone_from(&saved.presentation);
    }
    if current.user_input.is_empty() {
        current.user_input.clone_from(&saved.user_input);
    }
    // The saved run comes from the complete step.
    if saved.run.is_some() {
        current.run.clone_from(&saved.run);
    }
    if current.attachments.is_empty() {
        current.attachments.clone_from(&saved.attachments);
    }
    if current.provider_fallbacks.is_empty() {
        current
            .provider_fallbacks
            .clone_from(&saved.provider_fallbacks);
    }
    current.derive(current.error.clone().or_else(|| saved.error.clone()));
}

impl LiveEntry {
    fn apply(&mut self, chunk: Chunk) {
        let entry = &mut self.entry;
        match chunk {
            Chunk::Reasoning(text) => {
                if let Some(text) = visible_thinking(&Value::String(text)) {
                    entry.thinking = Some(text);
                }
                entry.progress = None;
                self.error = None;
            }
            Chunk::Prose(text) => {
                if let Some(text) = clean(&text) {
                    entry.assistant_prose = Some(text);
                }
                entry.content_stream = None;
                entry.progress = None;
            }
            Chunk::Content(text) => {
                if let Some(text) = clean(&text) {
                    entry.content_stream = Some(text);
                }
                entry.progress = None;
                self.error = None;
            }
            Chunk::Presentation(block) => {
                if !entry.presentation.iter().any(|b| b["id"] == block["id"]) {
                    entry.presentation.push(block);
                }
                entry.assistant_prose = presentation_markdown(&entry.presentation);
                entry.content_stream = None;
                entry.progress = None;
            }
            Chunk::Preview(data) => self.start(0, &data, false),
            Chunk::FormStart { index, data } => self.start(index, &data, true),
            Chunk::FormActivity { index, activity } => {
                if let Some(form) = self.forms.get_mut(&index) {
                    form.activity = Some(activity);
                }
            }
            Chunk::FormResult { index, data } => {
                if data["is_structurally_silent"] == true
                    || data["code"]
                        .as_str()
                        .is_some_and(|s| s.trim_start().starts_with("(vis/preflight-error"))
                {
                    self.hidden.insert(index);
                    self.forms.remove(&index);
                } else {
                    self.hidden.remove(&index);
                    self.forms
                        .entry(index)
                        .or_insert_with(|| Form {
                            position: index,
                            ..Form::default()
                        })
                        .result(&data);
                }
                self.entry.progress = None;
            }
            Chunk::Final(data) => {
                entry.thinking =
                    visible_thinking(&data["thinking"]).or_else(|| entry.thinking.take());
                if data["presentation_content"].is_array() {
                    entry.presentation = array(&data["presentation_content"]);
                }
                entry.assistant_prose =
                    if data["presentation_content"].is_array() || !entry.presentation.is_empty() {
                        presentation_markdown(&entry.presentation)
                    } else {
                        data["assistant_prose"]
                            .as_str()
                            .and_then(clean)
                            .or_else(|| entry.assistant_prose.take())
                    };
                if data["attachments"].is_array() {
                    entry.attachments = array(&data["attachments"]);
                }
                entry.done = data["done"] == true;
                entry.progress = None;
                if let Some(index) = data["answer_position"]
                    .as_u64()
                    .and_then(|n| usize::try_from(n).ok())
                {
                    self.hidden.insert(index);
                }
            }
            Chunk::Error { thinking, error } => {
                entry.thinking = thinking.or_else(|| entry.thinking.take());
                self.error = error;
                entry.done = true;
                entry.progress = None;
            }
            Chunk::Retry {
                error,
                route,
                received_ms,
            } => {
                self.forms.clear();
                self.hidden.clear();
                entry.thinking = None;
                entry.content_stream = None;
                self.error = Some(error);
                entry.provider_fallbacks.push(route);
                entry.progress = Some(Progress {
                    phase: ProgressPhase::ProviderCall,
                    received_ms,
                    data: Value::Null,
                });
            }
            Chunk::Input(input) => entry.user_input = input,
            Chunk::Progress(progress) => {
                if matches!(
                    progress.phase,
                    ProgressPhase::ProviderWait | ProgressPhase::ResponseParse
                ) {
                    self.error = None;
                }
                entry.progress = Some(progress);
            }
        }
        self.entry.forms = self
            .forms
            .iter()
            .filter(|(index, _)| !self.hidden.contains(index))
            .map(|(_, f)| f.clone())
            .collect();
        self.entry.derive(self.error.clone());
    }

    fn start(&mut self, index: usize, data: &Value, running: bool) {
        self.hidden.remove(&index);
        let mut form = Form {
            position: index,
            ..Form::default()
        };
        form.patch(data);
        if running && form.started_at_ms.is_none() {
            form.started_at_ms = data["ts"].as_i64();
        }
        self.forms.insert(index, form);
        self.entry.progress = None;
    }
}
