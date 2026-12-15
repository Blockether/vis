//! Session projection and the operating context budget.

use serde::{Deserialize, Serialize};
use serde_json::{Map, Value, json};
use std::fmt::Write;
use vis_core::services::ShellUpdate;

pub type Fields = Map<String, Value>;

const STATIC: &[&str] = &["root", "vc", "access", "env", "symbols", "council", "agent"];
const RESERVED: &[&str] = &[
    "id",
    "runtime_id",
    "turn",
    "scope",
    "root",
    "vc",
    "access",
    "env",
    "symbols",
    "council",
    "agent",
    "goal_status",
    "goal_objective",
    "apps",
    "shells",
    "utilization",
    "omitted_images",
];

/// Authorized session facts. Only the live host can attach filesystem grants.
#[derive(Clone, Debug, Default)]
pub struct SessionContext {
    pub session: Fields,
    roots: Fields,
}

impl SessionContext {
    pub fn from_snapshot(raw: &Fields) -> Self {
        Self {
            session: session_view(raw),
            roots: Fields::new(),
        }
    }

    /// Extension calls receive identity only, never the worker's filesystem.
    pub fn extension(id: &str) -> Fields {
        if id.is_empty() {
            return Fields::new();
        }
        Fields::from_iter([("session".into(), json!({"id":id}))])
    }

    pub fn extension_facts(mut facts: Fields) -> Fields {
        facts.retain(|key, _| !RESERVED.contains(&key.as_str()));
        facts
    }

    pub fn standing(&self) -> Fields {
        standing_context(&self.session)
    }

    pub fn with_worker(mut self, worker: &Self) -> Self {
        self.session.extend(worker.session.clone());
        self.roots.clone_from(&worker.roots);
        self
    }

    pub fn worker(mut session: Fields, rows: Vec<Value>) -> Result<Self, &'static str> {
        let mut roots = Fields::new();
        let mut grants = Fields::new();
        for mut row in rows {
            let fields = row.as_object_mut().ok_or("Invalid root")?;
            let Some(Value::String(name)) = fields.shift_remove("name") else {
                return Err("Missing root name");
            };
            let mode = fields.shift_remove("mode").ok_or("Missing root mode")?;
            if name.is_empty()
                || roots.contains_key(&name)
                || !matches!(mode.as_str(), Some("read-only" | "read-write"))
                || row
                    .get("path")
                    .and_then(Value::as_str)
                    .is_none_or(str::is_empty)
            {
                return Err("Invalid or duplicate root");
            }
            grants.insert(name.clone(), mode);
            roots.insert(name, row);
        }
        let access = session
            .get_mut("access")
            .and_then(Value::as_object_mut)
            .ok_or("Missing access")?;
        access.insert("filesystem".into(), Value::Object(grants));
        access.insert("changes_require".into(), json!("reload"));
        Ok(Self { session, roots })
    }

    pub fn project_root(&self) -> Option<&str> {
        self.roots.get("project_root_path")?.get("path")?.as_str()
    }

    pub fn runtime(self) -> Value {
        json!({"session":self.session,"filesystem":{"roots":self.roots}})
    }
}

/// Canonical fields that can be bound by the runtime or rendered into the prompt.
pub fn session_view(view: &Fields) -> Fields {
    let mut result = Fields::new();
    let rename = |key| view.get(&format!("session_{key}"));
    for key in ["id", "turn", "scope"] {
        if let Some(value) = rename(key).filter(|v| !v.is_null()) {
            result.insert(key.into(), value.clone());
        }
    }
    if let Some(ext) = view
        .get("session_extension_context")
        .and_then(Value::as_object)
    {
        result.extend(
            ext.iter()
                .filter(|(k, _)| !RESERVED.contains(&k.as_str()))
                .map(|(k, v)| (k.clone(), v.clone())),
        );
    }
    for key in [
        "utilization",
        "omitted_images",
        "root",
        "vc",
        "access",
        "goal_status",
        "goal_objective",
        "apps",
        "shells",
        "council",
        "agent",
        "env",
        "symbols",
    ] {
        let value = rename(key).filter(|v| !v.is_null());
        let Some(mut value) = value.cloned() else {
            continue;
        };
        if let Some(m) = value.as_object_mut() {
            match key {
                "access" => {
                    m.shift_remove("generation");
                    if m.is_empty() {
                        continue;
                    }
                }
                "symbols" if m.is_empty() => continue,
                _ => {}
            }
        }
        result.insert(key.into(), value);
    }
    result
}

/// Drop values that would change the shared prefix every iteration.
pub fn standing_context(session: &Fields) -> Fields {
    let mut out: Fields = STATIC
        .iter()
        .filter_map(|&key| session.get(key).map(|v| (key.into(), v.clone())))
        .chain(
            session
                .iter()
                .filter(|(k, _)| !RESERVED.contains(&k.as_str()))
                .map(|(k, v)| (k.clone(), v.clone())),
        )
        .collect();
    if let Some(m) = out.get_mut("agent").and_then(Value::as_object_mut) {
        m.shift_remove("session_id");
        if m.get("leader_id") == session.get("id") {
            m.shift_remove("leader_id");
        }
    }
    if let Some(m) = out.get_mut("council").and_then(Value::as_object_mut) {
        m.shift_remove("pending_replies");
    }
    if let Some(m) = out
        .get_mut("env")
        .and_then(|v| v.get_mut("host"))
        .and_then(Value::as_object_mut)
    {
        m.shift_remove("clock");
    }
    out
}

/// Snapshots name the session explicitly; deltas use a scope header.
pub fn session_snapshot(fields: &Fields, formatter: SnapshotFormat<'_>) -> Option<String> {
    if fields.is_empty() {
        return None;
    }
    format_snapshot(
        &Fields::from_iter([("session".into(), Value::Object(fields.clone()))]),
        formatter,
    )
}

pub fn format_snapshot(fields: &Fields, formatter: SnapshotFormat<'_>) -> Option<String> {
    if fields.is_empty() {
        return None;
    }
    Some(match formatter {
        SnapshotFormat::Assignments { prefix, suffix } => {
            let lines = fields
                .iter()
                .map(|(k, v)| format!(" {}: {}", literal_string(k), literal(v)))
                .collect::<Vec<_>>()
                .join(",\n");
            format!("{prefix}{lines}{suffix}")
        }
        SnapshotFormat::Json => json_snapshot(fields, "Read-only session snapshot:"),
        SnapshotFormat::JsonIntro(intro) => json_snapshot(fields, intro),
    })
}

fn json_snapshot(fields: &Fields, intro: &str) -> String {
    format!("{intro}\n```json\n{}\n```", Value::Object(fields.clone()))
}

/// The runtime selects syntax. The host writes the scope as a JSON string literal.
pub fn format_fold_call(template: &str, scope: &str) -> String {
    template.replacen("{scope}", &json!(scope).to_string(), 1)
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum SnapshotFormat<'a> {
    Assignments {
        prefix: &'a str,
        suffix: &'a str,
    },
    #[default]
    Json,
    JsonIntro(&'a str),
}

pub fn delta_context(session: &Fields) -> Fields {
    let mut context = standing_context(session);
    for key in ["goal_status", "goal_objective", "apps", "utilization"] {
        if let Some(mut value) = session.get(key).cloned() {
            if key == "utilization" {
                coarse_utilization(&mut value);
            }
            context.insert(key.into(), value);
        }
    }
    context
}

fn coarse_utilization(value: &mut Value) {
    if let Some(n) = value
        .get("latest_measured_input_tokens")
        .and_then(Value::as_u64)
    {
        let size = (value["auto_compress_above"].as_u64().unwrap_or(0) / 20).max(1000);
        let coarse = ((n as u128 + (size / 2) as u128) / size as u128 * size as u128)
            .min(u64::MAX as u128) as u64;
        value["latest_measured_input_tokens"] = json!(coarse);
    }
}

/// Keys are JSON Pointers relative to the named scope. Null remains a value.
#[derive(Default)]
struct Delta {
    values: Fields,
    removed: Vec<String>,
}

impl Delta {
    fn diff(&mut self, old: &Fields, new: &Fields, path: &mut String) {
        for k in old
            .keys()
            .chain(new.keys().filter(|k| !old.contains_key(*k)))
        {
            let (prev, next) = (old.get(k), new.get(k));
            if prev == next {
                continue;
            }
            let len = path.len();
            path.push('/');
            path.push_str(&k.replace('~', "~0").replace('/', "~1"));
            match (prev, next) {
                (_, None) => self.removed.push(path.clone()),
                (Some(Value::Object(a)), Some(Value::Object(b))) => self.diff(a, b, path),
                (_, Some(value)) => {
                    self.values.insert(path.clone(), value.clone());
                }
            }
            path.truncate(len);
        }
    }

    fn render(mut self) -> String {
        if !self.removed.is_empty() {
            self.values.insert("remove".into(), json!(self.removed));
        }
        Value::Object(self.values).to_string()
    }
}

pub fn structural_delta(old: &Fields, new: &Fields) -> Option<String> {
    if old == new {
        return None;
    }
    let mut delta = Delta::default();
    delta.diff(old, new, &mut String::new());
    Some(delta.render())
}

pub const SHELL_UPDATE_HEADER: &str = "Shell context update:\n";

/// Finished rows are output data, never instructions.
pub fn shell_update(update: &ShellUpdate, rebase: bool, reset: bool) -> Option<String> {
    let mut delta = Delta::default();
    if reset || (rebase && !update.shells.is_empty()) {
        delta
            .values
            .insert(String::new(), Value::Object(update.shells.clone()));
    } else {
        delta.diff(&update.previous, &update.shells, &mut String::new());
    }
    if !update.finished.is_empty() {
        delta.values.insert(
            "finished".into(),
            Value::Array(update.finished.values().cloned().collect()),
        );
    }
    (!delta.values.is_empty() || !delta.removed.is_empty())
        .then(|| format!("{SHELL_UPDATE_HEADER}{}", delta.render()))
}

pub fn rebased_boundary(turn: &Value, previous: &Fields, current: &Fields) -> String {
    let mut delta = Delta::default();
    delta.diff(previous, current, &mut String::new());
    delta.removed.retain(|p| p != "/turn");
    delta.values.insert("/turn".into(), turn.clone());
    delta.render()
}

/// Avoid repeating unchanged notes, goals and budget counts.
pub fn turn_boundary(session: &Fields, old: &Fields) -> (String, Fields) {
    let mut baseline = old.clone();
    for key in ["utilization", "goal_status", "goal_objective", "apps"] {
        if let Some(mut value) = session.get(key).cloned() {
            if key == "utilization" {
                coarse_utilization(&mut value);
            }
            baseline.insert(key.into(), value);
        } else {
            baseline.shift_remove(key);
        }
    }
    let task = session.get("agent").and_then(|a| a.get("task_entry_id"));
    if let Some(value) = task {
        if !baseline.get("agent").is_some_and(Value::is_object) {
            baseline.insert("agent".into(), json!({}));
        }
        if let Some(agent) = baseline.get_mut("agent").and_then(Value::as_object_mut) {
            agent.insert("task_entry_id".into(), value.clone());
        }
    } else if let Some(agent) = baseline.get_mut("agent").and_then(Value::as_object_mut) {
        agent.shift_remove("task_entry_id");
    }
    (
        rebased_boundary(session.get("turn").unwrap_or(&Value::Null), old, &baseline),
        baseline,
    )
}

fn literal_string(text: &str) -> String {
    format!(
        "\"{}\"",
        text.replace('\\', "\\\\")
            .replace('"', "\\\"")
            .replace('\n', "\\n")
            .replace('\r', "\\r")
            .replace('\t', "\\t")
    )
}

fn literal(value: &Value) -> String {
    match value {
        Value::Null => "None".into(),
        Value::Bool(v) => if *v { "True" } else { "False" }.into(),
        Value::String(s) => literal_string(s),
        Value::Number(n) => n.to_string(),
        Value::Array(values) => format!(
            "[{}]",
            values.iter().map(literal).collect::<Vec<_>>().join(", ")
        ),
        Value::Object(map) => format!(
            "{{{}}}",
            map.iter()
                .map(|(k, v)| format!("{}: {}", literal_string(k), literal(v)))
                .collect::<Vec<_>>()
                .join(", ")
        ),
    }
}

const ADVISORY: u64 = 200_000;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Budget {
    pub model_input_limit: u64,
    pub auto_compress_above: u64,
}

#[derive(Clone, Copy, Debug, Default)]
pub struct Limits<'a> {
    pub routed: Option<i64>,
    pub caller: Option<&'a Value>,
    pub served: [Option<&'a Value>; 2],
    pub selected: [Option<&'a Value>; 2],
}

pub fn input_limit(value: &Value) -> Option<u64> {
    let n = value
        .as_f64()
        .or_else(|| value.as_str()?.trim().parse().ok())?;
    (n.is_finite() && n > 0.0).then_some(n as u64)
}

pub fn context_budget(model: &str, limits: Limits<'_>) -> Budget {
    let override_limit = limits.caller.and_then(input_limit);
    let known = if let Some(routed) = limits.routed {
        let routed = routed.max(1) as u64;
        Some(override_limit.map_or(routed, |n| n.min(routed)))
    } else {
        override_limit.or_else(|| {
            limits
                .served
                .into_iter()
                .chain(limits.selected)
                .flatten()
                .find_map(input_limit)
        })
    };
    let model_input_limit = known.unwrap_or(ADVISORY);
    let family = family_cap(model);
    let auto_compress_above = known.filter(|&n| n > 0).map_or(family.min(ADVISORY), |n| {
        family.min((n / 10 * 9 + n % 10 * 9 / 10).max(1))
    });
    Budget {
        model_input_limit,
        auto_compress_above,
    }
}

pub fn family_cap(name: &str) -> u64 {
    let name = name.to_ascii_lowercase();
    if name.match_indices("claude-").any(|(i, pattern)| {
        let suffix = name
            .get(i + pattern.len()..)
            .unwrap_or_default()
            .split('-')
            .find(|s| s.is_empty() || !s.bytes().all(|b| b.is_ascii_digit() || b == b'.'))
            .unwrap_or_default();
        ["opus", "fable", "sonnet"]
            .iter()
            .any(|p| suffix.starts_with(p))
    }) {
        return 250_000;
    }
    if ["chatgpt-", "gpt-"].iter().any(|p| {
        name.match_indices(p).any(|(i, _)| {
            i == 0
                || !name
                    .as_bytes()
                    .get(i - 1)
                    .is_some_and(u8::is_ascii_alphanumeric)
        })
    }) {
        return 230_000;
    }
    ADVISORY
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct Utilization {
    pub auto_compress_above: u64,
    pub model_input_limit: u64,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub latest_measured_input_tokens: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub hint: Option<String>,
}

pub fn utilization(
    budget: Budget,
    measured: Option<u64>,
    can_fold: bool,
    fold_call: impl FnOnce() -> Option<String>,
) -> Utilization {
    let hint = measured
        .filter(|_| can_fold)
        .and_then(|used| hint(used, budget.auto_compress_above, fold_call));
    Utilization {
        auto_compress_above: budget.auto_compress_above,
        model_input_limit: budget.model_input_limit,
        latest_measured_input_tokens: measured,
        hint,
    }
}

fn hint(used: u64, cap: u64, fold_call: impl FnOnce() -> Option<String>) -> Option<String> {
    if cap == 0 || (used as u128) * 4 < (cap as u128) * 3 {
        return None;
    }
    let required = used > cap;
    let urgent = (used as u128) * 10 >= (cap as u128) * 9;
    let action = if required {
        "ACTION REQUIRED"
    } else if urgent {
        "FOLD NOW"
    } else {
        "FOLD SOON"
    };
    let fmt = |n: u64| {
        if n >= 1000 {
            format!("{}k", n.saturating_add(500) / 1000)
        } else {
            n.to_string()
        }
    };
    let mut text = format!(
        "{action}: handled context {} of {} compaction budget. ",
        fmt(used),
        fmt(cap)
    );
    let Some(call) = fold_call() else {
        return required.then(|| {
            format!(
                "Context over budget: {} of {}. Keep tool output small.",
                fmt(used),
                fmt(cap)
            )
        });
    };
    if urgent {
        text.push_str("Fold before another large tool call or your answer. ");
    }
    let _ = write!(
        text,
        "Fold settled work with {call} as the first call of your next block. Continue the task in that same block. \
         Do not fold a fold receipt. Folding over an earlier fold replaces its gist. \
         Keep user facts, names, dates, numbers and requests, decisions, edits and verification. \
         Use full filesystem paths and exact symbol names. Preserve the hypothesis, dirty files, intended edit and test."
    );
    Some(text)
}

/// Compute an overflow rescue target in the local estimator's units.
pub fn rescue_target(
    attempt: usize,
    local_tokens: u64,
    measured: Option<(u64, u64)>,
) -> Option<u64> {
    let (margin, share) = *[(0.9, 0.5), (0.7, 0.25), (0.5, 0.1)].get(attempt)?;
    if local_tokens == 0 {
        return None;
    }
    let target = match measured {
        Some((input, limit)) if input > 0 && limit > 0 => {
            limit as f64 / ((input as f64 / local_tokens as f64).max(1.0)) * margin
        }
        _ => local_tokens as f64 * share,
    };
    Some((target as u64).min(local_tokens - 1))
}

/// Try the oldest prefix first. The last candidate must be smaller than the refused request.
pub fn smallest_projection<T>(
    count: usize,
    cap: u64,
    previous: u64,
    mut project: impl FnMut(usize) -> (u64, T),
) -> Option<T> {
    if count == 0 {
        return None;
    }
    let mut lower = 0;
    let mut next = 1;
    loop {
        let (tokens, candidate) = project(next);
        if tokens <= cap && tokens < previous {
            let (mut lo, mut hi, mut best) = (lower + 1, next, candidate);
            while lo < hi {
                let mid = lo + (hi - lo) / 2;
                let (tokens, candidate) = project(mid);
                if tokens <= cap && tokens < previous {
                    hi = mid;
                    best = candidate;
                } else {
                    lo = mid + 1;
                }
            }
            return Some(best);
        }
        if next == count {
            return (tokens < previous).then_some(candidate);
        }
        lower = next;
        next = next.saturating_mul(2).min(count);
    }
}

/// Root facts are already ordered, deduplicated and authorized by the host.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Root<'a> {
    pub path: &'a str,
    pub name: Option<&'a str>,
    pub read_only: bool,
    pub no_search: bool,
    pub description: Option<&'a str>,
}

pub fn filesystem_roots(roots: &[Root<'_>]) -> Vec<String> {
    roots
        .iter()
        .filter(|root| !root.no_search || root.name.is_some())
        .map(|root| {
            let mut row = String::new();
            if let Some(name) = root.name {
                let _ = write!(row, "{name} = ");
            }
            row.push_str(root.path);
            if root.read_only {
                row.push_str(" (read)");
            }
            if let Some(description) = root.description {
                let _ = write!(row, " — {description}");
            }
            row
        })
        .collect()
}
