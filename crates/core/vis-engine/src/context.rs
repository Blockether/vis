//! Session projection and the operating context budget.

use serde::{Deserialize, Serialize};
use serde_json::{Map, Value, json};
use std::fmt::Write;

pub type Fields = Map<String, Value>;

const STATIC: &[&str] = &[
    "workspace",
    "access",
    "env",
    "routing",
    "symbols",
    "council",
    "agent",
];
const RESERVED: &[&str] = &[
    "id",
    "turn",
    "scope",
    "workspace",
    "access",
    "env",
    "routing",
    "symbols",
    "council",
    "agent",
    "goal_status",
    "goal_objective",
    "apps",
    "utilization",
];

/// Canonical fields that can be bound by the runtime or rendered into the prompt.
pub fn session_view(view: &Fields) -> Fields {
    let mut result = Fields::new();
    let rename = |key| view.get(&format!("session_{key}"));
    for key in ["id", "turn", "scope"] {
        result.insert(key.into(), rename(key).cloned().unwrap_or(Value::Null));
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
        "workspace",
        "access",
        "goal_status",
        "goal_objective",
        "apps",
        "council",
        "agent",
        "env",
        "routing",
        "symbols",
    ] {
        let value = rename(key).filter(|v| !v.is_null());
        let Some(mut value) = value
            .cloned()
            .or_else(|| (key == "workspace").then(|| json!({})))
        else {
            continue;
        };
        if let Some(m) = value.as_object_mut() {
            match key {
                "workspace" => m.retain(|k, _| {
                    ![
                        "id",
                        "workspace_id",
                        "state_id",
                        "session_state_id",
                        "session_id",
                    ]
                    .contains(&k.as_str())
                }),
                "agent" => {
                    m.shift_remove("session_id");
                    if m.get("leader_id") == result.get("id") {
                        m.shift_remove("leader_id");
                    }
                }
                "access" => {
                    m.shift_remove("generation");
                    if m.is_empty() {
                        continue;
                    }
                }
                "routing" | "symbols" if m.is_empty() => continue,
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
        SnapshotFormat::Json => json_snapshot(fields, "Read-only snapshot of `vis/session`:"),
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

pub fn structural_delta(old: &Fields, new: &Fields) -> Option<String> {
    fn walk(old: &Fields, new: &Fields, path: &mut String, out: &mut Vec<String>) {
        for k in old
            .keys()
            .chain(new.keys().filter(|k| !old.contains_key(*k)))
        {
            let prev = old.get(k);
            let next = new.get(k);
            if prev == next {
                continue;
            }
            let len = path.len();
            let _ = write!(path, "[{}]", literal_string(k));
            match (prev, next) {
                (_, None) => out.push(format!("del {path}")),
                (Some(Value::Object(a)), Some(Value::Object(b))) => walk(a, b, path, out),
                (_, Some(value)) => out.push(format!("{path} = {}", literal(value))),
            }
            path.truncate(len);
        }
    }
    let mut lines = Vec::new();
    walk(old, new, &mut String::from("session"), &mut lines);
    (!lines.is_empty()).then(|| lines.join("\n"))
}

/// Restate the turn number and compare against the original standing block after a rebuild.
pub fn rebased_boundary(turn: &Value, previous: &Fields, current: &Fields) -> String {
    let boundary = format!("session[\"turn\"] = {}", literal(turn));
    structural_delta(previous, current)
        .map_or_else(|| boundary.clone(), |delta| format!("{boundary}\n{delta}"))
}

/// Ordinary turn boundary. The goal and app notes are visible on every user message.
pub fn turn_boundary(session: &Fields, old: &Fields) -> (String, Fields) {
    let mut text = format!(
        "session[\"turn\"] = {}",
        literal(session.get("turn").unwrap_or(&Value::Null))
    );
    let mut baseline = old.clone();
    if let Some(mut util) = session.get("utilization").cloned() {
        coarse_utilization(&mut util);
        let _ = write!(text, "\nsession[\"utilization\"] = {}", literal(&util));
    }
    for key in ["goal_status", "goal_objective", "task_entry_id", "apps"] {
        if key == "task_entry_id" {
            let task = session.get("agent").and_then(|a| a.get(key));
            let prev = old.get("agent").and_then(|a| a.get(key));
            if task != prev {
                if let Some(v) = task {
                    if !baseline.get("agent").is_some_and(Value::is_object) {
                        baseline.insert("agent".into(), json!({}));
                    }
                    if let Some(agent) = baseline.get_mut("agent").and_then(Value::as_object_mut) {
                        agent.insert(key.into(), v.clone());
                    }
                    let _ = write!(
                        text,
                        "\nsession[\"agent\"][\"task_entry_id\"] = {}",
                        literal(v)
                    );
                } else if let Some(agent) = baseline.get_mut("agent").and_then(Value::as_object_mut)
                {
                    agent.shift_remove(key);
                    text.push_str("\ndel session[\"agent\"][\"task_entry_id\"]");
                }
            }
        } else if let Some(value) = session.get(key) {
            baseline.insert(key.into(), value.clone());
            let _ = write!(text, "\nsession[\"{key}\"] = {}", literal(value));
        } else if baseline.shift_remove(key).is_some() {
            let _ = write!(text, "\ndel session[\"{key}\"]");
        }
    }
    (text, baseline)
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
    armed: bool,
    current_turn: u64,
    folded_through: u64,
    fold_call: impl Fn(&str) -> String,
) -> Utilization {
    let hint = if armed && current_turn > 0 {
        measured.and_then(|used| {
            hint(
                used,
                budget.auto_compress_above,
                current_turn,
                folded_through,
                fold_call,
            )
        })
    } else {
        None
    };
    Utilization {
        auto_compress_above: budget.auto_compress_above,
        model_input_limit: budget.model_input_limit,
        latest_measured_input_tokens: measured,
        hint,
    }
}

fn hint(
    used: u64,
    cap: u64,
    turn: u64,
    folded: u64,
    fold_call: impl Fn(&str) -> String,
) -> Option<String> {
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
    if urgent {
        text.push_str("Fold before you answer, also when the answer needs no other tool call. ");
    }
    let prior = turn - 1;
    if folded < prior {
        let key = if folded == 0 {
            format!("-t{prior}")
        } else if folded + 1 == prior {
            format!("t{prior}")
        } else {
            format!("t{}-t{prior}", folded + 1)
        };
        let coverage = if folded > 0 {
            "the turns after your last fold"
        } else {
            "every earlier turn"
        };
        let _ = write!(
            text,
            "Plain chat turns fold too: {} folds {coverage}, user messages included. ",
            fold_call(&key)
        );
        if folded > 0 {
            text.push_str(
                "Your earlier gists stay; a fold that covers an earlier fold replaces its gist. ",
            );
        }
    }
    text.push_str(if required {
        "Fold settled search/tool sweeps and superseded reads NOW with one broad "
    } else {
        "Use one broad "
    });
    text.push_str(&fold_call("-tN/iK"));
    text.push_str(" through the last completed scope");
    if urgent && !required {
        text.push_str(" before another large tool call");
    }
    text.push_str(", as the first call of your next block; copy tN/iK from the # tN/iK line of your last tool result; the other calls of that block can follow it; keep every fact, name, date, number and request of the user in the gist; if an edit is ready, make it in the same block after the fold; otherwise preserve a compact actionable checkpoint: exact paths/symbols, hypothesis, intended edit/test, and dirty files; preserve decisions, edits, and verification; preserve exact physical paths—never bare or abbreviated filenames—then confirm the receipt saved tokens.");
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

/// Root facts are already ordered, deduplicated and authorized by the workspace host.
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
