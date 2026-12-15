//! Session projection and the operating context budget.

use serde::{Deserialize, Serialize};
use serde_json::{Map, Value, json};
use std::fmt::Write;
mod render;
mod runtime;
mod shell;
mod sync;
pub use render::{SHELL_UPDATE_HEADER, inline, session_snapshot};
pub use shell::ShellSync;
pub use sync::ContextSync;

pub type Fields = Map<String, Value>;

const STATIC: &[&str] = &["root", "vc", "access", "env", "symbols", "council", "agent"];
const RESERVED: &[&str] = &[
    "id",
    "runtime",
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

    pub fn standing(&self) -> Fields {
        standing_context(&self.session)
    }

    pub fn with_worker(mut self, worker: &Self) -> Self {
        self.session.extend(worker.session.clone());
        self.roots.clone_from(&worker.roots);
        self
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

/// The runtime selects syntax. The host writes the scope as a JSON string literal.
pub fn format_fold_call(template: &str, scope: &str) -> String {
    template.replacen("{scope}", &json!(scope).to_string(), 1)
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
