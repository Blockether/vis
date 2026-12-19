//! Session projection and the operating context budget.

use serde::{Deserialize, Serialize};
use serde_json::{Map, Value, json};
use std::{collections::BTreeMap, fmt::Write};
mod render;
mod runtime;
mod shell;
mod sync;
pub use render::{SHELL_UPDATE_HEADER, inline, session_snapshot};
pub use runtime::{Root, RootMode, RootSource};
pub use shell::ShellSync;
pub use sync::ContextSync;

pub type Fields = Map<String, Value>;

// Partial snapshots omit unavailable facts.
macro_rules! facts {
    ($name:ident { $($field:ident: $ty:ty),* $(,)? }) => {
        #[derive(Clone, Debug, Default, Deserialize, Serialize)]
        struct $name {
            $(#[serde(skip_serializing_if = "Option::is_none")]
            $field: Option<$ty>,)*
        }
    };
}

facts!(Host {
    os: String,
    shell: String
});
facts!(Project {
    kind: String,
    primary_language: String
});
facts!(Environment {
    host: Host,
    project: Project,
    extensions: Fields
});
facts!(Council { default_group_id: String, pending_replies: Vec<Value> });
facts!(Goal {
    status: String,
    objective: String
});
facts!(Agent {
    role: String,
    interactive: bool,
    parent_id: String,
    leader_id: String,
    team_id: String,
    iteration_budget: i64,
    iterations_used: i64,
    status: String,
    files: Value,
    budget_notice: String,
});
facts!(Shell {
    command: String, shell: String, started_at: i64, uptime_ms: u64,
    idle_ms: u64, next_offset: u64, new_bytes: u64, is_tty: bool,
    count: u64, items: Vec<Fields>,
});
facts!(OmittedImages { items: Vec<Fields>, meaning: String, recover: String });
#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct WorkerAccess {
    #[serde(default)]
    pub jailed: bool,
    #[serde(default, skip_serializing_if = "BTreeMap::is_empty")]
    pub deny: BTreeMap<String, Vec<String>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub network: Option<Fields>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
struct Position {
    turn: u64,
    iter: u64,
    #[serde(alias = "next_form")]
    form: usize,
}

#[derive(Clone, Debug, Deserialize)]
struct App {
    id: String,
    #[serde(flatten)]
    note: Fields,
}

/// Authorized session facts. Only the live host can attach filesystem grants.
#[derive(Clone, Debug, Default)]
pub struct SessionContext {
    id: Option<String>,
    runtime: Option<String>,
    scope: Option<Position>,
    shown_root: Option<String>,
    vc: Option<String>,
    roots: BTreeMap<String, Root>,
    access: Option<WorkerAccess>,
    env: Option<Environment>,
    clock: Option<String>,
    agent: Option<Agent>,
    council: Option<Council>,
    goal: Goal,
    budget: Option<Utilization>,
    apps: Vec<App>,
    shells: BTreeMap<String, Shell>,
    symbols: Fields,
    omitted_images: Option<OmittedImages>,
    pub extensions: Fields,
}

fn decode<T: serde::de::DeserializeOwned>(value: Option<&Value>) -> Option<T> {
    T::deserialize(value?).ok()
}

impl SessionContext {
    pub fn from_snapshot(raw: &Fields) -> Self {
        Self::read(|key| raw.get(&format!("session_{key}")))
    }

    fn read<'a>(field: impl Fn(&str) -> Option<&'a Value>) -> Self {
        let id = decode(field("id"));
        let mut agent: Option<Agent> = decode(field("agent"));
        if let Some(agent) = &mut agent
            && agent.leader_id == id
        {
            agent.leader_id = None;
        }
        Self {
            id,
            scope: decode(field("scope")),
            shown_root: decode(field("root")),
            vc: decode(field("vc").and_then(|v| v.get("kind"))),
            access: decode(field("access").and_then(|v| v.get("is_jailed"))).map(|jailed| {
                WorkerAccess {
                    jailed,
                    ..WorkerAccess::default()
                }
            }),
            env: decode(field("env")),
            agent,
            council: decode(field("council")),
            goal: Goal {
                status: decode(field("goal_status")),
                objective: decode(field("goal_objective")),
            },
            budget: decode(field("utilization")),
            apps: decode(field("apps")).unwrap_or_default(),
            shells: decode(field("shells")).unwrap_or_default(),
            symbols: decode(field("symbols")).unwrap_or_default(),
            omitted_images: decode(field("omitted_images")),
            ..Self::default()
        }
    }

    /// Extension calls receive identity only, never the worker's filesystem.
    pub fn extension(id: &str) -> Fields {
        if id.is_empty() {
            return Fields::new();
        }
        Fields::from_iter([("session".into(), json!({"id":id}))])
    }

    fn public_access(&self) -> Option<Value> {
        self.access
            .as_ref()
            .map(|access| json!({"is_jailed":access.jailed,"changes_require":"reload"}))
    }

    /// The fields saved after a successful configure. Null clears a stale group.
    pub fn public_update(&self) -> Fields {
        let mut out = Fields::from_iter([
            ("session_env".into(), json!(self.env)),
            ("session_council".into(), json!(self.council)),
        ]);
        if let Some(access) = self.public_access() {
            out.insert("session_access".into(), access);
        }
        out
    }

    pub fn standing(&self) -> Fields {
        let mut out = Fields::new();
        if let Some(root) = &self.shown_root {
            out.insert("root".into(), json!(root));
        }
        if let Some(vc) = &self.vc {
            out.insert("vc".into(), json!({"kind":vc}));
        }
        if let Some(access) = self.public_access() {
            out.insert("access".into(), access);
        }
        if let Some(env) = &self.env {
            out.insert("env".into(), json!(env));
        }
        if !self.symbols.is_empty() {
            out.insert("symbols".into(), json!(self.symbols));
        }
        if let Some(group) = self
            .council
            .as_ref()
            .and_then(|c| c.default_group_id.as_ref())
        {
            out.insert("council".into(), json!({"default_group_id":group}));
        }
        if let Some(agent) = &self.agent {
            out.insert("agent".into(), json!(agent));
        }
        out
    }

    pub fn with_worker(mut self, worker: &Self) -> Self {
        self.id.clone_from(&worker.id);
        self.runtime.clone_from(&worker.runtime);
        self.vc.clone_from(&worker.vc);
        self.access.clone_from(&worker.access);
        self.roots.clone_from(&worker.roots);
        self.council = None;
        self
    }
}

/// Public snapshot keys without the session prefix. Keep snapshot-only identity
/// and position metadata here, outside the worker projection.
pub fn session_view(view: &Fields) -> Fields {
    let context = SessionContext::from_snapshot(view);
    let mut result = context.standing();
    for key in ["id", "turn", "scope", "agent", "apps", "shells"] {
        if let Some(value) = view.get(&format!("session_{key}")).filter(|v| !v.is_null()) {
            result.insert(key.into(), value.clone());
        }
    }
    for (key, value) in [
        ("utilization", json!(context.budget)),
        ("omitted_images", json!(context.omitted_images)),
        ("goal_status", json!(context.goal.status)),
        ("goal_objective", json!(context.goal.objective)),
        ("council", json!(context.council)),
    ] {
        if !value.is_null() {
            result.insert(key.into(), value);
        }
    }
    result
}

/// Drop values that would change the shared prefix every iteration.
pub fn standing_context(session: &Fields) -> Fields {
    SessionContext::read(|key| session.get(key)).standing()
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
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub stale: bool,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub projected_input_tokens: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub hint: Option<String>,
}

pub fn utilization(
    budget: Budget,
    measured: Option<u64>,
    can_fold: bool,
    fold_call: impl FnOnce() -> Option<String>,
) -> Utilization {
    let hint = measured.and_then(|used| hint(used, budget, || can_fold.then(fold_call).flatten()));
    Utilization {
        auto_compress_above: budget.auto_compress_above,
        model_input_limit: budget.model_input_limit,
        latest_measured_input_tokens: measured,
        stale: false,
        projected_input_tokens: None,
        hint,
    }
}

fn hint(used: u64, budget: Budget, fold_call: impl FnOnce() -> Option<String>) -> Option<String> {
    let cap = budget.auto_compress_above;
    let at_limit = budget.model_input_limit > 0 && used >= budget.model_input_limit;
    let required = at_limit || (cap > 0 && used >= cap);
    if !required && (cap == 0 || used < cap - cap / 4) {
        return None;
    }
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
            if at_limit {
                format!(
                    "ACTION REQUIRED: Input limit reached: {} of {}. Keep tool output small.",
                    fmt(used),
                    fmt(budget.model_input_limit)
                )
            } else {
                format!(
                    "ACTION REQUIRED: Context at or over budget: {} of {}. Keep tool output small.",
                    fmt(used),
                    fmt(cap)
                )
            }
        });
    };
    if at_limit {
        let _ = write!(
            text,
            "Input limit reached: {} of {}. ",
            fmt(used),
            fmt(budget.model_input_limit)
        );
    }
    text.push_str(if required {
        "Reduce context now. "
    } else if urgent {
        "Make room before another large tool call. "
    } else {
        "Plan a fold at the next phase boundary. "
    });
    let _ = write!(
        text,
        "Suggested scope: {call}. Choose only settled work. Keep a gist and preserve earlier facts."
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
