//! What a session knows about itself, and the operating context budget.

use serde::{Deserialize, Serialize};
use serde_json::{Map, Value, json};
use std::{collections::BTreeMap, fmt::Write};
use vis_contract::{
    context::{
        Access, AccessChangesRequire, AppNote, Environment, OmittedImages,
        SessionContext as Snapshot, Shell, Spaces, Utilization, VersionControlKind,
    },
    sessions::{GoalStatus, SessionAgent},
};
mod render;
mod runtime;
mod shell;
mod sync;
pub use render::{SHELL_UPDATE_HEADER, inline, session_snapshot};
use runtime::Identity;
pub use runtime::{Root, RootMode, RootSource};
pub use shell::ShellSync;
pub use sync::{ContextSync, GOAL_CLEARED, GoalNote};

pub type Fields = Map<String, Value>;

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct WorkerAccess {
    #[serde(default)]
    pub jailed: bool,
    #[serde(default, skip_serializing_if = "BTreeMap::is_empty")]
    pub deny: BTreeMap<String, Vec<String>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub network: Option<NetworkAccess>,
}

/// What code in a block can reach (`network` of `runtime-session.json`).
#[derive(Clone, Debug, Default, Deserialize, Serialize)]
#[serde(default)]
pub struct NetworkAccess {
    pub allowed_domains: Vec<String>,
    pub denied_domains: Vec<String>,
    pub exclude_domains: Vec<String>,
    pub allow_private: bool,
    pub inbound_ports: Vec<u16>,
    pub rules: Vec<NetworkRule>,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
#[serde(default)]
pub struct NetworkRule {
    pub host: String,
    pub methods: Vec<String>,
    pub ports: Vec<u16>,
    pub allow: Vec<AllowedCall>,
}

/// A request that a rule allows. Without a path it allows each path.
#[derive(Clone, Debug, Default, Deserialize, Serialize)]
#[serde(default)]
pub struct AllowedCall {
    pub method: String,
    pub path: Option<String>,
}

/// The place of a block in the worker context.
#[derive(Clone, Debug, Serialize)]
struct Position {
    turn: u64,
    iter: u64,
    form: u64,
}

/// A Council request that waits for the session, and the step that must answer it.
#[derive(Clone, Debug, Serialize)]
pub struct DueReply {
    pub entry_id: i64,
    pub thread_id: i64,
    pub author_session_id: String,
    pub due_iteration: u64,
}

#[derive(Clone, Debug, Serialize)]
struct Council {
    space_ids: Vec<String>,
    /// The replies that the session owes.
    pending: Vec<DueReply>,
}

/// Authorized session facts. Only the live host can attach filesystem grants.
#[derive(Clone, Debug, Default)]
pub struct SessionContext {
    id: Option<String>,
    runtime: Option<String>,
    scope: Option<Position>,
    vc: Option<VersionControlKind>,
    roots: BTreeMap<String, Root>,
    access: Option<WorkerAccess>,
    env: Option<Environment>,
    clock: Option<String>,
    agent: Option<SessionAgent>,
    council: Option<Council>,
    goal_status: Option<GoalStatus>,
    goal_objective: Option<String>,
    budget: Option<Utilization>,
    apps: Vec<AppNote>,
    shells: BTreeMap<String, Shell>,
    omitted_images: Option<OmittedImages>,
    pub extensions: Fields,
}

/// The facts of a live worker that the snapshot of its session shows. Permissions and pending
/// council replies belong to the active call, so they are not here.
#[derive(Clone, Debug, Default, Eq, PartialEq, Serialize)]
pub struct PublicFacts {
    pub env: Option<Environment>,
    pub access: Option<Access>,
    pub council: Option<Spaces>,
}

impl SessionContext {
    pub fn from_snapshot(snapshot: Snapshot) -> Self {
        let scope = snapshot.session_scope;
        Self {
            id: Some(snapshot.session_id.to_string()),
            scope: Some(Position {
                turn: scope.turn,
                iter: scope.iter,
                form: scope.next_form,
            }),
            vc: snapshot.session_vc.map(|vc| vc.kind),
            access: snapshot.session_access.map(|access| WorkerAccess {
                jailed: access.is_jailed,
                ..WorkerAccess::default()
            }),
            env: snapshot.session_env,
            agent: Some(snapshot.session_agent),
            council: snapshot.session_council.map(|spaces| Council {
                space_ids: spaces.space_ids,
                pending: Vec::new(),
            }),
            goal_status: snapshot.session_goal_status,
            goal_objective: snapshot.session_goal_objective,
            budget: snapshot.session_utilization,
            apps: snapshot.session_apps,
            shells: snapshot.session_shells,
            omitted_images: snapshot.session_omitted_images,
            ..Self::default()
        }
    }

    /// Extension calls receive identity only, never the worker's filesystem.
    pub fn extension(id: &str) -> Fields {
        if id.is_empty() {
            return Fields::new();
        }
        let session = Identity {
            id: Some(id.to_owned()),
            ..Identity::default()
        };
        Fields::from_iter([("session".into(), json!(session))])
    }

    /// The facts to save after a successful configure. An absent fact clears the saved one.
    pub fn public_facts(&self) -> PublicFacts {
        PublicFacts {
            env: self.env.clone(),
            access: self.access.as_ref().map(|access| Access {
                is_jailed: access.jailed,
                changes_require: AccessChangesRequire::Reload,
            }),
            council: self.council.as_ref().map(|council| Spaces {
                space_ids: council.space_ids.clone(),
            }),
        }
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

/// `84k` for 84 100 tokens.
pub fn short_count(tokens: u64) -> String {
    if tokens >= 1000 {
        format!("{}k", tokens.saturating_add(500) / 1000)
    } else {
        tokens.to_string()
    }
}

/// The warning that a request of `used` tokens needs, if it needs one.
pub fn pressure_hint(
    used: u64,
    budget: Budget,
    fold_call: impl FnOnce() -> Option<String>,
) -> Option<String> {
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
    let mut text = format!("{action}: ");
    let Some(call) = fold_call() else {
        return required.then(|| {
            if at_limit {
                format!(
                    "ACTION REQUIRED: Input limit reached: {} of {}. Keep tool output small.",
                    short_count(used),
                    short_count(budget.model_input_limit)
                )
            } else {
                "ACTION REQUIRED: Context at or over budget. Keep tool output small.".into()
            }
        });
    };
    if at_limit {
        let _ = write!(
            text,
            "Input limit reached: {} of {}. ",
            short_count(used),
            short_count(budget.model_input_limit)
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
