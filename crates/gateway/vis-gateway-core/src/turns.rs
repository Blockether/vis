//! Host admission, execution and read port for session turns.
use crate::{ApiError, Response, services::ApiFuture, store::SessionFacts};
use serde_json::{Value, json};
use vis_contract::council::{CouncilEntry, CouncilOrigin};

pub mod slashes;

/// Configured default when the host does not supply an override.
pub const DEFAULT_CONCURRENCY_LIMIT: usize = 50;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Operation {
    List,
    Submit,
    Get,
    Cancel,
    CancelCurrent,
    /// Cancel a child after the team controller checks its parent.
    CancelActiveChild,
    Edit,
    Delete,
    Drain,
    Resume,
    SendNow,
}

#[derive(Clone, Debug, Default)]
pub struct Query {
    pub automation: bool,
    pub queued_only: bool,
    pub owner_wait_ms: Option<u64>,
    pub wait_ms: Option<u64>,
}

#[derive(Clone, Debug)]
pub struct Call {
    pub op: Operation,
    pub session: SessionFacts,
    pub turn_id: String,
    pub body: Value,
    pub query: Query,
}

/// What reaches the provider after the host inspects untrusted text.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Inspection {
    Pass,
    Withhold,
    Unavailable,
}

pub trait Turns: Send + Sync {
    /// Inspect masked tool output before the provider sees it.
    fn inspect_tool<'a>(&'a self, _session: &'a str, _text: &'a str) -> ApiFuture<'a, Inspection> {
        Box::pin(async { Ok(Inspection::Pass) })
    }

    /// Remains set until this run ends, including across provider retries.
    fn injection_risk(&self, _session: &str) -> bool {
        false
    }

    fn parent_context(&self, _session: &str) -> Option<crate::agents::ParentContext> {
        None
    }

    /// Wake a Council wait when the next iteration has user input to deliver.
    fn wait_for_input<'a>(
        &'a self,
        _session: &'a str,
        _activation: &'a str,
    ) -> crate::ports::BoxFuture<'a, ()> {
        Box::pin(std::future::pending())
    }

    /// Whether a settled leader waits for the person to answer a child question.
    fn waits_for_person(&self, _session: &str) -> bool {
        false
    }

    /// Hold an activation for one direct block, so that its tool callbacks run.
    fn begin_block(&self, _session: &str, _activation: &str) {}

    /// Release the activation that `begin_block` held.
    fn end_block(&self, _session: &str, _activation: &str) {}

    /// Check the current guest activation, independent of Council membership.
    fn active_activation(&self, session: &str, activation: &str) -> bool {
        self.parent_context(session)
            .is_some_and(|context| context.activation_id == activation)
    }

    /// Capture trusted coordinates for this activation, not fields from the caller.
    fn council_source(&self, _session: &str, _activation: &str) -> Option<CouncilOrigin> {
        None
    }

    fn council_members(&self) -> Vec<crate::council::Member> {
        Vec::new()
    }

    /// Admit a host-owned Council turn. An idle session without execution returns false.
    fn council_turn(&self, _session: SessionFacts, _entry: CouncilEntry) -> ApiFuture<'_, bool> {
        Box::pin(async { Ok(false) })
    }

    /// Whether there is still a durable turn waiting to run for this session.
    fn has_pending_turn<'a>(&'a self, _session: &'a str) -> ApiFuture<'a, bool> {
        Box::pin(async { Ok(false) })
    }

    fn host_commands(&self) -> bool {
        false
    }

    /// Whether this host supplies live reads as well as turn commands.
    fn live_reads(&self) -> bool {
        false
    }

    fn running_count(&self) -> usize {
        0
    }

    /// Count live turns for the HTTP status reply, not cleanup after a turn.
    fn status_running_count(&self) -> usize {
        self.running_count()
    }

    /// Queue new turns and park live turns for a replacement host.
    fn drain(&self, _timeout_ms: u64, _grace_ms: u64) -> ApiFuture<'_, Drain> {
        Box::pin(async { Ok(Drain::default()) })
    }

    /// Recover pending turns after the host opens its persistent store.
    fn restore(&self) -> ApiFuture<'_, ()> {
        Box::pin(async { Ok(()) })
    }

    fn shutdown(&self) -> ApiFuture<'_, ()> {
        Box::pin(async { Ok(()) })
    }

    fn sdk_state(&self, _owner: String, _op: State) -> ApiFuture<'_, Value> {
        Box::pin(async {
            Err(ApiError::new(
                503,
                "store-unavailable",
                "State storage is unavailable.",
            ))
        })
    }

    /// Pause or clear the goal of a session at once, also while a turn runs.
    fn control_goal(&self, _session: String, _body: Value) -> ApiFuture<'_, Value> {
        Box::pin(async {
            Err(ApiError::new(
                503,
                "runtime-unavailable",
                "Goal updates are unavailable.",
            ))
        })
    }

    /// The goals of a session, oldest first. The last one is the present goal.
    fn goals(&self, _session: String) -> ApiFuture<'_, Vec<Value>> {
        Box::pin(async { Ok(Vec::new()) })
    }

    /// Admit a goal change from a tool in the current activation.
    fn update_goal(
        &self,
        _session: String,
        _activation: String,
        _status: String,
    ) -> ApiFuture<'_, Value> {
        Box::pin(async {
            Err(ApiError::new(
                503,
                "runtime-unavailable",
                "Goal updates are unavailable.",
            ))
        })
    }

    fn call(&self, _call: Call) -> ApiFuture<'_, Response> {
        Box::pin(async {
            Err(ApiError::new(
                503,
                "runtime-unavailable",
                "Turn execution is unavailable.",
            ))
        })
    }
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, serde::Serialize)]
pub struct Drain {
    pub parked: usize,
    pub forced: usize,
    pub running: usize,
}

#[derive(Clone, Debug)]
pub enum State {
    List,
    Get(String),
    Set(String, Value),
    Delete(String),
    Clear,
    Update(serde_json::Map<String, Value>),
    Pop(String, Value),
}

/// Apply the public terminal-turn shape to an owned turn detail.
pub fn terminal_fields(row: &mut Value, rate: Option<f64>) {
    for key in ["provider", "model"] {
        row[key] = row["cost"][key].clone();
    }
    let input = row["tokens"]["input"].as_i64().unwrap_or_default();
    let output = row["tokens"]["output"].as_i64().unwrap_or_default();
    row["tokens"] = json!({"input":input,"output":output,
        "cache_created":row["tokens"]["cache_created"].as_i64().unwrap_or_default(),
        "cached":row["tokens"]["cached"].as_i64().unwrap_or_default(),
        "total":input.saturating_add(output)});
    row["is_needs_input"] = json!(row["status"] == "suspended");
    row["tokens_per_second"] = json!(rate);
    if let Some(fields) = row.as_object_mut() {
        for key in [
            "error",
            "eval",
            "llm_selected",
            "llm_actual",
            "is_llm_fallback",
            "llm_routing_trace",
            "utilization",
        ] {
            fields.entry(key).or_insert(Value::Null);
        }
        if fields.get("council") == Some(&Value::Null) {
            fields.shift_remove("council");
        }
    }
}
