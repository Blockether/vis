//! Host admission, execution and read port for session turns.
use crate::{ApiError, Response, services::ApiFuture, store::SessionFacts};
use serde::Serialize;
use serde_json::Value;
use std::num::NonZeroU64;
use vis_contract::{
    council::{CouncilEntry, CouncilOrigin},
    extensions::{StateEntry, StateValue},
    nullable::Nullable,
    sessions::{GoalAction, GoalChanged, GoalEnd, SessionGoal},
    turns::{Turn, TurnStatus},
};

mod message;
mod sharing;
pub use sharing::{CopyFile, DirectHistoryScope, Handoff, HandoffBusy, Sharing};
pub mod slashes;

pub use message::{Previews, QueueEdit, Submission};

/// Configured default when the host does not supply an override.
pub const DEFAULT_CONCURRENCY_LIMIT: u32 = 50;

#[derive(Clone, Debug, PartialEq)]
pub enum Operation {
    List,
    Submit(Box<Submission>),
    Get,
    Cancel,
    /// Cancel the running turn. With an idempotency key, only the turn that it started.
    CancelCurrent(Option<String>),
    /// Stop one running turn under an explicit shared-session grant.
    Interrupt(Sharing),
    /// Cancel a child after the team controller checks its parent.
    CancelActiveChild,
    Edit(Box<QueueEdit>),
    Delete,
    Drain,
    Resume,
    SendNow,
}

#[derive(Clone, Debug, Default)]
pub struct Query {
    /// Gateway-local person row from a verified interactive login, never a body field.
    pub author_person_id: Option<String>,
    pub automation: bool,
    pub queued_only: bool,
    pub owner_wait_ms: Option<u64>,
    pub wait_ms: Option<u64>,
}

impl Query {
    pub(crate) fn for_request(request: &crate::Request) -> Self {
        let author_person_id = if request.agent_session().is_some() {
            None
        } else if request.is_owner_login() {
            Some("local".into())
        } else {
            request.member().map(str::to_owned)
        };
        Self {
            author_person_id,
            ..Self::default()
        }
    }
}

#[cfg(test)]
#[test]
fn author_requires_an_interactive_login() {
    let request = || crate::Request::new("POST", "/");
    assert_eq!(Query::for_request(&request()).author_person_id, None);
    assert_eq!(
        Query::for_request(&request().with_member("member"))
            .author_person_id
            .as_deref(),
        Some("member")
    );
    assert_eq!(
        Query::for_request(&request().with_owner_login())
            .author_person_id
            .as_deref(),
        Some("local")
    );
    assert_eq!(
        Query::for_request(&request().with_owner_login().with_agent_session("agent"))
            .author_person_id,
        None
    );
}

#[derive(Clone, Debug)]
pub struct Call {
    pub op: Operation,
    pub session: SessionFacts,
    pub turn_id: String,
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
    /// A hint for a reader with Interrupt. Never authority to stop a turn.
    fn interruptible<'a>(
        &'a self,
        _sid: &'a str,
        _space: &'a str,
    ) -> ApiFuture<'a, Option<String>> {
        Box::pin(async { Ok(None) })
    }
    /// Stop all work in the sessions of a removed person and free their processes.
    fn end_member(&self, _owner: String) -> ApiFuture<'_, ()> {
        Box::pin(async { Ok(()) })
    }

    /// Inspect masked tool output before the provider sees it.
    fn inspect_tool<'a>(&'a self, _session: &'a str, _text: &'a str) -> ApiFuture<'a, Inspection> {
        Box::pin(async { Ok(Inspection::Pass) })
    }

    /// Names the run that inspects now. Text that passed in it needs no second look there.
    fn inspecting_run(&self, _session: &str) -> Option<NonZeroU64> {
        None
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
    fn begin_block(&self, _session: &str, _activation: &str, _epoch: u64) {}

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

    /// Start no turn from here on. The first step of a stop.
    fn close(&self) {}

    fn shutdown(&self) -> ApiFuture<'_, ()> {
        Box::pin(async { Ok(()) })
    }

    fn plugin_package(
        &self,
        _id: String,
    ) -> ApiFuture<'_, vis_contract::extensions::PluginPackage> {
        Box::pin(async {
            Err(ApiError::new(
                503,
                "unavailable",
                "Plugins are unavailable.",
            ))
        })
    }

    fn plugin_catalog(&self) -> ApiFuture<'_, vis_contract::extensions::PluginCatalog> {
        Box::pin(async {
            Err(ApiError::new(
                503,
                "unavailable",
                "Plugins are unavailable.",
            ))
        })
    }

    fn plugin(
        &self,
        _command: vis_contract::extensions::PluginCommand,
    ) -> ApiFuture<'_, vis_contract::extensions::PluginSnapshot> {
        Box::pin(async { Err(ApiError::new(503, "unavailable", "Apps are unavailable.")) })
    }

    fn sdk_state(&self, _owner: String, _op: State) -> ApiFuture<'_, StateAnswer> {
        Box::pin(async {
            Err(ApiError::new(
                503,
                "store-unavailable",
                "State storage is unavailable.",
            ))
        })
    }

    /// Pause or clear the goal of a session at once, also while a turn runs.
    fn control_goal(
        &self,
        _session: String,
        _action: GoalAction,
    ) -> ApiFuture<'_, Option<SessionGoal>> {
        Box::pin(async {
            Err(ApiError::new(
                503,
                "runtime-unavailable",
                "Goal updates are unavailable.",
            ))
        })
    }

    /// The goals of a session, oldest first. The last one is the present goal.
    fn goals(&self, _session: String) -> ApiFuture<'_, Vec<SessionGoal>> {
        Box::pin(async { Ok(Vec::new()) })
    }

    /// Admit a goal change from a tool in the current activation.
    fn update_goal(
        &self,
        _session: String,
        _activation: String,
        _status: GoalEnd,
    ) -> ApiFuture<'_, GoalChanged> {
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

/// The answer to an operation on the state. Only the read of one key says whether it was there.
#[derive(Clone, Debug, PartialEq, Serialize)]
#[serde(untagged)]
pub enum StateAnswer {
    Entry(StateEntry),
    Value(StateValue),
}

impl StateAnswer {
    pub fn into_value(self) -> Value {
        let value = match self {
            Self::Entry(entry) => entry.value,
            Self::Value(answer) => answer.value,
        };
        value.unwrap_or_default()
    }
}

impl From<Value> for StateAnswer {
    fn from(value: Value) -> Self {
        Self::Value(StateValue { value: Some(value) })
    }
}

/// Add what a turn detail tells about a turn that ended.
pub fn terminal_fields(turn: &mut Turn, rate: Option<f64>) {
    let cost = turn.cost.as_ref();
    turn.provider = cost.and_then(|cost| cost.provider.clone()).into();
    turn.model = cost.and_then(|cost| cost.model.clone()).into();
    if let Some(tokens) = &mut turn.tokens {
        tokens.total = Some(tokens.input.saturating_add(tokens.output));
    }
    let is_asked = turn.is_needs_input == Some(true);
    turn.is_needs_input = Some(is_asked || turn.status == TurnStatus::Suspended);
    turn.tokens_per_second = rate.into();
    if turn.council == Nullable::Null {
        turn.council = Nullable::Absent;
    }
}
