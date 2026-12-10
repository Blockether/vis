//! Runtime-neutral worker frames at the contract pin (`vis-runtime/1`).

use crate::{CallId, FrameId};
use serde::{Deserialize, Serialize};
use serde_json::{Map, Value};
use std::{collections::BTreeMap, future::Future, pin::Pin};

pub mod file_text;
pub mod package;
pub mod package_tool;
pub mod services;
pub mod session_peer;
mod transfer;
pub use package::{Descriptor, Role};
pub use transfer::*;
pub type Object = Map<String, Value>;
pub type CheckpointValues = BTreeMap<String, String>;
pub const PROTOCOL_VERSION: u8 = 1;
/// Match the session worker's `MAX_PENDING` reverse-request limit.
pub const MAX_PENDING_HOST_CALLS: usize = 128;
pub const SESSION_CONTEXT: &str = "session_context";
pub const SESSION_SERVICES: &str = "session_services";
pub const CHECK_SOURCE: &str = "check_source";
pub const FORMAT_SOURCE: &str = "format_source";
pub const PROMPT_SECTIONS: &str = "prompt_sections";
pub const CHUNKED_SESSION: &str = "chunked_session";
pub const MIGRATE_STATE: &str = "migrate_state";
pub const EVAL_PARK: &str = "eval_park";
pub const PACKAGES: &str = "packages";
pub const CALL_OWNED_BUS: &str = "call_owned_bus";
pub const GATEWAY_STREAM: &str = "gateway-stream";
pub const CALL_OWNED_INPUT: &str = "call_owned_input";
pub const DISCOVER: &str = "discover";
pub const VIEW_EVENTS: &str = "view_events";
pub const INPUT_VALIDATORS: &str = "input_validators";
/// The worker can send a stack sample outside the eval lane.
pub const STACK_DIAGNOSTICS: &str = "stack_diagnostics";
pub const DISCOVER_BYTES: usize = 1024 * 1024;

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
pub struct Request {
    pub id: FrameId,
    #[serde(flatten)]
    pub op: Operation,
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(tag = "op", rename_all = "snake_case", deny_unknown_fields)]
pub enum Operation {
    Hello(Hello),
    Cancel {
        call: CallId,
        #[serde(default, skip_serializing_if = "Option::is_none")]
        package: Option<String>,
    },
    /// Ask a session worker for a stack sample while a block runs.
    DumpStacks {},
    Stop {},
    HostCall {
        call: CallId,
        #[serde(default, skip_serializing_if = "Option::is_none")]
        package: Option<String>,
        service: String,
        payload: Value,
    },
    Discover(Discover),
    Bind(Bind),
    Call(Call),
    BindTools {
        add: Vec<ToolBinding>,
        remove: Vec<String>,
    },
    BindData {
        slots: Object,
    },
    Eval(EvalRequest),
    ParkEval {
        block: String,
        budget_ms: ParkBudget,
    },
    ResumeEval {
        block: String,
        park: FrameId,
    },
    CheckSource(SourceInput),
    FormatSource {
        source: String,
    },
    Capture {},
    CaptureState {},
    Restore(Restore),
    RestoreState {
        seal: StateSeal,
    },
    StateChunk(StateChunk),
    MigrateState {
        from: StateFormat,
        seal: StateSeal,
    },
    PromptSections {
        facts: Object,
    },
}

impl Operation {
    pub fn from_host(&self, role: Role) -> bool {
        match self {
            Self::HostCall { .. } => false,
            Self::Hello(_) | Self::Cancel { .. } | Self::Stop {} => true,
            Self::Discover(_) | Self::Bind(_) | Self::Call(_) => role == Role::Extension,
            _ => role == Role::Session,
        }
    }
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(untagged)]
pub enum Frame {
    Request(Request),
    Reply(Reply),
    Event(Event),
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(untagged, deny_unknown_fields)]
pub enum Reply {
    Value { id: FrameId, value: Value },
    Error { id: FrameId, error: Fault },
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(tag = "event", rename_all = "snake_case", deny_unknown_fields)]
pub enum Event {
    Output {
        block: String,
        stream: Stream,
        data: String,
    },
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Deserialize, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum Stream {
    Stdout,
    Stderr,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Deserialize, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum CallKind {
    Tool,
    Callback,
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(untagged)]
pub enum Problem {
    Message(String),
    Fault(Fault),
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Hello {
    pub protocol_version: u8,
    pub role: Role,
    pub limits: Object,
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Capabilities {
    pub protocol_version: u8,
    pub capabilities: Vec<String>,
}

impl Capabilities {
    pub fn supports(&self, capability: &str) -> bool {
        self.capabilities.iter().any(|name| name == capability)
    }
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Discover {
    pub package_dir: String,
    pub entry: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub source_dir: Option<String>,
}

pub fn discovery_entry(entry: &str) -> bool {
    !matches!(entry, "" | "." | "..")
        && entry.chars().count() <= 255
        && !entry.contains(['/', '\\', ':', '#'])
        && !entry.bytes().any(|b| b.is_ascii_control())
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Deserialize, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum BindOrigin {
    Discovered,
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Bind {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub package: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub environment: Option<BTreeMap<String, String>>,
    pub package_dir: String,
    pub declaration: Object,
    pub implementation: String,
    pub prepared: Object,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub origin: Option<BindOrigin>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub source_dir: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub access_requests: Option<bool>,
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Bound {
    pub bound: Vec<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub grants: Option<Vec<Object>>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub prompt: Option<String>,
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Call {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub package: Option<String>,
    pub call: CallId,
    pub target: String,
    pub kind: CallKind,
    pub arguments: Object,
    pub context: Object,
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct ToolBinding {
    pub tool: String,
    pub contract: Object,
    pub summary: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub public_contract: Option<Object>,
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Eval {
    pub block: String,
    pub source: String,
    pub limits: Object,
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(try_from = "EvalWire")]
pub struct EvalRequest {
    pub block: String,
    #[serde(flatten)]
    pub input: SourceInput,
    pub limits: Object,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct EvalWire {
    block: String,
    #[serde(default, deserialize_with = "source_value")]
    source: Option<String>,
    #[serde(default, deserialize_with = "source_reference")]
    source_ref: Option<SourceTransfer>,
    limits: Object,
}

impl TryFrom<EvalWire> for EvalRequest {
    type Error = &'static str;

    fn try_from(wire: EvalWire) -> Result<Self, Self::Error> {
        let input = match (wire.source, wire.source_ref) {
            (Some(source), None) => SourceInput::Inline { source },
            (None, Some(source_ref)) => SourceInput::Transfer { source_ref },
            _ => return Err("Send exactly one form of runtime source."),
        };
        Ok(Self {
            block: wire.block,
            input,
            limits: wire.limits,
        })
    }
}

impl From<Eval> for EvalRequest {
    fn from(eval: Eval) -> Self {
        Self {
            block: eval.block,
            input: SourceInput::Inline {
                source: eval.source,
            },
            limits: eval.limits,
        }
    }
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Evaluation {
    pub stdout: String,
    #[serde(
        default,
        skip_serializing_if = "Option::is_none",
        deserialize_with = "present_value"
    )]
    pub value: Option<Value>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub error: Option<Fault>,
    pub settled: bool,
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Restore {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub source: Option<String>,
    pub values: CheckpointValues,
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Capture {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub source: Option<String>,
    pub values: CheckpointValues,
    pub inventory: BTreeMap<String, String>,
    pub omissions: BTreeMap<String, String>,
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Fault {
    pub code: String,
    pub message: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub data: Option<Value>,
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Source {
    pub source: String,
}

/// The answer to `dump_stacks`. A written sample has at most 64 KiB.
#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(tag = "status", rename_all = "snake_case", deny_unknown_fields)]
pub enum StackSample {
    Written { sample: String },
    Unavailable {},
}

impl StackSample {
    pub fn sample(&self) -> Option<&str> {
        match self {
            Self::Written { sample }
                if !sample.is_empty() && sample.chars().take(65_537).count() <= 65_536 =>
            {
                Some(sample)
            }
            _ => None,
        }
    }
}

/// The replacement is for execution only. The caller keeps the submitted source.
#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(try_from = "SourceCheckWire")]
pub struct SourceCheck {
    pub problems: Vec<Problem>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub source: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub source_ref: Option<SourceTransfer>,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct SourceCheckWire {
    problems: Vec<Problem>,
    #[serde(default, deserialize_with = "source_value")]
    source: Option<String>,
    #[serde(default, deserialize_with = "source_reference")]
    source_ref: Option<SourceTransfer>,
}

fn source_reference<'de, D: serde::Deserializer<'de>>(
    input: D,
) -> Result<Option<SourceTransfer>, D::Error> {
    SourceTransfer::deserialize(input).map(Some)
}

fn source_value<'de, D: serde::Deserializer<'de>>(input: D) -> Result<Option<String>, D::Error> {
    String::deserialize(input).map(Some)
}

impl TryFrom<SourceCheckWire> for SourceCheck {
    type Error = &'static str;

    fn try_from(wire: SourceCheckWire) -> Result<Self, Self::Error> {
        if (wire.source.is_some() || wire.source_ref.is_some()) && !wire.problems.is_empty() {
            return Err("Rejected source cannot also have a replacement.");
        }
        Ok(Self {
            problems: wire.problems,
            source: wire.source,
            source_ref: wire.source_ref,
        })
    }
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct PromptSections {
    pub core: String,
    pub capabilities: String,
}

fn present_value<'de, D: serde::Deserializer<'de>>(input: D) -> Result<Option<Value>, D::Error> {
    Value::deserialize(input).map(Some)
}

pub type RuntimeFuture<'a, T> = Pin<Box<dyn Future<Output = Result<T, Fault>> + 'a>>;

/// The host selects an installed runtime by descriptor. The engine does not
/// choose an adapter by language, and none of these futures require Send.
pub trait Runtime {
    fn start(
        &self,
        descriptor: Descriptor,
        role: Role,
    ) -> RuntimeFuture<'_, Box<dyn RuntimeWorker>>;
}

pub trait RuntimeWorker {
    /// Revoke this worker and start its shutdown without blocking the host.
    /// Shutdown must proceed even if the caller drops all worker requests.
    fn abort(&self);

    fn request(&self, op: Operation) -> RuntimeFuture<'_, Value>;

    /// Whether this generation can still own callbacks.
    fn is_active(&self) -> bool {
        true
    }

    fn is_busy(&self) -> bool {
        false
    }

    fn hello(&self, hello: Hello) -> RuntimeFuture<'_, Capabilities> {
        decode(self.request(Operation::Hello(hello)))
    }
    fn bind(&self, bind: Bind) -> RuntimeFuture<'_, Bound> {
        decode(self.request(Operation::Bind(bind)))
    }
    fn check_source(&self, source: String) -> RuntimeFuture<'_, SourceCheck> {
        self.check_source_input(SourceInput::Inline { source })
    }
    fn check_source_input(&self, input: SourceInput) -> RuntimeFuture<'_, SourceCheck> {
        decode(self.request(Operation::CheckSource(input)))
    }
    fn eval(&self, eval: Eval) -> RuntimeFuture<'_, Evaluation> {
        self.eval_input(eval.into())
    }
    /// Return the admitted source if the runtime repaired it before execution.
    fn eval_with_repair(&self, eval: Eval) -> RuntimeFuture<'_, (Evaluation, Option<String>)> {
        Box::pin(async move { self.eval(eval).await.map(|result| (result, None)) })
    }
    fn eval_input(&self, request: EvalRequest) -> RuntimeFuture<'_, Evaluation> {
        decode(self.request(Operation::Eval(request)))
    }
    fn call(&self, call: Call) -> RuntimeFuture<'_, Value> {
        self.request(Operation::Call(call))
    }

    /// Call a callback with a deadline selected by the host, not the worker.
    fn timed_call(&self, call: Call, _timeout_ms: u64) -> RuntimeFuture<'_, Value> {
        self.call(call)
    }

    /// Run a call from another extension call. A parent on this peer must be
    /// suspended in a host service. The parent ID comes from the host, not the guest.
    fn nested_call(&self, call: Call, parent: Option<CallId>) -> RuntimeFuture<'_, Value> {
        if parent.is_none() {
            return self.call(call);
        }
        Box::pin(async {
            Err(Fault {
                code: "unsupported".into(),
                message: "This runtime worker does not support nested calls.".into(),
                data: None,
            })
        })
    }
    fn capture(&self) -> RuntimeFuture<'_, Capture> {
        decode(self.request(Operation::Capture {}))
    }
    fn restore(&self, state: Restore) -> RuntimeFuture<'_, Value> {
        self.request(Operation::Restore(state))
    }
    fn cancel(&self, call: CallId) -> RuntimeFuture<'_, Value> {
        self.request(Operation::Cancel {
            call,
            package: None,
        })
    }
    fn stop(&self) -> RuntimeFuture<'_, Value> {
        self.request(Operation::Stop {})
    }
}

fn decode<T: serde::de::DeserializeOwned>(
    result: RuntimeFuture<'_, Value>,
) -> RuntimeFuture<'_, T> {
    Box::pin(async move {
        serde_json::from_value(result.await?).map_err(|_| Fault {
            code: "invalid_reply".into(),
            message: "The runtime sent an invalid reply.".into(),
            data: None,
        })
    })
}
