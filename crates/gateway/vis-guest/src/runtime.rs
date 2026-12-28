//! Extension worker frames and runtime-neutral host values.

use crate::{CallId, FrameId};
use serde::{Deserialize, Serialize};
use serde_json::{Map, Value};
use std::collections::BTreeMap;
use vis_codec::future::BoxFuture;

pub mod file_text;
pub mod package;
pub mod package_tool;
pub mod services;
pub mod session_peer;
pub use package::{Descriptor, Role};
pub type Object = Map<String, Value>;
pub const PROTOCOL_VERSION: u8 = 1;
/// Concurrent requests from one extension worker to the host.
pub const MAX_PENDING_HOST_CALLS: usize = 128;
pub const PACKAGES: &str = "packages";
pub const CALL_OWNED_BUS: &str = "call_owned_bus";
pub const GATEWAY_STREAM: &str = "gateway-stream";
pub const CALL_OWNED_INPUT: &str = "call_owned_input";
pub const DISCOVER: &str = "discover";
pub const VIEW_EVENTS: &str = "view_events";
pub const INPUT_VALIDATORS: &str = "input_validators";
pub const DISCOVER_BYTES: usize = 1024 * 1024;
pub const FRAME_BYTES: usize = 20 * 1024 * 1024;
pub const STATE_BYTES: u32 = 256 * 1024 * 1024;

#[derive(Clone, Debug, PartialEq, Eq, Deserialize, Serialize)]
#[serde(try_from = "String")]
pub struct Sha256(String);

impl Sha256 {
    pub fn as_str(&self) -> &str {
        &self.0
    }
}

impl TryFrom<String> for Sha256 {
    type Error = &'static str;

    fn try_from(value: String) -> Result<Self, Self::Error> {
        (value.len() == 64
            && value
                .bytes()
                .all(|b| b.is_ascii_digit() || (b'a'..=b'f').contains(&b)))
        .then_some(Self(value))
        .ok_or("Use a lowercase SHA-256 digest.")
    }
}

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
}

impl Operation {
    pub fn from_host(&self, role: Role) -> bool {
        match self {
            Self::HostCall { .. } => false,
            Self::Hello(_) | Self::Cancel { .. } | Self::Stop {} => true,
            Self::Discover(_) | Self::Bind(_) | Self::Call(_) => role == Role::Extension,
        }
    }
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(untagged)]
pub enum Frame {
    Request(Request),
    Reply(Reply),
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(untagged, deny_unknown_fields)]
pub enum Reply {
    Value { id: FrameId, value: Value },
    Error { id: FrameId, error: Fault },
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

/// Why a runtime request or a host call failed. The worker protocol and the session
/// protocol send this same object; `data` is `None` when there are no more details.
#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Fault {
    pub code: String,
    pub message: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub data: Option<Value>,
}

impl Fault {
    /// A fault without data.
    #[cold]
    #[inline(never)]
    pub fn new(code: impl Into<String>, message: impl Into<String>) -> Self {
        Self {
            code: code.into(),
            message: message.into(),
            data: None,
        }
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

pub type RuntimeFuture<'a, T> = BoxFuture<'a, Result<T, Fault>>;

/// The host selects an installed runtime by descriptor. The engine does not
/// choose an adapter by language.
pub trait Runtime: Send + Sync {
    fn start(
        &self,
        descriptor: Descriptor,
        role: Role,
    ) -> RuntimeFuture<'_, Box<dyn RuntimeWorker>>;
}

pub trait RuntimeWorker: Send + Sync {
    /// Revoke this worker and start its shutdown without blocking the host.
    /// Shutdown must proceed even if the caller drops all worker requests.
    fn abort(&self);

    fn request(&self, op: Operation) -> RuntimeFuture<'_, Value>;

    /// Whether this generation can still own callbacks.
    fn is_active(&self) -> bool {
        true
    }

    /// Identity of the OS process behind this worker. Lanes of one shared
    /// process give the same key.
    fn process_key(&self) -> usize {
        std::ptr::from_ref(self).cast::<()>().addr()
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
    /// Return the admitted source if the session peer repaired it before execution.
    fn eval_with_repair(&self, _eval: Eval) -> RuntimeFuture<'_, (Evaluation, Option<String>)> {
        Box::pin(async {
            Err(Fault {
                code: "unsupported".into(),
                message: "This runtime worker does not evaluate session blocks.".into(),
                data: None,
            })
        })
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
