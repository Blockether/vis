//! The frames between the gateway and an extension worker:
//! `contract/schema/runtime-protocol.json`.
//!
//! `vis-gen` writes the types of the values. The frames around them are written by hand.

use crate::{open::Object, package::Role};

use serde_json::Value;
use std::num::NonZeroU64;

mod frame;
mod service;
pub use frame::{HostCall, HostOp, Route, WorkerFrame};
pub use service::{Refusal, RefusalCode};

include!("worker_gen.rs");

pub const PROTOCOL_VERSION: u8 = 1;
/// The worker takes the arguments of a call as its own.
pub const CALL_OWNED_INPUT: &str = "call_owned_input";
/// The worker names the call that each host call belongs to.
pub const CALL_OWNED_BUS: &str = "call_owned_bus";

/// Concurrent requests from one extension worker to the host.
pub const MAX_PENDING_HOST_CALLS: usize = 128;
pub const PACKAGES: &str = "packages";
pub const GATEWAY_STREAM: &str = "gateway-stream";
pub const DISCOVER: &str = "discover";
pub const VIEW_EVENTS: &str = "view_events";
pub const INPUT_VALIDATORS: &str = "input_validators";
pub const DISCOVER_BYTES: usize = 1024 * 1024;
pub const FRAME_BYTES: usize = 20 * 1024 * 1024;
pub const STATE_BYTES: u32 = 256 * 1024 * 1024;

/// The largest ID: a whole number that each peer reads exactly.
pub const MAX_ID: u64 = 9_007_199_254_740_991;

/// The session whose names a worker holds.
#[derive(Clone, Debug, Eq, Hash, PartialEq, serde::Deserialize, serde::Serialize)]
#[serde(transparent)]
pub struct Namespace(pub String);

/// The two peers have separate ID sequences. An ID is not a block call ID.
pub type FrameId = NonZeroU64;

#[derive(Clone, Debug, Eq, Hash, PartialEq, serde::Deserialize, serde::Serialize)]
#[serde(transparent)]
pub struct CallId(pub String);

#[derive(Clone, Debug, PartialEq, serde::Deserialize, serde::Serialize)]
pub struct Request {
    pub id: FrameId,
    #[serde(flatten)]
    pub op: Operation,
}

#[derive(Clone, Debug, PartialEq, serde::Deserialize, serde::Serialize)]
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
        service: HostService,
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

#[derive(Clone, Debug, PartialEq, serde::Deserialize, serde::Serialize)]
#[serde(untagged)]
pub enum Frame {
    Request(Request),
    Reply(Reply),
}

#[derive(Clone, Debug, PartialEq, serde::Deserialize, serde::Serialize)]
#[serde(untagged, deny_unknown_fields)]
pub enum Reply {
    Value { id: FrameId, value: Value },
    Error { id: FrameId, error: Fault },
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, serde::Deserialize, serde::Serialize)]
#[serde(rename_all = "snake_case")]
pub enum CallKind {
    Tool,
    Callback,
}

#[derive(Clone, Debug, PartialEq, serde::Deserialize, serde::Serialize)]
#[serde(untagged)]
pub enum Problem {
    Message(String),
    Fault(Fault),
}

#[derive(Clone, Debug, PartialEq, serde::Deserialize, serde::Serialize)]
#[serde(deny_unknown_fields)]
pub struct Hello {
    pub protocol_version: u8,
    pub role: Role,
    pub limits: HelloLimits,
}

impl HelloLimits {
    /// The hello of the host to a worker with these limits.
    #[must_use]
    pub fn hello(&self) -> Hello {
        Hello {
            protocol_version: PROTOCOL_VERSION,
            role: Role::Extension,
            limits: self.clone(),
        }
    }
}

#[derive(Clone, Debug, PartialEq, serde::Deserialize, serde::Serialize)]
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

#[derive(Clone, Copy, Debug, PartialEq, Eq, serde::Deserialize, serde::Serialize)]
#[serde(rename_all = "snake_case")]
pub enum BindOrigin {
    Discovered,
}

#[derive(Clone, Debug, PartialEq, serde::Deserialize, serde::Serialize)]
#[serde(deny_unknown_fields)]
pub struct Bind {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub package: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub environment: Option<std::collections::BTreeMap<String, String>>,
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

#[derive(Clone, Debug, PartialEq, serde::Deserialize, serde::Serialize)]
#[serde(deny_unknown_fields)]
pub struct Call {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub package: Option<String>,
    pub call: CallId,
    pub target: String,
    pub kind: CallKind,
    pub arguments: Object,
    pub context: CallContext,
}

impl CallContext {
    /// A call gets the name of its session only, never the files of the session. An empty name
    /// is a call outside a session.
    #[must_use]
    pub fn of_session(id: &str) -> Self {
        let session = (!id.is_empty()).then(|| CallSession { id: id.to_owned() });
        Self {
            session,
            has_attachment_store: None,
        }
    }
}

/// Why a runtime request or a host call failed. The worker protocol and the session
/// protocol send this same object; `data` is `None` when there are no more details.
#[derive(Clone, Debug, PartialEq, serde::Deserialize, serde::Serialize)]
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

/// The answer to `hello`.
#[derive(Clone, Debug, PartialEq, serde::Deserialize, serde::Serialize)]
#[serde(deny_unknown_fields)]
pub struct Capabilities {
    pub protocol_version: u8,
    pub capabilities: Vec<String>,
}

impl Capabilities {
    #[must_use]
    pub fn supports(&self, capability: &str) -> bool {
        self.capabilities.iter().any(|name| name == capability)
    }
}

/// The answer to `bind`: the targets that the worker can run.
#[derive(Clone, Debug, PartialEq, serde::Deserialize, serde::Serialize)]
#[serde(deny_unknown_fields)]
pub struct Bound {
    pub bound: Vec<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub grants: Option<Vec<Object>>,
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::{Value, json};

    #[test]
    fn fields_are_the_contract_keys() {
        let schema: Value = serde_json::from_str(include_str!(
            "../../../../contract/schema/runtime-protocol.json"
        ))
        .unwrap();
        let hello = json!(Capabilities {
            protocol_version: PROTOCOL_VERSION,
            capabilities: vec![CALL_OWNED_INPUT.into()],
        });
        let bound = json!(Bound {
            bound: vec!["read".into()],
            grants: Some(Vec::new()),
        });
        for (name, sent) in [("hello_result", hello), ("bind_result", bound)] {
            let fields = &schema["$defs"][name]["properties"];
            let keys = |value: &Value| {
                let mut keys: Vec<_> = value.as_object().unwrap().keys().cloned().collect();
                keys.sort_unstable();
                keys
            };
            assert_eq!(keys(&sent), keys(fields), "{name}");
        }
        assert_eq!(
            schema["$defs"]["hello_result"]["properties"]["protocol_version"]["const"],
            json!(PROTOCOL_VERSION)
        );
    }
}
