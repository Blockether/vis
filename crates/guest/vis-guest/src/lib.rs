//! Portable guest wire and block results. No system calls without the
//! `native` feature, which adds the host side of installed runtime packages
//! (`native`) and the process and file jail (`jail`).

pub mod babashka;
pub mod block;
pub mod codec;
#[cfg(feature = "native")]
pub mod jail;
pub mod log;
#[cfg(feature = "native")]
pub mod native;
pub mod runtime;
pub mod verbs;

use serde::{Deserialize, Serialize};
use serde_json::{Map, Value};
use std::num::NonZeroU64;

/// The two peers have separate ID sequences. An ID is not a block call ID.
pub type FrameId = NonZeroU64;

#[derive(Clone, Debug, Eq, Hash, PartialEq, Deserialize, Serialize)]
#[serde(transparent)]
pub struct Namespace(pub String);

#[derive(Clone, Debug, Eq, Hash, PartialEq, Deserialize, Serialize)]
#[serde(transparent)]
pub struct CallId(pub String);

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum WorkerRole {
    Sandbox,
    Shared,
    TrustedSession,
    Spare,
}

impl WorkerRole {
    pub const fn trusted(self) -> bool {
        !matches!(self, Self::Sandbox)
    }
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
pub struct Reply<T = Value> {
    pub id: FrameId,
    #[serde(flatten)]
    pub body: ReplyBody<T>,
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(untagged, deny_unknown_fields)]
pub enum ReplyBody<T = Value> {
    Value { value: T },
    Error { error: String },
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(untagged, deny_unknown_fields)]
pub enum HostResult {
    Value {
        value: Value,
    },
    Error {
        error: String,
        #[serde(default, skip_serializing_if = "Option::is_none")]
        error_data: Option<Map<String, Value>>,
        #[serde(default, skip_serializing_if = "Option::is_none")]
        cancelled: Option<bool>,
    },
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
pub struct HostArguments {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub session: Option<Namespace>,
    pub args: Vec<Value>,
    pub kwargs: Option<Map<String, Value>>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub tool_args: Option<Vec<Value>>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub call_display: Option<String>,
}
