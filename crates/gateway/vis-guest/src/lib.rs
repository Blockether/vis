//! Portable guest wire. No system calls without the
//! `native` feature, which adds the host side of installed runtime packages
//! (`native`) and the process and file jail (`jail`).

#![cfg_attr(
    not(test),
    deny(
        clippy::unwrap_used,
        clippy::expect_used,
        clippy::panic,
        clippy::unreachable,
        clippy::string_slice
    )
)]

pub mod codec;
#[cfg(feature = "native")]
pub mod jail;
pub mod log;
#[cfg(feature = "native")]
pub mod native;
pub mod runtime;

use serde::{Deserialize, Serialize};
use serde_json::{Map, Value, json};
use std::num::NonZeroU64;

/// The two peers have separate ID sequences. An ID is not a block call ID.
pub type FrameId = NonZeroU64;

#[derive(Clone, Debug, Eq, Hash, PartialEq, Deserialize, Serialize)]
#[serde(transparent)]
pub struct Namespace(pub String);

#[derive(Clone, Debug, Eq, Hash, PartialEq, Deserialize, Serialize)]
#[serde(transparent)]
pub struct CallId(pub String);

/// The value of a host answer. It stays its type until the frame is written.
pub struct HostValue(Box<dyn Typed>);

trait Typed: Send {
    fn frame(&self, id: FrameId) -> Result<Vec<u8>, codec::Error>;
    fn json(&self) -> Value;
}

impl<T: Serialize + Send> Typed for T {
    fn frame(&self, id: FrameId) -> Result<Vec<u8>, codec::Error> {
        #[derive(Serialize)]
        struct Reply<'a, T> {
            id: FrameId,
            value: &'a T,
        }
        codec::encode(&Reply { id, value: self }, codec::Framing::Lines)
    }

    fn json(&self) -> Value {
        json!(self)
    }
}

impl HostValue {
    #[must_use]
    pub fn new(value: impl Serialize + Send + 'static) -> Self {
        Self(Box::new(value))
    }

    /// The reply to the request `id`, as one line.
    pub fn frame(&self, id: FrameId) -> Result<Vec<u8>, codec::Error> {
        self.0.frame(id)
    }

    #[must_use]
    pub fn json(&self) -> Value {
        self.0.json()
    }
}

impl std::fmt::Debug for HostValue {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("HostValue { .. }")
    }
}

#[derive(Debug)]
pub enum HostResult {
    Value {
        value: HostValue,
    },
    Error {
        error: String,
        error_data: Option<Map<String, Value>>,
    },
}

impl HostResult {
    #[must_use]
    pub fn value(value: impl Serialize + Send + 'static) -> Self {
        Self::Value {
            value: HostValue::new(value),
        }
    }
}
