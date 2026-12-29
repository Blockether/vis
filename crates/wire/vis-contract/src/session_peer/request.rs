//! What the host sends.

use super::{
    AnswerKind, Codec, LABEL_BYTES, Limits, PROTOCOL, Seal, are_features, context, holds,
    is_at_most, is_id, is_tool,
};
use crate::{package::Role, runtime::SessionTool, worker::Fault};
use serde::Serialize;
use serde_json::Value;

/// What the host asks the peer to do.
#[derive(Debug, Serialize)]
#[serde(tag = "op", rename_all = "snake_case")]
pub enum Request<'a> {
    Hello {
        protocol_version: u8,
        role: Role,
        limits: Limits,
        features: &'a [String],
    },
    Configure {
        revision: u64,
        /// The session as code in a block sees it.
        context: &'a Value,
        /// Absent when the peer keeps its last tools.
        #[serde(skip_serializing_if = "Option::is_none")]
        tools: Option<&'a [SessionTool]>,
    },
    Eval {
        revision: u64,
        source: Source<'a>,
        #[serde(skip_serializing_if = "Option::is_none")]
        name: Option<&'a str>,
    },
    Interrupt {
        eval: u64,
        reason: InterruptReason,
    },
    Capture {
        sink: Sink,
    },
    Restore {
        source: Seal,
        codec: &'a Codec,
    },
    Shutdown {},
}

/// The code of an eval.
#[derive(Debug, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum Source<'a> {
    Text(&'a str),
    /// The code follows as bytes with this seal.
    Blob(Seal),
}

/// Where a capture goes.
#[derive(Clone, Copy, Debug, Serialize)]
pub struct Sink {
    pub max_bytes: u64,
}

/// Why the host stops an eval.
#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum InterruptReason {
    User,
    Deadline,
    Stop,
}

/// The answer of the host to an invoke of the peer.
#[derive(Debug, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum Reply<'a, T> {
    Value(&'a T),
    /// The value follows as bytes with this seal.
    ValueBlob(Seal),
    Error(&'a Fault),
}

/// A request or a reply with its ID.
#[derive(Debug, Serialize)]
pub struct Numbered<'a, T> {
    pub id: u64,
    #[serde(flatten)]
    pub body: &'a T,
}

impl Request<'_> {
    /// What the peer answers.
    #[must_use]
    pub const fn answer(&self) -> AnswerKind {
        match self {
            Self::Hello { .. } => AnswerKind::Hello,
            Self::Eval { .. } => AnswerKind::Eval,
            Self::Interrupt { .. } => AnswerKind::Cancel,
            Self::Capture { .. } => AnswerKind::Capture,
            Self::Configure { .. } | Self::Restore { .. } | Self::Shutdown {} => AnswerKind::Done,
        }
    }

    /// Whether the contract allows the request.
    #[must_use]
    pub fn is_valid(&self) -> bool {
        match self {
            Self::Hello {
                protocol_version,
                role,
                limits,
                features,
            } => {
                *protocol_version == PROTOCOL
                    && *role == Role::Session
                    && limits.within(Limits::MAX)
                    && are_features(features)
            }
            Self::Configure {
                revision,
                context,
                tools,
            } => {
                is_id(*revision)
                    && context::is_valid(context)
                    && tools.is_none_or(|tools| tools.iter().all(is_tool))
            }
            Self::Eval {
                revision,
                source,
                name,
            } => {
                is_id(*revision)
                    && source.is_valid()
                    && name.is_none_or(|name| holds(name, LABEL_BYTES))
            }
            Self::Interrupt { eval, .. } => is_id(*eval),
            Self::Capture { sink } => {
                sink.max_bytes != 0 && is_at_most(sink.max_bytes, Limits::MAX.state_bytes)
            }
            Self::Restore { source, codec } => {
                is_at_most(source.bytes, Limits::MAX.state_bytes) && codec.is_valid()
            }
            Self::Shutdown {} => true,
        }
    }
}

impl Source<'_> {
    fn is_valid(&self) -> bool {
        match self {
            Self::Text(text) => text.len() <= Limits::MAX.source_inline_bytes,
            Self::Blob(seal) => is_at_most(seal.bytes, Limits::MAX.source_bytes),
        }
    }
}
