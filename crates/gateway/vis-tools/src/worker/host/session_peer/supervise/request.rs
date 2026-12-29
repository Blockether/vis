//! The requests of the host, and its answers to the invokes of the peer.

use super::{
    InterruptReason,
    bulk::Seal,
    wire::{self, Codec, Definition, Limits},
};
use serde::Serialize;
use serde_json::Value;
use std::io;
use vis_contract::{package::Role, runtime::SessionTool, worker::Fault};

/// The version of the frames in this module.
pub(super) const PROTOCOL: u8 = 2;

/// What the host asks the peer to do.
#[derive(Serialize)]
#[serde(tag = "op", rename_all = "snake_case")]
pub(super) enum Request<'a> {
    Hello {
        protocol_version: u8,
        role: Role,
        limits: Limits,
        features: &'a [String],
    },
    Configure {
        revision: u64,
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
        source: &'a Seal,
        codec: &'a Codec,
    },
    Shutdown {},
}

/// The code of an eval.
#[derive(Serialize)]
#[serde(rename_all = "snake_case")]
pub(super) enum Source<'a> {
    Text(&'a str),
    /// The code follows as bytes with this seal.
    Blob(Seal),
}

/// Where a capture goes.
#[derive(Serialize)]
pub(super) struct Sink {
    pub(super) max_bytes: u64,
}

/// The answer to an invoke of the peer.
#[derive(Serialize)]
#[serde(rename_all = "snake_case")]
pub(super) enum Answer<'a> {
    Value(&'a Value),
    /// The value follows as bytes with this seal.
    ValueBlob(Seal),
    Error(&'a Fault),
}

#[derive(Serialize)]
struct Numbered<'a, T> {
    id: u64,
    #[serde(flatten)]
    body: &'a T,
}

impl Request<'_> {
    /// The definition of the request in the contract.
    const fn definition(&self) -> Definition {
        match self {
            Self::Hello { .. } => Definition::Hello,
            Self::Configure { .. } => Definition::Configure,
            Self::Eval { .. } => Definition::Eval,
            Self::Interrupt { .. } => Definition::Interrupt,
            Self::Capture { .. } => Definition::Capture,
            Self::Restore { .. } => Definition::Restore,
            Self::Shutdown {} => Definition::Shutdown,
        }
    }

    /// The definition of its answer.
    pub(super) const fn reply(&self) -> Definition {
        match self {
            Self::Hello { .. } => Definition::HelloReply,
            Self::Eval { .. } => Definition::EvalReply,
            Self::Interrupt { .. } => Definition::CancelReply,
            Self::Capture { .. } => Definition::CaptureReply,
            Self::Configure { .. } | Self::Restore { .. } | Self::Shutdown {} => Definition::Ack,
        }
    }

    /// The checked frame.
    pub(super) fn encode(&self, id: u64, limits: Limits) -> io::Result<Vec<u8>> {
        let frame = serde_json::to_value(Numbered { id, body: self })?;
        let bytes = if matches!(self, Self::Configure { .. }) {
            wire::encode_configure(&frame, limits)?
        } else {
            wire::encode(&frame, limits)?
        };
        wire::validate(self.definition(), &frame)?;
        Ok(bytes)
    }
}

impl Answer<'_> {
    pub(super) fn encode(&self, id: u64, limits: Limits) -> io::Result<Vec<u8>> {
        let frame = serde_json::to_value(Numbered { id, body: self })?;
        if matches!(self, Self::ValueBlob(_)) {
            wire::validate(Definition::InvokeBlobReply, &frame)?;
        }
        wire::encode(&frame, limits)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    fn sent(request: &Request<'_>) -> Value {
        serde_json::from_slice(&request.encode(7, Limits::default()).unwrap()).unwrap()
    }

    #[test]
    fn each_request_has_the_frame_of_the_contract() {
        let limits = Limits::default();
        let seal = Seal {
            bytes: 3,
            sha256: "a".repeat(64),
        };
        let codec = Codec {
            id: "pickle".into(),
            version: 1,
        };
        let context = json!({"cwd":"/work"});
        let tools = [SessionTool::new(
            "a.b".into(),
            vec!["a".into()],
            Vec::new(),
            false,
        )];
        let requests = [
            (
                Request::Hello {
                    protocol_version: PROTOCOL,
                    role: Role::Session,
                    limits,
                    features: &["reuse-tools".into()],
                },
                json!({"id":7,"op":"hello","protocol_version":2,"role":"session","limits":limits,
                    "features":["reuse-tools"]}),
            ),
            (
                Request::Configure {
                    revision: 2,
                    context: &context,
                    tools: Some(&tools),
                },
                json!({"id":7,"op":"configure","revision":2,"context":context,
                    "tools":[{"id":"a.b","path":["a"],"params":[],"is_built_in":false}]}),
            ),
            (
                Request::Configure {
                    revision: 3,
                    context: &context,
                    tools: None,
                },
                json!({"id":7,"op":"configure","revision":3,"context":context}),
            ),
            (
                Request::Eval {
                    revision: 1,
                    source: Source::Text("1"),
                    name: Some("block"),
                },
                json!({"id":7,"op":"eval","revision":1,"source":{"text":"1"},"name":"block"}),
            ),
            (
                Request::Eval {
                    revision: 1,
                    source: Source::Blob(seal.clone()),
                    name: None,
                },
                json!({"id":7,"op":"eval","revision":1,"source":{"blob":seal}}),
            ),
            (
                Request::Interrupt {
                    eval: 5,
                    reason: InterruptReason::Deadline,
                },
                json!({"id":7,"op":"interrupt","eval":5,"reason":"deadline"}),
            ),
            (
                Request::Capture {
                    sink: Sink { max_bytes: 9 },
                },
                json!({"id":7,"op":"capture","sink":{"max_bytes":9}}),
            ),
            (
                Request::Restore {
                    source: &seal,
                    codec: &codec,
                },
                json!({"id":7,"op":"restore","source":seal,"codec":{"id":"pickle","version":1}}),
            ),
            (Request::Shutdown {}, json!({"id":7,"op":"shutdown"})),
        ];
        for (request, frame) in requests {
            assert_eq!(sent(&request), frame);
        }
    }
}
