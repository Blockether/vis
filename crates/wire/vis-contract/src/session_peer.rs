//! The frames between the gateway and the worker of a session:
//! `contract/schema/runtime-session.json`.
//!
//! The host sends a [`Request`] and gets an [`Answer`]. A running block sends [`Output`] and
//! [`Invoke`], and gets a [`Reply`]. These types are written by hand: they refuse each frame that
//! the schema refuses, which the generated types do not.

use crate::{package::Sha256, runtime::SessionTool, worker::MAX_ID};
use serde::{Deserialize, Serialize};

mod answer;
mod call;
pub mod context;
#[path = "session_peer_gen.rs"]
mod limits;
mod request;
#[cfg(test)]
mod tests;

pub use answer::{
    Answer, AnswerKind, CancelAnswer, CaptureAnswer, EvalAnswer, EvalStatus, HelloAnswer, Omission,
    Repair, read_fault,
};
pub use call::{Invoke, InvokeArgs, InvokeCancel, Output, Stream, arguments};
pub use request::{InterruptReason, Numbered, Reply, Request, Sink, Source};

/// The version of these frames.
pub const PROTOCOL: u8 = 2;
/// The feature of a peer that can keep its last tools when a configure has none.
pub const REUSE_TOOLS: &str = "reuse-tools";

/// The most bytes of a code, of the name of a tool and of the name of a codec.
const NAME_BYTES: usize = 128;
/// The most bytes of the name of a block or of a name in its state.
const LABEL_BYTES: usize = 1024;
/// The most bytes of a message for people.
const MESSAGE_BYTES: usize = 65_536;

/// The format in which a runtime saves its state.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct Codec {
    pub id: String,
    pub version: u64,
}

impl Codec {
    #[must_use]
    pub fn is_valid(&self) -> bool {
        holds(&self.id, NAME_BYTES) && is_id(self.version)
    }
}

/// The length and the digest of bytes that follow a frame.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct Seal {
    pub bytes: u64,
    pub sha256: Sha256,
}

macro_rules! limits {
    ($($name:ident),+) => {
        /// What one side can hold. The host offers its limits, and the peer selects at most these.
        #[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
        pub struct Limits { $(pub $name: usize),+ }

        impl Limits {
            /// The most that the contract allows.
            pub const MAX: Self = limits::MAX;

            /// Whether each limit is there and is at most the one of `offer`.
            #[must_use]
            pub const fn within(self, offer: Self) -> bool {
                $(self.$name != 0 && self.$name <= offer.$name)&&+
            }
        }
    }
}

limits!(
    frame_bytes,
    depth,
    source_inline_bytes,
    source_bytes,
    args_bytes,
    tool_result_bytes,
    pending_invokes,
    metadata_bytes,
    configure_bytes,
    display_bytes,
    state_bytes,
    output_bytes,
    output_events,
    output_event_bytes,
    pending_output_bytes,
    inbound_work_bytes
);

impl Default for Limits {
    fn default() -> Self {
        Self::MAX
    }
}

/// Whether a request, a block, a call or a revision can have this number.
#[must_use]
pub fn is_id(id: u64) -> bool {
    (1..=MAX_ID).contains(&id)
}

/// Whether each name is a feature that a hello can have.
#[must_use]
pub fn are_features(names: &[String]) -> bool {
    crate::package::unique(names, 32) && names.iter().all(|name| crate::package::valid_id(name))
}

/// A text with at least one byte and at most `most`.
fn holds(text: &str, most: usize) -> bool {
    !text.is_empty() && text.len() <= most
}

fn is_at_most(bytes: u64, most: usize) -> bool {
    usize::try_from(bytes).is_ok_and(|bytes| bytes <= most)
}

fn is_tool(tool: &SessionTool) -> bool {
    holds(&tool.id, NAME_BYTES)
        && !tool.path.is_empty()
        && tool.path.iter().all(|part| holds(part, NAME_BYTES))
        && tool
            .params
            .iter()
            .all(|param| holds(&param.name, NAME_BYTES))
        && tool
            .doc
            .as_ref()
            .is_none_or(|doc| doc.len() <= MESSAGE_BYTES)
}
