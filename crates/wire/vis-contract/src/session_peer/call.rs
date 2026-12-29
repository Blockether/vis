//! What a running block sends.

use super::{Limits, NAME_BYTES, Seal, answer::is_place, holds, is_at_most, is_id};
use crate::{open::Object, services::Arguments};
use serde::Deserialize;
use serde_json::Value;
use std::ops::Range;

/// Text that a block wrote. The numbers of both streams together count from one.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Output {
    pub eval: u64,
    pub seq: u64,
    pub stream: Stream,
    pub text: String,
}

/// Which stream a block wrote. An identifier takes only a text, not a map with one key.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq)]
#[serde(variant_identifier, rename_all = "snake_case")]
pub enum Stream {
    Stdout,
    Stderr,
}

/// A call of a tool by a running block.
#[derive(Clone, Debug, PartialEq)]
pub struct Invoke {
    pub id: u64,
    pub eval: u64,
    pub revision: u64,
    pub tool: String,
    pub args: InvokeArgs,
    /// The bytes of the source that hold the gist of a fold, as the peer saw them.
    pub fold_span: Option<Range<usize>>,
}

/// The arguments of a call.
#[derive(Clone, Debug, PartialEq)]
pub enum InvokeArgs {
    Inline(Arguments),
    /// The JSON of `args` follows as bytes with this seal.
    Blob {
        seal: Seal,
        kwargs: Option<Object>,
    },
}

/// The block does not wait for a call any more.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct InvokeCancel {
    pub id: u64,
    pub eval: u64,
    pub call: u64,
}

impl Output {
    #[must_use]
    pub fn is_valid(&self) -> bool {
        is_id(self.eval)
            && self.seq != 0
            && is_at_most(self.seq, Limits::MAX.output_events)
            && self.text.len() <= Limits::MAX.output_event_bytes
    }
}

impl Invoke {
    #[must_use]
    pub fn is_valid(&self) -> bool {
        is_id(self.id)
            && is_id(self.eval)
            && is_id(self.revision)
            && holds(&self.tool, NAME_BYTES)
            && self.args.is_valid()
            && self
                .fold_span
                .as_ref()
                .is_none_or(|span| is_place(span.start) && is_place(span.end))
    }
}

impl InvokeArgs {
    fn is_valid(&self) -> bool {
        match self {
            Self::Inline(_) => true,
            Self::Blob { seal, .. } => {
                seal.bytes != 0 && is_at_most(seal.bytes, Limits::MAX.args_bytes)
            }
        }
    }
}

impl InvokeCancel {
    #[must_use]
    pub fn is_valid(&self) -> bool {
        is_id(self.id) && is_id(self.eval) && is_id(self.call)
    }
}

/// The arguments of a call: `args` has them by name or by place. Only the places can have `kwargs`
/// beside them.
#[must_use]
pub fn arguments(args: Value, kwargs: Option<Object>) -> Option<Arguments> {
    match (args, kwargs) {
        (Value::Object(named), None) => Some(named.into()),
        (Value::Array(positional), kwargs) => Some(Arguments {
            positional,
            named: kwargs.unwrap_or_default(),
        }),
        _ => None,
    }
}
