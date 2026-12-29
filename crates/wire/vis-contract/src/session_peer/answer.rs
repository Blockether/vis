//! What the peer answers to a request of the host.

use super::{Codec, LABEL_BYTES, Limits, MESSAGE_BYTES, NAME_BYTES, PROTOCOL, are_features, holds};
use crate::{
    package::Role,
    runtime::{BlockFault, OutsideCode},
    strict,
    worker::{Fault, MAX_ID},
};
use serde::{Deserialize, Serialize};
use serde_json::Value;

/// Which answer a request gets.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum AnswerKind {
    Done,
    Hello,
    Eval,
    Cancel,
    Capture,
}

/// The value that a peer answers.
#[derive(Debug, PartialEq)]
pub enum Answer {
    /// The peer did what the request says, and has nothing to tell.
    Done,
    Hello(HelloAnswer),
    Eval(Box<EvalAnswer>),
    Cancel(CancelAnswer),
    Capture(CaptureAnswer),
}

/// What the peer selects from the offer of the host.
#[derive(Debug, Deserialize, PartialEq)]
pub struct HelloAnswer {
    protocol_version: u8,
    role: Role,
    pub limits: Limits,
    pub features: Vec<String>,
    pub codec: Codec,
}

/// How a block ended, and what it gave.
#[derive(Debug, Deserialize, PartialEq)]
pub struct EvalAnswer {
    pub status: EvalStatus,
    /// The peer can run the next block with the names of this session.
    pub reusable: bool,
    /// The number of the last output of the block.
    pub last_seq: u64,
    /// The peer left out a part of the output.
    pub truncated: bool,
    /// The value of the block, as it came.
    #[serde(skip)]
    pub value: Option<Value>,
    /// The value as the runtime prints it.
    pub display: Option<String>,
    pub fault: Option<BlockFault>,
    pub repair: Option<Repair>,
}

#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq)]
#[serde(rename_all = "snake_case")]
pub enum EvalStatus {
    Ok,
    Error,
    Interrupted,
}

/// The bytes of a source that the runtime replaced before it ran, and the new text.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq)]
pub struct Repair {
    pub start: usize,
    pub end: usize,
    pub text: String,
}

/// Whether the call was still running. The host answers this to a cancel of the peer too.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum CancelAnswer {
    Accepted,
    AlreadyDone,
}

/// What the captured state does not have.
#[derive(Debug, Deserialize, PartialEq)]
pub struct CaptureAnswer {
    pub omissions: Vec<Omission>,
}

/// A name of the session that a capture left out.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq)]
pub struct Omission {
    pub name: String,
    pub reason: String,
}

/// An answer without a fact.
#[derive(Deserialize)]
#[expect(
    clippy::empty_structs_with_brackets,
    reason = "The brackets make the reader take an empty object, not null"
)]
struct Done {}

impl AnswerKind {
    /// Read the value of an answer. `None` for one that the contract does not allow.
    #[must_use]
    pub fn read(self, value: Value) -> Option<Answer> {
        match self {
            Self::Done => strict::read(value).ok().map(|Done {}| Answer::Done),
            Self::Hello => read(value, HelloAnswer::is_valid).map(Answer::Hello),
            Self::Eval => EvalAnswer::read(value).map(|answer| Answer::Eval(Box::new(answer))),
            Self::Cancel => strict::read(value).ok().map(Answer::Cancel),
            Self::Capture => read(value, CaptureAnswer::is_valid).map(Answer::Capture),
        }
    }
}

fn read<T: for<'de> Deserialize<'de>>(value: Value, is_valid: fn(&T) -> bool) -> Option<T> {
    strict::read(value).ok().filter(is_valid)
}

/// Read why the peer refused a request.
#[must_use]
pub fn read_fault(error: Value) -> Option<Fault> {
    let (data, error) = without(error, "data")?;
    let mut fault: Fault = read(error, Fault::is_session_fault)?;
    fault.data = data.filter(|data| !data.is_null());
    Some(fault)
}

impl Fault {
    /// Whether a session frame can have it.
    #[must_use]
    pub fn is_session_fault(&self) -> bool {
        holds(&self.code, NAME_BYTES) && holds(&self.message, MESSAGE_BYTES)
    }
}

/// Take an open field out of an object. A derived reader builds each map and list of it again, and
/// it makes a number of a map with the private key of `serde_json`.
fn without(value: Value, name: &str) -> Option<(Option<Value>, Value)> {
    let Value::Object(mut fields) = value else {
        return None;
    };
    Some((fields.remove(name), Value::Object(fields)))
}

impl HelloAnswer {
    fn is_valid(&self) -> bool {
        self.protocol_version == PROTOCOL
            && self.role == Role::Session
            && self.limits.within(Limits::MAX)
            && are_features(&self.features)
            && self.codec.is_valid()
    }
}

impl CaptureAnswer {
    fn is_valid(&self) -> bool {
        self.omissions.iter().all(|omission| {
            holds(&omission.name, LABEL_BYTES) && holds(&omission.reason, MESSAGE_BYTES)
        })
    }
}

impl EvalAnswer {
    fn read(answer: Value) -> Option<Self> {
        let (value, answer) = without(answer, "value")?;
        let answer = read(answer, Self::is_valid)?;
        Some(Self { value, ..answer })
    }

    fn is_valid(&self) -> bool {
        let events = Limits::MAX.output_events;
        usize::try_from(self.last_seq).is_ok_and(|last| last <= events)
            && self
                .display
                .as_ref()
                .is_none_or(|display| display.len() <= Limits::MAX.display_bytes)
            && self.fault.as_ref().is_none_or(is_block_fault)
            && self.repair.as_ref().is_none_or(Repair::is_valid)
    }
}

impl Repair {
    fn is_valid(&self) -> bool {
        is_place(self.start) && is_place(self.end) && self.text.len() <= Limits::MAX.source_bytes
    }
}

/// A place in a source that each side reads exactly.
pub(super) fn is_place(at: impl TryInto<u64>) -> bool {
    at.try_into().is_ok_and(|at| at <= MAX_ID)
}

fn is_block_fault(fault: &BlockFault) -> bool {
    let span = fault.span.as_ref();
    holds(&fault.code, NAME_BYTES)
        && holds(&fault.message, MESSAGE_BYTES)
        && span.is_none_or(|span| is_place(span.start) && is_place(span.end))
        && fault.outside.as_ref().is_none_or(is_outside_code)
}

fn is_outside_code(code: &OutsideCode) -> bool {
    // This part of the schema counts letters, not bytes.
    let holds = |text: &str, most| text.len() <= most || text.chars().count() <= most;
    let named = |text: &Option<String>, most| {
        text.as_ref()
            .is_none_or(|text| !text.is_empty() && holds(text, most))
    };
    named(&code.name, 1024)
        && named(&code.path, 4096)
        && holds(&code.text, 4096)
        && code.start_line != 0
        && code.line != 0
}
