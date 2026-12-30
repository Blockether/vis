use serde::{
    Deserialize, Deserializer, Serialize,
    de::{IgnoredAny, IntoDeserializer},
};
use serde_json::{Map, Value};
use vis_contract::{foreign, worker::HostService};

use crate::{Error, Fault, Result, frame};

pub(crate) const MAX_ID: u64 = (1 << 53) - 1;
const NAME_CHARS: usize = 256;
const MESSAGE_CHARS: usize = 4096;
/// A long message keeps its head, an ellipsis and its tail.
const HEAD_CHARS: usize = MESSAGE_CHARS / 2;
const TAIL_CHARS: usize = MESSAGE_CHARS - HEAD_CHARS - 1;
pub(crate) type Object = Map<String, Value>;

fn valid_name(value: &str) -> bool {
    !value.trim().is_empty() && value.chars().count() <= NAME_CHARS
}

#[derive(Clone, Debug, Deserialize, Serialize, PartialEq, Eq, Hash)]
#[serde(untagged)]
pub(crate) enum CallId {
    Text(String),
    Integer(u64),
}

impl CallId {
    pub(crate) fn valid(&self) -> bool {
        match self {
            Self::Text(text) => valid_name(text),
            Self::Integer(id) => (1..=MAX_ID).contains(id),
        }
    }
}

/// An operation that the host asks for.
#[derive(Clone, Copy, Debug, Deserialize)]
#[serde(rename_all = "snake_case")]
pub(crate) enum Op {
    Hello,
    Bind,
    Call,
    Cancel,
    Stop,
    #[serde(other)]
    Unknown,
}

/// What tells the frames of the host apart. A frame without an operation is a reply.
#[derive(Debug, Default, Deserialize)]
#[serde(default)]
pub(crate) struct Head {
    #[serde(deserialize_with = "foreign::count")]
    id: Option<u64>,
    #[serde(deserialize_with = "operation")]
    pub(crate) op: Option<Op>,
    /// A frame for a worker that serves more than one package.
    #[serde(rename = "package", deserialize_with = "is_there")]
    pub(crate) has_package: bool,
}

impl Head {
    pub(crate) fn read(line: &str) -> Result<Self> {
        let head = foreign::read(line).map_err(|_| frame::invalid(frame::INVALID_JSON))?;
        if !line.trim_start().starts_with('{') {
            return Err(frame::invalid(frame::NO_OBJECT).into());
        }
        Ok(head)
    }

    pub(crate) fn id(&self) -> Result<u64> {
        let id = self.id.filter(|id| (1..=MAX_ID).contains(id));
        id.ok_or(Error::Protocol("Invalid frame ID."))
    }
}

fn operation<'de, D: Deserializer<'de>>(from: D) -> std::result::Result<Option<Op>, D::Error> {
    let name = foreign::text(from)?;
    Op::deserialize(name.into_deserializer()).map(Some)
}

fn is_there<'de, D: Deserializer<'de>>(from: D) -> std::result::Result<bool, D::Error> {
    IgnoredAny::deserialize(from).map(|_| true)
}

#[derive(Debug, Deserialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct Hello {
    #[serde(rename = "id")]
    _id: IgnoredAny,
    #[serde(rename = "op")]
    _op: IgnoredAny,
    pub(crate) protocol_version: u8,
    pub(crate) role: String,
    pub(crate) limits: Object,
}

#[derive(Debug, Deserialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct Bind {
    #[serde(rename = "id")]
    _id: IgnoredAny,
    #[serde(rename = "op")]
    _op: IgnoredAny,
    pub(crate) package_dir: String,
    pub(crate) declaration: Object,
    pub(crate) implementation: String,
    #[serde(rename = "prepared")]
    _prepared: Object,
}

#[derive(Debug, Deserialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct Call {
    #[serde(rename = "id")]
    _id: IgnoredAny,
    #[serde(rename = "op")]
    _op: IgnoredAny,
    pub(crate) call: CallId,
    pub(crate) kind: Kind,
    pub(crate) target: String,
    pub(crate) arguments: Object,
    pub(crate) context: Object,
}

#[derive(Debug, Deserialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct Cancel {
    #[serde(rename = "id")]
    _id: IgnoredAny,
    #[serde(rename = "op")]
    _op: IgnoredAny,
    pub(crate) call: CallId,
}

#[derive(Debug)]
pub(crate) enum Request {
    Hello(Hello),
    Bind(Bind),
    Call(Call),
    Cancel(Cancel),
    Stop,
}

impl Request {
    /// None when the frame does not have exactly the keys of its operation.
    pub(crate) fn read(op: Op, line: &str) -> Option<Self> {
        let request = match op {
            Op::Hello => serde_json::from_str(line).map(Self::Hello),
            Op::Bind => serde_json::from_str(line).map(Self::Bind),
            Op::Call => serde_json::from_str(line).map(Self::Call),
            Op::Cancel => serde_json::from_str(line).map(Self::Cancel),
            Op::Stop => Ok(Self::Stop),
            Op::Unknown => return None,
        };
        request.ok()
    }
}

#[derive(Debug, Clone, Copy, Deserialize)]
#[serde(rename_all = "snake_case")]
pub(crate) enum Kind {
    Tool,
    Callback,
}

/// The keys of a reply. The call that waits for it reads the value itself.
#[derive(Default, Deserialize)]
#[serde(default, deny_unknown_fields)]
struct Reply {
    #[serde(rename = "id")]
    _id: IgnoredAny,
    #[serde(rename = "value", deserialize_with = "is_there")]
    has_value: bool,
    #[serde(rename = "error", deserialize_with = "is_there")]
    has_error: bool,
}

/// The fault of a reply that has one.
#[derive(Deserialize)]
struct Refused {
    error: Fault,
}

/// The value of a reply that has one.
#[derive(Deserialize)]
pub(crate) struct Answer<T> {
    pub(crate) value: T,
}

/// Check the envelope of a reply. The answer is the fault of the host, if there is one.
pub(crate) fn reply(line: &str) -> Result<Option<Fault>> {
    const INVALID: Error = Error::Protocol("Invalid reply envelope.");
    let reply: Reply = serde_json::from_str(line).map_err(|_| INVALID)?;
    if reply.has_value == reply.has_error {
        return Err(INVALID);
    }
    if reply.has_value {
        return Ok(None);
    }
    let Refused { error: fault } =
        serde_json::from_str(line).map_err(|_| Error::Protocol("Invalid host fault."))?;
    let is_valid = valid_name(&fault.code)
        && !fault.message.trim().is_empty()
        && fault.message.chars().count() <= MESSAGE_CHARS;
    is_valid.then_some(Some(fault)).ok_or(INVALID)
}

/// What this worker sends to the host.
#[derive(Serialize)]
#[serde(untagged)]
pub(crate) enum Outgoing {
    Value { id: u64, value: Value },
    Error { id: u64, error: Fault },
}

/// A question of this worker to a service of the host.
#[derive(Serialize)]
pub(crate) struct HostCall<'a, P> {
    pub(crate) id: u64,
    pub(crate) op: HostOp,
    pub(crate) call: &'a CallId,
    pub(crate) service: HostService,
    pub(crate) payload: P,
}

/// The operation that a worker can ask of the host.
#[derive(Serialize)]
#[serde(rename_all = "snake_case")]
pub(crate) enum HostOp {
    HostCall,
}

pub(crate) fn response(id: u64, result: Result<Value>) -> Outgoing {
    match result {
        Ok(value) => Outgoing::Value { id, value },
        Err(error) => Outgoing::Error {
            id,
            error: outgoing_fault(error),
        },
    }
}

// Keep the diagnosis and the last lines of a tool log within the wire limit.
fn outgoing_fault(error: Error) -> Fault {
    let mut fault = error.into_fault();
    if !valid_name(&fault.code) {
        fault.code = "worker-error".into();
    }
    let message = &fault.message;
    let len = message.chars().count();
    if message.trim().is_empty() {
        fault.message = "The extension failed without a message.".into();
    } else if len > MESSAGE_CHARS {
        fault.message = message
            .chars()
            .take(HEAD_CHARS)
            .chain(['…'])
            .chain(message.chars().skip(len.saturating_sub(TAIL_CHARS)))
            .collect();
    }
    fault
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    fn sent_fault(error: Error) -> Fault {
        let line = serde_json::to_string(&response(7, Err(error))).unwrap();
        let head = Head::read(&line).unwrap();
        assert!(head.op.is_none());
        assert_eq!(head.id().unwrap(), 7);
        let fault = reply(&line).expect("valid fault envelope");
        fault.expect("a fault")
    }

    #[test]
    fn long_handler_fault_keeps_the_cause_and_end_of_the_log() {
        let message = format!("build failed\n{}\nmissing input", "🦀".repeat(8192));
        let data = json!({"exit":101});
        let fault = sent_fault(Error::fault("build", message, Some(data.clone())));
        assert_eq!(fault.code, "build");
        assert_eq!(fault.data, Some(data));
        assert_eq!(fault.message.chars().count(), 4096);
        assert!(fault.message.starts_with("build failed\n🦀"));
        assert!(fault.message.ends_with("🦀\nmissing input"));
    }

    #[test]
    fn fault_limits_count_characters_and_leave_valid_text_unchanged() {
        let code = "ą".repeat(256);
        let message = "🦀".repeat(4096);
        let fault = sent_fault(Error::fault(&code, &message, None));
        assert_eq!(fault.code, code);
        assert_eq!(fault.message, message);
        let long = json!({"id":1,"error":{"code":code,"message":format!("{message}!")}});
        assert!(reply(&long.to_string()).is_err());
    }

    #[test]
    fn invalid_fault_text_gets_a_valid_fallback() {
        for code in [" ".to_owned(), "x".repeat(257)] {
            let fault = sent_fault(Error::fault(code, "diagnostic", None));
            assert_eq!(fault.code, "worker-error");
            assert_eq!(fault.message, "diagnostic");
        }
        let fault = sent_fault(Error::fault("build", "\t \n", None));
        assert_eq!(fault.code, "build");
        assert!(!fault.message.trim().is_empty());
    }
}
