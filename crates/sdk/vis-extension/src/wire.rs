use serde::{Deserialize, Serialize};
use serde_json::{Map, Value};

use crate::{Error, Fault, Result};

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

#[derive(Debug, Deserialize)]
#[serde(rename_all = "snake_case", tag = "op", deny_unknown_fields)]
pub(crate) enum Request {
    Hello {
        protocol_version: u8,
        role: String,
        limits: Object,
    },
    Bind {
        package_dir: String,
        declaration: Object,
        implementation: String,
        prepared: Object,
    },
    Call {
        call: CallId,
        kind: Kind,
        target: String,
        arguments: Object,
        context: Object,
    },
    Cancel {
        call: CallId,
    },
    Stop,
}

#[derive(Debug, Clone, Copy, Deserialize)]
#[serde(rename_all = "snake_case")]
pub(crate) enum Kind {
    Tool,
    Callback,
}

pub(crate) fn take_id(frame: &mut Object) -> Result<u64> {
    frame
        .remove("id")
        .and_then(|id| id.as_u64())
        .filter(|id| (1..=MAX_ID).contains(id))
        .ok_or(Error::Protocol("Invalid frame ID."))
}

pub(crate) fn reply(frame: &mut Object) -> Result<Result<Value>> {
    if frame.len() == 1 {
        if let Some(value) = frame.remove("value") {
            return Ok(Ok(value));
        }
        if let Some(error) = frame.remove("error") {
            let fault: Fault = serde_json::from_value(error)
                .map_err(|_| Error::Protocol("Invalid host fault."))?;
            if valid_name(&fault.code)
                && !fault.message.trim().is_empty()
                && fault.message.chars().count() <= MESSAGE_CHARS
            {
                return Ok(Err(Error::Remote(Box::new(fault))));
            }
        }
    }
    Err(Error::Protocol("Invalid reply envelope."))
}

/// What this worker sends to the host.
#[derive(Serialize)]
#[serde(untagged)]
pub(crate) enum Outgoing<'a> {
    Value {
        id: u64,
        value: Value,
    },
    Error {
        id: u64,
        error: Fault,
    },
    HostCall {
        id: u64,
        op: HostCall,
        call: &'a CallId,
        service: &'a str,
        payload: Value,
    },
}

/// The operation that a worker can ask of the host.
#[derive(Serialize)]
#[serde(rename_all = "snake_case")]
pub(crate) enum HostCall {
    HostCall,
}

pub(crate) fn response(id: u64, result: Result<Value>) -> Outgoing<'static> {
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
        let mut frame = json!(response(7, Err(error)));
        let row = frame.as_object_mut().unwrap();
        assert_eq!(take_id(row).unwrap(), 7);
        let Err(Error::Remote(fault)) = reply(row).expect("valid fault envelope") else {
            panic!("expected a fault")
        };
        *fault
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
        let mut invalid = json!({"error":{"code":code,"message":format!("{message}!")}});
        assert!(reply(invalid.as_object_mut().unwrap()).is_err());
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
