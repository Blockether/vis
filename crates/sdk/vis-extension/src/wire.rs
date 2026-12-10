use serde::Deserialize;
use serde_json::{Map, Value, json};

use crate::{Error, Fault, Result};

pub(crate) const VERSION: u64 = 1;
pub(crate) const MAX_ID: u64 = (1 << 53) - 1;
pub(crate) type Object = Map<String, Value>;

#[derive(Clone, Debug, Deserialize, serde::Serialize, PartialEq, Eq, Hash)]
#[serde(untagged)]
pub(crate) enum CallId {
    Text(String),
    Integer(u64),
}

impl CallId {
    pub(crate) fn valid(&self) -> bool {
        match self {
            Self::Text(text) => !text.trim().is_empty() && text.chars().count() <= 256,
            Self::Integer(id) => (1..=MAX_ID).contains(id),
        }
    }
}

#[derive(Debug, Deserialize)]
#[serde(rename_all = "snake_case", tag = "op", deny_unknown_fields)]
pub(crate) enum Request {
    Hello {
        protocol_version: u64,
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
            if !fault.code.trim().is_empty()
                && fault.code.chars().count() <= 256
                && !fault.message.trim().is_empty()
                && fault.message.chars().count() <= 4096
            {
                return Ok(Err(Error::Remote(Box::new(fault))));
            }
        }
    }
    Err(Error::Protocol("Invalid reply envelope."))
}

pub(crate) fn response(id: u64, result: Result<Value>) -> Value {
    match result {
        Ok(value) => json!({"id": id, "value": value}),
        Err(error) => json!({"id": id, "error": error.into_fault()}),
    }
}
