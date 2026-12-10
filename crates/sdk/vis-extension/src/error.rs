use std::{fmt, io};

use serde::{Deserialize, Serialize};
use serde_json::Value;

pub type Result<T> = std::result::Result<T, Error>;

#[derive(Clone, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Fault {
    pub code: String,
    pub message: String,
    #[serde(
        default,
        skip_serializing_if = "Option::is_none",
        deserialize_with = "present"
    )]
    pub data: Option<Value>,
}

fn present<'de, D: serde::Deserializer<'de>>(
    input: D,
) -> std::result::Result<Option<Value>, D::Error> {
    Value::deserialize(input).map(Some)
}

impl fmt::Debug for Fault {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.debug_struct("Fault")
            .field("code", &self.code)
            .finish_non_exhaustive()
    }
}

#[derive(Debug)]
#[non_exhaustive]
pub enum Error {
    Remote(Box<Fault>),
    Handler(Box<Fault>),
    Transport(io::Error),
    Protocol(&'static str),
    Declaration(String),
    BadArguments,
    InvalidResult,
    Cancelled,
    Closed,
    Busy,
}

impl Error {
    pub fn fault(code: impl Into<String>, message: impl Into<String>, data: Option<Value>) -> Self {
        Self::Handler(Box::new(Fault {
            code: code.into(),
            message: message.into(),
            data,
        }))
    }

    pub(crate) fn into_fault(self) -> Fault {
        let code = match self {
            Self::Remote(fault) | Self::Handler(fault) => return *fault,
            Self::Cancelled => "cancelled",
            Self::BadArguments => "invalid-arguments",
            Self::InvalidResult => "invalid-result",
            Self::Busy => "pending_limit",
            Self::Protocol(_) => "protocol-mismatch",
            Self::Transport(_) | Self::Declaration(_) | Self::Closed => "worker-error",
        };
        Fault {
            code: code.into(),
            message: self.to_string(),
            data: None,
        }
    }
}

impl fmt::Display for Error {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Remote(fault) | Self::Handler(fault) => {
                write!(out, "Extension fault: {}", fault.code)
            }
            Self::Transport(error) => error.fmt(out),
            Self::Protocol(message) => out.write_str(message),
            Self::Declaration(message) => out.write_str(message),
            Self::BadArguments => out.write_str("The arguments do not match the handler's type."),
            Self::InvalidResult => out.write_str("The result does not match the wire type."),
            Self::Cancelled => out.write_str("The host cancelled this call."),
            Self::Closed => out.write_str("The extension call or connection is closed."),
            Self::Busy => out.write_str("Too many extension calls are pending."),
        }
    }
}

impl std::error::Error for Error {}

impl From<io::Error> for Error {
    fn from(error: io::Error) -> Self {
        Self::Transport(error)
    }
}
