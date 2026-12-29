//! Why a service gave no answer.

use std::fmt;
use vis_contract::runtime::FileErrorKind;

/// A refused or failed call. A runtime raises a `kind` as the file error of its language.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Error {
    pub kind: Option<FileErrorKind>,
    pub message: String,
}

impl Error {
    pub fn file(kind: FileErrorKind, message: impl Into<String>) -> Self {
        Self {
            kind: Some(kind),
            message: message.into(),
        }
    }

    pub fn tool(message: impl Into<String>) -> Self {
        Self {
            kind: None,
            message: message.into(),
        }
    }

    pub fn changed(display: &str) -> Self {
        Self::file(
            FileErrorKind::RuntimeError,
            format!("{display}: file changed during the call; no edit was written."),
        )
    }
}

impl fmt::Display for Error {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.write_str(&self.message)
    }
}

impl std::error::Error for Error {}
