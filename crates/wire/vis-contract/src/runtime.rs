//! The words that a runtime gives to the wire. `vis-gen` writes the types from
//! `contract/schema/runtime.json`.

use crate::{
    extensions::{CallableParameter, CallableParameterKind},
    steps::SourceSpan,
};
use serde::{Deserialize, Serialize};

include!("runtime_gen.rs");

/// A tool that a session can call.
#[derive(Clone, Debug, PartialEq)]
pub struct ToolBinding {
    pub tool: String,
    pub parameters: Vec<ToolParameter>,
    pub summary: String,
    /// The gateway answers this call itself, not an extension or an MCP server.
    pub is_built_in: bool,
}

/// A block to run.
#[derive(Clone, Debug, PartialEq)]
pub struct Eval {
    pub block: String,
    pub source: String,
}

/// What a block gave.
#[derive(Clone, Debug, PartialEq)]
pub struct Evaluation {
    pub stdout: String,
    pub error: Option<BlockFault>,
    pub settled: bool,
}

/// Why a block failed, as its runtime reports it.
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct BlockFault {
    pub code: String,
    pub message: String,
    /// The part of the source that failed.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub span: Option<SourceSpan>,
    /// The code outside the block that this part called.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub outside: Option<OutsideCode>,
}

impl BlockFault {
    /// A fault without a place.
    pub fn new(code: impl Into<String>, message: impl Into<String>) -> Self {
        Self {
            code: code.into(),
            message: message.into(),
            span: None,
            outside: None,
        }
    }
}

impl FileErrorEnvelope {
    pub fn new(kind: FileErrorKind, message: impl Into<String>) -> Self {
        Self {
            vis_file_error__: FileError {
                kind,
                message: message.into(),
            },
        }
    }
}

impl ToolParameter {
    /// An argument that a call gives by its place or by its name.
    pub fn new(name: impl Into<String>, required: bool) -> Self {
        Self {
            name: name.into(),
            kind: ToolParameterKind::PositionalOrKeyword,
            required,
        }
    }
}

impl From<&CallableParameter> for ToolParameter {
    fn from(argument: &CallableParameter) -> Self {
        Self {
            name: argument.name.clone(),
            kind: argument.kind.into(),
            required: argument.required,
        }
    }
}

impl From<CallableParameterKind> for ToolParameterKind {
    fn from(kind: CallableParameterKind) -> Self {
        match kind {
            CallableParameterKind::PositionalOnly => Self::PositionalOnly,
            CallableParameterKind::PositionalOrKeyword => Self::PositionalOrKeyword,
            CallableParameterKind::VarPositional => Self::VarPositional,
            CallableParameterKind::KeywordOnly => Self::KeywordOnly,
            CallableParameterKind::VarKeyword => Self::VarKeyword,
        }
    }
}
