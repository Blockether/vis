//! The worker's capture body and the host's block outcome are distinct.

use serde::{Deserialize, Deserializer, Serialize};
use serde_json::{Map, Value};

// A null is allowed, but a missing `error` is not a block result.
fn nullable<'de, D: Deserializer<'de>, T: Deserialize<'de>>(d: D) -> Result<Option<T>, D::Error> {
    Option::deserialize(d)
}

#[derive(Clone, Debug, Eq, PartialEq, Deserialize, Serialize)]
pub struct PythonCapture {
    /// Both Python streams, in write order, unless stderr stays with the CLI.
    pub stdout: String,
    #[serde(deserialize_with = "nullable")]
    pub error: Option<String>,
}

impl PythonCapture {
    pub fn into_result(self, duration_ms: u64) -> BlockResult {
        BlockResult {
            stdout: (!self.stdout.trim().is_empty()).then_some(self.stdout),
            error: self.error.map(|message| BlockError {
                message,
                ..BlockError::default()
            }),
            duration_ms,
            ..BlockResult::default()
        }
    }
}

#[derive(Clone, Debug, Default, PartialEq, Deserialize, Serialize)]
pub struct BlockResult {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub stdout: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub stderr: Option<String>,
    /// Python model blocks discard the final expression. Only value-based runs set this.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub value: Option<Value>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub error: Option<BlockError>,
    pub duration_ms: u64,
}

#[derive(Clone, Debug, Default, PartialEq, Deserialize, Serialize)]
pub struct BlockError {
    pub message: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub traceback: Option<Traceback>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub error_data: Option<Map<String, Value>>,
}

/// The array returned by Python's `__vis_err_pos_now__()`. Lines start at 1;
/// columns count UTF-8 bytes from 0. Helper frames are outermost first.
#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
pub struct Traceback(
    pub Option<u64>,
    pub Option<u64>,
    pub Option<u64>,
    pub Vec<HelperFrame>,
);

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(untagged, deny_unknown_fields)]
pub enum HelperFrame {
    Frame {
        name: String,
        line: u64,
        col: Option<u64>,
        end_col: Option<u64>,
        text: String,
        repeats: u64,
    },
    Omitted {
        omitted: u64,
    },
}

pub const LATE_OUTPUT_LIMIT: usize = 65_536;
pub const BABASHKA_OUTPUT_LIMIT: usize = 65_536;
pub const BABASHKA_ENCODED_CHUNK_LIMIT: usize = 8_192;

/// Loss recovery only. Native Python partial output is uncapped. Babashka
/// keeps a prefix of at most 64 KiB, even if it ends inside a UTF-8 character.
#[derive(Debug, Default)]
pub struct PartialOutput {
    bytes: Vec<u8>,
}

impl PartialOutput {
    pub fn push_python(&mut self, text: &str) {
        self.bytes.extend_from_slice(text.as_bytes());
    }

    pub fn push_babashka(&mut self, decoded_chunk: &[u8]) {
        let room = BABASHKA_OUTPUT_LIMIT.saturating_sub(self.bytes.len());
        self.bytes
            .extend_from_slice(decoded_chunk.get(..room).unwrap_or(decoded_chunk));
    }

    pub fn finish(self, reply_stdout: Option<String>) -> Option<String> {
        reply_stdout.or_else(|| {
            (!self.bytes.is_empty()).then(|| String::from_utf8_lossy(&self.bytes).into_owned())
        })
    }
}
