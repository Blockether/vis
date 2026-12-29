//! A tool call as the store keeps it with its model call.

use crate::{activity::Projection, runtime::BlockKind, steps::FaultDetail};
use serde::{Deserialize, Serialize};
use std::ops::Range;

/// Why a call of a complete reply has no result: the turn stopped first.
#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum Unfinished {
    /// The call ran when the turn stopped.
    Interrupted,
    NotRun,
}

/// One tool call of a saved model call. A field without a value is absent.
#[derive(Clone, Debug, Default, PartialEq, Serialize, Deserialize)]
#[serde(default)]
pub struct StoredCall {
    /// The code that the model sent.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub src: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub tag: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub block_kind: Option<BlockKind>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub tool_call_id: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub tool_name: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub scope: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub llm_model: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub duration_ms: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub display_language: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub stdout: Option<String>,
    /// What the model read, when that is not the output.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub model_text: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub error: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub display_code: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub result_detail: Option<FaultDetail>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub unfinished: Option<Unfinished>,
    #[serde(skip_serializing_if = "is_default")]
    pub is_timeout: bool,
    #[serde(rename = "vis/fold-count", skip_serializing_if = "is_default")]
    pub fold_count: u64,
    /// The bytes of the gist in the code.
    #[serde(rename = "vis/fold-span", skip_serializing_if = "Option::is_none")]
    pub fold_span: Option<Range<usize>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub activity: Option<Projection>,
    // Only an import of a trajectory writes these.
    #[serde(skip_serializing_if = "is_default")]
    pub is_repaired: bool,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub repaired_source: Option<String>,
    /// The whole output, when `stdout` has less.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub atif_output: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub atif_stdout_chars: Option<u64>,
}

fn is_default<T: Default + PartialEq>(value: &T) -> bool {
    *value == T::default()
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn a_call_reads_back_as_it_was_written() {
        let call = StoredCall {
            src: Some("read()".into()),
            tool_name: Some("execute".into()),
            stdout: Some("text".into()),
            unfinished: Some(Unfinished::NotRun),
            fold_count: 2,
            fold_span: Some(3..9),
            ..StoredCall::default()
        };
        let row = json!([call]);
        assert_eq!(
            row,
            json!([{"src":"read()","tool_name":"execute","stdout":"text","unfinished":"not_run",
                "vis/fold-count":2,"vis/fold-span":{"start":3,"end":9}}])
        );
        assert_eq!(Vec::<StoredCall>::deserialize(row).unwrap(), [call]);
    }
}
