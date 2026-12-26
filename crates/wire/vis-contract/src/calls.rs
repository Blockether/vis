//! A tool call as the store keeps it with its model call.

use crate::{activity::Projection, gateway::FaultDetail, open, runtime::BlockKind};
use serde::{Deserialize, Serialize};
use serde_json::Value;
use std::ops::Range;

/// Why a call of a complete reply has no result: the turn stopped first.
#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum Unfinished {
    /// The call ran when the turn stopped.
    Interrupted,
    NotRun,
}

/// The rows of a call that an older gateway kept in the Activity tables.
#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
pub struct SavedActivity {
    pub history: SavedHistory,
}

#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
pub struct SavedHistory {
    pub id: String,
}

/// One tool call of a saved model call. Every field can be absent, because older gateways and
/// imports write fewer.
#[derive(Clone, Debug, Default, PartialEq, Serialize, Deserialize)]
#[serde(default)]
pub struct StoredCall {
    /// The code that the model sent.
    #[serde(
        alias = "source",
        alias = "code",
        skip_serializing_if = "Option::is_none"
    )]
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
    #[serde(alias = "stdout_preview", skip_serializing_if = "Option::is_none")]
    pub stdout: Option<String>,
    /// What the model read, when that is not the output.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub model_text: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub error: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub display_code: Option<String>,
    #[serde(
        deserialize_with = "open::or_default",
        skip_serializing_if = "Option::is_none"
    )]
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
    /// In place of `activity`.
    #[serde(
        rename = "activity",
        skip_deserializing,
        skip_serializing_if = "Option::is_none"
    )]
    pub saved_activity: Option<SavedActivity>,
    // Only older gateways wrote these.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub started_at: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub op: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub render_segments: Option<open::Any>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub result_kind: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub silent: Option<bool>,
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

impl StoredCall {
    /// The calls in the JSON text of a stored row.
    ///
    /// # Errors
    /// The text is not a JSON array.
    pub fn read_all(text: &[u8]) -> serde_json::Result<Vec<Self>> {
        serde_json::from_slice(text).or_else(|_| {
            let rows: Vec<Value> = serde_json::from_slice(text)?;
            Ok(rows.into_iter().map(Self::read).collect())
        })
    }

    /// Read a call that an older gateway stored. A field that does not fit is absent.
    fn read(row: Value) -> Self {
        let Value::Object(mut row) = row else {
            return Self::default();
        };
        // Of two names of one field, the first is the better one.
        for names in [
            &["src", "source", "code"][..],
            &["stdout_preview", "stdout"],
        ] {
            let is_given = |name: &&&str| row.get(**name).is_some_and(|value| !value.is_null());
            let best = names.iter().find(is_given).copied();
            row.retain(|name, _| Some(name.as_str()) == best || !names.contains(&name.as_str()));
        }
        if let Some(error) = row.get_mut("error")
            && let Some(fields) = error.as_object()
        {
            let message = fields.get("message").and_then(Value::as_str);
            let text = message.map_or_else(|| error.to_string(), str::to_owned);
            *error = text.into();
        }
        let saved = row
            .get("activity")
            .filter(|activity| activity.get("rows").is_none());
        let saved_activity = saved.and_then(|activity| SavedActivity::deserialize(activity).ok());
        Self {
            saved_activity,
            ..open::fitting(row, &[]).unwrap_or_default()
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    fn read(rows: &Value) -> Vec<StoredCall> {
        StoredCall::read_all(rows.to_string().as_bytes()).unwrap()
    }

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
        assert_eq!(read(&row), [call]);
    }

    #[test]
    fn a_call_of_an_older_gateway_loses_only_what_does_not_fit() {
        let rows = json!([
            {"source":"a()","stdout_preview":"short"},
            {"src":"b()","code":"other","stdout":"long","stdout_preview":"short","duration_ms":-1,
                "error":{"message":"No."},"activity":{"history":{"id":"h1"}}},
            {"src":null,"code":"c()","error":{"code":7},"unfinished":"lost"},
            "text",
        ]);
        let [a, b, c, text] = read(&rows).try_into().unwrap();
        assert_eq!(
            (a.src.as_deref(), a.stdout.as_deref()),
            (Some("a()"), Some("short"))
        );
        assert_eq!(
            (b.src.as_deref(), b.stdout.as_deref()),
            (Some("b()"), Some("short"))
        );
        let saved = SavedActivity {
            history: SavedHistory { id: "h1".into() },
        };
        assert_eq!(json!([b])[0]["activity"], json!({"history":{"id":"h1"}}));
        assert_eq!(
            (b.error.as_deref(), b.saved_activity),
            (Some("No."), Some(saved))
        );
        assert_eq!((b.duration_ms, b.activity), (None, None));
        assert_eq!(
            (c.src.as_deref(), c.error.as_deref()),
            (Some("c()"), Some(r#"{"code":7}"#))
        );
        assert_eq!((c.unfinished, text), (None, StoredCall::default()));
    }
}
