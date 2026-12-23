//! Rows that are ready to write.
//!
//! JSON text and Zstandard frames cost more than the write itself. A caller makes these rows
//! before it queues the write, so that one large step does not hold up every other session.

use crate::{Error, NewIteration, Result};
use serde_json::Value;
use vis_codec::attachment;

/// JSON for a store column: the text, or one content-sized Zstandard frame when that is
/// smaller.
#[derive(Clone, Debug, PartialEq)]
pub enum PackedJson {
    Text(String),
    Zstd(Vec<u8>),
}

impl PackedJson {
    pub fn new(value: &Value) -> Result<Self> {
        Ok(Self::from_text(serde_json::to_string(value)?))
    }

    pub fn from_text(text: String) -> Self {
        match Self::frame(text.as_bytes()) {
            Some(frame) => Self::Zstd(frame),
            None => Self::Text(text),
        }
    }

    /// The frame of `text`, when it is worth it.
    pub fn frame(text: &[u8]) -> Option<Vec<u8>> {
        let packed = attachment::pack(text);
        (packed.codec == attachment::ZSTD).then(|| packed.bytes.into_owned())
    }
}

/// One transcript step.
#[derive(Clone, Debug, PartialEq)]
pub struct PackedStep {
    pub position: i64,
    pub revision: i64,
    pub status: String,
    pub view: PackedJson,
}

impl PackedStep {
    /// The next change replaces an open step, so it stays plain text. A closed step is packed.
    pub fn new(step: &Value) -> Result<Self> {
        const INVALID: Error = Error::Invalid("The step is not valid.");
        let number = |key: &str| step[key].as_i64().filter(|n| *n >= 1).ok_or(INVALID);
        let status = step["status"].as_str().ok_or(INVALID)?;
        Ok(Self {
            position: number("position")?,
            revision: number("revision")?,
            status: status.to_owned(),
            view: if status == "running" {
                PackedJson::Text(serde_json::to_string(step)?)
            } else {
                PackedJson::new(step)?
            },
        })
    }
}

/// The code and the tool calls of a model call, with the counts of the calls.
#[derive(Clone, Debug, PartialEq)]
pub struct PackedForms {
    pub code: String,
    pub forms: Option<PackedJson>,
    pub calls: i64,
    pub failures: i64,
    pub folds: i64,
}

impl PackedForms {
    pub fn new(input: &NewIteration) -> Result<Self> {
        let (code, forms) = stored_forms(input);
        let (mut calls, mut failures, mut folds) = (0, 0, 0);
        for form in &forms {
            if form
                .get("vis/tool-name")
                .or_else(|| form.get("tool_name"))
                .and_then(Value::as_str)
                .is_some_and(|name| !name.trim().is_empty())
            {
                calls += 1;
                if form
                    .get("error")
                    .is_some_and(|v| !v.is_null() && v != &Value::Bool(false))
                    || ["timeout?", "is_timeout"]
                        .iter()
                        .any(|key| form.get(key) == Some(&Value::Bool(true)))
                    || form.get("success?") == Some(&Value::Bool(false))
                {
                    failures += 1;
                }
            }
            folds += form
                .get("vis/fold-count")
                .and_then(Value::as_i64)
                .unwrap_or_default()
                .max(0);
        }
        Ok(Self {
            code,
            forms: (!forms.is_empty())
                .then(|| PackedJson::new(&Value::Array(forms)))
                .transpose()?,
            calls,
            failures,
            folds,
        })
    }
}

fn stored_forms(input: &NewIteration) -> (String, Vec<Value>) {
    let preflight = !input.forms.is_empty()
        && input.forms.iter().all(|f| {
            f.get("src")
                .and_then(Value::as_str)
                .is_some_and(|s| s.trim_start().starts_with("(vis/preflight-error"))
        });
    let code = if preflight {
        String::new()
    } else {
        input.code.clone()
    };
    let mut forms = input.forms.clone();
    if forms.len() == 1
        && let Some(form) = forms.first_mut().and_then(Value::as_object_mut)
        && form.get("src").and_then(Value::as_str) == Some(&code)
    {
        form.remove("src");
    }
    (code, forms)
}

/// What a restart replays of one saved step. The end of the turn removes it.
#[derive(Clone, Debug, PartialEq)]
pub struct ReplayStep {
    pub session: String,
    /// The turn state that made the step.
    pub state: String,
    pub position: u64,
    pub content: PackedJson,
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    fn step(status: &str) -> Value {
        json!({"position":1,"revision":2,"status":status,"assistant_prose":"A reply. ".repeat(512)})
    }

    #[test]
    fn only_a_closed_step_is_packed() {
        let open = PackedStep::new(&step("running")).unwrap();
        assert_eq!(open.view, PackedJson::Text(step("running").to_string()));
        let closed = PackedStep::new(&step("done")).unwrap();
        assert!(matches!(closed.view, PackedJson::Zstd(_)), "{closed:?}");
        assert_eq!((closed.position, closed.revision), (1, 2));
    }

    #[test]
    fn a_step_without_a_position_revision_or_status_is_refused() {
        for key in ["position", "revision", "status"] {
            let mut step = step("done");
            step[key] = Value::Null;
            assert!(PackedStep::new(&step).is_err(), "{key}");
        }
    }
}
