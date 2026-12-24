//! Rows that are ready to write.
//!
//! JSON text and Zstandard frames cost more than the write itself. A caller makes these rows
//! before it queues the write, so that one large step does not hold up every other session.

use crate::{Error, NewIteration, Result};
use serde_json::Value;
use vis_codec::attachment;
use vis_contract::gateway::{StepRecord, StepRevision, StepStatus};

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
        Self::frame(text.as_bytes()).map_or(Self::Text(text), Self::Zstd)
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
    pub status: StepStatus,
    pub view: PackedJson,
}

impl PackedStep {
    /// The next change replaces an open step, so it stays plain text. A closed step is packed.
    pub fn new(record: &StepRecord) -> Result<Self> {
        let StepRevision {
            position,
            revision,
            status,
            ..
        } = StepRevision::from(&record.step);
        let number = |count: u64| {
            let count = i64::try_from(count).ok().filter(|count| *count >= 1);
            count.ok_or(Error::Invalid("The step is not valid."))
        };
        let text = serde_json::to_string(record)?;
        Ok(Self {
            position: number(position)?,
            revision: number(revision)?,
            status,
            view: if status == StepStatus::Running {
                PackedJson::Text(text)
            } else {
                PackedJson::from_text(text)
            },
        })
    }
}

fn is_call(form: &Value) -> bool {
    form.get("vis/tool-name")
        .or_else(|| form.get("tool_name"))
        .and_then(Value::as_str)
        .is_some_and(|name| !name.trim().is_empty())
}

fn has_failed(form: &Value) -> bool {
    form.get("error")
        .is_some_and(|error| !error.is_null() && error != &Value::Bool(false))
        || ["timeout?", "is_timeout"]
            .iter()
            .any(|key| form.get(key) == Some(&Value::Bool(true)))
        || form.get("success?") == Some(&Value::Bool(false))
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
        let count = |rows: usize| i64::try_from(rows).unwrap_or(i64::MAX);
        let calls = count(forms.iter().filter(|form| is_call(form)).count());
        let failed = |form: &&Value| is_call(form) && has_failed(form);
        let failures = count(forms.iter().filter(failed).count());
        let folds = forms
            .iter()
            .filter_map(|form| form.get("vis/fold-count")?.as_i64())
            .fold(0_i64, |sum, folds| sum.saturating_add(folds.max(0)));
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
    use vis_contract::gateway::Step;

    fn step(status: StepStatus) -> StepRecord {
        let mut step = Step::new("t:1".into(), 1, 2, status, Vec::new());
        step.assistant_prose = Some("A reply. ".repeat(512));
        step.into()
    }

    #[test]
    fn only_a_closed_step_is_packed() {
        let running = step(StepStatus::Running);
        let open = PackedStep::new(&running).unwrap();
        assert_eq!(open.view, PackedJson::Text(json!(running).to_string()));
        let closed = PackedStep::new(&step(StepStatus::Done)).unwrap();
        assert!(matches!(closed.view, PackedJson::Zstd(_)), "{closed:?}");
        assert_eq!((closed.position, closed.revision), (1, 2));
    }

    #[test]
    fn a_step_without_a_position_or_revision_is_refused() {
        let clear: [fn(&mut Step); 2] = [|step| step.position = 0, |step| step.revision = 0];
        for clear in clear {
            let mut record = step(StepStatus::Done);
            clear(&mut record.step);
            assert!(PackedStep::new(&record).is_err(), "{record:?}");
        }
    }
}
