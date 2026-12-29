//! Rows that are ready to write.
//!
//! JSON text and Zstandard frames cost more than the write itself. A caller makes these rows
//! before it queues the write, so that one large step does not hold up every other session.

use crate::{Error, NewIteration, Result};
use serde::Serialize;
use vis_codec::attachment;
use vis_contract::{
    calls::StoredCall,
    steps::{StepRecord, StepRevision, StepStatus},
};

/// JSON for a store column: the text, or one content-sized Zstandard frame when that is
/// smaller.
#[derive(Clone, Debug, PartialEq)]
pub enum PackedJson {
    Text(String),
    Zstd(Vec<u8>),
}

impl PackedJson {
    pub fn new(value: &(impl Serialize + ?Sized)) -> Result<Self> {
        Ok(Self::from_text(vis_codec::json::to_string(value)?))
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
        let text = vis_codec::json::to_string(record)?;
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
        let count = |rows: usize| i64::try_from(rows).unwrap_or(i64::MAX);
        let is_named = |call: &&StoredCall| {
            let name = call.tool_name.as_deref().unwrap_or_default();
            !name.trim().is_empty()
        };
        let calls = input.forms.iter().filter(is_named);
        let failed = calls
            .clone()
            .filter(|call| call.error.is_some() || call.is_timeout);
        let folds = input.forms.iter().map(|call| call.fold_count).sum::<u64>();
        Ok(Self {
            code: input.code.clone(),
            forms: packed_calls(input)?,
            calls: count(calls.count()),
            failures: count(failed.count()),
            folds: i64::try_from(folds).unwrap_or(i64::MAX),
        })
    }
}

/// The column `code` has the code of the only call.
fn packed_calls(input: &NewIteration) -> Result<Option<PackedJson>> {
    Ok(match input.forms.as_slice() {
        [] => None,
        [call] if call.src.as_ref() == Some(&input.code) => {
            let mut call = call.clone();
            call.src = None;
            Some(PackedJson::new(&[call])?)
        }
        calls => Some(PackedJson::new(calls)?),
    })
}

/// What a restart replays of one saved step. The end of the turn removes it.
#[derive(Clone, Debug, PartialEq)]
pub struct ReplayStep {
    pub session: String,
    /// The turn state that made the step.
    pub state: crate::TurnStateId,
    pub position: u64,
    pub content: PackedJson,
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;
    use vis_contract::steps::Step;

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
