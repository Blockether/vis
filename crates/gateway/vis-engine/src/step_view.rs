//! The one step of the transcript: live events, attach and storage share it.
//!
//! The builder owns the step, its revision and its run (docs/TRANSCRIPT.md). Each change
//! gives the event to send and, at the points that the journal keeps, the step to store
//! before it.

use crate::{
    reducer::bounded,
    transcript::{Form, call_block},
};
use std::sync::Arc;
use vis_codec::lock::Lock;
use vis_contract::{
    activity::Projection,
    calls::Unfinished,
    event::{BlockUpdated, Payload, StepText, StepTextField, StepUpdated},
    ids::{BlockId, StepId},
    steps::{StepBlock, StepRecord, StepRevision, StepStatus, StepUserInput},
};
use vis_gateway_core::trace_run::Runs;

/// The builder of a run. The host keeps it for Activity that arrives while a tool runs.
pub type Steps = Arc<Lock<StepViews>>;

/// One change of the open step.
#[derive(Debug)]
pub struct Change {
    pub event: Payload,
    /// The whole step. The journal keeps it before the event goes out.
    pub store: Option<StepRecord>,
}

#[derive(Debug)]
pub struct StepViews {
    turn_id: String,
    /// Runs of the closed steps.
    runs: Runs,
    /// The closed steps, by position.
    closed: Vec<StepRevision>,
    open: Option<Open>,
}

#[derive(Debug)]
struct Open {
    record: StepRecord,
    /// Blank text that starts a field; it goes out with the first other text.
    blank_thinking: String,
    blank_prose: String,
    /// The text that grew last and its UTF-16 length, so that a delta needs no new count.
    grown: Option<(StepTextField, u64)>,
}

impl Open {
    const fn blank(&mut self, field: StepTextField) -> &mut String {
        match field {
            StepTextField::Thinking => &mut self.blank_thinking,
            StepTextField::AssistantProse => &mut self.blank_prose,
        }
    }

    /// The UTF-16 length of a text.
    fn length(&self, field: StepTextField) -> u64 {
        match self.grown {
            Some((grown, length)) if grown == field => length,
            _ => utf16(self.record.step.text(field)),
        }
    }

    /// Put `tail` after the first `kept` bytes of a text. They have the UTF-16 length `offset`.
    fn put(&mut self, field: StepTextField, kept: usize, offset: u64, tail: &str) {
        let text = self.record.step.text_mut(field);
        text.truncate(kept);
        text.push_str(tail);
        self.grown = Some((field, offset.saturating_add(utf16(tail))));
    }

    /// Count one change. Gives the revision before it.
    fn bump(&mut self, runs: &Runs) -> u64 {
        let step = &mut self.record.step;
        let base = step.revision;
        step.run = Some(runs.peek(step));
        step.revision = base.saturating_add(1);
        base
    }
}

fn utf16(text: &str) -> u64 {
    text.encode_utf16().fold(0, |count, _| count + 1)
}

impl StepViews {
    /// `prior` has the stored steps of this turn from earlier runs, by position.
    pub fn new(turn_id: String, prior: &[vis_contract::steps::Step]) -> Self {
        let mut views = Self {
            turn_id,
            runs: Runs::default(),
            closed: Vec::new(),
            open: None,
        };
        for step in prior {
            views.adopt(step);
        }
        views
    }

    /// Count a closed step that the host saved itself.
    pub fn adopt(&mut self, step: &vis_contract::steps::Step) {
        self.runs.place(step);
        self.closed.push(StepRevision::from(step));
    }

    /// The position of the last step, open or closed.
    pub fn position(&self) -> u64 {
        self.current().map_or_else(
            || self.closed.last().map_or(0, |step| step.position),
            |step| step.position,
        )
    }

    /// The revision of every step, in order.
    pub fn revisions(&self) -> Vec<StepRevision> {
        let open = self.current().map(StepRevision::from);
        self.closed.iter().cloned().chain(open).collect()
    }

    /// The open step, whole.
    pub fn current(&self) -> Option<&vis_contract::steps::Step> {
        self.open.as_ref().map(|open| &open.record.step)
    }

    pub fn is_open(&self) -> bool {
        self.open.is_some()
    }

    /// Open the step at `position`. The step before it must be closed.
    pub fn open(&mut self, position: u64, now: u64, user_input: Vec<StepUserInput>) -> Change {
        debug_assert!(self.open.is_none());
        let id = StepId::at(&self.turn_id, position);
        let mut step =
            vis_contract::steps::Step::new(id, position, 0, StepStatus::Running, Vec::new());
        step.started_at = Some(now);
        step.user_input = Some(user_input).filter(|input| !input.is_empty());
        let mut open = Open {
            record: step.into(),
            blank_thinking: String::new(),
            blank_prose: String::new(),
            grown: None,
        };
        open.bump(&self.runs);
        let change = self.updated(&open);
        self.open = Some(open);
        change
    }

    /// Add `delta` to a text. Blank text does not start a field.
    pub fn append(&mut self, field: StepTextField, delta: &str) -> Option<Change> {
        if delta.is_empty() {
            return None;
        }
        let open = self.open.as_mut()?;
        let held = open.record.step.text(field).len();
        if held > 0 {
            let offset = open.length(field);
            return self.set_text(field, held, offset, delta.to_owned());
        }
        let start = open.blank(field);
        start.push_str(delta);
        if start.trim().is_empty() {
            return None;
        }
        let text = std::mem::take(start);
        self.set_text(field, 0, 0, text)
    }

    /// Replace a text. The event has the text after the common start.
    pub fn replace(&mut self, field: StepTextField, text: &str) -> Option<Change> {
        let held = self.current()?.text(field);
        if held == text || (held.is_empty() && text.trim().is_empty()) {
            return None;
        }
        let common: usize = held
            .chars()
            .zip(text.chars())
            .take_while(|(a, b)| a == b)
            .map(|(a, _)| a.len_utf8())
            .sum();
        let offset = utf16(text.get(..common)?);
        let tail = text.get(common..)?.to_owned();
        self.set_text(field, common, offset, tail)
    }

    fn set_text(
        &mut self,
        field: StepTextField,
        kept: usize,
        offset: u64,
        tail: String,
    ) -> Option<Change> {
        let open = self.open.as_mut()?;
        open.put(field, kept, offset, &tail);
        let base = open.bump(&self.runs);
        let step = &open.record.step;
        let event = StepText {
            turn_id: self.turn_id.as_str().into(),
            step_id: step.id.clone(),
            base_revision: base,
            revision: step.revision,
            field,
            offset,
            text: tail,
            run: step.run.clone(),
        };
        Some(Change {
            event: Payload::StepText(event),
            store: None,
        })
    }

    /// Name the calls of the complete reply that did not start. A call leaves this list when
    /// its block arrives. The calls that are left when the step closes never ran.
    pub fn wait(&mut self, calls: Vec<StepBlock>) {
        if let Some(open) = self.open.as_mut() {
            open.record.waiting = calls;
        }
    }

    /// Put one whole block. `is_stored` for a start or a settled block.
    pub fn block(&mut self, block: StepBlock, is_stored: bool) -> Option<Change> {
        let open = self.open.as_mut()?;
        let record = &mut open.record;
        record.waiting.retain(|call| call.index != block.index);
        record.step.put_block(block.clone());
        let base = open.bump(&self.runs);
        let step = &open.record.step;
        let event = BlockUpdated {
            turn_id: self.turn_id.as_str().into(),
            step_id: step.id.clone(),
            base_revision: base,
            revision: step.revision,
            block,
            row_ids: None,
            run: step.run.clone(),
        };
        Some(Change {
            event: Payload::BlockUpdated(event.into()),
            store: is_stored.then(|| open.record.clone()),
        })
    }

    /// New Activity of a running block. Returns `None` when that block does not run.
    pub fn activity(&mut self, position: u64, index: u64, activity: Projection) -> Option<Change> {
        let step = self.current().filter(|step| step.position == position)?;
        let is_running =
            |block: &&StepBlock| block.index == index && block.status == StepStatus::Running;
        let mut block = step.blocks.iter().find(is_running)?.clone();
        block.activity = Some(activity);
        self.block(block, false)
    }

    /// Set facts of the open step that the next change of the whole step sends.
    pub fn edit(&mut self, change: impl FnOnce(&mut vis_contract::steps::Step)) {
        if let Some(open) = self.open.as_mut() {
            open.grown = None;
            change(&mut open.record.step);
        }
    }

    /// Send the open step whole, with the facts of `edit`.
    pub fn send(&mut self) -> Option<Change> {
        self.open.as_mut()?.bump(&self.runs);
        Some(self.updated(self.open.as_ref()?))
    }

    /// Drop the text and the blocks of a request that is sent again.
    pub fn clear(&mut self) -> Option<Change> {
        let open = self.open.as_mut()?;
        open.blank_thinking.clear();
        open.blank_prose.clear();
        open.record.waiting.clear();
        open.grown = None;
        let step = &mut open.record.step;
        let texts = [&mut step.thinking, &mut step.assistant_prose];
        let texts = texts.into_iter().flatten().filter(|text| !text.is_empty());
        let held = texts.map(String::clear).count() > 0 || !step.blocks.is_empty();
        step.blocks.clear();
        held.then(|| self.send()).flatten()
    }

    /// Close the open step, by the rule of `StepRecord::close`.
    pub fn close(&mut self, status: StepStatus, now: u64) -> Option<Change> {
        let mut open = self.open.take()?;
        open.record.close(status, Some(now));
        open.bump(&self.runs);
        let change = self.updated(&open);
        self.adopt(&open.record.step);
        Some(change)
    }

    fn updated(&self, open: &Open) -> Change {
        let event = StepUpdated {
            turn_id: self.turn_id.as_str().into(),
            step: open.record.step.clone(),
            previous: self.closed.last().cloned(),
        };
        Change {
            event: Payload::StepUpdated(event.into()),
            store: Some(open.record.clone()),
        }
    }
}

/// The block of a settled tool call.
pub fn form_block(id: BlockId, index: u64, form: &Form) -> StepBlock {
    let result = &form.result;
    let status = match (&result.error, result.unfinished) {
        (Some(_), _) => StepStatus::Failed,
        (None, None) => StepStatus::Done,
        (None, Some(Unfinished::Interrupted)) => StepStatus::Interrupted,
        (None, Some(Unfinished::NotRun)) => StepStatus::Cancelled,
    };
    let mut block = StepBlock::new(id, index, status);
    call_block(
        &mut block,
        &form.call.id,
        &form.code,
        form.display_language.as_deref(),
    );
    let stdout = result.display_stdout().map(std::borrow::Cow::into_owned);
    // Clients hide a silent block. An error, a stop or Activity is something to show.
    let is_silent = stdout.is_none()
        && result.error.is_none()
        && result.unfinished.is_none()
        && result.activity.is_none();
    block.silent = Some(is_silent);
    block.stdout = stdout;
    block.error = result.error.as_deref().map(bounded);
    block.display_code.clone_from(&result.display_code);
    block.result_detail.clone_from(&result.result_detail);
    block.started_at = form.started_at;
    block.duration_ms = form
        .started_at
        .map(|started| form.finished_at.saturating_sub(started));
    block.activity.clone_from(&result.activity);
    block
}
