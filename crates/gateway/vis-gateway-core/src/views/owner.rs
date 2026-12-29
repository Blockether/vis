//! What an app tells a person about a submission: its check, its progress and a reply.

use super::{
    Entry, Reply, ViewRegistry, answer::ViewAnswer, comments::answer, id, invalid_patch,
    node::find, nonblank, ops::Op, status,
};
use crate::{ApiError, Gateway};
use vis_contract::view::{
    LiveView, Submission, SubmissionStatus, SubmissionStep, ThreadAuthor, ThreadAuthorKind,
    ThreadMessage, ViewMoved, ViewReplied, ViewValidated, ViewValidation,
};

/// The longest message of a validator.
const MESSAGE_CHARS: usize = 500;

impl ViewRegistry {
    /// The answer of the app to a `validate` event.
    pub(super) fn validate(
        &self,
        gw: &Gateway,
        entry: &Entry,
        verdict: ViewValidation,
    ) -> ViewValidated {
        let is_open = self.current(entry) && entry.is_open();
        let (is_stale, seq) = (entry.is_stale(), entry.sequence());
        let now = gw.ports().clock.monotonic_ms();
        let mut feed = entry.feed.state.lock();
        let row = feed.validations.get_mut(&verdict.request_id);
        let row = row.filter(|row| {
            is_open
                && !is_stale
                && row.errors.is_none()
                && row.picture_seq == seq
                && now < row.deadline
        });
        let is_accepted = row.is_some();
        if let Some(row) = row {
            let errors = verdict.errors.into_iter();
            let errors =
                errors.filter(|(id, text)| row.fields.contains(id) && !text.trim().is_empty());
            let errors = errors.map(|(id, text)| (id, text.chars().take(MESSAGE_CHARS).collect()));
            row.errors = Some(errors.collect());
        }
        drop(feed);
        if is_accepted {
            entry.feed.signal.notify();
        }
        ViewValidated {
            view_id: entry.id.clone(),
            is_open,
            is_accepted,
        }
    }

    pub(super) async fn submission(
        &self,
        gw: &Gateway,
        entry: &Entry,
        step: SubmissionStep,
    ) -> Result<ViewAnswer, ApiError> {
        if !entry.is_app() {
            return Err(invalid_patch("submission is only for an app"));
        }
        let now = gw.ports().clock.wall_ms();
        let mut moved = None;
        let make = |view: &LiveView| {
            let (row, is_moved) = move_submission(view, &step, now)?;
            moved = Some(row.clone());
            let op = is_moved.then(|| Op::submission(row)).transpose()?;
            Ok(op.map(|op| vec![op].into()))
        };
        let seq = self.edit(gw, entry, make).await?;
        let Some(submission) = moved else {
            return Ok(status(entry).into());
        };
        let moved = ViewMoved {
            view_id: entry.id.clone(),
            is_open: true,
            submission,
            seq,
        };
        Ok(ViewAnswer::Moved(moved.into()))
    }

    pub(super) async fn reply(
        &self,
        gw: &Gateway,
        entry: &Entry,
        reply: Reply,
    ) -> Result<ViewAnswer, ApiError> {
        if !entry.is_app() {
            return Err(invalid_patch("reply is only for an app"));
        }
        if !entry.is_open() {
            return Ok(status(entry).into());
        }
        let message_id = id(gw)?;
        let now = gw.ports().clock.wall_ms();
        let author = entry.record.lock().owner.name();
        let author = ThreadAuthor {
            name: author.or_else(|| Some("Vis".into())),
            ..ThreadAuthor::new(ThreadAuthorKind::Extension)
        };
        let body = reply.body.clone();
        let message = ThreadMessage::new(message_id.clone(), author, body, now);
        let new_id = id(gw)?;
        let (mut submission, mut thread_id) = (None, String::new());
        let make = |view: &LiveView| {
            let ops;
            (ops, thread_id, submission) = reply_ops(entry.id(), view, &reply, message, new_id)?;
            Ok(Some(ops.into()))
        };
        let Some(seq) = self.edit(gw, entry, make).await? else {
            return Ok(status(entry).into());
        };
        let replied = ViewReplied {
            view_id: entry.id.clone(),
            is_open: true,
            node_id: reply.node_id,
            thread_id,
            message_id,
            submission,
            seq,
        };
        Ok(ViewAnswer::Replied(replied.into()))
    }
}

/// The place of a status in the life of a submission, and whether it is the last one.
const fn stage(status: SubmissionStatus) -> (u8, bool) {
    match status {
        SubmissionStatus::Accepted => (0, false),
        SubmissionStatus::Delivered => (1, false),
        SubmissionStatus::Processing => (2, false),
        SubmissionStatus::Answered => (3, true),
        SubmissionStatus::Failed => (4, true),
    }
}

fn submission_row<'a>(view: &'a LiveView, id: &str) -> Option<&'a Submission> {
    view.submissions.iter().flatten().find(|row| row.id == id)
}

/// The submission after `step`, and whether it moved.
fn move_submission(
    view: &LiveView,
    step: &SubmissionStep,
    now: u64,
) -> Result<(Submission, bool), ApiError> {
    let row = submission_row(view, &step.submission_id);
    let row = row.ok_or_else(|| invalid_patch("no such submission"))?;
    let mut row = row.clone();
    if row.status == step.status {
        return Ok((row, false));
    }
    let ((from, is_last), (to, _)) = (stage(row.status), stage(step.status));
    if is_last || from > to {
        return Err(invalid_patch("the submission cannot move to that status"));
    }
    row.status = step.status;
    row.updated_at = now;
    if let Some(note) = step.note.as_deref().and_then(nonblank) {
        row.note = Some(note.to_owned());
    }
    Ok((row, true))
}

/// The ops that add `message` to a thread, the id of the thread and the submission that it answers.
fn reply_ops(
    app: &str,
    view: &LiveView,
    reply: &Reply,
    mut message: ThreadMessage,
    new_id: String,
) -> Result<(Vec<Op>, String, Option<Submission>), ApiError> {
    let id = &reply.node_id;
    let target = find(&view.nodes, id)
        .ok_or_else(|| invalid_patch(format!("app {app} has no node {id}")))?;
    let mut answered = None;
    let mut receipt = None;
    if let Some(id) = &reply.submission_id {
        let row = submission_row(view, id);
        let row = row.ok_or_else(|| invalid_patch(format!("app {app} has no submission {id}")))?;
        let mut row = row.clone();
        message.submission_id = Some(row.id.clone());
        if !stage(row.status).1 {
            row.status = SubmissionStatus::Answered;
            row.updated_at = message.created_at;
            receipt = Some(Op::submission(row.clone())?);
        }
        answered = Some(row);
    }
    let thread = answer(target, &reply.place, message, new_id).map_err(invalid_patch)?;
    let thread_id = thread.id.clone();
    let mut ops = vec![Op::thread(id, thread)];
    ops.extend(receipt);
    Ok((ops, thread_id, answered))
}
