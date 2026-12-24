//! What an app tells a person about a submission: its check, its progress and a reply.

use super::{
    Entry, Reply, ViewRegistry, id, invalid_patch,
    node::{Kind, find},
    nonblank,
    ops::Op,
    status,
};
use crate::{ApiError, Gateway};
use serde::Serialize;
use serde_json::{Value, json};
use vis_contract::view::{LiveView, Submission, SubmissionStatus, SubmissionStep, ViewValidation};

/// The longest message of a validator.
const MESSAGE_CHARS: usize = 500;

/// A submission after its step.
#[derive(Serialize)]
struct Moved<'a> {
    view_id: &'a str,
    is_open: bool,
    submission: Submission,
    #[serde(skip_serializing_if = "Option::is_none")]
    seq: Option<u64>,
}

/// A new message of a thread.
#[derive(Serialize)]
struct Replied<'a> {
    view_id: &'a str,
    is_open: bool,
    node_id: &'a str,
    thread_id: &'a str,
    message_id: &'a str,
    #[serde(skip_serializing_if = "Option::is_none")]
    submission: Option<Submission>,
    seq: u64,
}

/// A message in the thread of a node.
#[derive(Serialize)]
struct Message<'a> {
    id: &'a str,
    author: Author,
    body: &'a str,
    created_at: u64,
    #[serde(skip_serializing_if = "Option::is_none")]
    submission_id: Option<String>,
}

#[derive(Serialize)]
struct Author {
    kind: &'static str,
    name: String,
}

impl ViewRegistry {
    /// The answer of the app to a `validate` event.
    pub(super) fn validate(&self, gw: &Gateway, entry: &Entry, verdict: ViewValidation) -> Value {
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
        json!({"view_id":entry.id(),"is_open":is_open,"is_accepted":is_accepted})
    }

    pub(super) async fn submission(
        &self,
        gw: &Gateway,
        entry: &Entry,
        step: SubmissionStep,
    ) -> Result<Value, ApiError> {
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
            return Ok(json!(status(entry)));
        };
        Ok(json!(Moved {
            view_id: entry.id(),
            is_open: true,
            submission,
            seq,
        }))
    }

    pub(super) async fn reply(
        &self,
        gw: &Gateway,
        entry: &Entry,
        reply: Reply,
    ) -> Result<Value, ApiError> {
        if !entry.is_app() {
            return Err(invalid_patch("reply is only for an app"));
        }
        if !entry.is_open() {
            return Ok(json!(status(entry)));
        }
        let message_id = id(gw)?;
        let now = gw.ports().clock.wall_ms();
        let author = entry.record.lock().owner.name();
        let message = Message {
            id: &message_id,
            author: Author {
                kind: "extension",
                name: author.unwrap_or_else(|| "Vis".into()),
            },
            body: &reply.body,
            created_at: now,
            submission_id: None,
        };
        let mut submission = None;
        let make = |view: &LiveView| {
            let (ops, answered) = reply_ops(entry.id(), view, &reply, message)?;
            submission = answered;
            Ok(Some(ops.into()))
        };
        let Some(seq) = self.edit(gw, entry, make).await? else {
            return Ok(json!(status(entry)));
        };
        Ok(json!(Replied {
            view_id: entry.id(),
            is_open: true,
            node_id: &reply.node_id,
            thread_id: &reply.node_id,
            message_id: &message_id,
            submission,
            seq,
        }))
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

/// The ops that add `message` to a thread, and the submission that it answers.
fn reply_ops(
    app: &str,
    view: &LiveView,
    reply: &Reply,
    mut message: Message<'_>,
) -> Result<(Vec<Op>, Option<Submission>), ApiError> {
    let id = &reply.node_id;
    let target = find(&view.nodes, id)
        .ok_or_else(|| invalid_patch(format!("app {app} has no node {id}")))?;
    if target.kind() != Kind::Thread || reply.is_placed {
        return Err(invalid_patch(
            "reply needs a thread node or a supported thread reference",
        ));
    }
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
    let mut messages = target.messages().to_vec();
    messages.push(json!(message));
    let thread = json!({"id":id,"messages":messages});
    let op = Op::read(json!({"op":"thread","node_id":id,"thread":thread}))?;
    let mut ops = vec![op];
    ops.extend(receipt);
    Ok((ops, answered))
}
