//! The messages that the user sent into a running turn, at the step that received them.

use super::*;
use db::ReplayIteration;
use serde::Deserialize as _;
use vis_contract::{
    gateway::{AttachmentPreview, StepUserInput},
    ids::TurnId,
    open::or_default,
};
use vis_engine::{
    media::{Media, Recording, Skipped},
    transcript::text_message,
};
use vis_llm_providers::canonical::{Content, Message, MessageKind, Role};

/// The turn, the step and the index of a delivered message.
pub(super) type Place = (u64, u64, u64);

/// The steps of a turn by turn id, as the store gives them.
type Steps = BTreeMap<String, Vec<ReplayIteration>>;

/// The content of a saved receipt: a queued message, and the turn and the step that got it.
#[derive(serde::Deserialize)]
struct Sent {
    turn_id: TurnId,
    into_turn_id: String,
    iteration: i64,
    #[serde(default)]
    request: String,
    #[serde(default, deserialize_with = "or_default")]
    attachment_previews: Option<Vec<AttachmentPreview>>,
}

/// The receipts of the messages that no step names, in the order of delivery.
fn receipts(
    db: &dyn db::Store,
    sid: &str,
    turns: &[String],
    named: &BTreeSet<TurnId>,
) -> db::Result<Vec<Sent>> {
    let mut receipts: Vec<_> = db
        .extension_aggregate_list(&db::AggregateFilter {
            extension_id: Some(turns::RECEIPT_OWNER.into()),
            kind: Some(json!(turns::SENT)),
            limit: Some(-1),
            scope: db::AggregateScope {
                session_soul_id: Some(sid.to_owned()),
                ..Default::default()
            },
            ..Default::default()
        })?
        .into_iter()
        .filter_map(|row| {
            let sent = Sent::deserialize(row.content?).ok()?;
            (!named.contains(&sent.turn_id) && turns.contains(&sent.into_turn_id))
                .then_some((row.created_at, sent))
        })
        .collect();
    receipts.sort_by(|(at, a), (later, b)| {
        (a.iteration, at, &a.turn_id).cmp(&(b.iteration, later, &b.turn_id))
    });
    Ok(receipts.into_iter().map(|(_, sent)| sent).collect())
}

/// Leave out a message that is still in the queue, or that ran as its own turn.
fn drop_other_turns(db: &dyn db::Store, steps: &mut Steps) -> db::Result<()> {
    let queued: BTreeSet<_> = db
        .list_pending_turns()?
        .turns
        .into_iter()
        .filter(|row| row.kind == db::PendingKind::Queued)
        .map(|row| row.turn_id)
        .collect();
    for step in steps.values_mut().flatten() {
        let mut kept = Vec::with_capacity(step.user_input.len());
        for row in std::mem::take(&mut step.user_input) {
            let id = row.queued_turn_id.as_str();
            if !queued.contains(id) && db.turn_states(id)?.is_empty() {
                kept.push(row);
            }
        }
        step.user_input = kept;
    }
    Ok(())
}

/// Leave each message once, at the first step that names it, and add the messages that no
/// step names. The receipt of a delivery is written with the queue, before the step: a stop
/// in between leaves only the receipt. A message that is still in the queue, or that ran as
/// its own turn, is not part of these turns.
pub(super) fn complete(
    db: &dyn db::Store,
    sid: &str,
    turns: &[String],
    steps: &mut Steps,
) -> db::Result<()> {
    if turns.is_empty() {
        return Ok(());
    }
    let mut named = BTreeSet::new();
    let mut is_unsure = false;
    for step in steps.values_mut().flatten() {
        step.user_input
            .retain(|row| named.insert(row.queued_turn_id.clone()));
        is_unsure |= step.is_unfinished && !step.user_input.is_empty();
    }
    let receipts = receipts(db, sid, turns, &named)?;
    is_unsure |= !receipts.is_empty();
    for sent in receipts {
        let position = sent.iteration;
        let row = StepUserInput {
            attachment_previews: sent.attachment_previews.filter(|rows| !rows.is_empty()),
            ..StepUserInput::new(sent.turn_id, sent.request)
        };
        let steps = steps.entry(sent.into_turn_id).or_default();
        let at = steps.partition_point(|step| step.position < position);
        match steps.get_mut(at).filter(|step| step.position == position) {
            Some(step) => step.user_input.push(row),
            None => steps.insert(
                at,
                ReplayIteration {
                    position,
                    user_input: vec![row],
                    is_unfinished: true,
                    ..ReplayIteration::default()
                },
            ),
        }
    }
    if !is_unsure {
        return Ok(());
    }
    drop_other_turns(db, steps)
}

/// The messages of one step of a settled turn. Pictures come later, by the place of the
/// message, so that the request keeps one image budget.
pub(super) fn messages(
    db: &dyn db::Store,
    sid: &str,
    turn: u64,
    step: &ReplayIteration,
    authors: &db::MessageAuthors,
) -> db::Result<Vec<Message>> {
    let mut messages = Vec::with_capacity(step.user_input.len());
    for (row, index) in step.user_input.iter().zip(0_u64..) {
        let mut message = text_message(
            Role::User,
            turns::authors::framed(
                authors.queued.get(row.queued_turn_id.as_str()),
                &row.request,
            ),
        )
        .with_kind(MessageKind::UserRequest);
        if row.attachment_previews.is_some() {
            let files = db.sent_attachments(sid, row.queued_turn_id.as_str(), &NO_BYTES)?;
            attach_recordings(files, &mut message);
        }
        message
            .parts
            .mark_delivered(turn, step.position.max(0).unsigned_abs(), index);
        messages.push(message);
    }
    Ok(messages)
}

/// Read what the store knows of the files, not the files.
pub(super) const NO_BYTES: db::AttachmentReadOptions = db::AttachmentReadOptions {
    inline_limit: Some(-1),
    attachment_id: None,
};

const RECORDING: &str = "vis-recording:";

/// A recording without a transcript. The history has its id in place of the sound.
#[derive(Clone, Copy, Debug)]
pub(crate) struct Untold<'a> {
    pub id: &'a str,
    pub media_type: &'a str,
    pub label: &'a str,
}

impl<'a> Untold<'a> {
    pub(crate) fn read(content: &'a Content) -> Option<Self> {
        let Content::Audio { data, media_type } = content else {
            return None;
        };
        let (id, label) = data.strip_prefix(RECORDING)?.split_once(':')?;
        Some(Self {
            id,
            media_type,
            label,
        })
    }
}

/// Add the recordings of a message, as in its first request: the transcript, or the id of
/// the sound. The model can have heard that sound itself.
pub(super) fn attach_recordings(rows: Vec<db::Attachment>, message: &mut Message) {
    let mut media = Media::default();
    for info in rows.into_iter().map(|row| row.info) {
        if !info.media_type.starts_with("audio/") {
            continue;
        }
        let label = info.filename.unwrap_or_else(|| "recording".into());
        let recording = match (info.transcription, info.transcription_status.as_deref()) {
            (Some(words), _) => Recording::Words(words),
            (None, Some("silent")) => Recording::Silent,
            (None, _) => {
                message.parts.push(
                    Content::Audio {
                        media_type: info.media_type,
                        data: format!("{RECORDING}{}:{label}", info.id),
                    }
                    .into(),
                );
                continue;
            }
        };
        media.skipped.push(Skipped::sound(label, recording));
    }
    media.attach(message);
}

/// The places of the delivered messages of these turns, by the id of the queued message.
pub(super) fn places(
    db: &dyn db::Store,
    sid: &str,
    turns: &BTreeMap<String, u64>,
) -> db::Result<BTreeMap<String, Place>> {
    let ids: Vec<_> = turns.keys().cloned().collect();
    let mut steps = db.delivered_input(&ids)?;
    complete(db, sid, &ids, &mut steps)?;
    let mut places = BTreeMap::new();
    for (id, steps) in steps {
        let Some(&turn) = turns.get(&id) else {
            continue;
        };
        for step in steps {
            for (row, index) in step.user_input.iter().zip(0_u64..) {
                places.insert(
                    row.queued_turn_id.to_string(),
                    (turn, step.position.max(0).unsigned_abs(), index),
                );
            }
        }
    }
    Ok(places)
}

/// The steps that a stopped run left without a saved model call, with the messages that
/// they received.
pub(super) fn unfinished(
    db: &dyn db::Store,
    sid: &str,
    turn: &str,
    saved: &[vis_engine::transcript::Step],
) -> db::Result<Vec<ReplayIteration>> {
    let ids = [turn.to_owned()];
    let mut received = db.delivered_input(&ids)?;
    complete(db, sid, &ids, &mut received)?;
    let mut steps = db.unfinished_steps(&ids)?.remove(turn).unwrap_or_default();
    for step in &mut steps {
        step.user_input.clear();
    }
    for step in received.remove(turn).unwrap_or_default() {
        if saved
            .iter()
            .any(|saved| i64::try_from(saved.position) == Ok(step.position))
        {
            continue;
        }
        match steps.iter_mut().find(|old| old.position == step.position) {
            Some(old) => old.user_input = step.user_input,
            None => steps.push(step),
        }
    }
    if !steps.is_empty() {
        let authors = db
            .message_authors(sid, &ids)?
            .remove(turn)
            .unwrap_or_default();
        for row in steps.iter_mut().flat_map(|step| &mut step.user_input) {
            row.author = authors.queued.get(row.queued_turn_id.as_str()).cloned();
        }
    }
    steps.sort_by_key(|step| step.position);
    Ok(steps)
}

#[cfg(test)]
mod tests {
    use super::*;
    use vis_llm_providers::canonical::Content;

    fn line(message: &Message) -> String {
        message
            .parts
            .iter()
            .map(|part| match &part.content {
                Content::Text { text } | Content::ToolResult { text, .. } => text.clone(),
                Content::ToolCall(call) => format!("call {}", call.input["code"]),
                other => format!("{other:?}"),
            })
            .collect::<Vec<_>>()
            .join(" | ")
    }

    fn sent(sid: &str, tid: &str, id: &str, step: u64) -> db::NewAggregate {
        db::NewAggregate {
            extension_id: turns::RECEIPT_OWNER.into(),
            aggregate_key: json!(id),
            kind: json!(turns::SENT),
            index_data: None,
            content: Some(json!({"turn_id":id,"into_turn_id":tid,"iteration":step,
                "request":format!("message {id}")})),
            scope: db::AggregateScope {
                session_soul_id: Some(sid.into()),
                ..Default::default()
            },
        }
    }

    fn turn(db: &dyn db::Store, sid: &str, id: &str) -> db::Result<String> {
        db.turn_create(&db::NewTurn {
            id: Some(id.into()),
            session_id: sid.into(),
            user_request: Some(format!("request {id}")),
            ..Default::default()
        })
    }

    #[tokio::test]
    async fn history_has_each_message_once_at_its_step_and_every_text_step() {
        let home = super::super::tests::Shadow::new();
        let (store, opened, worker) =
            NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
        opened.await.unwrap().unwrap();
        let (sid, fork) = store
            .call(|w| {
                let db = &*w.db;
                let sid = db.session_create(&db::NewSession {
                    root: "/delivered".into(),
                    ..Default::default()
                })?;
                let row = |id: &str| json!({"queued_turn_id":id,"request":format!("message {id}")});
                let old = turn(db, &sid, "old")?;
                let form = vis_contract::calls::StoredCall {
                    src: Some("read()".into()),
                    stdout: Some("result".into()),
                    tool_name: Some("execute".into()),
                    tool_call_id: Some("live".into()),
                    ..Default::default()
                };
                for (forms, prose, input) in [
                    (vec![], Some("Only text."), None),
                    (vec![form], None, Some(vec![StepUserInput::read(row("a")).unwrap()])),
                    (vec![], Some("The answer."), None),
                ] {
                    db.iteration_append(&db::NewIteration {
                        turn_id: old.clone(),
                        forms,
                        assistant_prose: prose.map(str::to_owned),
                        user_input: input,
                        ..Default::default()
                    })?;
                }
                // The step view that a stop left has "a" again, and "queued" and "own".
                let view = json!({"id":"old:4","position":4,"revision":1,"status":"interrupted","blocks":[],
                    "user_input":[row("a"),row("b"),row("queued"),row("own")]});
                db.step_put(&old, None, &db::PackedStep::new(&vis_contract::gateway::StepRecord::read(view).unwrap())?)?;
                // "b" has a view and a receipt, "c" has only the receipt.
                for (id, step) in [("b", 4), ("c", 5)] {
                    db.extension_aggregate_put(&sent(&sid, &old, id, step))?;
                }
                db.turn_finish(
                    &old,
                    &db::FinishTurn {
                        status: Some(db::TurnStatus::Interrupted),
                        content: Some(crate::store::prose("The answer.")),
                        ..Default::default()
                    },
                )?;
                let own = turn(db, &sid, "own")?;
                db.turn_finish(&own, &db::FinishTurn::default())?;
                db.replace_session_queue(
                    &sid,
                    &db::QueueUpdate {
                        turns: vec![db::PendingTurnInput {
                            turn_id: "queued".into(),
                            payload: json!({}),
                        }],
                        ..Default::default()
                    },
                )?;
                turn(db, &sid, "current")?;
                let fork = db.session_fork_with_state(&sid, "old", "/delivered", &mut |_, _| Ok(()))?.unwrap();
                turn(db, &fork, "fork-current")?;
                Ok((sid, fork))
            })
            .await
            .unwrap();
        let read = async |sid: &str, current: &str| {
            store
                .model_history(
                    sid.into(),
                    current.into(),
                    Some("execute".into()),
                    "code".into(),
                    None,
                )
                .await
                .unwrap()
        };
        let history = read(&sid, "current").await;
        let lines: Vec<_> = history.messages.iter().map(line).collect();
        assert_eq!(
            lines[..9],
            [
                "request old",
                "Only text.",
                "message a",
                "call \"read()\"",
                "# t1/i2\nresult",
                "message b",
                "message c",
                "The answer.",
                "The previous turn was interrupted.",
            ]
        );
        assert_eq!(lines[9], "request own");
        // A second read has the same bytes, and its estimate counts every message.
        let mut estimate = vis_engine::request_health::HistoryEstimate::default();
        for (turn, span) in &history.turns {
            assert!(*turn > 0);
            estimate.extend(&history.messages[span.clone()]);
        }
        assert_eq!(
            history.estimate.estimated_tokens(),
            estimate.estimated_tokens()
        );
        // A fold of a step leaves the words of the user.
        let scope = vis_engine::fold::Scope {
            turn: 1,
            iteration: 2,
        };
        assert_eq!(history.steps[&scope], 3..5);
        let ledger = vis_engine::fold::FoldSnapshot::committed(
            Default::default(),
            vec![
                serde_json::from_value(json!({"issued_turn":3,"scopes":["t1/i2"],"gist":"short"}))
                    .unwrap(),
            ],
        );
        let mut messages = history.messages.clone();
        folds::Prior {
            start: 0,
            count: messages.len(),
            history: history.clone(),
        }
        .project(&mut messages, &ledger.visibility());
        let folded: Vec<_> = messages.iter().map(line).collect();
        assert_eq!(folded[2], "message a");
        assert!(!folded.iter().any(|text| text.contains("read()")));

        let copy = read(&fork, "fork-current").await;
        let copied: Vec<_> = copy.messages.iter().map(line).collect();
        assert_eq!(copied[..6], lines[..6]);
        drop(store);
        worker.join().unwrap();
    }
}
