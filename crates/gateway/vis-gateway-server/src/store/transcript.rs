use super::steps;
use super::*;
use vis_contract::{
    gateway::{
        AttachmentAudience, AttachmentOrigin, IterationAttachment, IterationAttachmentStorage,
        TranscriptionStatus, TurnAttachment, TurnAttachmentSource,
    },
    nullable::Nullable,
    view::LiveOwner,
};

impl NativeStore {
    pub(crate) fn recording_rows(
        &self,
        sid: String,
        turn: String,
        queued: Option<String>,
    ) -> StoreFuture<'_, Vec<db::Attachment>> {
        self.read(move |r| {
            let opt = db::AttachmentReadOptions {
                inline_limit: Some(-1),
                ..Default::default()
            };
            if let Some(id) = queued {
                r.db.sent_attachments(&sid, &id, &opt)
            } else {
                Ok(r.db
                    .turns_attachments(std::slice::from_ref(&turn), &opt)?
                    .remove(&turn)
                    .unwrap_or_default())
            }
        })
    }

    /// The files of a message that the user sent into a running turn, as the queue had them.
    pub(crate) fn sent_files(
        &self,
        sid: String,
        id: String,
    ) -> StoreFuture<'_, Vec<serde_json::Map<String, Value>>> {
        self.read(move |r| {
            let rows =
                r.db.sent_attachments(&sid, &id, &db::AttachmentReadOptions::default())?;
            Ok(rows
                .into_iter()
                .map(|row| {
                    [
                        ("media_type", Some(row.info.media_type)),
                        ("filename", row.info.filename),
                        ("base64", row.base64.flatten()),
                    ]
                    .into_iter()
                    .filter_map(|(key, value)| Some((key.to_owned(), json!(value?))))
                    .collect()
                })
                .collect())
        })
    }

    pub(crate) fn recording_bytes(&self, id: String) -> StoreFuture<'_, Option<Vec<u8>>> {
        self.read(move |r| r.db.attachment_bytes(&id))
    }

    pub(crate) fn save_transcription(
        &self,
        run: String,
        id: String,
        text: Option<String>,
        segments: Option<Value>,
    ) -> StoreFuture<'_, ()> {
        self.call(move |w| {
            w.db.save_transcription(&run, &id, text.as_deref(), segments.as_ref())
        })
    }
}

pub(super) fn load(
    db: &dyn db::Store,
    logs: &Path,
    sid: &str,
    query: TranscriptQuery,
) -> db::Result<TranscriptPage> {
    let page = db.session_turn_window(sid, query.limit.unwrap_or(i64::MAX), query.offset)?;
    let ids = page.turns.into_iter().map(|t| t.id).collect::<Vec<_>>();
    let mut turns = db.session_read_turns(sid, &ids)?;
    let mut steps = steps::load(db, sid, &turns, query.step_limit)?;
    // The routing trace of a fallback call is only in the logs.
    let fallbacks = steps
        .values()
        .flat_map(|found| &found.calls)
        .filter(|call| call.route.is_llm_fallback)
        .map(|call| call.iteration_id.clone())
        .collect();
    let mut routing = db::logs::read_routing(logs, sid, &fallbacks);
    for call in steps.values_mut().flat_map(|found| &mut found.calls) {
        call.route.llm_routing_trace = routing.remove(&call.iteration_id);
    }
    let inline_limit = match query.attachments {
        TranscriptAttachments::InlineSmall => Some(256 * 1024),
        TranscriptAttachments::Descriptors => Some(-1),
        TranscriptAttachments::Full => None,
    };
    let mut attachments = db.turns_attachments(
        &ids,
        &db::AttachmentReadOptions {
            inline_limit,
            ..Default::default()
        },
    )?;
    let mut by_turn = BTreeMap::<String, Vec<Value>>::new();
    let mut agents = db.agent_list(Some(sid))?;
    agents.retain_mut(|agent| {
        // A row without turn_ids worked only in the turn that started it.
        if agent.turn_ids.is_empty() {
            agent.turn_ids.push(agent.team_id.clone());
        }
        agent.turn_ids.iter().any(|id| turns.contains_key(id))
    });
    for mut row in agents::display_rows(db, agents)? {
        if let Some(fields) = row.as_object_mut() {
            fields.remove("spawn_key");
            fields.remove("spawn_fingerprint");
        }
        let agent_ids = row
            .get("turn_ids")
            .and_then(Value::as_array)
            .into_iter()
            .flatten()
            .filter_map(Value::as_str);
        for id in agent_ids {
            if turns.contains_key(id) {
                by_turn.entry(id.to_owned()).or_default().push(row.clone());
            }
        }
    }
    let mut clocks = db.team_clocks(sid)?;
    let rows = ids
        .into_iter()
        .filter_map(|id| {
            let turn = turns.remove(&id)?;
            let found = steps.remove(&id).unwrap_or_default();
            let mut fields = turn_fields(&turn);
            fields["request"] = json!(turn_request(&turn));
            // `display_request` stays when it is set: the request with each paste folded.
            if let Some(a) = attachments.remove(&id) {
                let visible: Vec<_> = a
                    .into_iter()
                    .filter(|a| {
                        a.info.audience != "model"
                            && !tool_output::is_output(a.info.storage_uri.as_deref())
                    })
                    .collect();
                if !visible.is_empty() {
                    fields["attachments"] = json!(visible);
                }
            }
            if let Some(agents) = by_turn.remove(&id) {
                fields["agents"] = json!(agents);
                if let Some(clock) = clocks.remove(&id) {
                    fields["team_clock"] = json!(clock);
                }
            }
            Some(TranscriptTurn {
                id,
                fields,
                revisions: found.revisions,
                steps: found.steps,
                calls: found.calls,
            })
        })
        .collect();
    Ok(TranscriptPage {
        total: page.total,
        offset: page.offset,
        rows,
    })
}

/// The stored turn, with the status that every other read gives.
fn turn_fields(turn: &db::Turn) -> Value {
    let mut fields = json!(turn);
    if turn.is_cancelled() {
        fields["status"] = json!("cancelled");
    } else if turn.meta.status == db::TurnStatus::Interrupted
        && let Some(fields) = fields.as_object_mut()
    {
        // An old row of a stopped gateway also names a cancel.
        fields.remove("prior_outcome");
    }
    fields
}

/// Turns for `read_session`: each turn's own row with its block counts, and with
/// `with_steps` its steps, without agents or turn attachments.
pub(super) fn history(
    db: &dyn db::Store,
    sid: &str,
    offset: i64,
    limit: i64,
    with_steps: bool,
) -> db::Result<TranscriptPage> {
    let page = db.session_turn_window(sid, limit, Some(offset))?;
    let ids = page.turns.into_iter().map(|t| t.id).collect::<Vec<_>>();
    let mut turns = db.session_read_turns(sid, &ids)?;
    let mut counts = db.turns_block_counts(&ids)?;
    let mut steps = if with_steps {
        steps::load(db, sid, &turns, None)?
    } else {
        BTreeMap::new()
    };
    let rows = ids
        .into_iter()
        .filter_map(|id| {
            let turn = turns.remove(&id)?;
            let count = counts.remove(&id).unwrap_or_default();
            let found = steps.remove(&id).unwrap_or_default();
            let mut fields = turn_fields(&turn);
            fields["request"] = json!(turn_request(&turn));
            fields["block_count"] = json!(count.blocks);
            fields["failed_block_count"] = json!(count.failed);
            Some(TranscriptTurn {
                id,
                fields,
                revisions: found.revisions,
                steps: found.steps,
                calls: found.calls,
            })
        })
        .collect();
    Ok(TranscriptPage {
        total: page.total,
        offset: page.offset,
        rows,
    })
}

fn descriptor(iteration: &str, index: u64, info: db::AttachmentInfo) -> IterationAttachment {
    let reference = info
        .storage_uri
        .as_deref()
        .and_then(|uri| uri.strip_prefix("vis-ref://"))
        .filter(|path| !path.is_empty());
    IterationAttachment {
        index,
        attachment_id: info.id,
        iteration_id: iteration.to_owned(),
        tool_call_id: info.tool_call_id,
        kind: info.kind,
        media_type: info.media_type,
        filename: info.filename,
        version: natural(info.version),
        audience: AttachmentAudience::from_wire(&info.audience).unwrap_or(AttachmentAudience::Both),
        size: natural(info.size),
        storage: reference.map(|_| IterationAttachmentStorage::Reference),
        path: reference.map(str::to_owned),
        transcription: info.transcription.filter(|text| !text.is_empty()),
        transcription_status: info
            .transcription_status
            .and_then(|status| TranscriptionStatus::from_wire(&status)),
        transcription_segments: rows(info.transcription_segments),
        duration_ms: info.duration_ms.map(natural),
        peaks: rows(info.peaks),
        view_id: info.view_id,
        owner: info.owner.map(live_owner),
    }
}

/// A file that a person or a tool added to a turn, with its bytes when they are small.
pub(super) fn turn_file(row: db::Attachment) -> TurnAttachment {
    let info = row.info;
    TurnAttachment {
        id: info.id,
        source: match info.source {
            db::AttachmentSource::User => TurnAttachmentSource::User,
            db::AttachmentSource::Tool => TurnAttachmentSource::Tool,
        },
        tool_call_id: info.tool_call_id,
        position: natural(info.position),
        kind: info.kind,
        media_type: info.media_type,
        filename: info.filename,
        reference: info.reference,
        version: natural(info.version),
        audience: AttachmentAudience::from_wire(&info.audience).unwrap_or(AttachmentAudience::Both),
        storage_uri: info.storage_uri,
        size: natural(info.size),
        queued_turn_id: info.queued_turn_id.map(Into::into),
        base64: row.base64.map_or(Nullable::Absent, Nullable::from),
        transcription: info.transcription,
        transcription_status: info
            .transcription_status
            .and_then(|status| TranscriptionStatus::from_wire(&status)),
        transcription_segments: rows(info.transcription_segments),
        duration_ms: info.duration_ms.map(natural),
        peaks: rows(info.peaks),
        view_id: info.view_id,
        owner: info.owner.map(live_owner),
        origin: info.origin.map(|origin| AttachmentOrigin {
            author: origin.author,
            delivery: origin.delivery,
            version: origin.version,
        }),
    }
}

fn live_owner(owner: db::AttachmentOwner) -> LiveOwner {
    LiveOwner {
        invocation_id: owner.invocation_id,
        activity_id: owner.activity_id,
    }
}

/// The rows of a stored list. An empty one shows as none.
fn rows<T: serde::de::DeserializeOwned>(value: Option<Value>) -> Option<Vec<T>> {
    let rows: Vec<T> = serde_json::from_value(value?).ok()?;
    Some(rows).filter(|rows| !rows.is_empty())
}

fn natural(value: i64) -> u64 {
    value.try_into().unwrap_or_default()
}

/// The files of a model call that a reader gets, each at its place among all of them.
fn visible(rows: Vec<db::AttachmentMeta>) -> impl Iterator<Item = (u64, db::AttachmentInfo)> {
    let rows = rows.into_iter().map(|row| row.info);
    // Filter after numbering: visible siblings keep the same download URLs.
    (0..)
        .zip(rows.filter(|info| info.audience != "model"))
        .filter(|(_, info)| !tool_output::is_output(info.storage_uri.as_deref()))
}

pub(super) fn descriptors(
    iteration: &str,
    rows: Vec<db::AttachmentMeta>,
) -> Vec<IterationAttachment> {
    visible(rows)
        .map(|(index, info)| descriptor(iteration, index, info))
        .collect()
}

pub(super) fn artifacts(db: &dyn db::Store, sid: &str) -> db::Result<Vec<Value>> {
    let ordinal: BTreeMap<_, _> = db
        .session_turns_meta(sid)?
        .into_iter()
        .enumerate()
        .map(|(i, turn)| (turn.id, i + 1))
        .collect();
    let mut grouped = BTreeMap::<(usize, String, String), Vec<db::AttachmentMeta>>::new();
    for row in db.session_attachments_meta(sid)? {
        if let Some(iteration) = row.iteration_id {
            let turn = ordinal.get(&row.turn_soul_id).copied().unwrap_or_default();
            grouped
                .entry((turn, iteration, row.turn_soul_id))
                .or_default()
                .push(row.attachment);
        }
    }
    Ok(grouped
        .into_iter()
        .flat_map(|((turn, iteration, id), mut group)| {
            group.sort_by(|a, b| {
                a.info
                    .tool_call_id
                    .cmp(&b.info.tool_call_id)
                    .then(a.info.position.cmp(&b.info.position))
            });
            visible(group).map(move |(index, mut info)| {
                let origin = info.origin.take();
                let mut row = json!(descriptor(&iteration, index, info));
                if let Some(origin) = origin {
                    row["origin"] = json!(origin);
                }
                row["turn"] = json!(turn);
                row["turn_id"] = json!(id);
                row
            })
        })
        .collect())
}

pub(super) fn artifact_meta(
    db: &dyn db::Store,
    sid: &str,
    iteration: &str,
    index: usize,
) -> db::Result<Option<db::AttachmentInfo>> {
    if !db
        .session_attachments_meta(sid)?
        .iter()
        .any(|a| a.iteration_id.as_deref() == Some(iteration))
    {
        return Ok(None);
    }
    Ok(db
        .iteration_attachments_meta(iteration)?
        .into_iter()
        .map(|a| a.info)
        .filter(|a| a.audience != "model")
        .nth(index)
        .filter(|row| !tool_output::is_output(row.storage_uri.as_deref())))
}

pub(super) fn bytes(
    db: &dyn db::Store,
    sid: &str,
    iteration: &str,
    index: usize,
) -> db::Result<Option<ArtifactBytes>> {
    let Some(found) = artifact_meta(db, sid, iteration, index)? else {
        return Ok(None);
    };
    attachment_bytes(db, found)
}

fn attachment_bytes(
    db: &dyn db::Store,
    found: db::AttachmentInfo,
) -> db::Result<Option<ArtifactBytes>> {
    Ok(db.attachment_bytes(&found.id)?.map(|bytes| ArtifactBytes {
        media_type: found.media_type,
        bytes,
    }))
}

pub(super) fn turn_attachments(
    db: &dyn db::Store,
    sid: &str,
    turn: &str,
    attachment_id: Option<String>,
    descriptors: bool,
) -> db::Result<Option<Vec<db::Attachment>>> {
    let options = db::AttachmentReadOptions {
        inline_limit: descriptors.then_some(-1),
        attachment_id,
    };
    let mut rows = if db.session_turn(sid, turn)?.is_some() {
        db.turns_attachments(&[turn.into()], &options)?
            .remove(turn)
            .unwrap_or_default()
    } else {
        db.sent_attachments(sid, turn, &options)?
    };
    rows.retain(|a| {
        a.info.audience != "model" && !tool_output::is_output(a.info.storage_uri.as_deref())
    });
    Ok((!rows.is_empty()).then_some(rows))
}

pub(super) fn turn_bytes(
    db: &dyn db::Store,
    sid: &str,
    turn: &str,
    attachment: &str,
) -> db::Result<Option<ArtifactBytes>> {
    let Some(found) = turn_attachments(db, sid, turn, Some(attachment.into()), true)?
        .and_then(|rows| rows.into_iter().next())
    else {
        return Ok(None);
    };
    attachment_bytes(db, found.info)
}
