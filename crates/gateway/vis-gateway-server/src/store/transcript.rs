use super::steps;
use super::*;
use vis_codec::wire::canonical_json_len;
use vis_contract::{
    agents::Agent,
    event::TurnFile,
    steps::{IterationAttachment, IterationAttachmentStorage, SessionArtifact},
    turns::{
        AttachmentAudience, MessageAuthor, RequestFile, TranscriptTurn, TranscriptTurnStatus,
        TranscriptTurnType, TranscriptionStatus, TurnAttachment, TurnCouncil,
    },
    voice::SpeechSegment,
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
    pub(crate) fn sent_files(&self, sid: String, id: String) -> StoreFuture<'_, Vec<RequestFile>> {
        self.read(move |r| {
            let rows =
                r.db.sent_attachments(&sid, &id, &db::AttachmentReadOptions::default())?;
            Ok(rows
                .into_iter()
                .map(|row| RequestFile {
                    file: TurnFile {
                        media_type: Some(row.info.media_type),
                        filename: row.info.filename,
                        ..Default::default()
                    },
                    base64: row.base64.given().flatten(),
                    ..Default::default()
                })
                .collect())
        })
    }

    pub(crate) fn recording_bytes(&self, id: String) -> StoreFuture<'_, Option<Vec<u8>>> {
        self.read(move |r| r.db.attachment_bytes(&id))
    }

    pub(crate) fn save_transcription(
        &self,
        run: db::TurnStateId,
        id: String,
        text: Option<String>,
        segments: Option<Vec<SpeechSegment>>,
    ) -> StoreFuture<'_, ()> {
        self.call(move |w| {
            w.db.save_transcription(&run, &id, text.as_deref(), segments.as_deref())
        })
    }
}

/// The turns whose steps are read together. The page can be full after a few of them.
const TURNS_AT_ONCE: usize = 4;

pub(super) fn load(
    db: &dyn db::Store,
    logs: &Path,
    sid: &str,
    query: TranscriptQuery,
) -> db::Result<TranscriptPage> {
    let page = db.session_turn_window(sid, query.limit.unwrap_or(i64::MAX), query.offset)?;
    let mut ids = page.turns.into_iter().map(|t| t.id).collect::<Vec<_>>();
    let mut turns = db.session_read_turns(sid, &ids)?;
    let mut authors = db.message_authors(sid, &ids)?;
    let mut steps = BTreeMap::new();
    let mut bytes = 0_usize;
    let mut first = ids.len();
    let read = query.step_limit.into();
    while first > 0 && query.page_bytes.is_none_or(|most| bytes <= most) {
        let from = first.saturating_sub(TURNS_AT_ONCE);
        let part = ids.get(from..first).unwrap_or_default();
        let found = steps::load(db, sid, part, &turns, &authors, &read)?;
        // Only a page with more turns needs the size of these.
        if from > 0 {
            let shown = found.values().flat_map(|turn| &turn.steps);
            bytes = shown.fold(bytes, |sum, step| {
                sum.saturating_add(canonical_json_len(step))
            });
        }
        steps.extend(found);
        first = from;
    }
    // The page is full before these turns.
    let skipped = i64::try_from(first).unwrap_or(i64::MAX);
    for id in ids.drain(..first) {
        turns.remove(&id);
    }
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
    let mut by_turn = BTreeMap::<String, Vec<Agent>>::new();
    let mut agents = db.agent_list(Some(sid))?;
    agents.retain_mut(|agent| {
        // A row without turn_ids worked only in the turn that started it.
        if agent.turn_ids.is_empty() {
            agent.turn_ids.push(agent.team_id.clone());
        }
        agent.turn_ids.iter().any(|id| turns.contains_key(id))
    });
    for agent in agents::with_notes(db, agents)? {
        for id in agent.turn_ids.iter().flatten() {
            let id = id.as_str();
            if turns.contains_key(id) {
                let team = by_turn.entry(id.to_owned()).or_default();
                team.push(agent.clone());
            }
        }
    }
    let mut clocks = db.team_clocks(sid)?;
    let rows = ids
        .into_iter()
        .filter_map(|id| {
            let turn = turns.remove(&id)?;
            let found = steps.remove(&id).unwrap_or_default();
            let mut files = attachments.remove(&id).unwrap_or_default();
            files.retain(|a| {
                a.info.audience != "model" && !tool_output::is_output(a.info.storage_uri.as_deref())
            });
            let agents = by_turn.remove(&id);
            let files: Vec<_> = files.into_iter().map(turn_file).collect();
            let turn = TranscriptTurn {
                attachments: Some(files).filter(|files| !files.is_empty()),
                team_clock: clocks.remove(&id).filter(|_| agents.is_some()),
                agents,
                revisions: found.revisions,
                steps: found.steps,
                ..transcript_turn(turn, authors.remove(&id).unwrap_or_default())
            };
            Some(StoredTurn {
                turn,
                counts: BlockCounts::default(),
                calls: found.calls,
            })
        })
        .collect();
    Ok(TranscriptPage {
        total: page.total,
        offset: page.offset.saturating_add(skipped),
        rows,
    })
}

/// Project only verified, session-scoped authors onto the stored Council batch.
pub(crate) fn council_authors(council: &mut TurnCouncil, authors: &db::MessageAuthors) {
    for entry in council.entries.iter_mut().flatten() {
        entry.author = Some(
            authors
                .council
                .get(&entry.entry_id)
                .cloned()
                .unwrap_or(MessageAuthor::Unknown),
        );
    }
}

/// The stored turn, with the status that every other read gives. It has no steps yet.
fn transcript_turn(mut turn: db::Turn, authors: db::MessageAuthors) -> TranscriptTurn {
    if let Some(council) = &mut turn.council {
        council_authors(council, &authors);
    }
    let is_cancelled = turn.is_cancelled();
    let status = match turn.meta.status {
        db::TurnStatus::Running => TranscriptTurnStatus::Running,
        db::TurnStatus::Done => TranscriptTurnStatus::Done,
        db::TurnStatus::Error => TranscriptTurnStatus::Error,
        // The store has no such status: it keeps a cancelled turn as an interrupted one.
        db::TurnStatus::Interrupted if is_cancelled => TranscriptTurnStatus::Cancelled,
        db::TurnStatus::Interrupted => TranscriptTurnStatus::Interrupted,
    };
    // An old row of a stopped gateway also names a cancel.
    let outcome = turn.prior_outcome;
    let outcome = outcome.filter(|_| status != TranscriptTurnStatus::Interrupted);
    TranscriptTurn {
        request: turn_request(&turn),
        turn_id: turn.meta.id.into(),
        r#type: TranscriptTurnType::Turn,
        session_state_id: turn.session_state_id.to_string(),
        position: turn.meta.position,
        created_at: turn.meta.created_at,
        status,
        prior_outcome: outcome.map(|outcome| outcome.as_str().to_owned()),
        display_request: turn.display_request,
        author: Some(authors.initial),
        request_kind: turn.meta.request_kind,
        council: turn.council,
        content: turn.content,
        error: turn.error,
        attachments: None,
        agents: None,
        team_clock: None,
        revisions: Vec::new(),
        steps: Vec::new(),
        iteration_count: natural(turn.iteration_count),
        duration_ms: natural(turn.duration_ms),
        input_tokens: natural(turn.input_tokens),
        input_regular_tokens: natural(turn.input_regular_tokens),
        input_cache_write_tokens: natural(turn.input_cache_write_tokens),
        input_cache_read_tokens: natural(turn.input_cache_read_tokens),
        output_tokens: natural(turn.output_tokens),
        output_reasoning_tokens: natural(turn.output_reasoning_tokens),
        total_cost: turn.total_cost,
        provider: turn.provider,
        model: turn.model,
        llm_selected: None,
        llm_actual: None,
        is_llm_fallback: false,
        llm_routing_trace: None,
        tokens_per_second: None,
        meta_summary: None,
        meta_fallback_note: None,
    }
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
    let mut authors = db.message_authors(sid, &ids)?;
    let mut steps = if with_steps {
        steps::load(db, sid, &ids, &turns, &authors, &StepRead::All)?
    } else {
        BTreeMap::new()
    };
    let rows = ids
        .into_iter()
        .filter_map(|id| {
            let turn = turns.remove(&id)?;
            let count = counts.remove(&id).unwrap_or_default();
            let found = steps.remove(&id).unwrap_or_default();
            let turn = TranscriptTurn {
                revisions: found.revisions,
                steps: found.steps,
                ..transcript_turn(turn, authors.remove(&id).unwrap_or_default())
            };
            Some(StoredTurn {
                turn,
                counts: BlockCounts {
                    blocks: natural(count.blocks),
                    failed: natural(count.failed),
                },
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
        transcription_segments: info.transcription_segments.filter(|rows| !rows.is_empty()),
        duration_ms: info.duration_ms.map(natural),
        peaks: info.peaks.filter(|rows| !rows.is_empty()),
        view_id: info.view_id,
        owner: info.owner,
    }
}

/// A file that a person or a tool added to a turn, with its bytes when they are small.
pub(super) fn turn_file(row: db::Attachment) -> TurnAttachment {
    let info = row.info;
    TurnAttachment {
        id: info.id,
        source: info.source,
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
        base64: row.base64,
        transcription: info.transcription,
        transcription_status: info
            .transcription_status
            .and_then(|status| TranscriptionStatus::from_wire(&status)),
        transcription_segments: info.transcription_segments.filter(|rows| !rows.is_empty()),
        duration_ms: info.duration_ms.map(natural),
        peaks: info.peaks.filter(|rows| !rows.is_empty()),
        view_id: info.view_id,
        owner: info.owner,
        origin: info.origin,
    }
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

pub(super) fn artifacts(db: &dyn db::Store, sid: &str) -> db::Result<Vec<SessionArtifact>> {
    let ordinal: BTreeMap<_, _> = db
        .session_turns_meta(sid)?
        .into_iter()
        .zip(1..)
        .map(|(turn, number)| (turn.id, number))
        .collect();
    let mut grouped = BTreeMap::<(u64, String, String), Vec<db::AttachmentMeta>>::new();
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
            visible(group).map(move |(index, mut info)| SessionArtifact {
                origin: info.origin.take(),
                file: descriptor(&iteration, index, info),
                turn,
                turn_id: id.as_str().into(),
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
