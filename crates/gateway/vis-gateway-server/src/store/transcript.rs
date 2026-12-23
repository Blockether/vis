use super::steps;
use super::*;

impl NativeStore {
    pub(crate) fn recording_rows(
        &self,
        sid: String,
        turn: String,
        queued: Option<String>,
    ) -> StoreFuture<'_, Vec<db::Attachment>> {
        self.call(move |w| {
            let opt = db::AttachmentReadOptions {
                inline_limit: Some(-1),
                ..Default::default()
            };
            if let Some(id) = queued {
                w.db.sent_attachments(&sid, &id, &opt)
            } else {
                Ok(w.db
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
        self.call(move |w| {
            let rows =
                w.db.sent_attachments(&sid, &id, &db::AttachmentReadOptions::default())?;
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
        .filter(|call| call["is_llm_fallback"] == true)
        .filter_map(|call| call["iteration_id"].as_str().map(str::to_owned))
        .collect();
    let mut routing = db::logs::read_routing(logs, sid, &fallbacks);
    for call in steps.values_mut().flat_map(|found| &mut found.calls) {
        if let Some(trace) = call["iteration_id"]
            .as_str()
            .and_then(|id| routing.remove(id))
        {
            call["llm_routing_trace"] = json!(trace);
        }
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
            // The turn has the route of its last call. A step names only its model.
            let last = found.calls.last();
            if let Some(fields) = fields.as_object_mut() {
                for key in ["llm_selected", "llm_actual", "llm_routing_trace"] {
                    let value = last.map_or(Value::Null, |call| call[key].clone());
                    fields.insert(key.into(), value);
                }
            }
            fields["is_llm_fallback"] =
                json!(last.is_some_and(|call| call["is_llm_fallback"] == true));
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

fn descriptor(iteration: &str, index: usize, info: db::AttachmentInfo) -> Value {
    let mut row = json!({"index":index,"iteration_id":iteration,"tool_call_id":info.tool_call_id,
        "kind":info.kind,"media_type":info.media_type,"filename":info.filename,"version":info.version,
        "audience":info.audience,"size":info.size,"attachment_id":info.id});
    if let Some(view) = info.view_id {
        row["view_id"] = json!(view);
    }
    if let Some(owner) = info.owner {
        row["owner"] = json!(owner);
    }
    if let Some(origin) = info.origin {
        row["origin"] = json!(origin);
    }
    if let Some(path) = info
        .storage_uri
        .as_deref()
        .and_then(|u| u.strip_prefix("vis-ref://"))
        .filter(|p| !p.is_empty())
    {
        row["storage"] = json!("reference");
        row["path"] = json!(path);
    }
    if let Some(t) = info.transcription.filter(|s| !s.is_empty()) {
        row["transcription"] = json!(t);
    }
    if let Some(t) = info.transcription_status.filter(|s| !s.is_empty()) {
        row["transcription_status"] = json!(t);
    }
    if let Some(t) = info.transcription_segments.filter(nonempty_array) {
        row["transcription_segments"] = t;
    }
    if let Some(duration) = info.duration_ms {
        row["duration_ms"] = json!(duration);
    }
    if let Some(peaks) = info.peaks.filter(nonempty_array) {
        row["peaks"] = peaks;
    }
    row
}

fn nonempty_array(value: &Value) -> bool {
    value.as_array().is_some_and(|rows| !rows.is_empty())
}

pub(super) fn descriptors(iteration: &str, rows: Vec<db::AttachmentMeta>) -> Vec<Value> {
    rows.into_iter()
        .filter(|row| row.info.audience != "model")
        .enumerate()
        // Filter after numbering: visible siblings keep the same download URLs.
        .filter(|(_, row)| !tool_output::is_output(row.info.storage_uri.as_deref()))
        .map(|(index, row)| descriptor(iteration, index, row.info))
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
            descriptors(&iteration, group)
                .into_iter()
                .map(move |mut d| {
                    d["turn"] = json!(turn);
                    d["turn_id"] = json!(id);
                    d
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
