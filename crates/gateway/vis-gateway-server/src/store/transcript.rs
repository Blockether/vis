use super::*;
use vis_gateway_core::activity::history_id;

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

    pub(crate) fn recording_bytes(&self, id: String) -> StoreFuture<'_, Option<Vec<u8>>> {
        self.call(move |w| w.db.attachment_bytes(&id))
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
    let mut steps = db.turns_iterations(
        &ids,
        db::IterationReadOptions {
            request_health: false,
        },
    )?;
    let step_ids: Vec<_> = steps.values().flatten().map(|i| i.id.clone()).collect();
    let mut step_attachments = db.iterations_attachments_meta(&step_ids)?;
    let activity = activity_pages(db, sid, steps.values().flatten())?;
    let mut routing = routing_traces(logs, sid, steps.values().flatten());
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
            let iter = steps.remove(&id).unwrap_or_default();
            let mut fields = json!(turn);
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
            let mut iterations: Vec<Value> = iter
                .into_iter()
                .map(|it| display_iteration(it, &mut step_attachments, &activity, &mut routing))
                .collect();
            vis_gateway_core::trace_run::stamp_turn_error(&mut iterations, fields.get("error"));
            vis_gateway_core::trace_run::assign(&mut iterations);
            Some(TranscriptTurn {
                id,
                fields,
                iterations,
            })
        })
        .collect();
    Ok(TranscriptPage {
        total: page.total,
        offset: page.offset,
        rows,
    })
}

/// Turns for `read_session`: each turn's own row with its block counts, and with
/// `steps` the iterations it ran, without attachments, activity or agents. Only
/// the columns the index shows are read.
pub(super) fn history(
    db: &dyn db::Store,
    sid: &str,
    offset: i64,
    limit: i64,
    steps: bool,
) -> db::Result<TranscriptPage> {
    let page = db.session_turn_window(sid, limit, Some(offset))?;
    let ids = page.turns.into_iter().map(|t| t.id).collect::<Vec<_>>();
    let mut turns = db.session_read_turns(sid, &ids)?;
    let mut counts = db.turns_block_counts(&ids)?;
    let mut iterations = if steps {
        db.turns_history_steps(&ids)?
    } else {
        BTreeMap::new()
    };
    let rows = ids
        .into_iter()
        .filter_map(|id| {
            let turn = turns.remove(&id)?;
            let count = counts.remove(&id).unwrap_or_default();
            let mut fields = json!(turn);
            fields["request"] = json!(turn_request(&turn));
            fields["block_count"] = json!(count.blocks);
            fields["failed_block_count"] = json!(count.failed);
            let mut rows: Vec<Value> = iterations
                .remove(&id)
                .unwrap_or_default()
                .into_iter()
                .map(|step| {
                    let mut forms = step.forms;
                    forms.iter_mut().for_each(display_stdout);
                    json!({"id": step.id, "position": step.position, "status": step.status,
                        "duration_ms": step.duration_ms,
                        "llm_actual": {"provider": step.provider, "model": step.model},
                        "forms": forms})
                })
                .collect();
            vis_gateway_core::trace_run::stamp_turn_error(&mut rows, fields.get("error"));
            Some(TranscriptTurn {
                id,
                fields,
                iterations: rows,
            })
        })
        .collect();
    Ok(TranscriptPage {
        total: page.total,
        offset: page.offset,
        rows,
    })
}

fn activity_pages<'a>(
    db: &dyn db::Store,
    sid: &str,
    steps: impl Iterator<Item = &'a db::Iteration>,
) -> db::Result<BTreeMap<String, Value>> {
    use std::collections::BTreeSet;
    let ids = steps
        .filter_map(|it| it.forms.as_ref())
        .flatten()
        .filter_map(history_id)
        .collect::<BTreeSet<_>>();
    let mut found = BTreeMap::new();
    for id in ids {
        if let Some(page) = activity::page(
            db,
            sid,
            id,
            ActivityQuery {
                after: 0,
                limit: 32,
                search: None,
            },
        )? {
            found.insert(id.to_owned(), page.projection);
        }
    }
    Ok(found)
}

pub(super) fn trace(
    db: &dyn db::Store,
    logs: &Path,
    sid: &str,
    turn: &str,
    before: Option<usize>,
    revision: Option<&str>,
) -> db::Result<Value> {
    let trace = db.turn_trace(turn, before, revision)?;
    let mut attachments = db.iterations_attachments_meta(
        &trace
            .iterations
            .iter()
            .map(|it| it.id.clone())
            .collect::<Vec<_>>(),
    )?;
    let activity = activity_pages(db, sid, trace.iterations.iter())?;
    let mut routing = routing_traces(logs, sid, trace.iterations.iter());
    let mut iterations: Vec<Value> = trace
        .iterations
        .into_iter()
        .map(|it| display_iteration(it, &mut attachments, &activity, &mut routing))
        .collect();
    // A prefix starts at the first step, so its runs are the runs of the full trace.
    vis_gateway_core::trace_run::assign(&mut iterations);
    let mut answer = json!({ "iterations": iterations });
    if let Some(revision) = trace.prefix_revision {
        answer["prefix_revision"] = json!(revision);
    }
    if let Some(revision) = trace.trace_revision {
        answer["trace_revision"] = json!(revision);
    }
    Ok(answer)
}

/// The routing traces of the fallback steps, from the log files. Log maintenance can
/// delete a file: the step then keeps its routing summary without a trace.
fn routing_traces<'a>(
    logs: &Path,
    sid: &str,
    steps: impl Iterator<Item = &'a db::Iteration>,
) -> BTreeMap<String, Vec<Value>> {
    let ids = steps
        .filter(|it| it.llm_routing.as_ref().is_some_and(|r| r.fallback))
        .map(|it| it.id.clone())
        .collect();
    db::logs::read_routing(logs, sid, &ids)
}

fn display_iteration(
    mut it: db::Iteration,
    attachments: &mut BTreeMap<String, Vec<db::AttachmentMeta>>,
    activity: &BTreeMap<String, Value>,
    routing: &mut BTreeMap<String, Vec<Value>>,
) -> Value {
    if let Some(forms) = &mut it.forms {
        for form in forms {
            display_stdout(form);
            if let Some(id) = history_id(form) {
                if let Some(page) = activity.get(id) {
                    form["activity"] = page.clone();
                } else if let Some(obj) = form.as_object_mut() {
                    obj.remove("activity");
                }
            }
        }
    }
    let key = it.id.clone();
    it.llm_routing = None;
    let routing_trace = routing.remove(&key);
    let mut row = json!(it);
    if let Some(fields) = row.as_object_mut() {
        fields.remove("request_health");
        if let Some(trace) = routing_trace.filter(|trace| !trace.is_empty()) {
            fields.insert("llm_routing_trace".into(), json!(trace));
        }
        let thinking = fields.entry("thinking").or_insert(Value::Null);
        if thinking.as_str().is_some_and(|text| text.trim().is_empty()) {
            *thinking = Value::Null;
        }
        for scope in ["actual", "selected"] {
            let provider = fields.get(&format!("llm_{scope}_provider"));
            let model = fields.get(&format!("llm_{scope}_model"));
            if provider.is_some() || model.is_some() {
                fields.insert(
                    format!("llm_{scope}"),
                    json!({"provider":provider,"model":model}),
                );
            }
        }
    }
    if let Some(rows) = attachments.remove(&key) {
        let descriptors = descriptors(&key, rows);
        if !descriptors.is_empty() {
            row["attachments"] = json!(descriptors);
        }
    }
    row
}

fn display_stdout(form: &mut Value) {
    if let Some(fields) = form.as_object_mut() {
        let stdout = fields.shift_remove("stdout");
        let output = fields.shift_remove("stdout_preview").or(stdout);
        if let Some(output) = output.as_ref().and_then(Value::as_str) {
            fields.insert(
                "stdout".into(),
                json!(vis_gateway_core::tool_output::inline(output).0),
            );
        }
        fields.shift_remove("model_text");
    }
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
    if let Some(duration) = info.duration {
        row["duration"] = json!(duration);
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
