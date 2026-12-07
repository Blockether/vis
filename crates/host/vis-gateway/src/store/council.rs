use super::{NativeStore, db};
use serde_json::{Value, json};
use vis_core::{
    council::{Member, Publication, Replay},
    store::StoreFuture,
};

fn wire(record: db::CouncilReplay) -> db::Result<Replay> {
    Ok(Replay {
        entry: serde_json::to_value(record.entry)?,
        fingerprint: record.fingerprint,
        inserted: record.inserted,
    })
}

pub(super) fn get(store: &NativeStore, id: i64) -> StoreFuture<'_, Option<Value>> {
    store.call(move |w| {
        w.db.council_get(id)?
            .map(|e| Ok(serde_json::to_value(e)?))
            .transpose()
    })
}

pub(super) fn page(
    store: &NativeStore,
    group: String,
    thread: Option<i64>,
    roots: bool,
    after: i64,
    limit: i64,
) -> StoreFuture<'_, Vec<Value>> {
    store.call(
        move |w| match w.db.council_page(&group, thread, roots, after, limit)? {
            db::CouncilPage::Entries(rows) => rows
                .into_iter()
                .map(|r| Ok(serde_json::to_value(r)?))
                .collect(),
            db::CouncilPage::Roots(rows) => rows
                .into_iter()
                .map(|r| Ok(serde_json::to_value(r)?))
                .collect(),
        },
    )
}

pub(super) fn replay(
    store: &NativeStore,
    session: String,
    key: String,
) -> StoreFuture<'_, Option<Replay>> {
    store.call(move |w| w.db.council_replay(&session, &key)?.map(wire).transpose())
}

pub(super) fn insert(
    store: &NativeStore,
    entry: Publication,
    members: Vec<Member>,
) -> StoreFuture<'_, Replay> {
    store.call(move |w| {
        let meta = entry.source_ref.unwrap_or_default();
        let source = w.db.council_source(
            &entry.author_session_id,
            &db::CouncilSourceInput {
                scope: meta.get("scope").cloned(),
                operation_id: meta["operation_id"].as_str().map(str::to_owned),
                tool_call_id: meta["tool_call_id"].as_str().map(str::to_owned),
                session_turn_soul_id: meta["session_turn_soul_id"].as_str().map(str::to_owned),
            },
        )?;
        let mut source_ref = json!({"session_id":source.session_id,"scope":source.scope});
        for (key, value) in [
            ("session_state_id", source.session_state_id),
            ("session_turn_soul_id", source.session_turn_soul_id),
            ("session_turn_state_id", source.session_turn_state_id),
            ("operation_id", source.operation_id),
            ("tool_call_id", source.tool_call_id),
        ] {
            if let Some(value) = value
                && let Some(fields) = source_ref.as_object_mut()
            {
                fields.insert(key.into(), value.into());
            }
        }
        let source_ref = vis_codec::storage::parse_document(
            json!({"version":1,"value":source_ref})
                .to_string()
                .as_bytes(),
        )?;
        let value = db::NewCouncilEntry {
            group_id: Some(entry.group_id),
            author_session_id: entry.author_session_id,
            activation_id: entry.activation_id,
            source: entry.source.into(),
            source_ref: Some(source_ref),
            thread_id: entry.thread_id,
            reply_required: entry.reply_required,
            reply_to: entry.reply_to,
            title: entry.title,
            content: entry.content,
            created_at: entry.created_at.min(i64::MAX as u64) as i64,
            idempotency_key: entry.idempotency_key,
            fingerprint: entry.fingerprint,
        };
        let recipients: Vec<_> = entry
            .recipients
            .into_iter()
            .map(|r| db::CouncilRecipient {
                session_id: r.session_id,
                activation_id: r.activation_id,
            })
            .collect();
        let mut recipient = |id: &str| db::CouncilRecipient {
            session_id: id.into(),
            activation_id: members
                .iter()
                .find(|m| m.session_id == id)
                .map(|m| m.activation_id.clone())
                .unwrap_or_else(|| "council-dispatch".into()),
        };
        let record = w.db.council_insert(
            &value,
            &recipients,
            entry.infer_reply.then_some(&mut recipient),
        )?;
        if record.inserted
            && value.source == "host"
            && let Some(source) = &record.entry.source_ref
            && source["operation_id"].is_string()
            && let (Some(state), Some(iteration)) = (
                source["session_turn_state_id"].as_str(),
                source["scope"]["iter"].as_u64(),
            )
        {
            w.council_publications
                .entry((state.into(), iteration))
                .or_default()
                .push(json!({
                    "entry_id":record.entry.entry_id,"thread_id":record.entry.thread_id,
                    "group_id":record.entry.group_id,"source_ref":source
                }));
        }
        wire(record)
    })
}
