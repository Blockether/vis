use super::{SqliteStore, json_column, sql, statement, text};
use serde_json::{Value, json};
use vis_codec::storage::{self, StoredValue as Stored, TextTag};
use vis_core::{
    council::{Member, Publication, Recipient, Replay},
    store::{StoreError, StoreFuture, StoreResult},
};

pub(super) fn encode(value: &Stored) -> StoreResult<String> {
    const HEX: &[u8] = b"0123456789abcdef";
    let packed = storage::pack(value).map_err(|_| StoreError::Failed)?;
    let mut out = String::with_capacity(packed.len() * 2);
    for b in packed {
        out.push(HEX[(b >> 4) as usize] as char);
        out.push(HEX[(b & 15) as usize] as char);
    }
    Ok(out)
}

fn source_value(value: Stored) -> StoreResult<Value> {
    Ok(match value {
        Stored::Null => Value::Null,
        Stored::String(s) | Stored::Tagged(TextTag::Uuid, s) => s.into(),
        Stored::Integer(n) => n.into(),
        Stored::I32(n) => n.into(),
        Stored::Bool(v) => v.into(),
        Stored::Vector(items) => Value::Array(
            items
                .into_iter()
                .map(source_value)
                .collect::<StoreResult<_>>()?,
        ),
        Stored::Map(items) => Value::Object(
            items
                .into_iter()
                .map(|(key, value)| {
                    let (Stored::String(key) | Stored::Keyword(None, key)) = key else {
                        return Err(StoreError::Failed);
                    };
                    Ok((key, source_value(value)?))
                })
                .collect::<StoreResult<_>>()?,
        ),
        _ => return Err(StoreError::Failed),
    })
}

pub(super) fn decode(value: &str) -> StoreResult<Value> {
    let (pairs, leftover) = value.as_bytes().as_chunks::<2>();
    if !leftover.is_empty() {
        return Err(StoreError::Failed);
    }
    let bytes = pairs
        .iter()
        .map(|p| {
            let digit = |b: u8| (b as char).to_digit(16).ok_or(StoreError::Failed);
            Ok((digit(p[0])? * 16 + digit(p[1])?) as u8)
        })
        .collect::<StoreResult<Vec<_>>>()?;
    source_value(storage::unpack(&bytes, 262_144).map_err(|_| StoreError::Failed)?)
}

fn row(raw: &Value) -> StoreResult<Value> {
    let mut replies = json_column(raw, "replies_json")?.unwrap_or_else(|| json!([]));
    let answers = replies.as_array_mut().ok_or(StoreError::Failed)?;
    let ping = answers
        .iter_mut()
        .map(|answer| {
            if answer.get("reply_entry_id").is_some_and(Value::is_null)
                && let Some(fields) = answer.as_object_mut()
            {
                fields.remove("reply_entry_id");
            }
            answer["session_id"].clone()
        })
        .collect::<Vec<_>>();
    let mut entry = json!({
        "entry_id": raw["id"], "thread_id": raw.get("thread_id").filter(|v| !v.is_null()).unwrap_or(&raw["id"]),
        "group_id": raw["group_id"], "author_session_id": raw["author_sid"], "content": raw["text"],
        "created_at": raw["created_at"], "source": raw["source"], "ping": ping,
    });
    for key in ["title", "reply_to"] {
        if !raw[key].is_null() {
            entry[key] = raw[key].clone();
        }
    }
    if raw["reply_required"] == 1 {
        entry["reply_required"] = true.into();
        entry["replies"] = replies;
    }
    if let Some(source) = raw["ref_hex"].as_str().filter(|s| !s.is_empty()) {
        entry["source_ref"] = decode(source)?;
    }
    Ok(entry)
}

pub(super) fn get(store: &SqliteStore, id: i64) -> StoreFuture<'_, Option<Value>> {
    Box::pin(async move {
        store
            .query(&sql::council_browser_rows(sql::COUNCIL_GET), json!([id]))
            .await?
            .first()
            .map(row)
            .transpose()
    })
}

pub(super) fn page(
    store: &SqliteStore,
    group: String,
    thread: Option<i64>,
    roots: bool,
    after: i64,
    limit: i64,
) -> StoreFuture<'_, Vec<Value>> {
    Box::pin(async move {
        let values = json!([group, after, limit, thread]);
        if roots {
            store.query(sql::COUNCIL_ROOTS, values).await
        } else {
            store
                .query(&sql::council_browser_rows(sql::COUNCIL_PAGE), values)
                .await?
                .iter()
                .map(row)
                .collect()
        }
    })
}

async fn probe(store: &SqliteStore, session: &str, key: &str) -> StoreResult<Option<Replay>> {
    let values = store
        .query(
            &sql::council_browser_rows(sql::COUNCIL_REPLAY),
            json!([session, key]),
        )
        .await?;
    values
        .first()
        .map(|raw| {
            Ok(Replay {
                entry: row(raw)?,
                fingerprint: text(raw, "fingerprint")?,
                inserted: false,
            })
        })
        .transpose()
}

pub(super) fn replay(
    store: &SqliteStore,
    session: String,
    key: String,
) -> StoreFuture<'_, Option<Replay>> {
    Box::pin(async move { probe(store, &session, &key).await })
}

async fn source(store: &SqliteStore, input: &Publication) -> StoreResult<String> {
    let sid = &input.author_session_id;
    let meta = input.source_ref.as_ref().unwrap_or(&Value::Null);
    let found = store.query(sql::COUNCIL_SOURCE_STATE, json!([sid])).await?;
    let state = found.first().and_then(|v| v["session_state_id"].as_str());
    let mut value = json!({"session_id":sid, "scope":meta["scope"]});
    if let Some(state) = state {
        value["session_state_id"] = state.into();
    }
    for name in ["operation_id", "tool_call_id"] {
        if !meta[name].is_null() {
            value[name] = meta[name].clone();
        }
    }
    if !meta["session_turn_soul_id"].is_null() || !meta["scope"]["turn"].is_null() {
        let found = store
            .query(
                sql::COUNCIL_SOURCE_TURN,
                json!([
                    sid,
                    meta["session_turn_soul_id"],
                    state,
                    meta["scope"]["turn"]
                ]),
            )
            .await?;
        if let Some(row) = found.first().and_then(Value::as_object) {
            let obj = value.as_object_mut().ok_or(StoreError::Failed)?;
            obj.extend(
                row.iter()
                    .filter(|(_, v)| !v.is_null())
                    .map(|(key, value)| (key.clone(), value.clone())),
            );
        }
    }
    let stored = storage::parse_document(json!({"version":1,"value":value}).to_string().as_bytes())
        .map_err(|_| StoreError::Failed)?;
    encode(&stored)
}

pub(super) fn insert(
    store: &SqliteStore,
    mut input: Publication,
    members: Vec<Member>,
) -> StoreFuture<'_, Replay> {
    Box::pin(async move {
        let sid = &input.author_session_id;
        let key = &input.idempotency_key;
        if let Some(entry) = probe(store, sid, key).await? {
            return Ok(entry);
        }
        if input.infer_reply {
            let found = store
                .query(
                    sql::COUNCIL_INFER,
                    json!([sid, input.group_id, input.thread_id]),
                )
                .await?;
            if let Some(req) = found.first().filter(|v| {
                v["reply_to"].is_null()
                    && v["reply_entry_id"].is_null()
                    && matches!(v["state"].as_str(), Some("pending" | "delivered"))
            }) {
                let session_id = text(req, "author_sid")?;
                let activation_id = members
                    .iter()
                    .find(|m| m.session_id == session_id)
                    .map(|m| m.activation_id.clone())
                    .unwrap_or_else(|| "council-dispatch".into());
                input.recipients = vec![Recipient {
                    session_id,
                    activation_id,
                }];
                input.reply_to = req["id"].as_i64();
            }
        }
        let src = source(store, &input).await?;
        let content = encode(&Stored::String(input.content))?;
        let mut batch = Vec::with_capacity(input.recipients.len() + 2);
        batch.push(statement(
            &sql::council_browser_add(),
            json!([
                input.group_id,
                sid,
                input.activation_id,
                input.source,
                src,
                input.thread_id,
                input.reply_required,
                input.reply_to,
                input.title,
                content,
                input.created_at,
                key,
                input.fingerprint
            ]),
        ));
        for recipient in &input.recipients {
            batch.push(statement(
                sql::COUNCIL_BROWSER_PING_ADD,
                json!([sid, key, recipient.session_id, recipient.activation_id]),
            ));
        }
        if let Some(reply) = input.reply_to {
            batch.push(statement(
                sql::COUNCIL_BROWSER_REPLIED,
                json!([reply, sid, key]),
            ));
        }
        let result = store.queries(&batch).await;
        let mut replay = match probe(store, sid, key).await? {
            Some(found) => found,
            None => {
                result?;
                return Err(StoreError::Failed);
            }
        };
        replay.inserted = result.is_ok();
        Ok(replay)
    })
}
