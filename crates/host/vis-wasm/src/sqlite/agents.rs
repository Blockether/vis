use super::{SqliteStore, council, json_column, sql, statement, text};
use serde_json::{Value, json};
use vis_core::{
    agents::NewAgent,
    store::{StoreError, StoreFuture, StoreResult},
};

pub(super) fn read(raw: Value) -> StoreResult<Value> {
    let mut row = raw.as_object().cloned().ok_or(StoreError::Failed)?;
    for key in [
        "after",
        "allowed_models",
        "fallback_model",
        "files",
        "runs",
        "turn_ids",
    ] {
        if let Some(mut value) = json_column(&raw, key)? {
            if key == "after" {
                let ordinals = value.as_array().ok_or(StoreError::Failed)?;
                value = json!(
                    ordinals
                        .iter()
                        .filter_map(Value::as_i64)
                        .map(|n| format!("a{n}"))
                        .collect::<Vec<_>>()
                );
            }
            if key == "files"
                && let Some(map) = value.as_object_mut()
            {
                map.remove("spawn_files");
            }
            row.insert(key.into(), value);
        }
    }
    for key in ["ordinal", "checkpoint", "depth", "claimed_at"] {
        row.remove(key);
    }
    if let Some(n) = raw["ordinal"].as_i64() {
        row.insert("id".into(), format!("a{n}").into());
    }
    for key in [
        "role",
        "fallback_model",
        "files",
        "title",
        "result",
        "outcome",
        "finished_at",
        "started_at",
        "after",
        "runs",
        "turn_ids",
    ] {
        if row.get(key).is_some_and(Value::is_null) {
            row.remove(key);
        }
    }
    if matches!(raw["status"].as_str(), Some("queued" | "running"))
        && raw["finished_at"].is_null()
        && !raw["started_at"].is_null()
    {
        row.insert("busy_since".into(), raw["started_at"].clone());
    }
    Ok(Value::Object(row))
}

pub(super) async fn get(store: &SqliteStore, sid: &str) -> StoreResult<Option<Value>> {
    store
        .query(sql::AGENT_INFO, json!([sid]))
        .await?
        .pop()
        .map(read)
        .transpose()
}

pub(super) fn create(store: &SqliteStore, input: NewAgent) -> StoreFuture<'_, Value> {
    Box::pin(async move {
        let parent = &input.parent;
        let id = &input.id;
        let at = input.created_at;
        let params = json!([parent, input.key]);
        if let Some(existing) = store
            .query(sql::AGENT_SPAWN_KEY, params.clone())
            .await?
            .pop()
        {
            return read(existing);
        }
        let data = vis_codec::storage::parse_document(
            json!({"version":1,"value":input.checkpoint})
                .to_string()
                .as_bytes(),
        )
        .map_err(|_| StoreError::Failed)?;
        let checkpoint = council::encode(&data)?;
        let stringified = |v: Option<Value>| v.map(|value| value.to_string());
        let add = sql::AGENT_ADD.replace("?14,?15,?16", "?14,unhex(?15),?16");
        let states = [
            statement(
                sql::AGENT_WORKSPACE,
                json!([parent, input.workspace_id, at]),
            ),
            statement(
                sql::AGENT_SOUL,
                json!([parent, id, at, input.turn, input.provider, input.model]),
            ),
            statement(
                sql::CREATE_STATE,
                json!([
                    input.state_id,
                    id,
                    input.workspace_id,
                    input.session_title,
                    input.model,
                    input.provider,
                    at
                ]),
            ),
            statement(
                &add,
                json!([
                    id,
                    parent,
                    input.turn,
                    input.task,
                    input.role,
                    input.title,
                    input.status,
                    input.budget,
                    input.inherited_turns,
                    stringified(input.allowed),
                    stringified(input.fallback),
                    stringified(input.files),
                    input.key,
                    input.fingerprint,
                    checkpoint,
                    at,
                    input.after.map(|v| json!(v).to_string())
                ]),
            ),
        ];
        let result = store.queries(&states).await;
        if let Some(existing) = store.query(sql::AGENT_SPAWN_KEY, params).await?.pop() {
            return read(existing);
        }
        result?;
        Err(StoreError::Failed)
    })
}

pub(super) async fn mutate(
    store: &SqliteStore,
    mutation: &str,
    values: Value,
    id: &str,
) -> StoreResult<Option<Value>> {
    let rows = store
        .queries(&[
            statement(mutation, values),
            statement(sql::AGENT_INFO, json!([id])),
        ])
        .await?;
    rows[1]
        .as_array()
        .and_then(|v| v.first())
        .cloned()
        .map(read)
        .transpose()
}

pub(super) fn patch(
    store: &SqliteStore,
    id: String,
    patch: Value,
) -> StoreFuture<'_, Option<Value>> {
    Box::pin(async move {
        let at = crate::ports::BrowserClock.wall_ms();
        let files = patch
            .get("files")
            .filter(|v| !v.is_null())
            .map(Value::to_string);
        mutate(
            store,
            sql::AGENT_PATCH,
            json!([
                id,
                patch["status"],
                patch.get("result").is_some(),
                patch["result"],
                patch.get("outcome").is_some(),
                patch["outcome"],
                patch.get("files").is_some(),
                files,
                at
            ]),
            &id,
        )
        .await
    })
}

pub(super) fn timeline(store: &SqliteStore, id: String, since: i64) -> StoreFuture<'_, Vec<Value>> {
    Box::pin(async move {
        let mut out = Vec::new();
        for (index, turn) in store
            .query(sql::AGENT_TIMELINE, json!([id, since]))
            .await?
            .into_iter()
            .enumerate()
        {
            let state = text(&turn, "state_id")?;
            out.push(json!({"at":turn["created_at"],"kind":if index==0 { "started" } else { "continued" }}));
            let rows = store
                .queries(&[
                    statement(sql::AGENT_TIMELINE_STEPS, json!([state])),
                    statement(sql::AGENT_PUBLICATIONS_HEX, json!([state])),
                ])
                .await?;
            let steps = rows[0].as_array().ok_or(StoreError::Failed)?;
            let publications = rows[1].as_array().ok_or(StoreError::Failed)?;
            for (step, pubs) in steps.iter().zip(publications) {
                let at = step["finished_at"]
                    .as_i64()
                    .or_else(|| step["created_at"].as_i64())
                    .unwrap_or_default();
                if let Some(note) = step["note"].as_str().filter(|s| !s.trim().is_empty()) {
                    out.push(json!({"at":at,"kind":"note","text":note.chars().take(600).collect::<String>()}));
                }
                if let Some(p) = pubs["ref_hex"].as_str().filter(|s| !s.is_empty()) {
                    for entry in council::decode(p)?.as_array().into_iter().flatten() {
                        if let Some(id) = entry["entry_id"].as_i64()
                            && let Some(entry) = council::get(store, id).await?
                            && let Some(content) =
                                entry["content"].as_str().filter(|s| !s.trim().is_empty())
                        {
                            out.push(json!({"at":at,"kind":"message","text":content.chars().take(600).collect::<String>()}));
                        }
                    }
                }
            }
        }
        Ok(out)
    })
}

use vis_core::ports::Clock;
