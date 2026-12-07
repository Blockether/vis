use super::SqliteStore;
use crate::sql;
use serde_json::{Value, json};
use vis_core::store::{ArtifactBytes, StoreError::Failed, StoreResult};

pub(super) async fn list(store: &SqliteStore, sid: String) -> StoreResult<Vec<Value>> {
    select(store, &sid, None, None, None)
        .await?
        .into_iter()
        .map(descriptor)
        .collect()
}

pub(super) async fn meta(
    store: &SqliteStore,
    sid: String,
    iid: String,
    index: usize,
) -> StoreResult<Option<Value>> {
    Ok(select(store, &sid, Some(&iid), Some(index), None)
        .await?
        .pop())
}

async fn select(
    store: &SqliteStore,
    sid: &str,
    iid: Option<&str>,
    index: Option<usize>,
    turn_ids: Option<Value>,
) -> StoreResult<Vec<Value>> {
    store.query(&format!("{}, turns AS (
        SELECT q.id,row_number() OVER ({}) turn FROM chain c JOIN session_turn_soul q ON q.session_state_id=c.id),
        artifacts AS (SELECT t.id turn_id,t.turn,a.id attachment_id,a.session_turn_iteration_id iteration_id,
        row_number() OVER (PARTITION BY a.session_turn_iteration_id ORDER BY a.tool_call_id,a.position)-1 [index],
        a.tool_call_id,a.kind,a.media_type,a.filename,a.version,a.audience,a.size_bytes size,
        a.view_id,a.live_invocation_id owner,a.storage_uri,vis_text(a.transcription) transcription,
        vis_doc(a.transcription_segments) transcription_segments,
        status.status transcription_status,audio.duration,audio.peaks
        FROM turns t JOIN session_attachment a ON a.session_turn_soul_id=t.id
        LEFT JOIN session_attachment_audio audio ON audio.attachment_id=a.id AND a.media_type GLOB 'audio/*'
        LEFT JOIN session_attachment_transcription_status status ON status.attachment_id=a.id AND a.media_type GLOB 'audio/*'
        WHERE a.session_turn_iteration_id IS NOT NULL AND (?2 IS NULL OR a.session_turn_iteration_id=?2) AND a.audience<>'model')
        SELECT * FROM artifacts WHERE (?3 IS NULL OR [index]=?3) AND (?4 IS NULL OR turn_id IN (SELECT value FROM json_each(?4))) ORDER BY turn,iteration_id,[index]", sql::CHAIN, sql::ORDER),
        json!([sid,iid,index,turn_ids.map(|ids| ids.to_string())])).await
}

pub(super) async fn bytes(
    store: &SqliteStore,
    sid: String,
    iid: String,
    index: usize,
) -> StoreResult<Option<ArtifactBytes>> {
    let rows = store
        .query(
            &format!(
                "{} SELECT a.media_type,a.storage_codec,CASE WHEN a.bytes IS NOT NULL THEN hex(a.bytes) END data
        FROM chain c JOIN session_turn_soul q ON q.session_state_id=c.id
        JOIN session_attachment a ON a.session_turn_soul_id=q.id
        WHERE a.session_turn_iteration_id=?2 AND a.audience<>'model'
        ORDER BY a.tool_call_id,a.position LIMIT 1 OFFSET ?3",
                sql::CHAIN
            ),
            json!([sid, iid, index]),
        )
        .await?;
    rows.first()
        .filter(|row| row["data"].is_string())
        .map(|r| {
            let raw = unhex(r["data"].as_str().ok_or(Failed)?)?;
            let bytes = if r["storage_codec"] == vis_codec::attachment::RAW {
                raw
            } else {
                vis_codec::attachment::unpack(
                    Some(&raw),
                    r["storage_codec"].as_str(),
                    64 * 1024 * 1024,
                )
                .map_err(|_| Failed)?
                .ok_or(Failed)?
                .into_owned()
            };
            Ok(ArtifactBytes {
                media_type: super::text(r, "media_type")?,
                bytes,
            })
        })
        .transpose()
}

pub(crate) fn unhex(data: &str) -> StoreResult<Vec<u8>> {
    let (pairs, rest) = data.as_bytes().as_chunks::<2>();
    if !rest.is_empty() {
        return Err(Failed);
    }
    let digit = |byte: u8| (byte as char).to_digit(16).map(|d| d as u8).ok_or(Failed);
    pairs
        .iter()
        .map(|p| Ok(digit(p[0])? << 4 | digit(p[1])?))
        .collect()
}

pub(super) async fn turn(
    store: &SqliteStore,
    sid: &str,
    tid: &str,
) -> StoreResult<std::collections::BTreeMap<String, Vec<Value>>> {
    turns(store, sid, json!([tid])).await
}

pub(super) async fn turns(
    store: &SqliteStore,
    sid: &str,
    turn_ids: Value,
) -> StoreResult<std::collections::BTreeMap<String, Vec<Value>>> {
    let mut grouped = std::collections::BTreeMap::<_, Vec<_>>::new();
    for row in select(store, sid, None, None, Some(turn_ids)).await? {
        let mut item = descriptor(row)?;
        let fields = item.as_object_mut().ok_or(Failed)?;
        let iid = fields
            .get("iteration_id")
            .and_then(Value::as_str)
            .ok_or(Failed)?
            .to_owned();
        fields.shift_remove("turn");
        fields.shift_remove("turn_id");
        grouped.entry(iid).or_default().push(item);
    }
    Ok(grouped)
}

fn descriptor(mut row: Value) -> StoreResult<Value> {
    let fields = row.as_object_mut().ok_or(Failed)?;
    let uri = fields.shift_remove("storage_uri");
    if let Some(path) = uri
        .as_ref()
        .and_then(Value::as_str)
        .and_then(|u| u.strip_prefix("vis-ref://"))
        .filter(|p| !p.is_empty())
    {
        fields.insert("storage".into(), json!("reference"));
        fields.insert("path".into(), json!(path));
    }
    if fields
        .get("transcription")
        .and_then(Value::as_str)
        .is_some_and(|s| !s.trim().is_empty())
    {
        fields.shift_remove("transcription_status");
    }
    for key in [
        "view_id",
        "owner",
        "duration",
        "transcription",
        "transcription_status",
    ] {
        if fields.get(key).is_some_and(|v| v.is_null() || v == "") {
            fields.shift_remove(key);
        }
    }
    for key in ["transcription_segments", "peaks"] {
        let encoded = fields.shift_remove(key);
        if let Some(text) = encoded.as_ref().and_then(Value::as_str) {
            let mut value: Value = serde_json::from_str(text).map_err(|_| Failed)?;
            if key == "transcription_segments" {
                value = value["value"].take();
            }
            if value.as_array().is_some_and(|rows| !rows.is_empty()) {
                fields.insert(key.into(), value);
            }
        }
    }
    Ok(row)
}
