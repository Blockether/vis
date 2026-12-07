//! Read saved attachments even when no provider is configured.
use super::{SqliteStore, artifacts::unhex, statement};
use crate::sql;
use serde_json::{Value, json};
use std::collections::HashMap;
use vis_codec::storage::base64_encode;
use vis_core::store::{ArtifactBytes, StoreError::Failed, StoreResult};

const OWNED: &str = "FROM chain c JOIN session_turn_soul q ON q.session_state_id=c.id JOIN session_attachment a ON a.session_turn_soul_id=q.id
    WHERE a.session_turn_iteration_id IS NULL AND a.queued_turn_id IS NULL AND a.audience<>'model'";

pub(crate) async fn read(
    store: &SqliteStore,
    sid: &str,
    turns: &[String],
    aid: Option<&str>,
    max_inline: Option<i64>,
) -> StoreResult<HashMap<String, Vec<Value>>> {
    if turns.is_empty() {
        return Ok(HashMap::new());
    }
    let rows = store.queries(&[statement(&format!("{} SELECT q.id tid,a.id,'user' source,a.tool_call_id,a.position,a.kind,a.media_type,a.filename,a.reference,
        a.version,a.audience,vis_text(a.transcription) transcription,vis_doc(a.transcription_segments) segments,a.storage_uri,a.size_bytes size,
        CASE WHEN (?4 IS NULL OR a.size_bytes<=?4) AND a.bytes IS NOT NULL AND a.storage_codec='raw' THEN hex(a.bytes) END data {OWNED}
        AND q.id IN (SELECT value FROM json_each(?2)) AND (?3 IS NULL OR a.id=?3) ORDER BY q.id,a.position",sql::CHAIN),
        json!([sid,json!(turns).to_string(),aid,max_inline]))]).await?;
    let mut out = HashMap::<_, Vec<_>>::new();
    for mut row in rows[0].as_array().ok_or(Failed)?.iter().cloned() {
        let values = row.as_object_mut().ok_or(Failed)?;
        let tid = values
            .shift_remove("tid")
            .and_then(|v| v.as_str().map(str::to_owned))
            .ok_or(Failed)?;
        if let Some(data) = values
            .shift_remove("data")
            .and_then(|v| v.as_str().map(str::to_owned))
        {
            values.insert("base64".into(), json!(base64_encode(&unhex(&data)?)));
        }
        let segments = values.shift_remove("segments").ok_or(Failed)?;
        let segments = segments
            .as_str()
            .map(serde_json::from_str::<Value>)
            .transpose()
            .map_err(|_| Failed)?;
        values.insert(
            "transcription_segments".into(),
            segments.map_or(Value::Null, |mut doc| doc["value"].take()),
        );
        out.entry(tid).or_default().push(row);
    }
    Ok(out)
}

pub(crate) async fn bytes(
    store: &SqliteStore,
    sid: String,
    tid: String,
    aid: String,
) -> StoreResult<Option<ArtifactBytes>> {
    let rows = store
        .queries(&[statement(
            &format!(
                "{} SELECT a.media_type,hex(a.bytes) data {OWNED}
        AND q.id=?2 AND a.id=?3 AND a.bytes IS NOT NULL AND a.storage_codec='raw'",
                sql::CHAIN
            ),
            json!([sid, tid, aid]),
        )])
        .await?;
    rows[0]
        .as_array()
        .ok_or(Failed)?
        .first()
        .map(|row| {
            Ok(ArtifactBytes {
                bytes: unhex(row["data"].as_str().ok_or(Failed)?)?,
                media_type: row["media_type"].as_str().ok_or(Failed)?.into(),
            })
        })
        .transpose()
}
