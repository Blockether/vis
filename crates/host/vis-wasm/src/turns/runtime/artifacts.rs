//! Passive, session-scoped attachments of a worker block.

use super::{OutputScope, field, host_unavailable};
use crate::SqliteStore;
use serde_json::{Value, json};
use vis_core::store::{Store, attachment::INLINE_LIMIT};
use vis_guest::runtime::{Fault, ToolBinding, services};

pub(super) fn claims(service: &str) -> bool {
    matches!(
        service,
        "session.attach"
            | "session.list_attachments"
            | "session.get_attachment"
            | "session.read_attachment"
    )
}

pub(super) fn bindings() -> impl Iterator<Item = ToolBinding> {
    services::file_bindings()
        .into_iter()
        .filter(|row| claims(&row.tool))
}

fn invalid() -> Fault {
    Fault {
        code: "invalid-attachment".into(),
        message: "Use a bounded passive attachment of this session.".into(),
        data: None,
    }
}

fn sdk_descriptor(mut row: Value) -> Value {
    let id = field(&row, "attachment_id").clone();
    if let Some(fields) = row.as_object_mut() {
        fields.insert("id".into(), id);
    }
    row
}

pub(super) async fn call(
    store: &SqliteStore,
    sid: &str,
    scope: &OutputScope,
    service: &str,
    payload: Value,
) -> Result<Value, Fault> {
    if service == "session.attach" {
        let source = field(&payload, "source");
        let options = field(&payload, "options");
        let base64 = field(source, "base64");
        let audience = field(options, "audience");
        if !base64.is_string()
            || !audience.is_null() && !matches!(audience.as_str(), Some("user" | "both"))
        {
            return Err(host_unavailable());
        }
        let media = field(options, "media_type")
            .as_str()
            .unwrap_or("application/octet-stream");
        let mut input = serde_json::Map::from_iter([
            ("base64".into(), base64.clone()),
            ("media_type".into(), json!(media)),
        ]);
        if let Some(name) = field(options, "filename")
            .as_str()
            .or_else(|| field(source, "filename").as_str())
        {
            input.insert("filename".into(), json!(name));
        }
        let row = scope
            .output
            .borrow_mut()
            .accept(&scope.call, Value::Object(input), scope.limits)
            .ok_or_else(invalid)?;
        return Ok(json!({"__vis_print__":null,"value":sdk_descriptor(row)}));
    }
    let target = field(&payload, "target");
    let id = field(target, "id").as_str();
    let name = field(target, "filename").as_str();
    let by_name = field(&payload, "filename").as_str();
    let requested_version = field(&payload, "version");
    let version = requested_version.as_i64();
    if !(requested_version.is_null() || version.is_some_and(|v| v >= 1)) {
        return Err(host_unavailable());
    }
    let matches = |row: &Value| {
        let row_id = field(row, "attachment_id").as_str();
        let filename = field(row, "filename").as_str();
        (if service == "session.list_attachments" {
            by_name.is_none() || by_name == filename
        } else if let Some(target) = target.as_str() {
            row_id == Some(target) || filename == Some(target)
        } else {
            id.is_some() && id == row_id || name.is_some() && name == filename
        }) && version.is_none_or(|v| field(row, "version").as_i64() == Some(v))
    };
    let mut list = Vec::new();
    for (row, bytes) in scope
        .output
        .borrow()
        .entries()
        .filter(|(row, _)| matches(row))
    {
        if service == "session.read_attachment" {
            return Ok(json!(vis_codec::storage::base64_encode(bytes)));
        }
        if service == "session.get_attachment" {
            return Ok(sdk_descriptor(row));
        }
        list.push(sdk_descriptor(row));
    }
    let rows = store
        .session_artifacts(sid.into())
        .await
        .map_err(|_| host_unavailable())?;
    for row in rows
        .into_iter()
        .rev()
        .filter(matches)
        .take(128usize.saturating_sub(list.len()))
    {
        if service == "session.get_attachment" {
            return Ok(sdk_descriptor(row));
        }
        if service == "session.read_attachment" {
            if field(&row, "size")
                .as_u64()
                .and_then(|size| usize::try_from(size).ok())
                .is_none_or(|size| size > INLINE_LIMIT)
            {
                return Err(invalid());
            }
            let index = field(&row, "index")
                .as_u64()
                .and_then(|n| usize::try_from(n).ok())
                .ok_or_else(invalid)?;
            let iteration = field(&row, "iteration_id").as_str().ok_or_else(invalid)?;
            let data = store
                .artifact_bytes(sid.into(), iteration.into(), index)
                .await
                .ok()
                .flatten()
                .ok_or_else(invalid)?;
            if data.bytes.len() > INLINE_LIMIT {
                return Err(invalid());
            }
            return Ok(json!(vis_codec::storage::base64_encode(&data.bytes)));
        }
        list.push(sdk_descriptor(row));
    }
    if service == "session.list_attachments" {
        Ok(json!(list))
    } else {
        Ok(
            json!({"__vis_file_error__":{"kind":"ValueError","message":"No such session attachment."}}),
        )
    }
}
