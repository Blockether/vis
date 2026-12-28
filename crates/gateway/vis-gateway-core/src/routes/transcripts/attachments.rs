use super::*;
use crate::{
    HeaderText, coding::compressed_media_type, routes::tickets, services::FileContent,
    store::ArtifactBytes,
};
use serde::Serialize;
use vis_contract::agents::{AgentNote, AgentNoteWrite};

/// What these routes read of a stored file. The clients get the whole row.
#[derive(Deserialize)]
struct StoredFile {
    id: String,
    media_type: Option<String>,
    filename: Option<String>,
    storage_uri: Option<String>,
}

impl StoredFile {
    fn read(row: Value) -> Result<Self, ApiError> {
        Self::deserialize(row).map_err(|_| StoreError::Failed.into())
    }

    /// The path of a file that stays on the gateway machine.
    fn reference(&self) -> Option<&str> {
        let path = self.storage_uri.as_deref()?.strip_prefix("vis-ref://");
        path.filter(|path| !path.is_empty())
    }

    /// The media type in lower case, without its parameters.
    fn media(&self) -> String {
        let media = self.media_type.as_deref().unwrap_or_default();
        let kind = media.split(';').next().unwrap_or_default();
        kind.trim().to_ascii_lowercase()
    }
}

/// A file that a model call saved.
async fn artifact(
    g: &Gateway,
    sid: &str,
    iid: &str,
    index: Option<u32>,
) -> Result<Option<StoredFile>, ApiError> {
    let Some(index) = index else {
        return Ok(None);
    };
    let store = &g.services().store;
    let row = store.artifact_meta(sid.into(), iid.into(), index as usize);
    row.await?.map(StoredFile::read).transpose()
}

fn iteration_error(
    iid: &str,
    idx: Option<i64>,
    status: u16,
    code: &'static str,
    message: &'static str,
) -> ApiError {
    ApiError::new(status, code, message)
        .extra("iteration_id", iid)
        .extra("index", idx)
}

fn turn_error(tid: &str, aid: &str) -> ApiError {
    ApiError::new(404, "attachment-not-found", "unknown attachment")
        .extra("turn_id", tid)
        .extra("attachment_id", aid)
}

pub(super) fn iteration_link<'a>(
    g: &'a Gateway,
    req: &'a Request,
    p: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let sid = path_id(p, "sid").to_ascii_lowercase();
        let iid = path_id(p, "iid");
        let idx = path_id(p, "idx").parse::<i64>().ok();
        if !valid_uuid(&sid) {
            return Err(not_found("session", &sid));
        }
        let unknown =
            || iteration_error(&iid, idx, 404, "attachment-not-found", "unknown attachment");
        let index = idx.and_then(|n| u32::try_from(n).ok());
        let found = artifact(g, &sid, &iid, index).await?.ok_or_else(unknown)?;
        let path = found.reference().ok_or_else(|| {
            iteration_error(
                &iid,
                idx,
                409,
                "attachment-not-reference",
                "this attachment is stored inline; read it with the bearer token",
            )
        })?;
        g.services()
            .files
            .check_reference(req, sid.clone(), path.into())
            .await
            .map_err(|e| missing_reference(e, path))?;
        let index = index.ok_or_else(unknown)?.to_string();
        let url = format!(
            "/v1/sessions/{sid}/iterations/{}/attachments/{index}",
            tickets::url_encode(&iid)
        );
        tickets::attachment_link(g, &url, ["attachment", &sid, &iid, &index])
    })
}

fn missing_reference(error: ApiError, path: &str) -> ApiError {
    if error.status == 404 {
        ApiError::new(
            404,
            "attachment-file-missing",
            "the referenced file is no longer on the gateway machine",
        )
        .extra("path", path)
    } else {
        error
    }
}

async fn open_reference(
    g: &Gateway,
    req: &Request,
    sid: String,
    file: &StoredFile,
    path: &str,
) -> Result<Response, ApiError> {
    let media_type = file.media_type.as_deref();
    let filename = file.filename.clone();
    g.services()
        .files
        .content(
            req,
            sid,
            FileContent::Reference {
                path: path.into(),
                media_type: media_type.unwrap_or("application/octet-stream").into(),
                filename: filename.filter(|name| !name.is_empty()),
            },
        )
        .await
        .map_err(|error| missing_reference(error, path))
}

pub(super) fn turn_link<'a>(
    g: &'a Gateway,
    _req: &'a Request,
    p: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let raw_sid = path_id(p, "sid");
        if !valid_uuid(&raw_sid) {
            return Err(not_found("session", &raw_sid));
        }
        let sid = raw_sid.to_ascii_lowercase();
        let tid = path_id(p, "tid").to_ascii_lowercase();
        let aid = path_id(p, "aid");
        if !valid_uuid(&tid)
            || g.services()
                .store
                .turn_attachments(sid.clone(), tid.clone(), Some(aid.clone()), true)
                .await?
                .is_none()
        {
            return Err(turn_error(&tid, &aid));
        }
        let path = format!(
            "/v1/sessions/{sid}/turns/{tid}/attachments/{}",
            tickets::url_encode(&aid)
        );
        tickets::attachment_link(g, &path, ["turn attachment", &sid, &tid, &aid])
    })
}

pub(super) fn iteration<'a>(
    g: &'a Gateway,
    req: &'a Request,
    p: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let sid = path_id(p, "sid");
        let iid = path_id(p, "iid");
        let idx = path_id(p, "idx").parse::<i64>().ok();
        let index = idx.and_then(|n| u32::try_from(n).ok());
        let ticket = tickets::presented(req);
        if ticket {
            let index = index
                .filter(|_| valid_uuid(&sid))
                .ok_or_else(tickets::invalid)?;
            tickets::attachment_check(
                g,
                req,
                [
                    "attachment",
                    &sid.to_ascii_lowercase(),
                    &iid,
                    &index.to_string(),
                ],
            )?;
        }
        if !valid_uuid(&sid) {
            return Err(not_found("session", &sid));
        }
        let sid = sid.to_ascii_lowercase();
        if let Some(index) = index {
            if let Some(file) = artifact(g, &sid, &iid, Some(index)).await?
                && let Some(path) = file.reference()
            {
                return open_reference(g, req, sid, &file, path).await;
            }
            // Iteration tickets cannot read an inline attachment.
            if ticket {
                return Err(tickets::invalid());
            }
            let store = &g.services().store;
            if let Some(data) = store
                .artifact_bytes(sid, iid.clone(), index as usize)
                .await?
            {
                return Ok(send(req, data));
            }
        }
        Err(iteration_error(
            &iid,
            idx,
            404,
            "attachment-not-found",
            "unknown attachment",
        ))
    })
}

/// The attachments of a turn.
#[derive(Serialize)]
struct Attachments {
    attachments: Vec<Value>,
}

pub(super) fn turn_list<'a>(
    g: &'a Gateway,
    req: &'a Request,
    p: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let sid = path_id(p, "sid");
        let tid = path_id(p, "tid");
        if !valid_uuid(&sid) {
            return Err(not_found("session", &sid));
        }
        let descriptors = req.query_str("transcription_only").as_deref() == Some("true");
        let found = g
            .services()
            .store
            .turn_attachments(
                sid.to_ascii_lowercase(),
                tid,
                req.query_owned("id"),
                descriptors,
            )
            .await?;
        answer(
            200,
            Attachments {
                attachments: found.unwrap_or_default(),
            },
        )
    })
}

pub(super) fn turn_bytes<'a>(
    g: &'a Gateway,
    req: &'a Request,
    p: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let sid = path_id(p, "sid");
        let tid = path_id(p, "tid").to_ascii_lowercase();
        let aid = path_id(p, "aid");
        if tickets::presented(req) {
            if !valid_uuid(&sid) || !valid_uuid(&tid) {
                return Err(tickets::invalid());
            }
            tickets::attachment_check(
                g,
                req,
                [
                    "turn attachment",
                    &sid.to_ascii_lowercase(),
                    &tid.to_ascii_lowercase(),
                    &aid,
                ],
            )?;
        }
        if !valid_uuid(&sid) {
            return Err(not_found("session", &sid));
        }
        let sid = sid.to_ascii_lowercase();
        let store = &g.services().store;
        if req.member().is_none()
            && let Some(row) = store
                .turn_attachments(sid.clone(), tid.clone(), Some(aid.clone()), true)
                .await?
                .and_then(|v| v.into_iter().next())
            && let file = StoredFile::read(row)?
            && let Some(path) = file.reference()
        {
            return open_reference(g, req, sid, &file, path).await;
        }
        if let Some(data) = store
            .turn_attachment_bytes(sid, tid.clone(), aid.clone())
            .await?
        {
            return Ok(send(req, data));
        }
        Err(turn_error(&tid, &aid))
    })
}

/// The body of a visualization write. Its edits are valid as in `visualization_state` of
/// `contract/schema/gateway.json`.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Edits {
    edits: Vec<Value>,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Variant {
    variant: u64,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Pick {
    variant: u64,
    path: String,
    label: String,
    comment: String,
    comment_group: Option<String>,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Setting {
    #[serde(rename = "group")]
    _group: u64,
    field: u64,
    value: Value,
}

fn valid_edit(edit: &Value) -> bool {
    if let Some(Variant { variant }) = object(edit) {
        return variant < 64;
    }
    if let Some(pick) = object::<Pick>(edit) {
        return pick.variant < 64
            && (1..=320).contains(&pick.path.chars().count())
            && (1..=80).contains(&pick.label.chars().count())
            && pick
                .comment_group
                .as_ref()
                .is_none_or(|id| (1..=64).contains(&id.chars().count()))
            && pick.comment.chars().count() <= 2000;
    }
    object::<Setting>(edit).is_some_and(|setting| {
        let is_value = match &setting.value {
            Value::Bool(_) | Value::Number(_) => true,
            Value::String(text) => text.encode_utf16().count() <= 160,
            Value::Null | Value::Array(_) | Value::Object(_) => false,
        };
        setting.field < 12 && is_value
    })
}

fn valid_visualization_edits(edits: &[Value]) -> bool {
    edits.iter().all(valid_edit)
}

pub(super) fn visualization<'a>(
    g: &'a Gateway,
    req: &'a Request,
    p: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let raw_sid = path_id(p, "sid");
        let id = sessions::lookup(g, &raw_sid)
            .await?
            .ok_or_else(|| not_found("session", &raw_sid))?
            .session
            .id;
        let iid = path_id(p, "iid");
        let idx = path_id(p, "idx").parse::<i64>().ok();
        let store = &g.services().store;
        let index = idx.and_then(|n| u32::try_from(n).ok());
        let is_visualization = |file: &StoredFile| {
            let name = file.filename.as_deref().unwrap_or_default();
            name.ends_with(".visualize.html") && file.media() == "text/html"
        };
        let file = artifact(g, &id, &iid, index).await?;
        let file = file.filter(is_visualization).ok_or_else(|| {
            iteration_error(&iid, idx, 404, "attachment-not-found", "unknown HTML page")
        })?;
        let save = if req.method == "PUT" {
            let body = req.body_json().await?;
            let edits = object::<Edits>(&body);
            if !edits.is_some_and(|body| valid_visualization_edits(&body.edits)) {
                return Err(invalid("Expected visualization edits."));
            }
            Some(body)
        } else {
            None
        };
        answer(200, store.visualization(id, file.id, save).await?)
    })
}

pub(super) fn agent_note<'a>(
    g: &'a Gateway,
    req: &'a Request,
    p: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let raw_sid = path_id(p, "sid");
        let id = sessions::lookup(g, &raw_sid)
            .await?
            .ok_or_else(|| not_found("session", &raw_sid))?
            .session
            .id;
        let iid = path_id(p, "iid");
        let idx = path_id(p, "idx").parse::<i64>().ok();
        let store = &g.services().store;
        let index = idx.and_then(|n| u32::try_from(n).ok());
        let is_page = |file: &StoredFile| {
            matches!(
                file.media().as_str(),
                "text/html" | "application/xhtml+xml" | "application/vnd.vis.mcp-app+json"
            )
        };
        let file = artifact(g, &id, &iid, index).await?;
        let file = file.filter(is_page).ok_or_else(|| {
            iteration_error(&iid, idx, 404, "attachment-not-found", "unknown HTML page")
        })?;
        let AgentNoteWrite { text } = object(&req.body_json().await?)
            .ok_or_else(|| invalid("the body needs text, the note for the model"))?;
        if text.encode_utf16().count() > 4000 {
            return Err(invalid(
                "a note for the model holds at most 4000 characters",
            ));
        }
        let note = Some(text.trim().to_owned()).filter(|note| !note.is_empty());
        store
            .attachment_note_put(id, file.id.clone(), file.filename, note.clone())
            .await?;
        let note = AgentNote {
            id: file.id,
            agent_note: note,
        };
        answer(200, note)
    })
}

fn send(req: &Request, artifact: ArtifactBytes) -> Response {
    let media = if artifact.media_type.trim().is_empty()
        || artifact.media_type.bytes().any(|b| !(32..127).contains(&b))
    {
        HeaderText::Borrowed("application/octet-stream")
    } else {
        artifact.media_type.into()
    };
    let ranges = !compressed_media_type(&media);
    let len = artifact.bytes.len();
    let wanted = ranges
        .then(|| req.headers.get("range"))
        .flatten()
        .and_then(|h| crate::http::byte_range(h, len as u64));
    let wanted = wanted.map(|range| {
        let (first, last) = range.ok()?;
        let part = artifact
            .bytes
            .get(usize::try_from(first).ok()?..=usize::try_from(last).ok()?)?;
        Some((first, last, part.to_vec()))
    });
    let mut res = match wanted {
        None => Response::bytes(200, media, artifact.bytes),
        Some(Some((first, last, part))) => {
            let mut response = Response::bytes(206, media, part);
            response
                .headers
                .insert("content-range", format!("bytes {first}-{last}/{len}"));
            response
        }
        Some(None) => {
            let mut response = Response::bytes(416, media, Vec::new());
            response
                .headers
                .insert("content-range", format!("bytes */{len}"));
            response
        }
    };
    if ranges {
        res.headers.insert("accept-ranges", "bytes");
    }
    if res.status != 416
        && let crate::Body::Bytes(body) = &res.body
    {
        res.headers.insert("content-length", body.len().to_string());
    }
    res.headers.insert(
        "cache-control",
        if req.member().is_some() {
            "private, no-store"
        } else {
            "private, max-age=31536000, immutable"
        },
    );
    res.headers.insert("content-security-policy", "sandbox");
    res.headers.insert("x-content-type-options", "nosniff");
    res
}

#[test]
fn accepts_bounded_visualization_selections() {
    use serde_json::json;

    let mut pick = json!({"variant":1,"path":"button#play","label":"Play","comment":"Use green"});
    assert!(valid_edit(&pick));
    assert!(valid_visualization_edits(&vec![pick.clone(); 31]));
    pick["comment"] = json!("");
    assert!(valid_edit(&pick));
    pick["comment"] = json!("x".repeat(2001));
    assert!(!valid_edit(&pick));
    pick["comment"] = json!("ok");
    pick["path"] = json!("");
    assert!(!valid_edit(&pick));
    pick["path"] = json!("button");
    pick["html"] = json!("<button>");
    assert!(!valid_edit(&pick));
    for (edit, is_valid) in [
        (
            json!({"variant":1,"path":"a","label":"A","comment":"ok","comment_group":"1"}),
            true,
        ),
        (
            json!({"variant":1,"path":"a","label":"A","comment":"ok","comment_group":""}),
            false,
        ),
        (json!({"variant":63}), true),
        (json!({"variant":64}), false),
        (json!([1]), false),
        (json!({"group":0,"field":11,"value":"x".repeat(160)}), true),
        (json!({"group":0,"field":11,"value":"x".repeat(161)}), false),
        (json!({"group":0,"field":12,"value":true}), false),
        (json!({"group":0,"field":0,"value":null}), false),
    ] {
        assert_eq!(valid_edit(&edit), is_valid, "{edit}");
    }
}
