use super::*;
use crate::{coding::compressed_media_type, store::ArtifactBytes};

use crate::{routes::tickets, services::FileContent};

fn iteration_error(
    iid: &str,
    idx: Option<i64>,
    status: u16,
    code: &'static str,
    message: &'static str,
) -> ApiError {
    ApiError::new(status, code, message)
        .extra("iteration_id", iid)
        .extra("index", json!(idx))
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
        let sid = path_id(p.clone(), "sid").to_ascii_lowercase();
        let iid = path_id(p.clone(), "iid");
        let idx = path_id(p, "idx").parse::<i64>().ok();
        if !valid_uuid(&sid) {
            return Err(not_found("session", &sid));
        }
        let found = match idx.and_then(|n| u32::try_from(n).ok()) {
            Some(n) => {
                g.services()
                    .store
                    .artifact_meta(sid.clone(), iid.clone(), n as usize)
                    .await?
            }
            None => None,
        }
        .ok_or_else(|| {
            iteration_error(&iid, idx, 404, "attachment-not-found", "unknown attachment")
        })?;
        let path = reference(&found).ok_or_else(|| {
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
        let index = idx
            .ok_or_else(|| {
                iteration_error(&iid, idx, 404, "attachment-not-found", "unknown attachment")
            })?
            .to_string();
        let url = format!(
            "/v1/sessions/{sid}/iterations/{}/attachments/{index}",
            tickets::url_encode(&iid)
        );
        tickets::attachment_link(g, &url, ["attachment", &sid, &iid, &index])
    })
}

fn reference(row: &Value) -> Option<&str> {
    row["storage_uri"]
        .as_str()?
        .strip_prefix("vis-ref://")
        .filter(|p| !p.is_empty())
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
    row: &Value,
    path: &str,
) -> Result<Response, ApiError> {
    g.services()
        .files
        .content(
            req,
            sid,
            FileContent::Reference {
                path: path.into(),
                media_type: row["media_type"]
                    .as_str()
                    .unwrap_or("application/octet-stream")
                    .into(),
                filename: row["filename"]
                    .as_str()
                    .filter(|s| !s.is_empty())
                    .map(str::to_owned),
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
        let raw_sid = path_id(p.clone(), "sid");
        if !valid_uuid(&raw_sid) {
            return Err(not_found("session", &raw_sid));
        }
        let sid = raw_sid.to_ascii_lowercase();
        let tid = path_id(p.clone(), "tid").to_ascii_lowercase();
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
        let sid = path_id(p.clone(), "sid");
        let iid = path_id(p.clone(), "iid");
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
            let store = &g.services().store;
            if let Some(row) = store
                .artifact_meta(sid.clone(), iid.clone(), index as usize)
                .await?
                && let Some(path) = reference(&row)
            {
                return open_reference(g, req, sid, &row, path).await;
            }
            // Iteration tickets cannot read an inline attachment.
            if ticket {
                return Err(tickets::invalid());
            }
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

pub(super) fn turn_list<'a>(
    g: &'a Gateway,
    req: &'a Request,
    p: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let sid = path_id(p.clone(), "sid");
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
                req.query_str("id"),
                descriptors,
            )
            .await?;
        answer(200, json!({"attachments":found.unwrap_or_default()}))
    })
}

pub(super) fn turn_bytes<'a>(
    g: &'a Gateway,
    req: &'a Request,
    p: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let sid = path_id(p.clone(), "sid");
        let tid = path_id(p.clone(), "tid").to_ascii_lowercase();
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
        if let Some(row) = store
            .turn_attachments(sid.clone(), tid.clone(), Some(aid.clone()), true)
            .await?
            .and_then(|v| v.into_iter().next())
            && let Some(path) = reference(&row)
        {
            return open_reference(g, req, sid, &row, path).await;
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

fn valid_edit(edit: &Value) -> bool {
    let Some(fields) = edit.as_object() else {
        return false;
    };
    if fields.len() == 1 {
        return edit["variant"].as_u64().is_some_and(|v| v < 64);
    }
    if fields.len() == 4 {
        let bounded = |key: &str, min, max| {
            edit[key]
                .as_str()
                .is_some_and(|s| (min..=max).contains(&s.chars().count()))
        };
        return edit["variant"].as_u64().is_some_and(|v| v < 64)
            && bounded("path", 1, 320)
            && bounded("label", 1, 80)
            && bounded("comment", 0, 2000);
    }
    fields.len() == 3
        && edit["group"].is_u64()
        && edit["field"].as_u64().is_some_and(|v| v < 12)
        && (edit["value"].is_boolean()
            || edit["value"].is_number()
            || edit["value"]
                .as_str()
                .is_some_and(|s| s.encode_utf16().count() <= 160))
}

fn valid_visualization_edits(edits: &[Value]) -> bool {
    edits.len() <= 18445
        && edits.iter().all(valid_edit)
        && edits
            .iter()
            .filter(|edit| edit.get("path").is_some())
            .count()
            <= 12
}

pub(super) fn visualization<'a>(
    g: &'a Gateway,
    req: &'a Request,
    p: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let raw_sid = path_id(p.clone(), "sid");
        let id = sessions::lookup(g, &raw_sid)
            .await?
            .ok_or_else(|| not_found("session", &raw_sid))?
            .session
            .id;
        let iid = path_id(p.clone(), "iid");
        let idx = path_id(p, "idx").parse::<i64>().ok();
        let store = &g.services().store;
        let missing =
            || iteration_error(&iid, idx, 404, "attachment-not-found", "unknown HTML page");
        let n = idx
            .and_then(|n| u32::try_from(n).ok())
            .ok_or_else(missing)?;
        let row = store
            .artifact_meta(id.clone(), iid.clone(), n as usize)
            .await?
            .ok_or_else(missing)?;
        let aid = row["id"]
            .as_str()
            .filter(|_| {
                row["filename"]
                    .as_str()
                    .is_some_and(|s| s.ends_with(".visualize.html"))
                    && row["media_type"]
                        .as_str()
                        .and_then(|s| s.split(';').next())
                        .is_some_and(|s| s.trim().eq_ignore_ascii_case("text/html"))
            })
            .ok_or_else(missing)?;
        let save = if req.method == "PUT" {
            let body = req.body_json().await?;
            if !body.as_object().is_some_and(|o| o.len() == 1)
                || !body["edits"]
                    .as_array()
                    .is_some_and(|edits| valid_visualization_edits(edits))
            {
                return Err(invalid("Expected visualization edits."));
            }
            Some(body)
        } else {
            None
        };
        answer(200, store.visualization(id, aid.into(), save).await?)
    })
}

pub(super) fn agent_note<'a>(
    g: &'a Gateway,
    req: &'a Request,
    p: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let raw_sid = path_id(p.clone(), "sid");
        let id = sessions::lookup(g, &raw_sid)
            .await?
            .ok_or_else(|| not_found("session", &raw_sid))?
            .session
            .id;
        let iid = path_id(p.clone(), "iid");
        let idx = path_id(p, "idx").parse::<i64>().ok();
        let store = &g.services().store;
        let missing =
            || iteration_error(&iid, idx, 404, "attachment-not-found", "unknown HTML page");
        let n = idx
            .and_then(|n| u32::try_from(n).ok())
            .ok_or_else(missing)?;
        let row = store
            .artifact_meta(id.clone(), iid.clone(), n as usize)
            .await?
            .ok_or_else(missing)?;
        let is_page = row["media_type"].as_str().is_some_and(|s| {
            matches!(
                s.split(';')
                    .next()
                    .unwrap_or_default()
                    .trim()
                    .to_ascii_lowercase()
                    .as_str(),
                "text/html" | "application/xhtml+xml" | "application/vnd.vis.mcp-app+json"
            )
        });
        let aid = row["id"].as_str().filter(|_| is_page).ok_or_else(missing)?;
        let body = req.body_json().await?;
        let text = body["text"]
            .as_str()
            .ok_or_else(|| invalid("the body needs text, the note for the model"))?;
        if text.encode_utf16().count() > 4000 {
            return Err(invalid(
                "a note for the model holds at most 4000 characters",
            ));
        }
        let note = Some(text.trim()).filter(|s| !s.is_empty());
        store
            .attachment_note_put(
                id,
                aid.into(),
                row["filename"].as_str().map(str::to_owned),
                note.map(str::to_owned),
            )
            .await?;
        answer(200, json!({"id":aid,"agent_note":note}))
    })
}

fn send(req: &Request, artifact: ArtifactBytes) -> Response {
    let media = if artifact.media_type.trim().is_empty()
        || artifact.media_type.bytes().any(|b| !(32..127).contains(&b))
    {
        "application/octet-stream"
    } else {
        &artifact.media_type
    };
    let ranges = !compressed_media_type(media);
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
    res.headers
        .insert("cache-control", "private, max-age=31536000, immutable");
    res.headers.insert("content-security-policy", "sandbox");
    res.headers.insert("x-content-type-options", "nosniff");
    res
}

#[test]
fn accepts_bounded_visualization_selections() {
    let mut pick = json!({"variant":1,"path":"button#play","label":"Play","comment":"Use green"});
    assert!(valid_edit(&pick));
    assert!(valid_visualization_edits(&vec![pick.clone(); 12]));
    assert!(!valid_visualization_edits(&vec![pick.clone(); 13]));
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
}
