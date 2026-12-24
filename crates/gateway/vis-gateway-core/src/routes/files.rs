use super::{
    common::{answer, invalid, not_found, path_id, valid_uuid},
    sessions, tickets,
};
use crate::{
    ApiError, Gateway, Method, Params, Request, Response,
    services::{ApiFuture, FileAction, FileCall, FileContent},
};
use serde_json::Value;

pub(super) const ROUTES: super::Area = &[
    (Method::Get, "/v1/fs", browse),
    (Method::Post, "/v1/fs/actions/mkdir", mkdir),
    (Method::Get, "/v1/sessions/:sid/fs/file", preview),
    (Method::Get, tickets::FILE, content),
    (Method::Post, "/v1/sessions/:sid/fs/actions/open", open),
    (Method::Get, "/v1/sessions/:sid/fs/openers", openers),
    (Method::Get, "/v1/sessions/:sid/suggest", suggest),
    (Method::Post, "/v1/sessions/:sid/fs/actions/read", read),
    (
        Method::Post,
        "/v1/sessions/:sid/fs/actions/read_text",
        read_text,
    ),
    (Method::Post, "/v1/sessions/:sid/fs/actions/write", write),
    (Method::Post, "/v1/sessions/:sid/fs/actions/list", list),
    (Method::Post, "/v1/sessions/:sid/fs/actions/stat", stat),
    (Method::Post, "/v1/sessions/:sid/fs/actions/exists", exists),
    (
        Method::Post,
        "/v1/sessions/:sid/fs/actions/mkdir",
        sdk_mkdir,
    ),
    (Method::Post, "/v1/sessions/:sid/fs/actions/remove", remove),
    (Method::Post, "/v1/sessions/:sid/fs/actions/copy", copy),
    (Method::Post, "/v1/sessions/:sid/fs/actions/move", move_file),
];

fn browse<'a>(g: &'a Gateway, req: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        answer(
            200,
            g.services()
                .files
                .files(
                    req,
                    None,
                    FileCall::Browse {
                        path: req.query_str("path"),
                    },
                )
                .await?,
        )
    })
}
fn mkdir<'a>(g: &'a Gateway, req: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let body = req.body_json().await?;
        let path = body["path"].as_str().unwrap_or_default().into();
        let name = body["name"].as_str().unwrap_or_default().trim();
        let public_error = |message| ApiError::new(400, "invalid-request", message).public(message);
        if name.is_empty() {
            return Err(public_error("name must be a non-blank string"));
        }
        if matches!(name, "." | "..") || name.contains(['/', '\\', '\0']) {
            return Err(public_error("name must be a single folder name"));
        }
        let name = name.into();
        answer(
            201,
            g.services()
                .files
                .files(req, None, FileCall::CreateFolder { path, name })
                .await?,
        )
    })
}
fn preview<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let raw_id = path_id(p, "sid");
        let sid = sessions::lookup(g, &raw_id)
            .await?
            .ok_or_else(|| not_found("session", &raw_id).public("unknown session"))?
            .session
            .id;
        let path = req
            .query_str("path")
            .ok_or_else(|| invalid("path is required"))?;
        let line = req.query_str("line").map_or(Ok(1), |s| {
            s.parse::<u64>()
                .ok()
                .filter(|n| *n > 0)
                .ok_or_else(|| invalid("line must be a positive whole number"))
        })?;
        let mut reply = g
            .services()
            .files
            .files(req, Some(sid.clone()), FileCall::Preview { path, line })
            .await?;
        if reply["kind"] == "media" {
            let path = reply["path"].as_str().ok_or_else(tickets::invalid)?;
            let expires = g.ports().clock.wall_ms().saturating_add(tickets::TTL);
            let mac = tickets::signature(g, &[&sid, &expires.to_string(), path])
                .ok_or_else(tickets::invalid)?;
            let url = format!(
                "/v1/sessions/{sid}/fs/file/content?path={}&expires={expires}&ticket={mac}",
                tickets::url_encode(path)
            );
            reply["content_url"] = url.into();
            reply["expires_at"] = expires.into();
        }
        answer(200, reply)
    })
}

fn open<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let raw = path_id(p, "sid");
        let facts = sessions::lookup(g, &raw)
            .await?
            .ok_or_else(|| not_found("session", &raw))?;
        let body = req.body_json().await?;
        let path = path(&body, "path")
            .filter(|p| !p.trim().is_empty())
            .ok_or_else(|| invalid("path must be a non-blank string"))?;
        let editor = match &body["editor"] {
            Value::Null => None,
            Value::String(id) if is_opener_id(id) => Some(id.clone()),
            Value::String(_)
            | Value::Bool(_)
            | Value::Number(_)
            | Value::Array(_)
            | Value::Object(_) => {
                return Err(invalid("editor must be an opener id"));
            }
        };
        let line = &body["line"];
        let line = if line.is_null() {
            None
        } else {
            Some(
                line.as_u64()
                    .filter(|n| *n > 0)
                    .ok_or_else(|| invalid("line must be a positive whole number"))?,
            )
        };
        root_required(facts.root.is_some())?;
        let call = FileCall::Open { path, editor, line };
        answer(
            200,
            g.services()
                .files
                .files(req, Some(facts.session.id), call)
                .await?,
        )
    })
}

/// An id of the opener table: lower-case letters, digits and dashes.
fn is_opener_id(id: &str) -> bool {
    (1..=32).contains(&id.len())
        && id
            .bytes()
            .all(|b| b.is_ascii_lowercase() || b.is_ascii_digit() || b == b'-')
}

fn openers<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let raw = path_id(p, "sid");
        let facts = sessions::lookup(g, &raw)
            .await?
            .ok_or_else(|| not_found("session", &raw))?;
        answer(
            200,
            g.services()
                .files
                .files(req, Some(facts.session.id), FileCall::Openers)
                .await?,
        )
    })
}

fn suggest<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let raw = path_id(p, "sid");
        let facts = sessions::lookup(g, &raw)
            .await?
            .ok_or_else(|| not_found("session", &raw))?;
        if let Some(kind) = req.query_str("kind").filter(|k| k != "file") {
            return Err(ApiError::new(
                400,
                "invalid-request",
                format!("unknown suggest kind: {kind}"),
            ));
        }
        root_required(facts.root.is_some())?;
        let call = FileCall::Suggest {
            folder: req.query_str("folder"),
            hidden: req.query_str("is_hidden").as_deref() == Some("true"),
            query: req.query_str("q").unwrap_or_default(),
            limit: req.query::<i64>("limit").unwrap_or(20).clamp(1, 1000) as usize,
            now_ms: g.ports().clock.wall_ms(),
        };
        answer(
            200,
            g.services()
                .files
                .files(req, Some(facts.session.id), call)
                .await?,
        )
    })
}

pub(super) fn root_required(has_root: bool) -> Result<(), ApiError> {
    if has_root {
        Ok(())
    } else {
        Err(ApiError::new(
            409,
            "root-unavailable",
            "Session root is unavailable.",
        ))
    }
}

fn content<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let sid = path_id(p, "sid").to_ascii_lowercase();
        let path = req
            .query_raw("path")
            .filter(|p| !p.trim().is_empty())
            .ok_or_else(tickets::invalid)?;
        if !valid_uuid(&sid) {
            return Err(tickets::invalid());
        }
        tickets::check(
            g,
            req,
            |expires| tickets::signature(g, &[&sid, expires, &path]),
            "read the file preview again",
        )?;
        g.services()
            .files
            .content(req, sid, FileContent::Preview { path })
            .await
    })
}

fn sdk<'a>(
    g: &'a Gateway,
    req: &'a Request,
    p: Params<'a>,
    keys: &'static [&'static str],
    build: impl FnOnce(&Value) -> Option<FileAction> + Send + 'a,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        if !g.has_named_lease(req) {
            let message = "A live named SDK client lease is required";
            return Err(ApiError::new(403, "permission-denied", message).public(message));
        }
        let body = req.body_json().await?;
        let action = body
            .as_object()
            .filter(|obj| obj.keys().all(|k| keys.contains(&k.as_str())))
            .and_then(|_| build(&body))
            .ok_or_else(|| invalid("Check the SDK request arguments."))?;
        let sid = path_id(p, "sid").to_ascii_lowercase();
        if !valid_uuid(&sid) {
            let message = "No such session.";
            return Err(ApiError::new(404, "session-not-found", message).public(message));
        }
        answer(
            200,
            g.services()
                .files
                .files(req, Some(sid), FileCall::Sdk(action))
                .await?,
        )
    })
}
fn path(body: &Value, k: &str) -> Option<String> {
    body[k]
        .as_str()
        .filter(|x| !x.is_empty())
        .map(str::to_owned)
}
fn read<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    sdk(g, r, p, &["path"], |b| {
        Some(FileAction::Read {
            path: path(b, "path")?,
            encoding: None,
        })
    })
}
fn read_text<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    sdk(g, r, p, &["path", "encoding"], |b| {
        let encoding = match b.get("encoding") {
            None => "UTF-8",
            Some(encoding) => encoding.as_str().filter(|s| !s.is_empty())?,
        };
        Some(FileAction::Read {
            path: path(b, "path")?,
            encoding: Some(encoding.into()),
        })
    })
}
fn write<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    sdk(g, r, p, &["path", "data", "encoding", "append"], |b| {
        let append = b.get("append").map_or(Some(false), Value::as_bool)?;
        let data = b["data"].as_str()?;
        let base64 = match b.get("encoding") {
            None => false,
            Some(encoding) => match encoding.as_str()? {
                "base64" => true,
                "utf-8" => false,
                _ => return None,
            },
        };
        Some(FileAction::Write {
            path: path(b, "path")?,
            data: data.into(),
            base64,
            append,
        })
    })
}
fn list<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    sdk(g, r, p, &["path"], |b| {
        Some(FileAction::List(path(b, "path")?))
    })
}
fn stat<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    sdk(g, r, p, &["path"], |b| {
        Some(FileAction::Stat(path(b, "path")?))
    })
}
fn exists<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    sdk(g, r, p, &["path"], |b| {
        Some(FileAction::Exists(path(b, "path")?))
    })
}
fn sdk_mkdir<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    sdk(g, r, p, &["path"], |b| {
        Some(FileAction::Mkdir(path(b, "path")?))
    })
}
fn remove<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    sdk(g, r, p, &["path"], |b| {
        Some(FileAction::Remove(path(b, "path")?))
    })
}
fn copy<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    sdk(g, r, p, &["src", "dst"], |b| {
        Some(FileAction::Copy {
            from: path(b, "src")?,
            to: path(b, "dst")?,
        })
    })
}
fn move_file<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    sdk(g, r, p, &["src", "dst"], |b| {
        Some(FileAction::Move {
            from: path(b, "src")?,
            to: path(b, "dst")?,
        })
    })
}
