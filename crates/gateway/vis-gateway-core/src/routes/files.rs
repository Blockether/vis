use super::{
    common::{answer, invalid, not_found, path_id, valid_uuid},
    sessions, tickets,
};
use crate::{
    ApiError, Gateway, Method, Param, Params, QueryKey, Request, Response,
    services::{ApiFuture, FileAction, FileCall, FileContent, FileReply},
    views::{Sent, fields},
};
use serde::{Deserialize, de::DeserializeOwned};
use serde_json::Value;
use vis_contract::files::FilePreview;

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

#[derive(Default, Deserialize)]
#[serde(default)]
struct NewFolder {
    path: Sent<String>,
    name: Sent<String>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct OpenFile {
    path: Sent<String>,
    editor: Sent<String>,
    line: Sent<u64>,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct SdkPath {
    path: String,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct SdkReadText {
    path: String,
    #[serde(default = "utf_8")]
    encoding: String,
}

fn utf_8() -> String {
    "UTF-8".into()
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct SdkWrite {
    path: String,
    data: String,
    #[serde(default)]
    encoding: DataEncoding,
    #[serde(default)]
    append: bool,
}

#[derive(Default, Deserialize, PartialEq)]
enum DataEncoding {
    #[default]
    #[serde(rename = "utf-8")]
    Utf8,
    #[serde(rename = "base64")]
    Base64,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct SdkMove {
    src: String,
    dst: String,
}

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
                        path: req.query_owned(QueryKey::Path),
                    },
                )
                .await?,
        )
    })
}
fn mkdir<'a>(g: &'a Gateway, req: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let body: NewFolder = fields(req.body_json().await?);
        let path = body.path.into_value().unwrap_or_default();
        let name = body.name.text().unwrap_or_default();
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
        let raw_id = path_id(p, Param::Sid);
        let sid = sessions::lookup(g, &raw_id)
            .await?
            .ok_or_else(|| not_found("session", &raw_id).public("unknown session"))?
            .session
            .id;
        let path = req
            .query_str(QueryKey::Path)
            .ok_or_else(|| invalid("path is required"))?;
        let line = req.query_str(QueryKey::Line).map_or(Ok(1), |s| {
            s.parse::<u64>()
                .ok()
                .filter(|n| *n > 0)
                .ok_or_else(|| invalid("line must be a positive whole number"))
        })?;
        let reply = g
            .services()
            .files
            .files(
                req,
                Some(sid.clone()),
                FileCall::Preview {
                    path: path.into_owned(),
                    line,
                },
            )
            .await?;
        let FileReply::Media(file) = reply else {
            return answer(200, reply);
        };
        let expires = g.ports().clock.wall_ms().saturating_add(tickets::TTL);
        let mac = tickets::signature(g, &[&sid, &expires.to_string(), &file.path])
            .ok_or_else(tickets::invalid)?;
        let content_url = format!(
            "/v1/sessions/{sid}/fs/file/content?path={}&expires={expires}&ticket={mac}",
            tickets::url_encode(&file.path)
        );
        let preview = FilePreview::Media {
            path: file.path,
            media_type: file.media_type,
            size_bytes: file.size_bytes,
            content_url,
            expires_at: expires,
        };
        answer(200, preview)
    })
}

fn open<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let raw = path_id(p, Param::Sid);
        let facts = sessions::lookup(g, &raw)
            .await?
            .ok_or_else(|| not_found("session", &raw))?;
        let body: OpenFile = fields(req.body_json().await?);
        let path = body.path.into_value();
        let path = path
            .filter(|path| !path.trim().is_empty())
            .ok_or_else(|| invalid("path must be a non-blank string"))?;
        let editor = match body.editor {
            Sent::Absent | Sent::Null => None,
            Sent::Value(id) if is_opener_id(&id) => Some(id),
            Sent::Value(_) | Sent::Wrong => return Err(invalid("editor must be an opener id")),
        };
        let line = match body.line {
            Sent::Absent | Sent::Null => None,
            Sent::Value(line) if line > 0 => Some(line),
            Sent::Value(_) | Sent::Wrong => {
                return Err(invalid("line must be a positive whole number"));
            }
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
        let raw = path_id(p, Param::Sid);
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
        let raw = path_id(p, Param::Sid);
        let facts = sessions::lookup(g, &raw)
            .await?
            .ok_or_else(|| not_found("session", &raw))?;
        if let Some(kind) = req.query_str(QueryKey::Kind).filter(|k| k != "file") {
            return Err(ApiError::new(
                400,
                "invalid-request",
                format!("unknown suggest kind: {kind}"),
            ));
        }
        root_required(facts.root.is_some())?;
        let call = FileCall::Suggest {
            folder: req.query_owned(QueryKey::Folder),
            hidden: req.query_str(QueryKey::IsHidden).as_deref() == Some("true"),
            query: req.query_owned(QueryKey::Q).unwrap_or_default(),
            limit: req
                .query::<i64>(QueryKey::Limit)
                .unwrap_or(20)
                .clamp(1, 1000) as usize,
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
        let sid = path_id(p, Param::Sid).to_ascii_lowercase();
        let path = req
            .query_raw(QueryKey::Path)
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
            .content(
                req,
                sid,
                FileContent::Preview {
                    path: path.into_owned(),
                },
            )
            .await
    })
}

/// `build` gets the arguments, and answers `None` for a blank path.
fn sdk<'a, T: DeserializeOwned>(
    g: &'a Gateway,
    req: &'a Request,
    p: Params<'a>,
    build: impl FnOnce(T) -> Option<FileAction> + Send + 'a,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        if !g.has_named_lease(req) {
            let message = "A live named SDK client lease is required";
            return Err(ApiError::new(403, "permission-denied", message).public(message));
        }
        let body = req.body_json().await?;
        let action = Some(body)
            .filter(Value::is_object)
            .and_then(|body| serde_json::from_value(body).ok())
            .and_then(build)
            .ok_or_else(|| invalid("Check the SDK request arguments."))?;
        let sid = path_id(p, Param::Sid).to_ascii_lowercase();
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

fn filled(path: String) -> Option<String> {
    (!path.is_empty()).then_some(path)
}

/// An action that takes only a path.
fn sdk_path<'a>(
    g: &'a Gateway,
    req: &'a Request,
    p: Params<'a>,
    build: impl FnOnce(String) -> FileAction + Send + 'a,
) -> ApiFuture<'a, Response> {
    sdk(g, req, p, |SdkPath { path }| filled(path).map(build))
}
fn read<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    sdk_path(g, r, p, |path| FileAction::Read {
        path,
        encoding: None,
    })
}
fn read_text<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    sdk(g, r, p, |SdkReadText { path, encoding }| {
        Some(FileAction::Read {
            path: filled(path)?,
            encoding: Some(filled(encoding)?),
        })
    })
}
fn write<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    sdk(g, r, p, |write: SdkWrite| {
        Some(FileAction::Write {
            path: filled(write.path)?,
            data: write.data,
            base64: write.encoding == DataEncoding::Base64,
            append: write.append,
        })
    })
}
fn list<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    sdk_path(g, r, p, FileAction::List)
}
fn stat<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    sdk_path(g, r, p, FileAction::Stat)
}
fn exists<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    sdk_path(g, r, p, FileAction::Exists)
}
fn sdk_mkdir<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    sdk_path(g, r, p, FileAction::Mkdir)
}
fn remove<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    sdk_path(g, r, p, FileAction::Remove)
}
fn copy<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    sdk(g, r, p, |SdkMove { src, dst }| {
        Some(FileAction::Copy {
            from: filled(src)?,
            to: filled(dst)?,
        })
    })
}
fn move_file<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    sdk(g, r, p, |SdkMove { src, dst }| {
        Some(FileAction::Move {
            from: filled(src)?,
            to: filled(dst)?,
        })
    })
}
