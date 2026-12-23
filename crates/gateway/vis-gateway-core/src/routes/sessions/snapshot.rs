use super::{lookup, not_found, path_id, soul, valid_uuid};
use crate::{
    ApiError, Gateway, Params, Request, Response,
    services::{ApiFuture, SnapshotImport},
    store::SettingOwner,
};

fn unavailable() -> ApiError {
    ApiError::new(
        503,
        "snapshot-unavailable",
        "The session snapshot store is unavailable.",
    )
}

pub(in crate::routes) async fn size_limit(g: &Gateway) -> usize {
    let settings = g.services().store.settings_read(SettingOwner::Global).await;
    let setting = settings
        .as_ref()
        .ok()
        .and_then(|row| row.get("session_snapshot_limit"))
        .and_then(serde_json::Value::as_str);
    (match setting {
        Some("256_mib") => 256,
        Some("512_mib") => 512,
        _ => 1024,
    }) * 1024
        * 1024
}

pub(super) fn export<'a>(g: &'a Gateway, _: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(p, "sid");
        if !valid_uuid(&id) {
            return Err(not_found("session", &id));
        }
        let Some(host) = g.services().snapshots.as_ref() else {
            if matches!(lookup(g, &id).await, Ok(None)) {
                return Err(not_found("session", &id));
            }
            return Err(unavailable());
        };
        let bytes = host
            .export(
                id.to_ascii_lowercase(),
                size_limit(g).await,
                g.config.version.clone().unwrap_or_else(|| "dev".into()),
                g.config.token.clone(),
            )
            .await?
            .ok_or_else(|| not_found("session", &id))?;
        let length = bytes.len();
        let mut response = Response::bytes(200, "application/octet-stream", bytes);
        response
            .headers
            .insert("content-length", length.to_string());
        response.headers.insert(
            "content-disposition",
            format!("attachment; filename=\"{id}.vissnap\""),
        );
        Ok(response)
    })
}

pub(super) fn import<'a>(
    g: &'a Gateway,
    req: &'a Request,
    _: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let host = g.services().snapshots.as_ref().ok_or_else(unavailable)?;
        let limit = size_limit(g).await;
        let too_large = || {
            let message = "The session snapshot exceeds the size limit";
            ApiError::new(413, "session/snapshot-too-large", message)
                .public(message)
                .closing()
        };
        if req
            .headers
            .get("content-length")
            .and_then(|s| s.parse::<usize>().ok())
            .is_some_and(|size| size > limit)
        {
            return Err(too_large());
        }
        let bytes = req.body_prefix(limit + 1).await?;
        if bytes.len() > limit {
            return Err(too_large());
        }
        let root = req.query_str("root");
        let root = match root {
            Some(root) => Some(g.services().sessions.session_root(root).await?),
            None => None,
        };
        let (facts, created) = host
            .import(
                bytes,
                limit,
                SnapshotImport {
                    root,
                    space_id: req.query_str("space_id"),
                    key: req.query_str("key"),
                },
            )
            .await?;
        if created {
            g.services().events.created(&facts);
        }
        Ok(Response::json(201, &soul(g, &facts)))
    })
}
