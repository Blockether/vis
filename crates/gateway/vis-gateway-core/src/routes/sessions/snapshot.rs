use super::{answer, lookup, not_found, path_id, soul, spaces, valid_uuid};
use crate::{
    ApiError, Gateway, Header, Param, Params, QueryKey, Request, Response,
    services::{ApiFuture, SnapshotImport},
};
use vis_config::BuiltIn;

fn unavailable() -> ApiError {
    ApiError::new(
        503,
        "snapshot-unavailable",
        "The session snapshot store is unavailable.",
    )
}

pub(in crate::routes) async fn size_limit(g: &Gateway) -> usize {
    let configuration = &g.services().configuration;
    let limit = configuration
        .machine_setting(BuiltIn::SessionSnapshotLimit)
        .await;
    match limit.as_ref().and_then(serde_json::Value::as_str) {
        Some("256_mib") => 256 << 20,
        Some("512_mib") => 512 << 20,
        _ => 1 << 30,
    }
}

pub(super) fn export<'a>(g: &'a Gateway, _: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(p, Param::Sid);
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
            .insert(Header::ContentLength, length.to_string());
        response.headers.insert(
            Header::ContentDisposition,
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
        let root = req.query_str(QueryKey::Root);
        req.check_host_folder(root.as_deref()).await?;
        let space_id = match req.query_str(QueryKey::SpaceId) {
            Some(id) => Some(spaces::existing(g, &id).await?),
            None => None,
        };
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
            .get(Header::ContentLength)
            .and_then(|s| s.parse::<usize>().ok())
            .is_some_and(|size| size > limit)
        {
            return Err(too_large());
        }
        let bytes = req.body_prefix(limit + 1).await?;
        if bytes.len() > limit {
            return Err(too_large());
        }
        let root = match root {
            Some(root) => Some(
                g.services()
                    .sessions
                    .session_root(root.into_owned())
                    .await?,
            ),
            None => None,
        };
        let (facts, created) = host
            .import(
                bytes,
                limit,
                SnapshotImport {
                    root,
                    space_id,
                    key: req.query_owned(QueryKey::Key),
                },
            )
            .await?;
        if created {
            g.services().events.created(&facts);
        }
        answer(201, soul(g, &facts))
    })
}

#[cfg(test)]
mod tests {
    use crate::{
        Config, Gateway, Ports,
        ports::Readiness,
        services::{Configuration, Services},
        testing::{CountedIds, InlineSpawner, ManualClock, ready},
    };
    use std::sync::Arc;

    #[test]
    fn the_size_limit_follows_the_machine_setting() {
        for (state, mib) in [
            ("", 1024),
            ("toggles: {session_snapshot_limit: 256_mib}\n", 256),
            ("toggles: {session_snapshot_limit: 512_mib}\n", 512),
        ] {
            let files = vis_config::MemoryConfigFiles::default();
            let path = "/.vis/state.yml".to_owned();
            files.values.lock().text.insert(path, state.into());
            let services = Services {
                configuration: Configuration {
                    files: Arc::new(files),
                    ..Configuration::default()
                },
                ..Services::default()
            };
            let ports = Ports {
                clock: Arc::new(ManualClock::default()),
                random: Arc::new(CountedIds::default()),
                spawner: Arc::new(InlineSpawner),
            };
            let gateway =
                Gateway::with_services(Config::default(), ports, Readiness::Ready, services);
            assert_eq!(ready(super::size_limit(&gateway)), mib * 1024 * 1024);
        }
    }
}
