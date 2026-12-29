//! The usage of a session.

use super::super::common::*;
use crate::{ApiError, Gateway, Param, Params, Request, Response, services::ApiFuture};
use vis_contract::usage::SessionUsage;

pub(super) fn usage<'a>(g: &'a Gateway, _: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(p, Param::Sid);
        if !valid_uuid(&id) {
            return Err(not_found("session", &id));
        }
        answer(200, session_usage(g, &id).await?)
    })
}

pub(crate) async fn session_usage(g: &Gateway, id: &str) -> Result<SessionUsage, ApiError> {
    let store = &g.services().store;
    let usage = store.session_usage(id.to_ascii_lowercase()).await?;
    Ok(SessionUsage { usage })
}
