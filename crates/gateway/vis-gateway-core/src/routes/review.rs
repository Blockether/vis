//! Read Git changes for the interactive client.
use super::{common::*, sessions};
use crate::{ApiError, Gateway, Method, Param, Params, Request, Response, services::ApiFuture};

pub(super) const ROUTES: super::Area = &[(Method::Post, "/v1/sessions/:sid/review", review)];

fn review<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        if req.agent_session().is_some() {
            return Err(ApiError::new(
                403,
                "forbidden-session",
                "Review requires an interactive client.",
            ));
        }
        let sid = path_id(p, Param::Sid);
        let facts = sessions::lookup(g, &sid)
            .await?
            .ok_or_else(|| not_found("session", &sid))?;
        let input = req.body_json().await?;
        let host = g
            .services()
            .review
            .as_ref()
            .ok_or_else(|| ApiError::new(503, "unavailable", "Review is unavailable."))?;
        answer(200, host.review(g, facts, input).await?)
    })
}
