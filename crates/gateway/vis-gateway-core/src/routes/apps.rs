//! Global App routes share the View registry and the producer contract.

use super::{common::path_id, events, views as v};
use crate::{
    ApiError, Gateway, Handler, Method, Param, Params, Request, Response, ports::BoxFuture,
};

pub(super) const ROUTES: &[(Method, &str, Handler)] = &[
    (Method::Get, "/v1/plugins", catalog),
    (Method::Get, "/v1/plugins/:name", package),
    (Method::Post, "/v1/plugins/actions/run", plugin),
    (Method::Get, "/v1/apps", v::list),
    (Method::Post, "/v1/apps", v::app_door),
    (Method::Delete, "/v1/apps/:view-id", v::close),
    (Method::Get, "/v1/apps/:view-id", v::read),
    (Method::Patch, "/v1/apps/:view-id", v::patch),
    (Method::Post, "/v1/apps/:view-id/actions", v::action),
    (Method::Post, "/v1/apps/:view-id/archive", v::archive),
    (Method::Post, "/v1/apps/:view-id/close", v::end),
    (Method::Get, "/v1/apps/:view-id/events", events::view),
    (Method::Post, "/v1/apps/:view-id/reply", v::reply),
    (Method::Get, "/v1/apps/:view-id/state", v::state),
    (Method::Post, "/v1/apps/:view-id/submission", v::submission),
    (Method::Post, "/v1/apps/:view-id/validated", v::validated),
    (Method::Post, "/v1/apps/:view-id/watch", v::watch),
    (
        Method::Delete,
        "/v1/apps/:view-id/watch/:watch-id",
        v::unwatch,
    ),
    (
        Method::Get,
        "/v1/apps/:view-id/watch/:watch-id",
        v::watch_result,
    ),
    (Method::Post, "/v1/sessions/:sid/apps", v::app_door),
];

fn owner(g: &Gateway, r: &Request) -> Result<(), ApiError> {
    if !g.is_owner(r)? {
        return Err(ApiError::new(
            403,
            "forbidden",
            "Only the gateway owner can use installed apps.",
        ));
    }
    Ok(())
}

fn catalog<'a>(
    g: &'a Gateway,
    r: &'a Request,
    _: Params<'a>,
) -> BoxFuture<'a, Result<Response, ApiError>> {
    Box::pin(async move {
        owner(g, r)?;
        Ok(Response::json(
            200,
            &g.services().turns.plugin_catalog().await?,
        ))
    })
}

fn package<'a>(
    g: &'a Gateway,
    r: &'a Request,
    p: Params<'a>,
) -> BoxFuture<'a, Result<Response, ApiError>> {
    Box::pin(async move {
        owner(g, r)?;
        Ok(Response::json(
            200,
            &g.services()
                .turns
                .plugin_package(path_id(p, Param::Name))
                .await?,
        ))
    })
}

fn plugin<'a>(
    g: &'a Gateway,
    r: &'a Request,
    _: Params<'a>,
) -> BoxFuture<'a, Result<Response, ApiError>> {
    Box::pin(async move {
        owner(g, r)?;
        let answer = g.services().turns.plugin(r.body().await?).await?;
        Ok(Response::json(200, &answer))
    })
}
