//! Gateway-owned plugin packages and actions.

use super::common::path_id;
use crate::{
    ApiError, Gateway, Handler, Method, Param, Params, Request, Response, ports::BoxFuture,
};

pub(super) const ROUTES: &[(Method, &str, Handler)] = &[
    (Method::Get, "/v1/plugins", catalog),
    (Method::Get, "/v1/plugins/:name", package),
    (Method::Post, "/v1/plugins/actions/run", plugin),
];

fn owner(g: &Gateway, r: &Request) -> Result<(), ApiError> {
    if !g.is_owner(r)? {
        return Err(ApiError::new(
            403,
            "forbidden",
            "Only the gateway owner can use installed plugins.",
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
