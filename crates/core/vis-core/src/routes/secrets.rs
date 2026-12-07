use super::common::{invalid, path_id};
use crate::{ApiError, Gateway, Method, Params, Request, Response, services::ApiFuture};
use serde_json::json;

pub(super) const ROUTES: super::Area = &[
    (Method::Delete, "/v1/secrets/:name/cache", forget),
    (Method::Post, "/v1/secrets/:name/reveal", reveal),
];

fn forget<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    secret(g, req, p, false)
}
fn reveal<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    secret(g, req, p, true)
}

fn secret<'a>(
    g: &'a Gateway,
    req: &'a Request,
    p: Params<'a>,
    reveal: bool,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        if !req
            .headers
            .get("x-vis-client-id")
            .is_some_and(|id| g.leases.borrow().named(id, g.ports.clock.monotonic_ms()))
        {
            return Err(ApiError::new(
                403,
                "permission-denied",
                "A live named SDK client lease is required",
            )
            .public("A live named SDK client lease is required"));
        }
        let handle = path_id(p, "name");
        let host = &g.services().providers;
        let value = if reveal {
            let body = req.body_json().await?;
            if !body.as_object().is_some_and(serde_json::Map::is_empty) {
                return Err(invalid("The body must be an empty object."));
            }
            let value = match g.views().reveal_secret(&handle) {
                Some(value) => Some(value),
                None => host.reveal_secret(handle).await?,
            };
            json!({"value":value})
        } else {
            json!({"value":g.views().forget_secret(&handle) || host.forget_secret(handle).await?})
        };
        let mut response = Response::json(200, &value);
        response.headers.insert("cache-control", "no-store");
        Ok(response)
    })
}
