pub(super) const ROUTES: super::Area = &[
    (crate::Method::Get, "/healthz", health),
    (crate::Method::Get, "/readyz", health),
];

use crate::{ApiError, Gateway, Params, Request, Response, ports::BoxFuture, secret_eq};
use serde_json::json;

pub(super) fn health<'a>(
    gateway: &'a Gateway,
    request: &'a Request,
    _: Params<'a>,
) -> BoxFuture<'a, Result<Response, ApiError>> {
    Box::pin(async move {
        if request.path == "/readyz" && !gateway.ready() {
            return Err(ApiError::new(
                503,
                "gateway-starting",
                "The gateway is starting.",
            ));
        }
        let mut data = gateway.status().await;
        data["status"] = json!("ok");
        data["secret_match"] = json!(
            request
                .headers
                .get("x-vis-gateway-secret")
                .is_some_and(|s| secret_eq(&gateway.config.token, s))
        );
        Ok(Response::json(200, &data))
    })
}
