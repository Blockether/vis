pub(super) const ROUTES: super::Area = &[
    (crate::Method::Get, "/healthz", health),
    (crate::Method::Get, "/readyz", health),
];

use super::common::answer;
use crate::{ApiError, Gateway, Header, Params, Request, Response, ports::BoxFuture, secret_eq};
use vis_contract::gateway::GatewayState;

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
        if !gateway.is_owner(request)? {
            return answer(200, gateway.public_health().await);
        }
        let mut status = gateway.status().await;
        status.status = GatewayState::Ok;
        let secret = request.headers.get(Header::GatewaySecret);
        status.secret_match = Some(secret.is_some_and(|s| secret_eq(&gateway.config.token, s)));
        answer(200, status)
    })
}
