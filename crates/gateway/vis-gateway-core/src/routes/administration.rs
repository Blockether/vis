use super::common::answer;
use crate::{ApiError, Gateway, Method, Params, Request, Response, ports::BoxFuture};
use vis_contract::gateway::{DrainRequest, GatewayStop};

pub(super) const ROUTES: super::Area = &[
    (Method::Get, "/v1/admin/status", status),
    (Method::Post, "/v1/admin/stop", stop),
    (Method::Post, "/v1/admin/drain", drain),
];

pub(super) fn status<'a>(
    gateway: &'a Gateway,
    _: &'a Request,
    _: Params<'a>,
) -> BoxFuture<'a, Result<Response, ApiError>> {
    Box::pin(async move { answer(200, gateway.status().await) })
}

fn stop<'a>(
    gateway: &'a Gateway,
    _: &'a Request,
    _: Params<'a>,
) -> BoxFuture<'a, Result<Response, ApiError>> {
    Box::pin(async move {
        // The native host schedules shutdown after it sends this response.
        let status = gateway.status().await;
        answer(
            200,
            GatewayStop {
                stopping: true,
                status,
            },
        )
    })
}

fn drain<'a>(
    gateway: &'a Gateway,
    request: &'a Request,
    _: Params<'a>,
) -> BoxFuture<'a, Result<Response, ApiError>> {
    Box::pin(async move {
        let DrainRequest {
            timeout_ms,
            grace_ms,
        } = request.body().await?;
        if timeout_ms.max(grace_ms) > Some(3_600_000) {
            return Err(ApiError::new(
                400,
                "bad-request",
                "timeout_ms and grace_ms must be integers from 0 to 3600000",
            ));
        }
        let result = gateway
            .services()
            .turns
            .drain(timeout_ms.unwrap_or(60_000), grace_ms.unwrap_or(10_000))
            .await?;
        answer(200, result)
    })
}
