use super::common::answer;
use crate::{
    ApiError, Gateway, Method, Params, Request, Response,
    ports::BoxFuture,
    views::{Sent, fields},
};
use serde::Deserialize;
use serde_json::json;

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
    Box::pin(async move {
        let mut status = gateway.status().await;
        status.extensions = gateway.ready().then(super::extensions);
        answer(200, json!(status))
    })
}

fn stop<'a>(
    gateway: &'a Gateway,
    _: &'a Request,
    _: Params<'a>,
) -> BoxFuture<'a, Result<Response, ApiError>> {
    Box::pin(async move {
        // The native host schedules shutdown after it sends this response.
        Ok(Response::json(
            200,
            &json!({"stopping": true, "status": gateway.status().await}),
        ))
    })
}

/// The body of a drain. A client can leave out each limit.
#[derive(Default, Deserialize)]
#[serde(default)]
struct DrainBody {
    timeout_ms: Sent<u64>,
    grace_ms: Sent<u64>,
}

fn drain<'a>(
    gateway: &'a Gateway,
    request: &'a Request,
    _: Params<'a>,
) -> BoxFuture<'a, Result<Response, ApiError>> {
    Box::pin(async move {
        let DrainBody {
            timeout_ms,
            grace_ms,
        } = fields(request.body_json().await?);
        let is_valid =
            |ms: &Sent<u64>| ms.is_empty() || ms.value().is_some_and(|n| *n <= 3_600_000);
        if !is_valid(&timeout_ms) || !is_valid(&grace_ms) {
            return Err(ApiError::new(
                400,
                "bad-request",
                "timeout_ms and grace_ms must be integers from 0 to 3600000",
            ));
        }
        let result = gateway
            .services()
            .turns
            .drain(
                timeout_ms.into_value().unwrap_or(60_000),
                grace_ms.into_value().unwrap_or(10_000),
            )
            .await?;
        Ok(Response::json(200, &json!(result)))
    })
}
