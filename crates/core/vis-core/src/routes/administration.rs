use crate::{ApiError, Gateway, Method, Params, Request, Response, ports::LocalBoxFuture};
use serde_json::{Value, json};

pub(super) const ROUTES: super::Area = &[
    (Method::Get, "/v1/admin/status", status),
    (Method::Post, "/v1/admin/stop", stop),
    (Method::Post, "/v1/admin/drain", drain),
];

pub(super) fn status<'a>(
    gateway: &'a Gateway,
    _: &'a Request,
    _: Params<'a>,
) -> LocalBoxFuture<'a, Result<Response, ApiError>> {
    Box::pin(async move {
        let mut data = gateway.status().await;
        if gateway.ready() {
            data["extensions"] = super::extensions();
        }
        Ok(Response::json(200, &data))
    })
}

fn stop<'a>(
    gateway: &'a Gateway,
    _: &'a Request,
    _: Params<'a>,
) -> LocalBoxFuture<'a, Result<Response, ApiError>> {
    Box::pin(async move {
        // The native host schedules shutdown after it sends this response.
        Ok(Response::json(
            200,
            &json!({"stopping": true, "status": gateway.status().await}),
        ))
    })
}

fn drain<'a>(
    gateway: &'a Gateway,
    request: &'a Request,
    _: Params<'a>,
) -> LocalBoxFuture<'a, Result<Response, ApiError>> {
    Box::pin(async move {
        let body = request.body_json().await?;
        let valid = |v: &Value| v.is_null() || v.as_u64().is_some_and(|n| n <= 3_600_000);
        if !valid(&body["timeout_ms"]) || !valid(&body["grace_ms"]) {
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
                body["timeout_ms"].as_u64().unwrap_or(60_000),
                body["grace_ms"].as_u64().unwrap_or(10_000),
            )
            .await?;
        Ok(Response::json(200, &json!(result)))
    })
}
