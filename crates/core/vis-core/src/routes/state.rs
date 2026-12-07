use crate::{ApiError, Gateway, Method, Params, Request, Response, turns::State};
use serde_json::Value;

pub(super) const ROUTES: super::Area = &[
    (Method::Get, "/v1/state/:owner", list),
    (Method::Get, "/v1/state/:owner/:key", get),
    (Method::Put, "/v1/state/:owner/:key", set),
    (Method::Delete, "/v1/state/:owner/:key", delete),
    (Method::Post, "/v1/state/:owner/actions/clear", clear),
    (Method::Post, "/v1/state/:owner/actions/update", update),
    (Method::Post, "/v1/state/:owner/actions/pop", pop),
];

#[derive(Clone, Copy)]
enum Op {
    List,
    Get,
    Set,
    Delete,
    Clear,
    Update,
    Pop,
}
macro_rules! route {
    ($name:ident,$op:ident) => {
        fn $name<'a>(
            g: &'a Gateway,
            r: &'a Request,
            p: Params<'a>,
        ) -> crate::ports::LocalBoxFuture<'a, Result<Response, ApiError>> {
            Box::pin(run(g, r, p, Op::$op))
        }
    };
}
route!(list, List);
route!(get, Get);
route!(set, Set);
route!(delete, Delete);
route!(clear, Clear);
route!(update, Update);
route!(pop, Pop);

async fn run(g: &Gateway, r: &Request, p: Params<'_>, op: Op) -> Result<Response, ApiError> {
    let caller = r
        .headers
        .get("x-vis-client-id")
        .and_then(|id| g.leases.borrow().owner(id, g.ports().clock.monotonic_ms()))
        .ok_or_else(|| denied("A live named SDK client lease is required"))?;
    let owner = super::common::path_id(p.clone(), "owner");
    let key = super::common::path_id(p, "key");
    let invalid = || {
        let message = "Check the SDK request arguments.";
        ApiError::new(400, "invalid-request", message).public(message)
    };
    let mut body = match op {
        Op::Set | Op::Clear | Op::Update | Op::Pop => r
            .body_json()
            .await?
            .as_object()
            .cloned()
            .ok_or_else(invalid)?,
        _ => Default::default(),
    };
    let state = match op {
        Op::List => State::List,
        Op::Get => State::Get(key),
        Op::Set => State::Set(key, body.remove("value").ok_or_else(invalid)?),
        Op::Delete => State::Delete(key),
        Op::Clear => State::Clear,
        Op::Update => State::Update(
            body.remove("values")
                .and_then(|v| v.as_object().cloned())
                .ok_or_else(invalid)?,
        ),
        Op::Pop => State::Pop(
            body.remove("key")
                .and_then(|v| v.as_str().filter(|s| !s.is_empty()).map(str::to_owned))
                .ok_or_else(invalid)?,
            body.remove("default").unwrap_or(Value::Null),
        ),
    };
    if !body.is_empty() {
        return Err(invalid());
    }
    if owner != caller {
        return Err(denied(
            "The SDK caller does not have permission for this operation.",
        ));
    }
    let result = g.services().turns.sdk_state(owner, state).await?;
    Ok(Response::json(200, &result))
}

fn denied(message: &'static str) -> ApiError {
    ApiError::new(403, "permission-denied", message).public(message)
}
