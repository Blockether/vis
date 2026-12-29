use crate::{ApiError, Gateway, Header, Method, Param, Params, Request, Response, turns::State};
use vis_contract::{
    extensions::{StatePop, StateUpdate, StateValue},
    gateway::Empty,
};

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
        ) -> crate::ports::BoxFuture<'a, Result<Response, ApiError>> {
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
        .get(Header::ClientId)
        .and_then(|id| g.leases.lock().owner(id, g.ports().clock.monotonic_ms()))
        .ok_or_else(|| denied("A live named SDK client lease is required"))?;
    let owner = super::common::path_id(p, Param::Owner);
    let key = super::common::path_id(p, Param::Key);
    let state = match op {
        Op::List => State::List,
        Op::Get => State::Get(key),
        Op::Set => {
            let StateValue { value } = r.body().await?;
            State::Set(key, value.unwrap_or_default())
        }
        Op::Delete => State::Delete(key),
        Op::Clear => {
            let Empty {} = r.body().await?;
            State::Clear
        }
        Op::Update => {
            let StateUpdate { values } = r.body().await?;
            State::Update(values)
        }
        Op::Pop => {
            let StatePop { key, default } = r.body().await?;
            if key.is_empty() {
                let message = "key must be a non-empty string";
                return Err(ApiError::new(400, "invalid-request", message).public(message));
            }
            State::Pop(key, default.into_value().unwrap_or_default())
        }
    };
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
