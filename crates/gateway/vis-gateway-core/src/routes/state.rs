use crate::{ApiError, Gateway, Header, Method, Param, Params, Request, Response, turns::State};
use serde::{Deserialize, de::DeserializeOwned};
use serde_json::Value;
use vis_contract::open::Object;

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

/// `sdk_value` in `gateway.json`.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Set {
    value: Value,
}

/// `sdk_state_update` in `gateway.json`.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Update {
    values: Object,
}

/// `sdk_state_pop` in `gateway.json`.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Pop {
    key: String,
    #[serde(default)]
    default: Value,
}

/// The body, when it has the shape of `T`. Serde also reads a struct from a list: refuse that.
async fn sent<T: DeserializeOwned>(r: &Request) -> Result<Option<T>, ApiError> {
    let body = r.body_json().await?;
    let body = body.is_object().then(|| T::deserialize(body).ok());
    Ok(body.flatten())
}

async fn run(g: &Gateway, r: &Request, p: Params<'_>, op: Op) -> Result<Response, ApiError> {
    let caller = r
        .headers
        .get(Header::ClientId)
        .and_then(|id| g.leases.lock().owner(id, g.ports().clock.monotonic_ms()))
        .ok_or_else(|| denied("A live named SDK client lease is required"))?;
    let owner = super::common::path_id(p, Param::Owner);
    let key = super::common::path_id(p, Param::Key);
    let invalid = || {
        let message = "Check the SDK request arguments.";
        ApiError::new(400, "invalid-request", message).public(message)
    };
    let state = match op {
        Op::List => State::List,
        Op::Get => State::Get(key),
        Op::Set => {
            let Set { value } = sent(r).await?.ok_or_else(invalid)?;
            State::Set(key, value)
        }
        Op::Delete => State::Delete(key),
        Op::Clear => {
            let body: Option<Object> = sent(r).await?;
            body.filter(Object::is_empty).ok_or_else(invalid)?;
            State::Clear
        }
        Op::Update => {
            let Update { values } = sent(r).await?.ok_or_else(invalid)?;
            State::Update(values)
        }
        Op::Pop => {
            let body: Option<Pop> = sent(r).await?;
            let body = body.filter(|body| !body.key.is_empty());
            let Pop { key, default } = body.ok_or_else(invalid)?;
            State::Pop(key, default)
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
