use super::{
    common::{answer, invalid, not_found, path_id},
    sessions,
};
use crate::store::SessionFacts;
use crate::{
    ApiError, Gateway, Header, Method, Param, Params, Request, Response,
    secrets::{SecretError, SecretRow, Source},
    services::ApiFuture,
    views::{Sent, fields},
};
use serde::{Deserialize, Serialize};
use vis_contract::secrets::SecretList;

pub(super) const ROUTES: super::Area = &[
    (Method::Delete, "/v1/secrets/:name/cache", forget),
    (Method::Post, "/v1/secrets/:name/reveal", reveal),
    (Method::Get, "/v1/sessions/:sid/secrets", list),
    (Method::Put, "/v1/sessions/:sid/secrets/:name", store_secret),
    (
        Method::Delete,
        "/v1/sessions/:sid/secrets/:name",
        drop_secret,
    ),
];

/// The session that the request names, or the 404 that an unknown one gets.
async fn known(g: &Gateway, raw: &str) -> Result<SessionFacts, ApiError> {
    sessions::lookup(g, raw)
        .await?
        .ok_or_else(|| not_found("session", raw))
}

/// The answer of a refusal: configuration owns the name or the request is wrong.
fn refused(error: SecretError) -> ApiError {
    match error {
        SecretError::Config(name) => ApiError::new(
            409,
            "secret-in-config",
            "A secret from vis.yml holds this name; change it there.",
        )
        .extra("name", name),
        SecretError::Invalid(why) => ApiError::new(400, "invalid-secret", why.to_string()),
        other @ (SecretError::Host { .. } | SecretError::Tainted(_) | SecretError::Unjailed(_)) => {
            ApiError::new(400, "invalid-secret", other.to_string())
        }
    }
}

fn list<'a>(g: &'a Gateway, _: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let sid = known(g, &path_id(p, Param::Sid)).await?.session.id;
        let secrets = g.with_secrets(&sid, |secrets| secrets.list(&sid)).await?;
        answer(200, SecretList { secrets })
    })
}

/// Store `row`. The old value stays in use when the write fails, and both are hidden.
async fn write_row(g: &Gateway, sid: &str, row: &SecretRow) -> Result<(), ApiError> {
    g.secrets_load(sid).await?;
    let mut change = g
        .secret_change(row.session.as_deref(), &row.name)
        .ok_or_else(busy)?;
    g.with_secrets(sid, |secrets| secrets.stage(row))
        .await
        .inspect_err(|_| change.answered())?
        .map_err(refused)
        .inspect_err(|_| change.answered())?;
    let stored = g.services().store.secret_put(row.clone()).await;
    change.answered();
    stored?;
    change
        .repeat(|secrets| secrets.put(row.clone()))
        .map_err(refused)
}

/// A secret as a client sends it.
#[derive(Default, Deserialize)]
#[serde(default)]
struct NewSecret {
    value: Sent<String>,
    kind: Sent<String>,
    scope: Sent<String>,
    hosts: Sent<Vec<Sent<String>>>,
}

fn store_secret<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let facts = known(g, &path_id(p, Param::Sid)).await?;
        let is_member = facts.is_member();
        let sid = facts.session.id;
        let name = path_id(p, Param::Name);
        let body = req.body_json().await?;
        if !body.is_object() {
            return Err(invalid("The body must be an object."));
        }
        let body: NewSecret = fields(body);
        if !vis_secrets_masking::is_name(&name) {
            return Err(refused(SecretError::Invalid(
                vis_secrets_masking::InsertError::Name,
            )));
        }
        let value = body.value.into_value().unwrap_or_default();
        if value.is_empty() {
            return Err(refused(SecretError::Invalid(
                vis_secrets_masking::InsertError::Empty,
            )));
        }
        let kind = body
            .kind
            .into_value()
            .unwrap_or_else(|| "secret".to_owned());
        if kind.is_empty() || kind.len() > 64 {
            return Err(invalid("kind is 1 to 64 characters."));
        }
        let session = match body.scope.value().map(String::as_str) {
            None | Some("session") => Some(sid.clone()),
            Some("global") if is_member => {
                return Err(ApiError::new(
                    403,
                    "permission-denied",
                    "Only the gateway owner can store a global secret.",
                ));
            }
            Some("global") => None,
            Some(_) => return Err(invalid("scope must be session or global.")),
        };
        let hosts = match body.hosts {
            Sent::Absent | Sent::Null => None,
            Sent::Value(list) => Some(hosts(list)?),
            Sent::Wrong => return Err(invalid("hosts must be an array or null.")),
        };
        let now = i64::try_from(g.ports().clock.wall_ms()).unwrap_or(i64::MAX);
        let row = SecretRow {
            session,
            name,
            kind,
            source: Source::User,
            value,
            hosts,
            created_at: now,
        };
        write_row(g, &sid, &row).await?;
        answer(200, row.info())
    })
}

fn drop_secret<'a>(g: &'a Gateway, _: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let facts = known(g, &path_id(p, Param::Sid)).await?;
        let is_member = facts.is_member();
        let sid = facts.session.id;
        let name = path_id(p, Param::Name);
        // A secret that this session stored for every session goes from here too.
        // The session of a member never stored one.
        let (own, global) = g
            .with_secrets(&sid, |secrets| {
                let own = secrets.can_delete(Some(&sid), &name)?;
                let global = !own && !is_member && secrets.can_delete(None, &name)?;
                Ok((own, global))
            })
            .await?
            .map_err(refused)?;
        if !own && !global {
            return answer(200, false);
        }
        let owner = own.then_some(sid);
        let store = &g.services().store;
        let mut change = g.secret_change(owner.as_deref(), &name).ok_or_else(busy)?;
        let gone = store.secret_delete(owner.clone(), name.clone()).await;
        change.answered();
        let gone = gone?;
        // Only now: a failed write must not uncover the value.
        drop(change.repeat(|secrets| secrets.delete(owner.as_deref(), &name)));
        answer(200, gone)
    })
}

fn busy() -> ApiError {
    ApiError::new(
        409,
        "secret-busy",
        "Another request changes this secret now. Try again.",
    )
}

/// The text field `key` of `body`, when it is a string.
/// The hosts of the request, each a name of 1 to 253 characters.
fn hosts(list: Vec<Sent<String>>) -> Result<Vec<String>, ApiError> {
    if list.len() > 64 {
        return Err(invalid("hosts holds at most 64 names."));
    }
    let named = |host: &String| (1..=253).contains(&host.len());
    list.into_iter()
        .map(|host| {
            let host = host.into_value().filter(named);
            host.ok_or_else(|| invalid("A host is 1 to 253 characters."))
        })
        .collect()
}

fn forget<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    secret(g, req, p, false)
}
fn reveal<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    secret(g, req, p, true)
}

/// The answer about a secret handle: its value, or whether it was there.
#[derive(Serialize)]
struct Held<T> {
    value: T,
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
            .get(Header::ClientId)
            .is_some_and(|id| g.leases.lock().named(id, g.ports.clock.monotonic_ms()))
        {
            return Err(ApiError::new(
                403,
                "permission-denied",
                "A live named SDK client lease is required",
            )
            .public("A live named SDK client lease is required"));
        }
        let handle = path_id(p, Param::Name);
        let host = &g.services().providers;
        let response = if reveal {
            let body = req.body_json().await?;
            if !body.as_object().is_some_and(serde_json::Map::is_empty) {
                return Err(invalid("The body must be an empty object."));
            }
            let value = match g.views().reveal_secret(&handle) {
                Some(value) => Some(value),
                None => host.reveal_secret(handle).await?,
            };
            answer(200, Held { value })
        } else {
            let value = g.views().forget_secret(&handle) || host.forget_secret(handle).await?;
            answer(200, Held { value })
        };
        let mut response = response?;
        response.headers.insert(Header::CacheControl, "no-store");
        Ok(response)
    })
}
