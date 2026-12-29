//! MCP management and scoped application requests.

use super::{
    Area,
    common::{answer, path_id},
    settings,
};
use crate::{
    ApiError, Gateway, Method, Param, Params, QueryKey, Request, Response,
    mcp::{self, Definition, Registry, Written, oauth::Action},
    services::ApiFuture,
    store::SettingOwner,
};
use serde::{Deserialize, Serialize};
use serde_json::Value;
use vis_contract::{
    mcp::{McpCallbackMode, McpDeleted, McpServerRow},
    open::{Object, or_default},
    settings::SettingScope,
};

/// The body of a request that writes a server.
#[derive(Default, Deserialize)]
#[serde(default)]
struct ServerBody {
    #[serde(deserialize_with = "or_default")]
    name: Option<String>,
    #[serde(deserialize_with = "or_default")]
    enabled: Option<bool>,
    /// Without it, the body itself is the server.
    server: Option<Value>,
    keep_env: Option<Vec<String>>,
    keep_headers: Option<Vec<String>>,
}

impl ServerBody {
    fn read(body: &Value) -> Result<Self, ApiError> {
        let read = Option::<Self>::deserialize(body).map_err(|_| {
            let message = "keep_env and keep_headers must be lists of names";
            mcp::fault(400, "mcp/invalid-server", message)
        });
        Ok(read?.unwrap_or_default())
    }

    fn written(self, mut body: Value) -> Written {
        let server = self.server.unwrap_or_else(|| {
            if let Some(fields) = body.as_object_mut() {
                fields.shift_remove("scope");
                fields.shift_remove("target_id");
            }
            body
        });
        Written {
            server,
            keep_env: self.keep_env,
            keep_headers: self.keep_headers,
        }
    }
}

/// The body of a sign-in request.
#[derive(Default, Deserialize)]
#[serde(default)]
struct AuthBody {
    callback_mode: Value,
    #[serde(deserialize_with = "or_default")]
    flow_id: Option<String>,
    input: Value,
    redirect_url: Value,
    code: Value,
}

impl AuthBody {
    fn callback_mode(&self) -> Result<McpCallbackMode, ApiError> {
        let mode = Option::deserialize(&self.callback_mode).map_err(|_| {
            let message = "Unsupported OAuth callback mode";
            mcp::fault(400, "mcp/oauth-error", message)
        })?;
        Ok(mode.unwrap_or(McpCallbackMode::Loopback))
    }

    /// The redirect URL or the code that a person gives: the first that is there.
    fn answer(&self) -> Option<&str> {
        [&self.input, &self.redirect_url, &self.code]
            .into_iter()
            .find(|value| !value.is_null() && **value != false)
            .and_then(Value::as_str)
            .filter(|text| !text.trim().is_empty())
    }
}

/// The body of an MCP App request.
#[derive(Default, Deserialize)]
#[serde(default)]
struct AppBody {
    #[serde(deserialize_with = "or_default")]
    server: String,
    #[serde(deserialize_with = "or_default")]
    method: Option<String>,
    #[serde(deserialize_with = "or_default")]
    params: Object,
}

pub(super) const ROUTES: Area = &[
    (Method::Get, "/v1/mcp/servers", inventory),
    (Method::Post, "/v1/mcp/servers", manage),
    (Method::Delete, "/v1/mcp/servers/:name", manage),
    (Method::Post, "/v1/mcp/servers/actions/test", manage),
    (Method::Post, "/v1/mcp/servers/:name/actions/enable", manage),
    (
        Method::Post,
        "/v1/mcp/servers/:name/actions/kill",
        lifecycle,
    ),
    (
        Method::Post,
        "/v1/mcp/servers/:name/actions/start",
        lifecycle,
    ),
    (
        Method::Post,
        "/v1/mcp/servers/:name/auth/start",
        authentication,
    ),
    (
        Method::Post,
        "/v1/mcp/servers/:name/auth/complete",
        authentication,
    ),
    (
        Method::Post,
        "/v1/mcp/servers/:name/auth/poll",
        authentication,
    ),
    (
        Method::Post,
        "/v1/mcp/servers/:name/auth/cancel",
        authentication,
    ),
    (
        Method::Post,
        "/v1/mcp/servers/:name/auth/logout",
        authentication,
    ),
    (Method::Post, "/v1/sessions/:sid/mcp-apps/rpc", app),
];

fn invalid(message: &'static str) -> ApiError {
    mcp::fault(400, "mcp/invalid-request", message)
}

fn name(raw: &str) -> Result<String, ApiError> {
    mcp::canonical_name(raw).ok_or_else(|| {
        mcp::fault(
            400,
            "mcp/invalid-name",
            "MCP server name must contain a letter or a digit",
        )
    })
}

fn global_only(request: &Request, body: &Value) -> Result<(), ApiError> {
    let place = settings::Place::read(body);
    let scope = place.scope.or_else(|| request.query_owned(QueryKey::Scope));
    let target = !place.target_id.is_null() || request.query_str(QueryKey::TargetId).is_some();
    if scope.is_some_and(|s| s != "global") || target {
        return Err(mcp::fault(
            400,
            "mcp/global-only",
            "Lifecycle and authentication are global-only",
        ));
    }
    Ok(())
}

/// MCP servers run with the rights and the tokens of the gateway owner.
fn owner_only(target: &settings::Target) -> Result<(), ApiError> {
    if target.is_member {
        return Err(mcp::fault(
            403,
            "mcp/owner-only",
            "MCP servers are not available in this session",
        ));
    }
    Ok(())
}

struct Scope {
    owners: Vec<SettingOwner>,
    id: Option<String>,
    kind: SettingScope,
}

impl From<settings::Target> for Scope {
    fn from(target: settings::Target) -> Self {
        Self {
            owners: target.owners(),
            id: target.id,
            kind: target.scope,
        }
    }
}

impl Scope {
    async fn read(g: &Gateway, r: &Request, body: &Value) -> Result<Self, ApiError> {
        let target = settings::request_target(g, r, body).await?;
        owner_only(&target)?;
        Ok(target.into())
    }
    fn current(&self) -> &SettingOwner {
        static GLOBAL: SettingOwner = SettingOwner::Global;
        self.owners.last().unwrap_or(&GLOBAL)
    }
    async fn row(
        &self,
        registry: &Registry,
        owner: &SettingOwner,
        def: &Definition,
    ) -> Result<McpServerRow, ApiError> {
        public_row(registry, &self.owners, owner, def).await
    }
}

async fn public_row(
    registry: &Registry,
    owners: &[SettingOwner],
    owner: &SettingOwner,
    def: &Definition,
) -> Result<McpServerRow, ApiError> {
    let mut row = registry.summary(owners, owner, def);
    if def.spec.remote().is_some() {
        let tokens = registry.scoped_token_status(owner, def.name.clone(), Some(def));
        row.is_authorized = Some(tokens.await?.is_authorized);
    }
    Ok(row)
}

/// The servers that a scope sees.
#[derive(Serialize)]
struct Inventory {
    servers: Vec<McpServerRow>,
    #[serde(flatten)]
    target: Option<InventoryTarget>,
}

#[derive(Serialize)]
struct InventoryTarget {
    scope: SettingScope,
    target_id: Option<String>,
}

fn inventory<'a>(g: &'a Gateway, r: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let s = Scope::read(g, r, &Value::Null).await?;
        let registry = &g.services().mcp;
        let mut rows = Vec::new();
        for (owner, def) in registry.effective(&s.owners).await?.values() {
            rows.push(s.row(registry, owner, def).await?);
        }
        answer(
            200,
            Inventory {
                servers: rows,
                target: (s.kind != SettingScope::Global).then_some(InventoryTarget {
                    scope: s.kind,
                    target_id: s.id,
                }),
            },
        )
    })
}

fn manage<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let body = r.body_json().await?;
        let form = ServerBody::read(&body)?;
        let enable = r.path.ends_with("/actions/enable");
        let test = r.path.ends_with("/actions/test") && r.method == "POST";
        if enable && form.enabled.is_none() {
            return Err(invalid("enabled must be a boolean"));
        }
        let candidate = form.enabled.filter(|_| enable);
        let scope = Scope::read(g, r, &body).await?;
        let raw = p
            .get(Param::Name)
            .map(|_| path_id(p, Param::Name))
            .or_else(|| form.name.clone());
        let name = name(raw.as_deref().unwrap_or_default())?;
        let registry = &g.services().mcp;
        let current = scope.current();
        let own = registry.own(current).await?.remove(&name);
        let global = scope.kind == SettingScope::Global;
        if !test && global && own.as_ref().is_some_and(|d| !d.managed) {
            return Err(mcp::fault(
                409,
                "mcp/not-managed",
                format!(
                    "MCP server '{name}' is declared in a hand-written config file, not in this gateway's state; edit it there."
                ),
            ));
        }
        if r.method == "DELETE" {
            if global && own.is_none() {
                return Err(mcp::fault(
                    404,
                    "mcp/not-found",
                    "Unknown MCP server in gateway state",
                ));
            }
            registry.write(current.clone(), name.clone(), None).await?;
            return answer(
                200,
                McpDeleted {
                    name,
                    is_deleted: true,
                },
            );
        }
        if let Some(enabled) = candidate {
            if !global {
                let (owner, def) = registry
                    .effective(&scope.owners)
                    .await?
                    .remove(&name)
                    .ok_or_else(|| {
                        mcp::fault(404, "mcp/not-found", "MCP server not found in this target")
                    })?;
                registry
                    .set_available(current.clone(), name, enabled)
                    .await?;
                registry
                    .reconcile_session(&scope.owners, &owner, &def)
                    .await;
                return answer(200, scope.row(registry, &owner, &def).await?);
            }
            let mut def = own.ok_or_else(mcp::unknown)?;
            def.spec.enabled = Some(enabled);
            registry
                .write(current.clone(), name, Some(def.spec.clone()))
                .await?;
            return answer(200, scope.row(registry, current, &def).await?);
        }
        let before = own.as_ref().filter(|d| !global || d.managed);
        let def = Definition {
            name: name.clone(),
            spec: form.written(body).over(before.map(|d| &d.spec))?,
            managed: true,
        };
        if test {
            return answer(200, registry.probe_for(current.clone(), def).await?);
        }
        registry
            .write(current.clone(), name, Some(def.spec.clone()))
            .await?;
        if *current == SettingOwner::Global {
            // Connect now; the supervisor would wait up to its next tick.
            let registry = registry.clone();
            let start = def.clone();
            g.ports().spawner.spawn(Box::pin(async move {
                if registry.enabled(&[SettingOwner::Global], &start) {
                    registry.start(SettingOwner::Global, start).await;
                }
            }));
        }
        if scope.kind == SettingScope::Session {
            // Load ancestor toggles before opening this session's own transport.
            registry.effective(&scope.owners).await?;
            registry
                .reconcile_session(&scope.owners, current, &def)
                .await;
        }
        answer(200, scope.row(registry, current, &def).await?)
    })
}

fn lifecycle<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        global_only(r, &r.body_json().await?)?;
        let name = name(&path_id(p, Param::Name))?;
        let registry = &g.services().mcp;
        let owner = SettingOwner::Global;
        let def = registry
            .own(&owner)
            .await?
            .remove(&name)
            .ok_or_else(mcp::unknown)?;
        let kill = r.path.ends_with("/kill");
        registry.disconnect(owner.clone(), name, kill).await;
        if !kill {
            registry.start(owner.clone(), def.clone()).await;
        }
        let owners = std::slice::from_ref(&owner);
        let row = public_row(registry, owners, &owner, &def).await?;
        answer(200, row)
    })
}

/// The last segment of the authentication path that the request names.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum AuthOp {
    Start,
    Complete,
    Poll,
    Cancel,
    Logout,
}

impl AuthOp {
    /// The router admits only the five paths above.
    fn read(path: &str) -> Self {
        match path.rsplit('/').next() {
            Some("start") => Self::Start,
            Some("poll") => Self::Poll,
            Some("cancel") => Self::Cancel,
            Some("logout") => Self::Logout,
            _ => Self::Complete,
        }
    }
}

fn authentication<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let body = r.body_json().await?;
        let form = Option::<AuthBody>::deserialize(&body);
        let form = form.ok().flatten().unwrap_or_default();
        let registry = &g.services().mcp;
        let op = AuthOp::read(&r.path);
        if matches!(op, AuthOp::Start | AuthOp::Logout) {
            let s = Scope::read(g, r, &body).await?;
            let name = name(&path_id(p, Param::Name))?;
            let def = registry.effective(&s.owners).await?.remove(&name);
            if op == AuthOp::Logout {
                let owner = if let Some((owner, _)) = def {
                    owner
                } else {
                    let owner = s.current();
                    let tokens = registry
                        .scoped_token_status(owner, name.clone(), None)
                        .await?;
                    if !tokens.is_authorized && !tokens.has_refresh_token {
                        return Err(mcp::unknown());
                    }
                    owner.clone()
                };
                return answer(200, registry.forget_for(owner, name).await?);
            }
            let (owner, def) = def
                .filter(|(_, d)| registry.enabled(&s.owners, d))
                .ok_or_else(|| {
                    mcp::fault(404, "mcp/not-found", "Unknown or disabled MCP server")
                })?;
            if def.spec.remote().is_none() {
                return Err(mcp::fault(
                    400,
                    "mcp/invalid-server",
                    format!("MCP server '{name}' is a stdio server; OAuth applies to HTTP servers"),
                ));
            }
            let mode = form.callback_mode()?;
            return answer(200, registry.begin_oauth(owner, def, mode).await?);
        }
        global_only(r, &body)?;
        let id = form.flow_id.as_deref().map(str::trim);
        let id = id.filter(|s| !s.is_empty());
        let action = match op {
            AuthOp::Poll => Action::Poll,
            AuthOp::Cancel => Action::Cancel,
            // A start and a logout returned above.
            AuthOp::Start | AuthOp::Logout | AuthOp::Complete => {
                let msg = "flow_id and input (redirect URL or code) are required";
                let input = form.answer().ok_or_else(|| invalid(msg))?;
                if id.is_none() {
                    return Err(invalid(msg));
                }
                Action::Complete(input.into())
            }
        };
        let id = id.ok_or_else(|| invalid("flow_id is required"))?;
        answer(200, registry.oauth_flow(id.into(), action).await?)
    })
}

/// The answer to a request of a hosted app: the raw result, or a JSON-RPC error.
#[derive(Serialize)]
#[serde(rename_all = "lowercase")]
enum AppReply {
    Result(Value),
    Error(RpcFault),
}

#[derive(Serialize)]
struct RpcFault {
    code: i64,
    message: String,
}

fn app<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let form = Option::<AppBody>::deserialize(r.body_json().await?);
        let form = form.ok().flatten().unwrap_or_default();
        let missing = || {
            mcp::fault(
                400,
                "mcp-app/invalid-request",
                "server and method are required",
            )
        };
        let server = Some(form.server).filter(|s| !s.trim().is_empty());
        let server = server.ok_or_else(missing)?;
        let method = form.method.ok_or_else(missing)?;
        let result = async {
            mcp::require_method(&method, true)?;
            let sid = path_id(p, Param::Sid);
            let scope = settings::target(g, SettingScope::Session, Some(&sid)).await?;
            owner_only(&scope)?;
            g.services()
                .mcp
                .call(
                    &scope.owners(),
                    &server,
                    &method,
                    Value::Object(form.params),
                    true,
                )
                .await
        }
        .await;
        let reply = match result {
            Ok(result) => AppReply::Result(result),
            Err(e) => AppReply::Error(RpcFault {
                code: e.rpc_code().unwrap_or(-32_000),
                message: e.message().into(),
            }),
        };
        answer(200, reply)
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn an_authentication_path_names_its_operation() {
        for (path, op) in [
            ("start", AuthOp::Start),
            ("complete", AuthOp::Complete),
            ("poll", AuthOp::Poll),
            ("cancel", AuthOp::Cancel),
            ("logout", AuthOp::Logout),
        ] {
            let path = format!("/v1/mcp/servers/name/auth/{path}");
            assert_eq!(AuthOp::read(&path), op, "{path}");
        }
    }
}
