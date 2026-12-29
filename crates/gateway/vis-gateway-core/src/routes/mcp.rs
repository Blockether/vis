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
    views::nonblank,
};
use serde::Serialize;
use serde_json::Value;
use vis_contract::{
    mcp::{
        McpAppRpc, McpAuthComplete, McpAuthFlowRequest, McpAuthStart, McpCallbackMode, McpDeleted,
        McpScope, McpServerEnabled, McpServerRow, McpServerWrite,
    },
    settings::SettingScope,
};

pub(super) const ROUTES: Area = &[
    (Method::Get, "/v1/mcp/servers", inventory),
    (Method::Post, "/v1/mcp/servers", save),
    (Method::Delete, "/v1/mcp/servers/:name", forget),
    (Method::Post, "/v1/mcp/servers/actions/test", test),
    (Method::Post, "/v1/mcp/servers/:name/actions/enable", enable),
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
    (Method::Post, "/v1/mcp/servers/:name/auth/start", sign_in),
    (
        Method::Post,
        "/v1/mcp/servers/:name/auth/complete",
        complete,
    ),
    (Method::Post, "/v1/mcp/servers/:name/auth/poll", poll),
    (Method::Post, "/v1/mcp/servers/:name/auth/cancel", cancel),
    (Method::Post, "/v1/mcp/servers/:name/auth/logout", sign_out),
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

/// Where a body or a query points to.
#[derive(Clone, Copy, Default)]
struct Place<'a> {
    scope: Option<SettingScope>,
    target_id: Option<&'a str>,
}

macro_rules! place {
    ($body:expr) => {
        Place {
            scope: $body.scope,
            target_id: $body.target_id.as_deref(),
        }
    };
}

fn global_only(request: &Request, place: Place<'_>) -> Result<(), ApiError> {
    let is_global = match place.scope {
        Some(scope) => scope == SettingScope::Global,
        None => request
            .query_str(QueryKey::Scope)
            .is_none_or(|scope| scope == SettingScope::Global.wire()),
    };
    let target = place.target_id.is_some() || request.query_str(QueryKey::TargetId).is_some();
    if !is_global || target {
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
    async fn read(g: &Gateway, r: &Request, place: Place<'_>) -> Result<Self, ApiError> {
        let target = settings::request_target(g, r, place.scope, place.target_id).await?;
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
        let s = Scope::read(g, r, Place::default()).await?;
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

/// The gateway owner writes the global servers. One of a hand-written file is not ours to change.
fn check_managed(scope: &Scope, name: &str, own: Option<&Definition>) -> Result<(), ApiError> {
    if scope.kind == SettingScope::Global && own.is_some_and(|def| !def.managed) {
        return Err(mcp::fault(
            409,
            "mcp/not-managed",
            format!(
                "MCP server '{name}' is declared in a hand-written config file, not in this gateway's state; edit it there."
            ),
        ));
    }
    Ok(())
}

fn forget<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let scope = Scope::read(g, r, Place::default()).await?;
        let name = name(&path_id(p, Param::Name))?;
        let registry = &g.services().mcp;
        let own = registry.own(scope.current()).await?.remove(&name);
        check_managed(&scope, &name, own.as_ref())?;
        if scope.kind == SettingScope::Global && own.is_none() {
            let message = "Unknown MCP server in gateway state";
            return Err(mcp::fault(404, "mcp/not-found", message));
        }
        let current = scope.current().clone();
        registry.write(current, name.clone(), None).await?;
        let is_deleted = true;
        answer(200, McpDeleted { name, is_deleted })
    })
}

fn enable<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let body: McpServerEnabled = r.body().await?;
        let enabled = body.enabled;
        let scope = Scope::read(g, r, place!(body)).await?;
        let name = name(&path_id(p, Param::Name))?;
        let registry = &g.services().mcp;
        let current = scope.current();
        if scope.kind != SettingScope::Global {
            let mut servers = registry.effective(&scope.owners).await?;
            let (owner, def) = servers.remove(&name).ok_or_else(|| {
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
        let own = registry.own(current).await?.remove(&name);
        check_managed(&scope, &name, own.as_ref())?;
        let mut def = own.ok_or_else(mcp::unknown)?;
        def.spec.enabled = Some(enabled);
        registry
            .write(current.clone(), name, Some(def.spec.clone()))
            .await?;
        answer(200, scope.row(registry, current, &def).await?)
    })
}

/// The definition that a body gives, over the saved one with the same name.
async fn written(
    registry: &Registry,
    scope: &Scope,
    body: McpServerWrite,
    is_test: bool,
) -> Result<Definition, ApiError> {
    let name = name(&body.name)?;
    let own = registry.own(scope.current()).await?.remove(&name);
    if !is_test {
        check_managed(scope, &name, own.as_ref())?;
    }
    let is_global = scope.kind == SettingScope::Global;
    let before = own.as_ref().filter(|def| !is_global || def.managed);
    let spec = Written {
        server: body.server,
        keep_env: body.keep_env,
        keep_headers: body.keep_headers,
    };
    Ok(Definition {
        name,
        spec: spec.over(before.map(|def| &def.spec))?,
        managed: true,
    })
}

fn test<'a>(g: &'a Gateway, r: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let body: McpServerWrite = r.body().await?;
        let scope = Scope::read(g, r, place!(body)).await?;
        let registry = &g.services().mcp;
        let def = written(registry, &scope, body, true).await?;
        answer(200, registry.probe_for(scope.current().clone(), def).await?)
    })
}

fn save<'a>(g: &'a Gateway, r: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let body: McpServerWrite = r.body().await?;
        let scope = Scope::read(g, r, place!(body)).await?;
        let registry = &g.services().mcp;
        let def = written(registry, &scope, body, false).await?;
        let current = scope.current();
        registry
            .write(current.clone(), def.name.clone(), Some(def.spec.clone()))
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
        global_only(r, Place::default())?;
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

fn sign_in<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let body: McpAuthStart = r.body().await?;
        let scope = Scope::read(g, r, place!(body)).await?;
        let name = name(&path_id(p, Param::Name))?;
        let registry = &g.services().mcp;
        let def = registry.effective(&scope.owners).await?.remove(&name);
        let (owner, def) = def
            .filter(|(_, def)| registry.enabled(&scope.owners, def))
            .ok_or_else(|| mcp::fault(404, "mcp/not-found", "Unknown or disabled MCP server"))?;
        if def.spec.remote().is_none() {
            return Err(mcp::fault(
                400,
                "mcp/invalid-server",
                format!("MCP server '{name}' is a stdio server; OAuth applies to HTTP servers"),
            ));
        }
        let mode = body.callback_mode.unwrap_or(McpCallbackMode::Loopback);
        answer(200, registry.begin_oauth(owner, def, mode).await?)
    })
}

fn sign_out<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let body: McpScope = r.body().await?;
        let scope = Scope::read(g, r, place!(body)).await?;
        let name = name(&path_id(p, Param::Name))?;
        let registry = &g.services().mcp;
        let owner = match registry.effective(&scope.owners).await?.remove(&name) {
            Some((owner, _)) => owner,
            None => {
                let owner = scope.current();
                let tokens = registry
                    .scoped_token_status(owner, name.clone(), None)
                    .await?;
                if !tokens.is_authorized && !tokens.has_refresh_token {
                    return Err(mcp::unknown());
                }
                owner.clone()
            }
        };
        answer(200, registry.forget_for(owner, name).await?)
    })
}

/// Go on with a sign-in that a client started.
async fn flow(g: &Gateway, id: &str, action: Action) -> Result<Response, ApiError> {
    let id = nonblank(id).ok_or_else(|| invalid("flow_id is required"))?;
    answer(200, g.services().mcp.oauth_flow(id.into(), action).await?)
}

fn poll<'a>(g: &'a Gateway, r: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let body: McpAuthFlowRequest = r.body().await?;
        global_only(r, place!(body))?;
        flow(g, &body.flow_id, Action::Poll).await
    })
}

fn cancel<'a>(g: &'a Gateway, r: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let body: McpAuthFlowRequest = r.body().await?;
        global_only(r, place!(body))?;
        flow(g, &body.flow_id, Action::Cancel).await
    })
}

fn complete<'a>(g: &'a Gateway, r: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let body: McpAuthComplete = r.body().await?;
        global_only(r, place!(body))?;
        // The redirect URL or the code that a person gives: the first that is there.
        let input = body.input.or(body.redirect_url).or(body.code);
        let input = input
            .filter(|text| !text.trim().is_empty())
            .ok_or_else(|| invalid("flow_id and input (redirect URL or code) are required"))?;
        flow(g, &body.flow_id, Action::Complete(input)).await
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
        let McpAppRpc {
            server,
            method,
            params,
        } = r.body().await?;
        let result = async {
            let sid = path_id(p, Param::Sid);
            let scope = settings::target(g, SettingScope::Session, Some(&sid)).await?;
            owner_only(&scope)?;
            g.services()
                .mcp
                .call(
                    &scope.owners(),
                    &server,
                    method.wire(),
                    Value::Object(params.unwrap_or_default()),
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
