//! MCP management and scoped application requests.

use super::{Area, common::path_id, settings};
use crate::{
    ApiError, Gateway, Method, Params, Request, Response,
    mcp::{
        self, Definition, Registry,
        oauth::{Action, CallbackMode},
    },
    services::ApiFuture,
    store::SettingOwner,
};
use serde_json::{Value, json};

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

fn ok(row: Value) -> Response {
    Response::json(200, &row)
}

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
    let scope = body["scope"]
        .as_str()
        .map(str::to_owned)
        .or_else(|| request.query_str("scope"));
    let target = !body["target_id"].is_null() || request.query_str("target_id").is_some();
    if scope.is_some_and(|s| s != "global") || target {
        return Err(mcp::fault(
            400,
            "mcp/global-only",
            "Lifecycle and authentication are global-only",
        ));
    }
    Ok(())
}

struct Scope {
    owners: Vec<SettingOwner>,
    id: Option<String>,
    kind: String,
}

impl Scope {
    async fn read(g: &Gateway, r: &Request, body: &Value) -> Result<Self, ApiError> {
        let t = settings::request_target(g, r, body).await?;
        Ok(Self {
            owners: t.owners(),
            id: t.id,
            kind: t.scope,
        })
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
    ) -> Result<Value, ApiError> {
        public_row(registry, &self.owners, owner, def).await
    }
}

async fn public_row(
    registry: &Registry,
    owners: &[SettingOwner],
    owner: &SettingOwner,
    def: &Definition,
) -> Result<Value, ApiError> {
    let mut row = registry.summary(owners, owner, def, settings::owner_scope(owner));
    if row["url"].is_string() {
        row["is_authorized"] = registry
            .scoped_token_status(owner, def.name.clone(), Some(def))
            .await?["is_authorized"]
            .clone();
    }
    Ok(row)
}

fn inventory<'a>(g: &'a Gateway, r: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let s = Scope::read(g, r, &Value::Null).await?;
        let registry = &g.services().mcp;
        let mut rows = Vec::new();
        for (owner, def) in registry.effective(&s.owners).await?.values() {
            rows.push(s.row(registry, owner, def).await?);
        }
        let mut result = json!({"servers":rows});
        if s.kind != "global" {
            result["scope"] = json!(s.kind);
            result["target_id"] = json!(s.id);
        }
        Ok(ok(result))
    })
}

fn manage<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let body = r.body_json().await?;
        let enable = r.path.ends_with("/actions/enable");
        let test = r.path.ends_with("/actions/test") && r.method == "POST";
        let candidate = if enable {
            Some(
                body["enabled"]
                    .as_bool()
                    .ok_or_else(|| invalid("enabled must be a boolean"))?,
            )
        } else {
            None
        };
        let scope = Scope::read(g, r, &body).await?;
        let raw = p
            .get("name")
            .map(|_| path_id(p, "name"))
            .or_else(|| body["name"].as_str().map(str::to_owned));
        let name = name(raw.as_deref().unwrap_or_default())?;
        let registry = &g.services().mcp;
        let current = scope.current();
        let own = registry.own(current).await?.remove(&name);
        let global = scope.kind == "global";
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
            return Ok(ok(json!({"name":name,"is_deleted":true})));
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
                return Ok(ok(scope.row(registry, &owner, &def).await?));
            }
            let mut def = own.ok_or_else(mcp::unknown)?;
            def.spec["enabled"] = json!(enabled);
            registry
                .write(current.clone(), name, Some(def.spec.clone()))
                .await?;
            return Ok(ok(scope.row(registry, current, &def).await?));
        }
        let raw = body.get("server").cloned().unwrap_or_else(|| {
            let mut fields = body.clone();
            if let Some(map) = fields.as_object_mut() {
                map.shift_remove("scope");
                map.shift_remove("target_id");
            }
            fields
        });
        let before = own
            .as_ref()
            .filter(|d| !global || d.managed)
            .map(|d| &d.spec);
        let raw = mcp::keep_values(raw, &body, before)?;
        let spec = mcp::normalize_spec(&raw, before)?;
        let def = Definition {
            name: name.clone(),
            spec,
            managed: true,
        };
        if test {
            return registry.probe_for(current.clone(), def).await.map(ok);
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
        if scope.kind == "session" {
            // Load ancestor toggles before opening this session's own transport.
            registry.effective(&scope.owners).await?;
            registry
                .reconcile_session(&scope.owners, current, &def)
                .await;
        }
        Ok(ok(scope.row(registry, current, &def).await?))
    })
}

fn lifecycle<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        global_only(r, &r.body_json().await?)?;
        let name = name(&path_id(p, "name"))?;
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
        Ok(ok(public_row(
            registry,
            std::slice::from_ref(&owner),
            &owner,
            &def,
        )
        .await?))
    })
}

fn authentication<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let body = r.body_json().await?;
        let registry = &g.services().mcp;
        let op = r.path.rsplit('/').next().unwrap_or_default();
        if op == "start" || op == "logout" {
            let s = Scope::read(g, r, &body).await?;
            let name = name(&path_id(p, "name"))?;
            let def = registry.effective(&s.owners).await?.remove(&name);
            if op == "logout" {
                let owner = if let Some((owner, _)) = def {
                    owner
                } else {
                    let owner = s.current();
                    let tokens = registry
                        .scoped_token_status(owner, name.clone(), None)
                        .await?;
                    if tokens["is_authorized"] != true && tokens["has_refresh_token"] != true {
                        return Err(mcp::unknown());
                    }
                    owner.clone()
                };
                return registry.forget_for(owner, name).await.map(ok);
            }
            let (owner, def) = def
                .filter(|(_, d)| registry.enabled(&s.owners, d))
                .ok_or_else(|| {
                    mcp::fault(404, "mcp/not-found", "Unknown or disabled MCP server")
                })?;
            if !def.spec["url"].is_string() {
                return Err(mcp::fault(
                    400,
                    "mcp/invalid-server",
                    format!("MCP server '{name}' is a stdio server; OAuth applies to HTTP servers"),
                ));
            }
            let mode = match &body["callback_mode"] {
                Value::Null => CallbackMode::Loopback,
                Value::String(mode) if mode == "loopback" => CallbackMode::Loopback,
                Value::String(mode) if mode == "app" => CallbackMode::App,
                _ => {
                    return Err(mcp::fault(
                        400,
                        "mcp/oauth-error",
                        "Unsupported OAuth callback mode",
                    ));
                }
            };
            return registry.begin_oauth(owner, def, mode).await.map(ok);
        }
        global_only(r, &body)?;
        let id = body["flow_id"]
            .as_str()
            .map(str::trim)
            .filter(|s| !s.is_empty());
        let action = match op {
            "poll" => Action::Poll,
            "cancel" => Action::Cancel,
            _ => {
                let input = ["input", "redirect_url", "code"]
                    .iter()
                    .find_map(|k| body.get(*k).filter(|v| !v.is_null() && **v != false));
                let msg = "flow_id and input (redirect URL or code) are required";
                let input = input
                    .and_then(Value::as_str)
                    .filter(|v| !v.trim().is_empty())
                    .ok_or_else(|| invalid(msg))?;
                if id.is_none() {
                    return Err(invalid(msg));
                }
                Action::Complete(input.into())
            }
        };
        registry
            .oauth_flow(
                id.ok_or_else(|| invalid("flow_id is required"))?.into(),
                action,
            )
            .await
            .map(ok)
    })
}

fn app<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let b = r.body_json().await?;
        let missing = || {
            mcp::fault(
                400,
                "mcp-app/invalid-request",
                "server and method are required",
            )
        };
        let server = b["server"]
            .as_str()
            .filter(|s| !s.trim().is_empty())
            .ok_or_else(missing)?;
        let method = b["method"].as_str().ok_or_else(missing)?;
        let answer = async {
            mcp::require_method(method, true)?;
            let scope = Scope::read(
                g,
                r,
                &json!({"scope":"session","target_id":path_id(p,"sid")}),
            )
            .await?;
            let params = b
                .get("params")
                .filter(|p| p.is_object())
                .cloned()
                .unwrap_or_else(|| json!({}));
            g.services()
                .mcp
                .call(&scope.owners, server, method, params, true)
                .await
        }
        .await;
        Ok(ok(match answer {
            Ok(value) => json!({"result":value}),
            Err(e) => {
                json!({"error":{"code":e.envelope()["error"]["rpc_code"].as_i64().unwrap_or(-32000),"message":e.message()}})
            }
        }))
    })
}
