//! Session extension catalogs and callbacks owned by SDK leases.

use super::{
    Area,
    common::{Empty, answer, not_found, path_id},
    sessions, settings,
};
use crate::{
    ApiError, Gateway, Header, Method, Param, Params, QueryKey, Request, Response,
    extensions::client, rules::Shape, services::ApiFuture, store::SessionFacts,
};
use vis_contract::{
    extensions::{AppLaunch, ExtensionReload, KeybindingRun, SlashChannel},
    sessions::{AppLaunched, AppLauncher, AppLaunchers},
    settings::{SettingScope, SettingsTarget},
};

pub(super) const ROUTES: Area = &[
    (
        Method::Post,
        "/v1/sessions/:sid/browser/tools",
        browser_tool,
    ),
    (Method::Post, "/v1/plugins/reload", reload),
    (
        Method::Get,
        "/v1/sessions/:sid/views/launchers",
        app_launchers,
    ),
    (
        Method::Post,
        "/v1/sessions/:sid/views/launchers",
        launch_app,
    ),
    (Method::Get, "/v1/sessions/:sid/client-calls", client_api),
    (
        Method::Post,
        "/v1/sessions/:sid/client-calls/:call_id/activity",
        client_api,
    ),
    (
        Method::Post,
        "/v1/sessions/:sid/client-calls/:call_id/result",
        client_api,
    ),
    (
        Method::Delete,
        "/v1/sessions/:sid/client-plugins",
        client_api,
    ),
    (Method::Put, "/v1/sessions/:sid/client-plugins", client_api),
    (
        Method::Post,
        "/v1/sessions/:sid/keybindings/run",
        keybindings,
    ),
];

async fn session(g: &Gateway, p: Params<'_>) -> Result<SessionFacts, ApiError> {
    let raw = path_id(p, Param::Sid);
    sessions::lookup(g, &raw)
        .await?
        .ok_or_else(|| not_found("session", &raw))
}

async fn launchers(
    g: &Gateway,
    facts: &SessionFacts,
) -> Result<Vec<crate::views::AppLauncher>, ApiError> {
    let role = if g
        .services()
        .store
        .agent_get(facts.session.id.clone())
        .await?
        .is_some()
    {
        "subagent"
    } else {
        "leader"
    };
    g.services().views.launchers(facts, role).await
}

fn app_launchers<'a>(g: &'a Gateway, _: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let facts = session(g, p).await?;
        let sid = &facts.session.id;
        let apps = launchers(g, &facts).await?;
        if !apps.is_empty() {
            g.views().restore_session_apps(g, sid).await?;
        }
        let row = |app| {
            let view = g.views().launched_app(sid, &app);
            AppLauncher {
                view_id: view.map(|(id, _)| id),
                extension: app.extension,
                key: app.key,
                title: app.title,
                icon: app.icon,
            }
        };
        let apps = apps.into_iter().map(row).collect();
        answer(200, AppLaunchers { apps })
    })
}

fn launch_app<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let facts = session(g, p).await?;
        let sid = &facts.session.id;
        let AppLaunch { extension, key } = r.body().await?;
        let app = launchers(g, &facts)
            .await?
            .into_iter()
            .find(|app| app.extension == extension && app.key == key)
            .ok_or_else(|| not_found("app", &key))?;
        g.views().restore_session_apps(g, sid).await?;
        let old = g.views().launched_app(sid, &app);
        if let Some((id, true)) = &old {
            return answer(
                200,
                AppLaunched {
                    view_id: id.clone(),
                },
            );
        }
        let call = crate::views::ViewReload {
            session: Some(sid.clone()),
            extension: app.extension.clone(),
            hook: format!("apps/{}", app.key),
            key: app.key.clone(),
            view_id: old.map_or_else(String::new, |(id, _)| id),
        };
        if g.services().views.reconnect(call).await?
            && let Some((id, true)) = g.views().launched_app(sid, &app)
        {
            return answer(200, AppLaunched { view_id: id });
        }
        Err(ApiError::new(
            409,
            "app-unavailable",
            "The extension did not open the app.",
        ))
    })
}

fn lease<'a>(g: &Gateway, r: &'a Request) -> Result<&'a str, ApiError> {
    if g.has_named_lease(r)
        && let Some(id) = r.headers.get(Header::ClientId)
    {
        Ok(id)
    } else {
        Err(client::owner_error("A live client lease is required"))
    }
}

fn client_api<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let owner = lease(g, r)?;
        let facts = session(g, p).await?;
        let sid = &facts.session.id;
        let registry = &g.services().client_extensions;
        let host = &g.services().extensions;
        match r.method.as_str() {
            "GET" => return answer(200, registry.pending(sid, owner)?),
            "DELETE" => registry.detach_owned(sid, owner)?,
            "PUT" => {
                let ensure_idle = || {
                    lease(g, r)?;
                    if g.services().events.working(sid) {
                        Err(client::public(
                            409,
                            "client_extension_busy",
                            "Cannot register extensions while the session is busy",
                        ))
                    } else {
                        Ok(())
                    }
                };
                ensure_idle()?;
                let names = host.names(&facts).await?;
                let body = r.body_json().await?;
                ensure_idle()?;
                let warnings = registry.register(sid.clone(), owner.into(), body, &names)?;
                super::sessions::warn_names(g, sid, warnings).await?;
            }
            _ => {
                let id = path_id(p, Param::CallId);
                if r.path.ends_with("/result") {
                    let bytes = r.body_bytes().await?;
                    if bytes.len() > client::RESULT_LIMIT {
                        return Err(ApiError::new(
                            413,
                            "client_call_result_limit",
                            format!("Application result exceeds {} bytes", client::RESULT_LIMIT),
                        ));
                    }
                    let body = r.checked(Shape::ClientCallResult).await?;
                    lease(g, r)?;
                    registry.result(sid, owner, &id, body)?;
                } else {
                    let body = r.checked(Shape::ActivityPresentation).await?;
                    lease(g, r)?;
                    registry.activity(sid, owner, &id, body)?;
                }
            }
        }
        answer(200, Empty {})
    })
}

pub(super) fn slash_channel(r: &Request) -> Result<SlashChannel, ApiError> {
    let channel = r.query_word(QueryKey::Channel)?;
    Ok(channel.unwrap_or(SlashChannel::Web))
}

fn keybindings<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let facts = session(g, p).await?;
        let host = &g.services().extensions;
        let binding: KeybindingRun = r.body().await?;
        if !crate::extensions::is_run_key(&binding) {
            let message = "Supply a valid keybinding run";
            return Err(ApiError::new(400, "invalid-request", message));
        }
        host.keybinding(&facts, &binding)
            .await?
            .map(|result| Response::json(200, &result))
            .ok_or_else(|| {
                ApiError::new(404, "keybinding-not-found", "no such run key binding")
                    .detail(|error| error.extension = Some(binding.extension.as_str().into()))
                    .detail(|error| error.key = Some(binding.key.as_str().into()))
            })
    })
}

fn reload<'a>(g: &'a Gateway, r: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let SettingsTarget { scope, target_id } = r.body().await?;
        let invalid = || ApiError::new(400, "invalid-setting", "Supply a valid settings target");
        let target_id = target_id.as_deref();
        let is_valid = match scope {
            SettingScope::Global => target_id.is_none(),
            SettingScope::Project | SettingScope::Session => {
                target_id.is_some_and(|id| !id.is_empty())
            }
            SettingScope::Group => false,
        };
        if !is_valid {
            return Err(invalid());
        }
        let t = settings::request_target(g, r, Some(scope), target_id).await?;
        let target = if t.scope == SettingScope::Session {
            crate::extensions::ReloadTarget::Session(t.id.ok_or_else(invalid)?)
        } else {
            crate::extensions::ReloadTarget::Catalog(t.root)
        };
        let (reload_id, report) = crate::extensions::reload(g, target).await?;
        answer(
            200,
            ExtensionReload {
                loaded: report.loaded,
                reload_id,
                failed: report.failed,
                scopes: report.scopes,
            },
        )
    })
}

/// Only these arguments reach the browser. The route handles the method and engine.
#[derive(serde::Serialize)]
struct BrowserArguments {
    #[serde(skip_serializing_if = "Option::is_none")]
    tab: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    profile: Option<String>,
}

fn browser_tool<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    use vis_contract::extensions::{
        BrowserCommand, BrowserEngine, BrowserMethod, ClientCall, ClientCallResult,
        ClientCallResultSuccess,
    };
    Box::pin(async move {
        let facts = session(g, p).await?;
        let sid = &facts.session.id;
        let registry = &g.services().client_extensions;
        if r.member().is_some() || r.agent_session().is_some() || facts.session.owner_id.is_some() {
            return Err(client::public(
                403,
                "browser_owner",
                "Only the gateway owner can manage a local browser.",
            ));
        }
        let BrowserCommand {
            method,
            engine,
            tab,
            profile,
        } = r.checked(Shape::BrowserCommand).await?;
        let unexpected =
            || client::public(400, "browser_arguments", "Unexpected browser arguments.");
        if method != BrowserMethod::Start && engine.is_some() {
            return Err(unexpected());
        }
        if matches!(method, BrowserMethod::Start | BrowserMethod::Stop) {
            if tab.is_some() || profile.is_some() {
                return Err(unexpected());
            }
            let host = &g.services().extensions;
            let names = host.names(&facts).await?;
            if g.services().events.working(sid) {
                return Err(client::public(
                    409,
                    "client_extension_busy",
                    "Browser binding cannot change during a turn.",
                ));
            }
            if method == BrowserMethod::Start {
                let browser = host.browser(sid, engine.unwrap_or(BrowserEngine::Webkit))?;
                registry.start_browser(sid, browser, &names)?;
            } else {
                registry.stop_browser(sid).await?;
            }
            return answer(
                200,
                ClientCallResult::Success(ClientCallResultSuccess::new(None)),
            );
        }
        let browser = registry
            .binding(sid)
            .and_then(|b| registry.browser(&b))
            .ok_or_else(|| {
                client::public(
                    409,
                    "browser_inactive",
                    "Start this session's background browser first.",
                )
            })?;
        let call =
            ClientCall {
                name: format!("browser.{}", method.wire()),
                kwargs: vis_contract::open::fields_of(BrowserArguments { tab, profile }),
                args: Vec::new(),
                id: g.ports().random.uuid().ok_or_else(|| {
                    client::public(500, "internal-error", "Missing browser call ID.")
                })?,
            };
        answer(200, browser.execute(call).await?)
    })
}
