//! Session extension catalogs and callbacks owned by SDK leases.

use super::{
    Area,
    common::{Empty, answer, not_found, path_id},
    sessions, settings,
};
use crate::{
    ApiError, Gateway, Method, Params, Request, Response,
    extensions::{Channel, Keybinding, client},
    services::ApiFuture,
    store::SessionFacts,
    views::{Sent, fields},
};
use serde::Deserialize;
use serde_json::Value;
use vis_contract::{
    extensions::ExtensionReload,
    foreign,
    sessions::{AppLaunched, AppLauncher, AppLaunchers},
    settings::SettingScope,
};

pub(super) const ROUTES: Area = &[
    (Method::Post, "/v1/extensions/reload", reload),
    (
        Method::Get,
        "/v1/sessions/:sid/app-launchers",
        app_launchers,
    ),
    (Method::Post, "/v1/sessions/:sid/app-launchers", launch_app),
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
        "/v1/sessions/:sid/client-extensions",
        client_api,
    ),
    (
        Method::Put,
        "/v1/sessions/:sid/client-extensions",
        client_api,
    ),
    (
        Method::Post,
        "/v1/sessions/:sid/keybindings/run",
        keybindings,
    ),
];

async fn session(g: &Gateway, p: Params<'_>) -> Result<SessionFacts, ApiError> {
    let raw = path_id(p, "sid");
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

/// The app to open.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Launch {
    extension: Sent<String>,
    key: Sent<String>,
}

fn launch_app<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let facts = session(g, p).await?;
        let sid = &facts.session.id;
        let Launch { extension, key } = fields(r.body_json().await?);
        let key = key.into_value();
        let app = launchers(g, &facts)
            .await?
            .into_iter()
            .find(|app| Some(&app.extension) == extension.value() && Some(&app.key) == key.as_ref())
            .ok_or_else(|| not_found("app", key.as_deref().unwrap_or_default()))?;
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
        && let Some(id) = r.headers.get("x-vis-client-id")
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
                let id = path_id(p, "call_id");
                if r.path.ends_with("/result") {
                    let bytes = r.body_bytes().await?;
                    if bytes.len() > client::RESULT_LIMIT {
                        return Err(ApiError::new(
                            413,
                            "client_call_result_limit",
                            format!("Application result exceeds {} bytes", client::RESULT_LIMIT),
                        ));
                    }
                    let body = r.body_json().await?;
                    if let Some(ids) = registry.result_ids(sid, owner, &id, &body)? {
                        let attachments = if ids.is_empty() {
                            vec![]
                        } else {
                            host.attachments(&facts, &ids).await?
                        };
                        lease(g, r)?;
                        registry.result(sid, owner, &id, body, attachments)?;
                    }
                } else {
                    let body = r.body_json().await?;
                    lease(g, r)?;
                    registry.activity(sid, owner, &id, body)?;
                }
            }
        }
        answer(200, Empty {})
    })
}

pub(super) fn slash_channel(r: &Request) -> Result<Channel, ApiError> {
    match r.query_str("channel").as_deref() {
        None | Some("web") => Ok(Channel::Web),
        Some("tui") => Ok(Channel::Tui),
        _ => Err(ApiError::new(
            400,
            "invalid-request",
            "channel must be web or tui",
        )),
    }
}

/// What a reload names. Another scope has no meaning here.
#[derive(Default, Deserialize)]
#[serde(default)]
struct ReloadBody {
    scope: Sent<SettingScope>,
    target_id: Sent<String>,
}

fn keybindings<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let facts = session(g, p).await?;
        let host = &g.services().extensions;
        let binding = Keybinding::deserialize(r.body_json().await?)
            .ok()
            .filter(Keybinding::is_valid)
            .ok_or_else(|| {
                ApiError::new(400, "invalid-request", "Supply a valid keybinding run")
            })?;
        host.keybinding(&facts, &binding)
            .await?
            .map(|result| Response::json(200, &result))
            .ok_or_else(|| {
                ApiError::new(404, "keybinding-not-found", "no such run key binding")
                    .extra("extension", binding.extension.as_str())
                    .extra("key", binding.key.as_str())
            })
    })
}

fn reload<'a>(g: &'a Gateway, r: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let b = r.body_json().await?;
        let invalid = || {
            ApiError::new(400, "invalid-setting", "Supply a valid settings target")
                .extra("id", Value::Null)
                .extra("field_errors", Value::Null)
        };
        let ReloadBody { scope, target_id } = foreign::view(&b);
        let is_valid = match scope.into_value().ok_or_else(invalid)? {
            SettingScope::Global => target_id.is_absent(),
            SettingScope::Project | SettingScope::Session => {
                target_id.value().is_some_and(|id| !id.is_empty())
            }
            SettingScope::Group => false,
        };
        if !is_valid {
            return Err(invalid());
        }
        let t = settings::request_target(g, r, &b).await?;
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
