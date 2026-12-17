//! Session extension catalogs and callbacks owned by SDK leases.

use super::{
    Area,
    common::{not_found, path_id},
    sessions, settings,
};
use crate::{
    ApiError, Gateway, Method, Params, Request, Response,
    extensions::{Channel, Keybinding, client},
    services::ApiFuture,
    store::SessionFacts,
};
use serde_json::{Value, json};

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

fn ok(v: Value) -> Response {
    Response::json(200, &v)
}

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
        let mut rows = Vec::new();
        for app in apps {
            let view = g.views().launched_app(sid, &app);
            rows.push(
                json!({"extension": app.extension, "key": app.key, "title": app.title,
                "icon": app.icon, "view_id": view.map(|(id, _)| id)}),
            );
        }
        Ok(ok(json!({"apps": rows})))
    })
}

fn launch_app<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let facts = session(g, p).await?;
        let sid = &facts.session.id;
        let body = r.body_json().await?;
        let extension = body.get("extension").and_then(Value::as_str);
        let key = body.get("key").and_then(Value::as_str);
        let app = launchers(g, &facts)
            .await?
            .into_iter()
            .find(|app| Some(app.extension.as_str()) == extension && Some(app.key.as_str()) == key)
            .ok_or_else(|| not_found("app", key.unwrap_or_default()))?;
        g.views().restore_session_apps(g, sid).await?;
        let old = g.views().launched_app(sid, &app);
        if let Some((id, true)) = &old {
            return Ok(ok(json!({"view_id": id})));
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
            return Ok(ok(json!({"view_id": id})));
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
        let facts = session(g, p.clone()).await?;
        let sid = &facts.session.id;
        let registry = &g.services().client_extensions;
        let host = &g.services().extensions;
        match r.method.as_str() {
            "GET" => return registry.pending(sid, owner).map(ok),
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
                for (extension, text) in warnings {
                    g.extension_notice(
                        &extension,
                        Some(sid),
                        json!({"text": text, "level": "warn", "title": "Extension parameter name"}),
                    )
                    .await?;
                }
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
        Ok(ok(json!({})))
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

fn keybindings<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let facts = session(g, p).await?;
        let host = &g.services().extensions;
        let b = r.body_json().await?;
        let invalid = || ApiError::new(400, "invalid-request", "Supply a valid keybinding run");
        if b.as_object().is_none_or(|m| {
            m.keys()
                .any(|k| !matches!(k.as_str(), "extension" | "key" | "group"))
        }) {
            return Err(invalid());
        }
        let extension = b["extension"]
            .as_str()
            .filter(|s| !s.is_empty())
            .ok_or_else(invalid)?;
        let key = b["key"]
            .as_str()
            .filter(|s| {
                s.len() == 1
                    && s.as_bytes()
                        .first()
                        .is_some_and(|c| (b'!'..=b'~').contains(c))
            })
            .ok_or_else(invalid)?;
        let group = match b.get("group") {
            None => "Extensions",
            Some(v) => v
                .as_str()
                .filter(|s| (1..=24).contains(&s.chars().count()))
                .ok_or_else(invalid)?,
        };
        let binding = Keybinding {
            extension: extension.into(),
            group: group.into(),
            key: key.into(),
        };
        host.keybinding(&facts, &binding)
            .await?
            .map(ok)
            .ok_or_else(|| {
                ApiError::new(404, "keybinding-not-found", "no such run key binding")
                    .extra("extension", extension)
                    .extra("key", key)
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
        let scope = b["scope"].as_str().ok_or_else(invalid)?;
        let valid_target = if scope == "global" {
            b.get("target_id").is_none()
        } else {
            b["target_id"].as_str().is_some_and(|id| !id.is_empty())
        };
        if !matches!(scope, "global" | "project" | "group" | "session") || !valid_target {
            return Err(invalid());
        }
        let t = settings::request_target(g, r, &b).await?;
        let target = if t.scope == "session" {
            crate::extensions::ReloadTarget::Session(t.id.ok_or_else(invalid)?)
        } else {
            crate::extensions::ReloadTarget::Catalog(t.root)
        };
        let (id, loaded) = crate::extensions::reload(g, target).await?;
        Ok(ok(
            json!({"loaded":loaded.loaded,"failed":loaded.failed,"scopes":loaded.scopes,"reload_id":id}),
        ))
    })
}
