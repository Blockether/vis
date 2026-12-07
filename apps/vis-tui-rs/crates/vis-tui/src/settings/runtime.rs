//! I/O for settings effects. The App runs this outside the reducer and paint loop.

use super::{Editor, Effect, SettingsMsg, Target, config, extensions, provider};
use serde_json::Value;
use std::path::Path;
use std::time::{SystemTime, UNIX_EPOCH};
use vis_tui_wire::{
    Client, Error,
    settings::{ProviderRead, Scope, SettingWrite},
};

pub enum Reply {
    Inventory(Box<SettingsMsg>),
    ExtensionsReloaded {
        inventory: Box<SettingsMsg>,
        report: extensions::Report,
    },
    PreferenceSaved {
        theme: Option<String>,
    },
    Editor(Box<Editor>),
    Close,
}

/// Save the local preference or apply the gateway-owned option, then reload its catalog.
/// `session` is the context captured at dispatch, not the current tab at reply time.
pub async fn run(
    client: &Client,
    home: &Path,
    session: Option<String>,
    effect: Effect,
) -> Result<Reply, Error> {
    match effect {
        Effect::ReadInventory { target, session } => Ok(load(client, target, session).await),
        Effect::ReloadExtensions { target, session } => {
            let result = client.reload_extensions(scope(&target)).await?;
            let global = target.scope() == "global";
            let inventory = load_inventory(client, target, session).await;
            let (error, project) = match &inventory {
                SettingsMsg::Loaded { catalog, .. } => (None, catalog.get("project_extensions")),
                SettingsMsg::InventoryFailed { message, .. } => (Some(message.as_str()), None),
                _ => (None, None),
            };
            let report = extensions::report(&result, global, error, project);
            Ok(Reply::ExtensionsReloaded {
                inventory: Box::new(inventory),
                report,
            })
        }
        Effect::SavePreference { key, value } => {
            let theme = (key == "theme_name")
                .then(|| value.as_str().map(str::to_owned))
                .flatten();
            let home = home.to_path_buf();
            tokio::task::spawn_blocking(move || {
                config::update(&home, |prefs| {
                    prefs.insert(key, value);
                })
            })
            .await
            .map_err(|_| Error::Http("Cannot save TUI preferences.".into()))?
            .map_err(|_| Error::Http("Cannot save TUI preferences.".into()))?;
            Ok(Reply::PreferenceSaved { theme })
        }
        Effect::ChangeSetting {
            target,
            id,
            action,
            value,
            expected,
            secret,
        } => {
            if let Some(expected) = expected {
                let current = client.setting(scope(&target), &id).await?;
                if current["value"] != expected {
                    return Ok(Reply::Editor(Box::new(Editor::Message {
                        title:"Setting not saved".into(),
                        body:"Another client changed this setting. Open it again to see the new value.".into(),
                    })));
                }
            }
            let change = match (action, value.as_ref()) {
                ("toggle", _) => SettingWrite::Toggle,
                ("value", Some(value)) => SettingWrite::Value(value),
                ("inherit", _) => SettingWrite::Inherit,
                _ => return Err(Error::Http("Unknown setting action.".into())),
            };
            if let Err(error) = client.change_setting(scope(&target), &id, change).await {
                // A faulty gateway can echo a rejected submission. Do not retain it.
                return Err(if secret {
                    Error::Http("The gateway did not save the secret.".into())
                } else {
                    error
                });
            }
            Ok(load(client, target, session).await)
        }
        Effect::OpenEditor(editor) => match *editor {
            Editor::Provider { row } => {
                let read = |kind| client.provider_info(&row.id, session.as_deref(), kind);
                let (status, limits) =
                    tokio::join!(read(ProviderRead::Status), read(ProviderRead::Limits));
                let now = SystemTime::now()
                    .duration_since(UNIX_EPOCH)
                    .map_or(0, |d| d.as_millis() as u64);
                let lines = provider::report(
                    &row.data,
                    status.map_err(|e| e.to_string()),
                    limits.map_err(|e| e.to_string()),
                    now,
                );
                Ok(Reply::Editor(Box::new(Editor::Message {
                    title: row.label,
                    body: lines.join("\n"),
                })))
            }
            editor => Ok(Reply::Editor(Box::new(editor))),
        },
        Effect::Close => Ok(Reply::Close),
    }
}

pub fn scope(target: &Target) -> Scope<'_> {
    let name = target.scope();
    Scope {
        name,
        target_id: (name != "global" && !target.id.is_empty()).then_some(target.id.as_str()),
    }
}

async fn load(client: &Client, target: Target, session: Option<String>) -> Reply {
    Reply::Inventory(Box::new(load_inventory(client, target, session).await))
}

async fn load_inventory(client: &Client, target: Target, session: Option<String>) -> SettingsMsg {
    let scope = scope(&target);
    let machine = target.scope() == "global";
    let (catalog, mcp, router, (agent, thinking)) = tokio::join!(
        client.settings(scope, session.as_deref()),
        client.mcp_servers(scope),
        async {
            if machine {
                Some(client.settings_router(session.as_deref(), false).await)
            } else {
                None
            }
        },
        async {
            if machine {
                let agent = client.setting(scope, "agent_name").await.ok();
                let thinking = client
                    .setting(scope, "simplified_thinking_modes")
                    .await
                    .ok();
                (agent, thinking)
            } else {
                (None, None)
            }
        },
    );
    match catalog {
        Ok(mut catalog) => {
            if let Some(groups) = catalog.get_mut("groups") {
                *groups = super::catalog::sanitize_catalog(groups.take());
            }
            if let Some(thinking) = thinking.filter(|row| row["type"] == "boolean") {
                catalog["simplified_thinking_modes"] = thinking;
            }
            SettingsMsg::Loaded {
                target,
                session,
                catalog,
                agent,
                mcp: mcp.map_err(|e| e.to_string()),
                router: router.map(|result| result.map_err(|e| e.to_string())),
            }
        }
        Err(error) => SettingsMsg::InventoryFailed {
            target,
            session,
            message: error.to_string(),
        },
    }
}

pub(crate) fn session_scope(id: &str) -> Scope<'_> {
    Scope {
        name: "session",
        target_id: Some(id),
    }
}

/// Get the current pin and the configured fleet for the owning session pane.
pub async fn session_model_entries(client: &Client, session: &str) -> Vec<provider::ModelEntry> {
    let (fleet, answer) = tokio::join!(
        client.settings_router(Some(session), false),
        client.session_model(session),
    );
    provider::session_model_entries(&fleet.unwrap_or_default(), &answer.unwrap_or_default())
}

/// Call only after explicit confirmation. Unknown replies leave the attempt on disk for reuse.
pub async fn consume_reset(
    client: &Client,
    home: &Path,
    id: &str,
    account: &str,
) -> Result<Value, Error> {
    // One in-flight consumption at a time in this process. The gateway also checks the attempt ID.
    static RESET: tokio::sync::Mutex<()> = tokio::sync::Mutex::const_new(());
    let _guard = RESET.lock().await;
    let gateway = client.target().base_url();
    let attempt = provider::reset_attempt(home, gateway, id, account).map_err(|_| {
        Error::Http("The reset attempt could not be saved. No request was sent.".into())
    })?;
    let result = client.provider_reset(id, account, &attempt).await?;
    if provider::reset_title(&result).is_none() {
        return Err(Error::Http(
            "Reset not confirmed. Reopen Reset limits to retry the same request.".into(),
        ));
    }
    provider::finish_reset(home, gateway, id, account, &attempt).map_err(|_| {
        Error::Http("The gateway answered but Vis could not clear the saved attempt.".into())
    })?;
    Ok(result)
}
