//! I/O for settings effects. The App runs this outside the reducer and paint loop.

use super::{
    AuthOp, Editor, Effect, McpOp, Owner, ProviderOp, SettingsMsg, Target, config, extensions,
    oauth, provider,
};
use serde_json::{Value, json};
use std::path::Path;
use std::time::{SystemTime, UNIX_EPOCH};
use tokio::sync::watch;
use vis_tui_wire::{
    Client, Error,
    settings::{AuthOwner, AuthStep, McpChange, ProviderChange, ProviderRead, Scope, SettingWrite},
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
    /// A provider route changed: reload the list and the model of each session.
    Routed(Box<SettingsMsg>),
    /// A command finished: reload the list, then show the result.
    Done {
        inventory: Box<SettingsMsg>,
        editor: Box<Editor>,
    },
    Close,
}

fn message(title: impl Into<String>, body: impl Into<String>) -> Box<Editor> {
    Box::new(Editor::Message {
        title: title.into(),
        body: body.into(),
    })
}

fn now_ms() -> u64 {
    SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .map_or(0, |d| d.as_millis() as u64)
}

fn auth_owner(owner: &Owner) -> AuthOwner<'_> {
    match owner {
        Owner::Provider(id) => AuthOwner::Provider(id),
        Owner::Account {
            provider, account, ..
        } => AuthOwner::Account(provider, account),
        Owner::Mcp { name, target } => AuthOwner::Mcp(name, scope(target)),
    }
}

fn owner_label(owner: &Owner) -> &str {
    match owner {
        Owner::Provider(id) | Owner::Mcp { name: id, .. } => id,
        Owner::Account { label, .. } => label,
    }
}

/// The text of a gateway answer that is not `ok`.
fn refusal(answer: &Value) -> String {
    answer["message"]
        .as_str()
        .or_else(|| answer["error"]["message"].as_str())
        .filter(|s| !s.trim().is_empty())
        .unwrap_or("Authorization failed.")
        .to_owned()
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
                // The primary account's limits are the provider's; read the others by account.
                let reads = futures::future::join_all(provider::accounts(&row.data).iter().map(
                    |account| async {
                        let id = account["account"].as_str().unwrap_or_default();
                        if account["is_primary"] == true || id.is_empty() {
                            return None;
                        }
                        Some(
                            client
                                .provider_account_limits(&row.id, id)
                                .await
                                .map_err(|e| account_error(&e)),
                        )
                    },
                ))
                .await;
                let now = now_ms();
                let mut lines = provider::report(
                    &row.data,
                    status.map_err(|e| e.to_string()),
                    limits.map_err(|e| e.to_string()),
                    now,
                );
                lines.extend(provider::account_lines(&row.data, &reads, now));
                Ok(Reply::Editor(Box::new(Editor::Message {
                    title: row.label,
                    body: lines.join("\n"),
                })))
            }
            Editor::ModelPriority {
                row,
                priority,
                available: None,
                step,
            } if step != super::models::Step::Mode => {
                let fleet = client
                    .settings_router(session.as_deref(), false)
                    .await
                    .unwrap_or_default();
                Ok(Reply::Editor(Box::new(Editor::ModelPriority {
                    row,
                    priority,
                    available: Some(provider::chat_models(&fleet)),
                    step,
                })))
            }
            editor => Ok(Reply::Editor(Box::new(editor))),
        },
        Effect::Provider { target, id, op } => {
            provider_op(client, home, target, session, &id, op).await
        }
        Effect::Mcp { target, name, op } => {
            let change = match &op {
                McpOp::Start => McpChange::Start,
                McpOp::Kill => McpChange::Kill,
                McpOp::Enable(on) => McpChange::Enable(*on),
                McpOp::Remove => McpChange::Delete,
                McpOp::Edit(write) => McpChange::Edit {
                    server: &write.server,
                    keep_env: &write.keep_env,
                    keep_headers: &write.keep_headers,
                },
            };
            client.change_mcp(scope(&target), &name, change).await?;
            Ok(load(client, target, session).await)
        }
        Effect::Auth { target, owner, op } => auth(client, target, session, owner, op).await,
        Effect::Close => Ok(Reply::Close),
    }
}

async fn provider_op(
    client: &Client,
    home: &Path,
    target: Target,
    session: Option<String>,
    id: &str,
    op: ProviderOp,
) -> Result<Reply, Error> {
    match op {
        ProviderOp::Thinking { setting, value } => {
            let value = value.as_deref().map_or(Value::Null, |v| json!(v));
            let change = ProviderChange::Thinking {
                provider: id,
                setting: &setting,
                value: &value,
            };
            client.change_router(change).await?;
            Ok(Reply::Routed(Box::new(
                load_inventory(client, target, session).await,
            )))
        }
        ProviderOp::Remove => {
            client.provider_remove(id).await?;
            Ok(Reply::Routed(Box::new(
                load_inventory(client, target, session).await,
            )))
        }
        ProviderOp::CheckReset => {
            let report = client
                .provider_info(id, session.as_deref(), ProviderRead::Limits)
                .await?;
            let credits = &report["dynamic"]["reset_credits"];
            let account = credits["account_id"].as_str().unwrap_or_default();
            let gateway = client.target().base_url();
            let pending =
                !account.is_empty() && provider::pending_reset(home, gateway, id, account);
            let available = credits["available_count"].as_u64().unwrap_or(0);
            if account.is_empty() || !(pending || (credits["status"] == "ok" && available > 0)) {
                return Ok(Reply::Editor(message(
                    "Limit resets",
                    if account.is_empty() {
                        "The provider did not report an account with resets.".to_owned()
                    } else {
                        format!("{available} resets available. No reset was used.")
                    },
                )));
            }
            Ok(Reply::Editor(Box::new(Editor::Confirm {
                title: format!(
                    "{} limits? Account: {account}",
                    if pending {
                        "Retry the reset of"
                    } else {
                        "Reset"
                    }
                ),
                body: if pending {
                    "This sends the same request again. It does not use a second reset.".into()
                } else {
                    "This uses 1 reset for all devices and sessions. You cannot undo it.".into()
                },
                yes: if pending {
                    "Retry same request"
                } else {
                    "Use 1 reset"
                }
                .into(),
                no: "Cancel".into(),
                effect: Box::new(Effect::Provider {
                    target,
                    id: id.into(),
                    op: ProviderOp::Reset {
                        account: account.into(),
                    },
                }),
            })))
        }
        ProviderOp::AddAccount { label } => match client.add_provider_account(id, &label).await {
            Ok(_) => Ok(Reply::Done {
                inventory: Box::new(load_inventory(client, target, session).await),
                editor: message(
                    "Account added",
                    format!("{label} was added. Sign in to it from the provider commands."),
                ),
            }),
            Err(error) => Ok(Reply::Editor(message(label, account_error(&error)))),
        },
        ProviderOp::Reset { account } => {
            let result = consume_reset(client, home, id, &account).await?;
            Ok(Reply::Done {
                inventory: Box::new(load_inventory(client, target, session).await),
                editor: message(
                    provider::reset_title(&result).unwrap_or("Limits reset"),
                    "The provider limits were read again.",
                ),
            })
        }
    }
}

/// The text of a failed account command. A gateway without the account routes says 501.
fn account_error(error: &Error) -> String {
    if error.is_not_implemented() {
        provider::ACCOUNTS_NOT_AVAILABLE.to_owned()
    } else {
        error.to_string()
    }
}

async fn auth(
    client: &Client,
    target: Target,
    session: Option<String>,
    owner: Owner,
    op: AuthOp,
) -> Result<Reply, Error> {
    let who = auth_owner(&owner);
    let label = owner_label(&owner).to_owned();
    let step = match &op {
        AuthOp::Start | AuthOp::Console => AuthStep::Start {
            session: session.as_deref(),
            purpose: (op == AuthOp::Console).then_some("console"),
        },
        AuthOp::Logout | AuthOp::ConsoleLogout => AuthStep::Logout {
            session: session.as_deref(),
            purpose: (op == AuthOp::ConsoleLogout).then_some("console"),
        },
        AuthOp::Key {
            flow_id,
            key,
            fields,
        } => AuthStep::ApiKey {
            flow_id,
            key,
            fields,
        },
        AuthOp::Redirect { flow_id, url } => AuthStep::Redirect { flow_id, url },
        AuthOp::Cancel { flow_id } => AuthStep::Cancel { flow_id },
        AuthOp::Confirm { flow_id, same } => AuthStep::Confirm {
            flow_id,
            same: *same,
        },
    };
    let answer = match client.settings_auth(who, step).await {
        Err(error) if matches!(owner, Owner::Account { .. }) && error.is_not_implemented() => {
            return Ok(Reply::Editor(message(
                label,
                provider::ACCOUNTS_NOT_AVAILABLE,
            )));
        }
        answer => answer?,
    };
    match op {
        AuthOp::Cancel { .. } => Ok(load(client, target, session).await),
        AuthOp::Logout => Ok(Reply::Done {
            inventory: Box::new(load_inventory(client, target, session).await),
            editor: message(label, "Signed out."),
        }),
        AuthOp::ConsoleLogout => Ok(Reply::Done {
            inventory: Box::new(load_inventory(client, target, session).await),
            editor: message(label, "Disconnected the Alibaba Cloud account."),
        }),
        AuthOp::Key { flow_id, .. }
        | AuthOp::Redirect { flow_id, .. }
        | AuthOp::Confirm { flow_id, .. } => {
            if answer["status"] == "confirm-account" {
                return Ok(same_account(owner, flow_id, &answer));
            }
            if answer["status"] != "ok" {
                return Ok(Reply::Editor(message(label, refusal(&answer))));
            }
            Ok(Reply::Done {
                inventory: Box::new(load_inventory(client, target, session).await),
                editor: message(label, "Signed in."),
            })
        }
        AuthOp::Start | AuthOp::Console => {
            let Some(flow) = oauth::Flow::new(answer.clone()) else {
                return Ok(Reply::Editor(message(
                    label,
                    "The gateway did not start a sign-in.",
                )));
            };
            let flow_id = flow.id().to_owned();
            if matches!(flow.kind, oauth::FlowKind::ApiKey) {
                let hint = super::presets::list(&answer, "instructions")
                    .iter()
                    .filter_map(Value::as_str)
                    .collect::<Vec<_>>()
                    .join(" ");
                return Ok(Reply::Editor(Box::new(Editor::AuthInput {
                    owner,
                    flow_id,
                    redirect: false,
                    hint,
                    prompt: oauth::KeyPrompt::from_flow(&answer),
                })));
            }
            if flow.needs_manual_redirect() {
                let url = flow.url().unwrap_or_default();
                return Ok(Reply::Editor(Box::new(Editor::AuthInput {
                    owner,
                    flow_id,
                    redirect: true,
                    hint: format!("Open {url}, sign in, then paste the last URL here."),
                    prompt: oauth::KeyPrompt::default(),
                })));
            }
            Ok(Reply::Editor(Box::new(Editor::Login {
                owner,
                title: format!("Sign in to {label}"),
                flow: answer,
            })))
        }
    }
}

/// Wait for a browser or device sign-in. The shell owns `open` and the cancel sender.
pub async fn login(
    client: &Client,
    target: Target,
    session: Option<String>,
    owner: Owner,
    flow: Value,
    cancel: watch::Receiver<bool>,
    open: impl FnOnce(&str) -> std::io::Result<()>,
) -> Result<Reply, Error> {
    let label = owner_label(&owner).to_owned();
    let Some(flow) = oauth::Flow::new(flow) else {
        return Ok(Reply::Editor(message(
            label,
            "The gateway did not start a sign-in.",
        )));
    };
    let answer = oauth::Login {
        client,
        owner: auth_owner(&owner),
        flow: &flow,
        now_ms: now_ms(),
        cancel,
    }
    .run(open, |_| ())
    .await?;
    match answer {
        // Escape closed the instructions. Read the list again in case the sign-in finished.
        None => Ok(load(client, target, session).await),
        Some(answer) if answer["status"] == "confirm-account" => {
            Ok(same_account(owner, flow.id().to_owned(), &answer))
        }
        Some(answer) if answer["status"] == "ok" => Ok(Reply::Done {
            inventory: Box::new(load_inventory(client, target, session).await),
            editor: message(label, "Signed in."),
        }),
        Some(answer) => Ok(Reply::Editor(message(label, refusal(&answer)))),
    }
}

/// Ask the person whether a sign-in is the account that `answer` names. The client never answers.
fn same_account(owner: Owner, flow_id: String, answer: &Value) -> Reply {
    let account = answer["label"]
        .as_str()
        .unwrap_or("another account")
        .to_owned();
    Reply::Editor(Box::new(Editor::SameAccount {
        owner,
        flow_id,
        account,
    }))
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
    let (catalog, mcp, router, thinking) = tokio::join!(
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
                client
                    .setting(scope, "simplified_thinking_modes")
                    .await
                    .ok()
            } else {
                None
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
