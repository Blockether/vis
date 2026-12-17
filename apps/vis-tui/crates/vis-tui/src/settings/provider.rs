//! Provider and model projections and durable reset attempts.

use super::{
    Button, Kind, Row,
    catalog::{text, value_text},
    config,
    presets::list,
};
use serde_json::{Value, json};
use std::{
    io,
    path::Path,
    sync::atomic::{AtomicU64, Ordering},
    time::{SystemTime, UNIX_EPOCH},
};

pub fn model_name(value: &Value) -> &str {
    value.as_str().unwrap_or_else(|| text(value, "name"))
}

fn display(entry: &Value) -> &str {
    ["label", "display_name", "id"]
        .into_iter()
        .map(|key| text(entry, key))
        .find(|v| !v.is_empty())
        .unwrap_or_default()
}

pub fn rows(fleet: &Value) -> Vec<Row> {
    let providers = list(fleet, "providers");
    let default = text(fleet, "default_provider");
    let implied = providers
        .iter()
        .find(|p| list(p, "models").iter().any(|m| !model_name(m).is_empty()));
    // The Rust gateway tags the rows and sends no top-level routes.
    let flagged = |flag: &str| {
        providers
            .iter()
            .find(|p| p[flag] == true)
            .map(|p| text(p, "id"))
    };
    let default = if let Some(id) = flagged("is_default") {
        id
    } else if providers
        .iter()
        .any(|p| text(p, "id") == default && !list(p, "models").is_empty())
    {
        default
    } else {
        implied.map_or(default, |p| text(p, "id"))
    };
    let scoped_fallback =
        flagged("is_fallback").unwrap_or_else(|| text(fleet, "fallback_provider"));
    providers
        .iter()
        .map(|p| {
            let id = text(p, "id");
            let mut row = Row::new(Kind::Provider, id, display(p));
            let status = &p["status"];
            let mut parts = Vec::new();
            let first = list(p, "models").first().map_or("", model_name);
            let tagged = |tag: &str, model: &str| {
                if model.is_empty() {
                    tag.to_owned()
                } else {
                    format!("{tag} → {model}")
                }
            };
            if id == default {
                let own = text(p, "default_model");
                let chosen = text(fleet, "default_model");
                parts.push(tagged(
                    "default",
                    if !own.is_empty() {
                        own
                    } else if chosen.is_empty() || text(fleet, "default_provider") != id {
                        first
                    } else {
                        chosen
                    },
                ));
            }
            if id == scoped_fallback {
                let own = text(p, "fallback_model");
                parts.push(tagged(
                    "fallback",
                    if own.is_empty() {
                        text(fleet, "fallback_model")
                    } else {
                        own
                    },
                ));
            }
            parts.push(verdict(p["auth_kind"] == "none", status).into());
            if !first.is_empty() {
                parts.push(first.into());
            }
            row.description = parts.join(" · ");
            row.data = p.clone();
            let resets = p["limits"]["dynamic"]["reset_credits"]["available_count"].as_u64();
            if let Some(data) = row.data.as_object_mut() {
                // Only keep the inventory fields the UI uses.
                data.retain(|name, _| {
                    matches!(
                        name.as_str(),
                        "id" | "label"
                            | "accounts"
                            | "display_name"
                            | "models"
                            | "model_details"
                            | "auth_kind"
                            | "is_managed"
                            | "status"
                            | "default_model"
                            | "fallback_model"
                            | "reasoning_level"
                            | "reasoning_effort"
                    )
                });
            }
            if row.data.is_object() {
                // The commands use the same routes that the description shows.
                row.data["is_default"] = json!(id == default);
                row.data["is_fallback"] = json!(id == scoped_fallback);
                if id == default && text(&row.data, "default_model").is_empty() {
                    let chosen = text(fleet, "default_model");
                    let model = if chosen.is_empty() || text(fleet, "default_provider") != id {
                        first
                    } else {
                        chosen
                    };
                    row.data["default_model"] = json!(model);
                }
                if id == scoped_fallback && text(&row.data, "fallback_model").is_empty() {
                    row.data["fallback_model"] = json!(text(fleet, "fallback_model"));
                }
                if let Some(n) = resets {
                    row.data["available_resets"] = json!(n);
                }
            }
            row
        })
        .collect()
}

fn verdict(local: bool, status: &Value) -> &'static str {
    match text(status, "auth_state") {
        "verified" if local => "local, reachable",
        "verified" => "verified",
        "rejected" => "credentials rejected",
        "degraded" => "live check unavailable",
        _ if status["is_authenticated"] == true => "saved, not verified",
        _ => "not signed in",
    }
}

fn until(reset_ms: u64, now_ms: u64) -> String {
    let sec = reset_ms.saturating_sub(now_ms) / 1000;
    match sec {
        86_400.. => format!("{}d {}h", sec / 86_400, sec % 86_400 / 3_600),
        3_600.. => format!("{}h {}m", sec / 3_600, sec % 3_600 / 60),
        60.. => format!("{}m", sec / 60),
        _ => format!("{sec}s"),
    }
}

/// Lines of the provider status and limits dialog, from the gateway's
/// `/status` and `/limits` answers.
pub fn report(
    provider: &Value,
    status: Result<Value, String>,
    limits: Result<Value, String>,
    now_ms: u64,
) -> Vec<String> {
    let mut out = Vec::new();
    match status {
        Ok(answer) => {
            let status = &answer["status"];
            out.push(format!(
                "Account: {}",
                verdict(provider["auth_kind"] == "none", status)
            ));
            let error = text(status, "error");
            if !error.is_empty() {
                out.push(format!("Error: {error}"));
            }
        }
        Err(error) => out.push(format!("Status unavailable: {error}")),
    }
    out.push(String::new());
    out.push("Limits".into());
    let report = match limits {
        Ok(answer) => answer["report"].clone(),
        Err(error) => {
            out.push(format!("Unavailable: {error}"));
            return out;
        }
    };
    out.extend(limit_lines(&report, now_ms));
    let note = text(&report["dynamic"], "note");
    if !note.is_empty() {
        out.push(note.into());
    }
    out
}

pub fn section(fleet: Option<&Value>, error: Option<&str>) -> Vec<Row> {
    let mut section = Row::new(Kind::Section, "providers", "Providers");
    section.button = Some(Button {
        id: "provider-add".into(),
        label: "Add provider".into(),
        description: "Sign in and configure a new one".into(),
    });
    let mut out = vec![section];
    if let Some(fleet) = fleet {
        out.extend(rows(fleet));
    }
    if let Some(error) = error {
        let mut note = Row::new(Kind::Info, "", "Providers unavailable");
        note.description = error.into();
        note.bad = true;
        out.push(note);
    } else if out.len() == 1 {
        let (title, details) = if fleet.is_none() {
            ("Loading providers…", "Reading the fleet from the gateway")
        } else {
            (
                "No providers yet",
                "Add one with Add provider above, or declare them under providers: in vis.yml.",
            )
        };
        let mut note = Row::new(Kind::Info, "", title);
        note.description = details.into();
        out.push(note);
    }
    out
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Verb {
    Thinking,
    Authenticate,
    /// Link or unlink the cloud account that reads the plan quota.
    ConnectCloud,
    DisconnectCloud,
    Status,
    ResetLimits,
    Remove,
    /// Add an account with a label.
    AddAccount,
    /// Sign in to or out of the account at this place in the account list.
    Account(u8),
}

/// What an account verb says when the gateway does not serve the account routes (501).
pub const ACCOUNTS_NOT_AVAILABLE: &str = "Accounts are not available yet on this gateway.";

/// The accounts of a provider row in router order, primary first.
pub fn accounts(entry: &Value) -> &[Value] {
    list(entry, "accounts")
}

fn account_name(account: &Value) -> String {
    let label = text(account, "label");
    let name = if label.is_empty() {
        text(account, "account")
    } else {
        label
    };
    if account["is_primary"] == true {
        format!("{name} (primary)")
    } else {
        name.to_owned()
    }
}

/// Lines of the accounts block: label, primary, status and limits of each account.
/// `limits` holds a read per account in list order; a missing read uses the row's own.
pub fn account_lines(
    entry: &Value,
    limits: &[Option<Result<Value, String>>],
    now_ms: u64,
) -> Vec<String> {
    let rows = accounts(entry);
    if rows.is_empty() {
        return Vec::new();
    }
    let mut out = vec![String::new(), "Accounts".to_owned()];
    for (i, account) in rows.iter().enumerate() {
        out.push(format!(
            "{} · {}",
            account_name(account),
            verdict(false, &account["status"])
        ));
        let lines = match limits.get(i).cloned().flatten() {
            Some(Ok(answer)) => limit_lines(&answer["report"], now_ms),
            Some(Err(error)) => vec![format!("Limits unavailable: {error}")],
            None if account["limits"].is_object() => limit_lines(&account["limits"], now_ms),
            None => Vec::new(),
        };
        out.extend(lines.into_iter().map(|line| format!("  {line}")));
    }
    out
}

fn limit_lines(report: &Value, now_ms: u64) -> Vec<String> {
    let mut out = Vec::new();
    let mut rows: Vec<_> = list(&report["dynamic"], "limits")
        .iter()
        .filter(|row| row["presentation"].is_object())
        .collect();
    rows.sort_by_key(|row| row["presentation"]["rank"].as_i64());
    for row in &rows {
        let p = &row["presentation"];
        let mut line = format!("{}: {}", text(p, "label"), text(p, "value"));
        if let Some(reset) = row["window"]["resets_at_ms"].as_u64() {
            line.push_str(&format!(" · resets in {}", until(reset, now_ms)));
        }
        out.push(line);
    }
    let message = text(&report["error"], "message");
    if !message.is_empty() {
        out.push(format!("Error: {message}"));
    } else if rows.is_empty() {
        out.push("None reported".into());
    }
    out
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Action {
    pub id: Verb,
    pub key: char,
    pub group: &'static str,
    pub label: String,
}

pub fn actions(entry: &Value, available_resets: Option<u64>) -> Vec<Action> {
    use Verb::*;
    let status = &entry["status"];
    let authenticated = status["is_authenticated"] == true;
    let managed = entry["is_managed"] == true;
    let auth_kind = text(entry, "auth_kind");
    let mut out = Vec::new();
    let routes = "Routing";
    let account = "Account";
    let mut add = |id, key, group, label: &str| {
        out.push(Action {
            id,
            key,
            group,
            label: label.into(),
        })
    };
    add(Thinking, 't', routes, "Set Thinking Level...");
    if auth_kind != "none" && (!managed || auth_kind == "oauth") {
        let label = if status["auth_state"] == "rejected" {
            "Connect"
        } else if authenticated {
            "Re-authenticate"
        } else {
            "Authenticate"
        };
        add(Authenticate, 'a', account, label);
    }
    // The gateway says `console` only for a plan whose quota a cloud sign-in can read.
    match status["console"].as_str() {
        Some("available") if authenticated => {
            add(
                ConnectCloud,
                'l',
                account,
                "Connect Alibaba Cloud Account...",
            );
        }
        Some("linked") => add(
            DisconnectCloud,
            'l',
            account,
            "Disconnect Alibaba Cloud Account",
        ),
        _ => {}
    }
    add(Status, 's', account, "Show Status + Limits");
    if authenticated && entry["id"] == "openai-codex" {
        let label = available_resets.map_or_else(
            || "Reset limits... (check availability)".to_owned(),
            |n| format!("Reset limits... ({n} available)"),
        );
        add(ResetLimits, 'r', account, &label);
    }
    // Only a gateway that lists accounts serves the account commands.
    if entry["accounts"].is_array() {
        for (i, row) in accounts(entry).iter().enumerate().take(9) {
            let verb = if row["status"]["is_authenticated"] == true {
                "Sign out of"
            } else {
                "Sign in to"
            };
            let key = char::from_digit(i as u32 + 1, 10).unwrap_or('9');
            add(
                Account(i as u8),
                key,
                "Accounts",
                &format!("{verb} {}", account_name(row)),
            );
        }
        add(AddAccount, 'n', "Accounts", "Add Account...");
    }
    add(Remove, 'x', account, "Remove Provider");
    out
}

pub fn model_options<'a>(
    remote: &'a Value,
    preferred: &[Value],
    show_all: bool,
) -> (Vec<&'a str>, bool) {
    let (mut front, back): (Vec<_>, Vec<_>) = list(remote, "models")
        .iter()
        .filter_map(Value::as_str)
        .partition(|model| preferred.iter().any(|p| model_name(p) == *model));
    front.extend(back);
    (
        front,
        !show_all && remote["hidden_count"].as_u64().unwrap_or(0) > 0,
    )
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ModelPick {
    pub provider: String,
    pub model: String,
    /// The account the person chose; `None` lets the gateway router pick it.
    pub account: Option<String>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ModelEntry {
    pub label: String,
    pub choice: Option<ModelPick>,
    pub router_default: Option<ModelPick>,
    pub current: bool,
}

/// The accounts of a provider in router order, primary first.
fn ordered_accounts(provider: &Value) -> Vec<&Value> {
    let rows = accounts(provider);
    let primary = rows.iter().filter(|a| a["is_primary"] == true);
    primary
        .chain(rows.iter().filter(|a| a["is_primary"] != true))
        .collect()
}

/// The label of the account a route runs on, only for a provider with several accounts.
/// No account means the primary. An account that the fleet does not list shows its id.
pub fn route_account_label(fleet: &Value, route: &Value) -> Option<String> {
    let provider = list(fleet, "providers")
        .iter()
        .find(|p| text(p, "id") == text(route, "provider"))?;
    let rows = ordered_accounts(provider);
    if rows.len() < 2 {
        return None;
    }
    let account = text(route, "account");
    if account.is_empty() {
        return rows.first().map(|a| text(a, "label").to_owned());
    }
    Some(
        rows.iter()
            .find(|a| text(a, "account") == account)
            .map_or(account, |a| text(a, "label"))
            .to_owned(),
    )
}

/// Use the pin, not the effective router default, to mark the current row.
/// A provider with several accounts also lists `provider@label/model` for each
/// signed-in account; the plain row lets the router pick the account.
pub fn session_model_entries(fleet: &Value, answer: &Value) -> Vec<ModelEntry> {
    let pinned = &answer["model"];
    let current_provider = text(pinned, "provider");
    let current_model = text(pinned, "model");
    let current_account = text(pinned, "account");
    let pin_label = pin_text(fleet, pinned);
    let mut items = vec![ModelEntry {
        label: "* router default".into(),
        choice: None,
        router_default: model_pick(&answer["default"]),
        current: current_provider.is_empty() && current_model.is_empty(),
    }];
    for provider in list(fleet, "providers") {
        let id = text(provider, "id");
        if id.is_empty() {
            continue;
        }
        let models = if provider["model_details"].is_array() {
            list(provider, "model_details")
        } else {
            list(provider, "models")
        };
        let all = ordered_accounts(provider);
        let signed_in: Vec<_> = all
            .iter()
            .filter(|a| a["status"]["is_authenticated"] != false)
            .collect();
        let listed = |account: &str| signed_in.iter().any(|a| text(a, "account") == account);
        for model in models
            .iter()
            .map(model_name)
            .filter(|name| !name.is_empty())
        {
            let same = current_provider == id && current_model == model;
            let current = same && (current_account.is_empty() || all.len() < 2);
            let mut label = format!("{} / {model}", display(provider));
            // A pin on an account that the menu does not list still shows on its model.
            if same
                && !current_account.is_empty()
                && (all.len() < 2 || !listed(current_account))
                && let Some(pin) = pin_label.as_deref().filter(|p| p.contains('@'))
            {
                label.push_str(&format!(" · {pin}"));
            }
            items.push(ModelEntry {
                label,
                choice: Some(ModelPick {
                    provider: id.into(),
                    model: model.into(),
                    account: None,
                }),
                router_default: None,
                current: current || (same && all.len() >= 2 && !listed(current_account)),
            });
            if all.len() < 2 {
                continue;
            }
            for account in &signed_in {
                let account_id = text(account, "account");
                let pin = vis_tui_wire::settings::Pin {
                    provider: id.into(),
                    label: Some(text(account, "label").into()).filter(|l: &String| !l.is_empty()),
                    model: model.into(),
                };
                items.push(ModelEntry {
                    label: format!("{} / {model} · {pin}", display(provider)),
                    choice: Some(ModelPick {
                        provider: id.into(),
                        model: model.into(),
                        account: Some(account_id.into()),
                    }),
                    router_default: None,
                    current: same && current_account == account_id,
                });
            }
        }
    }
    items
}

/// Pin text of a session pin, with the label of its account read from the fleet.
/// An account that the fleet does not list shows its id, never a guess.
pub fn pin_text(fleet: &Value, pin: &Value) -> Option<String> {
    let provider = text(pin, "provider");
    let model = text(pin, "model");
    if provider.is_empty() || model.is_empty() {
        return None;
    }
    let account = text(pin, "account");
    let label = (!account.is_empty()).then(|| {
        list(fleet, "providers")
            .iter()
            .filter(|p| text(p, "id") == provider)
            .flat_map(accounts)
            .find(|a| text(a, "account") == account)
            .map_or(account, |a| text(a, "label"))
            .to_owned()
    });
    Some(
        vis_tui_wire::settings::Pin {
            provider: provider.into(),
            label,
            model: model.into(),
        }
        .to_string(),
    )
}

pub fn session_choice(answer: &Value) -> Option<ModelPick> {
    let current = &answer["model"];
    let value = if text(current, "model").is_empty() {
        &answer["default"]
    } else {
        current
    };
    model_pick(value)
}

fn model_pick(value: &Value) -> Option<ModelPick> {
    let model = text(value, "model");
    (!model.is_empty()).then(|| ModelPick {
        provider: text(value, "provider").into(),
        model: model.into(),
        account: Some(text(value, "account"))
            .filter(|a| !a.is_empty())
            .map(Into::into),
    })
}

/// Every chat model of the fleet, in gateway order, for a custom priority.
pub fn chat_models(fleet: &Value) -> Vec<super::models::Pick> {
    list(fleet, "providers")
        .iter()
        .flat_map(|provider| {
            let id = text(provider, "id");
            let models = if provider["model_details"].is_array() {
                list(provider, "model_details")
            } else {
                list(provider, "models")
            };
            models
                .iter()
                .map(model_name)
                .filter(|model| !model.is_empty() && !id.is_empty())
                .map(|model| super::models::Pick {
                    provider: id.into(),
                    model: model.into(),
                })
                .collect::<Vec<_>>()
        })
        .collect()
}

pub fn reset_title(outcome: &Value) -> Option<&'static str> {
    Some(match text(outcome, "outcome") {
        "reset" => "Limits reset; task not resent.",
        "nothing_to_reset" => "Nothing to reset; no reset used.",
        "no_credit" => "No resets available; none used.",
        "already_redeemed" => "Already processed; no additional reset used.",
        _ => return None,
    })
}

const ATTEMPTS: &str = "provider_reset_attempts";
static NEXT_RESET: AtomicU64 = AtomicU64::new(0);

pub fn pending_reset(home: &Path, gateway: &str, provider: &str, account: &str) -> bool {
    config::load_raw(home)
        .get(ATTEMPTS)
        .is_some_and(|v| v[gateway][provider][account].is_string())
}

pub fn reset_attempt(
    home: &Path,
    gateway: &str,
    provider: &str,
    account: &str,
) -> io::Result<String> {
    let now = SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .unwrap_or_default()
        .as_nanos();
    let prefs = config::update(home, |prefs| {
        let value = prefs.entry(ATTEMPTS).or_insert(Value::Null);
        if !value.is_object() {
            *value = json!({});
        }
        if !value[gateway].is_object() {
            value[gateway] = json!({});
        }
        if !value[gateway][provider].is_object() {
            value[gateway][provider] = json!({});
        }
        if !value[gateway][provider][account].is_string() {
            let n = NEXT_RESET.fetch_add(1, Ordering::Relaxed);
            value[gateway][provider][account] =
                json!(format!("tui-rust-{}-{now}-{n}", std::process::id()));
        }
    })?;
    Ok(value_text(&prefs[ATTEMPTS][gateway][provider][account]))
}

pub fn finish_reset(
    home: &Path,
    gateway: &str,
    provider: &str,
    account: &str,
    attempt: &str,
) -> io::Result<()> {
    config::update(home, |prefs| {
        if let Some(accounts) = prefs
            .get_mut(ATTEMPTS)
            .and_then(|v| v.get_mut(gateway))
            .and_then(|v| v.get_mut(provider))
            .and_then(Value::as_object_mut)
            && accounts.get(account).and_then(Value::as_str) == Some(attempt)
        {
            accounts.remove(account);
        }
    })
    .map(|_| ())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn commands_gate_resets_to_signed_in_codex() {
        let p = json!({"id":"openai-codex","auth_kind":"oauth","status":{"is_authenticated":true}});
        let keys = |credits| {
            actions(&p, credits)
                .iter()
                .map(|a| a.key)
                .collect::<String>()
        };
        assert_eq!(keys(Some(2)), "tasrx");
        assert_eq!(keys(None), "tasrx");
        let p = json!({"id":"other","is_managed":true,"status":{"is_authenticated":true}});
        assert_eq!(
            actions(&p, None).iter().map(|a| a.key).collect::<String>(),
            "tsx"
        );
    }

    #[test]
    fn an_alibaba_plan_offers_the_cloud_account_only_when_the_gateway_says_so() {
        let keys = |status: Value| {
            let p = json!({"id":"alibaba-coding-plan","auth_kind":"api-key","status":status});
            actions(&p, None).iter().map(|a| a.key).collect::<String>()
        };
        assert_eq!(keys(json!({"is_authenticated":true})), "tasx");
        assert_eq!(
            keys(json!({"is_authenticated":true,"console":"available"})),
            "talsx"
        );
        assert_eq!(
            keys(json!({"is_authenticated":false,"console":"available"})),
            "tasx"
        );
        let p = json!({"id":"alibaba-coding-plan","auth_kind":"api-key","status":{"is_authenticated":true,"console":"linked"}});
        let linked = actions(&p, None);
        assert!(
            linked
                .iter()
                .any(|a| a.id == Verb::DisconnectCloud && a.key == 'l')
        );
    }

    #[test]
    fn report_lists_limits_left_in_rank_order_with_reset_time() {
        let p = json!({"id":"openai-codex","auth_kind":"oauth"});
        let status = json!({"status":{"auth_state":"verified","is_authenticated":true}});
        let limits = json!({"report":{"status":"ok","dynamic":{"limits":[
            {"id":"week","window":{"resets_at_ms":3_600_000 * 50},
             "presentation":{"rank":1,"label":"Weekly","value":"80% left"}},
            {"id":"5h","window":{"resets_at_ms":3_600_000 * 3 + 60_000 * 5},
             "presentation":{"rank":0,"label":"5h","value":"12% left"}},
            {"id":"raw"}]}}});
        assert_eq!(
            report(&p, Ok(status), Ok(limits), 0),
            [
                "Account: verified",
                "",
                "Limits",
                "5h: 12% left · resets in 3h 5m",
                "Weekly: 80% left · resets in 2d 2h",
            ]
        );
        assert_eq!(
            report(&p, Err("down".into()), Err("down".into()), 0),
            [
                "Status unavailable: down",
                "",
                "Limits",
                "Unavailable: down"
            ]
        );
    }

    #[test]
    fn session_model_menu_marks_only_the_pin_and_returns_reset_as_its_own_choice() {
        let fleet = json!({"providers":[{"id":"test-provider","label":"Test provider","models":["fallback"],"model_details":[{"name":"model-alpha"},{"name":"model-beta"}]}]});
        let unpinned =
            json!({"model":null,"default":{"provider":"test-provider","model":"model-alpha"}});
        let rows = session_model_entries(&fleet, &unpinned);
        assert_eq!(
            rows.iter()
                .map(|item| item.label.as_str())
                .collect::<Vec<_>>(),
            [
                "* router default",
                "Test provider / model-alpha",
                "Test provider / model-beta"
            ]
        );
        assert!(rows[0].current);
        assert!(rows[0].choice.is_none());
        assert!(!rows[1].current);
        assert_eq!(session_choice(&unpinned), rows[1].choice);
        let pinned = json!({"model":{"provider":"test-provider","model":"model-beta"},"default":unpinned["default"]});
        let rows = session_model_entries(&fleet, &pinned);
        assert_eq!(rows.iter().filter(|item| item.current).count(), 1);
        assert!(rows[2].current);
        let pick = rows[2].choice.as_ref().unwrap();
        assert_eq!(
            (&*pick.provider, &*pick.model),
            ("test-provider", "model-beta")
        );
    }

    fn accounts_fixture() -> Value {
        serde_json::from_str(include_str!(
            "../../../../../../contract/fixtures/provider-accounts.json"
        ))
        .unwrap()
    }

    #[test]
    fn a_provider_with_accounts_offers_sign_in_or_out_per_account_and_add() {
        let fixture = accounts_fixture();
        let mut row = fixture["row"].clone();
        row["status"] = json!({"is_authenticated":true});
        row["auth_kind"] = json!("oauth");
        let keys: Vec<_> = actions(&row, None)
            .into_iter()
            .filter(|a| a.group == "Accounts")
            .map(|a| (a.id, a.key, a.label))
            .collect();
        assert_eq!(
            keys,
            [
                (Verb::Account(0), '1', "Sign out of work (primary)".into()),
                (Verb::Account(1), '2', "Sign in to private".into()),
                (Verb::AddAccount, 'n', "Add Account...".to_owned()),
            ]
        );
        row.as_object_mut().unwrap().remove("accounts");
        assert!(actions(&row, None).iter().all(|a| a.group != "Accounts"));
        let fleet = json!({"providers":[fixture["row"].clone()]});
        assert_eq!(rows(&fleet)[0].data["accounts"], fixture["row"]["accounts"]);
    }

    #[test]
    fn account_lines_show_status_and_limits_and_a_501_as_not_available_yet() {
        let fixture = accounts_fixture();
        let limits = json!({"report":{"dynamic":{"limits":[
            {"window":{"resets_at_ms":120_000},"presentation":{"rank":0,"label":"5h","value":"40% left"}}]}}});
        assert_eq!(
            account_lines(
                &fixture["row"],
                &[Some(Ok(limits)), Some(Err(ACCOUNTS_NOT_AVAILABLE.into()))],
                0
            ),
            [
                "",
                "Accounts",
                "work (primary) · saved, not verified",
                "  5h: 40% left · resets in 2m",
                "private · not signed in",
                "  Limits unavailable: Accounts are not available yet on this gateway.",
            ]
        );
        assert!(account_lines(&json!({}), &[], 0).is_empty());
    }

    #[test]
    fn a_pin_on_an_account_shows_pin_text_with_its_label() {
        let fixture = accounts_fixture();
        let mut row = fixture["row"].clone();
        row["models"] = json!(["gpt-5"]);
        let fleet = json!({"providers":[row]});
        let work = "5f1c2a3e-8d4b-4c6a-9e1f-0a2b3c4d5e6f";
        let pin = json!({"provider":"openai-codex","model":"gpt-5","account":work});
        assert_eq!(
            pin_text(&fleet, &pin).as_deref(),
            Some("openai-codex@work/gpt-5")
        );
        let unknown = json!({"provider":"openai-codex","model":"gpt-5","account":"gone"});
        assert_eq!(
            pin_text(&fleet, &unknown).as_deref(),
            Some("openai-codex@gone/gpt-5")
        );
        let plain = json!({"provider":"openai-codex","model":"gpt-5"});
        assert_eq!(
            pin_text(&fleet, &plain).as_deref(),
            Some("openai-codex/gpt-5")
        );
        let entries = session_model_entries(&fleet, &json!({"model":pin}));
        let current: Vec<_> = entries.iter().filter(|e| e.current).collect();
        assert_eq!(
            current[0].label,
            "openai-codex / gpt-5 · openai-codex@work/gpt-5"
        );
    }

    #[test]
    fn a_provider_with_two_accounts_lists_a_pin_per_signed_in_account() {
        let fixture = accounts_fixture();
        let mut row = fixture["row"].clone();
        row["models"] = json!(["gpt-5"]);
        row["accounts"][1]["status"]["is_authenticated"] = json!(true);
        let fleet = json!({"providers":[row]});
        let (work, private) = (
            "5f1c2a3e-8d4b-4c6a-9e1f-0a2b3c4d5e6f",
            "9b8a7c6d-5e4f-4a3b-8c2d-1e0f9a8b7c6d",
        );
        let rows = session_model_entries(&fleet, &json!({"model":null}));
        let shown: Vec<_> = rows
            .iter()
            .map(|e| {
                (
                    e.label.as_str(),
                    e.choice.as_ref().and_then(|p| p.account.as_deref()),
                )
            })
            .collect();
        assert_eq!(
            shown,
            [
                ("* router default", None),
                ("openai-codex / gpt-5", None),
                ("openai-codex / gpt-5 · openai-codex@work/gpt-5", Some(work)),
                (
                    "openai-codex / gpt-5 · openai-codex@private/gpt-5",
                    Some(private)
                ),
            ]
        );
        assert!(rows[0].current);
        let pinned = json!({"model":{"provider":"openai-codex","model":"gpt-5","account":private}});
        let rows = session_model_entries(&fleet, &pinned);
        let current: Vec<_> = rows.iter().map(|e| e.current).collect();
        assert_eq!(current, [false, false, false, true]);
        // The picker returns the chosen account, and Auto clears the pin.
        let modal = crate::settings::dialog::session_model("s", rows, None);
        let crate::dialogs::Dialog::Picker(picker) = &modal.dialog else {
            panic!("a picker");
        };
        let value = &picker.items[3].value;
        assert_eq!(value["account"], private);
        assert_eq!(
            route_account_label(&fleet, &json!({"provider":"openai-codex","model":"gpt-5"}))
                .as_deref(),
            Some("work")
        );
        assert_eq!(
            route_account_label(&fleet, &pinned["model"]).as_deref(),
            Some("private")
        );
        let single =
            json!({"providers":[{"id":"openai-codex","accounts":[fixture["row"]["accounts"][0]]}]});
        assert_eq!(route_account_label(&single, &pinned["model"]), None);
    }

    #[test]
    fn setting_models_can_promote_and_remove_rows_without_writing_duplicates() {
        let fixture: Value = serde_json::from_str(include_str!(
            "../../../../../../contract/fixtures/setting-models.json"
        ))
        .unwrap();
        use crate::settings::models::{Edit, Pick, Priority, edit};
        let value = Priority::read(&fixture["row"]["value"]);
        let added = edit(
            &value,
            Edit::Add(Pick {
                provider: "anthropic".into(),
                model: "claude-opus-4-1".into(),
            }),
        )
        .unwrap();
        assert_eq!(added.value(), fixture["write"]["value"]);
        let promoted = edit(&value, Edit::MoveUp(1)).unwrap();
        assert_eq!(promoted.order()[0], value.order()[1]);
        let remaining = edit(&promoted, Edit::Remove(0)).unwrap();
        assert_eq!(
            edit(&remaining, Edit::Remove(0)).unwrap().value(),
            fixture["clear_write"]["value"]
        );
        assert!(edit(&value, Edit::Add(value.order()[0].clone())).is_none());
    }

    #[test]
    fn an_unknown_reset_is_retried_with_the_same_durable_attempt() {
        let home = std::env::temp_dir().join(format!(
            "tui-reset-{}-{}",
            std::process::id(),
            NEXT_RESET.fetch_add(1, Ordering::Relaxed)
        ));
        let first = reset_attempt(&home, "gateway-a", "openai-codex", "account-1").unwrap();
        assert_eq!(
            reset_attempt(&home, "gateway-a", "openai-codex", "account-1").unwrap(),
            first
        );
        assert!(!pending_reset(
            &home,
            "gateway-b",
            "openai-codex",
            "account-1"
        ));
        assert!(reset_title(&json!({"outcome":"unknown"})).is_none());
        finish_reset(
            &home,
            "gateway-a",
            "openai-codex",
            "account-1",
            "old-attempt",
        )
        .unwrap();
        assert!(pending_reset(
            &home,
            "gateway-a",
            "openai-codex",
            "account-1"
        ));
        finish_reset(&home, "gateway-a", "openai-codex", "account-1", &first).unwrap();
        assert!(!pending_reset(
            &home,
            "gateway-a",
            "openai-codex",
            "account-1"
        ));
        std::fs::remove_dir_all(home).unwrap();
    }
}
