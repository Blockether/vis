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
    Default,
    Fallback,
    ClearFallback,
    Thinking,
    Authenticate,
    /// Link or unlink the cloud account that reads the plan quota.
    ConnectCloud,
    DisconnectCloud,
    Status,
    ResetLimits,
    Remove,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Action {
    pub id: Verb,
    pub key: char,
    pub group: &'static str,
    pub label: String,
}

pub fn actions(
    entry: &Value,
    primary: bool,
    fallback: bool,
    available_resets: Option<u64>,
) -> Vec<Action> {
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
    add(Default, 'd', routes, "Set as Default...");
    if !primary {
        add(Fallback, 'f', routes, "Set as Fallback...");
    }
    if fallback {
        add(ClearFallback, 'c', routes, "Clear Fallback");
    }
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
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ModelEntry {
    pub label: String,
    pub choice: Option<ModelPick>,
    pub router_default: Option<ModelPick>,
    pub current: bool,
}

/// Use the pin, not the effective router default, to mark the current row.
pub fn session_model_entries(fleet: &Value, answer: &Value) -> Vec<ModelEntry> {
    let pinned = &answer["model"];
    let current_provider = text(pinned, "provider");
    let current_model = text(pinned, "model");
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
        for model in models
            .iter()
            .map(model_name)
            .filter(|name| !name.is_empty())
        {
            items.push(ModelEntry {
                label: format!("{} / {model}", display(provider)),
                choice: Some(ModelPick {
                    provider: id.into(),
                    model: model.into(),
                }),
                router_default: None,
                current: current_provider == id && current_model == model,
            });
        }
    }
    items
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
    })
}

pub enum ModelEdit {
    Add(ModelPick),
    Default(usize),
    Remove(usize),
}

pub fn change_models(value: &Value, action: ModelEdit) -> Option<Value> {
    let mut rows = value.as_array().cloned().unwrap_or_default();
    match action {
        ModelEdit::Add(pick) => {
            let row = json!({"provider":pick.provider,"model":pick.model});
            if rows.contains(&row) {
                return None;
            }
            rows.push(row);
        }
        ModelEdit::Default(index) if index > 0 && index < rows.len() => {
            let row = rows.remove(index);
            rows.insert(0, row);
        }
        ModelEdit::Remove(index) if index < rows.len() => {
            rows.remove(index);
        }
        _ => return None,
    }
    Some(Value::Array(rows))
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
    fn commands_avoid_invalid_fallbacks_and_gate_resets_to_signed_in_codex() {
        let p = json!({"id":"openai-codex","auth_kind":"oauth","status":{"is_authenticated":true}});
        let keys = |primary, fallback, credits| {
            actions(&p, primary, fallback, credits)
                .iter()
                .map(|a| a.key)
                .collect::<String>()
        };
        assert_eq!(keys(true, false, Some(2)), "dtasrx");
        assert_eq!(keys(false, true, None), "dfctasrx");
        let p = json!({"id":"other","is_managed":true,"status":{"is_authenticated":true}});
        assert_eq!(
            actions(&p, false, false, None)
                .iter()
                .map(|a| a.key)
                .collect::<String>(),
            "dftsx"
        );
    }

    #[test]
    fn an_alibaba_plan_offers_the_cloud_account_only_when_the_gateway_says_so() {
        let keys = |status: Value| {
            let p = json!({"id":"alibaba-coding-plan","auth_kind":"api-key","status":status});
            actions(&p, false, false, None)
                .iter()
                .map(|a| a.key)
                .collect::<String>()
        };
        assert_eq!(keys(json!({"is_authenticated":true})), "dftasx");
        assert_eq!(
            keys(json!({"is_authenticated":true,"console":"available"})),
            "dftalsx"
        );
        assert_eq!(
            keys(json!({"is_authenticated":false,"console":"available"})),
            "dftasx"
        );
        let p = json!({"id":"alibaba-coding-plan","auth_kind":"api-key","status":{"is_authenticated":true,"console":"linked"}});
        let linked = actions(&p, false, false, None);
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

    #[test]
    fn setting_models_can_promote_and_remove_rows_without_writing_duplicates() {
        let fixture: Value = serde_json::from_str(include_str!(
            "../../../../../../contract/fixtures/setting-models.json"
        ))
        .unwrap();
        let value = &fixture["row"]["value"];
        let p = |provider: &str, model: &str| ModelPick {
            provider: provider.into(),
            model: model.into(),
        };
        assert_eq!(
            change_models(value, ModelEdit::Add(p("anthropic", "claude-opus-4-1"))).unwrap(),
            fixture["write"]["value"]
        );
        assert_eq!(
            change_models(value, ModelEdit::Default(1)).unwrap(),
            json!([value[1], value[0]])
        );
        let remaining = change_models(value, ModelEdit::Remove(0)).unwrap();
        assert_eq!(
            change_models(&remaining, ModelEdit::Remove(0)).unwrap(),
            fixture["clear_write"]["value"]
        );
        assert!(change_models(value, ModelEdit::Add(p("openai", "gpt-5"))).is_none());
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
