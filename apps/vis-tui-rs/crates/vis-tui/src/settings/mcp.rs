//! MCP inventory projections. Rows contain only sanitized gateway data.

use serde_json::Value;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Verb {
    Start,
    Kill,
    Enable,
    Disable,
    Edit,
    Remove,
    Auth,
    Logout,
    Details,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Action {
    pub id: Verb,
    pub key: char,
    pub group: &'static str,
    pub label: &'static str,
}

fn flag(row: &Value, id: &str) -> bool {
    row[id].as_bool().unwrap_or(false)
}

pub fn server_on(row: &Value) -> bool {
    flag(row, "enabled") && !flag(row, "is_killed")
}

pub fn oauth_applicable(row: &Value) -> bool {
    row["url"].is_string()
        && !super::presets::list(row, "header_names")
            .iter()
            .any(|name| {
                name.as_str()
                    .is_some_and(|s| s.eq_ignore_ascii_case("authorization"))
            })
}

pub fn needs_oauth(row: &Value) -> bool {
    oauth_applicable(row)
        && !flag(row, "is_authorized")
        && row["needs_auth"].as_bool().unwrap_or(true)
}

pub fn status(row: &Value) -> String {
    let run = if flag(row, "is_killed") {
        "killed"
    } else if !flag(row, "enabled") {
        "disabled"
    } else if flag(row, "is_connected") {
        "connected"
    } else {
        match row["status"].as_str() {
            Some("unhealthy") => "unhealthy",
            Some("connecting") => "connecting",
            _ => "idle",
        }
    };
    let mut parts = vec![run.to_owned()];
    if let Some(n) = row["tools"].as_u64().filter(|n| *n > 0) {
        parts.push(format!("{n} {}", if n == 1 { "tool" } else { "tools" }));
    }
    if needs_oauth(row) {
        parts.push("needs sign-in".into());
    }
    if oauth_applicable(row) && flag(row, "is_authorized") {
        parts.push("signed in".into());
    }
    if !flag(row, "is_managed") {
        parts.push("config file".into());
    }
    parts.join(" · ")
}

pub fn actions(row: &Value) -> Vec<Action> {
    let scoped = flag(row, "is_scoped") || row["source"] == "global";
    let managed = flag(row, "is_managed");
    let authorized = flag(row, "is_authorized");
    let mut actions = Vec::new();
    let mut add = |id, key, group, label| {
        actions.push(Action {
            id,
            key,
            group,
            label,
        })
    };
    if !scoped {
        if flag(row, "is_killed") {
            add(Verb::Start, 's', "Runtime", "Start");
        } else {
            add(Verb::Kill, 'k', "Runtime", "Kill");
        }
    }
    if managed {
        if flag(row, "enabled") {
            add(Verb::Disable, 'd', "Configuration", "Disable");
        } else {
            add(Verb::Enable, 'e', "Configuration", "Enable");
        }
        add(Verb::Edit, 'c', "Configuration", "Edit…");
        if !scoped || flag(row, "is_override") {
            add(
                Verb::Remove,
                'x',
                "Configuration",
                if scoped { "Use inherited" } else { "Remove" },
            );
        }
    }
    if oauth_applicable(row) {
        add(
            Verb::Auth,
            'a',
            "Account",
            if authorized {
                "Sign in again"
            } else if needs_oauth(row) {
                "Sign in"
            } else {
                "Sign in with OAuth…"
            },
        );
        if authorized {
            add(Verb::Logout, 'o', "Account", "Sign out");
        }
    }
    add(Verb::Details, 'v', "Inspect", "Details");
    actions
}

/// The lines of the Details command. Rows have no secrets: the section drops them.
pub fn details(row: &Value) -> Vec<String> {
    use super::{
        catalog::{text, value_text},
        presets::list,
    };
    let mut lines = vec![format!("Status: {}", status(row))];
    let transport = row["transport"].as_str().unwrap_or("stdio");
    lines.push(format!("Transport: {transport}"));
    if let Some(url) = row["url"].as_str() {
        lines.push(format!("URL: {url}"));
    } else {
        let mut command = vec![text(row, "command").to_owned()];
        command.extend(
            list(row, "args")
                .iter()
                .filter_map(Value::as_str)
                .map(str::to_owned),
        );
        let command = command.join(" ");
        if !command.trim().is_empty() {
            lines.push(format!("Command: {command}"));
        }
    }
    let source = value_text(&row["source"]);
    if !source.is_empty() {
        lines.push(format!("Source: {source}"));
    }
    if let Some(error) = row["error"].as_str().filter(|s| !s.is_empty()) {
        lines.push(format!("Error: {error}"));
    }
    lines
}

/// Split a typed command line with the reference form's quote rules. Backslashes are literal.
pub fn tokenize(line: &str) -> Vec<String> {
    let mut out = Vec::new();
    let mut word = String::new();
    let mut quote = None;
    for c in line.chars() {
        match quote {
            Some(mark) if mark == c => quote = None,
            Some(_) => word.push(c),
            None if matches!(c, '\'' | '"') => quote = Some(c),
            None if c.is_whitespace() => {
                if !word.is_empty() {
                    out.push(std::mem::take(&mut word));
                }
            }
            None => word.push(c),
        }
    }
    if !word.is_empty() {
        out.push(word);
    }
    out
}

pub fn pairs(text: &str) -> serde_json::Map<String, Value> {
    text.split([',', '\n'])
        .filter_map(|row| {
            let (key, value) = row.trim().split_once('=')?;
            let key = key.trim();
            (!key.is_empty()).then(|| (key.to_owned(), Value::String(value.trim().into())))
        })
        .collect()
}

#[derive(Clone)]
pub struct Form {
    pub transport: String,
    pub command_line: String,
    pub cwd: String,
    pub url: String,
    pub env: String,
    pub headers: serde_json::Map<String, Value>,
    pub bearer: String,
    pub timeout_ms: String,
    pub enabled: bool,
}

impl Default for Form {
    fn default() -> Self {
        Self {
            transport: "stdio".into(),
            command_line: String::new(),
            cwd: String::new(),
            url: String::new(),
            env: String::new(),
            headers: Default::default(),
            bearer: String::new(),
            timeout_ms: String::new(),
            enabled: true,
        }
    }
}

impl Form {
    pub fn from_row(row: &Value) -> Self {
        use super::{
            catalog::{text, value_text},
            presets::list,
        };
        let mut command = vec![text(row, "command")];
        command.extend(list(row, "args").iter().filter_map(Value::as_str));
        let env = row["env"]
            .as_object()
            .into_iter()
            .flatten()
            .map(|(k, v)| format!("{k}={}", value_text(v)))
            .collect::<Vec<_>>()
            .join(", ");
        Self {
            transport: row["transport"].as_str().unwrap_or("stdio").into(),
            command_line: command.join(" "),
            cwd: text(row, "cwd").into(),
            url: text(row, "url").into(),
            env,
            timeout_ms: value_text(&row["timeout_ms"]),
            enabled: row["enabled"].as_bool().unwrap_or(true),
            ..Self::default()
        }
    }

    pub fn spec(&self, name: &str) -> Result<Value, &'static str> {
        use serde_json::json;
        if name.trim().is_empty() {
            return Err("A server name is required.");
        }
        let is_remote = !matches!(self.transport.as_str(), "" | "stdio");
        let transport = if is_remote { &self.transport } else { "stdio" };
        let mut spec = json!({"transport":transport,"enabled":self.enabled});
        if is_remote {
            let url = self.url.trim();
            if url.is_empty() {
                return Err("An HTTP server needs a URL.");
            }
            spec["url"] = json!(url);
            let mut headers = self.headers.clone();
            if !self.bearer.trim().is_empty() {
                headers.retain(|name, _| !name.eq_ignore_ascii_case("authorization"));
                headers.insert(
                    "Authorization".into(),
                    json!(format!("Bearer {}", self.bearer)),
                );
            }
            if !headers.is_empty() {
                spec["headers"] = Value::Object(headers);
            }
        } else {
            let argv = tokenize(&self.command_line);
            let Some((cmd, args)) = argv.split_first() else {
                return Err("A stdio server needs a command to run.");
            };
            spec["command"] = json!(cmd);
            spec["args"] = json!(args);
            if !self.cwd.trim().is_empty() {
                spec["cwd"] = json!(self.cwd.trim());
            }
            let env = pairs(&self.env);
            if !env.is_empty() {
                spec["env"] = Value::Object(env);
            }
        }
        if let Ok(timeout) = self.timeout_ms.trim().parse::<i64>() {
            spec["timeout_ms"] = json!(timeout);
        }
        Ok(spec)
    }
}

pub fn section(servers: Option<&Value>, error: Option<&str>, scoped: bool) -> Vec<super::Row> {
    use super::{Button, Kind, Row, catalog::text, presets::list};
    let mut header = Row::new(Kind::Section, "mcp", "MCP servers");
    header.button = Some(Button {
        id: "mcp-add".into(),
        label: "Add".into(),
        description: "Register a new MCP server with the gateway.".into(),
    });
    let mut rows = vec![header];
    if let Some(servers) = servers {
        for server in list(servers, "servers") {
            let name = text(server, "name");
            let mut row = Row::new(Kind::Mcp, name, name);
            row.data = server.clone();
            if scoped && row.data["source"] != "global" {
                row.data["is_scoped"] = Value::Bool(true);
            }
            row.description = status(server);
            if let Some(data) = row.data.as_object_mut() {
                for field in ["headers", "env", "bearer_token"] {
                    data.remove(field);
                }
            }
            rows.push(row);
        }
    }
    if let Some(error) = error {
        let mut row = Row::new(Kind::Info, "", "MCP unavailable");
        row.description = error.into();
        row.bad = true;
        rows.push(row);
    } else if servers.is_none() {
        let mut row = Row::new(Kind::Info, "", "Loading MCP servers…");
        row.description = "Reading them from the gateway".into();
        rows.push(row);
    }
    rows
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn transport_forms_keep_args_and_do_not_resend_redacted_headers() {
        let form = Form {
            command_line: "tool --path 'two words'".into(),
            env: "A=x=y, B=z".into(),
            timeout_ms: "1200".into(),
            ..Form::default()
        };
        let spec = form.spec("srv").unwrap();
        assert_eq!(spec["args"], json!(["--path", "two words"]));
        assert_eq!(spec["env"]["A"], "x=y");
        assert_eq!(spec["timeout_ms"], 1200);
        assert!(form.spec("").is_err());
        let row = json!({"name":"srv","transport":"streamable_http","url":"https://mcp.test/","header_names":["Authorization"]});
        let mut form = Form::from_row(&row);
        assert!(form.spec("srv").unwrap().get("headers").is_none());
        form.headers = pairs("authorization=ignored, Test=value");
        form.bearer = "test-token".into();
        let spec = form.spec("srv").unwrap();
        assert_eq!(
            spec["headers"],
            json!({"Authorization":"Bearer test-token","Test":"value"})
        );
        assert!(spec.get("command").is_none());
    }

    #[test]
    fn killed_and_disabled_are_distinct_and_action_groups_stay_ordered() {
        let server = json!({"enabled":true,"is_killed":true,"is_connected":true,"tools":1,"url":"https://mcp.test/","is_managed":true});
        assert_eq!(status(&server), "killed · 1 tool · needs sign-in");
        assert!(!server_on(&server));
        assert_eq!(
            actions(&server).iter().map(|a| a.key).collect::<String>(),
            "sdcxav"
        );
        let row = json!({"enabled":true,"url":"https://mcp.test/","source":"global","is_managed":true,"header_names":["AUTHORIZATION"]});
        assert!(server_on(&row));
        assert!(!oauth_applicable(&row));
        assert_eq!(
            actions(&row).iter().map(|a| a.key).collect::<String>(),
            "dcv"
        );
    }
}
