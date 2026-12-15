//! Last mile only. Never recover state from a rendered line.
use super::Fields;
use serde_json::Value;
use vis_gateway_core::services::ShellUpdate;

pub const SHELL_UPDATE_HEADER: &str = "Shell · ";

// A command or a fact must not add another prompt line.
pub fn inline(text: &str) -> String {
    let mut out = String::with_capacity(text.len());
    for c in text.chars() {
        if c.is_control() || matches!(c, '\u{2028}' | '\u{2029}') {
            out.extend(c.escape_default());
        } else {
            out.push(c);
        }
    }
    out
}

fn text<'a>(fields: &'a Fields, key: &str) -> Option<&'a str> {
    fields.get(key)?.as_str().filter(|v| !v.is_empty())
}

fn facts(rows: &mut Vec<String>, name: &str, value: &Value) {
    match value {
        Value::Object(map) => {
            for (key, child) in map {
                facts(rows, &format!("{name}.{}", inline(key)), child);
            }
        }
        Value::Array(values) => {
            for item in values {
                facts(rows, name, item);
            }
        }
        Value::String(s) => rows.push(format!("{name}: {}", inline(s))),
        Value::Null | Value::Bool(_) | Value::Number(_) => rows.push(format!("{name}: {value}")),
    }
}

fn environment(fields: &Fields, parts: &mut Vec<String>) {
    if let Some(root) = text(fields, "root") {
        parts.push(inline(root));
    }
    if let Some(env) = fields.get("env") {
        for path in ["/host/os", "/host/shell", "/project/primary_language"] {
            if let Some(name) = env.pointer(path).and_then(Value::as_str) {
                parts.push(match name {
                    "macos" => "macOS".into(),
                    "rust" => "Rust".into(),
                    _ => inline(name),
                });
            }
        }
        if let Some(kind) = env.pointer("/project/kind").and_then(Value::as_str) {
            parts.push(inline(kind));
        }
    }
    if let Some(kind) = fields
        .get("vc")
        .and_then(|v| v.get("kind"))
        .and_then(Value::as_str)
        .filter(|k| *k != "none")
    {
        parts.push(inline(kind));
    }
}

pub fn session_snapshot(fields: &Fields, intro: Option<&str>) -> Option<String> {
    let mut parts = Vec::new();
    environment(fields, &mut parts);
    if let Some(agent) = fields.get("agent").and_then(Value::as_object) {
        if let Some(role) = text(agent, "role").filter(|r| *r != "leader") {
            parts.push(inline(role));
        }
        if agent.get("interactive").and_then(Value::as_bool) == Some(false) {
            parts.push("non-interactive".into());
        }
    }
    if let Some(access) = fields.get("access").and_then(Value::as_object) {
        for (key, value) in access {
            match key.as_str() {
                "is_jailed" if value == true => parts.push("jailed".into()),
                "changes_require" | "is_jailed" => (),
                _ => facts(&mut parts, key, value),
            }
        }
    }
    for (name, value) in fields {
        if !matches!(
            name.as_str(),
            "root"
                | "vc"
                | "agent"
                | "council"
                | "env"
                | "access"
                | "goal_status"
                | "goal_objective"
        ) {
            facts(&mut parts, &inline(name), value);
        }
    }
    let mut lines = Vec::new();
    if !parts.is_empty() {
        lines.push(format!(
            "{} {}",
            intro.unwrap_or("Context:"),
            parts.join(" · ")
        ));
    }
    if let Some(status) = text(fields, "goal_status") {
        let mut line = format!("Goal: {}", inline(status));
        if let Some(objective) = text(fields, "goal_objective") {
            line.push_str(" · ");
            line.push_str(&inline(objective));
        }
        lines.push(line);
    }
    (!lines.is_empty()).then(|| lines.join("\n"))
}

fn idle(row: &Value) -> u64 {
    let seconds = row
        .get("idle_s")
        .and_then(Value::as_u64)
        .unwrap_or_default();
    [1800, 600, 300, 120, 60, 30]
        .into_iter()
        .find(|&n| seconds >= n)
        .unwrap_or_default()
}

fn running(id: &str, row: &Value, old: Option<&Value>) -> Option<String> {
    if id == "_more" {
        let count = row.get("count")?;
        return (old.and_then(|v| v.get("count")) != Some(count))
            .then(|| format!("{count} more running"));
    }
    let mut parts = Vec::new();
    if let Some(cmd) = row.get("command").and_then(Value::as_str)
        && old.and_then(|v| v.get("command")).and_then(Value::as_str) != Some(cmd)
    {
        parts.push(inline(cmd));
    }
    let seconds = idle(row);
    if seconds != old.map_or(0, idle) {
        parts.push(if seconds == 0 {
            "active".into()
        } else {
            format!("idle {seconds}s")
        });
    }
    if old.is_none() && parts.is_empty() {
        parts.push("running".into());
    }
    (!parts.is_empty()).then(|| format!("{id}: {}", parts.join(" · ")))
}

/// The host keeps the structured sent rows. A reset supersedes older rows.
pub fn shell_update(update: &ShellUpdate, rebase: bool, reset: bool) -> Option<String> {
    let mut lines = Vec::new();
    // When the display window moves, a hidden task is not a removed task.
    let window_changed = (update.previous.contains_key("_more")
        || update.shells.contains_key("_more"))
        && update.previous.keys().ne(update.shells.keys());
    let replace = reset || window_changed || (rebase && !update.shells.is_empty());
    for (id, row) in &update.shells {
        let old = if replace {
            None
        } else {
            update.previous.get(id)
        };
        if let Some(line) = running(id, row, old) {
            lines.push(line);
        }
    }
    if replace {
        let state = if lines.is_empty() {
            "none running".into()
        } else {
            format!("running: {}", lines.join("; "))
        };
        lines = vec![state];
    } else {
        for id in update.previous.keys() {
            if !update.shells.contains_key(id) && !update.finished.contains_key(id) {
                lines.push(format!("{id}: removed"));
            }
        }
    }
    for (id, row) in &update.finished {
        let mut line = format!("{id}: finished");
        if let Some(exit) = row.get("exit").and_then(Value::as_i64) {
            line.push_str(&format!(" · exit {exit}"));
        }
        lines.push(line);
    }
    (!lines.is_empty()).then(|| format!("{SHELL_UPDATE_HEADER}{}", lines.join("; ")))
}
