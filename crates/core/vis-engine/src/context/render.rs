//! Last mile only. Never recover state from a rendered line.
use super::Fields;
use serde_json::Value;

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

fn append_owner(out: &mut String, buffer: &mut [u8], name: &str, value: &Value) -> Option<()> {
    use std::{fmt::Write as _, io::Write as _};

    let capacity = buffer.len();
    let mut dst = &mut *buffer;
    serde_json::to_writer(&mut dst, name).ok()?;
    dst.write_all(b":").ok()?;
    serde_json::to_writer(&mut dst, value).ok()?;
    let written = capacity.checked_sub(dst.len())?;
    let entry = std::str::from_utf8(buffer.get(..written)?).ok()?;
    for c in entry.chars() {
        if c.is_control() || matches!(c, '\u{2028}' | '\u{2029}') {
            write!(out, "\\u{:04x}", u32::from(c)).ok()?;
        } else {
            out.push(c);
        }
    }
    Some(())
}

// Keep complete owners only. A large value must not crowd out later small ones.
fn extension_summary(owners: &Fields) -> String {
    let mut buffer = [0; 4096];
    let mut out = String::from("extensions: {");
    let mut omitted = 0_usize;
    let mut comma = "";
    for (name, value) in owners {
        let start = out.len();
        out.push_str(comma);
        // Reserve room for the closing brace and omission count.
        if append_owner(&mut out, &mut buffer, name, value).is_none()
            || out.len() > buffer.len().saturating_sub(32)
        {
            out.truncate(start);
            omitted = omitted.saturating_add(1);
            continue;
        }
        comma = ",";
    }
    out.push('}');
    if omitted != 0 {
        return format!("{out} ({omitted} omitted)");
    }
    out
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

fn agent_and_access(fields: &Fields, parts: &mut Vec<String>) {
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
                _ => facts(parts, key, value),
            }
        }
    }
}

pub fn session_snapshot(fields: &Fields, intro: Option<&str>) -> Option<String> {
    let mut parts = Vec::new();
    environment(fields, &mut parts);
    agent_and_access(fields, &mut parts);
    for (name, value) in fields {
        if name == "extensions" {
            if let Some(owners) = value.as_object().filter(|owners| !owners.is_empty()) {
                parts.push(extension_summary(owners));
            }
            continue;
        }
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

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn escaped_owner_over_budget_leaves_no_separator() {
        let owners = Fields::from_iter([
            ("a".into(), json!(1)),
            ("b".into(), json!("\u{2029}".repeat(700))),
            ("c".into(), json!("\u{85}")),
        ]);
        assert_eq!(
            extension_summary(&owners),
            r#"extensions: {"a":1,"c":"\u0085"} (1 omitted)"#
        );
    }

    #[test]
    fn agent_and_access_follow_environment_before_goal() {
        let fields = Fields::from_iter([
            ("agent".into(), json!({"role":"worker","interactive":false})),
            (
                "access".into(),
                json!({"is_jailed":true,"changes_require":"approval"}),
            ),
            ("root".into(), json!("/repo")),
            ("goal_status".into(), json!("active")),
        ]);
        assert_eq!(
            session_snapshot(&fields, Some("Here:")).as_deref(),
            Some("Here: /repo · worker · non-interactive · jailed\nGoal: active")
        );
    }

    #[test]
    fn extension_paths_and_array_items_stay_distinct() {
        let facts = json!({"a.b":{"c":[1,"1",{},[]]}, "a":{"b.c":"line\nnext\u{2028}end"}});
        let fields = Fields::from_iter([("extensions".into(), facts.clone())]);
        let line = session_snapshot(&fields, None).unwrap();
        let body = line.strip_prefix("Context: extensions: ").unwrap();
        assert!(!body.contains(['\n', '\u{2028}']));
        assert_eq!(serde_json::from_str::<Value>(body).unwrap(), facts);
    }

    #[test]
    fn large_owner_does_not_hide_small_owner_or_change_runtime_facts() {
        let large = "🦀".repeat(8192);
        let fields = Fields::from_iter([(
            "extensions".into(),
            json!({
                "big":{"text": large}, "small":{"ok":true}
            }),
        )]);
        let line = session_snapshot(&fields, None).unwrap();
        assert!(line.len() <= "Context: ".len() + 4096);
        assert!(line.contains(r#""small":{"ok":true}"#));
        assert!(line.contains("1 omitted"));
        assert_eq!(fields["extensions"]["big"]["text"], large);
    }
}
