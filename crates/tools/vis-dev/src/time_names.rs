//! Refuse wire time names that break the naming rule.
//!
//! Wire, JSON and stored durations end `_ms`; instants end `_at`. Both are
//! integer milliseconds. Only `timeout` and `reply_timeout` carry seconds, as a
//! float that a model or a person typed.
use std::path::Path;

use serde_json::Value;

use crate::openapi;

/// Suffixes that name a unit other than integer milliseconds.
const UNIT_SUFFIXES: &[&str] = &["_at_ms", "_s", "_sec", "_secs", "_seconds"];
/// Last words of a name that hold a time.
const TIME_WORDS: &[&str] = &[
    "timeout", "since", "idle", "uptime", "elapsed", "duration", "deadline", "ttl", "interval",
    "delay", "expires", "expiry",
];
/// Names that carry seconds as a float, as a model or a person typed them.
const TYPED_SECONDS: &[&str] = &["timeout", "reply_timeout"];
const RULE: &str = "Name a duration *_ms and an instant *_at, both in integer milliseconds.";

/// Check the property names of every schema in `contract/schema`.
pub(crate) fn check(root: &Path) -> std::io::Result<()> {
    let mut names: Vec<_> = std::fs::read_dir(root.join("contract/schema"))?
        .filter_map(|row| row.ok()?.file_name().into_string().ok())
        .filter_map(|name| name.strip_suffix(".json").map(str::to_owned))
        .collect();
    names.sort();
    let mut problems = Vec::new();
    for name in names {
        let schema = openapi::read_schema(root, &name);
        walk(&schema, &format!("{name}.json#"), &mut problems);
    }
    if problems.is_empty() {
        Ok(())
    } else {
        Err(std::io::Error::other(problems.join("\n")))
    }
}

fn walk(node: &Value, at: &str, problems: &mut Vec<String>) {
    match node {
        Value::Object(map) => {
            check_properties(map.get("properties"), at, problems);
            for (key, child) in map {
                walk(child, &format!("{at}/{key}"), problems);
            }
        }
        Value::Array(items) => {
            for (index, child) in items.iter().enumerate() {
                walk(child, &format!("{at}/{index}"), problems);
            }
        }
        Value::Null | Value::Bool(_) | Value::Number(_) | Value::String(_) => {}
    }
}

/// Record a problem for each badly named property of one schema object.
fn check_properties(properties: Option<&Value>, at: &str, problems: &mut Vec<String>) {
    let Some(Value::Object(properties)) = properties else {
        return;
    };
    for (key, schema) in properties {
        if let Some(why) = problem(key, schema) {
            problems.push(format!("{at}/properties/{key}: {why}"));
        }
    }
}

/// The JSON types a property schema allows, through `anyOf` and `oneOf`.
fn types(schema: &Value) -> Vec<&str> {
    let mut found: Vec<&str> = match schema.get("type") {
        Some(Value::String(kind)) => vec![kind.as_str()],
        Some(Value::Array(kinds)) => kinds.iter().filter_map(Value::as_str).collect(),
        _ => Vec::new(),
    };
    for key in ["anyOf", "oneOf"] {
        if let Some(Value::Array(options)) = schema.get(key) {
            found.extend(options.iter().flat_map(types));
        }
    }
    found
}

/// Why the property `key` breaks the time naming rule, or None when it follows it.
fn problem(key: &str, schema: &Value) -> Option<String> {
    if let Some(suffix) = UNIT_SUFFIXES
        .iter()
        .find(|suffix| key.len() > suffix.len() && key.ends_with(*suffix))
    {
        return Some(format!("{key} ends {suffix}. {RULE}"));
    }
    let word = key.rsplit('_').next().unwrap_or(key);
    if !TIME_WORDS.contains(&word) {
        return None;
    }
    let kinds = types(schema);
    // A revision, a version or a flag holds no time.
    if !kinds.is_empty()
        && kinds
            .iter()
            .all(|kind| matches!(*kind, "string" | "boolean" | "null"))
    {
        return None;
    }
    if TYPED_SECONDS.contains(&key) && kinds.contains(&"number") && !kinds.contains(&"integer") {
        return None;
    }
    Some(format!(
        "{key} has no unit. {RULE} Only timeout and reply_timeout take seconds, as a float."
    ))
}

#[cfg(test)]
mod tests {
    use serde_json::json;

    use super::problem;

    #[test]
    fn unit_suffixes_and_bare_times_are_refused() {
        for (key, schema) in [
            ("expires_at_ms", json!({"type": "integer"})),
            ("timeout_secs", json!({"type": "integer"})),
            ("idle_s", json!({"type": "integer"})),
            ("timeout", json!({"type": "integer"})),
            (
                "owner_turn_wait_timeout",
                json!({"type": ["integer", "null"]}),
            ),
            ("since", json!({"type": "integer"})),
            ("uptime", json!({"$ref": "#/$defs/count"})),
        ] {
            assert!(
                problem(key, &schema).is_some_and(|why| why.contains(key)),
                "{key}"
            );
        }
    }

    #[test]
    fn milliseconds_instants_seconds_and_non_times_pass() {
        for (key, schema) in [
            ("timeout_ms", json!({"type": "integer"})),
            ("busy_started_at", json!({"type": "integer"})),
            (
                "timeout",
                json!({"anyOf": [{"type": "number"}, {"type": "null"}]}),
            ),
            ("reply_timeout", json!({"type": "number"})),
            ("since", json!({"type": "string"})),
            ("is_timeout", json!({"type": "boolean"})),
            ("status", json!({"type": "string"})),
        ] {
            assert_eq!(problem(key, &schema), None, "{key}");
        }
    }

    #[test]
    fn contract_schemas_follow_the_rule() {
        let here = std::env::current_dir().unwrap();
        let root = here
            .ancestors()
            .find(|dir| {
                std::fs::read_to_string(dir.join("Cargo.toml"))
                    .is_ok_and(|text| text.contains("[workspace]"))
            })
            .unwrap();
        super::check(root).unwrap();
    }
}
