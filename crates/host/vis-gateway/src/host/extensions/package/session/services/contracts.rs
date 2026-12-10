//! The `contract-problems` service: the fault lines of a value against a contract schema,
//! rendered from the message table of `common.json` one line for each message.

use serde_json::{Map, Value, json};
use std::{collections::BTreeSet, sync::LazyLock};

#[expect(
    clippy::expect_used,
    reason = "the build embeds these schemas and the tests read them"
)]
static DOCUMENTS: LazyLock<Map<String, Value>> = LazyLock::new(|| {
    let body = vis_codec::compression::decompress(
        include_bytes!("contracts.gen.json.zst"),
        8 * 1024 * 1024,
    )
    .expect("valid generated contract schemas");
    serde_json::from_slice(&body).expect("valid generated contract schema JSON")
});

pub(super) fn document(name: &str) -> Option<&'static Value> {
    DOCUMENTS.get(name)
}

fn table() -> &'static Value {
    &DOCUMENTS["common"]["x-vis-error-messages"]
}

/// The sorted fault lines of `value`, or the refusal text for an unknown schema.
pub(in crate::host) fn problems(
    name: &str,
    definition: &str,
    value: &Value,
) -> Result<Vec<String>, String> {
    let unknown = || "Unknown contract schema.".to_owned();
    let mut chars = name.chars();
    if !chars.next().is_some_and(|c| c.is_ascii_lowercase())
        || !chars.all(|c| c.is_ascii_lowercase() || c.is_ascii_digit() || c == '_' || c == '-')
    {
        return Err(unknown());
    }
    let document = DOCUMENTS.get(name).ok_or_else(unknown)?;
    let id = document["$id"].as_str().ok_or_else(unknown)?;
    // Runtimes pinned before the Shell rename still ask for the old names.
    let definition = definition.strip_suffix("bash_log_page").map_or_else(
        || definition.replacen("sdk_bash", "sdk_shell", 1),
        |_| "shell_log_page".into(),
    );
    let definition = definition.as_str();
    let schema = if definition == "#" {
        document.clone()
    } else {
        document["$defs"].get(definition).ok_or_else(unknown)?;
        json!({"$ref": format!("{id}#/$defs/{definition}")})
    };
    // The common schema and the documents that this one refers to.
    let mut names = BTreeSet::from(["common".to_owned(), name.to_owned()]);
    let mut todo = vec![document];
    while let Some(doc) = todo.pop() {
        let mut refs = Vec::new();
        references(doc, &mut refs);
        for target in refs {
            let file = target.rsplit('/').next().unwrap_or_default();
            if let Some(other) = file.strip_suffix(".json")
                && let Some(found) = DOCUMENTS.get(other)
                && names.insert(other.to_owned())
            {
                todo.push(found);
            }
        }
    }
    let registry: Vec<(&str, &Value)> = names
        .iter()
        .filter_map(|name| {
            let doc = DOCUMENTS.get(name)?;
            Some((doc["$id"].as_str()?, doc))
        })
        .collect();
    match vis_schema::validate_with_registry(&schema, value, &registry, true) {
        Ok(()) => Ok(vec![]),
        Err(errors) => Ok(lines(&errors, value)),
    }
}

/// The document part of each `$ref` that leaves its own document.
fn references<'a>(value: &'a Value, out: &mut Vec<&'a str>) {
    match value {
        Value::Object(map) => {
            for (key, child) in map {
                match (key.as_str(), child) {
                    ("$ref", Value::String(target)) => {
                        let document = target.split('#').next().unwrap_or_default();
                        if !document.is_empty() {
                            out.push(document);
                        }
                    }
                    _ => references(child, out),
                }
            }
        }
        Value::Array(rows) => rows.iter().for_each(|row| references(row, out)),
        _ => {}
    }
}

pub(super) fn render(template: &str, values: &Map<String, Value>) -> String {
    let mut out = String::new();
    let mut rest = template;
    while let Some((head, tail)) = rest.split_once('{') {
        out.push_str(head);
        match tail.split_once('}').filter(|(key, _)| {
            !key.is_empty() && key.bytes().all(|b| b.is_ascii_lowercase() || b == b'_')
        }) {
            Some((key, after)) => {
                out.push_str(&text(values.get(key).unwrap_or(&Value::Null), ""));
                rest = after;
            }
            None => {
                out.push('{');
                rest = tail;
            }
        }
    }
    out + rest
}

/// A value as the explanation prints it in a line; `none` for an absent value.
fn text(value: &Value, none: &str) -> String {
    match value {
        Value::Null => none.to_owned(),
        Value::String(s) => s.clone(),
        Value::Number(n) => match n.as_f64() {
            Some(f) if !n.is_i64() && !n.is_u64() && f == f.trunc() && f.abs() < 1e15 => {
                format!("{}", f as i64)
            }
            _ => n.to_string(),
        },
        other => other.to_string(),
    }
}

fn value_text(value: &Value) -> Value {
    Value::String(text(value, "null"))
}

fn clip(name: &str) -> String {
    let most = table()["most_name_chars"].as_u64().unwrap_or(64) as usize;
    name.chars().take(most).collect()
}

fn json_type(value: &Value) -> &'static str {
    match value {
        Value::Null => "null",
        Value::Bool(_) => "boolean",
        Value::Number(n) if n.is_i64() || n.is_u64() => "integer",
        Value::Number(_) => "number",
        Value::String(_) => "string",
        Value::Array(_) => "array",
        Value::Object(_) => "object",
    }
}

fn rule_line(path: &str, message: &str, rule: &str) -> String {
    let mut values = Map::new();
    values.insert(
        "path".into(),
        json!(if path.trim().is_empty() { "/" } else { path }),
    );
    values.insert("message".into(), json!(message));
    values.insert("rule".into(), json!(rule));
    render(table()["line"].as_str().unwrap_or_default(), &values)
}

fn error_line(value: &Value, error: &vis_schema::Problem) -> String {
    let table = table();
    let keywords = &table["keywords"];
    let keyword = error.keyword.as_str();
    let params = &error.params;
    let line = |message: String| rule_line(&error.instance_path, &message, keyword);
    let one = |key: &str, param: &str| {
        let mut values = Map::new();
        values.insert(key.into(), json!(clip(&text(&params[param], ""))));
        line(render(
            keywords[keyword].as_str().unwrap_or_default(),
            &values,
        ))
    };
    match keyword {
        "required" => one("property", "missingProperty"),
        "additionalProperties" => one("property", "additionalProperty"),
        "pattern" if params["pattern"] == table["blank_pattern"] => {
            line(table["blank"].as_str().unwrap_or_default().to_owned())
        }
        "pattern" => line(keywords[keyword].as_str().unwrap_or_default().to_owned()),
        _ => {
            let instance = value.pointer(&error.instance_path).unwrap_or(&Value::Null);
            let mut values = Map::new();
            if let Some(limit) = params.get("limit") {
                values.insert("limit".into(), value_text(limit));
            }
            if let Some(all) = params["allowedValues"].as_array() {
                let all: Vec<String> = all.iter().map(|v| text(v, "null")).collect();
                values.insert("allowed".into(), json!(all.join(", ")));
            } else if let Some(one) = params.get("allowedValue") {
                values.insert("allowed".into(), value_text(one));
            }
            let expected = match &params["type"] {
                Value::Array(all) => all
                    .iter()
                    .filter_map(Value::as_str)
                    .collect::<Vec<_>>()
                    .join(" or "),
                other => text(other, ""),
            };
            values.insert("expected".into(), json!(expected));
            values.insert("actual".into(), json!(json_type(instance)));
            match instance {
                Value::String(s) => values.insert("count".into(), json!(s.chars().count())),
                Value::Array(a) => values.insert("count".into(), json!(a.len())),
                _ => None,
            };
            values.insert("rule".into(), json!(keyword));
            values.insert("format".into(), params["format"].clone());
            let template = keywords[keyword]
                .as_str()
                .or(table["default"].as_str())
                .unwrap_or_default();
            line(render(template, &values))
        }
    }
}

/// The distinct sorted lines. A failed `oneOf` gives the faults of the one branch whose
/// discriminator `const` holds; without one such branch it is one line without them.
#[expect(
    clippy::indexing_slicing,
    reason = "every index comes from 0..errors.len()"
)]
fn lines(errors: &[vis_schema::Problem], value: &Value) -> Vec<String> {
    let mut order: Vec<usize> = (0..errors.len()).collect();
    order.sort_by_key(|&i| errors[i].schema_path.len());
    let mut dropped = BTreeSet::new();
    for &i in &order {
        if errors[i].keyword != "oneOf" || dropped.contains(&i) {
            continue;
        }
        let prefix = format!("{}/", errors[i].schema_path);
        let mut branches = std::collections::BTreeMap::<&str, Vec<usize>>::new();
        for (j, error) in errors.iter().enumerate() {
            if !dropped.contains(&j)
                && let Some(rest) = error.schema_path.strip_prefix(&prefix)
            {
                branches
                    .entry(rest.split('/').next().unwrap_or_default())
                    .or_default()
                    .push(j);
            }
        }
        let held = |branch: &str, faults: &[usize]| {
            !faults.iter().any(|&j| {
                let error = &errors[j];
                error.keyword == "const"
                    && error
                        .schema_path
                        .strip_prefix(&format!("{prefix}{branch}/properties/"))
                        .and_then(|rest| rest.strip_suffix("/const"))
                        .is_some_and(|name| !name.is_empty() && !name.contains('/'))
            })
        };
        let chosen: Vec<&str> = branches
            .iter()
            .filter(|(branch, faults)| held(branch, faults))
            .map(|(branch, _)| *branch)
            .collect();
        if let [chosen] = chosen.as_slice() {
            dropped.insert(i);
            for (branch, faults) in &branches {
                if branch != chosen {
                    dropped.extend(faults);
                }
            }
        } else {
            dropped.extend(branches.values().flatten());
        }
    }
    let lines: BTreeSet<String> = errors
        .iter()
        .enumerate()
        .filter(|(i, _)| !dropped.contains(i))
        .map(|(_, error)| error_line(value, error))
        .collect();
    lines.into_iter().collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn an_sdk_shell_request_is_checked_against_the_gateway_contract() {
        let valid = json!({"command": "true", "id": null, "allow_read_write": ["/tmp/x"]});
        assert_eq!(problems("gateway", "sdk_shell_request", &valid), Ok(vec![]));
        let lines = problems("gateway", "sdk_shell_request", &json!({"id": null})).unwrap();
        assert!(
            lines
                .iter()
                .any(|line| line == "/ - missing required property \"command\" (required)"),
            "{lines:?}"
        );
        let bad = json!({"command": 1, "id": null, "allow_read_write": []});
        let lines = problems("gateway", "sdk_shell_request", &bad).unwrap();
        assert!(
            lines
                .iter()
                .any(|line| line.starts_with("/command - expected string, got integer")),
            "{lines:?}"
        );
        for (name, definition) in [
            ("Gateway", "#"),
            ("gateway", "no_such_definition"),
            ("nothing", "#"),
        ] {
            assert_eq!(
                problems(name, definition, &valid),
                Err("Unknown contract schema.".into())
            );
        }
    }

    #[test]
    fn a_runtime_from_before_the_shell_rename_still_validates() {
        let valid = json!({"command": "true", "id": null, "allow_read_write": []});
        assert_eq!(problems("gateway", "sdk_bash_request", &valid), Ok(vec![]));
        let lines = problems("gateway", "sdk_bash_request", &json!({"id": null})).unwrap();
        assert!(!lines.is_empty(), "{lines:?}");
        for definition in [
            "sdk_bash",
            "sdk_bash_list",
            "sdk_bash_io",
            "sdk_bash_input",
            "bash_log_page",
        ] {
            assert_ne!(
                problems("gateway", definition, &json!({})),
                Err("Unknown contract schema.".into()),
                "{definition}"
            );
        }
    }
}
