//! The `contract-problems` service: the fault lines of a value against a contract schema,
//! rendered from the message table of `common.json` one line for each message.

use crate::host::extensions::package::gateway_call::given;
use serde::{Deserialize, de::DeserializeOwned};
use serde_json::{Map, Value, json};
use std::{
    collections::{BTreeMap, BTreeSet},
    sync::LazyLock,
};
use vis_schema::Problem;

/// The identity and the definitions of a schema document.
#[derive(Deserialize)]
struct Head {
    #[serde(rename = "$id")]
    id: String,
    #[serde(rename = "$defs", default)]
    defs: Map<String, Value>,
}

struct Document {
    head: Head,
    schema: Value,
}

/// `x-vis-error-messages` of `common.json`.
#[derive(Deserialize)]
struct Messages {
    line: String,
    blank: String,
    blank_pattern: String,
    default: String,
    most_name_chars: usize,
    keywords: BTreeMap<String, String>,
}

#[derive(Deserialize)]
struct Common {
    #[serde(rename = "x-vis-error-messages")]
    messages: Messages,
}

#[expect(
    clippy::expect_used,
    reason = "the build embeds these schemas and the tests read them"
)]
static DOCUMENTS: LazyLock<BTreeMap<String, Document>> = LazyLock::new(|| {
    let body = vis_codec::compression::decompress(
        include_bytes!("contracts.gen.json.zst"),
        8 * 1024 * 1024,
    )
    .expect("valid generated contract schemas");
    let schemas: BTreeMap<String, Value> =
        serde_json::from_slice(&body).expect("valid generated contract schema JSON");
    let documents = schemas.into_iter().map(|(name, schema)| {
        let head = Head::deserialize(&schema).expect("a contract schema has an id");
        (name, Document { head, schema })
    });
    documents.collect()
});

static MESSAGES: LazyLock<Messages> = LazyLock::new(|| document::<Common>("common").messages);

/// The parts of an embedded schema document that `T` reads.
#[expect(
    clippy::expect_used,
    reason = "the build embeds these schemas and the tests read them"
)]
pub(super) fn document<T: DeserializeOwned>(name: &str) -> T {
    let document = DOCUMENTS.get(name).expect("an embedded contract schema");
    T::deserialize(&document.schema).expect("a contract schema of the known shape")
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
    let schema = if definition == "#" {
        document.schema.clone()
    } else if document.head.defs.contains_key(definition) {
        json!({"$ref": format!("{}#/$defs/{definition}", document.head.id)})
    } else {
        return Err(unknown());
    };
    // The common schema and the documents that this one refers to.
    let mut names = BTreeSet::from(["common".to_owned(), name.to_owned()]);
    let mut todo = vec![document];
    while let Some(doc) = todo.pop() {
        let mut refs = Vec::new();
        references(&doc.schema, &mut refs);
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
            Some((doc.head.id.as_str(), &doc.schema))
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

/// Fill the `{names}` of a message. A name without a value leaves nothing.
pub(super) fn render(template: &str, values: &[(&str, String)]) -> String {
    let mut out = String::new();
    let mut rest = template;
    while let Some((head, tail)) = rest.split_once('{') {
        out.push_str(head);
        match tail.split_once('}').filter(|(key, _)| {
            !key.is_empty() && key.bytes().all(|b| b.is_ascii_lowercase() || b == b'_')
        }) {
            Some((key, after)) => {
                let value = values.iter().find(|(name, _)| *name == key);
                out.push_str(value.map_or("", |(_, value)| value));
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
pub(super) fn text(value: &Value, none: &str) -> String {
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

fn clip(name: &str) -> String {
    name.chars().take(MESSAGES.most_name_chars).collect()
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

/// The parameters of a problem that a message can show.
#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
struct Params {
    missing_property: Value,
    additional_property: Value,
    pattern: Value,
    limit: Option<Value>,
    allowed_values: Option<Vec<Value>>,
    #[serde(deserialize_with = "given")]
    allowed_value: Option<Value>,
    r#type: Value,
    format: Value,
}

fn error_line(value: &Value, error: &Problem) -> String {
    let messages = &*MESSAGES;
    let keyword = error.keyword.as_str();
    let params = Params::deserialize(&*error.params).unwrap_or_default();
    let template = messages.keywords.get(keyword).unwrap_or(&messages.default);
    let property = |name| render(template, &[("property", clip(&text(name, "")))]);
    let message = match keyword {
        "required" => property(&params.missing_property),
        "additionalProperties" => property(&params.additional_property),
        "pattern" if params.pattern == messages.blank_pattern.as_str() => messages.blank.clone(),
        "pattern" => template.clone(),
        _ => {
            let instance = value.pointer(&error.instance_path).unwrap_or(&Value::Null);
            render(template, &params.shown(keyword, instance))
        }
    };
    let path = Some(error.instance_path.as_str()).filter(|path| !path.trim().is_empty());
    render(
        &messages.line,
        &[
            ("path", path.unwrap_or("/").into()),
            ("message", message),
            ("rule", keyword.into()),
        ],
    )
}

impl Params {
    fn shown(&self, keyword: &str, instance: &Value) -> Vec<(&'static str, String)> {
        let expected = match &self.r#type {
            Value::Array(all) => {
                let names: Vec<_> = all.iter().filter_map(Value::as_str).collect();
                names.join(" or ")
            }
            other => text(other, ""),
        };
        let mut values = vec![
            ("expected", expected),
            ("actual", json_type(instance).into()),
            ("rule", keyword.into()),
            ("format", text(&self.format, "")),
        ];
        if let Some(limit) = &self.limit {
            values.push(("limit", text(limit, "null")));
        }
        if let Some(all) = &self.allowed_values {
            let all: Vec<_> = all.iter().map(|value| text(value, "null")).collect();
            values.push(("allowed", all.join(", ")));
        } else if let Some(one) = &self.allowed_value {
            values.push(("allowed", text(one, "null")));
        }
        match instance {
            Value::String(text) => values.push(("count", text.chars().count().to_string())),
            Value::Array(items) => values.push(("count", items.len().to_string())),
            _ => {}
        }
        values
    }
}

/// The distinct sorted lines. A failed `oneOf` gives the faults of the one branch whose
/// discriminator `const` holds; without one such branch it is one line without them.
#[expect(
    clippy::indexing_slicing,
    reason = "every index comes from 0..errors.len()"
)]
fn lines(errors: &[Problem], value: &Value) -> Vec<String> {
    let mut order: Vec<usize> = (0..errors.len()).collect();
    order.sort_by_key(|&i| errors[i].schema_path.len());
    let mut dropped = BTreeSet::new();
    for &i in &order {
        if errors[i].keyword != "oneOf" || dropped.contains(&i) {
            continue;
        }
        let prefix = format!("{}/", errors[i].schema_path);
        let mut branches = BTreeMap::<&str, Vec<usize>>::new();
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
}
