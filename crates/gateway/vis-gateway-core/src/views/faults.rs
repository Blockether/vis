//! The fault lines of a node that breaks its component form, in the wording of
//! the contract message table. A line names a path, a rule and schema limits,
//! never a value that a person wrote.

use serde::Deserialize;
use serde_json::{Map, Value};
use std::collections::HashMap;
use vis_contract::foreign;

use super::materialize::{contract, definition_ok};

/// One failed rule: the path in the value, the keyword and its schema values.
struct Fault {
    path: String,
    keyword: &'static str,
    values: Map<String, Value>,
}

/// The message table of the contract, `x-vis-error-messages` in `common.json`.
#[derive(Deserialize)]
#[serde(default)]
struct Messages {
    most_shown: usize,
    most_name_chars: usize,
    line: String,
    node: String,
    more: String,
    blank: String,
    default: String,
    keywords: HashMap<String, String>,
}

impl Default for Messages {
    fn default() -> Self {
        Self {
            most_shown: 5,
            most_name_chars: 64,
            line: String::new(),
            node: String::new(),
            more: String::new(),
            blank: String::new(),
            default: String::new(),
            keywords: HashMap::new(),
        }
    }
}

fn messages(defs: &Value) -> Messages {
    defs.get("$messages").map(foreign::view).unwrap_or_default()
}

/// The sorted, distinct lines of node `node` against the form of its type. The
/// faults of a child belong to the child, which the caller checks on its own.
pub(super) fn node_lines(node: &Value) -> Vec<String> {
    contract(|defs| {
        let Some(form) = defs
            .pointer("/component/oneOf")
            .and_then(Value::as_array)
            .and_then(|forms| {
                forms
                    .iter()
                    .find(|form| form.pointer("/properties/type/const") == node.get("type"))
            })
        else {
            return Vec::new();
        };
        let mut faults = Vec::new();
        walk(form, node, defs, "", &mut faults);
        let messages = messages(defs);
        let mut lines: Vec<String> = faults
            .iter()
            .filter(|fault| !fault.path.starts_with("/children/"))
            .map(|fault| line(&messages, fault))
            .collect();
        lines.sort();
        lines.dedup();
        lines
    })
}

/// `node <id> <lines>`, with at most the shown number of lines.
pub(super) fn node_text(id: &str, lines: &[String]) -> String {
    contract(|defs| {
        let messages = messages(defs);
        let most = messages.most_shown;
        let mut joined = lines
            .iter()
            .take(most)
            .cloned()
            .collect::<Vec<_>>()
            .join("; ");
        let left = lines.len().saturating_sub(most);
        if left > 0 {
            let more = Map::from_iter([("count".into(), Value::from(left))]);
            joined = format!("{joined}; {}", render(&messages.more, &more));
        }
        let mut values = Map::new();
        values.insert("id".into(), Value::String(clip(&messages, id)));
        values.insert("lines".into(), Value::String(joined));
        render(&messages.node, &values)
    })
}

fn line(messages: &Messages, fault: &Fault) -> String {
    let message = if fault.keyword == "blank" {
        messages.blank.clone()
    } else {
        let template = messages
            .keywords
            .get(fault.keyword)
            .unwrap_or(&messages.default);
        let mut values = fault.values.clone();
        if let Some(Value::String(name)) = values.get_mut("property") {
            *name = clip(messages, name);
        }
        values.insert("rule".into(), Value::from(fault.keyword));
        render(template, &values)
    };
    let rule = if fault.keyword == "blank" {
        "pattern"
    } else {
        fault.keyword
    };
    let mut values = Map::new();
    let path = if fault.path.is_empty() {
        "/"
    } else {
        &fault.path
    };
    values.insert("path".into(), Value::from(path));
    values.insert("message".into(), Value::from(message));
    values.insert("rule".into(), Value::from(rule));
    render(&messages.line, &values)
}

fn render(template: &str, values: &Map<String, Value>) -> String {
    let mut out = String::new();
    let mut rest = template;
    while let Some((before, tail)) = rest.split_once('{') {
        out.push_str(before);
        match tail.split_once('}') {
            Some((key, after)) if key.bytes().all(|b| b.is_ascii_lowercase() || b == b'_') => {
                out.push_str(&text(values.get(key).unwrap_or(&Value::Null)));
                rest = after;
            }
            _ => {
                out.push('{');
                rest = tail;
            }
        }
    }
    out + rest
}

/// A value as the message table prints it; a whole number has no fraction.
fn text(value: &Value) -> String {
    match value {
        Value::Null => String::new(),
        Value::String(s) => s.clone(),
        Value::Number(n) => match n.as_f64() {
            #[expect(
                clippy::as_conversions,
                clippy::cast_possible_truncation,
                reason = "a whole number below 1e15 fits an i64 exactly"
            )]
            Some(f) if !n.is_i64() && !n.is_u64() && f == f.trunc() && f.abs() < 1e15 => {
                (f as i64).to_string()
            }
            _ => n.to_string(),
        },
        Value::Bool(_) | Value::Array(_) | Value::Object(_) => value.to_string(),
    }
}

fn clip(messages: &Messages, name: &str) -> String {
    name.chars().take(messages.most_name_chars).collect()
}

/// The JSON Schema type of `value`.
pub fn json_type(value: &Value) -> &'static str {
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

fn pointer(path: &str, key: &str) -> String {
    format!("{path}/{}", key.replace('~', "~0").replace('/', "~1"))
}

fn push(out: &mut Vec<Fault>, path: &str, keyword: &'static str, values: &[(&str, Value)]) {
    out.push(Fault {
        path: path.to_owned(),
        keyword,
        values: values
            .iter()
            .map(|(key, value)| ((*key).to_owned(), value.clone()))
            .collect(),
    });
}

fn typed(kind: &str, value: &Value) -> bool {
    match kind {
        "object" => value.is_object(),
        "array" => value.is_array(),
        "string" => value.is_string(),
        "boolean" => value.is_boolean(),
        "integer" => value.is_i64() || value.is_u64(),
        "number" => value.is_number(),
        "null" => value.is_null(),
        _ => true,
    }
}

/// The faults of `value` against `rule`, with the same rules as `definition_ok`.
fn walk(rule: &Value, value: &Value, defs: &Value, path: &str, out: &mut Vec<Fault>) {
    if rule.as_bool() == Some(false) {
        push(out, path, "false", &[]);
        return;
    }
    if reference(rule, value, defs, path, out) {
        return;
    }
    if let Some(forms) = rule.get("oneOf").and_then(Value::as_array) {
        one_of(forms, value, defs, path, out);
    }
    if rule
        .get("anyOf")
        .and_then(Value::as_array)
        .is_some_and(|forms| !forms.iter().any(|r| definition_ok(r, value, defs)))
    {
        push(out, path, "anyOf", &[]);
    }
    if !terms(rule, value, path, out) {
        return;
    }
    if let Some(fields) = value.as_object() {
        object(rule, fields, defs, path, out);
    }
    if let Some(items) = value.as_array() {
        array(rule, items, defs, path, out);
    }
    scalar_limits(rule, value, path, out);
    conditions(rule, value, defs, path, out);
}

/// Follow a `$ref`. True when the reference decided the faults of the value.
fn reference(rule: &Value, value: &Value, defs: &Value, path: &str, out: &mut Vec<Fault>) -> bool {
    let referred = rule.get("$ref").and_then(Value::as_str);
    if let Some(target) = referred.and_then(|r| r.strip_prefix("#/$defs")) {
        if let Some(rule) = defs.pointer(target) {
            walk(rule, value, defs, path, out);
        }
        return true;
    }
    if referred != Some("common.json#/$defs/non_blank_string") {
        return false;
    }
    match value.as_str() {
        None => type_fault(out, path, "string", value),
        Some(s) if s.trim_matches(|c| c <= ' ').is_empty() => push(out, path, "blank", &[]),
        Some(_) => {}
    }
    true
}

fn type_fault(out: &mut Vec<Fault>, path: &str, expected: &str, value: &Value) {
    push(
        out,
        path,
        "type",
        &[
            ("expected", Value::from(expected)),
            ("actual", Value::from(json_type(value))),
        ],
    );
}

/// The `const`, `enum` and `type` rules. False when the value has another type.
fn terms(rule: &Value, value: &Value, path: &str, out: &mut Vec<Fault>) -> bool {
    if let Some(expected) = rule.get("const")
        && expected != value
    {
        push(out, path, "const", &[("allowed", expected.clone())]);
    }
    if let Some(all) = rule.get("enum").and_then(Value::as_array)
        && !all.contains(value)
    {
        let allowed: Vec<String> = all.iter().map(text).collect();
        push(
            out,
            path,
            "enum",
            &[("allowed", Value::from(allowed.join(", ")))],
        );
    }
    let kind = rule.get("type");
    let kinds: Vec<&str> = kind.and_then(Value::as_str).map_or_else(
        || {
            kind.and_then(Value::as_array)
                .map(|all| all.iter().filter_map(Value::as_str).collect())
                .unwrap_or_default()
        },
        |kind| vec![kind],
    );
    if !kinds.is_empty() && !kinds.iter().any(|kind| typed(kind, value)) {
        type_fault(out, path, &kinds.join(" or "), value);
        return false;
    }
    true
}

fn scalar_limits(rule: &Value, value: &Value, path: &str, out: &mut Vec<Fault>) {
    if let Some(s) = value.as_str() {
        limit(rule, "minLength", s.chars().count(), path, out);
        limit(rule, "maxLength", s.chars().count(), path, out);
    }
    if let Some(n) = value.as_f64() {
        if let Some(bound) = rule.get("minimum")
            && bound.as_f64().is_some_and(|bound| n < bound)
        {
            push(out, path, "minimum", &[("limit", bound.clone())]);
        }
        if let Some(bound) = rule.get("maximum")
            && bound.as_f64().is_some_and(|bound| n > bound)
        {
            push(out, path, "maximum", &[("limit", bound.clone())]);
        }
    }
}

/// A size rule: `min*` needs at least the bound, `max*` at most.
fn limit(rule: &Value, keyword: &'static str, count: usize, path: &str, out: &mut Vec<Fault>) {
    let Some(bound) = rule.get(keyword).and_then(Value::as_u64) else {
        return;
    };
    let count = u64::try_from(count).unwrap_or(u64::MAX);
    let holds = if keyword.starts_with("min") {
        count >= bound
    } else {
        count <= bound
    };
    if !holds {
        push(
            out,
            path,
            keyword,
            &[("limit", Value::from(bound)), ("count", Value::from(count))],
        );
    }
}

fn object(
    rule: &Value,
    fields: &Map<String, Value>,
    defs: &Value,
    path: &str,
    out: &mut Vec<Fault>,
) {
    limit(rule, "minProperties", fields.len(), path, out);
    limit(rule, "maxProperties", fields.len(), path, out);
    let required = rule.get("required").and_then(Value::as_array);
    for key in required.into_iter().flatten() {
        if let Some(key) = key.as_str()
            && !fields.contains_key(key)
        {
            push(out, path, "required", &[("property", Value::from(key))]);
        }
    }
    for (key, child) in fields {
        let at = pointer(path, key);
        match rule.get("properties").and_then(|fields| fields.get(key)) {
            Some(rule) => walk(rule, child, defs, &at, out),
            None => match rule.get("additionalProperties") {
                Some(Value::Bool(false)) => {
                    push(
                        out,
                        path,
                        "additionalProperties",
                        &[("property", Value::from(key.as_str()))],
                    );
                }
                Some(rule) => walk(rule, child, defs, &at, out),
                None => {}
            },
        }
    }
}

fn array(rule: &Value, items: &[Value], defs: &Value, path: &str, out: &mut Vec<Fault>) {
    limit(rule, "minItems", items.len(), path, out);
    limit(rule, "maxItems", items.len(), path, out);
    if let Some(each) = rule.get("items") {
        for (i, item) in items.iter().enumerate() {
            walk(each, item, defs, &format!("{path}/{i}"), out);
        }
    }
    if rule.get("uniqueItems").and_then(Value::as_bool) == Some(true)
        && items
            .iter()
            .enumerate()
            .any(|(i, v)| items.iter().take(i).any(|seen| seen == v))
    {
        push(out, path, "uniqueItems", &[]);
    }
}

/// A failed `oneOf` gives the faults of the one form whose
/// discriminator `const` holds, or one line without the faults of its forms.
fn one_of(forms: &[Value], value: &Value, defs: &Value, path: &str, out: &mut Vec<Fault>) {
    if forms
        .iter()
        .filter(|r| definition_ok(r, value, defs))
        .take(2)
        .count()
        == 1
    {
        return;
    }
    let chosen: Vec<&Value> = forms
        .iter()
        .filter(|form| {
            let fields = form.get("properties").and_then(Value::as_object);
            fields.is_none_or(|fields| {
                fields.iter().all(|(key, field)| {
                    field
                        .get("const")
                        .is_none_or(|expected| value.get(key).is_none_or(|v| v == expected))
                })
            })
        })
        .collect();
    match chosen.as_slice() {
        [form] => walk(form, value, defs, path, out),
        _ => push(out, path, "oneOf", &[]),
    }
}

fn conditions(rule: &Value, value: &Value, defs: &Value, path: &str, out: &mut Vec<Fault>) {
    if let Some(cond) = rule.get("if") {
        let branch = if definition_ok(cond, value, defs) {
            rule.get("then")
        } else {
            rule.get("else")
        };
        if let Some(branch) = branch {
            walk(branch, value, defs, path, out);
        }
    }
    if rule
        .get("not")
        .is_some_and(|r| definition_ok(r, value, defs))
    {
        push(out, path, "not", &[]);
    }
    let all = rule.get("allOf").and_then(Value::as_array);
    for each in all.into_iter().flatten() {
        walk(each, value, defs, path, out);
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn a_node_refusal_names_the_path_and_rule_of_the_contract() {
        let node = json!({"id":"bad","type":"canvas","cards":[],"flow":"back"});
        let lines = node_lines(&node);
        assert_eq!(
            node_text("bad", &lines),
            "node bad /flow - the value is not one of auto, right, down (enum)"
        );
        let node = json!({"id":"b","type":"button","label":7,"extra":true});
        let text = node_text("b", &node_lines(&node));
        assert!(
            text.contains("/label - expected string, got integer (type)"),
            "{text}"
        );
        assert!(
            text.contains("/ - unknown property \"extra\" (additionalProperties)"),
            "{text}"
        );
    }

    #[test]
    fn a_node_refusal_shows_at_most_five_lines() {
        let lines: Vec<String> = (0..7).map(|i| format!("/{i} - x (type)")).collect();
        assert!(node_text("n", &lines).ends_with("/4 - x (type); and 2 more"));
    }
}

#[cfg(test)]
mod fixture {
    use super::*;

    fn find<'a>(nodes: &'a Value, id: &str) -> Option<&'a Value> {
        nodes.as_array()?.iter().find_map(|node| {
            if node["id"] == id {
                Some(node)
            } else {
                find(&node["children"], id)
            }
        })
    }

    // Each node fault of the shared fixture that a schema rule gives has the
    // same text in every host. This test does not check the faults of hand rules.
    #[test]
    fn schema_node_faults_match_the_live_view_checks() {
        let checks: Value = serde_json::from_str(include_str!(
            "../../../../../contract/fixtures/live-view-checks.json"
        ))
        .unwrap();
        let mut compared = 0;
        for case in checks["cases"].as_array().unwrap() {
            let expect = &case["expect"];
            if expect["class"] != "node" {
                continue;
            }
            for (i, id) in expect["cards"].as_array().unwrap().iter().enumerate() {
                let id = id.as_str().unwrap();
                let mut node = find(&case["view"]["nodes"], id).unwrap().clone();
                super::super::materialize::live_defaults(&mut node);
                let lines = node_lines(&node);
                if !lines.is_empty() {
                    compared += 1;
                    assert_eq!(node_text(id, &lines), expect["text"][i], "{}", case["name"]);
                }
            }
        }
        assert!(compared >= 42, "{compared}");
    }

    #[test]
    fn inputs_and_list_items_take_the_contract_defaults() {
        for mut node in [
            serde_json::json!({"id":"g","type":"toggle","options":[{"value":"a","label":"A"},{"value":"b","label":"B"}]}),
            serde_json::json!({"id":"sp","type":"steps","steps":[{"id":"a","label":"One"},{"id":"b","label":"Two"}]}),
        ] {
            super::super::materialize::live_defaults(&mut node);
            assert!(
                super::super::materialize::matches("component", &node),
                "{node}"
            );
        }
    }
}
