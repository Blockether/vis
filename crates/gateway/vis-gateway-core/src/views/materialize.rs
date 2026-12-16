//! Normalize the View picture and apply a complete patch before publication.

use crate::ApiError;
use serde_json::{Value, json};
use std::{cell::OnceCell, collections::HashSet};

thread_local! {
    #[cfg(test)]
    pub(super) static CALLS: std::cell::Cell<u64> = const { std::cell::Cell::new(0) };
    static VIEW: OnceCell<Value> = const { OnceCell::new() };
}

#[expect(
    clippy::expect_used,
    reason = "the View rules are embedded at build time"
)]
pub(super) fn contract<T>(read: impl FnOnce(&Value) -> T) -> T {
    VIEW.with(|schema| {
        read(schema.get_or_init(|| {
            let bytes = vis_codec::compression::decompress(
                include_bytes!("rules.gen.json.zst"),
                128 * 1024,
            )
            .expect("compressed View rules");
            let mut rules = serde_json::from_slice(&bytes).expect("generated View rules");
            index_tags(&mut rules);
            rules
        }))
    })
}

fn component_properties<'a>(defs: &'a Value, kind: &str) -> Option<&'a Value> {
    defs.get("component")?
        .get("oneOf")?
        .as_array()?
        .iter()
        .filter_map(|rule| rule.get("properties"))
        .find(|fields| fields.pointer("/type/const").and_then(Value::as_str) == Some(kind))
}

#[expect(
    clippy::expect_used,
    reason = "the View rules are embedded at build time"
)]
pub(crate) fn log_page_size() -> i64 {
    contract(|defs| {
        component_properties(defs, "log")
            .and_then(|fields| fields.pointer("/window_lines/default"))
            .and_then(Value::as_i64)
            .expect("log page bound")
    })
}

pub(crate) fn term(name: &str, value: &str) -> bool {
    contract(|defs| {
        defs[name]["enum"]
            .as_array()
            .is_some_and(|a| a.iter().any(|v| v == value))
    })
}

pub(crate) fn invalid(kind: &'static str, text: impl Into<String>) -> ApiError {
    let text = text.into();
    ApiError::new(400, kind, &text).public(text)
}

pub(crate) fn invalid_view(text: impl Into<String>) -> ApiError {
    invalid("vis/view-invalid-live-view", text)
}

pub(crate) fn invalid_patch(text: impl Into<String>) -> ApiError {
    invalid("vis/view-invalid-patch", text)
}

pub(crate) fn nonblank(v: &Value) -> Option<&str> {
    v.as_str().map(str::trim).filter(|s| !s.is_empty())
}

pub(super) fn node<'a>(nodes: &'a Value, id: &str) -> Option<&'a Value> {
    nodes.as_array()?.iter().find_map(|n| {
        if n["id"] == id {
            Some(n)
        } else {
            node(&n["children"], id)
        }
    })
}

fn locate<'a>(nodes: &'a mut Vec<Value>, id: &str) -> Option<(&'a mut Vec<Value>, usize)> {
    if let Some(i) = nodes.iter().position(|n| n["id"] == id) {
        return Some((nodes, i));
    }
    nodes
        .iter_mut()
        .filter_map(|n| n.get_mut("children")?.as_array_mut())
        .find_map(|row| locate(row, id))
}

// Check the node catalog itself. Semantic rules such as canvas references need a
// second pass because the JSON shape cannot express them.
pub(super) fn definition_ok(rule: &Value, value: &Value, defs: &Value) -> bool {
    #[cfg(test)]
    CALLS.with(|c| c.set(c.get() + 1));
    if let Some(check) = rule.as_bool() {
        return check;
    }
    if let Some(path) = rule["$ref"]
        .as_str()
        .and_then(|r| r.strip_prefix("#/$defs"))
    {
        return defs
            .pointer(path)
            .is_some_and(|rule| definition_ok(rule, value, defs));
    }
    if rule["$ref"] == "common.json#/$defs/non_blank_string" {
        return value
            .as_str()
            .is_some_and(|s| !s.trim_matches(|c| c <= ' ').is_empty());
    }
    if rule["oneOf"].as_array().is_some_and(|choices| {
        tagged(rule, choices, value)
            .into_iter()
            .filter(|r| definition_ok(r, value, defs))
            .take(2)
            .count()
            != 1
    }) || rule["anyOf"]
        .as_array()
        .is_some_and(|choices| !choices.iter().any(|r| definition_ok(r, value, defs)))
    {
        return false;
    }
    fn typed(kind: &str, v: &Value) -> bool {
        match kind {
            "object" => v.is_object(),
            "array" => v.is_array(),
            "string" => v.is_string(),
            "boolean" => v.is_boolean(),
            "integer" => v.is_i64() || v.is_u64(),
            "number" => v.is_number(),
            "null" => v.is_null(),
            _ => true,
        }
    }
    if rule.get("const").is_some_and(|expected| expected != value)
        || rule["enum"].as_array().is_some_and(|a| !a.contains(value))
        || rule["type"].as_str().is_some_and(|k| !typed(k, value))
        || rule["type"]
            .as_array()
            .is_some_and(|a| !a.iter().any(|k| typed(k.as_str().unwrap_or(""), value)))
    {
        return false;
    }
    fn size(rule: &Value, n: usize, min: &str, max: &str) -> bool {
        rule[min].as_u64().is_none_or(|v| n as u64 >= v)
            && rule[max].as_u64().is_none_or(|v| n as u64 <= v)
    }
    if let Some(m) = value.as_object() {
        if !size(rule, m.len(), "minProperties", "maxProperties")
            || rule["required"].as_array().is_some_and(|a| {
                a.iter()
                    .any(|key| !m.contains_key(key.as_str().unwrap_or("")))
            })
        {
            return false;
        }
        if m.iter().any(|(k, v)| {
            rule["properties"]
                .get(k)
                .or_else(|| rule.get("additionalProperties"))
                .is_some_and(|r| !definition_ok(r, v, defs))
        }) {
            return false;
        }
    }
    if let Some(a) = value.as_array() {
        if !size(rule, a.len(), "minItems", "maxItems")
            || rule
                .get("items")
                .is_some_and(|r| a.iter().any(|v| !definition_ok(r, v, defs)))
        {
            return false;
        }
        if rule["uniqueItems"] == true
            && a.iter()
                .enumerate()
                .any(|(i, v)| a.iter().take(i).any(|seen| seen == v))
        {
            return false;
        }
    }
    if let Some(s) = value.as_str()
        && !size(rule, s.chars().count(), "minLength", "maxLength")
    {
        return false;
    }
    if let Some(n) = value.as_f64()
        && (rule["minimum"].as_f64().is_some_and(|v| n < v)
            || rule["maximum"].as_f64().is_some_and(|v| n > v))
    {
        return false;
    }
    if rule
        .get("if")
        .is_some_and(|cond| definition_ok(cond, value, defs))
        && rule
            .get("then")
            .is_some_and(|r| !definition_ok(r, value, defs))
    {
        return false;
    }
    if rule
        .get("if")
        .is_some_and(|cond| !definition_ok(cond, value, defs))
        && rule
            .get("else")
            .is_some_and(|r| !definition_ok(r, value, defs))
    {
        return false;
    }
    !rule
        .get("not")
        .is_some_and(|r| definition_ok(r, value, defs))
        && rule["allOf"]
            .as_array()
            .is_none_or(|a| a.iter().all(|r| definition_ok(r, value, defs)))
}

/// Give each `oneOf` whose choices fix distinct types a map from each type to
/// the place of its choice, so a check reads one choice instead of all of them.
fn index_tags(rule: &mut Value) {
    if let Some(items) = rule.as_array_mut() {
        items.iter_mut().for_each(index_tags);
        return;
    }
    let Some(map) = rule.as_object_mut() else {
        return;
    };
    if let Some(tags) = map
        .get("oneOf")
        .and_then(Value::as_array)
        .and_then(|c| type_places(c))
    {
        map.insert("x-vis-tags".into(), tags);
    }
    map.values_mut().for_each(index_tags);
}

/// `{type: place}` when every choice fixes a different `type`.
fn type_places(choices: &[Value]) -> Option<Value> {
    let mut tags = serde_json::Map::new();
    for (at, choice) in choices.iter().enumerate() {
        let tag = choice.pointer("/properties/type/const")?.as_str()?;
        if tags.insert(tag.into(), json!(at)).is_some() {
            return None;
        }
    }
    Some(Value::Object(tags))
}

/// The choices of a `oneOf` that a value can match. With a type index, only
/// the choice of the value's `type` can: the others fail their `const`.
fn tagged<'a>(rule: &'a Value, choices: &'a [Value], value: &Value) -> Vec<&'a Value> {
    if let (Some(tags), Some(tag)) = (
        rule.get("x-vis-tags"),
        value.get("type").and_then(Value::as_str),
    ) {
        return tags
            .get(tag)
            .and_then(Value::as_u64)
            .and_then(|at| choices.get(usize::try_from(at).ok()?))
            .into_iter()
            .collect();
    }
    choices.iter().collect()
}

pub(crate) fn matches(name: &str, value: &Value) -> bool {
    contract(|defs| definition_ok(&defs[name], value, defs))
}

fn trim_canvas_id(value: &mut Value) {
    if let Some(id) = value.as_str() {
        let canonical = id.trim_matches(|c| c <= ' ');
        if canonical != id {
            *value = json!(canonical);
        }
    }
}

fn trim_fields(object: &mut Value, fields: &[&str]) {
    for key in fields {
        if let Some(value) = object.get_mut(key) {
            trim_canvas_id(value);
        }
    }
}

fn trim_canvas_ids(value: &mut Value) {
    trim_fields(value, &["focus"]);
    for name in ["selected_ids", "item_ids"] {
        if let Some(ids) = value.get_mut(name).and_then(Value::as_array_mut) {
            ids.iter_mut().for_each(trim_canvas_id);
        }
    }
    if let Some(cards) = value.get_mut("cards").and_then(Value::as_array_mut) {
        for card in cards {
            trim_fields(card, &["id", "parent"]);
            if let Some(edges) = card.get_mut("edges").and_then(Value::as_array_mut) {
                for edge in edges {
                    trim_fields(edge, &["from"]);
                }
            }
        }
    }
    if let Some(threads) = value.get_mut("threads").and_then(Value::as_array_mut) {
        for thread in threads {
            trim_fields(thread, &["id", "item_id"]);
        }
    }
    if let Some(thread) = value.get_mut("thread") {
        trim_fields(thread, &["id", "item_id"]);
    }
}

fn canvas_shape(node: &Value, id: &str) -> Result<(), String> {
    let mut keys = HashSet::new();
    for card in node["cards"].as_array().into_iter().flatten() {
        let key = card["id"]
            .as_str()
            .filter(|id| !id.is_empty())
            .ok_or("a canvas card needs an id")?;
        if !keys.insert(key) {
            return Err(format!("node {id}: repeated canvas card {key}"));
        }
        let mut sources = HashSet::new();
        for edge in card["edges"].as_array().into_iter().flatten() {
            if !sources.insert(edge["from"].as_str()) {
                return Err(format!(
                    "node {id}: more than one arrow starts at the same item"
                ));
            }
        }
    }
    if node["selected_ids"]
        .as_array()
        .into_iter()
        .flatten()
        .any(|key| key.as_str().is_none_or(|key| !keys.contains(key)))
    {
        return Err(format!(
            "node {id}: a selected id names no card of the canvas"
        ));
    }
    for thread in node["threads"].as_array().into_iter().flatten() {
        if !keys.insert(
            thread["id"]
                .as_str()
                .filter(|id| !id.is_empty())
                .ok_or("a canvas thread needs an id")?,
        ) {
            return Err(format!(
                "node {id}: a canvas thread id also names a card or thread"
            ));
        }
    }
    Ok(())
}

/// A stored picture is a map with a node list that passes the publish checks.
pub(super) fn stored_ok(view: &Value) -> bool {
    let mut ids = HashSet::new();
    view.is_object()
        && view["nodes"]
            .as_array()
            .is_some_and(|nodes| nodes.iter().all(|n| shape(n, &mut ids).is_ok()))
}

fn shape(n: &Value, ids: &mut HashSet<String>) -> Result<(), String> {
    shape_in(n, ids, false)
}

/// Every node in the tree has its own nonblank id.
fn distinct(nodes: &Value, ids: &mut HashSet<String>) -> Result<(), String> {
    for n in nodes.as_array().into_iter().flatten() {
        let id = nonblank(&n["id"]).ok_or(":id must name a node")?;
        if !ids.insert(id.into()) {
            return Err(format!("node ids must be distinct — got {id}"));
        }
        distinct(&n["children"], ids)?;
    }
    Ok(())
}

/// Check one node. A node under a matching parent matched with it, so the
/// catalog check runs once per tree, not once per level.
fn shape_in(n: &Value, ids: &mut HashSet<String>, is_checked: bool) -> Result<(), String> {
    let id = nonblank(&n["id"]).ok_or(":id must name a node")?;
    if !ids.insert(id.into()) {
        return Err(format!("node ids must be distinct — got {id}"));
    }
    if super::operator::secret(n) && (!n["value"].is_null() || !n["default"].is_null()) {
        return Err(format!(
            "node {id}: a secret field cannot publish a value or default"
        ));
    }
    let is_ok = is_checked || matches("component", n);
    if !is_ok {
        let lines = super::faults::node_lines(n);
        if !lines.is_empty() {
            return Err(super::faults::node_text(id, &lines));
        }
    }
    if let Some(children) = n["children"].as_array() {
        for child in children {
            shape_in(child, ids, is_ok)?;
        }
    }
    if !is_ok {
        return Err(format!(
            "node {id}: its fields do not match type {}",
            n["type"]
        ));
    }
    if n["type"] == "canvas" {
        canvas_shape(n, id)?;
    }
    Ok(())
}

#[cfg(test)]
pub(super) fn live_defaults(n: &mut Value) {
    defaults(n, true);
}

/// Each map item of a list takes the defaults of its
/// item form, and a link whose target has a scheme is a `url` link.
fn fill_items(node: &mut serde_json::Map<String, Value>, fields: &serde_json::Map<String, Value>) {
    for (key, spec) in fields {
        let Some(name) = spec
            .pointer("/items/$ref")
            .and_then(Value::as_str)
            .and_then(|r| r.strip_prefix("#/$defs/"))
        else {
            continue;
        };
        let Some(form) = contract(|defs| defs.get(name).cloned()) else {
            continue;
        };
        let Some(items) = node.get_mut(key).and_then(Value::as_array_mut) else {
            continue;
        };
        for item in items.iter_mut().filter_map(Value::as_object_mut) {
            filled_defaults(item, &form);
            if key == "links"
                && item
                    .get("target")
                    .and_then(Value::as_str)
                    .is_some_and(url_target)
            {
                item.entry("target_kind").or_insert_with(|| json!("url"));
            }
        }
    }
}

fn input_names(m: &mut serde_json::Map<String, Value>) {
    for (lhs, rhs) in [("id", "name"), ("name", "id"), ("label", "id")] {
        if let Some(other) = m.get(rhs).cloned() {
            m.entry(lhs).or_insert(other);
        }
    }
}

/// True when the target starts with a URL scheme.
fn url_target(target: &str) -> bool {
    target.split_once(':').is_some_and(|(scheme, _)| {
        scheme
            .chars()
            .next()
            .is_some_and(|c| c.is_ascii_alphabetic())
            && scheme
                .chars()
                .all(|c| c.is_ascii_alphanumeric() || "+.-".contains(c))
    })
}

/// The default of each required key that is left
/// out, then each key that `x-vis-fill` fills.
fn filled_defaults(item: &mut serde_json::Map<String, Value>, form: &Value) {
    let Some(properties) = form.get("properties").and_then(Value::as_object) else {
        return;
    };
    for key in form
        .get("required")
        .and_then(Value::as_array)
        .into_iter()
        .flatten()
    {
        if let Some(key) = key.as_str()
            && let Some(default) = properties.get(key).and_then(|rule| rule.get("default"))
        {
            item.entry(key).or_insert_with(|| default.clone());
        }
    }
    let mut keys: Vec<&String> = properties.keys().collect();
    keys.sort();
    for key in keys {
        let rule = properties.get(key).unwrap_or(&Value::Null);
        let fill = rule.get("x-vis-fill");
        let value = if fill == Some(&Value::Bool(true)) {
            rule.get("default").cloned()
        } else {
            fill.and_then(Value::as_str)
                .and_then(|source| item.get(source).cloned())
        };
        if let Some(value) = value {
            item.entry(key.clone()).or_insert(value);
        }
    }
}

fn defaults(n: &mut Value, live: bool) {
    if let Some(children) = n.get_mut("children").and_then(Value::as_array_mut) {
        for child in children {
            defaults(child, live);
        }
    }
    if n["type"] == "canvas" {
        trim_canvas_ids(n);
    }
    let Some(m) = n.as_object_mut() else { return };
    let t = m
        .get("type")
        .and_then(Value::as_str)
        .unwrap_or("")
        .to_owned();
    if let Some(properties) = contract(|defs| component_properties(defs, &t).cloned())
        && let Some(fields) = properties.as_object()
    {
        // A variant with `is_secret` is an input, named and labelled by its id.
        if fields.contains_key("is_secret") {
            input_names(m);
        }
        fill_items(m, fields);
        for (key, spec) in fields {
            // The clients use the button default when the wire omits it.
            if t == "button" && key == "variant" {
                continue;
            }
            let default = if live && key == "is_secret" {
                spec.get("const")
            } else {
                spec.get("default")
            };
            if let Some(default) = default {
                m.entry(key).or_insert_with(|| default.clone());
            }
        }
    }
    if matches!(
        t.as_str(),
        "checkbox"
            | "datetime"
            | "multiline"
            | "otp"
            | "password"
            | "plaintext"
            | "range"
            | "select"
    ) {
        for (lhs, rhs) in [("id", "name"), ("name", "id"), ("label", "id")] {
            if let Some(other) = m.get(rhs).cloned() {
                m.entry(lhs).or_insert(other);
            }
        }
        m.entry("is_required").or_insert(json!(false));
    }
    if t == "button" {
        m.entry("is_disabled").or_insert(json!(false));
    }
    if matches!(t.as_str(), "button" | "card")
        && (t == "button" || m.get("is_selectable") == Some(&Value::Bool(true)))
    {
        m.entry("clicks").or_insert(json!(0));
    }
    if t == "log" {
        let n = m.get("lines").and_then(Value::as_array).map_or(0, Vec::len);
        m.entry("total_lines").or_insert(json!(n));
    }
    if t == "table" {
        super::table::numbers(n);
    }
}

pub(super) fn normalize_nodes(value: &Value, live: bool) -> Result<Value, ApiError> {
    let Some(nodes) = value.as_array().filter(|a| !a.is_empty()) else {
        return Err(invalid_view(":nodes must not be empty"));
    };
    let mut nodes = nodes.clone();
    let mut ids = HashSet::new();
    for node in &mut nodes {
        defaults(node, live);
        shape(node, &mut ids).map_err(invalid_view)?;
    }
    Ok(json!(nodes))
}

fn put_items(base: &mut Value, input: &Value, merge: bool) {
    let Some(items) = input.as_array() else {
        return;
    };
    if !base.is_array() {
        *base = json!([]);
    }
    let Some(base) = base.as_array_mut() else {
        return;
    };
    for item in items {
        if let Some(old) = item
            .get("id")
            .and_then(|id| base.iter_mut().find(|old| &old["id"] == id))
        {
            if merge && let (Some(a), Some(b)) = (old.as_object_mut(), item.as_object()) {
                a.extend(b.clone());
            } else {
                *old = item.clone();
            }
        } else {
            base.push(item.clone());
        }
    }
}

fn remove_items(base: &mut Value, ids: &[Value]) {
    if let Some(a) = base.as_array_mut() {
        a.retain(|v| !ids.contains(&v["id"]));
    }
}

pub(super) fn log_window(node: &mut Value) {
    let size = node
        .get("window_lines")
        .and_then(Value::as_u64)
        .and_then(|n| usize::try_from(n).ok())
        .unwrap_or_else(|| usize::try_from(log_page_size()).unwrap_or(usize::MAX));
    for key in ["lines", "line_tones"] {
        if let Some(a) = node.get_mut(key).and_then(Value::as_array_mut) {
            a.drain(..a.len().saturating_sub(size));
        }
    }
}

fn target(op: &str, kind: &str, key: Option<&str>) -> bool {
    contract(|defs| {
        defs["live_op"]["x-vis-patch-targets"][op][kind]
            .as_array()
            .is_some_and(|a| key.is_none_or(|key| a.iter().any(|v| v == key)))
    })
}

fn collection(kind: &str) -> Option<String> {
    contract(|defs| {
        defs["live_op"]["x-vis-patch-targets"]["append"][kind][0]
            .as_str()
            .map(str::to_owned)
    })
}

fn prune(node: &mut Value, key: &str) {
    let ids = node[key]
        .as_array()
        .map(|all| {
            all.iter()
                .filter_map(|i| i.get("id").cloned())
                .collect::<Vec<_>>()
        })
        .unwrap_or_default();
    if let Some(selected) = node.get_mut("selected_ids").and_then(Value::as_array_mut) {
        selected.retain(|id| ids.contains(id));
    }
}

fn apply_node(node: &mut Value, op: &Value, name: &str) -> Result<(), String> {
    let id = node["id"].as_str().unwrap_or("").to_owned();
    let kind = node["type"].as_str().unwrap_or("").to_owned();
    if !target(name, &kind, None) {
        return Err(format!("node {id}: {name} does not apply to a {kind} node"));
    }
    let Some(fields) = op.as_object() else {
        return Err(format!("node {id}: {name} needs an operation object"));
    };
    for key in fields
        .keys()
        .filter(|k| !matches!(k.as_str(), "op" | "node_id"))
    {
        if !target(name, &kind, Some(key)) {
            return Err(format!(
                "node {id}: {name} does not take {key} on a {kind} node"
            ));
        }
    }
    let key = collection(&kind);
    match name {
        "set" => {
            let Some(m) = node.as_object_mut() else {
                return Err(format!("node {id}: a {kind} node is not an object"));
            };
            for (k, v) in fields {
                if matches!(k.as_str(), "op" | "node_id") {
                    continue;
                }
                if k == "detail" && nonblank(v).is_none() {
                    m.shift_remove(k);
                } else {
                    m.insert(k.clone(), v.clone());
                }
            }
            if kind == "canvas" && op["is_selectable"] == false {
                m.shift_remove("selected_ids");
            }
        }
        "set-value" => {
            if matches!(kind.as_str(), "password" | "otp") || node["is_secret"] == true {
                return Err("a patch cannot put a secret in the public View".into());
            }
            if op["value"].is_null() {
                if let Some(m) = node.as_object_mut() {
                    m.shift_remove("value");
                }
            } else {
                node["value"] = op["value"].clone();
            }
        }
        "append" if kind == "log" => {
            let new = op["lines"].as_array().ok_or("append needs lines")?;
            let prev = node["lines"].as_array().map_or(0, Vec::len);
            let n = node["total_lines"].as_u64().unwrap_or(prev as u64);
            if op.get("tone").is_some() || node.get("line_tones").is_some() {
                if !node["line_tones"].is_array() {
                    node["line_tones"] = json!(vec![Value::Null; prev]);
                }
                if let Some(tones) = node["line_tones"].as_array_mut() {
                    tones.extend(std::iter::repeat_n(op["tone"].clone(), new.len()));
                }
            }
            if !node["lines"].is_array() {
                node["lines"] = json!([]);
            }
            if let Some(lines) = node["lines"].as_array_mut() {
                lines.extend(new.iter().cloned());
            }
            node["total_lines"] = json!(n.saturating_add(new.len() as u64));
            log_window(node);
        }
        "append" => {
            for (key, items) in fields {
                if !matches!(key.as_str(), "op" | "node_id") {
                    put_items(
                        &mut node[key],
                        items,
                        matches!(key.as_str(), "groups" | "objects"),
                    );
                }
            }
        }
        "remove" => {
            let ids = op["item_ids"].as_array().ok_or("remove needs item_ids")?;
            if let Some(k) = &key {
                remove_items(&mut node[k], ids);
                prune(node, k);
            }
            if matches!(kind.as_str(), "diff" | "canvas") && node.get("threads").is_some() {
                remove_items(&mut node["threads"], ids);
                if kind == "canvas"
                    && let Some(threads) = node["threads"].as_array_mut()
                {
                    threads.retain(|thread| !ids.contains(&thread["item_id"]));
                }
            }
        }
        "clear" => {
            if let Some(k) = &key {
                node[k] = json!([]);
                prune(node, k);
            }
            if kind == "log" {
                node["total_lines"] = json!(0);
                if let Some(m) = node.as_object_mut() {
                    m.shift_remove("line_tones");
                }
            }
            if kind == "canvas" && node.get("threads").is_some() {
                node["threads"] = json!([]);
            }
        }
        "replace" => {
            let k = key.ok_or("replace needs a collection")?;
            node[&k] = json!([]);
            put_items(&mut node[&k], &op[&k], false);
            prune(node, &k);
        }
        "thread" if kind == "thread" => {
            if op["thread"]["id"] != node["id"] || !op["thread"]["messages"].is_array() {
                return Err("a thread patch needs the node id and its messages".into());
            }
            node["messages"] = op["thread"]["messages"].clone();
        }
        "thread" => {
            put_items(&mut node["threads"], &json!([op["thread"]]), true);
        }
        _ => return Err(format!("unknown patch operation {name}")),
    }
    if kind == "canvas" {
        canvas_shape(node, &id)?;
    }
    if !matches("component", node) {
        return Err(format!("node {id}: patch makes an invalid {kind} node"));
    }
    Ok(())
}

pub(super) fn apply(
    mut out: Value,
    ops: &mut Vec<Value>,
    seq: u64,
    now: u64,
) -> Result<Value, ApiError> {
    // Nodes that an op changed in place. Other nodes passed before; new nodes
    // pass when they are added.
    let mut touched = Vec::new();
    if ops.is_empty() {
        return Err(invalid_patch("ops must not be empty"));
    }
    // Whole-table updates that the gateway adds after the authored ops.
    let mut derived = Vec::new();
    for op in ops.iter_mut() {
        let name = op["op"]
            .as_str()
            .ok_or_else(|| invalid_patch("op must name a patch operation"))?
            .to_owned();
        let id = op["node_id"].as_str().unwrap_or("").to_owned();
        match name.as_str() {
            "add-node" => {
                defaults(&mut op["node_spec"], true);
                shape(&op["node_spec"], &mut HashSet::new()).map_err(invalid_patch)?;
                if !matches("live_op", op) {
                    return Err(invalid_patch("invalid add-node operation"));
                }
                let n = op["node_spec"].clone();
                let nodes = out["nodes"]
                    .as_array_mut()
                    .ok_or_else(|| invalid_patch("the stored View has no node list"))?;
                if let Some(after) = op["after"].as_str() {
                    let (at, i) = locate(nodes, after).ok_or_else(|| {
                        invalid_patch(format!("after node {after} is not in this View"))
                    })?;
                    at.insert(i + 1, n);
                } else {
                    nodes.push(n);
                }
            }
            "remove-node" => {
                if !matches("live_op", op) {
                    return Err(invalid_patch("invalid remove-node operation"));
                }
                if let Some((at, i)) = locate(
                    out["nodes"]
                        .as_array_mut()
                        .ok_or_else(|| invalid_patch("the stored View has no node list"))?,
                    &id,
                ) {
                    at.remove(i);
                }
            }
            "submission" | "shortcuts" | "agent-note" | "log" => {
                if out["placement"] != "attachment" && name != "shortcuts" {
                    return Err(invalid_patch("this operation needs an app"));
                }
                if !matches("live_op", op) {
                    return Err(invalid_patch(format!("invalid {name} operation")));
                }
                match name.as_str() {
                    "submission" => {
                        put_items(&mut out["submissions"], &json!([op["submission"]]), false)
                    }
                    "shortcuts" => out["shortcuts"] = op["shortcuts"].clone(),
                    "agent-note" => {
                        if let Some(text) = nonblank(&op["text"]) {
                            out["agent_note"] = json!(text);
                        } else if let Some(view) = out.as_object_mut() {
                            view.shift_remove("agent_note");
                        }
                    }
                    _ => {
                        let log = &mut out["log"];
                        if !log.is_array() {
                            *log = json!([]);
                        }
                        let Some(lines) = log.as_array_mut() else {
                            continue;
                        };
                        let serial = lines
                            .last()
                            .and_then(|l| l["seq"].as_u64())
                            .unwrap_or_default()
                            .saturating_add(1);
                        let mut entry = json!({"seq":serial,"at":now,"source":"app","level":op["level"],"message":op["message"]});
                        if let Some(detail) = op.get("detail") {
                            entry["detail"] = detail.clone();
                        }
                        lines.push(entry);
                    }
                }
            }
            _ => {
                if !matches("live_op", op) {
                    return Err(invalid_patch(format!("invalid {name} operation")));
                }
                let missing = || invalid_patch(format!("node {id} is not in this View"));
                let (at, i) = locate(
                    out["nodes"]
                        .as_array_mut()
                        .ok_or_else(|| invalid_patch("the stored View has no node list"))?,
                    &id,
                )
                .ok_or_else(missing)?;
                let node = at.get_mut(i).ok_or_else(missing)?;
                if node["type"] == "canvas" {
                    trim_canvas_ids(op);
                }
                apply_node(node, op, &name).map_err(invalid_patch)?;
                if node["type"] == "table" {
                    derived.extend(super::table::derive(node, op));
                }
                touched.push(id);
            }
        }
    }
    let nodes = &out["nodes"];
    distinct(nodes, &mut HashSet::new()).map_err(invalid_patch)?;
    for id in &touched {
        if let Some(n) = node(nodes, id) {
            shape(n, &mut HashSet::new()).map_err(invalid_patch)?;
        }
    }
    super::logic::check(
        out.get("state").unwrap_or(&Value::Null),
        out.get("nodes").unwrap_or(&Value::Null),
    )
    .map_err(invalid_patch)?;
    ops.extend(derived);
    out["seq"] = json!(seq);
    Ok(out)
}
