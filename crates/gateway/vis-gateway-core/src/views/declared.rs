//! A node as its owner declares it: its defaults, its check and its type. The faults of a node
//! name what its owner wrote, so all of this reads the JSON.

use super::{catalog::component_fields, faults, items, materialize::canvas_shape, nonblank};
use crate::rules::{Fields, Fill, Form, Rule, Shape};
use serde_json::{Map, Value};
use std::collections::HashSet;
use vis_contract::view::{Component, ComponentWord};

/// The typed nodes of a declaration, or what is wrong with it.
pub(super) fn nodes(mut nodes: Vec<Value>, is_live: bool) -> Result<Vec<Component>, String> {
    for node in &mut nodes {
        defaults(node, is_live);
    }
    let mut read = Vec::with_capacity(nodes.len());
    for node in nodes {
        if !Shape::Component.fits(&node) {
            return Err(faults::refusal(&read, &node));
        }
        // A number out of the range of its type.
        let why = faults::mismatch(&node);
        let mut node = serde_json::from_value(node).map_err(|_| why)?;
        trim(&mut node);
        read.push(node);
    }
    let mut ids = HashSet::new();
    read.iter().try_for_each(|node| shape(node, &mut ids))?;
    read.iter_mut().for_each(items::complete);
    Ok(read)
}

fn trim(node: &mut Component) {
    if let Component::Canvas(canvas) = node {
        items::trim_canvas(canvas);
    }
    for child in node.children_mut().into_iter().flatten() {
        trim(child);
    }
}

/// Take the id of `node`. Each node in a view has its own nonblank id.
fn take_id<'a>(node: &'a Component, ids: &mut HashSet<&'a str>) -> Result<&'a str, String> {
    let id = nonblank(node.id()).ok_or(NO_ID)?;
    if ids.insert(id) {
        Ok(id)
    } else {
        Err(twice(id))
    }
}

pub(super) const NO_ID: &str = ":id must name a node";

pub(super) fn twice(id: &str) -> String {
    format!("node ids must be distinct — got {id}")
}

pub(super) fn secret_shown(id: &str) -> String {
    format!("node {id}: a secret field cannot publish a value or default")
}

/// Each node of the trees `nodes` has another id.
pub(super) fn distinct<'a>(
    nodes: &'a [Component],
    ids: &mut HashSet<&'a str>,
) -> Result<(), String> {
    for node in nodes {
        take_id(node, ids)?;
        distinct(node.children(), ids)?;
    }
    Ok(())
}

/// What no rule of the contract says about a node and its children.
pub(super) fn shape<'a>(node: &'a Component, ids: &mut HashSet<&'a str>) -> Result<(), String> {
    let id = take_id(node, ids)?;
    if node.is_private() {
        let shown = [node.shown_value(), node.default_value()];
        if shown.iter().any(|value| value.value().is_some()) {
            return Err(secret_shown(id));
        }
    }
    node.children()
        .iter()
        .try_for_each(|child| shape(child, ids))?;
    if let Component::Canvas(canvas) = node {
        canvas_shape(canvas, id)?;
    }
    Ok(())
}

/// Give `fields` the value of a key that is left out.
fn fill(fields: &mut Map<String, Value>, key: &str, value: impl FnOnce() -> Value) {
    if !fields.contains_key(key) {
        fields.insert(key.into(), value());
    }
}

/// Each map item of a list takes the defaults of its
/// item form, and a link whose target has a scheme is a `url` link.
fn fill_items(node: &mut Map<String, Value>, fields: &'static Fields) {
    for (key, rule) in fields.iter() {
        let Some(form) = rule.item_form() else {
            continue;
        };
        let Some(items) = node.get_mut(key).and_then(Value::as_array_mut) else {
            continue;
        };
        for item in items.iter_mut().filter_map(Value::as_object_mut) {
            filled_defaults(item, form);
            let target = item.get("target").filter(|_| key == "links");
            if target.and_then(Value::as_str).is_some_and(url_target) {
                fill(item, "target_kind", || "url".into());
            }
        }
    }
}

fn input_names(m: &mut Map<String, Value>) {
    for (lhs, rhs) in [("id", "name"), ("name", "id"), ("label", "id")] {
        if !m.contains_key(lhs)
            && let Some(other) = m.get(rhs).cloned()
        {
            m.insert(lhs.into(), other);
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
fn filled_defaults(item: &mut Map<String, Value>, form: &Form) {
    for key in form.required() {
        if let Some(default) = form.fields().get(key).and_then(Rule::default) {
            fill(item, key, || default.clone());
        }
    }
    for (key, rule) in form.fields().iter() {
        let value = match rule.form().and_then(|form| form.fill.as_ref()) {
            Some(Fill::Default(true)) => rule.default(),
            Some(Fill::Key(source)) => item.get(source),
            Some(Fill::Default(false)) | None => None,
        };
        if !item.contains_key(key)
            && let Some(value) = value.cloned()
        {
            item.insert(key.to_owned(), value);
        }
    }
}

/// Only the gateway says which columns are numeric.
fn drop_numbers(table: &mut Map<String, Value>) {
    for (list, key) in [("columns", "is_numeric"), ("rows", "numbers")] {
        let rows = table.get_mut(list).and_then(Value::as_array_mut);
        for row in rows.into_iter().flatten().filter_map(Value::as_object_mut) {
            row.shift_remove(key);
        }
    }
}

pub(super) fn defaults(node: &mut Value, is_live: bool) {
    let Some(fields) = node.as_object_mut() else {
        return;
    };
    let children = fields.get_mut("children").and_then(Value::as_array_mut);
    for child in children.into_iter().flatten() {
        defaults(child, is_live);
    }
    let name = fields.get("type").and_then(Value::as_str);
    let (Some(kind), form) = (
        name.and_then(ComponentWord::from_wire),
        name.and_then(component_fields),
    ) else {
        return;
    };
    if kind.is_field() {
        input_names(fields);
    }
    if kind == ComponentWord::Table {
        drop_numbers(fields);
    }
    let Some(form) = form else {
        return;
    };
    fill_items(fields, form);
    for (key, rule) in form.iter() {
        // The clients use the button default when the wire omits it.
        if kind == ComponentWord::Button && key == "variant" {
            continue;
        }
        let default = if is_live && key == "is_secret" {
            rule.form().and_then(|form| form.constant.as_deref())
        } else {
            rule.default()
        };
        if let Some(default) = default {
            fill(fields, key, || default.clone());
        }
    }
}
