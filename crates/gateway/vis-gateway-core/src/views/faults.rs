//! The fault lines of a node that breaks its component form, in the wording of
//! the contract message table. A line names a path, a rule and schema limits,
//! never a value that a person wrote.

use super::{
    catalog::component,
    declared::{NO_ID, secret_shown, shape, twice},
    nonblank,
};
use crate::rules::{self, Fault, Messages, Shape, render, rules};
use serde::Deserialize;
use serde_json::Value;
use std::{borrow::Cow, collections::HashSet};
use vis_contract::{
    foreign,
    view::{Component, ComponentWord},
};

/// The keys of a wrong node that its fault needs.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Sketch<'a> {
    #[serde(borrow, deserialize_with = "foreign::word")]
    id: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "foreign::text")]
    r#type: Cow<'a, str>,
    #[serde(deserialize_with = "foreign::flag")]
    is_secret: Option<bool>,
    value: Option<serde::de::IgnoredAny>,
    default: Option<serde::de::IgnoredAny>,
    #[serde(deserialize_with = "foreign::values")]
    children: Vec<Value>,
}

/// What a fault says about a wrong node.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Named<'a> {
    #[serde(borrow, deserialize_with = "foreign::text")]
    id: Cow<'a, str>,
    r#type: Value,
}

/// Why the declared `node` is no node. The nodes `before` it have their types already.
pub(super) fn refusal(before: &[Component], node: &Value) -> String {
    let mut ids = HashSet::new();
    let first = before.iter().try_for_each(|node| shape(node, &mut ids));
    let mut ids = ids.into_iter().map(str::to_owned).collect();
    let refused = first.and_then(|()| check(node, &mut ids)).err();
    refused.unwrap_or_else(|| mismatch(node))
}

fn check(node: &Value, ids: &mut HashSet<String>) -> Result<(), String> {
    if Shape::Component.fits(node)
        && let Ok(node) = Component::deserialize(node)
    {
        let mut all = ids.iter().map(String::as_str).collect();
        shape(&node, &mut all)?;
        *ids = all.into_iter().map(str::to_owned).collect();
        return Ok(());
    }
    let sketch: Sketch<'_> = foreign::view(node);
    let id = sketch.id.as_deref().and_then(nonblank).ok_or(NO_ID)?;
    if !ids.insert(id.to_owned()) {
        return Err(twice(id));
    }
    let kind = ComponentWord::from_wire(&sketch.r#type);
    let is_secret = sketch.is_secret == Some(true) || kind.is_some_and(ComponentWord::is_secret);
    if is_secret && (sketch.value.is_some() || sketch.default.is_some()) {
        return Err(secret_shown(id));
    }
    let lines = node_lines(node);
    if !lines.is_empty() {
        return Err(node_text(id, &lines));
    }
    sketch
        .children
        .iter()
        .try_for_each(|child| check(child, ids))?;
    Err(mismatch(node))
}

/// The fault of a node that no line names.
pub(super) fn mismatch(node: &Value) -> String {
    let Named { id, r#type } = foreign::view(node);
    format!("node {}: its fields do not match type {type}", id.trim())
}

/// The sorted, distinct lines of node `node` against the form of its type. The
/// faults of a child belong to the child, which the caller checks on its own.
pub(super) fn node_lines(node: &Value) -> Vec<String> {
    let named: Named<'_> = foreign::view(node);
    let Some(form) = named.r#type.as_str().and_then(component) else {
        return Vec::new();
    };
    let messages = &rules().messages;
    let mut lines: Vec<String> = rules::faults(form, node)
        .iter()
        .filter(|fault| !fault.path.starts_with("/children/"))
        .map(|fault| line(messages, fault))
        .collect();
    lines.sort();
    lines.dedup();
    lines
}

/// `node <id> <lines>`, with at most the shown number of lines.
pub(super) fn node_text(id: &str, lines: &[String]) -> String {
    let messages = &rules().messages;
    let most = messages.most_shown;
    let mut shown = lines.get(..most).unwrap_or(lines).join("; ");
    let left = lines.len().saturating_sub(most);
    if left > 0 {
        shown.push_str("; ");
        shown.push_str(&render(&messages.more, &[("count", &left.to_string())]));
    }
    let id = messages.clip(id);
    render(&messages.node, &[("id", id), ("lines", &shown)])
}

fn line(messages: &Messages, fault: &Fault) -> String {
    let (rule, message) = fault.message();
    let path = if fault.path.is_empty() {
        "/"
    } else {
        &fault.path
    };
    render(
        &messages.line,
        &[("path", path), ("message", &message), ("rule", rule)],
    )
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
                super::super::declared::defaults(&mut node, true);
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
            super::super::declared::defaults(&mut node, true);
            assert!(crate::rules::Shape::Component.fits(&node), "{node}");
        }
    }
}
