//! Refuse an object of the contract that has no named keys and does not say whose data it is.
//!
//! Vis gives its own data a shape. Only data of someone else stays open, and then the description
//! says who chooses it, for example "The model chooses these arguments of the tool."
use std::path::Path;

use serde_json::{Map, Value};

use crate::{contract_names, openapi};

/// Who can own data that the contract does not describe.
const OWNERS: &[&str] = &[
    "author",
    "caller",
    "client",
    "extension",
    "model",
    "operation",
    "person",
    "provider",
    "server",
    "setting",
    "standard",
    "tool",
];
/// What the owner does with it.
const VERBS: &[&str] = &["chooses", "defines", "keeps"];
/// Keywords that give an object a shape.
const SHAPES: &[&str] = &[
    "$ref",
    "allOf",
    "anyOf",
    "const",
    "enum",
    "if",
    "oneOf",
    "patternProperties",
    "properties",
];
/// Keywords whose value is data, not a schema.
const DATA: &[&str] = &["const", "default", "enum", "examples"];
/// Keywords that hold schemas by a name.
const NAMED: &[&str] = &["$defs", "patternProperties", "properties"];

/// Check every object of every schema in `contract/schema`.
pub(crate) fn check(root: &Path) -> std::io::Result<()> {
    let mut problems = Vec::new();
    for name in contract_names(root)? {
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
    if let Some(items) = node.as_array() {
        for (index, child) in items.iter().enumerate() {
            walk(child, &format!("{at}/{index}"), problems);
        }
    }
    let Some(schema) = node.as_object() else {
        return;
    };
    if is_open(schema) && !names_an_owner(schema) {
        problems.push(format!(
            "{at}: name the keys of this object. If the data belongs to someone else, say so in \
             the description: \"The <owner> chooses ...\" or \"The <owner> defines ...\". An \
             owner is one of: {}.",
            OWNERS.join(", ")
        ));
    }
    for (key, child) in schema {
        let at = format!("{at}/{key}");
        match child.as_object() {
            Some(named) if NAMED.contains(&key.as_str()) => walk_named(named, &at, problems),
            _ if DATA.contains(&key.as_str()) => {}
            _ => walk(child, &at, problems),
        }
    }
}

/// Check the schemas that a keyword such as `properties` holds by name.
fn walk_named(schemas: &Map<String, Value>, at: &str, problems: &mut Vec<String>) {
    for (name, schema) in schemas {
        walk(schema, &format!("{at}/{name}"), problems);
    }
}

/// Whether the schema takes an object and says nothing about its keys and their values.
fn is_open(schema: &Map<String, Value>) -> bool {
    let is_object = schema.get("type").is_some_and(|kind| {
        kind == "object"
            || kind
                .as_array()
                .is_some_and(|kinds| kinds.iter().any(|kind| kind == "object"))
    });
    let is_free = schema.get("additionalProperties").is_none_or(|values| {
        values == &Value::Bool(true) || values.as_object().is_some_and(Map::is_empty)
    });
    is_object && is_free && !SHAPES.iter().any(|key| schema.contains_key(*key))
}

fn names_an_owner(schema: &Map<String, Value>) -> bool {
    let text = schema.get("description").and_then(Value::as_str);
    let words: Vec<&str> = text.unwrap_or_default().split_whitespace().collect();
    words
        .windows(2)
        .any(|pair| matches!(pair, [owner, verb] if OWNERS.contains(owner) && VERBS.contains(verb)))
}

#[cfg(test)]
mod tests {
    use serde_json::{Value, json};

    use super::walk;

    fn problems(schema: &Value) -> Vec<String> {
        let mut problems = Vec::new();
        walk(schema, "case.json#", &mut problems);
        problems
    }

    #[test]
    fn an_open_object_without_an_owner_is_refused() {
        for (schema, at) in [
            (json!({"type":"object"}), "case.json#: "),
            (json!({"type":["object","null"]}), "case.json#: "),
            (
                json!({"type":"object","additionalProperties":true}),
                "case.json#: ",
            ),
            (
                json!({"type":"object","additionalProperties":{}}),
                "case.json#: ",
            ),
            (
                json!({"type":"object","description":"The facts of a call."}),
                "case.json#: ",
            ),
            (
                json!({"$defs":{"type":{"type":"array","items":{"type":"object"}}}}),
                "case.json#/$defs/type/items: ",
            ),
            (
                json!({"type":"object","properties":{"default":{"type":"object"}}}),
                "case.json#/properties/default: ",
            ),
        ] {
            let found = problems(&schema);
            assert!(
                matches!(found.as_slice(), [one] if one.starts_with(at)),
                "{schema}: {found:?}"
            );
        }
    }

    #[test]
    fn a_shape_or_an_owner_is_enough() {
        for schema in [
            json!({"type":"object","properties":{}}),
            json!({"type":"object","additionalProperties":false}),
            json!({"type":"object","additionalProperties":{"type":"string"}}),
            json!({"type":"object","oneOf":[{"required":["a"]}]}),
            json!({"type":"object","description":"The model chooses these arguments."}),
            json!({"type":"object","description":"Free data. The MCP standard defines it."}),
            json!({"type":"string"}),
            json!({"const":{"type":"object"}}),
            json!({"type":"integer","default":{"type":"object"}}),
        ] {
            assert_eq!(problems(&schema), Vec::<String>::new(), "{schema}");
        }
    }
}
