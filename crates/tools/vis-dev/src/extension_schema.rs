//! Keep the reachable declaration rules, with references in one table.

use serde_json::{Map, Value, json};
use std::{collections::BTreeMap, path::Path};

pub(crate) fn project(root: &Path) -> Vec<u8> {
    let schemas: BTreeMap<_, _> = [
        "activity",
        "automations",
        "common",
        "extension",
        "extension-release",
        "gateway",
        "runtime-package",
        "runtime-protocol",
        "symbol",
        "toggle",
        "view",
    ]
    .into_iter()
    .map(|name| (name, super::openapi::read_schema(root, name)))
    .collect();
    let mut reached = BTreeMap::new();
    let extension = schemas.get("extension").expect("the extension schema");
    let body = rule(extension, "extension", &schemas, &mut reached);
    serde_json::to_vec(&json!({"body":body,"refs":reached})).expect("encode extension rules")
}

fn rule(
    origin: &Value,
    file: &str,
    schemas: &BTreeMap<&str, Value>,
    reached: &mut BTreeMap<String, Value>,
) -> Value {
    let Some(fields) = origin.as_object() else {
        return origin.clone();
    };
    Value::Object(
        fields
            .iter()
            .filter_map(|(name, value)| {
                let selected = match name.as_str() {
                    "$ref" => {
                        let reference = value.as_str().expect("schema reference");
                        if reference == "https://json-schema.org/draft/2020-12/schema" {
                            return Some(("meta".into(), true.into()));
                        }
                        let (document, path) = reference.split_once('#').expect("schema pointer");
                        let file = if document.is_empty() {
                            file
                        } else {
                            document.strip_suffix(".json").expect("schema document")
                        };
                        let key = format!("{file}#{path}");
                        if !reached.contains_key(&key) {
                            reached.insert(key.clone(), Value::Null);
                            let target = schemas[file].pointer(path).expect("schema rule");
                            let body = rule(target, file, schemas, reached);
                            reached.insert(key.clone(), body);
                        }
                        key.into()
                    }
                    "allOf" | "anyOf" | "oneOf" => Value::Array(
                        value
                            .as_array()
                            .expect("rule list")
                            .iter()
                            .map(|part| rule(part, file, schemas, reached))
                            .collect(),
                    ),
                    "properties" => Value::Object(
                        value
                            .as_object()
                            .expect("rule fields")
                            .iter()
                            .map(|(key, part)| (key.clone(), rule(part, file, schemas, reached)))
                            .collect(),
                    ),
                    "additionalProperties"
                    | "propertyNames"
                    | "items"
                    | "not"
                    | "if"
                    | "then"
                    | "else" => rule(value, file, schemas, reached),
                    "type" | "const" | "enum" | "required" | "uniqueItems" | "pattern"
                    | "minProperties" | "maxProperties" | "minItems" | "maxItems" | "minLength"
                    | "maxLength" | "minimum" | "maximum" | "dependentRequired" => value.clone(),
                    "$schema"
                    | "$id"
                    | "$defs"
                    | "description"
                    | "title"
                    | "default"
                    | "x-vis-result-schema-children"
                    | "x-vis-terminal" => return None,
                    _ => panic!("Unknown rule for extension declarations: {name}"),
                };
                Some((name.clone(), selected))
            })
            .collect::<Map<_, _>>(),
    )
}
