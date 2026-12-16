//! Keep only the contract rules read by the settings validator.

use serde_json::{Map, Value, json};
use std::{collections::BTreeMap, path::Path};

const GATEWAY: &[&str] = &[
    "models_value",
    "presets_value",
    "settings_batch",
    "setting_preview",
    "settings_target",
];

pub(crate) fn project(root: &Path) -> Vec<u8> {
    let schemas: BTreeMap<_, _> = ["config", "gateway", "toggle", "runtime", "runtime-package"]
        .into_iter()
        .map(|name| (name, super::openapi::read_schema(root, name)))
        .collect();
    let mut defs = BTreeMap::<(&str, String), Value>::new();
    let config = rule(&schemas["config"], "config", &schemas, &mut defs);
    for &name in GATEWAY {
        let reference = json!({"$ref":format!("#/$defs/{name}")});
        rule(&reference, "gateway", &schemas, &mut defs);
    }
    let distribution =
        std::fs::read(root.join("contract/engine/resources/META-INF/vis/distribution.json"))
            .expect("read Vis distribution");
    let distribution: Value =
        serde_json::from_slice(&distribution).expect("parse Vis distribution");
    let mut out = json!({"config":config,"gateway":{},"toggle":{},"distribution":{
        "runtime":distribution["runtime"], "legacy_runtime_settings":distribution["legacy_runtime_settings"]
    }});
    for ((file, name), schema) in defs {
        out[file]["$defs"][name] = schema;
    }
    let mut bytes = serde_json::to_vec(&out).expect("encode config rules");
    bytes.push(b'\n');
    bytes
}

fn rule<'a>(
    origin: &Value,
    file: &'a str,
    schemas: &BTreeMap<&'a str, Value>,
    reached: &mut BTreeMap<(&'a str, String), Value>,
) -> Value {
    let Some(fields) = origin.as_object() else {
        return origin.clone();
    };
    let mut out = Map::new();
    for (name, value) in fields {
        let selected = match name.as_str() {
            "$ref" => {
                let (doc, path) = value.as_str().unwrap().split_once('#').unwrap();
                let home = if doc.is_empty() {
                    file
                } else {
                    schemas
                        .get_key_value(doc.strip_suffix(".json").unwrap())
                        .unwrap_or_else(|| panic!("Unknown schema in config reference: {doc}"))
                        .0
                };
                let key = path
                    .strip_prefix("/$defs/")
                    .unwrap()
                    .split('/')
                    .next()
                    .unwrap();
                let key = (home, key.to_owned());
                if !reached.contains_key(&key) {
                    reached.insert(key.clone(), Value::Null);
                    let body = rule(&schemas[home]["$defs"][&key.1], home, schemas, reached);
                    reached.insert(key, body);
                }
                value.clone()
            }
            "allOf" | "anyOf" | "oneOf" => Value::Array(
                value
                    .as_array()
                    .unwrap()
                    .iter()
                    .map(|part| rule(part, file, schemas, reached))
                    .collect(),
            ),
            "properties" | "patternProperties" => Value::Object(
                value
                    .as_object()
                    .unwrap()
                    .iter()
                    .map(|(key, part)| (key.clone(), rule(part, file, schemas, reached)))
                    .collect(),
            ),
            "additionalProperties" | "propertyNames" | "items" | "not" | "if" | "then" | "else" => {
                rule(value, file, schemas, reached)
            }
            "type" | "const" | "enum" | "required" | "uniqueItems" | "pattern"
            | "minProperties" | "maxProperties" | "minItems" | "maxItems" | "minLength"
            | "maxLength" | "minimum" | "maximum" => value.clone(),
            _ => continue,
        };
        out.insert(name.clone(), selected);
    }
    Value::Object(out)
}
