//! Keep only the contract rules used by the View gateway.

use serde_json::{Map, Value};

pub(crate) fn generate(schema: &Value, common: &Value) -> Vec<u8> {
    let source = &schema["$defs"];
    let mut used = Map::new();
    for name in [
        "anchor",
        "app_scope",
        "component",
        "input_view",
        "live_op",
        "live_view",
        "operator_action",
        "placement",
        "settlement_reason",
        "submission_status",
    ] {
        keep(name, source, &mut used);
    }
    // The fault line templates of the contract, for the node refusal text.
    let mut messages = common["x-vis-error-messages"].clone();
    if let Some(table) = messages.as_object_mut() {
        table.remove("description");
        table.remove("rules");
    }
    used.insert("$messages".into(), messages);
    let mut compact = Value::Object(used);
    compact.sort_all_objects();
    serde_json::to_vec(&compact).expect("encode View rules")
}

fn keep(name: &str, source: &Value, used: &mut Map<String, Value>) {
    if !used.contains_key(name) {
        used.insert(name.into(), Value::Null);
        let rule = source.get(name).expect("View definition");
        let compact = rule_keys(rule, source, used);
        used.insert(name.into(), compact);
    }
}

fn rule_keys(rule: &Value, source: &Value, used: &mut Map<String, Value>) -> Value {
    let Some(fields) = rule.as_object() else {
        return rule.clone();
    };
    Value::Object(
        fields
            .iter()
            .filter_map(|(key, value)| {
                let retained = match key.as_str() {
                    "$ref" => {
                        if let Some(path) = value.as_str().and_then(|s| s.strip_prefix("#/$defs/"))
                        {
                            keep(
                                path.split('/').next().expect("View definition name"),
                                source,
                                used,
                            );
                        }
                        value.clone()
                    }
                    "allOf" | "anyOf" | "oneOf" => Value::Array(
                        value
                            .as_array()
                            .expect("rule list")
                            .iter()
                            .map(|r| rule_keys(r, source, used))
                            .collect(),
                    ),
                    "properties" => Value::Object(
                        value
                            .as_object()
                            .expect("rule properties")
                            .iter()
                            .map(|(key, rule)| (key.clone(), rule_keys(rule, source, used)))
                            .collect(),
                    ),
                    "additionalProperties" | "else" | "if" | "items" | "not" | "then" => {
                        rule_keys(value, source, used)
                    }
                    "const"
                    | "default"
                    | "enum"
                    | "maxItems"
                    | "maximum"
                    | "maxLength"
                    | "maxProperties"
                    | "minItems"
                    | "minimum"
                    | "minLength"
                    | "minProperties"
                    | "required"
                    | "type"
                    | "uniqueItems"
                    | "x-vis-fill"
                    | "x-vis-patch-targets" => value.clone(),
                    _ => return None,
                };
                Some((key.clone(), retained))
            })
            .collect(),
    )
}
