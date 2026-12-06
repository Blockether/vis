//! Defaults and limits from the same view contract that the gateway uses.

use serde_json::Value;
use std::sync::LazyLock;

static SCHEMA: LazyLock<Value> = LazyLock::new(|| {
    serde_json::from_str(include_str!(concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/../../../../packages/vis-contract/resources/vis-contract/schema/view.json"
    )))
    .expect("valid view contract")
});

pub fn definition(name: &str) -> &'static Value {
    &SCHEMA["$defs"][name]
}

pub fn component(kind: &str) -> &'static Value {
    definition("component")["oneOf"]
        .as_array()
        .into_iter()
        .flatten()
        .find(|def| def["properties"]["type"]["const"] == kind)
        .unwrap_or(&Value::Null)
}

pub fn number(kind: &str, key: &str) -> Option<f64> {
    component(kind)["properties"][key]["default"].as_f64()
}

pub fn log_page_size() -> usize {
    component("log")["properties"]["window_lines"]["default"]
        .as_u64()
        .expect("log window bound") as usize
}

pub fn note_chars() -> usize {
    definition("live_result")["properties"]["note"]["maxLength"]
        .as_u64()
        .expect("operator note bound") as usize
}

pub fn select_fold_at() -> usize {
    component("select")["x-vis-fold-at"]
        .as_u64()
        .expect("select fold threshold") as usize
}

pub fn otp_length() -> usize {
    number("otp", "max_length").expect("default OTP length") as usize
}

pub fn item_key(kind: &str) -> Option<&'static str> {
    // These are the collections to which remove/clear/replace apply. Read the
    // field name from the schema's component data, not from an alias table.
    let properties = component(kind)["properties"].as_object()?;
    let k = match kind {
        "board" => "issues",
        "table" => "rows",
        "chart" => "series",
        "scene" => "objects",
        "canvas" => "cards",
        "diff" => "threads",
        _ => {
            return properties
                .iter()
                .find(|(_, v)| v["default"].as_array().is_some_and(Vec::is_empty))
                .map(|(k, _)| k.as_str());
        }
    };
    properties.get_key_value(k).map(|(k, _)| k.as_str())
}

pub fn is_input(kind: &str) -> bool {
    component(kind)["properties"].get("is_required").is_some()
}
