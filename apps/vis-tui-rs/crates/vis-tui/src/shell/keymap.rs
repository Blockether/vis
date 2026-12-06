//! Read the shared chord labels and routes from the wire contract.

use serde_json::Value;
use std::sync::LazyLock;

static MAP: LazyLock<Value> = LazyLock::new(|| {
    serde_json::from_str(include_str!(concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/../../../../packages/vis-contract/resources/vis-contract/schema/keymap.json"
    )))
    .expect("valid key map contract")
});

fn entries(kind: &str) -> impl Iterator<Item = &'static Value> {
    MAP["$defs"][kind]["oneOf"].as_array().into_iter().flatten()
}

fn key(entry: &Value) -> Option<&str> {
    entry["x-vis-key"].as_str()
}

pub fn label(verb: &str) -> Option<String> {
    let action = entries("verb").find(|entry| entry["const"] == verb)?;
    let key = key(action)?;
    let prefix = MAP["x-vis-prefix"].as_str()?;
    if let Some(group) = action["x-vis-group"].as_str() {
        let group = entries("group").find(|entry| entry["const"] == group)?;
        Some(format!("{prefix} {} {key}", self::key(group)?))
    } else {
        Some(format!("{prefix} {key}"))
    }
}

pub fn group(input: &str) -> Option<&'static str> {
    entries("group").find(|entry| key(entry) == Some(input))?["const"].as_str()
}

pub fn action(group: Option<&str>, input: &str) -> Option<&'static str> {
    entries("verb")
        .find(|entry| key(entry) == Some(input) && entry["x-vis-group"].as_str() == group)?["const"]
        .as_str()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn chrome_uses_the_same_chords_it_routes() {
        for (verb, display) in [
            ("toggle-help", "C-x h"),
            ("pick-model", "C-x m c"),
            ("pick-reasoning", "C-x m r"),
        ] {
            assert_eq!(label(verb).as_deref(), Some(display));
            let keys: Vec<_> = display.split_whitespace().collect();
            let g = if keys.len() == 3 {
                group(keys[1])
            } else {
                None
            };
            assert_eq!(action(g, keys[keys.len() - 1]), Some(verb));
        }
    }
}
