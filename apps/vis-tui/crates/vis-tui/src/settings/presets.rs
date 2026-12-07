//! Edit the gateway's preset value without creating a second slot catalog.

use serde_json::{Value, json};

pub(crate) fn list<'a>(value: &'a Value, key: &str) -> &'a [Value] {
    value[key].as_array().map_or(&[], Vec::as_slice)
}

pub fn builtins(options: &Value) -> &[Value] {
    list(options, "builtin")
}
pub fn customs(value: &Value) -> &[Value] {
    list(value, "custom")
}
pub fn slots(options: &Value) -> &[Value] {
    list(options, "slots")
}

pub fn builtin<'a>(options: &'a Value, name: &str) -> Option<&'a Value> {
    builtins(options).iter().find(|row| row["id"] == name)
}

pub fn active<'a>(options: &'a Value, value: &'a Value) -> Option<&'a str> {
    value["active"]
        .as_str()
        .filter(|s| !s.is_empty())
        .or_else(|| builtins(options).first()?.get("id")?.as_str())
}

pub fn label<'a>(options: &'a Value, name: &'a str) -> &'a str {
    builtin(options, name)
        .and_then(|r| r["label"].as_str())
        .unwrap_or(name)
}

pub fn slot_value<'a>(options: &Value, value: &'a Value, preset: &'a str, slot: &str) -> &'a str {
    if !slots(options).iter().any(|row| row["id"] == slot) {
        return "";
    }
    if builtin(options, preset).is_some() {
        return preset;
    }
    customs(value)
        .iter()
        .find(|row| row["name"] == preset)
        .and_then(|row| row["slots"][slot].as_str())
        .unwrap_or("")
}

pub fn preview_body(options: &Value, value: &Value, preset: &str, slot: &str) -> Value {
    json!({"slot":slot, "value":slot_value(options, value, preset, slot)})
}

pub fn choose(value: &Value, preset: &str) -> Value {
    json!({"active":preset, "custom":customs(value)})
}

pub fn add(value: &Value, name: &str, slots: &Value) -> Value {
    let mut list = customs(value).to_vec();
    list.push(json!({"name":name, "slots":slots}));
    json!({"active":name, "custom":list})
}

pub fn change(value: &Value, from: &str, to: &str, slots: &Value) -> Value {
    let current = if value["active"] == from {
        json!(to)
    } else {
        value["active"].clone()
    };
    let next: Vec<_> = customs(value)
        .iter()
        .map(|row| {
            if row["name"] == from {
                json!({"name":to, "slots":slots})
            } else {
                row.clone()
            }
        })
        .collect();
    json!({"active":current, "custom":next})
}

pub fn delete(options: &Value, value: &Value, name: &str) -> Value {
    let current = if value["active"] == name {
        builtins(options)
            .first()
            .map_or(Value::Null, |row| row["id"].clone())
    } else {
        value["active"].clone()
    };
    let next: Vec<_> = customs(value)
        .iter()
        .filter(|row| row["name"] != name)
        .collect();
    json!({"active":current, "custom":next})
}

pub fn full(options: &Value, value: &Value) -> bool {
    options["max_custom"]
        .as_i64()
        .is_some_and(|max| max <= 0 || customs(value).len() as u64 >= max as u64)
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn names_builtins_and_keeps_custom_values_through_rename_and_delete() {
        let options = json!({"builtin":[{"id":"soft","label":"Soft"}],"slots":[{"id":"done"},{"id":"ask"}],"max_custom":1});
        let value = json!({});
        assert_eq!(active(&options, &value), Some("soft"));
        assert_eq!(label(&options, "soft"), "Soft");
        assert_eq!(
            preview_body(&options, &value, "soft", "ask"),
            json!({"slot":"ask","value":"soft"})
        );
        let own = json!({"done":"/tmp/chime.wav"});
        let value = add(&value, "mine", &own);
        assert!(full(&options, &value));
        assert_eq!(preview_body(&options, &value, "mine", "ask")["value"], "");
        let value = change(&value, "mine", "work", &own);
        assert_eq!(active(&options, &value), Some("work"));
        assert_eq!(
            slot_value(&options, &value, "work", "done"),
            "/tmp/chime.wav"
        );
        let value = delete(&options, &value, "work");
        assert_eq!(value, choose(&json!({}), "soft"));
    }
}
