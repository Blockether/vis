//! Aggregate keys and normalized aggregate state, from plain JSON.

use crate::Result;
use serde_json::{Map, Value};
use vis_codec::wire::{self, EngineValue as E, Key};

/// Join a namespace and a name as `ns/name`.
pub fn name(ns: Option<String>, s: String) -> String {
    match ns {
        Some(ns) => format!("{ns}/{s}"),
        None => s,
    }
}

/// The TEXT identifier of an aggregate key or kind.
pub fn encode_aggregate_key(value: &Value) -> Result<String> {
    Ok(wire::aggregate_json_str(&engine(value))?)
}

fn engine(value: &Value) -> E {
    match value {
        Value::String(s) => E::Text(s.clone()),
        Value::Array(items) => E::Array(items.iter().map(engine).collect()),
        Value::Object(map) => E::Map(
            map.iter()
                .map(|(k, v)| (Key::String(k.clone()), engine(v)))
                .collect(),
        ),
        other @ (Value::Null | Value::Bool(_) | Value::Number(_)) => E::Json(other.clone()),
    }
}

/// Sort object keys in UTF-16 order, as the engine does, at every depth.
pub fn normalized_aggregate_state(value: &Value) -> Result<Value> {
    Ok(match value {
        Value::Object(map) => {
            let mut out = map
                .iter()
                .map(|(k, v)| Ok((k.clone(), normalized_aggregate_state(v)?)))
                .collect::<Result<Vec<_>>>()?;
            out.sort_by(|a, b| a.0.encode_utf16().cmp(b.0.encode_utf16()));
            Value::Object(out.into_iter().collect::<Map<_, _>>())
        }
        Value::Array(items) => Value::Array(
            items
                .iter()
                .map(normalized_aggregate_state)
                .collect::<Result<_>>()?,
        ),
        other @ (Value::Null | Value::Bool(_) | Value::Number(_) | Value::String(_)) => {
            other.clone()
        }
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn keys_are_stable_text() {
        assert_eq!(
            encode_aggregate_key(&json!("py-state")).unwrap(),
            "\"py-state\""
        );
        assert_eq!(
            encode_aggregate_key(&json!(["voice", 7])).unwrap(),
            "[\"voice\",7]"
        );
    }

    #[test]
    fn state_keys_sort_at_every_depth() {
        let state =
            normalized_aggregate_state(&json!({"b": {"z": 1, "a": 2}, "a": [ {"y": 1, "x": 2} ]}))
                .unwrap();
        assert_eq!(
            state.to_string(),
            r#"{"a":[{"x":2,"y":1}],"b":{"a":2,"z":1}}"#
        );
    }
}
