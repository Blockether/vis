//! Convert existing JSON store arguments to typed values. Use StoredValue for lossless edits.
use crate::Result;
use serde_json::Value;
pub(crate) use vis_codec::storage::from_json as typed;
use vis_codec::storage::{self, StoredValue as S};

const MAX_FRAME: usize = i32::MAX as usize;

pub(crate) fn unpack(bytes: &[u8]) -> Result<S> {
    Ok(storage::unpack(bytes, MAX_FRAME)?)
}
pub(crate) fn text(bytes: &[u8]) -> Result<Option<String>> {
    Ok(storage::vis_text(Some(bytes), MAX_FRAME)?)
}
pub(crate) fn pack(value: &Value) -> Result<Vec<u8>> {
    Ok(storage::pack(&typed(value, true))?)
}
pub(crate) fn pack_string_keys(value: &Value) -> Result<Vec<u8>> {
    Ok(storage::pack(&typed(value, false))?)
}
/// Use the stored map key types, including opaque string-keyed model input.
pub(crate) fn pack_prompt_cache(value: &Value) -> Result<Vec<u8>> {
    fn stamp(key: &str, value: &Value) -> S {
        match key {
            "input" | "baseline" => return typed(value, false),
            "svar/cache-ttl" if value.is_string() => {
                return S::Keyword(None, value.as_str().unwrap_or_default().into());
            }
            "route" if value.is_array() => {
                let mut out: Vec<_> = value
                    .as_array()
                    .into_iter()
                    .flatten()
                    .map(|v| typed(v, false))
                    .collect();
                if let Some(first) = out.first_mut()
                    && let S::String(provider) = first
                {
                    let provider = std::mem::take(provider);
                    *first = S::Keyword(None, provider);
                }
                return S::Vector(out);
            }
            _ => (),
        }
        match value {
            Value::Object(object) => S::Map(
                object
                    .iter()
                    .map(|(key, value)| {
                        let (ns, name) = key
                            .split_once('/')
                            .map_or((None, key.as_str()), |(ns, name)| (Some(ns.into()), name));
                        (S::Keyword(ns, name.into()), stamp(key, value))
                    })
                    .collect(),
            ),
            Value::Array(values) => S::Vector(values.iter().map(|v| stamp("", v)).collect()),
            value => typed(value, true),
        }
    }
    Ok(storage::pack(&stamp("", value))?)
}

pub(crate) fn json(bytes: &[u8]) -> Result<Value> {
    project(unpack(bytes)?)
}

pub(crate) fn name(ns: Option<String>, s: String) -> String {
    match ns {
        Some(ns) => format!("{ns}/{s}"),
        None => s,
    }
}

pub(crate) fn project(value: S) -> Result<Value> {
    Ok(storage::to_json(value)?)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn typed_frame_keeps_tags_and_distinct_keys() {
        let fixture = storage::parse_document(include_bytes!(
            "../../../../contract/fixtures/storage-codec.json"
        ))
        .unwrap();
        let v = S::Map(vec![
            (S::String("same".into()), fixture),
            (S::Keyword(None, "same".into()), S::Bool(true)),
        ]);
        let frame = storage::pack(&v).unwrap();
        assert_eq!(unpack(&frame).unwrap(), v);
        assert!(json(&frame).is_err());
    }
}
