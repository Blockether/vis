//! Backend-neutral codecs of stored values: aggregate keys and JSON projection.

use crate::{Error, Result};
use serde_json::Value;
use vis_codec::{
    storage::{self, StoredValue as S, TextTag},
    wire::{self, EngineValue as E, Key},
};

/// Join a namespace and a name as `ns/name`.
pub fn name(ns: Option<String>, s: String) -> String {
    match ns {
        Some(ns) => format!("{ns}/{s}"),
        None => s,
    }
}

/// Convert JSON to an aggregate payload with string map keys.
pub fn aggregate_content_from_json(value: &Value) -> S {
    storage::from_json(value, false)
}

/// Convert an aggregate payload to JSON for a host service.
pub fn aggregate_content_to_json(value: S) -> Result<Value> {
    Ok(storage::to_json(value)?)
}

pub fn encode_aggregate_key(value: &S) -> Result<String> {
    Ok(wire::aggregate_json_str(&normalize(value)?)?)
}

#[expect(
    clippy::wildcard_enum_match_arm,
    reason = "other stored forms share one rule"
)]
fn normalize(v: &S) -> Result<E> {
    let seq = |items: &[S]| items.iter().map(normalize).collect::<Result<Vec<_>>>();
    let invalid = || Error::from(wire::Error::AggregateValue);
    Ok(match v {
        S::Null => E::Json(Value::Null),
        S::Bool(v) => E::Json((*v).into()),
        S::String(v) => E::Text(v.clone()),
        S::Integer(v) => E::Json((*v).into()),
        S::I8(v) => E::Json((*v).into()),
        S::I16(v) => E::Json((*v).into()),
        S::I32(v) => E::Json((*v).into()),
        S::Char(v) => E::Text(
            char::from_u32(u32::from(*v))
                .ok_or_else(invalid)?
                .to_string(),
        ),
        S::Keyword(ns, name) | S::Symbol(ns, name) => {
            E::Named(self::name(ns.clone(), name.clone()))
        }
        S::Tagged(TextTag::Uuid, n) => E::Text(n.clone()),
        S::Tagged(TextTag::BigInt | TextTag::Decimal, n) => E::Decimal(n.clone()),
        S::F32(v) => E::F32(f32::from_bits(*v)),
        S::F64(v) => E::F64(f64::from_bits(*v)),
        S::Vector(items) | S::List(items) | S::Queue(items) => E::Array(seq(items)?),
        S::Set(items) | S::SortedSet(items) => E::Set(seq(items)?),
        S::Map(items) | S::SortedMap(items) => E::Map(
            items
                .iter()
                .map(|(key, value)| Ok((map_key(key)?, normalize(value)?)))
                .collect::<Result<_>>()?,
        ),
        S::Entry(pair) => E::Array(vec![normalize(&pair.0)?, normalize(&pair.1)?]),
        S::Metadata(pair) => return normalize(&pair.1),
        _ => return Err(invalid()),
    })
}

#[expect(
    clippy::wildcard_enum_match_arm,
    reason = "other stored forms share one rule"
)]
fn map_key(v: &S) -> Result<Key> {
    Ok(match v {
        S::Null => Key::Null,
        S::String(s) => Key::String(s.clone()),
        S::Keyword(ns, s) | S::Symbol(ns, s) => Key::Named(name(ns.clone(), s.clone())),
        S::Bool(v) => Key::Other(v.to_string()),
        S::Integer(v) => Key::Other(v.to_string()),
        _ => Key::Other(match normalize(v)? {
            E::Text(s) | E::Decimal(s) => s,
            E::Json(v) => v.to_string(),
            v @ (E::F32(_) | E::F64(_)) => wire::aggregate_json_str(&v)?,
            _ => return Err(Error::from(wire::Error::AggregateValue)),
        }),
    })
}

// Preserve numeric source types during normalization; the TEXT identifier writer is separate.
#[expect(
    clippy::wildcard_enum_match_arm,
    reason = "other stored forms share one rule"
)]
pub fn normalized_aggregate_state(v: &S) -> Result<S> {
    Ok(match v {
        S::Map(items) | S::SortedMap(items) => {
            let mut out = Vec::new();
            for (key, value) in items {
                let key = match map_key(key)? {
                    Key::Null => "null".into(),
                    Key::String(k) | Key::Named(k) | Key::Other(k) => k,
                };
                out.push((key, normalized_aggregate_state(value)?));
            }
            out.sort_by(|a, b| a.0.encode_utf16().cmp(b.0.encode_utf16()));
            if let Some(key) = out.windows(2).find_map(|pair| match pair {
                [a, b] if a.0 == b.0 => Some(a.0.clone()),
                _ => None,
            }) {
                return Err(wire::Error::AggregateKeyConflict(key).into());
            }
            S::Map(out.into_iter().map(|(k, v)| (S::String(k), v)).collect())
        }
        S::Set(items) | S::SortedSet(items) => {
            let mut out = items
                .iter()
                .map(|v| Ok((encode_aggregate_key(v)?, normalized_aggregate_state(v)?)))
                .collect::<Result<Vec<_>>>()?;
            out.sort_by(|a, b| a.0.encode_utf16().cmp(b.0.encode_utf16()));
            S::Vector(out.into_iter().map(|(_, v)| v).collect())
        }
        S::Vector(items) | S::List(items) | S::Queue(items) => S::Vector(
            items
                .iter()
                .map(normalized_aggregate_state)
                .collect::<Result<_>>()?,
        ),
        S::Entry(pair) => S::Vector(vec![
            normalized_aggregate_state(&pair.0)?,
            normalized_aggregate_state(&pair.1)?,
        ]),
        S::Metadata(pair) => return normalized_aggregate_state(&pair.1),
        other => match normalize(other)? {
            E::Text(s) | E::Named(s) => S::String(s),
            value => {
                wire::aggregate_json_str(&value)?;
                other.clone()
            }
        },
    })
}
