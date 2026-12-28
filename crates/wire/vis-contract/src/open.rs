//! JSON that the contract leaves open, and the readers of the generated unions.

use serde::{Deserialize, Deserializer, de::DeserializeOwned};
use serde_json::{Map, Value};

/// Any JSON. Only a place that the contract leaves open has this type.
pub type Any = Value;
/// An object whose keys the contract does not know.
pub type Object = Map<String, Value>;

/// A field that its variant must have.
pub(crate) fn needed<T>(value: Option<T>, name: &str) -> Result<T, String> {
    value.ok_or_else(|| format!("missing field `{name}`"))
}

/// A field whose type depends on the variant.
pub(crate) fn field<T: DeserializeOwned>(
    value: Option<Value>,
    name: &str,
) -> Result<Option<T>, String> {
    let value = value.map(serde_json::from_value).transpose();
    value.map_err(|error| format!("field `{name}`: {error}"))
}

/// The same for a field that its variant must have.
pub(crate) fn needed_field<T: DeserializeOwned>(
    value: Option<Value>,
    name: &str,
) -> Result<T, String> {
    needed(field(value, name)?, name)
}

pub(crate) fn exact<T: DeserializeOwned>(value: Value) -> Result<T, String> {
    serde_json::from_value(value).map_err(|error| error.to_string())
}

/// Reads a field of a stored row. A value of another shape reads as the default, so that a row of
/// an older gateway stays readable.
///
/// # Errors
/// The value is not JSON.
pub fn or_default<'de, T: Default + DeserializeOwned, D: Deserializer<'de>>(
    row: D,
) -> Result<T, D::Error> {
    let value = Value::deserialize(row)?;
    Ok(serde_json::from_value(value).unwrap_or_default())
}

/// The value of `fields`, without the fields that alone do not fit. `None` when a needed one
/// does not.
pub(crate) fn fitting<T: DeserializeOwned>(
    fields: Map<String, Value>,
    needed: &[&str],
) -> Option<T> {
    let (mut kept, others): (Map<_, _>, Map<_, _>) = fields
        .into_iter()
        .partition(|(key, _)| needed.contains(&key.as_str()));
    let fits = |fields: &Map<String, Value>| T::deserialize(fields).ok();
    fits(&kept)?;
    for (key, value) in others {
        kept.insert(key.clone(), value);
        if fits(&kept).is_none() {
            kept.remove(&key);
        }
    }
    fits(&kept)
}
