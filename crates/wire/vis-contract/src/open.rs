//! JSON that the contract leaves open, and the readers of the generated unions.

use serde::{
    Deserialize, Deserializer, Serialize,
    de::{DeserializeOwned, value::MapDeserializer},
};
use serde_json::{Map, Value};
use std::{cell::Cell, iter};

/// Any JSON. Only a place that the contract leaves open has this type.
pub type Any = Value;
/// An object whose keys the contract does not know.
pub type Object = Map<String, Value>;

/// The fields of a typed row, for a place that the contract leaves open.
pub fn fields_of(row: impl Serialize) -> Object {
    match serde_json::to_value(row) {
        Ok(Value::Object(fields)) => fields,
        _ => Object::new(),
    }
}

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

/// The same for a list. A row of another shape is left out.
///
/// # Errors
/// The value is not JSON.
pub fn fitting_rows<'de, T: DeserializeOwned, D: Deserializer<'de>>(
    rows: D,
) -> Result<Vec<T>, D::Error> {
    let rows: Vec<Value> = or_default(rows)?;
    let fitting = rows.into_iter().map(serde_json::from_value);
    Ok(fitting.filter_map(Result::ok).collect())
}

/// The value of `fields`. A field that does not fit counts as absent, so a needed one gives `None`.
pub(crate) fn fitting<T: DeserializeOwned>(fields: &Object) -> Option<T> {
    let mut odd = Vec::new();
    loop {
        let at = Cell::new(None);
        let known = fields.iter().filter(|(key, _)| !odd.contains(key));
        let known = known.map(|(key, value)| {
            at.set(Some(key));
            (key.as_str(), value)
        });
        // An error after the last field is not about its value.
        let end = iter::from_fn(|| {
            at.set(None);
            None
        });
        let read = T::deserialize(MapDeserializer::<_, serde_json::Error>::new(
            known.chain(end),
        ));
        match read {
            Ok(value) => return Some(value),
            Err(_) => odd.push(at.get()?),
        }
    }
}

/// Move the list `name` out of a stored object, which keeps an empty one.
pub(crate) fn take_rows(fields: &mut Object, name: &str) -> Option<Vec<Value>> {
    match fields.insert(name.to_owned(), Value::Array(Vec::new())) {
        Some(Value::Array(rows)) => Some(rows),
        _ => None,
    }
}
