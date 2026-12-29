//! JSON that the contract leaves open, and the readers of the generated unions.

use serde::{Deserialize, Deserializer, Serialize, de::DeserializeOwned};
use serde_json::{Map, Value};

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

/// Reads a field that can be null and must be there. Without this, serde reads an absent field as
/// null.
///
/// # Errors
/// The field is absent, or its value does not fit.
pub fn required<'de, T: Deserialize<'de>, D: Deserializer<'de>>(field: D) -> Result<T, D::Error> {
    T::deserialize(field)
}

/// Reads a field of a stored row. A value of another shape reads as the default.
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
