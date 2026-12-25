//! Readers for the JSON of other programs. Use them with `#[serde(default, …)]`.
use serde::{Deserialize, Deserializer, de::DeserializeOwned};
use serde_json::Value;

/// A value of another type counts as absent, so one odd key does not hide a report.
///
/// # Errors
/// The input is not valid JSON.
pub fn or_default<'de, D: Deserializer<'de>, T: DeserializeOwned + Default>(
    from: D,
) -> Result<T, D::Error> {
    Ok(T::deserialize(Value::deserialize(from)?).unwrap_or_default())
}

/// The rows that fit.
///
/// # Errors
/// The input is not valid JSON.
pub fn rows<'de, D: Deserializer<'de>, T: DeserializeOwned>(from: D) -> Result<Vec<T>, D::Error> {
    let rows: Vec<Value> = or_default(from)?;
    Ok(rows
        .into_iter()
        .filter_map(|row| T::deserialize(row).ok())
        .collect())
}
