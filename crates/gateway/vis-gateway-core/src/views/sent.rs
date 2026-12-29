//! Fields as an owner of a view sent them. Each door has its own answer to a wrong one.

use serde::{Deserialize, Deserializer, Serialize, de::DeserializeOwned};
use serde_json::{Map, Value, json};

#[derive(Debug, Default, PartialEq)]
pub(crate) enum Sent<T> {
    #[default]
    Absent,
    Null,
    Value(T),
    /// JSON of another shape.
    Wrong,
}

impl<T> Sent<T> {
    pub(crate) const fn is_absent(&self) -> bool {
        matches!(self, Self::Absent)
    }

    /// Absent and null say the same at most doors.
    pub(crate) const fn is_empty(&self) -> bool {
        matches!(self, Self::Absent | Self::Null)
    }

    pub(crate) const fn value(&self) -> Option<&T> {
        match self {
            Self::Value(value) => Some(value),
            Self::Absent | Self::Null | Self::Wrong => None,
        }
    }

    pub(crate) fn into_value(self) -> Option<T> {
        match self {
            Self::Value(value) => Some(value),
            Self::Absent | Self::Null | Self::Wrong => None,
        }
    }

    /// A field that its sender may leave out, but not send in another shape.
    pub(crate) fn fitting(self) -> Result<Option<T>, Misfit> {
        match self {
            Self::Absent => Ok(None),
            Self::Value(value) => Ok(Some(value)),
            Self::Null | Self::Wrong => Err(Misfit),
        }
    }
}

pub(crate) struct Misfit;

impl Sent<String> {
    /// The text without the spaces around it, if there is more.
    pub(crate) fn text(&self) -> Option<&str> {
        self.value().map(String::as_str).and_then(super::nonblank)
    }

    /// True for a field that an SDK program may leave out, but not send empty.
    pub(crate) fn is_absent_or_long(&self) -> bool {
        self.is_absent() || self.value().is_some_and(|text| !text.is_empty())
    }
}

impl<T> From<T> for Sent<T> {
    fn from(value: T) -> Self {
        Self::Value(value)
    }
}

impl<'de, T: DeserializeOwned> Deserialize<'de> for Sent<T> {
    fn deserialize<D: Deserializer<'de>>(from: D) -> Result<Self, D::Error> {
        let value = Value::deserialize(from)?;
        if value.is_null() {
            return Ok(Self::Null);
        }
        Ok(serde_json::from_value(value).map_or(Self::Wrong, Self::Value))
    }
}

/// A value without keys that its type does not have, and without null in place of an absent key.
#[derive(Debug)]
pub(crate) struct Exact<T>(pub(crate) T);

impl<'de, T: Serialize + DeserializeOwned> Deserialize<'de> for Exact<T> {
    fn deserialize<D: Deserializer<'de>>(from: D) -> Result<Self, D::Error> {
        let sent = Value::deserialize(from)?;
        let value = T::deserialize(&sent).map_err(serde::de::Error::custom)?;
        if json!(value) == sent {
            Ok(Self(value))
        } else {
            Err(serde::de::Error::custom("unknown or empty keys"))
        }
    }
}

/// An object that has all keys of a strict type and no others.
/// A derived type alone also reads a list of its fields.
pub(crate) fn strict<'de, D: Deserializer<'de>, T: DeserializeOwned>(
    from: D,
) -> Result<T, D::Error> {
    let row = Map::<String, Value>::deserialize(from)?;
    T::deserialize(row).map_err(serde::de::Error::custom)
}

/// The known keys of an object. JSON of another type has none.
pub(crate) fn fields<T: Default + DeserializeOwned>(row: Value) -> T {
    if row.is_object() {
        serde_json::from_value(row).unwrap_or_default()
    } else {
        T::default()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[derive(Debug, Deserialize, PartialEq)]
    #[serde(deny_unknown_fields)]
    struct Row {
        id: String,
    }

    #[test]
    fn a_strict_type_reads_only_an_object_with_its_keys() {
        let read = |row: Value| strict::<_, Row>(row).ok();
        assert_eq!(read(json!({"id": "a"})), Some(Row { id: "a".into() }));
        for other in [
            json!(["a"]),
            json!({"id": "a", "x": 1}),
            json!({}),
            json!(null),
        ] {
            assert_eq!(read(other), None);
        }
    }
}
