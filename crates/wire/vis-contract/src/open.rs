//! JSON that the contract leaves open, and the readers of the generated unions.

use serde::{
    Deserialize, Deserializer, Serialize, Serializer,
    de::{DeserializeOwned, Error as _, MapAccess, Visitor, value::MapAccessDeserializer},
};
use serde_json::{Map, Value};
use std::{
    fmt::{self, Formatter},
    marker::PhantomData,
};

use crate::nullable::Nullable;

/// Any JSON. Only a place that the contract leaves open has this type.
pub type Any = Value;
/// An object whose keys the contract does not know.
pub type Object = Map<String, Value>;

/// A flag that is only sent when it is true.
#[derive(Clone, Copy, Debug, Default, Eq, PartialEq, Deserialize, Serialize)]
#[serde(try_from = "bool", into = "bool")]
pub struct True;

impl From<True> for bool {
    fn from(_: True) -> Self {
        true
    }
}

impl TryFrom<bool> for True {
    type Error = &'static str;

    fn try_from(flag: bool) -> Result<Self, Self::Error> {
        flag.then_some(Self).ok_or("This flag can only be true.")
    }
}

/// A number that keeps whether it came as a whole one.
#[derive(Clone, Copy, Debug, PartialEq)]
pub enum Number {
    Whole(i64),
    Real(f64),
}

impl Number {
    #[expect(
        clippy::as_conversions,
        clippy::cast_precision_loss,
        reason = "JavaScript reads the same nearest number"
    )]
    #[must_use]
    pub const fn as_f64(self) -> f64 {
        match self {
            Self::Whole(value) => value as f64,
            Self::Real(value) => value,
        }
    }

    #[must_use]
    pub const fn is_whole(self) -> bool {
        matches!(self, Self::Whole(_))
    }
}

impl Serialize for Number {
    fn serialize<S: Serializer>(&self, out: S) -> Result<S::Ok, S::Error> {
        match self {
            Self::Whole(value) => out.serialize_i64(*value),
            Self::Real(value) => out.serialize_f64(*value),
        }
    }
}

impl<'de> Deserialize<'de> for Number {
    fn deserialize<D: Deserializer<'de>>(from: D) -> Result<Self, D::Error> {
        let number = serde_json::Number::deserialize(from)?;
        let real = || number.as_f64().map(Self::Real);
        let value = number.as_i64().map(Self::Whole).or_else(real);
        value.ok_or_else(|| D::Error::custom("number out of range"))
    }
}

/// Values by name, in the order in which they came. A form has few of them.
#[derive(Clone, Debug, PartialEq)]
pub struct Named<T>(Vec<(String, T)>);

impl<T> Named<T> {
    #[must_use]
    pub fn get(&self, name: &str) -> Option<&T> {
        let row = self.0.iter().find(|(known, _)| known == name);
        row.map(|(_, value)| value)
    }

    #[must_use]
    pub fn get_mut(&mut self, name: &str) -> Option<&mut T> {
        let row = self.0.iter_mut().find(|(known, _)| known == name);
        row.map(|(_, value)| value)
    }

    /// Put `value` in the place of the one with its name, or at the end.
    pub fn insert(&mut self, name: String, value: T) {
        match self.get_mut(&name) {
            Some(old) => *old = value,
            None => self.0.push((name, value)),
        }
    }

    /// Take the value out. The others keep their order.
    pub fn remove(&mut self, name: &str) -> Option<T> {
        let place = self.0.iter().position(|(known, _)| known == name)?;
        Some(self.0.remove(place).1)
    }

    pub fn iter(&self) -> impl Iterator<Item = (&str, &T)> {
        self.0.iter().map(|(name, value)| (name.as_str(), value))
    }
}

impl<T> Default for Named<T> {
    fn default() -> Self {
        Self(Vec::new())
    }
}

impl<T> FromIterator<(String, T)> for Named<T> {
    fn from_iter<I: IntoIterator<Item = (String, T)>>(rows: I) -> Self {
        let mut named = Self::default();
        for (name, value) in rows {
            named.insert(name, value);
        }
        named
    }
}

impl<T: Serialize> Serialize for Named<T> {
    fn serialize<S: Serializer>(&self, out: S) -> Result<S::Ok, S::Error> {
        out.collect_map(self.iter())
    }
}

struct NamedRows<T>(PhantomData<T>);

impl<'de, T: Deserialize<'de>> Visitor<'de> for NamedRows<T> {
    type Value = Named<T>;

    fn expecting(&self, out: &mut Formatter<'_>) -> fmt::Result {
        out.write_str("an object")
    }

    fn visit_map<A: MapAccess<'de>>(self, mut rows: A) -> Result<Named<T>, A::Error> {
        let mut named = Named::default();
        while let Some((name, value)) = rows.next_entry()? {
            named.insert(name, value);
        }
        Ok(named)
    }
}

impl<'de, T: Deserialize<'de>> Deserialize<'de> for Named<T> {
    fn deserialize<D: Deserializer<'de>>(from: D) -> Result<Self, D::Error> {
        from.deserialize_map(NamedRows(PhantomData))
    }
}

/// Write the fields of a typed row over those of an open object.
pub fn write_fields(fields: &mut Object, row: impl Serialize) {
    fields.extend(fields_of(row));
}

/// The fields of a typed row, for a place that the contract leaves open.
pub fn fields_of(row: impl Serialize) -> Object {
    match serde_json::to_value(row) {
        Ok(Value::Object(fields)) => fields,
        _ => Object::new(),
    }
}

/// Serde also accepts positional arrays for structs. A strict nullable object does not.
pub(crate) fn nullable_object<'de, D: Deserializer<'de>, T: DeserializeOwned>(
    from: D,
) -> Result<Nullable<T>, D::Error> {
    Option::<Object>::deserialize(from)?
        .map(|fields| serde_json::from_value(Value::Object(fields)))
        .transpose()
        .map(Nullable::from)
        .map_err(D::Error::custom)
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

/// Objects that the word in the field [`Self::TAG`] tells apart.
pub(crate) trait Tagged: Sized {
    type Word: DeserializeOwned;
    const TAG: &'static str;

    /// The object with this word, from its other fields.
    fn read<'de, D: Deserializer<'de>>(word: Self::Word, fields: D) -> Result<Self, D::Error>;
}

/// Read such an object. Vis writes the word first, so the fields behind it need no copy.
pub(crate) fn tagged<'de, T: Tagged, D: Deserializer<'de>>(from: D) -> Result<T, D::Error> {
    from.deserialize_map(Reader(PhantomData))
}

struct Reader<T>(PhantomData<T>);

impl<'de, T: Tagged> Visitor<'de> for Reader<T> {
    type Value = T;

    fn expecting(&self, out: &mut Formatter<'_>) -> fmt::Result {
        write!(out, "an object with the field `{}`", T::TAG)
    }

    fn visit_map<A: MapAccess<'de>>(self, mut from: A) -> Result<T, A::Error> {
        let mut fields = Object::new();
        let word = loop {
            let key: String = needed(from.next_key()?, T::TAG).map_err(A::Error::custom)?;
            if key == T::TAG {
                break from.next_value()?;
            }
            fields.insert(key, from.next_value()?);
        };
        if fields.is_empty() {
            return T::read(word, MapAccessDeserializer::new(from));
        }
        while let Some((key, value)) = from.next_entry()? {
            fields.insert(key, value);
        }
        T::read(word, Value::Object(fields)).map_err(A::Error::custom)
    }
}

/// The fields of one variant.
pub(crate) fn boxed<'de, T: Deserialize<'de>, D: Deserializer<'de>>(
    fields: D,
) -> Result<Box<T>, D::Error> {
    T::deserialize(fields).map(Box::new)
}

/// The fields of a variant that has none.
pub(crate) fn nothing<'de, D: Deserializer<'de>>(fields: D) -> Result<(), D::Error> {
    let fields = Object::deserialize(fields)?;
    let refuse = |key: &String| Err(D::Error::unknown_field(key, &[]));
    fields.keys().next().map_or(Ok(()), refuse)
}

/// Give a field the value of an operation, when it has one.
pub(crate) fn put<T: Clone>(field: &mut T, given: Option<&T>) {
    if let Some(given) = given {
        field.clone_from(given);
    }
}

/// The same for a field that can be absent.
pub(crate) fn put_some<T: Clone>(field: &mut Option<T>, given: Option<&T>) {
    if given.is_some() {
        *field = given.cloned();
    }
}

/// The same for a field that can be null.
pub(crate) fn put_nullable<T: Clone>(field: &mut Nullable<T>, given: &Nullable<T>) {
    if !given.is_absent() {
        field.clone_from(given);
    }
}

/// The same for a field that the contract leaves open.
pub(crate) fn put_json(field: &mut Option<Any>, given: Option<impl Serialize>) {
    if let Some(given) = given {
        *field = serde_json::to_value(given).ok();
    }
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
