//! Read an object as its type, and name the key that is wrong.
//!
//! A model writes the options of some calls itself, so an answer must say which option to repair.

use crate::open::Object;
use core::fmt::{self, Display};
use serde::{
    Deserialize, Deserializer,
    de::{
        DeserializeSeed, MapAccess, Visitor,
        value::{BorrowedStrDeserializer, MapAccessDeserializer},
    },
    forward_to_deserialize_any,
};
use serde_json::{Value, map::Iter};

/// Why an object is not of its type. The key is the innermost one.
#[derive(Clone, Debug, Eq, PartialEq)]
pub(crate) enum Fault {
    /// The type has no such key.
    Unknown(String),
    /// The value of the key has another shape.
    Wrong(String),
    /// The type needs this key.
    Missing(&'static str),
    /// No key tells what is wrong.
    Other(String),
}

impl Display for Fault {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Unknown(key) => write!(out, "unknown key `{key}`"),
            Self::Wrong(key) => write!(out, "the value of `{key}` has another shape"),
            Self::Missing(key) => write!(out, "the key `{key}` is missing"),
            Self::Other(reason) => out.write_str(reason),
        }
    }
}

impl std::error::Error for Fault {}

impl serde::de::Error for Fault {
    fn custom<T: Display>(reason: T) -> Self {
        Self::Other(reason.to_string())
    }

    fn unknown_field(key: &str, _: &'static [&'static str]) -> Self {
        Self::Unknown(key.to_owned())
    }

    fn missing_field(key: &'static str) -> Self {
        Self::Missing(key)
    }
}

/// The value of an object.
///
/// # Errors
/// The first key that does not fit.
pub(crate) fn read<'de, T: Deserialize<'de>>(object: &'de Object) -> Result<T, Fault> {
    T::deserialize(MapAccessDeserializer::new(Rows::of(object)))
}

/// The keys of an object, and the row that is read now.
struct Rows<'de> {
    rows: Iter<'de>,
    row: Option<(&'de String, &'de Value)>,
}

impl<'de> Rows<'de> {
    fn of(object: &'de Object) -> Self {
        Self {
            rows: object.iter(),
            row: None,
        }
    }
}

impl<'de> MapAccess<'de> for Rows<'de> {
    type Error = Fault;

    fn next_key_seed<K: DeserializeSeed<'de>>(
        &mut self,
        seed: K,
    ) -> Result<Option<K::Value>, Fault> {
        self.row = self.rows.next();
        let key = self.row.map(|(key, _)| BorrowedStrDeserializer::new(key));
        key.map(|key| seed.deserialize(key)).transpose()
    }

    fn next_value_seed<V: DeserializeSeed<'de>>(&mut self, seed: V) -> Result<V::Value, Fault> {
        let Some((key, value)) = self.row.take() else {
            return Err(Fault::Other("a value without its key".to_owned()));
        };
        seed.deserialize(Place(value)).map_err(|fault| {
            if matches!(fault, Fault::Other(_)) {
                Fault::Wrong(key.clone())
            } else {
                fault
            }
        })
    }

    fn size_hint(&self) -> Option<usize> {
        Some(self.rows.len())
    }
}

/// A value inside the object. An object in it names its own keys.
struct Place<'de>(&'de Value);

fn wrong(error: &serde_json::Error) -> Fault {
    Fault::Other(error.to_string())
}

impl<'de> Deserializer<'de> for Place<'de> {
    type Error = Fault;

    fn deserialize_any<V: Visitor<'de>>(self, visitor: V) -> Result<V::Value, Fault> {
        if let Value::Object(object) = self.0 {
            visitor.visit_map(Rows::of(object))
        } else {
            self.0
                .deserialize_any(visitor)
                .map_err(|error| wrong(&error))
        }
    }

    fn deserialize_option<V: Visitor<'de>>(self, visitor: V) -> Result<V::Value, Fault> {
        if self.0.is_null() {
            visitor.visit_none()
        } else {
            visitor.visit_some(self)
        }
    }

    fn deserialize_newtype_struct<V: Visitor<'de>>(
        self,
        _: &'static str,
        visitor: V,
    ) -> Result<V::Value, Fault> {
        visitor.visit_newtype_struct(self)
    }

    fn deserialize_enum<V: Visitor<'de>>(
        self,
        name: &'static str,
        words: &'static [&'static str],
        visitor: V,
    ) -> Result<V::Value, Fault> {
        self.0
            .deserialize_enum(name, words, visitor)
            .map_err(|error| wrong(&error))
    }

    forward_to_deserialize_any! {
        bool i8 i16 i32 i64 i128 u8 u16 u32 u64 u128 f32 f64 char str string bytes byte_buf
        unit unit_struct seq tuple tuple_struct map struct identifier ignored_any
    }
}

#[cfg(test)]
mod tests {
    use super::{Fault, read};
    use crate::{nullable::Nullable, open::Object};
    use serde::Deserialize;
    use serde_json::{Value, json};

    #[derive(Debug, Deserialize, PartialEq)]
    #[serde(deny_unknown_fields)]
    struct Outer {
        inner: Inner,
        #[serde(default)]
        rows: Vec<Inner>,
    }

    #[derive(Debug, Deserialize, PartialEq)]
    #[serde(deny_unknown_fields)]
    struct Inner {
        count: f64,
        #[serde(default)]
        word: Nullable<Word>,
    }

    #[derive(Debug, Deserialize, PartialEq)]
    #[serde(rename_all = "snake_case")]
    enum Word {
        One,
    }

    fn object(value: Value) -> Object {
        serde_json::from_value(value).unwrap()
    }

    #[test]
    fn an_object_reads_as_its_type() {
        let inner = |word| Inner { count: 2.0, word };
        let given =
            object(json!({"inner":{"count":2,"word":"one"},"rows":[{"count":2,"word":null}]}));
        let read: Outer = read(&given).unwrap();
        assert_eq!(read.inner, inner(Nullable::Value(Word::One)));
        assert_eq!(read.rows, [inner(Nullable::Null)]);
    }

    #[test]
    fn a_fault_names_the_innermost_key() {
        for (given, fault) in [
            (json!({"other":1}), Fault::Unknown("other".into())),
            (
                json!({"inner":{"count":1,"other":1}}),
                Fault::Unknown("other".into()),
            ),
            (json!({"inner":{"count":"1"}}), Fault::Wrong("count".into())),
            (
                json!({"inner":{"count":1,"word":"two"}}),
                Fault::Wrong("word".into()),
            ),
            (json!({"inner":[]}), Fault::Wrong("inner".into())),
            (json!({"inner":{}}), Fault::Missing("count")),
            (json!({}), Fault::Missing("inner")),
            (
                json!({"inner":{"count":1},"rows":[{"count":null}]}),
                Fault::Wrong("rows".into()),
            ),
        ] {
            assert_eq!(read::<Outer>(&object(given)), Err(fault));
        }
    }
}
