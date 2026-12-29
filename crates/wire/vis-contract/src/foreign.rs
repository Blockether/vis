//! Read the JSON of another program: a model provider, an MCP server, an authorization server.
//! A value of another type counts as absent, so one odd key does not refuse the whole answer.
//!
//! The readers are for `#[serde(deserialize_with = "...")]` in a struct with `#[serde(default)]`.
//! They read straight from the text and keep only the keys of the struct.
#![expect(
    clippy::missing_errors_doc,
    reason = "each reader fails only when its input is not JSON"
)]

use core::{fmt, marker::PhantomData};
use serde::{
    Deserialize, Deserializer,
    de::{
        DeserializeSeed, IgnoredAny, MapAccess, SeqAccess, Visitor,
        value::{CowStrDeserializer, MapAccessDeserializer},
    },
};
use serde_json::{Map, Value};
use std::borrow::Cow;

/// The object in `json`. JSON of another type gives the default.
pub fn read<'a, T: Deserialize<'a> + Default>(json: &'a str) -> serde_json::Result<T> {
    let mut from = serde_json::Deserializer::from_str(json);
    object(&mut from)
        .and_then(|value| from.end().map(|()| value))
        // A struct refuses a key that comes twice. A `Value` has the last one.
        .or_else(|_| object(serde_json::from_str::<Value>(json)?))
}

/// The known keys of a `&Value` or of a `&Map`. JSON of another type gives the default.
#[must_use]
pub fn view<'a, T: Deserialize<'a> + Default>(value: impl Deserializer<'a>) -> T {
    object(value).unwrap_or_default()
}

/// A text.
pub fn word<'de, D: Deserializer<'de>>(from: D) -> Result<Option<Cow<'de, str>>, D::Error> {
    from.deserialize_any(Word)
}

/// A text that the value keeps.
pub fn string<'de, D: Deserializer<'de>>(from: D) -> Result<Option<String>, D::Error> {
    word(from).map(|text| text.map(Cow::into_owned))
}

/// A text, empty when it is absent.
pub fn text<'de, D: Deserializer<'de>>(from: D) -> Result<Cow<'de, str>, D::Error> {
    word(from).map(Option::unwrap_or_default)
}

/// A text that is more than spaces.
pub fn filled<'de, D: Deserializer<'de>>(from: D) -> Result<Option<String>, D::Error> {
    let text = word(from)?.filter(|text| !text.trim().is_empty());
    Ok(text.map(Cow::into_owned))
}

/// A text without the spaces around it, when it is more than spaces.
pub fn trimmed<'de, D: Deserializer<'de>>(from: D) -> Result<Option<String>, D::Error> {
    let text = word(from)?.map(|text| text.trim().to_owned());
    Ok(text.filter(|text| !text.is_empty()))
}

/// A whole number that is not negative.
pub fn count<'de, D: Deserializer<'de>>(from: D) -> Result<Option<u64>, D::Error> {
    Ok(Value::deserialize(from)?.as_u64())
}

/// A whole number.
pub fn integer<'de, D: Deserializer<'de>>(from: D) -> Result<Option<i64>, D::Error> {
    Ok(Value::deserialize(from)?.as_i64())
}

/// A finite number.
pub fn number<'de, D: Deserializer<'de>>(from: D) -> Result<Option<f64>, D::Error> {
    let number = Value::deserialize(from)?.as_f64();
    Ok(number.filter(|number| number.is_finite()))
}

/// True or false.
pub fn flag<'de, D: Deserializer<'de>>(from: D) -> Result<Option<bool>, D::Error> {
    Ok(Value::deserialize(from)?.as_bool())
}

/// A field that is there. So null is no absent field: only a type that reads null takes it.
pub fn given<'de, D: Deserializer<'de>, T: Deserialize<'de>>(
    from: D,
) -> Result<Option<T>, D::Error> {
    T::deserialize(from).map(Some)
}

/// The known keys of an object.
pub fn maybe<'de, D, T>(from: D) -> Result<Option<T>, D::Error>
where
    D: Deserializer<'de>,
    T: Deserialize<'de>,
{
    from.deserialize_any(Fields(PhantomData))
}

/// The known keys of an object. The default when it is absent.
pub fn object<'de, D, T>(from: D) -> Result<T, D::Error>
where
    D: Deserializer<'de>,
    T: Deserialize<'de> + Default,
{
    maybe(from).map(Option::unwrap_or_default)
}

/// The known keys of an object whose key is there. JSON of another type gives the default.
pub fn present<'de, D, T>(from: D) -> Result<Option<T>, D::Error>
where
    D: Deserializer<'de>,
    T: Deserialize<'de> + Default,
{
    object(from).map(Some)
}

/// An object whose keys are names.
pub fn fields<'de, D>(from: D) -> Result<Option<Map<String, Value>>, D::Error>
where
    D: Deserializer<'de>,
{
    let Value::Object(fields) = Value::deserialize(from)? else {
        return Ok(None);
    };
    Ok(Some(fields))
}

/// The known keys of each object in a list. A row of another type is the default, so that each
/// row keeps its place.
pub fn list<'de, D, T>(from: D) -> Result<Option<Vec<T>>, D::Error>
where
    D: Deserializer<'de>,
    T: Deserialize<'de> + Default,
{
    from.deserialize_any(Rows(PhantomData))
}

/// The same, empty when the list is absent.
pub fn rows<'de, D, T>(from: D) -> Result<Vec<T>, D::Error>
where
    D: Deserializer<'de>,
    T: Deserialize<'de> + Default,
{
    list(from).map(Option::unwrap_or_default)
}

/// The texts of a list. Empty when the list is absent.
pub fn words<'de, D: Deserializer<'de>>(from: D) -> Result<Vec<String>, D::Error> {
    let texts = values(from)?.into_iter().filter_map(|row| {
        let Value::String(text) = row else {
            return None;
        };
        Some(text)
    });
    Ok(texts.collect())
}

/// The same, and a text that needs no change is not copied.
pub fn texts<'de, D: Deserializer<'de>>(from: D) -> Result<Vec<Cow<'de, str>>, D::Error> {
    from.deserialize_any(Texts).map(Option::unwrap_or_default)
}

/// The rows of a list as they are. Empty when the list is absent.
pub fn values<'de, D: Deserializer<'de>>(from: D) -> Result<Vec<Value>, D::Error> {
    let Value::Array(rows) = Value::deserialize(from)? else {
        return Ok(Vec::new());
    };
    Ok(rows)
}

/// The answer of a visitor to JSON of another type.
macro_rules! absent {
    ($($method:ident($type:ty)),*) => {
        $(fn $method<E>(self, _: $type) -> Result<Self::Value, E> {
            Ok(None)
        })*

        fn visit_unit<E>(self) -> Result<Self::Value, E> {
            Ok(None)
        }

        fn expecting(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
            out.write_str("JSON")
        }
    };
}

fn skip_map<'de, A: MapAccess<'de>>(mut map: A) -> Result<(), A::Error> {
    while map.next_entry::<IgnoredAny, IgnoredAny>()?.is_some() {}
    Ok(())
}

fn skip_seq<'de, A: SeqAccess<'de>>(mut seq: A) -> Result<(), A::Error> {
    while seq.next_element::<IgnoredAny>()?.is_some() {}
    Ok(())
}

struct Word;

impl<'de> Visitor<'de> for Word {
    type Value = Option<Cow<'de, str>>;

    absent!(
        visit_bool(bool),
        visit_i64(i64),
        visit_u64(u64),
        visit_i128(i128),
        visit_u128(u128),
        visit_f64(f64)
    );

    fn visit_borrowed_str<E>(self, text: &'de str) -> Result<Self::Value, E> {
        Ok(Some(Cow::Borrowed(text)))
    }

    fn visit_str<E>(self, text: &str) -> Result<Self::Value, E> {
        Ok(Some(Cow::Owned(text.to_owned())))
    }

    fn visit_string<E>(self, text: String) -> Result<Self::Value, E> {
        Ok(Some(Cow::Owned(text)))
    }

    fn visit_seq<A: SeqAccess<'de>>(self, seq: A) -> Result<Self::Value, A::Error> {
        skip_seq(seq).map(|()| None)
    }

    fn visit_map<A: MapAccess<'de>>(self, map: A) -> Result<Self::Value, A::Error> {
        skip_map(map).map(|()| None)
    }
}

struct Fields<T>(PhantomData<T>);

impl<'de, T: Deserialize<'de>> Visitor<'de> for Fields<T> {
    type Value = Option<T>;

    absent!(
        visit_bool(bool),
        visit_i64(i64),
        visit_u64(u64),
        visit_i128(i128),
        visit_u128(u128),
        visit_f64(f64),
        visit_str(&str)
    );

    fn visit_seq<A: SeqAccess<'de>>(self, seq: A) -> Result<Self::Value, A::Error> {
        skip_seq(seq).map(|()| None)
    }

    fn visit_map<A: MapAccess<'de>>(self, mut map: A) -> Result<Self::Value, A::Error> {
        let first = map.next_key_seed(Key)?;
        if first.as_deref() == Some(NUMBER) {
            return map.next_value::<IgnoredAny>().map(|_| None);
        }
        T::deserialize(MapAccessDeserializer::new(Entries { first, map })).map(Some)
    }
}

/// With `arbitrary_precision` a number comes as a map with this one key.
const NUMBER: &str = "$serde_json::private::Number";

struct Key;

impl<'de> DeserializeSeed<'de> for Key {
    type Value = Cow<'de, str>;

    fn deserialize<D: Deserializer<'de>>(self, from: D) -> Result<Self::Value, D::Error> {
        text(from)
    }
}

/// A map whose first key is already read.
struct Entries<'de, A> {
    first: Option<Cow<'de, str>>,
    map: A,
}

impl<'de, A: MapAccess<'de>> MapAccess<'de> for Entries<'de, A> {
    type Error = A::Error;

    fn next_key_seed<K: DeserializeSeed<'de>>(
        &mut self,
        seed: K,
    ) -> Result<Option<K::Value>, A::Error> {
        let Some(first) = self.first.take() else {
            return self.map.next_key_seed(seed);
        };
        seed.deserialize(CowStrDeserializer::new(first)).map(Some)
    }

    fn next_value_seed<V: DeserializeSeed<'de>>(&mut self, seed: V) -> Result<V::Value, A::Error> {
        self.map.next_value_seed(seed)
    }
}

struct Rows<T>(PhantomData<T>);

impl<'de, T: Deserialize<'de> + Default> Visitor<'de> for Rows<T> {
    type Value = Option<Vec<T>>;

    absent!(
        visit_bool(bool),
        visit_i64(i64),
        visit_u64(u64),
        visit_i128(i128),
        visit_u128(u128),
        visit_f64(f64),
        visit_str(&str)
    );

    fn visit_seq<A: SeqAccess<'de>>(self, mut seq: A) -> Result<Self::Value, A::Error> {
        let mut rows = Vec::new();
        while let Some(row) = seq.next_element_seed(Row(PhantomData))? {
            rows.push(row);
        }
        Ok(Some(rows))
    }

    fn visit_map<A: MapAccess<'de>>(self, map: A) -> Result<Self::Value, A::Error> {
        skip_map(map).map(|()| None)
    }
}

struct Texts;

impl<'de> Visitor<'de> for Texts {
    type Value = Option<Vec<Cow<'de, str>>>;

    absent!(
        visit_bool(bool),
        visit_i64(i64),
        visit_u64(u64),
        visit_i128(i128),
        visit_u128(u128),
        visit_f64(f64),
        visit_str(&str)
    );

    fn visit_seq<A: SeqAccess<'de>>(self, mut seq: A) -> Result<Self::Value, A::Error> {
        let mut texts = Vec::new();
        while let Some(text) = seq.next_element_seed(Text)? {
            texts.extend(text);
        }
        Ok(Some(texts))
    }

    fn visit_map<A: MapAccess<'de>>(self, map: A) -> Result<Self::Value, A::Error> {
        skip_map(map).map(|()| None)
    }
}

struct Text;

impl<'de> DeserializeSeed<'de> for Text {
    type Value = Option<Cow<'de, str>>;

    fn deserialize<D: Deserializer<'de>>(self, from: D) -> Result<Self::Value, D::Error> {
        word(from)
    }
}

struct Row<T>(PhantomData<T>);

impl<'de, T: Deserialize<'de> + Default> DeserializeSeed<'de> for Row<T> {
    type Value = T;

    fn deserialize<D: Deserializer<'de>>(self, from: D) -> Result<T, D::Error> {
        object(from)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[derive(Debug, Default, Deserialize, PartialEq)]
    #[serde(default)]
    struct Reply<'a> {
        #[serde(borrow, deserialize_with = "word")]
        id: Option<Cow<'a, str>>,
        #[serde(deserialize_with = "count")]
        index: Option<u64>,
        #[serde(borrow, deserialize_with = "maybe")]
        next: Option<Box<Reply<'a>>>,
        #[serde(borrow, deserialize_with = "list")]
        rows: Option<Vec<Reply<'a>>>,
    }

    fn id(id: &str) -> Reply<'_> {
        Reply {
            id: Some(id.into()),
            ..Reply::default()
        }
    }

    #[test]
    fn a_value_of_another_type_counts_as_absent() {
        for odd in [
            "null",
            "true",
            "1",
            "-1.5e3",
            "\"x\"",
            "[1,{}]",
            "{\"y\":[]}",
        ] {
            let json = format!(r#"{{"index":3,"id":{odd},"next":{odd},"rows":{odd},"z":{odd}}}"#);
            let reply: Reply<'_> = read(&json).unwrap();
            assert_eq!(reply.index, Some(3), "{odd}");
            assert_eq!(reply.id.as_deref(), (odd == "\"x\"").then_some("x"));
            assert_eq!(reply.next.is_some(), odd.starts_with('{'), "{odd}");
            assert_eq!(reply.rows.is_some(), odd.starts_with('['), "{odd}");
            if !odd.starts_with('{') {
                assert_eq!(read::<Reply<'_>>(odd).unwrap(), Reply::default(), "{odd}");
            }
        }
    }

    #[test]
    fn a_huge_number_of_a_value_counts_as_absent() {
        for huge in ["36893488147419103232", "-36893488147419103232"] {
            let json = format!(r#"{{"index":3,"id":{huge},"next":{huge},"rows":[{huge}]}}"#);
            let value: Value = serde_json::from_str(&json).unwrap();
            let reply: Reply<'_> = view(&value);
            let rows = Some(vec![Reply::default()]);
            let expected = Reply {
                index: Some(3),
                rows,
                ..Reply::default()
            };
            assert_eq!(reply, expected, "{huge}");
        }
    }

    #[test]
    fn each_row_keeps_its_place() {
        let reply: Reply<'_> = read(r#"{"rows":[5,{"id":"a"},null,{"id":"b"}]}"#).unwrap();
        let rows = reply.rows.unwrap();
        assert_eq!(rows, [Reply::default(), id("a"), Reply::default(), id("b")]);
    }

    #[test]
    fn the_last_of_two_equal_keys_counts_and_broken_json_is_an_error() {
        let twice = r#"{"id":"a","next":{"id":"x","id":"y"},"id":"b"}"#;
        let reply: Reply<'_> = read(twice).unwrap();
        assert_eq!(reply.id.as_deref(), Some("b"));
        assert_eq!(reply.next.as_deref(), Some(&id("y")));
        for broken in ["", "{", "{} {}", r#"{"id":"a"#, r#"{"z":[1,]}"#, "nul"] {
            assert!(read::<Reply<'_>>(broken).is_err(), "{broken}");
        }
    }

    #[test]
    fn a_text_without_escapes_is_not_copied() {
        let reply: Reply<'_> = read(r#"{"id":"plain"}"#).unwrap();
        assert!(matches!(reply.id, Some(Cow::Borrowed("plain"))));
        let reply: Reply<'_> = read(r#"{"id":"a\nb"}"#).unwrap();
        assert_eq!(reply.id.as_deref(), Some("a\nb"));
    }
}
