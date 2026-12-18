//! Preserve duplicate-key evidence, including escaped spellings and array items.
use super::{Map, Value};
use serde::{
    Deserialize,
    de::{self, DeserializeSeed, MapAccess, SeqAccess, Visitor},
};
use std::fmt;

pub(in super::super) fn object(raw: &[u8]) -> Option<Map<String, Value>> {
    let mut decoder = serde_json::Deserializer::from_slice(raw);
    let Value::Object(args) = Strict.deserialize(&mut decoder).ok()? else {
        return None;
    };
    decoder.end().ok()?;
    Some(args)
}

struct Strict;
impl<'de> DeserializeSeed<'de> for Strict {
    type Value = Value;
    fn deserialize<D: de::Deserializer<'de>>(self, decoder: D) -> Result<Value, D::Error> {
        decoder.deserialize_any(self)
    }
}

// serde_json represents arbitrary-precision numbers as a synthetic map.
// Real JSON keys enter visit_some, even if they spell the number marker.
struct Key(Option<String>);

impl<'de> Deserialize<'de> for Key {
    fn deserialize<D: de::Deserializer<'de>>(decoder: D) -> Result<Self, D::Error> {
        struct Field;
        impl<'de> Visitor<'de> for Field {
            type Value = Key;
            fn expecting(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
                out.write_str("a JSON key or number marker")
            }
            fn visit_some<D: de::Deserializer<'de>>(self, d: D) -> Result<Key, D::Error> {
                String::deserialize(d).map(|key| Key(Some(key)))
            }
            fn visit_borrowed_str<E: de::Error>(self, _: &'de str) -> Result<Key, E> {
                Ok(Key(None))
            }
        }
        decoder.deserialize_option(Field)
    }
}

impl<'de> Visitor<'de> for Strict {
    type Value = Value;
    fn expecting(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.write_str("JSON without duplicate keys")
    }
    fn visit_unit<E: de::Error>(self) -> Result<Value, E> {
        Ok(Value::Null)
    }
    fn visit_bool<E: de::Error>(self, v: bool) -> Result<Value, E> {
        Ok(v.into())
    }
    fn visit_u64<E: de::Error>(self, v: u64) -> Result<Value, E> {
        Ok(v.into())
    }
    fn visit_i64<E: de::Error>(self, v: i64) -> Result<Value, E> {
        Ok(v.into())
    }
    fn visit_f64<E: de::Error>(self, v: f64) -> Result<Value, E> {
        Ok(v.into())
    }
    fn visit_str<E: de::Error>(self, v: &str) -> Result<Value, E> {
        Ok(v.into())
    }
    fn visit_seq<A: SeqAccess<'de>>(self, mut values: A) -> Result<Value, A::Error> {
        let mut items = Vec::new();
        while let Some(value) = values.next_element_seed(Strict)? {
            items.push(value);
        }
        Ok(Value::Array(items))
    }
    fn visit_map<A: MapAccess<'de>>(self, mut values: A) -> Result<Value, A::Error> {
        let mut items = Map::new();
        while let Some(Key(key)) = values.next_key()? {
            let Some(key) = key else {
                let digits: String = values.next_value()?;
                return digits.parse().map(Value::Number).map_err(de::Error::custom);
            };
            if items.contains_key(&key) {
                return Err(de::Error::custom("duplicate argument"));
            }
            items.insert(key, values.next_value_seed(Strict)?);
        }
        Ok(Value::Object(items))
    }
}
