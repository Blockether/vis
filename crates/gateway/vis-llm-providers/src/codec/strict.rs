//! Do not let a decoder silently choose the last occurrence of a tool argument.
use serde::de::{Deserialize, Deserializer, MapAccess, SeqAccess, Visitor};
use std::{collections::BTreeSet, fmt};

struct Unique;

impl<'de> Deserialize<'de> for Unique {
    fn deserialize<D: Deserializer<'de>>(from: D) -> Result<Self, D::Error> {
        from.deserialize_any(Self)
    }
}

impl<'de> Visitor<'de> for Unique {
    type Value = Self;
    fn expecting(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.write_str("unique object keys")
    }
    fn visit_map<M: MapAccess<'de>>(self, mut map: M) -> Result<Self, M::Error> {
        let mut keys = BTreeSet::new();
        while let Some(key) = map.next_key::<String>()? {
            if !keys.insert(key) {
                return Err(serde::de::Error::custom("duplicate key"));
            }
            map.next_value::<Self>()?;
        }
        Ok(self)
    }
    fn visit_seq<S: SeqAccess<'de>>(self, mut seq: S) -> Result<Self, S::Error> {
        while seq.next_element::<Self>()?.is_some() {}
        Ok(self)
    }
    fn visit_unit<E>(self) -> Result<Self, E> {
        Ok(self)
    }
    fn visit_str<E>(self, _: &str) -> Result<Self, E> {
        Ok(self)
    }
    fn visit_bool<E>(self, _: bool) -> Result<Self, E> {
        Ok(self)
    }
    fn visit_u64<E>(self, _: u64) -> Result<Self, E> {
        Ok(self)
    }
    fn visit_i64<E>(self, _: i64) -> Result<Self, E> {
        Ok(self)
    }
    fn visit_f64<E>(self, _: f64) -> Result<Self, E> {
        Ok(self)
    }
}

pub(super) fn unique(data: &str) -> bool {
    serde_json::from_str::<Unique>(data).is_ok()
}

#[cfg(test)]
mod tests {
    use super::super::{Output, SPACE_REPLY};
    #[test]
    fn publication_never_repairs_or_drops_a_partial_call() {
        for (args, extra, valid) in [
            (r#"{"text":"ready"}"#, false, true),
            (r#"{"text":"ready",}"#, false, false),
            (r#"{"text":"ready","te\u0078t":"other"}"#, false, false),
            (r#"{"files":[{"text":"a","text":"b"}]}"#, false, false),
            (r#"{"text":"ready"}"#, true, false),
        ] {
            let mut out = Output {
                calls: super::super::CallPolicy::SingleReply,
                ..Default::default()
            };
            let mut events = Vec::new();
            out.tool(1, "id", SPACE_REPLY, args, &mut events);
            out.complete_tool(1, None, &mut events);
            if extra {
                out.tool(2, "other", "", "{", &mut events);
            }
            out.finish("tool_calls", &mut events);
            assert_eq!(out.response().finish.is_some(), valid);
            assert!(
                out.read_frame::<serde_json::Value>(r#"{"args":{"text":1,"text":2}}"#)
                    .is_err()
            );
        }
    }
}
