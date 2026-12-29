//! The messages and the content blocks of an MCP server. The host reads them from the answer
//! and copies nothing: an image in a message can be large.

use serde::{
    Deserialize, Deserializer,
    de::{MapAccess, SeqAccess, Visitor, value::MapAccessDeserializer},
};
use std::{borrow::Cow, fmt};
use vis_contract::foreign::{object, text, word};

/// One content block of a message.
#[derive(Default, Deserialize)]
#[serde(default)]
pub(super) struct Block<'a> {
    #[serde(rename = "type", borrow, deserialize_with = "text")]
    pub kind: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "text")]
    pub text: Cow<'a, str>,
    #[serde(rename = "mimeType", borrow, deserialize_with = "text")]
    pub mime_type: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "object")]
    pub resource: BlockResource<'a>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
pub(super) struct BlockResource<'a> {
    #[serde(borrow, deserialize_with = "text")]
    pub uri: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "word")]
    pub text: Option<Cow<'a, str>>,
}

/// One message of a prompt or of a sampling request.
#[derive(Default, Deserialize)]
#[serde(default)]
pub(super) struct Message<'a> {
    #[serde(borrow, deserialize_with = "text")]
    pub role: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "blocks")]
    pub content: Vec<Block<'a>>,
}

/// One block or a list of blocks. JSON of another type has none.
fn blocks<'de, D: Deserializer<'de>>(from: D) -> Result<Vec<Block<'de>>, D::Error> {
    from.deserialize_any(Blocks)
}

struct Blocks;

/// A row of another type is an empty block.
#[derive(Deserialize)]
struct Row<'a>(#[serde(borrow, deserialize_with = "object")] Block<'a>);

impl<'de> Visitor<'de> for Blocks {
    type Value = Vec<Block<'de>>;

    fn expecting(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.write_str("content blocks")
    }

    fn visit_map<A: MapAccess<'de>>(self, map: A) -> Result<Self::Value, A::Error> {
        Block::deserialize(MapAccessDeserializer::new(map)).map(|block| vec![block])
    }

    fn visit_seq<A: SeqAccess<'de>>(self, mut seq: A) -> Result<Self::Value, A::Error> {
        let mut blocks = Vec::new();
        while let Some(Row(block)) = seq.next_element()? {
            blocks.push(block);
        }
        Ok(blocks)
    }

    fn visit_unit<E>(self) -> Result<Self::Value, E> {
        Ok(Vec::new())
    }

    fn visit_bool<E>(self, _: bool) -> Result<Self::Value, E> {
        Ok(Vec::new())
    }

    fn visit_i64<E>(self, _: i64) -> Result<Self::Value, E> {
        Ok(Vec::new())
    }

    fn visit_u64<E>(self, _: u64) -> Result<Self::Value, E> {
        Ok(Vec::new())
    }

    fn visit_f64<E>(self, _: f64) -> Result<Self::Value, E> {
        Ok(Vec::new())
    }

    fn visit_str<E>(self, _: &str) -> Result<Self::Value, E> {
        Ok(Vec::new())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;
    use vis_contract::foreign::view;

    #[test]
    fn a_message_has_one_block_or_a_list_and_other_json_has_none() {
        let block = json!({"type":"text","text":"Hi","annotations":{}});
        for (content, texts) in [
            (block.clone(), &["Hi"][..]),
            (json!([block, 5, {"text":1}]), &["Hi", "", ""]),
            (json!("Hi"), &[]),
            (json!(null), &[]),
            (json!(7), &[]),
            (json!(-7), &[]),
            (json!(true), &[]),
        ] {
            let message = json!({"role":"user","content":content});
            let message: Message<'_> = view(&message);
            assert_eq!(message.role, "user", "{content}");
            let found: Vec<_> = message.content.iter().map(|block| &*block.text).collect();
            assert_eq!(found, texts, "{content}");
        }
    }
}
