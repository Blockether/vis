//! Read the JSON of an MCP server or of an authorization server. A value of another type
//! counts as absent, so one odd key does not refuse the whole answer.

use serde::{Deserialize, Deserializer, de::DeserializeOwned};
use serde_json::Value;

pub(super) fn loose<'de, D, T>(from: D) -> Result<T, D::Error>
where
    D: Deserializer<'de>,
    T: DeserializeOwned + Default,
{
    Ok(serde_json::from_value(Value::deserialize(from)?).unwrap_or_default())
}

/// A text that is not empty.
pub(super) fn word<'de, D: Deserializer<'de>>(from: D) -> Result<Option<String>, D::Error> {
    Ok(loose::<_, Option<String>>(from)?.filter(|text| !text.is_empty()))
}

/// The rows of a list that have the type `T`.
pub(super) fn rows<'de, D, T>(from: D) -> Result<Vec<T>, D::Error>
where
    D: Deserializer<'de>,
    T: DeserializeOwned,
{
    let rows: Vec<Value> = loose(from)?;
    Ok(rows
        .into_iter()
        .filter_map(|row| serde_json::from_value(row).ok())
        .collect())
}

/// One content block of a message.
#[derive(Default, Deserialize)]
#[serde(default)]
pub(super) struct Block {
    #[serde(rename = "type", deserialize_with = "word")]
    pub kind: Option<String>,
    #[serde(deserialize_with = "word")]
    pub text: Option<String>,
    #[serde(rename = "mimeType", deserialize_with = "word")]
    pub mime_type: Option<String>,
    #[serde(deserialize_with = "loose")]
    pub resource: BlockResource,
}

#[derive(Default, Deserialize)]
#[serde(default)]
pub(super) struct BlockResource {
    #[serde(deserialize_with = "word")]
    pub uri: Option<String>,
    #[serde(deserialize_with = "loose")]
    pub text: Option<String>,
}

/// One block or a list of blocks.
pub(super) fn blocks<'de, D: Deserializer<'de>>(from: D) -> Result<Vec<Block>, D::Error> {
    match Value::deserialize(from)? {
        Value::Null => Ok(Vec::new()),
        block @ Value::Object(_) => rows(Value::Array(vec![block])),
        list => rows(list),
    }
    .map_err(serde::de::Error::custom)
}

/// One message of a prompt or of a sampling request.
#[derive(Default, Deserialize)]
#[serde(default)]
pub(super) struct Message {
    #[serde(deserialize_with = "word")]
    pub role: Option<String>,
    #[serde(deserialize_with = "blocks")]
    pub content: Vec<Block>,
}
