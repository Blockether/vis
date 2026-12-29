//! JSON text of store columns. Text columns hold plain text and need no helper.
use crate::Result;
use serde_json::Value;

pub(crate) fn pack<T: serde::Serialize + ?Sized>(value: &T) -> Result<String> {
    Ok(vis_codec::json::to_string(value)?)
}

pub(crate) fn json(text: &str) -> Result<Value> {
    Ok(serde_json::from_str(text)?)
}
