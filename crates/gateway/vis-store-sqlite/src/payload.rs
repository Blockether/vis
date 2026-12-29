//! JSON text of store columns. Text columns hold plain text and need no helper.
use crate::Result;

pub(crate) fn pack<T: serde::Serialize + ?Sized>(value: &T) -> Result<String> {
    Ok(vis_codec::json::to_string(value)?)
}
