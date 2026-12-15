//! A TEXT JSON value or a BLOB containing one content-sized Zstandard frame.

use crate::{Result, column_error};
use rusqlite::{
    Row,
    types::{Value as Sql, ValueRef},
};
use serde_json::Value;
use vis_codec::{attachment, compression};

pub(crate) fn compressed(text: &[u8]) -> Option<Vec<u8>> {
    let packed = attachment::pack(text);
    (packed.codec == attachment::ZSTD).then(|| packed.bytes.into_owned())
}

pub(crate) fn from_text(text: String) -> Sql {
    compressed(text.as_bytes()).map_or_else(|| Sql::Text(text), Sql::Blob)
}

pub(crate) fn pack(value: &Value) -> Result<Sql> {
    Ok(from_text(serde_json::to_string(value)?))
}

pub(crate) fn unpack(frame: &[u8]) -> std::result::Result<Vec<u8>, compression::Error> {
    compression::decompress(frame, compression::MAX_EXPANDED_BYTES)
}

pub(crate) fn json(row: &Row<'_>, col: &str) -> rusqlite::Result<Option<Value>> {
    let value = match row.get_ref(col)? {
        ValueRef::Null => return Ok(None),
        ValueRef::Text(text) => serde_json::from_slice(text),
        ValueRef::Blob(frame) => {
            let text = unpack(frame).map_err(|error| column_error(row, col, error))?;
            serde_json::from_slice(&text)
        }
        other @ (ValueRef::Integer(_) | ValueRef::Real(_)) => {
            return Err(rusqlite::Error::InvalidColumnType(
                row.as_ref().column_index(col)?,
                col.into(),
                other.data_type(),
            ));
        }
    };
    value
        .map(Some)
        .map_err(|error| column_error(row, col, error))
}
