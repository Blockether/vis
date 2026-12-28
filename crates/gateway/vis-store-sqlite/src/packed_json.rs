//! A TEXT JSON value or a BLOB containing one content-sized Zstandard frame.

use crate::Result;
use rusqlite::types::{ToSqlOutput, Value as Sql};
use serde_json::Value;
use vis_codec::compression;
use vis_store::PackedJson;

/// The column value of a packed row.
pub(crate) fn column(json: &PackedJson) -> ToSqlOutput<'_> {
    match json {
        PackedJson::Text(text) => ToSqlOutput::from(text.as_str()),
        PackedJson::Zstd(frame) => ToSqlOutput::from(frame.as_slice()),
    }
}

pub(crate) fn from_text(text: String) -> Sql {
    match PackedJson::from_text(text) {
        PackedJson::Text(text) => Sql::Text(text),
        PackedJson::Zstd(frame) => Sql::Blob(frame),
    }
}

pub(crate) fn pack(value: &Value) -> Result<Sql> {
    Ok(from_text(serde_json::to_string(value)?))
}

pub(crate) fn unpack(frame: &[u8]) -> std::result::Result<Vec<u8>, compression::Error> {
    compression::decompress(frame, compression::MAX_EXPANDED_BYTES)
}
