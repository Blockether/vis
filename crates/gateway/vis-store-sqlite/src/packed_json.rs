//! A TEXT JSON value or a BLOB containing one content-sized Zstandard frame.

use rusqlite::types::{ToSqlOutput, Value as Sql, ValueRef};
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

/// The length of the JSON in a cell, without unpacking it. A frame that tells none has none.
pub(crate) fn length(cell: ValueRef<'_>) -> usize {
    match cell {
        ValueRef::Text(text) => text.len(),
        ValueRef::Blob(frame) => {
            let size = compression::content_size(frame).unwrap_or_default();
            usize::try_from(size).unwrap_or(usize::MAX)
        }
        ValueRef::Null | ValueRef::Integer(_) | ValueRef::Real(_) => 0,
    }
}

pub(crate) fn unpack(frame: &[u8]) -> Result<Vec<u8>, compression::Error> {
    compression::decompress(frame, compression::MAX_EXPANDED_BYTES)
}
