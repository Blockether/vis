//! A TEXT JSON value or a BLOB containing one content-sized Zstandard frame.

use rusqlite::types::{ToSqlOutput, Value as Sql};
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

pub(crate) fn unpack(frame: &[u8]) -> Result<Vec<u8>, compression::Error> {
    compression::decompress(frame, compression::MAX_EXPANDED_BYTES)
}
