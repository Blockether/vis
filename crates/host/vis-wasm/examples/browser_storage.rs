//! The SQLite worker loads this module only when a page opens durable storage.

#![cfg(target_arch = "wasm32")]

use serde_json::json;
use wasm_bindgen::prelude::*;

#[allow(dead_code)]
#[path = "../../../store/vis-store-sqlite/src/sql.rs"]
mod sql;

#[wasm_bindgen]
pub fn sqlite_schema() -> String {
    json!({
        "generation": sql::GENERATION, "ddl": sql::SCHEMA, "empty": sql::EMPTY,
        "version_table": sql::GENERATION_TABLE, "read_version": sql::GENERATION_READ,
        "write_version": sql::GENERATION_WRITE,
        "upgrade_from": sql::UPGRADES_FROM, "upgrade": sql::UPGRADE,
    })
    .to_string()
}

#[wasm_bindgen]
pub fn sqlite_vis_text(frame: Option<Vec<u8>>) -> Result<Option<String>, JsError> {
    vis_codec::storage::vis_text(frame.as_deref(), i32::MAX as usize)
        .map_err(|_| JsError::new("Invalid Vis storage value"))
}

#[wasm_bindgen]
pub fn sqlite_vis_pack_text(text: Option<String>) -> Result<Option<Vec<u8>>, JsError> {
    use vis_codec::storage::{StoredValue, pack};
    text.map(|text| {
        pack(&StoredValue::String(text)).map_err(|_| JsError::new("Invalid Vis storage text"))
    })
    .transpose()
}

#[wasm_bindgen]
pub fn sqlite_vis_pack_doc(doc: Option<String>) -> Result<Option<Vec<u8>>, JsError> {
    use vis_codec::storage::{pack, parse_document};
    doc.map(|doc| {
        parse_document(doc.as_bytes())
            .and_then(|value| pack(&value))
            .map_err(|_| JsError::new("Invalid Vis storage document"))
    })
    .transpose()
}

#[wasm_bindgen]
pub fn sqlite_vis_doc(frame: Option<Vec<u8>>) -> Result<Option<String>, JsError> {
    use vis_codec::storage::{json_document, unpack};
    frame
        .map(|frame| {
            unpack(&frame, i32::MAX as usize)
                .and_then(|doc| json_document(&doc))
                .map_err(|_| JsError::new("Invalid Vis storage document"))
        })
        .transpose()
}

#[wasm_bindgen]
pub fn sqlite_vis_fork_input(
    frame: Option<Vec<u8>>,
    attachment_ids: &str,
) -> Result<Option<Vec<u8>>, JsError> {
    use std::collections::BTreeMap;
    use vis_codec::storage::{pack, remap_attachment_ids, unpack};
    let Some(frame) = frame else { return Ok(None) };
    let ids = serde_json::from_str::<BTreeMap<String, String>>(attachment_ids)
        .map_err(|_| JsError::new("Invalid fork attachment IDs"))?;
    if ids.is_empty() {
        return Ok(Some(frame));
    }
    let invalid = |_| JsError::new("Invalid saved turn input");
    let mut input = unpack(&frame, i32::MAX as usize).map_err(invalid)?;
    if remap_attachment_ids(&mut input, |id| ids.get(id).map(String::as_str)) {
        return pack(&input).map(Some).map_err(invalid);
    }
    Ok(Some(frame))
}
