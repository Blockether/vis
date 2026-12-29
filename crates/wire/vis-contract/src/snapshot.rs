//! The content of a session snapshot file.
//!
//! The store writes the tree, the gateway removes credentials from it, and an import reads it.
//! A row has the columns that its table had when the file was made, so a row stays a map.

use crate::{foreign, open::Object};
use serde::{Deserialize, Serialize};
use std::collections::BTreeMap;

/// The cells of a table row by the names of their columns.
pub type Row = Object;

#[derive(Debug, Default, Deserialize, Serialize)]
pub struct Tree {
    #[serde(rename = "root-id")]
    pub root_id: String,
    pub sessions: Vec<Session>,
    pub council: Option<Council>,
    /// The bytes of each file in base64, by their SHA-256.
    pub blobs: BTreeMap<String, String>,
}

/// The Council history of a session. An export has none, and an import refuses it.
#[derive(Debug, Default, Deserialize, Serialize)]
pub struct Council {
    pub entries: Vec<Row>,
    #[serde(skip_deserializing)]
    pub pings: Vec<Row>,
}

#[derive(Debug, Default, Deserialize, Serialize)]
pub struct Session {
    pub soul: Row,
    pub state: Row,
    /// Only a member of a team has one.
    #[serde(rename = "parent-id")]
    pub parent_id: Option<String>,
    /// An import takes no setting.
    #[serde(skip_deserializing)]
    pub settings: Vec<Setting>,
    #[serde(skip_deserializing)]
    pub agent: Option<Row>,
    pub turns: Vec<Turn>,
    /// The Activity rows. An export has none, and an import refuses them.
    #[serde(default, deserialize_with = "foreign::object")]
    pub histories: Row,
    /// The model that an ATIF file names.
    #[serde(rename = "atif-model-name", skip_serializing_if = "Option::is_none")]
    pub atif_model_name: Option<String>,
}

#[derive(Debug, Serialize)]
pub struct Setting {
    pub setting_id: String,
    /// The JSON of the value.
    pub value: String,
}

#[derive(Debug, Default, Deserialize, Serialize)]
pub struct Turn {
    pub soul: Row,
    /// A turn that never ran has none.
    pub state: Option<Row>,
    pub iterations: Vec<Row>,
    /// An older file has none.
    pub steps: Option<Vec<Step>>,
    pub attachments: Vec<Attachment>,
    #[serde(rename = "council-later-entry-ids", skip_deserializing)]
    pub council_later_entry_ids: Vec<i64>,
}

#[derive(Debug, Deserialize, Serialize)]
pub struct Step {
    /// The model call that made the step.
    pub iteration_id: Option<String>,
    /// The JSON of a `StepRecord`. It stays open, because an export removes credentials from
    /// each of its texts.
    pub step: Object,
}

/// The row of a file. Its bytes are in `Tree::blobs`.
#[derive(Debug, Default, Deserialize, Serialize)]
#[serde(transparent)]
pub struct Attachment(pub Row);

impl Attachment {
    /// Name the bytes of the file.
    pub fn set_bytes(&mut self, sha256: &str, size: usize) {
        self.0.insert("bytes_sha256".into(), sha256.into());
        self.0.insert("size_bytes".into(), size.into());
    }
}
