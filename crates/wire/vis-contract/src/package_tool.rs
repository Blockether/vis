//! One-shot package commands at the checked-in contract revision.

use crate::{open::Object, worker::Problem};
use serde::{Deserialize, Serialize};

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Inspect {
    pub root: String,
    pub declaration: Object,
    pub implementation: String,
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct InspectResult {
    pub ok: Success,
    pub problems: Vec<Problem>,
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Files {
    pub root: String,
    pub implementation: String,
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct FilesResult {
    pub ok: Success,
    pub paths: Vec<String>,
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Prepare {
    pub snapshot: String,
    pub out_dir: String,
    pub cache_dir: String,
    pub implementation: String,
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct PrepareResult {
    pub ok: Success,
    pub prepared: Object,
    pub artifacts: Vec<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub dropped_files: Option<Vec<String>>,
}

/// The host measures artifact size. The worker reports dropped names as data.
#[derive(Clone, Debug, Default, PartialEq, Eq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct PreparedArtifact {
    pub bytes: u64,
    pub entries: u32,
    pub largest_file_bytes: u64,
    pub dropped_files: Vec<String>,
}

/// The `ok` of a reply that gives an answer.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Deserialize, Serialize)]
#[serde(try_from = "bool", into = "bool")]
pub struct Success;

impl From<Success> for bool {
    fn from(_: Success) -> Self {
        true
    }
}

impl TryFrom<bool> for Success {
    type Error = &'static str;

    fn try_from(ok: bool) -> Result<Self, Self::Error> {
        ok.then_some(Self).ok_or("Incorrect package status.")
    }
}
