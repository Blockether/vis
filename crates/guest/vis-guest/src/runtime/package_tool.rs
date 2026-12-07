//! One-shot package commands at the checked-in contract revision.

use super::{Object, Problem};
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

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Error {
    pub ok: Failure,
    pub error: Fault,
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Fault {
    pub code: String,
    pub message: String,
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Deserialize, Serialize)]
#[serde(try_from = "bool", into = "bool")]
pub struct Status<const EXPECTED: bool>;

pub type Success = Status<true>;
pub type Failure = Status<false>;

impl<const EXPECTED: bool> From<Status<EXPECTED>> for bool {
    fn from(_: Status<EXPECTED>) -> Self {
        EXPECTED
    }
}

impl<const EXPECTED: bool> TryFrom<bool> for Status<EXPECTED> {
    type Error = &'static str;

    fn try_from(value: bool) -> Result<Self, Self::Error> {
        if EXPECTED == value {
            Ok(Self)
        } else {
            Err("Incorrect package status.")
        }
    }
}
