//! One-shot package commands at the checked-in contract revision.

use super::{Object, Problem};
use serde::{Deserialize, Serialize};
use serde_json::Value;
use std::{io, process::ExitStatus};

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

/// The keys of a package tool reply that say how the operation ended.
#[derive(Default, Deserialize)]
struct Reply {
    ok: Option<bool>,
    #[serde(default)]
    error: Value,
}

#[derive(Deserialize)]
struct Refusal {
    message: String,
}

/// Read a JSON object. A derived reader alone also takes a list as the fields in
/// their order.
fn object<'de, T: Deserialize<'de>>(value: &'de Value) -> Option<T> {
    value
        .is_object()
        .then(|| T::deserialize(value).ok())
        .flatten()
}

/// Read the reply of a package tool that ended. A refusal gives its own text as the error.
pub fn read_reply(bytes: &[u8], status: ExitStatus) -> io::Result<Value> {
    let reply: Value = serde_json::from_slice(bytes).map_err(io::Error::other)?;
    let Reply { ok, error } = object(&reply).unwrap_or_default();
    let refusal = match ok {
        Some(true) if status.success() => return Ok(reply),
        Some(true) => "Make the package tool exit with status zero on success.".into(),
        Some(false) => object(&error)
            .map(|Refusal { message }| message)
            .filter(|message| !message.trim().is_empty())
            .unwrap_or_else(|| {
                "The package tool refused the operation. Check its error reply.".into()
            }),
        None => "Set ok to true or false in the package tool reply.".into(),
    };
    Err(io::Error::other(refusal))
}
