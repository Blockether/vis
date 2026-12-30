//! One-shot package commands at the checked-in contract revision.

use crate::{foreign, worker::Problem};
use serde_json::Value;

include!("package_tool_gen.rs");

/// The answer to `inspect`. It is by hand, because [`Problem`] is.
#[derive(Clone, Debug, PartialEq, serde::Deserialize, serde::Serialize)]
#[serde(deny_unknown_fields)]
pub struct InspectResult {
    pub ok: crate::open::True,
    pub problems: Vec<Problem>,
}

/// How the operation of a package tool ended. Each reply says it, next to its own keys.
#[derive(Clone, Debug, Default, PartialEq, Eq, serde::Deserialize)]
#[serde(default)]
pub struct Outcome {
    #[serde(deserialize_with = "foreign::flag")]
    pub ok: Option<bool>,
    #[serde(deserialize_with = "foreign::object")]
    pub error: Refusal,
}

/// Why the tool refused the operation.
#[derive(Clone, Debug, Default, PartialEq, Eq, serde::Deserialize)]
#[serde(default)]
pub struct Refusal {
    /// `None` for a text without letters too.
    #[serde(deserialize_with = "foreign::filled")]
    pub message: Option<String>,
}

impl Outcome {
    /// A key of another type counts as absent.
    #[must_use]
    pub fn read(reply: &Value) -> Self {
        foreign::view(reply)
    }
}
