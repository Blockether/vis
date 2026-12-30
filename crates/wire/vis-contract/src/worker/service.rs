//! Why the host refuses a call of a worker.

use serde::{Deserialize, Serialize};

crate::vocabulary! {
    /// The code of a refusal.
    RefusalCode {
        /// The peer cannot do this.
        Unsupported => "unsupported",
        StreamUnavailable => "stream-unavailable",
        StreamLimit => "stream-limit",
        ServiceError => "service-error",
        ToolFailed => "tool_failed",
    }
}

/// The error data of a refused host call.
#[derive(Clone, Copy, Debug, Eq, PartialEq, Deserialize, Serialize)]
pub struct Refusal {
    #[serde(rename = "type")]
    pub code: RefusalCode,
}
