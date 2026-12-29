//! The services of the host that the worker protocol itself knows, and why the host refuses one.

use serde::{Deserialize, Serialize};

crate::vocabulary! {
    /// A service that reads one byte stream of the gateway.
    StreamService {
        Open => "gateway-stream-open",
        Read => "gateway-stream-read",
        Close => "gateway-stream-close",
    }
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
