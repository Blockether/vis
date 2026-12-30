//! The turn driver uses provider protocols through local host ports. The
//! `native` feature adds the TLS transport of the host (`native`).
#![cfg_attr(
    not(test),
    deny(
        clippy::unwrap_used,
        clippy::expect_used,
        clippy::panic,
        clippy::unreachable,
        clippy::string_slice
    )
)]

pub mod cache_warmer;
mod driver;
mod fleet;
#[cfg(feature = "native")]
pub mod native;
pub mod pricing;
mod transport;

pub use driver::thread::{ThreadCursor, ThreadCursors};
pub use driver::{
    CalibrationStore, Measurement, ModelDriver, ModelDriverBuilder, Observer, RetryPolicy,
    SPACE_REPLY, Timeouts, space_reply_tool,
};
pub use fleet::{Account, Configured, CredentialError, Credentials, Definition, Resolved};
pub use transport::json_request;
