//! Pure codecs for Vis gateway wire and storage boundaries, and the
//! shared lock, signal and future types.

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

pub mod attachment;
pub mod base64;
pub mod compression;
pub mod etag;
pub mod future;
pub mod id;
pub mod json;
pub mod lock;
pub mod signal;
pub mod sse;
pub mod wire;
