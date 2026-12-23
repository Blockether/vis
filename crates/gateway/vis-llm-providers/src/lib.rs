//! Pure model provider protocols. The host supplies I/O.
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

pub mod alibaba_console;
pub mod auth;
pub mod canonical;
pub mod catalog;
pub mod codec;
pub mod context;
pub mod error;
pub mod limits;
pub mod ports;
pub mod presets;
pub mod reasoning;
pub mod router;
pub mod sse;
