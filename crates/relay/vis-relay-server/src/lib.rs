//! Native Companion push relay.
//!
//! [`vis-relay-core`](../vis_relay_core/index.html) owns the grants, the routes
//! and the answers. This crate owns the transport: a Hyper front that turns one
//! HTTP/1.1 request into one core [`Request`](vis_relay_core::Request) and back,
//! and the [`Host`](vis_relay_core::Host) that core asks for its body, its
//! counters and its provider calls.
//!
//! The core is deliberately not `Send`: it never leaves the thread that serves a
//! request. Serve it on a current-thread Tokio runtime with a `LocalSet`, which
//! [`run`] does.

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

mod config;
mod limits;
mod native;
mod server;

pub use config::{DEFAULT_BIND, Settings, Setup};
pub use server::{RelayServer, run};
