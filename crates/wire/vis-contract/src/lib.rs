//! Vis wire contract.
//!
//! `contract/` owns every value of the wire: its schemas and fixtures. This crate is the Rust
//! view of them. It does no I/O. The hand-written types whose names end in `Record` are rows
//! that the store port and the gateway share. They have no schema, and no client gets them.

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

pub mod activity;
pub mod agents;
pub mod answer;
pub mod automations;
pub mod calls;
pub mod config;
pub mod content;
pub mod context;
pub mod council;
pub mod decisions;
pub mod event;
pub mod extensions;
pub mod foreign;
pub mod ids;
pub mod language;

/// Companion push routes, separate from the gateway's API.
pub mod relay {
    pub const GRANTS: &str = "/v1/grants";
    pub const PUSH: &str = "/v1/push";
}

mod limits_gen;
pub mod mcp;
pub mod media;
mod media_gen;
pub use limits_gen::MAX_ACTIVE_CHILDREN;
pub mod naming;
pub mod nullable;
pub mod open;
pub mod projects;
pub mod prompt;
pub mod provider;
pub mod push;
pub mod refs;
pub mod routes;
mod routes_gen;
pub mod runtime;
pub mod secrets;
pub mod sessions;
pub mod settings;
pub mod shell;
pub mod steps;
pub mod task;
pub mod turns;
pub mod usage;
pub mod view;
mod vocab;
pub mod voice;
pub mod web;

pub use routes::{Found, Method, Params, Route, find};
