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
pub mod base64;
pub mod calls;
pub mod config;
pub mod content;
pub mod context;
pub mod council;
pub mod decisions;
pub mod env;
pub mod event;
pub mod extension;
pub mod extension_host;
pub mod extensions;
pub mod failure;
pub mod files;
pub mod folds;
pub mod foreign;
pub mod gateway;
pub mod generation;
pub mod header;
pub mod history;
pub mod identity;
pub mod ids;
mod keyed;
pub mod language;

pub mod relay;

mod limits_gen;
pub mod mcp;
pub mod media;
mod media_gen;
pub use limits_gen::*;
pub mod naming;
pub mod nullable;
pub mod open;
pub mod package;
pub mod package_tool;
pub mod projects;
pub mod prompt;
pub mod provider;
pub mod push;
pub mod refs;
pub mod routes;
mod routes_gen;
pub mod routing;
pub mod runtime;
pub mod search;
pub mod secrets;
pub mod services;
pub mod session_peer;
pub mod sessions;
pub mod settings;
pub mod shell;
pub mod snapshot;
pub mod space_sharing;
pub mod state;
pub mod steps;
pub mod strict;
pub mod task;
pub mod transcription;
pub mod turns;
pub mod usage;
pub mod view;
pub mod vocab;
pub mod voice;
pub mod web;
pub mod worker;

pub use routes::{Method, Params, Route};
