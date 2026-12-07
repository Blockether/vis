//! Vis wire contract.
//!
//! `contract/` owns every value: its schemas and fixtures. This crate is the Rust view of them.
//! It does no I/O and compiles to `wasm32-unknown-unknown`.

mod limits_gen;
pub use limits_gen::MAX_SSE_FRAME_BYTES;
pub mod routes;
mod routes_gen;

pub use routes::{Found, Method, Params, Route, find};
