//! Browser host of the Vis gateway.

#[cfg(target_arch = "wasm32")]
mod browser;
#[cfg(all(target_arch = "wasm32", feature = "heap-census"))]
mod census;
#[cfg(target_arch = "wasm32")]
mod config;
#[cfg(target_arch = "wasm32")]
mod devices;
#[cfg(target_arch = "wasm32")]
mod events;
#[cfg(target_arch = "wasm32")]
mod fetch;
#[cfg(all(target_arch = "wasm32", feature = "full"))]
mod inference;
#[cfg(target_arch = "wasm32")]
mod memory;
#[cfg(target_arch = "wasm32")]
mod ports;
#[cfg(target_arch = "wasm32")]
mod provider_routes;
#[cfg(any(test, target_arch = "wasm32"))]
mod pump;
#[cfg(target_arch = "wasm32")]
mod sdk;
#[cfg(target_arch = "wasm32")]
#[allow(dead_code)]
#[path = "../../../store/vis-store-sqlite/src/sql.rs"]
mod sql;
#[cfg(target_arch = "wasm32")]
mod sqlite;
#[cfg(target_arch = "wasm32")]
mod stream;
#[cfg(all(target_arch = "wasm32", feature = "browser-turns"))]
mod turns;
#[cfg(target_arch = "wasm32")]
mod virtual_workspace;
#[cfg(all(target_arch = "wasm32", feature = "full", feature = "browser-turns"))]
mod voice;

#[cfg(target_arch = "wasm32")]
pub use browser::{BrowserConfig, BrowserGateway, BrowserReply};
#[cfg(target_arch = "wasm32")]
pub use stream::BrowserStream;

#[cfg(target_arch = "wasm32")]
pub use {events::BrowserEvents, fetch::FetchHttp, sqlite::SqliteStore};
