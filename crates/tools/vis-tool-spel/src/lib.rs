//! Spel's offline catalog and read-only installation state.

mod catalog;
mod installation;

pub use catalog::{CatalogError, help, spec};
pub use installation::installed;

use serde_json::Value;
use std::sync::LazyLock;

pub const NAME: &str = "vis-spel";
pub const NAMESPACE: &str = "spel";
pub const PROMPT: &str = include_str!("../data/prompt.txt");
pub const ACTIVE_TOOLS: &[&str] = &["help", "spec", "installed"];

static DECLARATION: LazyLock<Value> = LazyLock::new(|| {
    serde_json::from_str(include_str!("../data/declaration.json")).unwrap_or_default()
});

pub fn declared_tools() -> impl Iterator<Item = &'static Value> {
    DECLARATION
        .pointer("/groups/0/methods")
        .and_then(Value::as_array)
        .into_iter()
        .flatten()
}
