//! Configuration data and file transactions shared by all gateway hosts.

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

pub mod document;
mod files;
mod notices;
mod patterns;
mod providers;
mod sandbox;
mod schema;
pub mod settings;
pub mod yaml;

pub use files::{
    Config, ConfigError, ConfigFiles, ConfigFuture, ConfigPaths, ConfigSources, FileEdit, FileSet,
    MemoryConfigFiles, SESSION_SOURCES, Tier, mcp_json_server,
};
pub use notices::{Notice, Severity, report, root_alias_valid};
pub use providers::ProviderConfig;
pub use sandbox::Sandboxes;
pub use schema::{Problem, distribution_runtime, validate, validate_at, validate_setting_value};

pub use settings::{BuiltIn, SettingGroup, SettingSpec};

#[expect(
    clippy::expect_used,
    reason = "the build embeds these tables and the tests read them"
)]
fn read_generated<T: serde::de::DeserializeOwned>(bytes: &[u8]) -> T {
    let body = vis_codec::compression::decompress(bytes, 128 * 1024)
        .expect("Valid generated settings data");
    serde_json::from_slice(&body).expect("Valid generated settings JSON")
}
