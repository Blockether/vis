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

mod files;
mod legacy;
mod notices;
mod patterns;
mod providers;
mod sandbox;
mod schema;
pub mod settings;
pub mod yaml;

pub use files::{
    Config, ConfigError, ConfigFiles, ConfigFuture, ConfigPaths, ConfigSources, FileEdit, FileSet,
    MemoryConfigFiles, SESSION_SOURCES, Tier, mcp_json_spec,
};
pub use legacy::model_key;
pub use notices::{Notice, Severity, report, root_alias_valid};
pub use providers::{Command, ConfiguredModel, ConfiguredProvider, ProviderConfig};
pub use sandbox::Sandboxes;
pub use schema::{Problem, distribution_runtime, validate, validate_setting_value};

pub use settings::SettingSpec;

#[expect(
    clippy::expect_used,
    reason = "the build embeds these tables and the tests read them"
)]
fn read_generated<T: serde::de::DeserializeOwned>(bytes: &[u8]) -> T {
    let body = vis_codec::compression::decompress(bytes, 128 * 1024)
        .expect("Valid generated settings data");
    serde_json::from_slice(&body).expect("Valid generated settings JSON")
}
