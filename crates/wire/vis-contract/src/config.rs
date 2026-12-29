//! The parts of the Vis config (`contract/schema/config.json`) that code reads as types.
//!
//! A person writes these files by hand, and reading one does not check it against the schema.
//! So each field of a sandbox says what a value of another shape does. Where the default is the
//! stricter choice, the field reads as the default. Everywhere else the read fails, because such
//! a value must never widen what a sandbox may do. Null is the same as an absent key, and an
//! unknown key does nothing: the config notices report it.

mod mcp;
mod provider;

use crate::open::{Object, or_default};
pub use mcp::{McpAuth, McpClientDocument, McpGrant, McpRemote, McpServer, McpStdio, McpTransport};
pub use provider::{
    ConfiguredModel, ConfiguredProvider, DefaultModels, ModelOptions, NetworkTimeouts,
    ProviderOptions, configured_rates,
};
use serde::{
    Deserialize, Deserializer,
    de::{DeserializeOwned, Error},
};
use serde_json::Value;

include!("config_gen.rs");

/// What a config lets a sandbox do.
#[derive(Clone, Debug, Default, Deserialize, PartialEq, Eq)]
#[serde(default)]
pub struct Sandbox {
    #[serde(deserialize_with = "object")]
    pub jail: Jail,
    #[serde(deserialize_with = "object")]
    pub filesystem: Filesystem,
}

impl Sandbox {
    /// Reads the sandbox keys of `config`, a merged config or one layer.
    ///
    /// # Errors
    /// A value of another shape could widen the sandbox.
    pub fn read(config: &Value) -> Result<Self, String> {
        object(config).map_err(|error| error.to_string())
    }
}

/// The `jail` map.
#[expect(clippy::struct_excessive_bools, reason = "the config has them")]
#[derive(Clone, Debug, Default, Deserialize, PartialEq, Eq)]
#[serde(default)]
pub struct Jail {
    #[serde(deserialize_with = "given")]
    pub enabled: bool,
    #[serde(deserialize_with = "or_default")]
    pub keychain: bool,
    #[serde(deserialize_with = "given")]
    pub deny_exec: Vec<String>,
    /// Only the global config sets it: MCP stdio servers run in the jail.
    #[serde(deserialize_with = "given")]
    pub mcp_stdio: bool,
    #[serde(deserialize_with = "object")]
    pub filesystem: JailFilesystem,
    #[serde(deserialize_with = "object")]
    pub network: Network,
}

/// The `jail.filesystem` map.
#[derive(Clone, Debug, Default, Deserialize, PartialEq, Eq)]
#[serde(default)]
pub struct JailFilesystem {
    /// The IDs of the declared roots that a jailed process gets.
    #[serde(deserialize_with = "fitting_items")]
    pub allow: Vec<String>,
    #[serde(deserialize_with = "given")]
    pub deny_read: Vec<String>,
    #[serde(deserialize_with = "given")]
    pub deny_write: Vec<String>,
    /// The built-in cache folders are granted unless this is false.
    pub tool_caches: Option<bool>,
}

/// The `jail.network` map.
#[derive(Clone, Debug, Default, Deserialize, PartialEq, Eq)]
#[serde(default)]
pub struct Network {
    /// No domain here means that each domain is allowed.
    #[serde(deserialize_with = "given")]
    pub allowed_domains: Vec<String>,
    #[serde(deserialize_with = "given")]
    pub denied_domains: Vec<String>,
    #[serde(deserialize_with = "fitting_items")]
    pub exclude_domains: Vec<String>,
    #[serde(deserialize_with = "or_default")]
    pub allow_private: bool,
    #[serde(deserialize_with = "fitting_items")]
    pub inbound_ports: Vec<u16>,
    #[serde(deserialize_with = "objects")]
    pub rules: Vec<NetworkRule>,
}

/// One entry of `jail.network.rules`. `methods` wins over `access`.
#[derive(Clone, Debug, Deserialize, PartialEq, Eq)]
pub struct NetworkRule {
    pub host: String,
    pub access: Option<NetworkAccess>,
    #[serde(default, deserialize_with = "given")]
    pub methods: Vec<String>,
    #[serde(default, deserialize_with = "given")]
    pub ports: Vec<u16>,
    #[serde(default, deserialize_with = "objects")]
    pub allow: Vec<NetworkRuleAllow>,
}

/// The HTTP methods that a network rule names in one word.
#[derive(Clone, Copy, Debug, Deserialize, PartialEq, Eq)]
#[serde(rename_all = "kebab-case")]
pub enum NetworkAccess {
    #[serde(alias = "readonly", alias = "ro")]
    ReadOnly,
    #[serde(alias = "readwrite", alias = "rw", alias = "full", alias = "all")]
    ReadWrite,
    #[serde(alias = "deny", alias = "closed")]
    None,
}

/// A method, on one path or on each path, that a network rule allows too.
#[derive(Clone, Debug, Deserialize, PartialEq, Eq)]
pub struct NetworkRuleAllow {
    pub method: String,
    pub path: Option<String>,
}

/// The `filesystem` map.
#[derive(Clone, Debug, Default, Deserialize, PartialEq, Eq)]
#[serde(default)]
pub struct Filesystem {
    #[serde(deserialize_with = "objects")]
    pub roots: Vec<FilesystemRoot>,
}

/// One entry of `filesystem.roots`.
#[derive(Clone, Debug, Default, Deserialize, PartialEq, Eq)]
#[serde(default)]
pub struct FilesystemRoot {
    /// `jail.filesystem.allow` cannot name a root without an ID.
    #[serde(deserialize_with = "or_default")]
    pub id: Option<String>,
    #[serde(deserialize_with = "or_default")]
    pub path: Option<String>,
    #[serde(deserialize_with = "given")]
    pub access: RootAccess,
    /// A search without a path skips the root when this is false.
    #[serde(deserialize_with = "or_default")]
    pub search: Option<bool>,
    #[serde(deserialize_with = "or_default")]
    pub optional: bool,
    #[serde(deserialize_with = "or_default")]
    pub description: Option<String>,
    #[serde(deserialize_with = "object")]
    pub when: RootWhen,
}

/// The access of a declared root.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum RootAccess {
    ReadOnly,
    #[default]
    ReadWrite,
}

impl<'de> Deserialize<'de> for RootAccess {
    /// The case of the word does not matter.
    fn deserialize<D: Deserializer<'de>>(row: D) -> Result<Self, D::Error> {
        let word = String::deserialize(row)?;
        match word.to_ascii_lowercase().as_str() {
            "read-only" | "readonly" | "ro" => Ok(Self::ReadOnly),
            "read-write" | "readwrite" | "rw" => Ok(Self::ReadWrite),
            _ => Err(D::Error::custom("expected read-only or read-write")),
        }
    }
}

/// The hosts that have a declared root.
#[derive(Clone, Debug, Default, Deserialize, PartialEq, Eq)]
#[serde(default)]
pub struct RootWhen {
    /// The names of the systems, as written. `None` is each system. A value without a name, also
    /// null, is no system.
    #[serde(deserialize_with = "systems")]
    pub os: Option<Vec<String>>,
    pub exists: Option<String>,
}

fn systems<'de, D: Deserializer<'de>>(row: D) -> Result<Option<Vec<String>>, D::Error> {
    let row = Value::deserialize(row)?;
    let names = if let Value::Array(names) = row {
        names
    } else {
        vec![row]
    };
    Ok(Some(fitting(names)))
}

/// Null reads as the default. A value of another shape is an error.
fn given<'de, T: Default + Deserialize<'de>, D: Deserializer<'de>>(row: D) -> Result<T, D::Error> {
    Ok(Option::deserialize(row)?.unwrap_or_default())
}

/// Reads the keys of a map. Serde alone would also take a list, as the values in their order.
fn record<T: DeserializeOwned, E: Error>(fields: Object) -> Result<T, E> {
    T::deserialize(Value::Object(fields)).map_err(E::custom)
}

/// Reads a map, or the default for null.
fn object<'de, T: Default + DeserializeOwned, D: Deserializer<'de>>(row: D) -> Result<T, D::Error> {
    record(Option::deserialize(row)?.unwrap_or_default())
}

/// Reads a list of maps, or no items for null.
fn objects<'de, T: DeserializeOwned, D: Deserializer<'de>>(row: D) -> Result<Vec<T>, D::Error> {
    let rows = Option::<Vec<Object>>::deserialize(row)?.unwrap_or_default();
    rows.into_iter().map(record).collect()
}

/// Reads the items of a list that fit. Use it only for a list that grants something.
fn fitting_items<'de, T: DeserializeOwned, D: Deserializer<'de>>(
    row: D,
) -> Result<Vec<T>, D::Error> {
    Ok(if let Value::Array(items) = Value::deserialize(row)? {
        fitting(items)
    } else {
        Vec::new()
    })
}

fn fitting<T: DeserializeOwned>(items: Vec<Value>) -> Vec<T> {
    let items = items.into_iter();
    items
        .filter_map(|item| serde_json::from_value(item).ok())
        .collect()
}
