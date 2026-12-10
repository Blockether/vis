//! Runtime package descriptor at the contract pin.

use super::Sha256;
use serde::{
    Deserialize, Deserializer, Serialize,
    de::{self, MapAccess, Visitor},
};
use std::{
    collections::{BTreeMap, BTreeSet},
    fmt,
};

mod validate;
pub use validate::{environment_name, valid_id};

#[derive(Clone, Copy, Debug, Eq, PartialEq, Deserialize, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum Role {
    Session,
    Extension,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq, Deserialize, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum Allocation {
    Scratch,
    State,
    Cache,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq, Deserialize, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum Network {
    None,
    Proxy,
    Policy,
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(untagged, deny_unknown_fields)]
pub enum State {
    Stored {
        format_id: String,
        format_version: u64,
        #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
        migrates_from: Option<Vec<Sha256>>,
    },
    Ephemeral {
        ephemeral: String,
    },
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Descriptor {
    pub descriptor_version: u8,
    pub id: String,
    pub version: String,
    pub display_name: String,
    pub language: String,
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub protocol_version: Option<u8>,
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub protocols: Option<Protocols>,
    pub roles: Vec<Role>,
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub commands: Option<Commands>,
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub interpreter: Option<Interpreter>,
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub browser: Option<Browser>,
    #[serde(
        default,
        skip_serializing_if = "Option::is_none",
        deserialize_with = "platforms"
    )]
    pub platforms: Option<BTreeMap<String, Platform>>,
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub sandbox: Option<Sandbox>,
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub session: Option<Session>,
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub cli: Option<Cli>,
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub docs: Option<Manual>,
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub discovery: Option<Discovery>,
}

/// Native descriptor v3 selects each role independently.
#[derive(Clone, Copy, Debug, Eq, PartialEq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Protocols {
    pub session: u8,
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub extension: Option<u8>,
}

impl Descriptor {
    /// A worker may speak only the wire declared for its role.
    pub fn protocol_for(&self, role: Role) -> Option<u8> {
        if !self.roles.contains(&role) {
            return None;
        }
        match (self.protocols, role) {
            (None, _) => self.protocol_version,
            (Some(protocols), Role::Session) => Some(protocols.session),
            (Some(protocols), Role::Extension) => protocols.extension,
        }
    }
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Interpreter {
    pub token: String,
    pub min_version: String,
}

impl Interpreter {
    pub fn minimum(&self) -> Option<[u32; 3]> {
        let mut parts = self.min_version.split('.');
        let part = |value: &str| {
            (value.len() <= 9 && value.bytes().all(|b| b.is_ascii_digit()))
                .then(|| value.parse::<u32>().ok())
                .flatten()
        };
        let major = part(parts.next()?)?;
        let minor = part(parts.next()?)?;
        let patch = match (self.token.as_str(), parts.next()) {
            ("python", None) => 0,
            ("bb", Some(patch)) => part(patch)?,
            _ => return None,
        };
        parts.next().is_none().then_some([major, minor, patch])
    }
}

const V1_DESCRIPTOR_BYTES: usize = 64 * 1024;
pub const MAX_DESCRIPTOR_BYTES: usize = 256 * 1024;

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum DescriptorError {
    TooLarge,
    InvalidJson,
    Version,
    Fields,
}

/// Check the descriptor before either host selects a launch.
pub fn parse_descriptor(bytes: &[u8]) -> Result<Descriptor, DescriptorError> {
    if bytes.len() > MAX_DESCRIPTOR_BYTES {
        return Err(DescriptorError::TooLarge);
    }
    let descriptor: Descriptor =
        serde_json::from_slice(bytes).map_err(|_| DescriptorError::InvalidJson)?;
    match descriptor.descriptor_version {
        1 if bytes.len() > V1_DESCRIPTOR_BYTES => return Err(DescriptorError::TooLarge),
        1 | 3 if descriptor.browser.is_none() && descriptor.commands.is_some() => (),
        2 if descriptor.browser.is_some() => (),
        _ => return Err(DescriptorError::Version),
    }
    let interpreter = descriptor.interpreter.as_ref();
    if interpreter.is_some_and(|spec| spec.minimum().is_none()) {
        return Err(DescriptorError::Fields);
    }
    validate::descriptor(&descriptor)
        .then_some(descriptor)
        .ok_or(DescriptorError::Fields)
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Browser {
    pub launch: BrowserLaunch,
    #[serde(deserialize_with = "assets")]
    pub assets: BTreeMap<String, Sha256>,
    pub requires: Vec<String>,
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct BrowserLaunch {
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub session: Option<BrowserEntry>,
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub extension: Option<BrowserEntry>,
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub package: Option<BrowserEntry>,
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct BrowserEntry {
    pub entry: String,
    pub transport: BrowserTransport,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq, Deserialize, Serialize)]
#[serde(rename_all = "kebab-case")]
pub enum BrowserTransport {
    MessagePort,
}

pub fn browser_path(value: &str) -> bool {
    value.len() <= 1024
        && value.split('/').all(|part| {
            !matches!(part, "" | "." | "..")
                && part
                    .bytes()
                    .all(|ch| ch.is_ascii_alphanumeric() || matches!(ch, b'.' | b'_' | b'-'))
        })
}

fn assets<'de, D: Deserializer<'de>>(input: D) -> Result<BTreeMap<String, Sha256>, D::Error> {
    struct AssetTable;
    impl<'de> Visitor<'de> for AssetTable {
        type Value = BTreeMap<String, Sha256>;

        fn expecting(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
            out.write_str("a bounded table of distinct package asset paths and digests")
        }

        fn visit_map<A: MapAccess<'de>>(self, mut map: A) -> Result<Self::Value, A::Error> {
            let mut assets = BTreeMap::new();
            let mut folded = BTreeSet::new();
            while let Some((path, digest)) = map.next_entry::<String, Sha256>()? {
                if assets.len() == 2048
                    || !browser_path(&path)
                    || !folded.insert(path.to_ascii_lowercase())
                {
                    return Err(de::Error::custom("Invalid or repeated package asset path."));
                }
                assets.insert(path, digest);
            }
            if assets.is_empty() {
                return Err(de::Error::custom("The asset table is empty."));
            }
            Ok(assets)
        }
    }
    input.deserialize_map(AssetTable)
}

fn platforms<'de, D: Deserializer<'de>>(
    input: D,
) -> Result<Option<BTreeMap<String, Platform>>, D::Error> {
    struct Platforms;
    impl<'de> Visitor<'de> for Platforms {
        type Value = Option<BTreeMap<String, Platform>>;

        fn expecting(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
            out.write_str("a table of distinct native platforms")
        }

        fn visit_map<A: MapAccess<'de>>(self, mut map: A) -> Result<Self::Value, A::Error> {
            let mut platforms = BTreeMap::new();
            while let Some((tag, platform)) = map.next_entry::<String, Platform>()? {
                if platforms.len() == 6 || platforms.insert(tag, platform).is_some() {
                    return Err(de::Error::custom("Invalid or repeated platform."));
                }
            }
            Ok(Some(platforms))
        }
    }
    input.deserialize_map(Platforms)
}

/// Skip an absent field when the descriptor is written.
fn none<T>(value: &Option<T>) -> bool {
    value.is_none()
}

fn present<'de, T: Deserialize<'de>, D: Deserializer<'de>>(
    input: D,
) -> Result<Option<T>, D::Error> {
    T::deserialize(input).map(Some)
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Discovery {
    pub include: Vec<String>,
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub exclude: Option<Vec<String>>,
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub directory_entries: Option<Vec<String>>,
}

impl Discovery {
    pub fn valid(&self) -> bool {
        !self.include.is_empty()
            && valid_patterns(&self.include)
            && self.exclude.as_deref().is_none_or(valid_patterns)
            && self.directory_entries.as_deref().is_none_or(|entries| {
                unique(entries, 16)
                    && entries.iter().all(|entry| {
                        entry.chars().count() <= 1024
                            && entry.split('/').all(|part| {
                                super::discovery_entry(part)
                                    && !part.contains(['*', '?', '[', ']', '{', '}'])
                            })
                    })
            })
    }

    pub fn matches_name(&self, name: &str) -> bool {
        self.include
            .iter()
            .any(|pattern| name_matches(pattern, name))
            && !self
                .exclude
                .iter()
                .flatten()
                .any(|pattern| name_matches(pattern, name))
    }
}

fn unique<T: PartialEq>(values: &[T], max: usize) -> bool {
    values.len() <= max
        && values
            .iter()
            .enumerate()
            .all(|(i, v)| !values.get(..i).unwrap_or_default().contains(v))
}

fn valid_patterns(patterns: &[String]) -> bool {
    unique(patterns, 32)
        && patterns.iter().all(|pattern| {
            !pattern.is_empty()
                && pattern.chars().count() <= 128
                && !pattern.contains(['/', '\\', '[', ']', '{', '}', ':', '#'])
                && !pattern.contains("**")
                && !pattern.bytes().any(|b| b.is_ascii_control())
        })
}

fn name_matches(pattern: &str, name: &str) -> bool {
    let (mut pattern, mut name) = (pattern, name);
    let mut star = None;
    loop {
        match (pattern.chars().next(), name.chars().next()) {
            (None, None) => return true,
            (Some('*'), _) => {
                pattern = pattern.get(1..).unwrap_or_default();
                star = Some((pattern, name));
                continue;
            }
            (Some(p), Some(n)) if p == '?' || p == n => {
                pattern = pattern.get(p.len_utf8()..).unwrap_or_default();
                name = name.get(n.len_utf8()..).unwrap_or_default();
                continue;
            }
            _ => (),
        }
        let Some((rest, retry)) = star else {
            return false;
        };
        let Some(first) = retry.chars().next() else {
            return false;
        };
        pattern = rest;
        name = retry.get(first.len_utf8()..).unwrap_or_default();
        star = Some((pattern, name));
    }
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Manual {
    pub pages: Vec<ManualPage>,
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct ManualPage {
    pub slug: String,
    pub title: String,
    pub blurb: String,
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub label: Option<String>,
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub aliases: Option<Vec<String>>,
    pub path: String,
}

#[derive(Clone, Debug, Default, PartialEq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Commands {
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub package: Option<Vec<String>>,
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub session: Option<Vec<String>>,
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub extension: Option<Vec<String>>,
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Platform {
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub commands: Option<Commands>,
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub unavailable: Option<Vec<PackageOperation>>,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq, Deserialize, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum PackageOperation {
    Session,
    Extension,
    Tool,
}

impl PackageOperation {
    pub const fn name(self) -> &'static str {
        match self {
            Self::Session => "session",
            Self::Extension => "extension",
            Self::Tool => "tool",
        }
    }
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Cli {
    pub operation: String,
    pub help: String,
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub network: Option<CliNetwork>,
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub grants: Option<CliGrants>,
}

#[derive(Clone, Debug, Default, PartialEq, Eq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct CliGrants {
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub stdin: Option<bool>,
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub cwd: Option<CliCwd>,
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub env: Option<Vec<String>>,
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub network: Option<CliNetworkGrant>,
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub shared_dirs: Option<Vec<String>>,
}

impl CliGrants {
    pub fn is_empty(&self) -> bool {
        self.stdin.is_none()
            && self.cwd.is_none()
            && self.env.is_none()
            && self.network.is_none()
            && self.shared_dirs.is_none()
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq, Deserialize, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum CliCwd {
    None,
    Read,
    ReadWrite,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq, Deserialize, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum CliNetworkGrant {
    None,
    Proxy,
    Direct,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq, Deserialize, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum CliNetwork {
    None,
    Proxy,
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Sandbox {
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub boot_read: Option<Vec<String>>,
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub allocations: Option<Vec<Allocation>>,
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub environment: Option<Vec<EnvironmentRequest>>,
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub network: Option<NetworkRequests>,
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct NetworkRequests {
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub prepare: Option<Network>,
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub session: Option<Network>,
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub extension: Option<Network>,
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct EnvironmentRequest {
    pub name: String,
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub read: Option<bool>,
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Session {
    pub tool: Tool,
    pub state: State,
    pub prompts: Prompts,
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub required_features: Option<Vec<String>>,
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub presentation: Option<Presentation>,
}

#[derive(Clone, Debug, Default, Eq, PartialEq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Presentation {
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub context_intro: Option<String>,
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub fold_call: Option<String>,
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub guides: Option<Guides>,
}

#[derive(Clone, Debug, Default, Eq, PartialEq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Guides {
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub council_lead: Option<String>,
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub council_child: Option<String>,
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub parent_history_hint: Option<String>,
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub shell: Option<String>,
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub council_messages: Option<String>,
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub council_reply: Option<String>,
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub history: Option<String>,
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub mcp: Option<String>,
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Tool {
    pub name: String,
    pub source_parameter: String,
    pub description: String,
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Prompts {
    pub core: String,
    pub capabilities: String,
}

#[cfg(test)]
mod descriptor_tests {
    use super::*;

    #[test]
    fn parser_rejects_unadmitted_versions_and_browser_fields() {
        let mut manifest = serde_json::json!({
            "descriptor_version":1, "protocol_version":1,
            "id":"fixture-worker", "version":"0.1.0", "display_name":"Fixture",
            "language":"fixture", "roles":["extension"], "commands":{"package":["bin/start"],"extension":["bin/start"]}
        });
        let parse =
            |value: &serde_json::Value| parse_descriptor(&serde_json::to_vec(value).unwrap());
        assert_eq!(parse(&manifest).unwrap().id, "fixture-worker");
        manifest["descriptor_version"] = 2.into();
        assert_eq!(parse(&manifest), Err(DescriptorError::Version));
        manifest["descriptor_version"] = 1.into();
        manifest["browser"] = serde_json::json!({});
        assert_eq!(parse(&manifest), Err(DescriptorError::InvalidJson));
        assert_eq!(
            parse_descriptor(&vec![b' '; MAX_DESCRIPTOR_BYTES + 1]),
            Err(DescriptorError::TooLarge)
        );
    }
}
