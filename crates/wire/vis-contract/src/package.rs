//! Runtime package descriptor at the contract pin.

use serde::{
    Deserialize, Deserializer, Serialize, Serializer,
    de::{self, MapAccess, Visitor},
};
use std::{
    collections::{BTreeMap, BTreeSet},
    fmt,
    str::FromStr,
};

mod target;
mod validate;
pub use target::Target;
pub use validate::{environment_name, non_blank, valid_id};

/// The install record of a runtime: the releases that a person approved, by their version.
#[derive(Clone, Debug, Default, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct InstallRecord {
    /// The version that sessions use.
    pub selected: Option<String>,
    /// The version whose files are not in their place yet.
    #[serde(default)]
    pub pending: Option<String>,
    pub releases: BTreeMap<String, ApprovedRelease>,
}

impl InstallRecord {
    /// The name of the file in the runtime store.
    #[must_use]
    pub fn file_name(id: &str) -> String {
        format!(".managed-{id}.json")
    }
}

/// A release that a person approved, by the digest of its files.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct ApprovedRelease {
    pub source: String,
    pub source_redacted: bool,
    pub release: Option<String>,
    pub target: Target,
    pub size: u64,
    pub archive_sha256: Sha256,
    pub tree_sha256: Sha256,
}

/// A SHA-256 digest. Its text has 64 lowercase hexadecimal digits.
#[derive(Clone, Copy, PartialEq, Eq)]
pub struct Sha256(pub [u8; 32]);

impl Sha256 {
    fn text(self) -> [u8; 64] {
        let digit = |value: u8| b"0123456789abcdef".get(usize::from(value)).copied();
        let mut text = [b'0'; 64];
        let (pairs, _) = text.as_chunks_mut::<2>();
        for ([high, low], byte) in pairs.iter_mut().zip(self.0) {
            *high = digit(byte >> 4).unwrap_or_default();
            *low = digit(byte & 15).unwrap_or_default();
        }
        text
    }
}

impl fmt::Display for Sha256 {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.write_str(str::from_utf8(&self.text()).unwrap_or_default())
    }
}

impl fmt::Debug for Sha256 {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Display::fmt(self, out)
    }
}

impl FromStr for Sha256 {
    type Err = &'static str;

    fn from_str(text: &str) -> Result<Self, Self::Err> {
        const REFUSAL: &str = "Use a lowercase SHA-256 digest.";
        let digit = |byte: u8| {
            let digit = char::from(byte)
                .to_digit(16)
                .filter(|_| !byte.is_ascii_uppercase());
            digit
                .and_then(|digit| u8::try_from(digit).ok())
                .ok_or(REFUSAL)
        };
        let (pairs, _) = text.as_bytes().as_chunks::<2>();
        let mut digest = [0; 32];
        if text.len() != 64 {
            return Err(REFUSAL);
        }
        for (byte, [high, low]) in digest.iter_mut().zip(pairs) {
            *byte = digit(*high)? << 4 | digit(*low)?;
        }
        Ok(Self(digest))
    }
}

impl Serialize for Sha256 {
    fn serialize<S: Serializer>(&self, out: S) -> Result<S::Ok, S::Error> {
        out.serialize_str(str::from_utf8(&self.text()).unwrap_or_default())
    }
}

impl<'de> Deserialize<'de> for Sha256 {
    fn deserialize<D: Deserializer<'de>>(from: D) -> Result<Self, D::Error> {
        struct Digits;
        impl Visitor<'_> for Digits {
            type Value = Sha256;

            fn expecting(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
                out.write_str("a SHA-256 digest")
            }

            fn visit_str<E: de::Error>(self, text: &str) -> Result<Sha256, E> {
                text.parse().map_err(E::custom)
            }
        }
        from.deserialize_str(Digits)
    }
}

/// Whether the text can be one part of a path.
pub fn segment(value: &str) -> bool {
    !matches!(value.trim(), "" | "." | "..")
        && !value.contains(['/', '\\', ':'])
        && !value.chars().any(char::is_control)
}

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
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub version_prefix: Option<String>,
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
        let patch = if self.token == "python" {
            if self.version_prefix.is_some() {
                return None;
            }
            0
        } else {
            let prefix = self.version_prefix.as_deref()?;
            if !valid_id(&self.token)
                || !(1..=128).contains(&prefix.len())
                || !prefix.bytes().all(|b| (b' '..=b'~').contains(&b))
            {
                return None;
            }
            part(parts.next()?)?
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
                let valid = assets.len() < 2048
                    && browser_path(&path)
                    && folded.insert(path.to_ascii_lowercase());
                valid
                    .then(|| assets.insert(path, digest))
                    .ok_or_else(|| de::Error::custom("Invalid or repeated package asset path."))?;
            }
            (!assets.is_empty())
                .then_some(assets)
                .ok_or_else(|| de::Error::custom("The asset table is empty."))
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
                let repeated = platforms.insert(tag, platform).is_some();
                (!repeated)
                    .then_some(())
                    .ok_or_else(|| de::Error::custom("Invalid or repeated platform."))?;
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
                unique(entries, 16) && entries.iter().all(|entry| plain_entry(entry))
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

/// Whether the text names one entry of a directory, without a pattern.
fn plain_entry(entry: &str) -> bool {
    let plain = |part| {
        crate::worker::discovery_entry(part) && !part.contains(['*', '?', '[', ']', '{', '}'])
    };
    entry.chars().count() <= 1024 && entry.split('/').all(plain)
}

pub(crate) fn unique<T: PartialEq>(values: &[T], max: usize) -> bool {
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
    pub reserved_names: Option<Vec<String>>,
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub keywords: Option<Vec<String>>,
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub member_keywords: Option<Vec<String>>,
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
pub struct ProjectGuide {
    pub separator: String,
    pub example: String,
    pub usage: String,
}

#[derive(Clone, Debug, Default, Eq, PartialEq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Guides {
    #[serde(default, skip_serializing_if = "none", deserialize_with = "present")]
    pub project: Option<ProjectGuide>,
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
