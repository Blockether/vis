//! Readers for the JSON of other programs. Use them with `#[serde(default, …)]`.
use serde::{
    Deserialize, Deserializer,
    de::{DeserializeOwned, IgnoredAny},
};
use serde_json::{Map, Value};
use std::{
    collections::BTreeMap,
    path::{Path, PathBuf},
};
use vis_lang::json::{or_default, rows};

/// A file that the project or a driver wrote. The default when it is missing or broken.
/// It goes through a `Value`: people repeat keys in these files, and the last one wins.
pub(crate) fn file<T: DeserializeOwned + Default>(file: PathBuf) -> T {
    vis_lang::fs::read(file)
        .ok()
        .and_then(|bytes| serde_json::from_slice::<Value>(&bytes).ok())
        .and_then(|value| T::deserialize(value).ok())
        .unwrap_or_default()
}

/// Models often give one path as a plain string.
pub(crate) fn one_or_many<'de, D: Deserializer<'de>>(from: D) -> Result<Vec<String>, D::Error> {
    let given = Value::deserialize(from)?;
    if let Value::String(one) = given {
        return Ok(vec![one]);
    }
    rows(given).map_err(serde::de::Error::custom)
}

/// The entries of an object that are text.
fn texts<'de, D: Deserializer<'de>>(from: D) -> Result<BTreeMap<String, String>, D::Error> {
    let fields: Map<String, Value> = or_default(from)?;
    let texts = fields.into_iter().filter_map(|(name, value)| match value {
        Value::String(text) => Some((name, text)),
        Value::Null | Value::Bool(_) | Value::Number(_) | Value::Array(_) | Value::Object(_) => {
            None
        }
    });
    Ok(texts.collect())
}

/// The key is there, with any value.
pub(crate) fn present<'de, D: Deserializer<'de>>(from: D) -> Result<bool, D::Error> {
    IgnoredAny::deserialize(from)?;
    Ok(true)
}

/// The folders of the packages of a workspace: a list, or an object with a list.
#[derive(Deserialize)]
#[serde(untagged)]
pub(crate) enum Workspaces {
    Globs(Vec<String>),
    Object { packages: Vec<String> },
}

impl Default for Workspaces {
    fn default() -> Self {
        Self::Globs(Vec::new())
    }
}

impl Workspaces {
    pub(crate) fn globs(&self) -> &[String] {
        match self {
            Self::Globs(globs) | Self::Object { packages: globs } => globs,
        }
    }
}

/// The `node` that `volta` or `engines` names.
#[derive(Default, Deserialize)]
#[serde(default)]
pub(crate) struct NodeRelease {
    #[serde(deserialize_with = "or_default")]
    pub node: String,
}

/// `package.json`.
#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
pub(crate) struct Manifest {
    #[serde(deserialize_with = "or_default")]
    pub package_manager: String,
    #[serde(deserialize_with = "texts")]
    pub scripts: BTreeMap<String, String>,
    #[serde(deserialize_with = "texts")]
    pub dependencies: BTreeMap<String, String>,
    #[serde(deserialize_with = "texts")]
    pub dev_dependencies: BTreeMap<String, String>,
    #[serde(deserialize_with = "texts")]
    pub peer_dependencies: BTreeMap<String, String>,
    #[serde(deserialize_with = "texts")]
    pub optional_dependencies: BTreeMap<String, String>,
    #[serde(deserialize_with = "or_default")]
    pub workspaces: Workspaces,
    #[serde(deserialize_with = "or_default")]
    pub volta: NodeRelease,
    #[serde(deserialize_with = "or_default")]
    pub engines: NodeRelease,
    #[serde(rename = "eslintConfig", deserialize_with = "present")]
    pub has_eslint_config: bool,
    #[serde(rename = "prettier", deserialize_with = "present")]
    pub has_prettier_config: bool,
}

impl Manifest {
    pub(crate) fn of(dir: &Path) -> Self {
        file(dir.join("package.json"))
    }

    pub(crate) fn declares(&self, tool: &str) -> bool {
        self.installs(tool) || self.peer_dependencies.contains_key(tool)
    }

    /// The packages that an install brings, each with its version.
    pub(crate) fn needs(&self) -> BTreeMap<&str, &str> {
        [
            &self.dependencies,
            &self.dev_dependencies,
            &self.optional_dependencies,
        ]
        .into_iter()
        .flatten()
        .map(|(name, version)| (name.as_str(), version.as_str()))
        .collect()
    }

    /// The package manager puts it in `node_modules`.
    pub(crate) fn installs(&self, tool: &str) -> bool {
        self.dev_dependencies.contains_key(tool) || self.dependencies.contains_key(tool)
    }
}
