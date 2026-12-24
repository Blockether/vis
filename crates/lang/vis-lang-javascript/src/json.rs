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

/// A file that the project or a driver wrote. The default when it is missing or broken.
/// It goes through a `Value`: people repeat keys in these files, and the last one wins.
pub(crate) fn file<T: DeserializeOwned + Default>(file: PathBuf) -> T {
    vis_lang::fs::read(file)
        .ok()
        .and_then(|bytes| serde_json::from_slice::<Value>(&bytes).ok())
        .and_then(|value| T::deserialize(value).ok())
        .unwrap_or_default()
}

/// A value of another type counts as absent, so one odd key does not hide a report.
pub(crate) fn or_default<'de, D: Deserializer<'de>, T: DeserializeOwned + Default>(
    from: D,
) -> Result<T, D::Error> {
    Ok(T::deserialize(Value::deserialize(from)?).unwrap_or_default())
}

/// The rows that fit.
pub(crate) fn rows<'de, D: Deserializer<'de>, T: DeserializeOwned>(
    from: D,
) -> Result<Vec<T>, D::Error> {
    let rows: Vec<Value> = or_default(from)?;
    Ok(rows
        .into_iter()
        .filter_map(|row| T::deserialize(row).ok())
        .collect())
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

    /// The package manager puts it in `node_modules`.
    pub(crate) fn installs(&self, tool: &str) -> bool {
        self.dev_dependencies.contains_key(tool) || self.dependencies.contains_key(tool)
    }
}
