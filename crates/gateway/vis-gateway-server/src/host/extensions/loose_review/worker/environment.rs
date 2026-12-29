//! Resolve approved names without putting host configuration in the worker.

use super::*;
use crate::{config::NativeConfigFiles, host::extensions::package::gateway_call::shaped};
use serde::Deserialize;
use std::sync::Arc;
use vis_config::{Config, ConfigPaths, ConfigSources};
use vis_contract::{
    foreign,
    open::{Object, or_default},
};

const MAX_DOTENV_BYTES: u64 = 256 * 1024;

/// Where the configuration takes a value from. It can hold a secret, so it has no `Debug`.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Source {
    #[serde(deserialize_with = "or_default")]
    env: Option<String>,
    #[serde(deserialize_with = "or_default")]
    dotenv: Option<String>,
    literal: Option<Value>,
}

pub(in crate::host::extensions) struct Environment {
    declared: BTreeMap<String, Source>,
    root: Option<PathBuf>,
    dotenv: Option<BTreeMap<String, String>>,
}

impl Environment {
    pub async fn load(home: &Path, root: Option<&Path>, sources: ConfigSources) -> Option<Self> {
        let config = Config::read(
            Arc::new(NativeConfigFiles::default()),
            ConfigPaths {
                home: home.to_str()?.into(),
                root: root.and_then(Path::to_str).map(str::to_owned),
            },
            sources,
        )
        .await
        .ok()?;
        Some(Self {
            declared: sources_of(foreign::view(config.raw())),
            root: root.map(Path::to_owned),
            dotenv: None,
        })
    }

    fn dotenv(&mut self, name: &str) -> Option<String> {
        self.dotenv
            .get_or_insert_with(|| {
                let mut values = BTreeMap::new();
                if let Some(root) = &self.root {
                    // The primary file also masks a non-empty local value with a blank value.
                    for file in [".env.local", ".env"] {
                        if let Some(text) = read_dotenv(&root.join(file)) {
                            values.extend(text.lines().filter_map(assignment));
                        }
                    }
                }
                values
            })
            .get(name)
            .filter(|value| !value.is_empty())
            .cloned()
    }

    pub(in crate::host::extensions) fn resolve(&mut self, name: &str) -> Option<String> {
        let named = |key: &Option<String>| {
            let key = key.as_deref().map(str::trim);
            key.filter(|key| !key.is_empty()).map(str::to_owned)
        };
        let value = match self.declared.get(name) {
            None => self.dotenv(name).or_else(|| host_value(name)),
            Some(source) => {
                if let Some(key) = named(&source.env) {
                    host_value(&key)
                } else if let Some(key) = named(&source.dotenv) {
                    self.dotenv(&key)
                } else {
                    // No ambient fallback for an explicit source that this host cannot resolve.
                    source.literal.as_ref().and_then(scalar)
                }
            }
        }?;
        let value = value.trim();
        (!value.is_empty() && !value.contains('\0')).then(|| value.to_owned())
    }
}

/// The variables that the configuration declares, each in one of several shapes.
#[derive(Default, Deserialize)]
#[serde(default)]
pub(crate) struct Variables {
    #[serde(deserialize_with = "foreign::object")]
    pub environment: Object,
}

/// The names that the configuration gives a source. Null and false give none. An entry of
/// another shape has no value, and no fallback.
fn sources_of(variables: Variables) -> BTreeMap<String, Source> {
    let entries = variables.environment.into_iter();
    entries
        .filter(|(_, entry)| !entry.is_null() && *entry != false)
        .map(|(name, entry)| (name, shaped(entry).unwrap_or_default()))
        .collect()
}

fn scalar(value: &Value) -> Option<String> {
    match value {
        Value::String(value) => Some(value.clone()),
        Value::Bool(_) | Value::Number(_) => Some(value.to_string()),
        Value::Null | Value::Array(_) | Value::Object(_) => None,
    }
}

fn host_value(name: &str) -> Option<String> {
    (!name.contains(['\0', '=']))
        .then(|| std::env::var(name).ok())
        .flatten()
}

pub(crate) fn read_dotenv(path: &Path) -> Option<String> {
    let mut text = String::new();
    approval::open_regular(path)
        .ok()?
        .take(MAX_DOTENV_BYTES + 1)
        .read_to_string(&mut text)
        .ok()?;
    (text.len() as u64 <= MAX_DOTENV_BYTES).then_some(text)
}

pub(crate) fn assignment(line: &str) -> Option<(String, String)> {
    let line = line.trim_start_matches('\u{feff}').trim();
    let line = line
        .strip_prefix("export")
        .filter(|tail| tail.starts_with(char::is_whitespace))
        .map_or(line, str::trim_start);
    let (key, value) = line.split_once('=')?;
    let key = key.trim_end();
    if !(key.starts_with(|c: char| c.is_ascii_alphabetic() || c == '_')
        && key.bytes().all(|b| b.is_ascii_alphanumeric() || b == b'_'))
    {
        return None;
    }
    let value = value.trim();
    let value = if let Some(quote @ ('"' | '\'')) = value.chars().next() {
        value
            .strip_prefix(quote)
            .and_then(|rest| rest.split_once(quote))
            .map_or(value, |(text, _)| text)
    } else {
        value
            .match_indices('#')
            .find_map(|(i, _)| {
                let prefix = value.get(..i)?;
                prefix
                    .ends_with(char::is_whitespace)
                    .then(|| prefix.trim_end())
            })
            .unwrap_or(value)
    };
    Some((key.into(), value.into()))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::host::extensions::loose_review::tests::world;
    use serde_json::json;

    #[test]
    fn approved_environment_matches_config_source_precedence() {
        let (temp, _, _) = world();
        fs::write(
            temp.0.join(".env"),
            "MASK=
VALUE=old
export VALUE='chosen#value' # keep quotes
ALIAS=new#value # cut comment
",
        )
        .unwrap();
        fs::write(
            temp.0.join(".env.local"),
            "MASK=bad
VALUE=other
LOCAL=local
",
        )
        .unwrap();
        let mut env = Environment {
            declared: sources_of(foreign::view(json!({"environment": {
                "DECLARED": {"literal": 3}, "MASK": {"dotenv": "MASK"},
                "VALUE": {"dotenv": "ALIAS"}, "UNSET": {"command": ["not-run"]},
                "LOCAL": false, "ODD": ["LOCAL"],
            }}))),
            root: Some(temp.0.clone()),
            dotenv: None,
        };
        assert_eq!(env.resolve("DECLARED").as_deref(), Some("3"));
        assert_eq!(env.resolve("MASK"), None);
        assert_eq!(env.resolve("VALUE").as_deref(), Some("new#value"));
        assert_eq!(env.resolve("LOCAL").as_deref(), Some("local"));
        assert_eq!(env.resolve("UNSET"), None);
        assert_eq!(env.resolve("ODD"), None);
        assert_eq!(env.dotenv("VALUE").as_deref(), Some("chosen#value"));
    }
}
