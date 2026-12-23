//! Resolve approved names without putting host configuration in the worker.

use super::*;
use crate::config::NativeConfigFiles;
use std::sync::Arc;
use vis_config::{Config, ConfigPaths, ConfigSources};

const MAX_DOTENV_BYTES: u64 = 256 * 1024;

pub(in crate::host::extensions) struct Environment {
    declared: Value,
    root: Option<PathBuf>,
    dotenv: Option<BTreeMap<String, String>>,
}

impl Environment {
    pub async fn load(home: &Path, root: Option<&Path>, sources: ConfigSources) -> Option<Self> {
        let declared = Config::read(
            Arc::new(NativeConfigFiles::default()),
            ConfigPaths {
                home: home.to_str()?.into(),
                root: root.and_then(Path::to_str).map(str::to_owned),
            },
            sources,
        )
        .await
        .ok()?
        .raw()["environment"]
            .take();
        Some(Self {
            declared,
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

    pub(super) fn resolve(&mut self, name: &str) -> Option<String> {
        let entry = self.declared.get(name).unwrap_or(&Value::Null);
        let source = |key| {
            entry[key]
                .as_str()
                .map(str::trim)
                .filter(|name| !name.is_empty())
        };
        let value = if entry.is_null() || entry == false {
            self.dotenv(name).or_else(|| host_value(name))
        } else if let Some(key) = source("env") {
            host_value(key)
        } else if let Some(key) = source("dotenv").map(str::to_owned) {
            self.dotenv(&key)
        } else {
            match &entry["literal"] {
                Value::String(value) => Some(value.clone()),
                value @ (Value::Bool(_) | Value::Number(_)) => Some(value.to_string()),
                // No ambient fallback for an explicit source that this host cannot resolve.
                _ => None,
            }
        }?;
        let value = value.trim();
        (!value.is_empty() && !value.contains('\0')).then(|| value.to_owned())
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
            declared: json!({
                "DECLARED": {"literal": 3}, "MASK": {"dotenv": "MASK"},
                "VALUE": {"dotenv": "ALIAS"}, "UNSET": {"command": ["not-run"]},
            }),
            root: Some(temp.0.clone()),
            dotenv: None,
        };
        assert_eq!(env.resolve("DECLARED").as_deref(), Some("3"));
        assert_eq!(env.resolve("MASK"), None);
        assert_eq!(env.resolve("VALUE").as_deref(), Some("new#value"));
        assert_eq!(env.resolve("LOCAL").as_deref(), Some("local"));
        assert_eq!(env.resolve("UNSET"), None);
        assert_eq!(env.dotenv("VALUE").as_deref(), Some("chosen#value"));
    }
}
