use serde::Deserialize;
use serde_json::Value;
use std::collections::BTreeMap;

/// The configured fleet, before the router adds built-in provider metadata.
#[derive(Clone, Debug, Default, PartialEq, Deserialize)]
#[serde(default)]
pub struct ProviderConfig {
    pub providers: Vec<ConfiguredProvider>,
    pub default_provider: Option<String>,
    pub default_model: Option<String>,
    pub fallback_provider: Option<String>,
    pub fallback_model: Option<String>,
}

/// A file entry. Debug output does not show credentials or request overrides.
#[derive(Clone, PartialEq, Deserialize)]
pub struct ConfiguredProvider {
    pub id: String,
    pub base_url: Option<String>,
    pub api_style: Option<String>,
    pub compatibility: Option<String>,
    pub api_key: Option<String>,
    pub api_key_command: Option<Command>,
    #[serde(default)]
    #[serde(deserialize_with = "models")]
    pub models: Vec<ConfiguredModel>,
    pub reasoning_level: Option<String>,
    pub reasoning_effort: Option<String>,
    #[serde(flatten)]
    pub options: BTreeMap<String, Value>,
}

impl std::fmt::Debug for ConfiguredProvider {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        out.debug_struct("ConfiguredProvider")
            .field("id", &self.id)
            .field("models", &self.models)
            .finish_non_exhaustive()
    }
}

#[derive(Clone, PartialEq, Deserialize)]
pub struct ConfiguredModel {
    pub name: String,
    pub api_style: Option<String>,
    pub context: Option<u64>,
    pub input_limit: Option<u64>,
    pub output_limit: Option<u64>,
    #[serde(flatten)]
    pub options: BTreeMap<String, Value>,
}

impl std::fmt::Debug for ConfiguredModel {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        out.debug_struct("ConfiguredModel")
            .field("name", &self.name)
            .finish_non_exhaustive()
    }
}

fn pick(value: &Value, key: &str) -> Option<String> {
    value[key].as_str().map(str::to_owned)
}

/// `Some(None)` for null or absent, `None` when `read` refuses the value.
pub(crate) fn field<T>(value: &Value, read: impl FnOnce(&Value) -> Option<T>) -> Option<Option<T>> {
    if value.is_null() {
        Some(None)
    } else {
        read(value).map(Some)
    }
}

fn text(value: &Value) -> Option<String> {
    value.as_str().map(str::to_owned)
}

fn model(v: &Value) -> Option<ConfiguredModel> {
    let (name, options) = if let Some(name) = v.as_str() {
        (name.to_owned(), BTreeMap::new())
    } else {
        (
            text(&v["name"])?,
            options(
                v,
                &[
                    "name",
                    "api_style",
                    "context",
                    "input_limit",
                    "output_limit",
                ],
            )?,
        )
    };
    Some(ConfiguredModel {
        name,
        api_style: field(&v["api_style"], text)?,
        context: field(&v["context"], Value::as_u64)?,
        input_limit: field(&v["input_limit"], Value::as_u64)?,
        output_limit: field(&v["output_limit"], Value::as_u64)?,
        options,
    })
}

fn options(v: &Value, known: &[&str]) -> Option<BTreeMap<String, Value>> {
    Some(
        v.as_object()?
            .iter()
            .filter(|(k, _)| !known.contains(&k.as_str()))
            .map(|(k, v)| (k.clone(), v.clone()))
            .collect(),
    )
}

fn provider(v: &Value) -> Option<ConfiguredProvider> {
    let models = if let Some(models) = v.get("models") {
        models
            .as_array()?
            .iter()
            .map(model)
            .collect::<Option<_>>()?
    } else {
        Vec::new()
    };
    Some(ConfiguredProvider {
        id: text(&v["id"])?,
        base_url: field(&v["base_url"], text)?,
        api_style: field(&v["api_style"], text)?,
        compatibility: field(&v["compatibility"], text)?,
        api_key: field(&v["api_key"], text)?,
        api_key_command: field(&v["api_key_command"], |c| {
            if let Some(command) = text(c) {
                Some(Command::Shell(command))
            } else {
                c.as_array()?
                    .iter()
                    .map(text)
                    .collect::<Option<_>>()
                    .map(Command::Args)
            }
        })?,
        models,
        reasoning_level: field(&v["reasoning_level"], text)?,
        reasoning_effort: field(&v["reasoning_effort"], text)?,
        options: options(
            v,
            &[
                "id",
                "base_url",
                "api_style",
                "compatibility",
                "api_key",
                "api_key_command",
                "models",
                "reasoning_level",
                "reasoning_effort",
            ],
        )?,
    })
}

impl ProviderConfig {
    pub(crate) fn reasoning_defaults(&self, provider: Option<&str>) -> [Option<String>; 2] {
        let wanted = provider
            .or_else(|| {
                self.default_model
                    .as_deref()?
                    .split_once('/')
                    .map(|(p, _)| p)
            })
            .or(self.default_provider.as_deref());
        wanted
            .and_then(|id| self.providers.iter().find(|p| p.id == id))
            .or_else(|| {
                if provider.is_none() {
                    self.providers.first()
                } else {
                    None
                }
            })
            .map_or([None, None], |p| {
                [p.reasoning_level.clone(), p.reasoning_effort.clone()]
            })
    }

    /// Read provider settings without resolving environment values.
    pub fn read(value: &Value) -> Self {
        // A bad entry does not hide the rest of the fleet on a lenient read.
        Self {
            providers: value["providers"]
                .as_array()
                .into_iter()
                .flatten()
                .filter_map(provider)
                .collect(),
            default_provider: pick(value, "default_provider"),
            default_model: pick(value, "default_model"),
            fallback_provider: pick(value, "fallback_provider"),
            fallback_model: pick(value, "fallback_model"),
        }
    }
}

/// A command in its shell string or argument vector form.
#[derive(Clone, PartialEq, Deserialize)]
#[serde(untagged)]
pub enum Command {
    Shell(String),
    Args(Vec<String>),
}
impl std::fmt::Debug for Command {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        out.write_str("Command(..)")
    }
}
fn models<'de, D: serde::Deserializer<'de>>(d: D) -> Result<Vec<ConfiguredModel>, D::Error> {
    let values = Vec::<Value>::deserialize(d)?;
    values
        .into_iter()
        .map(|v| {
            let v = if v.is_string() {
                serde_json::json!({"name":v})
            } else {
                v
            };
            serde_json::from_value(v).map_err(serde::de::Error::custom)
        })
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn lenient_reader_matches_typed_provider_entries() {
        let expected = json!({
            "default_provider": "test", "default_model": "test/simple",
            "fallback_model": "second/other", "providers": [
                {"id":"test", "base_url":"https://example.test", "api_style":"chat",
                 "compatibility":"other", "api_key_command":["test", "arg"],
                 "reasoning_level":"high", "reasoning_effort":"medium", "extra":true,
                 "models":["simple", {"name":"full", "api_style":"responses", "context":10,
                     "input_limit":6,"output_limit":4,"extra":{"nested":true}}]},
                {"id":"second", "api_key":null, "api_key_command":"test", "models":[]},
                {"id":"third"}
            ]
        });
        let typed = serde_json::from_value::<ProviderConfig>(expected.clone()).unwrap();
        assert_eq!(ProviderConfig::read(&expected), typed);

        let mut mixed = expected;
        let providers = mixed["providers"].as_array_mut().unwrap();
        for bad in [
            json!({"id":"bad", "models":null}),
            json!({"id":"bad", "models":[{"name":"bad", "context":-1}]}),
            json!({"id":"bad", "api_key_command":[1]}),
            json!({"id":"bad", "base_url":5}),
            json!({"models":[]}),
        ] {
            assert!(serde_json::from_value::<ConfiguredProvider>(bad.clone()).is_err());
            providers.insert(1, bad);
        }
        assert_eq!(ProviderConfig::read(&mixed), typed);
    }
}
