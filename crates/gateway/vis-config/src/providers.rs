use serde::{Deserialize, Deserializer};
use serde_json::Value;
use std::{borrow::Cow, collections::BTreeMap};
use vis_contract::foreign;

/// The configured fleet, before the router adds built-in provider metadata.
#[derive(Clone, Debug, Default, PartialEq, Deserialize)]
#[serde(default)]
pub struct ProviderConfig {
    #[serde(deserialize_with = "providers")]
    pub providers: Vec<ConfiguredProvider>,
    #[serde(deserialize_with = "word")]
    pub default_provider: Option<String>,
    #[serde(deserialize_with = "word")]
    pub default_model: Option<String>,
    #[serde(deserialize_with = "word")]
    pub fallback_provider: Option<String>,
    #[serde(deserialize_with = "word")]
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
        foreign::view(value)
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
fn word<'de, D: Deserializer<'de>>(from: D) -> Result<Option<String>, D::Error> {
    Ok(foreign::word(from)?.map(Cow::into_owned))
}

/// A bad entry does not hide the rest of the fleet.
fn providers<'de, D: Deserializer<'de>>(from: D) -> Result<Vec<ConfiguredProvider>, D::Error> {
    let rows = foreign::values(from)?.into_iter();
    Ok(rows
        .filter_map(|row| serde_json::from_value(row).ok())
        .collect())
}

fn models<'de, D: Deserializer<'de>>(d: D) -> Result<Vec<ConfiguredModel>, D::Error> {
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
                 "reasoning_level":"high", "reasoning_effort":"medium", "extra":true, "weight":0.5,
                 "models":["simple", {"name":"full", "api_style":"responses", "context":10,
                     "input_limit":6,"output_limit":4,"extra":{"nested":true}}]},
                {"id":"second", "api_key":null, "api_key_command":"test", "models":[]},
                {"id":"third"}
            ]
        });
        let typed = serde_json::from_value::<ProviderConfig>(expected.clone()).unwrap();
        assert_eq!(ProviderConfig::read(&expected), typed);
        assert_eq!(typed.providers[0].options["weight"], json!(0.5));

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
