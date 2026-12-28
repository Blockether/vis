use serde::{Deserialize, Deserializer};
use serde_json::Value;
use vis_contract::{
    config::{ConfiguredProvider, DefaultModels},
    foreign,
};

/// The configured fleet, before the router adds built-in provider metadata.
#[derive(Clone, Debug, Default, PartialEq, Deserialize)]
#[serde(default)]
pub struct ProviderConfig {
    #[serde(deserialize_with = "providers")]
    pub providers: Vec<ConfiguredProvider>,
    #[serde(flatten)]
    pub default_models: DefaultModels,
}

impl ProviderConfig {
    pub(crate) fn reasoning_defaults(&self, provider: Option<&str>) -> [Option<String>; 2] {
        let wanted = provider
            .or_else(|| {
                self.default_models
                    .default_model
                    .as_deref()?
                    .split_once('/')
                    .map(|(p, _)| p)
            })
            .or(self.default_models.default_provider.as_deref());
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

/// A bad entry does not hide the rest of the fleet.
fn providers<'de, D: Deserializer<'de>>(from: D) -> Result<Vec<ConfiguredProvider>, D::Error> {
    let rows = foreign::values(from)?.into_iter();
    Ok(rows
        .filter_map(|row| serde_json::from_value(row).ok())
        .collect())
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
                 "reasoning_level":"high", "reasoning_effort":"medium", "extra":true, "responses_path":"/own",
                 "models":["simple", {"name":"full", "api_style":"responses", "context":10,
                     "input_limit":6,"output_limit":4,"extra":{"nested":true}}]},
                {"id":"second", "api_key":null, "api_key_command":"test", "models":[]},
                {"id":"third"}
            ]
        });
        let typed = serde_json::from_value::<ProviderConfig>(expected.clone()).unwrap();
        assert_eq!(ProviderConfig::read(&expected), typed);
        assert_eq!(
            typed.default_models.default_model.as_deref(),
            Some("test/simple")
        );
        assert_eq!(typed.default_models.fallback_provider, None);
        assert_eq!(
            typed.providers[0].options.responses_path.as_deref(),
            Some("/own")
        );

        let mut mixed = expected;
        mixed["fallback_provider"] = json!(5);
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
