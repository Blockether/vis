//! The model providers of the config: `providers`, their models and the default models.
//!
//! An option, a tag, a timeout or a rate of another type counts as absent, so one odd key does
//! not hide a provider.

use crate::{
    config::NetworkTimeout,
    foreign::{count, fields, flag, number, object, rows, string, trimmed},
    provider::{Pricing, PricingTier},
};
use serde::{Deserialize, Deserializer, de::Error};
use serde_json::{Map, Value};
use std::fmt;

/// One entry of `providers`. A key, a header or a command can be in it. So it has no `Serialize`,
/// and its `Debug` shows only the names.
#[derive(Clone, Default, Deserialize, PartialEq)]
pub struct ConfiguredProvider {
    pub id: String,
    pub base_url: Option<String>,
    pub api_style: Option<String>,
    pub compatibility: Option<String>,
    pub api_key: Option<String>,
    /// The program that prints the key, and its arguments.
    #[serde(default, deserialize_with = "command")]
    pub api_key_command: Option<Vec<String>>,
    #[serde(default, deserialize_with = "models")]
    pub models: Vec<ConfiguredModel>,
    pub reasoning_level: Option<String>,
    pub reasoning_effort: Option<String>,
    #[serde(flatten)]
    pub options: ProviderOptions,
}

impl fmt::Debug for ConfiguredProvider {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.debug_struct("ConfiguredProvider")
            .field("id", &self.id)
            .field("models", &self.models)
            .finish_non_exhaustive()
    }
}

/// The settings that only some providers have.
#[derive(Clone, Default, Deserialize, PartialEq)]
#[serde(default)]
pub struct ProviderOptions {
    #[serde(deserialize_with = "string")]
    pub responses_path: Option<String>,
    #[serde(deserialize_with = "map")]
    pub extra_body: Map<String, Value>,
    #[serde(rename = "llm_headers", deserialize_with = "map")]
    pub headers: Map<String, Value>,
    #[serde(deserialize_with = "object")]
    pub network: NetworkTimeouts,
    #[serde(deserialize_with = "trimmed")]
    pub cloud_project: Option<String>,
    #[serde(deserialize_with = "string")]
    pub access_key_id: Option<String>,
    #[serde(deserialize_with = "string")]
    pub access_key_secret: Option<String>,
}

impl fmt::Debug for ProviderOptions {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.debug_struct("ProviderOptions").finish_non_exhaustive()
    }
}

/// A model of a provider. The config can also give only its name.
#[derive(Clone, Debug, Default, Deserialize, PartialEq)]
pub struct ConfiguredModel {
    pub name: String,
    pub api_style: Option<String>,
    pub context: Option<u64>,
    pub input_limit: Option<u64>,
    pub output_limit: Option<u64>,
    #[serde(flatten)]
    pub options: ModelOptions,
}

/// What a person wrote about a model.
#[derive(Clone, Debug, Default, Deserialize, PartialEq)]
#[serde(default)]
pub struct ModelOptions {
    #[serde(deserialize_with = "string")]
    pub label: Option<String>,
    #[serde(deserialize_with = "string")]
    pub tokenizer: Option<String>,
    #[serde(deserialize_with = "flag")]
    pub is_reasoning_supported: Option<bool>,
    #[serde(deserialize_with = "flag")]
    pub is_tools_supported: Option<bool>,
    #[serde(deserialize_with = "flag")]
    pub is_parallel_tool_calls_supported: Option<bool>,
    #[serde(deserialize_with = "flag")]
    pub is_vision_supported: Option<bool>,
    #[serde(deserialize_with = "configured_rates")]
    pub pricing: Option<Pricing>,
}

/// A text is the name of one program. It is never the source of a shell.
fn command<'de, D: Deserializer<'de>>(from: D) -> Result<Option<Vec<String>>, D::Error> {
    #[derive(Deserialize)]
    #[serde(untagged)]
    enum Command {
        Program(String),
        Words(Vec<String>),
    }
    let command = Option::deserialize(from)?;
    Ok(command.map(|command| match command {
        Command::Program(name) => vec![name],
        Command::Words(words) => words,
    }))
}

fn models<'de, D: Deserializer<'de>>(from: D) -> Result<Vec<ConfiguredModel>, D::Error> {
    let rows = Vec::<Value>::deserialize(from)?.into_iter();
    rows.map(|row| {
        let Value::String(name) = row else {
            return ConfiguredModel::deserialize(row).map_err(Error::custom);
        };
        Ok(ConfiguredModel {
            name,
            ..ConfiguredModel::default()
        })
    })
    .collect()
}

fn map<'de, D: Deserializer<'de>>(from: D) -> Result<Map<String, Value>, D::Error> {
    fields(from).map(Option::unwrap_or_default)
}

/// The models that Vis takes when nobody names one: the default, and the one after an outage.
#[derive(Clone, Debug, Default, PartialEq, Eq, Deserialize)]
#[serde(default)]
pub struct DefaultModels {
    #[serde(deserialize_with = "string")]
    pub default_provider: Option<String>,
    /// The name of a model, or `provider/model`.
    #[serde(deserialize_with = "string")]
    pub default_model: Option<String>,
    #[serde(deserialize_with = "string")]
    pub fallback_provider: Option<String>,
    /// The name of a model, or `provider/model`.
    #[serde(deserialize_with = "string")]
    pub fallback_model: Option<String>,
}

/// The timeouts of a `network` map. An absent one keeps its value.
#[derive(Clone, Debug, Default, PartialEq, Eq, Deserialize)]
#[serde(default)]
pub struct NetworkTimeouts {
    #[serde(deserialize_with = "millis")]
    pub timeout_ms: Option<u64>,
    #[serde(deserialize_with = "millis")]
    pub ttft_timeout_ms: Option<u64>,
    #[serde(deserialize_with = "millis")]
    pub first_byte_timeout_ms: Option<u64>,
    #[serde(deserialize_with = "millis")]
    pub idle_timeout_ms: Option<u64>,
    #[serde(deserialize_with = "millis")]
    pub semantic_timeout_ms: Option<u64>,
}

impl From<NetworkTimeout> for NetworkTimeouts {
    fn from(row: NetworkTimeout) -> Self {
        Self {
            timeout_ms: row.timeout_ms.and_then(whole),
            ttft_timeout_ms: row.ttft_timeout_ms.and_then(whole),
            first_byte_timeout_ms: row.first_byte_timeout_ms.and_then(whole),
            idle_timeout_ms: row.idle_timeout_ms.and_then(whole),
            semantic_timeout_ms: row.semantic_timeout_ms.and_then(whole),
        }
    }
}

#[expect(
    clippy::as_conversions,
    clippy::cast_possible_truncation,
    clippy::cast_sign_loss,
    reason = "the number is not negative, and a timeout drops the part of a millisecond"
)]
fn whole(millis: f64) -> Option<u64> {
    (millis >= 0.0).then_some(millis as u64)
}

fn millis<'de, D: Deserializer<'de>>(from: D) -> Result<Option<u64>, D::Error> {
    let value = Value::deserialize(from)?;
    Ok(value.as_u64().or_else(|| value.as_f64().and_then(whole)))
}

/// The rates that a person wrote for a model, or one tier of them.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Rates {
    #[serde(deserialize_with = "rate")]
    input: Option<f64>,
    #[serde(deserialize_with = "rate")]
    output: Option<f64>,
    #[serde(deserialize_with = "rate")]
    cache_read: Option<f64>,
    #[serde(deserialize_with = "rate")]
    cache_write: Option<f64>,
    #[serde(deserialize_with = "rate")]
    cache_write_5m: Option<f64>,
    #[serde(deserialize_with = "rate")]
    cache_write_1h: Option<f64>,
    #[serde(deserialize_with = "rows")]
    tiers: Vec<Self>,
    #[serde(deserialize_with = "count")]
    above_tokens: Option<u64>,
}

fn rate<'de, D: Deserializer<'de>>(from: D) -> Result<Option<f64>, D::Error> {
    Ok(number(from)?.filter(|n| *n >= 0.0))
}

/// The rates in a configuration. `None` without an input and an output rate.
///
/// # Errors
/// The input is not JSON.
pub fn configured_rates<'de, D>(from: D) -> Result<Option<Pricing>, D::Error>
where
    D: Deserializer<'de>,
{
    object(from).map(Rates::pricing)
}

impl Rates {
    fn pricing(self) -> Option<Pricing> {
        let rates = self;
        let tiers = rates.tiers.into_iter().filter_map(|tier| {
            Some(PricingTier {
                input: tier.input,
                output: tier.output,
                cache_read: tier.cache_read,
                cache_write: tier.cache_write,
                cache_write_5m: tier.cache_write_5m,
                cache_write_1h: tier.cache_write_1h,
                above_tokens: tier.above_tokens?,
            })
        });
        let tiers: Vec<_> = tiers.collect();
        Some(Pricing {
            cache_read: rates.cache_read,
            cache_write: rates.cache_write,
            cache_write_5m: rates.cache_write_5m,
            cache_write_1h: rates.cache_write_1h,
            tiers: (!tiers.is_empty()).then_some(tiers),
            ..Pricing::new(rates.input?, rates.output?)
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::foreign;
    use serde_json::json;

    #[test]
    fn a_provider_keeps_its_options_and_ignores_a_wrong_one() {
        let provider = ConfiguredProvider::deserialize(json!({
            "id": "example", "base_url": null,
            "llm_headers": {"X-Test": "value"}, "extra_body": {"weight": 0.5, "seed": 7},
            "network": {"timeout_ms": 1500.5, "idle_timeout_ms": true},
            "responses_path": 5, "cloud_project": " mine ", "unknown": {"nested": [1.25]},
            "models": ["simple", {
                "name": "full", "context": 10, "is_tools_supported": true, "label": 1,
                "is_vision_supported": "yes", "pricing": {"input": 0.25, "output": 1}, "weight": 2.5
            }]
        }))
        .unwrap();
        let options = ProviderOptions {
            headers: Map::from_iter([("X-Test".into(), json!("value"))]),
            extra_body: Map::from_iter([("weight".into(), json!(0.5)), ("seed".into(), json!(7))]),
            network: NetworkTimeouts {
                timeout_ms: Some(1500),
                ..NetworkTimeouts::default()
            },
            cloud_project: Some("mine".into()),
            ..ProviderOptions::default()
        };
        let full = ConfiguredModel {
            name: "full".into(),
            context: Some(10),
            options: ModelOptions {
                is_tools_supported: Some(true),
                pricing: Some(Pricing::new(0.25, 1.0)),
                ..ModelOptions::default()
            },
            ..ConfiguredModel::default()
        };
        let simple = ConfiguredModel {
            name: "simple".into(),
            ..ConfiguredModel::default()
        };
        let expected = ConfiguredProvider {
            id: "example".into(),
            models: vec![simple, full],
            options,
            ..ConfiguredProvider::default()
        };
        assert_eq!(provider, expected);
    }

    #[test]
    fn a_wrong_main_key_refuses_the_provider() {
        for bad in [
            json!({"models": []}),
            json!({"id": "bad", "base_url": 5}),
            json!({"id": "bad", "api_key_command": [1]}),
            json!({"id": "bad", "models": null}),
            json!({"id": "bad", "models": [{"name": "bad", "context": -1}]}),
        ] {
            assert!(ConfiguredProvider::deserialize(bad).is_err());
        }
    }

    #[test]
    fn credential_command_scalar_is_not_shell_source() {
        let command = |value| {
            let entry = json!({"id": "test", "api_key_command": value});
            ConfiguredProvider::deserialize(entry)
                .unwrap()
                .api_key_command
        };
        let program = "name with spaces; other-name";
        assert_eq!(command(json!(program)), Some(vec![program.into()]));
        assert_eq!(
            command(json!(["name", "word"])),
            Some(vec!["name".into(), "word".into()])
        );
        assert_eq!(command(Value::Null), None);
    }

    #[test]
    fn debug_shows_no_key_header_or_command() {
        let provider = ConfiguredProvider::deserialize(json!({
            "id": "example", "base_url": "https://hidden", "api_key": "hidden",
            "api_key_command": ["hidden"], "llm_headers": {"hidden": "hidden"},
            "extra_body": {"hidden": 1}, "access_key_id": "hidden", "access_key_secret": "hidden",
            "models": ["simple"]
        }))
        .unwrap();
        let text = format!("{provider:?} {:?}", provider.options);
        assert!(
            text.contains("example") && text.contains("simple"),
            "{text}"
        );
        assert!(!text.contains("hidden"), "{text}");
    }

    #[test]
    fn a_timeout_is_whole_milliseconds() {
        let timeouts: NetworkTimeouts = foreign::view(json!({
            "timeout_ms": 1500.9, "ttft_timeout_ms": 0, "idle_timeout_ms": -1,
            "semantic_timeout_ms": "9", "other": true
        }));
        let expected = NetworkTimeouts {
            timeout_ms: Some(1500),
            ttft_timeout_ms: Some(0),
            ..NetworkTimeouts::default()
        };
        assert_eq!(timeouts, expected);
    }

    #[test]
    fn rates_need_an_input_and_an_output() {
        let read = |rates| configured_rates(rates).unwrap();
        assert_eq!(read(json!({"input": 1})), None);
        assert_eq!(read(json!({"input": 1, "output": -2})), None);
        assert_eq!(read(json!("free")), None);
        let rates = read(json!({
            "input": 1, "output": 2.5, "cache_read": "none",
            "tiers": [{"input": 3, "above_tokens": 200_000}, {"input": 4}]
        }))
        .unwrap();
        assert_eq!((rates.input, rates.output), (1.0, 2.5));
        assert_eq!(rates.cache_read, None);
        let tiers = rates.tiers.unwrap();
        assert_eq!(tiers.len(), 1);
        assert_eq!(
            (tiers[0].input, tiers[0].above_tokens),
            (Some(3.0), 200_000)
        );
    }
}
