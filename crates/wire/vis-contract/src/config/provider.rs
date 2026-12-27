//! The parts of a model provider in the config that more than one crate reads.
//!
//! The readers are lenient: a value of another type counts as absent, so one odd key does not
//! hide a provider.

use crate::{
    foreign::{count, number, object, rows, word},
    provider::{Pricing, PricingTier},
};
use serde::{Deserialize, Deserializer};
use serde_json::Value;
use std::borrow::Cow;

/// The models that Vis takes when nobody names one: the default, and the one after an outage.
#[derive(Clone, Debug, Default, PartialEq, Eq, Deserialize)]
#[serde(default)]
pub struct Tags {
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

fn string<'de, D: Deserializer<'de>>(from: D) -> Result<Option<String>, D::Error> {
    Ok(word(from)?.map(Cow::into_owned))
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

#[expect(
    clippy::as_conversions,
    clippy::cast_possible_truncation,
    clippy::cast_sign_loss,
    reason = "the number is not negative, and a timeout drops the part of a millisecond"
)]
fn millis<'de, D: Deserializer<'de>>(from: D) -> Result<Option<u64>, D::Error> {
    let value = Value::deserialize(from)?;
    let fraction = || value.as_f64().filter(|n| *n >= 0.0).map(|n| n as u64);
    Ok(value.as_u64().or_else(fraction))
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
