//! The `router:` block of the configuration.
use serde::{Deserialize, Deserializer};
use serde_json::Value;
use std::collections::BTreeMap;
use vis_contract::{
    config::{NetworkTimeouts, configured_rates},
    foreign::{count, fields, flag, number, object},
    provider::Pricing,
};

/// The options of `router:`. The schema reports a wrong value, and here it counts as absent.
#[derive(Debug, Default, Deserialize)]
#[serde(default)]
pub struct RouterOptions {
    #[serde(deserialize_with = "object")]
    pub network: NetworkTimeouts,
    #[serde(deserialize_with = "object")]
    pub rate_limit: RateLimit,
    #[serde(deserialize_with = "object")]
    pub tokens: Tokens,
    #[serde(deserialize_with = "object")]
    pub budget: Budget,
    #[serde(deserialize_with = "counts")]
    pub transient_status_codes: Option<Vec<u64>>,
    /// This key and the four after it are the circuit breaker.
    #[serde(deserialize_with = "count")]
    pub failure_threshold: Option<u64>,
    #[serde(deserialize_with = "count")]
    pub recovery_ms: Option<u64>,
    #[serde(deserialize_with = "count")]
    pub cooldown_ms: Option<u64>,
    #[serde(deserialize_with = "count")]
    pub window_ms: Option<u64>,
    #[serde(deserialize_with = "count")]
    pub max_wait_ms: Option<u64>,
}

#[derive(Debug, Default, Deserialize)]
#[serde(default)]
pub struct RateLimit {
    /// An empty list asks for no second attempt.
    #[serde(deserialize_with = "counts")]
    pub same_provider_delays_ms: Option<Vec<u64>>,
    #[serde(deserialize_with = "count")]
    pub fallback_after_ms: Option<u64>,
    #[serde(deserialize_with = "flag")]
    pub is_respect_retry_after: Option<bool>,
    #[serde(deserialize_with = "flag")]
    pub is_fallback_provider: Option<bool>,
}

#[derive(Debug, Default, Deserialize)]
#[serde(default)]
pub struct Tokens {
    /// `None` for rates without a price.
    #[serde(deserialize_with = "rates")]
    pub pricing: BTreeMap<String, Option<Pricing>>,
}

#[derive(Debug, Default, Deserialize)]
#[serde(default)]
pub struct Budget {
    #[serde(deserialize_with = "count")]
    pub max_tokens: Option<u64>,
    #[serde(deserialize_with = "number")]
    pub max_cost: Option<f64>,
}

/// The whole numbers of a list.
fn counts<'de, D: Deserializer<'de>>(from: D) -> Result<Option<Vec<u64>>, D::Error> {
    let rows = Value::deserialize(from)?;
    let rows = rows.as_array();
    Ok(rows.map(|rows| rows.iter().filter_map(Value::as_u64).collect()))
}

fn rates<'de, D: Deserializer<'de>>(
    from: D,
) -> Result<BTreeMap<String, Option<Pricing>>, D::Error> {
    let models = fields(from)?.unwrap_or_default().into_iter();
    Ok(models
        .map(|(model, rates)| (model, configured_rates(rates).unwrap_or_default()))
        .collect())
}
