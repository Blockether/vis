//! The JSON that the driver reads: the options of the `router:` block and the refusal of a provider.
use serde::{Deserialize, Deserializer};
use serde_json::Value;
use std::{borrow::Cow, collections::BTreeMap};
use vis_contract::{
    config::configured_rates,
    foreign::{count, fields, flag, number, object, word},
    provider::Pricing,
};

/// `router.rate_limit`.
#[derive(Default, Deserialize)]
#[serde(default)]
pub(super) struct RateLimit {
    #[serde(deserialize_with = "counts")]
    pub(super) same_provider_delays_ms: Option<Vec<u64>>,
    #[serde(deserialize_with = "count")]
    pub(super) fallback_after_ms: Option<u64>,
    #[serde(deserialize_with = "flag")]
    pub(super) is_respect_retry_after: Option<bool>,
    #[serde(deserialize_with = "flag")]
    pub(super) is_fallback_provider: Option<bool>,
}

/// The other keys of `router:`.
#[derive(Default, Deserialize)]
#[serde(default)]
pub(super) struct Router {
    #[serde(deserialize_with = "counts")]
    pub(super) transient_status_codes: Option<Vec<u64>>,
    #[serde(deserialize_with = "object")]
    pub(super) tokens: Tokens,
    #[serde(deserialize_with = "object")]
    pub(super) budget: Budget,
}

#[derive(Default, Deserialize)]
#[serde(default)]
pub(super) struct Tokens {
    #[serde(deserialize_with = "rates")]
    pub(super) pricing: BTreeMap<String, Option<Pricing>>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
pub(super) struct Budget {
    #[serde(deserialize_with = "count")]
    pub(super) max_tokens: Option<u64>,
    #[serde(deserialize_with = "number")]
    pub(super) max_cost: Option<f64>,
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

/// The body of an answer that refuses a request.
#[derive(Default, Deserialize)]
#[serde(default)]
pub(super) struct Refusal<'a> {
    #[serde(borrow, deserialize_with = "object")]
    pub(super) error: Fault<'a>,
    #[serde(borrow, deserialize_with = "word")]
    pub(super) message: Option<Cow<'a, str>>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
pub(super) struct Fault<'a> {
    #[serde(borrow, deserialize_with = "word")]
    pub(super) message: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "word")]
    pub(super) code: Option<Cow<'a, str>>,
    #[serde(borrow, rename = "type", deserialize_with = "word")]
    pub(super) kind: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "object")]
    pub(super) details: Details<'a>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
pub(super) struct Details<'a> {
    #[serde(borrow, deserialize_with = "word")]
    pub(super) error_code: Option<Cow<'a, str>>,
}
