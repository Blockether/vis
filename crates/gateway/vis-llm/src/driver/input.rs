//! The JSON that the driver reads: the options of the `router:` block, the features of a turn and
//! the refusal of a provider.
use serde::{Deserialize, Deserializer};
use serde_json::Value;
use std::{borrow::Cow, collections::BTreeMap};
use vis_contract::{
    foreign::{self, count, fields, flag, number, object, rows, word, words},
    provider::Pricing,
};
use vis_engine::driver::CallRequest;
use vis_llm_providers::{canonical::Route, catalog::configured_rates, router::Pick};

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

/// The timeouts of a `network:` block. An absent one keeps its value.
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

impl NetworkTimeouts {
    #[must_use]
    pub fn read(network: &Value) -> Self {
        foreign::view(network)
    }
}

/// The whole numbers of a list.
fn counts<'de, D: Deserializer<'de>>(from: D) -> Result<Option<Vec<u64>>, D::Error> {
    let rows = Value::deserialize(from)?;
    let rows = rows.as_array();
    Ok(rows.map(|rows| rows.iter().filter_map(Value::as_u64).collect()))
}

fn millis<'de, D: Deserializer<'de>>(from: D) -> Result<Option<u64>, D::Error> {
    let value = Value::deserialize(from)?;
    let fraction = || value.as_f64().filter(|n| *n >= 0.0).map(|n| n as u64);
    Ok(value.as_u64().or_else(fraction))
}

fn rates<'de, D: Deserializer<'de>>(
    from: D,
) -> Result<BTreeMap<String, Option<Pricing>>, D::Error> {
    let models = fields(from)?.unwrap_or_default().into_iter();
    Ok(models
        .map(|(model, rates)| (model, configured_rates(rates).unwrap_or_default()))
        .collect())
}

/// What a turn asks of its calls.
#[derive(Default, Deserialize)]
#[serde(default)]
pub(super) struct Features<'a> {
    #[serde(borrow, deserialize_with = "rows")]
    model_priority: Vec<Priority<'a>>,
    /// The Vis id of the account that the person chose.
    #[serde(borrow, deserialize_with = "word")]
    pub(super) pin_account: Option<Cow<'a, str>>,
    /// The session names its model. Only an outage gives the turn to another one.
    #[serde(deserialize_with = "flag")]
    pub(super) is_model_chosen: Option<bool>,
    #[serde(deserialize_with = "words")]
    pub(super) prefer_providers: Vec<String>,
    #[serde(deserialize_with = "flag")]
    pub(super) provider_fallback: Option<bool>,
    #[serde(deserialize_with = "flag")]
    pub(super) refusal_fallback: Option<bool>,
    #[serde(deserialize_with = "flag")]
    pub(super) retry: Option<bool>,
    #[serde(borrow, deserialize_with = "word")]
    pub(super) thinking_display: Option<Cow<'a, str>>,
    #[serde(deserialize_with = "flag")]
    pub(super) vision_fallback_describe: Option<bool>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Priority<'a> {
    #[serde(borrow, deserialize_with = "word")]
    provider: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "word")]
    account: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "word")]
    model: Option<Cow<'a, str>>,
}

impl<'a> Features<'a> {
    pub(super) fn of(call: &'a CallRequest) -> Self {
        call.turn_features
            .as_ref()
            .map(foreign::view)
            .unwrap_or_default()
    }

    /// The model that the session names. A disabled fallback has no other model to refuse.
    pub(super) fn chosen<'c>(&self, call: &'c CallRequest) -> Option<&'c Route> {
        let is_chosen = self.is_model_chosen == Some(true)
            && self.model_priority.is_empty()
            && self.provider_fallback != Some(false);
        call.route.as_ref().filter(|_| is_chosen)
    }

    /// The routes of a managed turn, the first one first.
    pub(super) fn priority(&self) -> Vec<Pick> {
        let rows = self.model_priority.iter();
        rows.filter_map(|row| {
            Some(Pick {
                provider: row.provider.as_deref()?.into(),
                account: row.account.as_deref().map(Into::into),
                model: row.model.as_deref()?.into(),
            })
        })
        .collect()
    }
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
