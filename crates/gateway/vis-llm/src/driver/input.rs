//! The refusal of a provider, as the driver reads it.
use serde::Deserialize;
use std::borrow::Cow;
use vis_contract::foreign::{object, word};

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
