//! The push relay of the Companion, separate from the API of the gateway. The gateway writes a
//! [`Push`] and the relay reads it.

use crate::foreign;
use serde::{Deserialize, Serialize};
use serde_json::{Map, Value};
use std::borrow::Cow;

pub const GRANTS: &str = "/v1/grants";
pub const PUSH: &str = "/v1/push";

/// The body of a push. The relay reads any body, so a field of another type counts as absent.
#[derive(Clone, Debug, Default, PartialEq, Serialize, Deserialize)]
#[serde(default, bound(deserialize = "Data: Deserialize<'de> + Default"))]
pub struct Push<'a, Data = Map<String, Value>> {
    #[serde(borrow, deserialize_with = "foreign::text")]
    pub title: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "foreign::text")]
    pub body: Cow<'a, str>,
    /// What the app gets beside the texts.
    #[serde(deserialize_with = "foreign::object")]
    pub data: Data,
    /// The app may change the notification before the phone shows it.
    #[serde(deserialize_with = "is_true")]
    pub is_mutable: bool,
    /// The number on the icon of the app.
    #[serde(
        deserialize_with = "foreign::integer",
        skip_serializing_if = "Option::is_none"
    )]
    pub badge: Option<i64>,
    /// The phone groups the notifications of one thread.
    #[serde(
        borrow,
        deserialize_with = "foreign::word",
        skip_serializing_if = "Option::is_none"
    )]
    pub thread_id: Option<Cow<'a, str>>,
    /// A later notification replaces the earlier one with the same id.
    #[serde(
        borrow,
        deserialize_with = "foreign::word",
        skip_serializing_if = "Option::is_none"
    )]
    pub collapse_id: Option<Cow<'a, str>>,
}

fn is_true<'de, D: serde::Deserializer<'de>>(from: D) -> Result<bool, D::Error> {
    foreign::flag(from).map(Option::unwrap_or_default)
}
