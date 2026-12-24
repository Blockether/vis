//! What a gateway route sends with a provider operation. A key or a code can be in it, so these
//! types have no `Debug`.
use super::{ApiError, sdk_error};
use serde::{Deserialize, Deserializer};
use serde_json::Value;
use vis_contract::foreign::{flag, text, trimmed, values, word};

#[derive(Default, Deserialize)]
#[serde(default)]
pub(super) struct Target {
    /// The account in the path. An empty id names no account of the provider.
    #[serde(deserialize_with = "named")]
    pub(super) account: Option<String>,
    /// Also the models that the pickers do not show.
    #[serde(deserialize_with = "flag")]
    pub(super) show_all: Option<bool>,
}

fn named<'de, D: Deserializer<'de>>(from: D) -> Result<Option<String>, D::Error> {
    Ok(Some(text(from)?.into_owned()))
}

/// One step of a sign-in that runs.
#[derive(Default, Deserialize)]
#[serde(default)]
pub(super) struct Step {
    #[serde(deserialize_with = "trimmed")]
    pub(super) flow_id: Option<String>,
    /// The key, the code or the browser URL that the person gives.
    #[serde(deserialize_with = "trimmed")]
    pub(super) input: Option<String>,
    #[serde(deserialize_with = "confirm")]
    pub(super) confirm: Option<Confirm>,
}

/// Whether a sign-in is the account that has its workspace already.
#[derive(Clone, Copy)]
pub(super) enum Confirm {
    Same,
    New,
}

fn confirm<'de, D: Deserializer<'de>>(from: D) -> Result<Option<Confirm>, D::Error> {
    Ok(match word(from)?.as_deref() {
        Some("same") => Some(Confirm::Same),
        Some("new") => Some(Confirm::New),
        _ => None,
    })
}

/// What a sign-in or a sign-out is for.
#[derive(Default, Deserialize)]
#[serde(default)]
pub(super) struct Purpose {
    purpose: Option<Value>,
}

impl Purpose {
    /// Whether it is the Alibaba Cloud console sign-in.
    pub(super) fn is_console(&self) -> Result<bool, ApiError> {
        match &self.purpose {
            None => Ok(false),
            Some(purpose) if purpose == "console" => Ok(true),
            Some(_) => Err(sdk_error("invalid-input", "purpose must be \"console\".")),
        }
    }
}

#[derive(Default, Deserialize)]
#[serde(default)]
pub(super) struct NewProvider {
    #[serde(deserialize_with = "trimmed")]
    pub(super) id: Option<String>,
    #[serde(deserialize_with = "trimmed")]
    pub(super) base_url: Option<String>,
    #[serde(deserialize_with = "trimmed")]
    pub(super) api_style: Option<String>,
    #[serde(deserialize_with = "values")]
    models: Vec<Value>,
}

impl NewProvider {
    /// The model names. `None` when one of them is not a name.
    pub(super) fn models(&self) -> Option<Vec<&str>> {
        let models = self.models.iter().map(|model| {
            let name = model.as_str()?.trim();
            (!name.is_empty() && !name.contains(char::is_whitespace)).then_some(name)
        });
        models.collect::<Option<Vec<_>>>().filter(|m| !m.is_empty())
    }
}

#[derive(Default, Deserialize)]
#[serde(default)]
pub(super) struct NewAccount {
    #[serde(deserialize_with = "trimmed")]
    pub(super) label: Option<String>,
}

/// A change of the thinking of one provider.
#[derive(Default, Deserialize)]
#[serde(default)]
pub(super) struct ThinkingEdit {
    #[serde(deserialize_with = "trimmed")]
    pub(super) role: Option<String>,
    #[serde(deserialize_with = "trimmed")]
    pub(super) provider: Option<String>,
    #[serde(deserialize_with = "trimmed")]
    pub(super) setting: Option<String>,
    #[serde(deserialize_with = "trimmed")]
    pub(super) value: Option<String>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
pub(super) struct ResetAsk {
    #[serde(deserialize_with = "trimmed")]
    pub(super) account_id: Option<String>,
    #[serde(deserialize_with = "trimmed")]
    pub(super) idempotency_key: Option<String>,
}
