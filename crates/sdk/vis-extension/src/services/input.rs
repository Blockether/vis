use std::fmt;

use serde::{Deserialize, Serialize};
use serde_json::{Map, Value};

use super::HostService;
use crate::{CallContext, Error, Result};

#[derive(Debug, Serialize, Default)]
pub struct Ask<'a> {
    pub prompt: &'a str,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub title: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub is_masked: Option<bool>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub is_confirmation: Option<bool>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub timeout_ms: Option<u64>,
}

#[derive(Debug, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum AskStatus {
    Answered,
    Cancelled,
}

#[derive(Debug, Deserialize)]
#[serde(untagged)]
pub enum AskValue {
    Text(SecretText),
    Confirmation(bool),
}

#[derive(Debug, Deserialize)]
pub struct AskAnswer {
    pub status: AskStatus,
    pub value: Option<AskValue>,
}

/// Redacted when formatted, and deliberately not serializable. Only expose the
/// text to the operation that needs it, not to logs, tool results, or errors.
#[derive(Deserialize)]
#[serde(transparent)]
pub struct SecretText(String);

impl SecretText {
    pub fn expose_secret(&self) -> &str {
        &self.0
    }
}

impl fmt::Debug for SecretText {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.write_str("SecretText([redacted])")
    }
}

#[derive(Deserialize)]
#[serde(transparent)]
pub struct SecretHandle(String);

impl SecretHandle {
    pub fn parse(text: &str) -> Result<Self> {
        text.strip_prefix("vis-secret:")
            .filter(|tail| !tail.is_empty())
            .map(|_| Self(text.to_owned()))
            .ok_or(Error::BadArguments)
    }
}

impl fmt::Debug for SecretHandle {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.write_str("SecretHandle([redacted])")
    }
}

#[derive(Debug, Default, Serialize)]
pub struct Form<'a> {
    pub title: &'a str,
    pub nodes: &'a [Map<String, Value>],
    #[serde(skip_serializing_if = "Option::is_none")]
    pub description: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub submit_label: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub cancel_label: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub is_cancellable: Option<bool>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub timeout_ms: Option<u64>,
}

#[derive(Deserialize)]
#[non_exhaustive]
pub struct FormAnswer {
    pub is_submitted: bool,
    pub reason: String,
    pub request_id: String,
    #[serde(default)]
    pub values: Map<String, Value>,
}

impl FormAnswer {
    pub fn secret(&self, field: &str) -> Result<Option<SecretHandle>> {
        self.values
            .get(field)
            .and_then(Value::as_str)
            .map(SecretHandle::parse)
            .transpose()
    }
}

impl fmt::Debug for FormAnswer {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.debug_struct("FormAnswer")
            .field("is_submitted", &self.is_submitted)
            .finish_non_exhaustive()
    }
}

#[derive(Debug, Deserialize)]
pub struct Input {
    id: String,
}

#[derive(Serialize)]
#[serde(rename_all = "snake_case", tag = "op")]
enum InputRequest<'a> {
    Open { request: Form<'a> },
    Poll { id: &'a str, wait_ms: u16 },
    Cancel { id: &'a str },
}

#[derive(Deserialize)]
struct Cancelled {
    is_cancelled: bool,
}

impl CallContext {
    pub async fn ask(&self, request: Ask<'_>) -> Result<AskAnswer> {
        self.host_call(HostService::Ask, request).await
    }

    pub async fn ask_form(&self, request: Form<'_>) -> Result<FormAnswer> {
        self.host_call(HostService::AskForm, request).await
    }

    pub async fn input_open(&self, request: Form<'_>) -> Result<Input> {
        self.host_call(HostService::InputCancel, InputRequest::Open { request })
            .await
    }

    /// Wait up to `timeout` for the answer. The wire carries at most 65.535 seconds.
    pub async fn input_poll(
        &self,
        input: &Input,
        timeout: std::time::Duration,
    ) -> Result<Option<FormAnswer>> {
        self.host_call(
            HostService::InputCancel,
            InputRequest::Poll {
                id: &input.id,
                wait_ms: u16::try_from(timeout.as_millis()).unwrap_or(u16::MAX),
            },
        )
        .await
    }

    pub async fn input_cancel(&self, input: Input) -> Result<bool> {
        let answer: Cancelled = self
            .host_call(
                HostService::InputCancel,
                InputRequest::Cancel { id: &input.id },
            )
            .await?;
        Ok(answer.is_cancelled)
    }

    pub async fn secret_reveal(&self, secret: &SecretHandle) -> Result<Option<SecretText>> {
        self.host_call(HostService::SecretReveal, &secret.0).await
    }

    pub async fn secret_forget(&self, secret: SecretHandle) -> Result<bool> {
        self.host_call(HostService::SecretForget, secret.0).await
    }
}
