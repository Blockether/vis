//! JSON transport shared by the typed gateway services.

use super::HostService;
use crate::{CallContext, Error, Result};
use serde::{Deserialize, Serialize, de::DeserializeOwned};
use serde_json::Value;
use std::borrow::Cow;
use vis_contract::{foreign, routes::Method};

/// The payload of the host service `gateway-request`.
#[derive(Serialize)]
struct GatewayRequest<'a, B> {
    method: &'static str,
    route: &'a str,
    #[serde(skip_serializing_if = "Option::is_none")]
    query: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    body: Option<B>,
}

pub(super) async fn get<T: DeserializeOwned>(
    cx: &CallContext,
    route: &str,
    query: Option<&str>,
) -> Result<T> {
    let request = GatewayRequest {
        method: Method::Get.as_str(),
        route,
        query,
        body: None::<()>,
    };
    let reply: GatewayReply = cx.host_call(HostService::GatewayRequest, request).await?;
    reply.read()
}

pub(super) async fn post<T: DeserializeOwned>(
    cx: &CallContext,
    route: &str,
    body: Option<impl Serialize>,
) -> Result<T> {
    let request = GatewayRequest {
        method: Method::Post.as_str(),
        route,
        query: None,
        body,
    };
    let reply: GatewayReply = cx.host_call(HostService::GatewayRequest, request).await?;
    reply.read()
}

#[derive(Deserialize)]
struct GatewayReply {
    status: u16,
    #[serde(default)]
    content: String,
}

/// A refusal that is under the key `error`.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Refused<'a> {
    #[serde(borrow, deserialize_with = "foreign::present")]
    error: Option<Refusal<'a>>,
}

/// What a refusal of the gateway or of a provider says.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Refusal<'a> {
    #[serde(borrow, deserialize_with = "foreign::word")]
    code: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "foreign::word")]
    reason: Option<Cow<'a, str>>,
    #[serde(borrow, rename = "type", deserialize_with = "foreign::word")]
    kind: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "foreign::word")]
    message: Option<Cow<'a, str>>,
}

#[cfg(test)]
#[test]
fn decision_refusal_keeps_the_gateway_reason() {
    let reply = GatewayReply {
        status: 409,
        content: crate::base64::encode(br#"{"error":{"type":"error","reason":"model-not-installed","message":"Install the projector."}}"#),
    };
    assert!(
        matches!(reply.read::<Value>(), Err(Error::Handler(fault)) if fault.code == "model-not-installed")
    );
}

impl GatewayReply {
    /// An empty answer is null.
    fn read<T: DeserializeOwned>(self) -> Result<T> {
        let bytes = crate::base64::decode(&self.content).ok_or(Error::InvalidResult)?;
        let json = if bytes.is_empty() { b"null" } else { &*bytes };
        let status = self.status;
        if (200..300).contains(&status) {
            return serde_json::from_slice(json).map_err(|_| Error::InvalidResult);
        }
        let body: Value = serde_json::from_slice(json).map_err(|_| Error::InvalidResult)?;
        let refused: Refused<'_> = foreign::view(&body);
        let refusal = refused.error.unwrap_or_else(|| foreign::view(&body));
        let code = refusal.code.or(refusal.reason).or(refusal.kind);
        let code = code.map_or_else(|| format!("http-{status}"), Cow::into_owned);
        let message = refusal.message.map_or_else(
            || format!("The gateway answered {status}."),
            Cow::into_owned,
        );
        Err(Error::fault(code, message, Some(body)))
    }
}
