//! JSON transport shared by the typed gateway services.

use crate::{CallContext, Error, Result};
use serde::{Deserialize, Serialize};
use serde_json::Value;
use std::borrow::Cow;
use vis_contract::foreign;

/// The payload of the host service `gateway-request`.
#[derive(Serialize)]
struct GatewayRequest<'a> {
    method: &'a str,
    route: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    query: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    body: Option<Value>,
}

pub(super) async fn request(
    cx: &CallContext,
    method: &str,
    route: String,
    query: Option<String>,
    body: Option<Value>,
) -> Result<Value> {
    let request = GatewayRequest {
        method,
        route,
        query,
        body,
    };
    let reply: GatewayReply = cx.host_call("gateway-request", request).await?;
    reply.json()
}

#[derive(Deserialize)]
struct GatewayReply {
    status: u16,
    #[serde(default)]
    content: String,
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
        matches!(reply.json(), Err(Error::Handler(fault)) if fault.code == "model-not-installed")
    );
}

impl GatewayReply {
    fn json(self) -> Result<Value> {
        let bytes = crate::base64::decode(&self.content).ok_or(Error::InvalidResult)?;
        let body: Value = if bytes.is_empty() {
            Value::Null
        } else {
            serde_json::from_slice(&bytes).map_err(|_| Error::InvalidResult)?
        };
        if (200..300).contains(&self.status) {
            return Ok(body);
        }
        let status = self.status;
        let refusal: Refusal<'_> = foreign::view(body.get("error").unwrap_or(&body));
        let code = refusal.code.or(refusal.reason).or(refusal.kind);
        let code = code.map_or_else(|| format!("http-{status}"), Cow::into_owned);
        let message = refusal.message.map_or_else(
            || format!("The gateway answered {status}."),
            Cow::into_owned,
        );
        Err(Error::fault(code, message, Some(body)))
    }
}
