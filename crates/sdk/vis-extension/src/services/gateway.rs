//! JSON transport shared by the typed gateway services.

use crate::{CallContext, Error, Result};
use serde::Deserialize;
use serde_json::{Map, Value, json};

pub(super) async fn request(
    cx: &CallContext,
    method: &str,
    route: String,
    query: Option<String>,
    body: Option<Value>,
) -> Result<Value> {
    let mut request = Map::new();
    request.insert("method".into(), json!(method));
    request.insert("route".into(), json!(route));
    if let Some(query) = query {
        request.insert("query".into(), Value::String(query));
    }
    if let Some(body) = body {
        request.insert("body".into(), body);
    }
    let reply: GatewayReply = cx
        .host_call("gateway-request", Value::Object(request))
        .await?;
    reply.json()
}

#[derive(Deserialize)]
struct GatewayReply {
    status: u16,
    #[serde(default)]
    content: String,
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
        let error = body.get("error").unwrap_or(&body);
        let text = |key: &str| error.get(key).and_then(Value::as_str).map(str::to_owned);
        Err(Error::fault(
            text("code")
                .or_else(|| text("reason"))
                .or_else(|| text("type"))
                .unwrap_or_else(|| format!("http-{}", self.status)),
            text("message").unwrap_or_else(|| format!("The gateway answered {}.", self.status)),
            Some(body),
        ))
    }
}
