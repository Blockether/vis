//! JSON-RPC 2.0 messages shared by MCP transports.

use super::fault;
use crate::ApiError;
use serde::{Deserialize, Deserializer, Serialize, de::IgnoredAny};
use serde_json::{Value, json};
use vis_contract::{
    foreign::{self, filled, given, integer, present, word},
    mcp::McpMethod,
};

/// A message to a server. A notification has no id.
#[derive(Serialize)]
struct Outgoing {
    jsonrpc: &'static str,
    method: McpMethod,
    #[serde(skip_serializing_if = "Value::is_null")]
    params: Value,
    #[serde(skip_serializing_if = "Option::is_none")]
    id: Option<u64>,
}

pub fn request(id: u64, method: McpMethod, params: Value) -> Value {
    outgoing(Some(id), method, params)
}

pub fn notification(method: McpMethod, params: Value) -> Value {
    outgoing(None, method, params)
}

fn outgoing(id: Option<u64>, method: McpMethod, params: Value) -> Value {
    json!(Outgoing {
        jsonrpc: "2.0",
        method,
        params,
        id,
    })
}

/// The answer of Vis to a request of the other side.
#[derive(Clone, Debug, Serialize)]
pub struct Answer<T> {
    jsonrpc: &'static str,
    id: Value,
    #[serde(flatten)]
    end: End<T>,
}

#[derive(Clone, Debug, Serialize)]
#[serde(rename_all = "lowercase")]
enum End<T> {
    Result(T),
    Error(Fault),
}

/// Why Vis refuses a request of the other side.
#[derive(Clone, Debug, Serialize)]
pub struct Fault {
    code: i64,
    message: String,
}

impl Fault {
    pub fn new(code: i64, message: impl Into<String>) -> Self {
        Self {
            code,
            message: message.into(),
        }
    }

    pub fn unknown_method(method: &str) -> Self {
        Self::new(-32601, format!("Method not found: {method}"))
    }
}

impl<T> Answer<T> {
    pub fn new(id: Value, result: Result<T, Fault>) -> Self {
        Self {
            jsonrpc: "2.0",
            id,
            end: result.map_or_else(End::Error, End::Result),
        }
    }
}

/// An object without fields, such as the result of `ping`.
#[expect(
    clippy::empty_structs_with_brackets,
    reason = "a unit struct writes null, not an empty object"
)]
#[derive(Clone, Copy, Debug, Serialize)]
pub struct Empty {}

/// The parameters of a list method. The first page has no cursor.
#[derive(Clone, Debug, Default, Serialize)]
pub struct Page<'a> {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub cursor: Option<&'a str>,
}

/// A message of a server: an answer, a request or a notification. JSON that is not an object is
/// a message without fields.
#[derive(Clone, Debug, Default, Deserialize)]
#[serde(default)]
pub struct Message {
    #[serde(deserialize_with = "filled")]
    jsonrpc: Option<String>,
    #[serde(deserialize_with = "given")]
    id: Option<Value>,
    #[serde(deserialize_with = "given")]
    method: Option<Value>,
    pub params: Value,
    #[serde(deserialize_with = "given")]
    result: Option<Value>,
    #[serde(deserialize_with = "present")]
    error: Option<Refusal>,
}

#[derive(Clone, Debug, Default, Deserialize)]
#[serde(default)]
struct Refusal {
    #[serde(deserialize_with = "integer")]
    code: Option<i64>,
    #[serde(deserialize_with = "maybe_text")]
    message: Option<IgnoredAny>,
}

fn maybe_text<'de, D: Deserializer<'de>>(from: D) -> Result<Option<IgnoredAny>, D::Error> {
    Ok(word(from)?.map(|_| IgnoredAny))
}

impl Message {
    /// `None` when `text` is not JSON.
    pub fn parse(text: &str) -> Option<Self> {
        foreign::read(text).ok()
    }

    /// The number of the request that this message answers.
    pub fn answers(&self) -> Option<u64> {
        self.id.as_ref().filter(|_| self.method.is_none())?.as_u64()
    }

    /// The method and the ID when the server asks for an answer.
    pub fn request(&self) -> Option<(&str, &Value)> {
        let id = self.id.as_ref()?;
        let is_valid = self.jsonrpc.as_deref() == Some("2.0") && (id.is_string() || id.is_number());
        is_valid.then_some((self.method.as_ref()?.as_str()?, id))
    }

    /// The result for the request `id`.
    pub fn result(self, id: u64) -> Result<Value, ApiError> {
        if self.jsonrpc.as_deref() != Some("2.0")
            || self.id.and_then(|given| given.as_u64()) != Some(id)
        {
            return Err(invalid_response());
        }
        match (self.result, self.error) {
            (Some(result), None) => Ok(result),
            (
                None,
                Some(Refusal {
                    code: Some(code),
                    message: Some(_),
                }),
            ) => Err(
                fault(400, "mcp/rpc-error", "MCP server refused the request")
                    .detail(|error| error.rpc_code = Some(code)),
            ),
            _ => Err(invalid_response()),
        }
    }
}

pub fn decode(text: &str, id: u64) -> Result<Value, ApiError> {
    Message::parse(text)
        .ok_or_else(invalid_response)?
        .result(id)
}

/// 400 `mcp/rpc-invalid-response`: the server reply is not a valid JSON-RPC response.
pub fn invalid_response() -> ApiError {
    fault(
        400,
        "mcp/rpc-invalid-response",
        "Invalid MCP JSON-RPC response",
    )
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn checks_id_version_and_exclusive_result() {
        assert_eq!(
            decode(r#"{"jsonrpc":"2.0","id":1,"result":null}"#, 1).unwrap(),
            Value::Null
        );
        for reply in [
            r#"{"jsonrpc":"2.0","id":2,"result":null}"#,
            r#"{"jsonrpc":"2.0","id":1,"result":{},"error":{}}"#,
            r#"{"jsonrpc":"1.0","id":1,"result":{}}"#,
            r#"{"jsonrpc":"2.0","id":1,"error":null}"#,
            r#"{"jsonrpc":"2.0","id":1,"error":{"code":1}}"#,
            r#"{"jsonrpc":"2.0","id":1}"#,
            "[]",
        ] {
            assert!(decode(reply, 1).is_err(), "{reply}");
        }
        let e = decode(
            r#"{"jsonrpc":"2.0","id":1,"error":{"code":-32601,"message":"private"}}"#,
            1,
        )
        .unwrap_err();
        assert_eq!(e.envelope()["error"]["rpc_code"], -32601);
        assert!(!e.message().contains("private"));
    }

    #[test]
    fn tells_an_answer_from_a_request() {
        let message = |text| Message::parse(text).unwrap();
        assert_eq!(message(r#"{"id":2,"result":{}}"#).answers(), Some(2));
        for other in [r#"{"id":2,"method":null}"#, r#"{"id":"2"}"#, "1"] {
            assert_eq!(message(other).answers(), None, "{other}");
        }
        let ask = message(r#"{"jsonrpc":"2.0","id":"a","method":"ping"}"#);
        assert_eq!(ask.request(), Some(("ping", &json!("a"))));
        for other in [
            r#"{"jsonrpc":"2.0","id":null,"method":"ping"}"#,
            r#"{"jsonrpc":"2.0","id":1,"method":2}"#,
            r#"{"jsonrpc":"2.0","method":"ping"}"#,
            r#"{"id":1,"method":"ping"}"#,
        ] {
            assert_eq!(message(other).request(), None, "{other}");
        }
    }
}
