//! JSON-RPC 2.0 messages shared by MCP transports.

use super::fault;
use crate::ApiError;
use serde_json::{Value, json};

pub fn request(id: u64, method: &str, params: Value) -> Value {
    let mut message = notification(method, params);
    message["id"] = json!(id);
    message
}

pub fn notification(method: &str, params: Value) -> Value {
    let mut message = json!({"jsonrpc":"2.0","method":method});
    if !params.is_null() {
        message["params"] = params;
    }
    message
}

pub fn response(frame: &Value, id: u64) -> Result<Value, ApiError> {
    if frame["jsonrpc"] != "2.0" || frame["id"].as_u64() != Some(id) {
        return Err(invalid_response());
    }
    match (frame.get("result"), frame.get("error")) {
        (Some(result), None) => Ok(result.clone()),
        (None, Some(error)) => match (error["code"].as_i64(), error["message"].as_str()) {
            (Some(code), Some(_)) => {
                Err(
                    fault(400, "mcp/rpc-error", "MCP server refused the request")
                        .extra("rpc_code", code),
                )
            }
            _ => Err(invalid_response()),
        },
        _ => Err(invalid_response()),
    }
}

pub fn decode(frame: &str, id: u64) -> Result<Value, ApiError> {
    response(
        &vis_codec::wire::parse_json(frame).ok_or_else(invalid_response)?,
        id,
    )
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
}
