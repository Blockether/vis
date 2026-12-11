//! Jailed shells in the session that called the tool.
//!
//! The gateway runs each command in the session jail with the worker's declared
//! grants. A shell outlives the call that started it: keep its id to read, send
//! input or stop it later.

use serde::Deserialize;
use serde_json::{Map, Value, json};

use crate::{CallContext, Error, Result};

/// The session and turn of the current call.
#[derive(Clone, Debug, Deserialize, PartialEq, Eq)]
pub struct Caller {
    pub session_id: String,
    #[serde(default)]
    pub turn: Option<u64>,
    #[serde(default)]
    pub is_child: bool,
}

pub use vis_contract::shell::{Base64, ShellStart, Stdin};

impl CallContext {
    /// The session, turn and child flag of this call.
    pub async fn caller(&self) -> Result<Caller> {
        self.host_call("caller", ()).await
    }

    /// Starts a jailed shell and returns `{id, token, snapshot}`.
    pub async fn shell_start(&self, start: &ShellStart) -> Result<Value> {
        let body = serde_json::to_value(start).map_err(|_| Error::BadArguments)?;
        self.shell_request("POST", "", Map::new(), Some(body)).await
    }

    /// The shells of this session.
    pub async fn shell_list(&self) -> Result<Value> {
        self.shell_request("GET", "", Map::new(), None).await
    }

    /// The state and new output of a shell. Waits up to `wait_ms` for a change.
    pub async fn shell_read(&self, id: &str, wait_ms: Option<u64>) -> Result<Value> {
        let mut query = Map::new();
        if let Some(wait) = wait_ms {
            query.insert("wait_ms".into(), json!(wait.to_string()));
        }
        self.shell_request("GET", &format!("/{}", segment(id)?), query, None)
            .await
    }

    /// Lines of a shell's output log, from line `start`.
    pub async fn shell_logs(&self, id: &str, start: u64, lines: u64) -> Result<Value> {
        let mut query = Map::new();
        query.insert("start".into(), json!(start.to_string()));
        query.insert("lines".into(), json!(lines.to_string()));
        self.shell_request("GET", &format!("/{}/log", segment(id)?), query, None)
            .await
    }

    /// Sends text to a shell's standard input.
    pub async fn shell_input(
        &self,
        id: &str,
        text: &str,
        is_enter: bool,
        is_last: bool,
    ) -> Result<Value> {
        let body = json!({"text": text, "is_enter": is_enter, "is_last": is_last});
        self.shell_request(
            "POST",
            &format!("/{}/input", segment(id)?),
            Map::new(),
            Some(body),
        )
        .await
    }

    /// Stops a shell.
    pub async fn shell_stop(&self, id: &str) -> Result<Value> {
        self.shell_request("POST", &format!("/{}/stop", segment(id)?), Map::new(), None)
            .await
    }

    async fn shell_request(
        &self,
        method: &str,
        tail: &str,
        query: Map<String, Value>,
        body: Option<Value>,
    ) -> Result<Value> {
        let caller = self.caller().await?;
        let route = format!("/v1/sessions/{}/shell{tail}", segment(&caller.session_id)?);
        let mut request = Map::new();
        request.insert("method".into(), json!(method));
        request.insert("route".into(), json!(route));
        if !query.is_empty() {
            request.insert("query".into(), Value::Object(query));
        }
        if let Some(body) = body {
            request.insert("body_json".into(), body);
        }
        let reply: GatewayReply = self
            .host_call("gateway-request", Value::Object(request))
            .await?;
        reply.json()
    }
}

#[derive(Deserialize)]
struct GatewayReply {
    status: u16,
    #[serde(default)]
    content: String,
}

impl GatewayReply {
    fn json(self) -> Result<Value> {
        let bytes = base64(&self.content).ok_or(Error::InvalidResult)?;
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
            text("code").unwrap_or_else(|| format!("http-{}", self.status)),
            text("message").unwrap_or_else(|| format!("The gateway answered {}.", self.status)),
            Some(body),
        ))
    }
}

fn segment(value: &str) -> Result<&str> {
    let safe = !value.is_empty()
        && value
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || matches!(b, b'-' | b'_' | b'.'))
        && value != "."
        && value != "..";
    if safe {
        Ok(value)
    } else {
        Err(Error::BadArguments)
    }
}

const ALPHABET: &[u8; 64] = b"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";

/// Decodes standard base64 with optional padding.
fn base64(text: &str) -> Option<Vec<u8>> {
    let mut sextets = Vec::new();
    for byte in text.bytes().filter(|b| !b.is_ascii_whitespace()) {
        if byte == b'=' {
            break;
        }
        let value = ALPHABET.iter().position(|&c| c == byte)?;
        sextets.push(u32::try_from(value).ok()?);
    }
    let mut out = Vec::new();
    for quad in sextets.chunks(4) {
        let keep = match quad.len() {
            4 => 3,
            3 => 2,
            2 => 1,
            _ => return None,
        };
        let word = quad
            .iter()
            .chain(std::iter::repeat(&0))
            .take(4)
            .fold(0u32, |acc, &sextet| acc.wrapping_shl(6) | sextet);
        let [_, first, second, third] = word.to_be_bytes();
        out.extend([first, second, third].into_iter().take(keep));
    }
    Some(out)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn decodes_padded_and_bare_base64() {
        assert_eq!(base64("eyJpZCI6MX0=").unwrap(), br#"{"id":1}"#);
        assert_eq!(base64("aGk").unwrap(), b"hi");
        assert_eq!(base64("").unwrap(), b"");
        assert!(base64("a$b").is_none());
    }

    #[test]
    fn refuses_route_injection() {
        assert!(segment("sh-1").is_ok());
        for bad in ["", "..", "a/b", "a?b", "a b"] {
            assert!(segment(bad).is_err(), "{bad}");
        }
    }
}
