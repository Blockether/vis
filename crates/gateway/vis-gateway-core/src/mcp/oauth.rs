//! State and proof helpers for an MCP authorization flow.

use super::fault;
use crate::ApiError;
use serde_json::{Value, json};
use vis_contract::gateway::{McpAuthFlow, McpCallbackMode, McpTokenStatus};

pub enum Action {
    Poll,
    Cancel,
    Complete(String),
}

impl std::fmt::Debug for Action {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(match self {
            Self::Poll => "Poll",
            Self::Cancel => "Cancel",
            Self::Complete(_) => "Complete(..)",
        })
    }
}

pub fn not_found() -> ApiError {
    fault(
        404,
        "mcp/oauth-flow-not-found",
        "Unknown or expired MCP sign-in flow",
    )
}

/// The answer of a flow action.
#[derive(Debug)]
pub enum Answer {
    Flow(McpAuthFlow),
    Cancelled { flow_id: String },
}

impl Answer {
    pub fn wire(&self) -> Value {
        match self {
            Self::Flow(flow) => json!(flow),
            Self::Cancelled { flow_id } => json!({"flow_id":flow_id,"is_cancelled":true}),
        }
    }
}

pub fn signed_out(name: &str) -> McpTokenStatus {
    McpTokenStatus {
        server: name.into(),
        is_authorized: false,
        is_expired: false,
        has_refresh_token: false,
        expires_at: None,
        scope: None,
    }
}

pub fn base64url(bytes: &[u8]) -> String {
    vis_codec::base64::base64_encode(bytes)
        .trim_end_matches('=')
        .replace('+', "-")
        .replace('/', "_")
}

pub fn challenge(verifier: &str) -> String {
    base64url(&vis_codec::etag::sha256(verifier.as_bytes()))
}

/// The host supplies independent random state and verifier bytes and a trusted callback URL.
pub struct Pending {
    state: String,
    verifier: String,
    pub mode: McpCallbackMode,
    pub expires_at_ms: u64,
}

impl std::fmt::Debug for Pending {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Pending")
            .field("mode", &self.mode)
            .field("expires_at_ms", &self.expires_at_ms)
            .finish_non_exhaustive()
    }
}

impl Pending {
    pub fn new(
        state: [u8; 32],
        verifier: [u8; 32],
        mode: McpCallbackMode,
        expires_at_ms: u64,
    ) -> Self {
        Self {
            state: base64url(&state),
            verifier: base64url(&verifier),
            mode,
            expires_at_ms,
        }
    }
    pub fn state(&self) -> &str {
        &self.state
    }
    pub fn challenge(&self) -> String {
        challenge(&self.verifier)
    }
    /// Check a returned browser state without spending its pending proof.
    pub fn matches(&self, state: Option<&str>) -> bool {
        state.is_some_and(|state| same_state(self.state.as_bytes(), state.as_bytes()))
    }
    /// A valid callback consumes the pending proof. The host checks the redirect URI before calling.
    pub fn claim(self, now: u64, returned_state: Option<&str>) -> Result<String, ApiError> {
        if now >= self.expires_at_ms {
            return Err(not_found());
        }
        if !self.matches(returned_state)
            && !(self.mode == McpCallbackMode::Loopback && returned_state.is_none())
        {
            return Err(fault(
                400,
                "mcp/oauth-failed",
                "MCP sign-in state does not match",
            ));
        }
        Ok(self.verifier)
    }
}

fn same_state(expected: &[u8], actual: &[u8]) -> bool {
    expected.len() == actual.len()
        && expected
            .iter()
            .zip(actual)
            .fold(0, |diff, (a, b)| diff | (a ^ b))
            == 0
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn pkce_rfc_7636() {
        assert_eq!(
            challenge("dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk"),
            "E9Melhoa2OwvFrEMTJguCHaoeK1t8URWbuGJSstw-cM"
        );
    }

    #[test]
    fn app_requires_returned_state_and_refuses_expired_proof() {
        fn proof() -> Pending {
            Pending::new([1; 32], [2; 32], McpCallbackMode::App, 10)
        }
        let state = proof().state().to_owned();
        assert!(proof().claim(9, Some(&state)).is_ok());
        assert!(proof().claim(9, None).is_err());
        assert!(proof().claim(9, Some("wrong")).is_err());
        assert_eq!(proof().claim(10, Some(&state)).unwrap_err().status, 404);
    }
}
