//! The JSON of a sign-in: the answers of an authorization server and the token file. Most of
//! these types hold a secret, so none has `Debug`.

use crate::host::mcp::foreign::{loose, rows, word};
use serde::{Deserialize, Serialize};
use serde_json::Value;
use vis_contract::config::McpGrant;

/// The protected resource metadata of an MCP server (RFC 9728).
#[derive(Default, Deserialize)]
#[serde(default)]
pub(super) struct ResourceMeta {
    #[serde(deserialize_with = "word")]
    pub resource: Option<String>,
    #[serde(deserialize_with = "rows")]
    pub authorization_servers: Vec<String>,
    #[serde(deserialize_with = "rows")]
    pub scopes_supported: Vec<String>,
    #[serde(deserialize_with = "loose")]
    pub dpop_bound_access_tokens_required: bool,
    #[serde(deserialize_with = "rows")]
    pub dpop_signing_alg_values_supported: Vec<String>,
}

/// The metadata of an authorization server (RFC 8414).
#[derive(Default, Deserialize)]
#[serde(default)]
pub(super) struct ServerMeta {
    #[serde(deserialize_with = "word")]
    pub issuer: Option<String>,
    #[serde(deserialize_with = "word")]
    pub authorization_endpoint: Option<String>,
    #[serde(deserialize_with = "word")]
    pub token_endpoint: Option<String>,
    #[serde(deserialize_with = "word")]
    pub registration_endpoint: Option<String>,
    #[serde(deserialize_with = "rows")]
    pub scopes_supported: Vec<String>,
    #[serde(deserialize_with = "rows")]
    pub token_endpoint_auth_methods_supported: Vec<String>,
    #[serde(deserialize_with = "rows")]
    pub dpop_signing_alg_values_supported: Vec<String>,
    #[serde(deserialize_with = "loose")]
    pub client_id_metadata_document_supported: bool,
    #[serde(deserialize_with = "loose")]
    pub authorization_response_iss_parameter_supported: bool,
}

/// A client that a server knows: the answer of a registration, or a client document.
#[derive(Default, Deserialize)]
#[serde(default)]
pub(super) struct Client {
    #[serde(deserialize_with = "word")]
    pub client_id: Option<String>,
    #[serde(deserialize_with = "rows")]
    pub redirect_uris: Vec<String>,
}

/// The answer of a token endpoint, also a refusal.
#[derive(Default, Deserialize)]
#[serde(default)]
pub(super) struct TokenAnswer {
    #[serde(deserialize_with = "word")]
    pub access_token: Option<String>,
    #[serde(deserialize_with = "word")]
    pub token_type: Option<String>,
    /// Seconds.
    #[serde(deserialize_with = "loose")]
    pub expires_in: Option<u64>,
    #[serde(deserialize_with = "word")]
    pub refresh_token: Option<String>,
    #[serde(deserialize_with = "word")]
    pub scope: Option<String>,
    #[serde(deserialize_with = "word")]
    pub error: Option<String>,
}

/// The body that registers a client (RFC 7591).
#[derive(Serialize)]
pub(super) struct Registration<'a> {
    pub client_name: &'a str,
    pub application_type: &'static str,
    pub redirect_uris: [&'a str; 1],
    pub grant_types: [&'static str; 2],
    pub response_types: [&'static str; 1],
    pub token_endpoint_auth_method: &'static str,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub scope: Option<&'a str>,
}

/// How a client proves itself at the token endpoint (RFC 7591).
#[derive(Clone, Copy, Deserialize, Serialize)]
#[serde(rename_all = "snake_case")]
pub(super) enum ClientAuth {
    None,
    ClientSecretBasic,
    ClientSecretPost,
}

/// The public part of a P-256 key. The members keep the order of the JWS header.
#[derive(Clone, Deserialize, Eq, PartialEq, Serialize)]
pub(super) struct Jwk {
    pub kty: String,
    pub crv: String,
    pub x: String,
    pub y: String,
}

/// The key of a DPoP-bound token in the token file.
#[derive(Clone, Default, Deserialize, Serialize)]
#[serde(default)]
pub(super) struct KeyRow {
    /// PKCS#8 in base64.
    pub private_key: String,
    #[serde(deserialize_with = "loose", skip_serializing_if = "Option::is_none")]
    pub jwk: Option<Jwk>,
}

/// A key that cannot be read stays a key: its token must not go out as a bearer token.
fn key_row<'de, D: serde::Deserializer<'de>>(from: D) -> Result<Option<KeyRow>, D::Error> {
    let row = Value::deserialize(from)?;
    Ok((!row.is_null()).then(|| serde_json::from_value(row).unwrap_or_default()))
}

/// The token file of one server.
#[derive(Clone, Default, Deserialize, Serialize)]
#[serde(default)]
pub(super) struct SignIn {
    #[serde(deserialize_with = "loose", skip_serializing_if = "Option::is_none")]
    pub grant: Option<McpGrant>,
    #[serde(deserialize_with = "word", skip_serializing_if = "Option::is_none")]
    pub client_id: Option<String>,
    /// Vis registered the client, or named its client document.
    #[serde(deserialize_with = "loose", skip_serializing_if = "std::ops::Not::not")]
    pub dynamic_client: bool,
    #[serde(deserialize_with = "word", skip_serializing_if = "Option::is_none")]
    pub server_url: Option<String>,
    #[serde(deserialize_with = "word", skip_serializing_if = "Option::is_none")]
    pub resource: Option<String>,
    #[serde(deserialize_with = "word", skip_serializing_if = "Option::is_none")]
    pub issuer: Option<String>,
    #[serde(deserialize_with = "word", skip_serializing_if = "Option::is_none")]
    pub token_endpoint: Option<String>,
    #[serde(deserialize_with = "loose", skip_serializing_if = "Option::is_none")]
    pub token_auth_method: Option<ClientAuth>,
    #[serde(deserialize_with = "word", skip_serializing_if = "Option::is_none")]
    pub scope: Option<String>,
    #[serde(deserialize_with = "word", skip_serializing_if = "Option::is_none")]
    pub requested_scope: Option<String>,
    #[serde(deserialize_with = "word", skip_serializing_if = "Option::is_none")]
    pub access_token: Option<String>,
    #[serde(deserialize_with = "word", skip_serializing_if = "Option::is_none")]
    pub token_type: Option<String>,
    #[serde(deserialize_with = "word", skip_serializing_if = "Option::is_none")]
    pub refresh_token: Option<String>,
    #[serde(deserialize_with = "loose", skip_serializing_if = "Option::is_none")]
    pub expires_at: Option<u64>,
    #[serde(deserialize_with = "loose", skip_serializing_if = "Option::is_none")]
    pub saved_at: Option<u64>,
    #[serde(deserialize_with = "key_row", skip_serializing_if = "Option::is_none")]
    pub dpop: Option<KeyRow>,
}

/// The keys that only an earlier Vis version writes to a token file.
#[derive(Default, Deserialize)]
#[serde(default)]
pub(super) struct Earlier {
    #[serde(deserialize_with = "word")]
    pub token: Option<String>,
    #[serde(deserialize_with = "word")]
    pub authorization_server: Option<String>,
    #[serde(deserialize_with = "word")]
    pub server_origin: Option<String>,
    #[serde(deserialize_with = "loose")]
    pub expires_at_ms: Option<u64>,
    #[serde(deserialize_with = "loose")]
    pub saved_at_ms: Option<u64>,
}
