//! The JSON of a sign-in: the answers of an authorization server and the token file. Most of
//! these types hold a secret, so none has `Debug`.

use serde::{Deserialize, Serialize, de::IgnoredAny};
use vis_contract::{
    config::McpGrant,
    foreign::{count, filled, flag, given, words},
};

/// The protected resource metadata of an MCP server (RFC 9728).
#[derive(Default, Deserialize)]
#[serde(default)]
pub(super) struct ResourceMeta {
    #[serde(deserialize_with = "filled")]
    pub resource: Option<String>,
    #[serde(deserialize_with = "words")]
    pub authorization_servers: Vec<String>,
    #[serde(deserialize_with = "words")]
    pub scopes_supported: Vec<String>,
    #[serde(deserialize_with = "flag")]
    pub dpop_bound_access_tokens_required: Option<bool>,
    #[serde(deserialize_with = "words")]
    pub dpop_signing_alg_values_supported: Vec<String>,
}

/// The metadata of an authorization server (RFC 8414).
#[derive(Default, Deserialize)]
#[serde(default)]
pub(super) struct ServerMeta {
    #[serde(deserialize_with = "filled")]
    pub issuer: Option<String>,
    #[serde(deserialize_with = "filled")]
    pub authorization_endpoint: Option<String>,
    #[serde(deserialize_with = "filled")]
    pub token_endpoint: Option<String>,
    #[serde(deserialize_with = "filled")]
    pub registration_endpoint: Option<String>,
    #[serde(deserialize_with = "words")]
    pub scopes_supported: Vec<String>,
    #[serde(deserialize_with = "words")]
    pub token_endpoint_auth_methods_supported: Vec<String>,
    #[serde(deserialize_with = "words")]
    pub dpop_signing_alg_values_supported: Vec<String>,
    #[serde(deserialize_with = "flag")]
    pub client_id_metadata_document_supported: Option<bool>,
    #[serde(deserialize_with = "flag")]
    pub authorization_response_iss_parameter_supported: Option<bool>,
}

/// A client that a server knows: the answer of a registration, or a client document.
#[derive(Default, Deserialize)]
#[serde(default)]
pub(super) struct Client {
    #[serde(deserialize_with = "filled")]
    pub client_id: Option<String>,
    #[serde(deserialize_with = "words")]
    pub redirect_uris: Vec<String>,
}

/// The answer of a token endpoint, also a refusal.
#[derive(Default, Deserialize)]
#[serde(default)]
pub(super) struct TokenAnswer {
    #[serde(deserialize_with = "filled")]
    pub access_token: Option<String>,
    #[serde(deserialize_with = "filled")]
    pub token_type: Option<String>,
    /// Seconds.
    #[serde(deserialize_with = "count")]
    pub expires_in: Option<u64>,
    #[serde(deserialize_with = "filled")]
    pub refresh_token: Option<String>,
    #[serde(deserialize_with = "filled")]
    pub scope: Option<String>,
    #[serde(deserialize_with = "filled")]
    pub error: Option<String>,
}

/// The query of the page that an authorization server opens after a sign-in (RFC 6749 and
/// RFC 9207).
#[derive(Default, Deserialize)]
#[serde(default)]
pub(super) struct Callback {
    pub code: String,
    pub state: String,
    #[serde(deserialize_with = "given")]
    pub iss: Option<String>,
    #[serde(deserialize_with = "given")]
    pub error: Option<IgnoredAny>,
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
    #[serde(skip_serializing_if = "Option::is_none")]
    pub jwk: Option<Jwk>,
}

/// The token file of one server.
#[derive(Clone, Default, Deserialize, Serialize)]
#[serde(default)]
pub(super) struct SignIn {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub grant: Option<McpGrant>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub client_id: Option<String>,
    /// Vis registered the client, or named its client document.
    #[serde(skip_serializing_if = "std::ops::Not::not")]
    pub dynamic_client: bool,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub server_url: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub resource: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub issuer: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub token_endpoint: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub token_auth_method: Option<ClientAuth>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub scope: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub requested_scope: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub access_token: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub token_type: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub refresh_token: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub expires_at: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub saved_at: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub dpop: Option<KeyRow>,
}

/// The keys that only an earlier Vis version writes to a token file.
#[derive(Default, Deserialize)]
#[serde(default)]
pub(super) struct Earlier {
    pub token: Option<String>,
    pub authorization_server: Option<String>,
    pub server_origin: Option<String>,
    pub expires_at_ms: Option<u64>,
    pub saved_at_ms: Option<u64>,
}
