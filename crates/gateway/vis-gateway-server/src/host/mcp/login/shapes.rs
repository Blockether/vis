//! The JSON of a sign-in: the `auth` block of a server definition, the answers of an
//! authorization server and the token file. Most of these types hold a secret, so none has
//! `Debug`.

use crate::host::mcp::foreign::{loose, rows, word};
use serde::{Deserialize, Serialize};
use serde_json::{Map, Value};

/// A grant that needs no person.
#[derive(Clone, Copy, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub(in crate::host::mcp) enum Grant {
    ClientCredentials,
    JwtBearer,
    EnterpriseManaged,
}

impl Grant {
    pub(in crate::host::mcp) const fn wire(self) -> &'static str {
        match self {
            Self::ClientCredentials => "client_credentials",
            Self::JwtBearer => "jwt_bearer",
            Self::EnterpriseManaged => "enterprise_managed",
        }
    }
}

/// The value of `auth.client_metadata_url`.
#[derive(Deserialize)]
#[serde(untagged)]
pub(super) enum ClientDocument {
    Is(bool),
    Url(String),
}

/// The `auth` block of a server definition.
#[derive(Default, Deserialize)]
#[serde(default)]
pub(in crate::host::mcp) struct Auth {
    #[serde(deserialize_with = "word")]
    pub client_name: Option<String>,
    #[serde(deserialize_with = "word")]
    pub client_id: Option<String>,
    #[serde(deserialize_with = "word")]
    pub client_secret: Option<String>,
    #[serde(deserialize_with = "loose")]
    pub(super) client_metadata_url: Option<ClientDocument>,
    #[serde(deserialize_with = "loose")]
    pub callback_port: Option<u64>,
    #[serde(deserialize_with = "word")]
    pub scope: Option<String>,
    /// The only authorization server that may get the client secret.
    #[serde(deserialize_with = "word")]
    pub issuer: Option<String>,
    #[serde(deserialize_with = "loose")]
    pub dpop: Option<bool>,
    #[serde(deserialize_with = "loose")]
    pub grant: Option<Grant>,
    #[serde(deserialize_with = "word")]
    pub private_key: Option<String>,
    #[serde(deserialize_with = "word")]
    pub private_key_file: Option<String>,
    #[serde(deserialize_with = "word")]
    pub signing_algorithm: Option<String>,
    #[serde(deserialize_with = "word")]
    pub assertion: Option<String>,
    #[serde(deserialize_with = "word")]
    pub assertion_file: Option<String>,
    #[serde(deserialize_with = "word")]
    pub idp_token_endpoint: Option<String>,
    #[serde(deserialize_with = "word")]
    pub idp_issuer: Option<String>,
    #[serde(deserialize_with = "word")]
    pub idp_client_id: Option<String>,
    #[serde(deserialize_with = "word")]
    pub idp_client_secret: Option<String>,
    #[serde(deserialize_with = "word")]
    pub idp_id_token: Option<String>,
    #[serde(deserialize_with = "word")]
    pub idp_id_token_file: Option<String>,
}

/// The keys of a definition that a remote server has.
#[derive(Default, Deserialize)]
#[serde(default)]
pub(in crate::host::mcp) struct Remote {
    #[serde(deserialize_with = "word")]
    pub url: Option<String>,
    #[serde(deserialize_with = "loose")]
    pub headers: Map<String, Value>,
    #[serde(deserialize_with = "loose")]
    pub auth: Auth,
}

impl Remote {
    pub(in crate::host::mcp) fn of(spec: &Value) -> Self {
        Self::deserialize(spec).unwrap_or_default()
    }
}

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
    pub grant: Option<Grant>,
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
