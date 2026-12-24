//! One entry of `mcp.servers`.
#![expect(
    missing_debug_implementations,
    reason = "a definition holds secrets, and a log must never show them"
)]

use super::record;
use crate::{
    gateway::McpTransportKind as Kind,
    open::{Object, or_default},
};
use serde::{Deserialize, Deserializer, Serialize, de::DeserializeOwned};
use serde_json::{Value, json};
use std::collections::BTreeMap;

/// The definition of an MCP server.
#[derive(Clone, Deserialize, Eq, PartialEq, Serialize)]
#[serde(try_from = "Fields", into = "Fields")]
pub struct McpServer {
    pub transport: McpTransport,
    /// A server is on unless this is false.
    pub enabled: Option<bool>,
    pub timeout_ms: Option<u64>,
    pub roots: Option<bool>,
    pub sampling: Option<bool>,
}

/// How Vis reaches a server.
#[derive(Clone, Eq, PartialEq)]
pub enum McpTransport {
    Stdio(McpStdio),
    StreamableHttp(McpRemote),
    Sse(McpRemote),
}

/// A server that runs as a child process.
#[derive(Clone, Default, Eq, PartialEq)]
pub struct McpStdio {
    pub command: String,
    pub args: Option<Vec<String>>,
    pub cwd: Option<String>,
    pub env: Option<BTreeMap<String, String>>,
}

/// A server at a URL.
#[derive(Clone, Default, Eq, PartialEq)]
pub struct McpRemote {
    pub url: String,
    pub headers: Option<BTreeMap<String, String>>,
    pub listen: Option<bool>,
    pub auth: Option<McpAuth>,
}

impl McpServer {
    /// Reads a definition. An unknown key is an error.
    ///
    /// # Errors
    /// `spec` is not the definition of a server.
    pub fn read(spec: &Value) -> Result<Self, String> {
        let fields = spec.as_object().ok_or("expected a map")?;
        record(fields.clone()).map_err(|error: serde_json::Error| error.to_string())
    }

    /// Reads a definition that a client writes. It refuses each value that `read` leaves out.
    ///
    /// # Errors
    /// `spec` is not the definition of a server.
    pub fn read_exact(spec: &Value) -> Result<Self, String> {
        let server = Self::read(spec)?;
        if json!(server) == *spec {
            Ok(server)
        } else {
            Err("`auth` has a value that Vis cannot use".into())
        }
    }

    #[must_use]
    pub fn is_enabled(&self) -> bool {
        self.enabled != Some(false)
    }

    #[must_use]
    pub const fn kind(&self) -> Kind {
        match self.transport {
            McpTransport::Stdio(_) => Kind::Stdio,
            McpTransport::StreamableHttp(_) => Kind::StreamableHttp,
            McpTransport::Sse(_) => Kind::Sse,
        }
    }

    #[must_use]
    pub const fn stdio(&self) -> Option<&McpStdio> {
        match &self.transport {
            McpTransport::Stdio(stdio) => Some(stdio),
            McpTransport::StreamableHttp(_) | McpTransport::Sse(_) => None,
        }
    }

    #[must_use]
    pub const fn remote(&self) -> Option<&McpRemote> {
        match &self.transport {
            McpTransport::StreamableHttp(remote) | McpTransport::Sse(remote) => Some(remote),
            McpTransport::Stdio(_) => None,
        }
    }

    pub const fn remote_mut(&mut self) -> Option<&mut McpRemote> {
        match &mut self.transport {
            McpTransport::StreamableHttp(remote) | McpTransport::Sse(remote) => Some(remote),
            McpTransport::Stdio(_) => None,
        }
    }
}

/// A grant that needs no person.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum McpGrant {
    ClientCredentials,
    JwtBearer,
    EnterpriseManaged,
}

impl McpGrant {
    #[must_use]
    pub const fn word(self) -> &'static str {
        match self {
            Self::ClientCredentials => "client_credentials",
            Self::JwtBearer => "jwt_bearer",
            Self::EnterpriseManaged => "enterprise_managed",
        }
    }
}

/// The value of `auth.client_metadata_url`.
#[derive(Clone, Deserialize, Eq, PartialEq, Serialize)]
#[serde(untagged)]
pub enum McpClientDocument {
    Is(bool),
    Url(String),
}

/// The `auth` map of a remote server. A value of another type reads as absent.
#[derive(Clone, Default, Deserialize, Eq, PartialEq, Serialize)]
#[serde(default)]
pub struct McpAuth {
    #[serde(deserialize_with = "text", skip_serializing_if = "Option::is_none")]
    pub client_name: Option<String>,
    #[serde(deserialize_with = "text", skip_serializing_if = "Option::is_none")]
    pub client_id: Option<String>,
    #[serde(
        deserialize_with = "or_default",
        skip_serializing_if = "Option::is_none"
    )]
    pub client_metadata_url: Option<McpClientDocument>,
    #[serde(deserialize_with = "text", skip_serializing_if = "Option::is_none")]
    pub client_secret: Option<String>,
    /// The only authorization server that may get the client secret. It is a limit, so a value of
    /// another type is an error.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub issuer: Option<String>,
    #[serde(
        deserialize_with = "or_default",
        skip_serializing_if = "Option::is_none"
    )]
    pub callback_port: Option<u64>,
    #[serde(deserialize_with = "text", skip_serializing_if = "Option::is_none")]
    pub scope: Option<String>,
    #[serde(
        deserialize_with = "or_default",
        skip_serializing_if = "Option::is_none"
    )]
    pub authorization_timeout_ms: Option<u64>,
    #[serde(
        deserialize_with = "or_default",
        skip_serializing_if = "Option::is_none"
    )]
    pub grant: Option<McpGrant>,
    #[serde(deserialize_with = "text", skip_serializing_if = "Option::is_none")]
    pub private_key: Option<String>,
    #[serde(deserialize_with = "text", skip_serializing_if = "Option::is_none")]
    pub private_key_file: Option<String>,
    #[serde(deserialize_with = "text", skip_serializing_if = "Option::is_none")]
    pub signing_algorithm: Option<String>,
    #[serde(deserialize_with = "text", skip_serializing_if = "Option::is_none")]
    pub assertion: Option<String>,
    #[serde(deserialize_with = "text", skip_serializing_if = "Option::is_none")]
    pub assertion_file: Option<String>,
    #[serde(deserialize_with = "text", skip_serializing_if = "Option::is_none")]
    pub idp_token_endpoint: Option<String>,
    #[serde(deserialize_with = "text", skip_serializing_if = "Option::is_none")]
    pub idp_issuer: Option<String>,
    #[serde(deserialize_with = "text", skip_serializing_if = "Option::is_none")]
    pub idp_client_id: Option<String>,
    #[serde(deserialize_with = "text", skip_serializing_if = "Option::is_none")]
    pub idp_client_secret: Option<String>,
    #[serde(deserialize_with = "text", skip_serializing_if = "Option::is_none")]
    pub idp_id_token: Option<String>,
    #[serde(deserialize_with = "text", skip_serializing_if = "Option::is_none")]
    pub idp_id_token_file: Option<String>,
    #[serde(
        deserialize_with = "or_default",
        skip_serializing_if = "Option::is_none"
    )]
    pub dpop: Option<bool>,
}

/// A text that is not empty.
fn text<'de, D: Deserializer<'de>>(row: D) -> Result<Option<String>, D::Error> {
    Ok(or_default::<Option<String>, _>(row)?.filter(|text| !text.is_empty()))
}

/// The keys of a definition as a config has them. Null is no value of any key.
#[derive(Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
struct Fields {
    transport: Kind,
    #[serde(
        default,
        deserialize_with = "set",
        skip_serializing_if = "Option::is_none"
    )]
    command: Option<String>,
    #[serde(
        default,
        deserialize_with = "set",
        skip_serializing_if = "Option::is_none"
    )]
    args: Option<Vec<String>>,
    #[serde(
        default,
        deserialize_with = "set",
        skip_serializing_if = "Option::is_none"
    )]
    cwd: Option<String>,
    #[serde(
        default,
        deserialize_with = "set",
        skip_serializing_if = "Option::is_none"
    )]
    env: Option<BTreeMap<String, String>>,
    #[serde(
        default,
        deserialize_with = "set",
        skip_serializing_if = "Option::is_none"
    )]
    url: Option<String>,
    #[serde(
        default,
        deserialize_with = "set",
        skip_serializing_if = "Option::is_none"
    )]
    headers: Option<BTreeMap<String, String>>,
    #[serde(
        default,
        deserialize_with = "set",
        skip_serializing_if = "Option::is_none"
    )]
    enabled: Option<bool>,
    #[serde(
        default,
        deserialize_with = "set",
        skip_serializing_if = "Option::is_none"
    )]
    timeout_ms: Option<u64>,
    #[serde(
        default,
        deserialize_with = "set",
        skip_serializing_if = "Option::is_none"
    )]
    listen: Option<bool>,
    #[serde(
        default,
        deserialize_with = "set",
        skip_serializing_if = "Option::is_none"
    )]
    roots: Option<bool>,
    #[serde(
        default,
        deserialize_with = "set",
        skip_serializing_if = "Option::is_none"
    )]
    sampling: Option<bool>,
    #[serde(
        default,
        deserialize_with = "map",
        skip_serializing_if = "Option::is_none"
    )]
    auth: Option<McpAuth>,
}

fn set<'de, T: Deserialize<'de>, D: Deserializer<'de>>(row: D) -> Result<Option<T>, D::Error> {
    T::deserialize(row).map(Some)
}

fn map<'de, T: DeserializeOwned, D: Deserializer<'de>>(row: D) -> Result<Option<T>, D::Error> {
    record(Object::deserialize(row)?).map(Some)
}

/// The text of `key`, which must have one.
fn filled(value: Option<String>, key: &str) -> Result<String, String> {
    let value = value.filter(|value| !value.trim().is_empty());
    value.ok_or_else(|| format!("`{key}` needs a value"))
}

impl TryFrom<Fields> for McpServer {
    type Error = String;

    fn try_from(row: Fields) -> Result<Self, String> {
        let remote = row.url.is_some()
            || row.headers.is_some()
            || row.listen.is_some()
            || row.auth.is_some();
        let stdio =
            row.command.is_some() || row.args.is_some() || row.cwd.is_some() || row.env.is_some();
        if remote && stdio || remote == (row.transport == Kind::Stdio) {
            return Err("the keys do not fit the transport".into());
        }
        if row.timeout_ms == Some(0) {
            return Err("`timeout_ms` must be more than 0".into());
        }
        let transport = if row.transport == Kind::Stdio {
            McpTransport::Stdio(McpStdio {
                command: filled(row.command, "command")?,
                args: row.args,
                cwd: row.cwd.map(|cwd| filled(Some(cwd), "cwd")).transpose()?,
                env: row.env,
            })
        } else {
            let remote = McpRemote {
                url: filled(row.url, "url")?,
                headers: row.headers,
                listen: row.listen,
                auth: row.auth,
            };
            if row.transport == Kind::Sse {
                McpTransport::Sse(remote)
            } else {
                McpTransport::StreamableHttp(remote)
            }
        };
        Ok(Self {
            transport,
            enabled: row.enabled,
            timeout_ms: row.timeout_ms,
            roots: row.roots,
            sampling: row.sampling,
        })
    }
}

impl From<McpServer> for Fields {
    fn from(server: McpServer) -> Self {
        let transport = server.kind();
        let (stdio, remote) = match server.transport {
            McpTransport::Stdio(stdio) => (Some(stdio), None),
            McpTransport::StreamableHttp(remote) | McpTransport::Sse(remote) => {
                (None, Some(remote))
            }
        };
        let (command, args, cwd, env) = stdio.map_or_else(Default::default, |stdio| {
            (Some(stdio.command), stdio.args, stdio.cwd, stdio.env)
        });
        let (url, headers, listen, auth) = remote.map_or_else(Default::default, |remote| {
            (Some(remote.url), remote.headers, remote.listen, remote.auth)
        });
        Self {
            transport,
            command,
            args,
            cwd,
            env,
            url,
            headers,
            enabled: server.enabled,
            timeout_ms: server.timeout_ms,
            listen,
            roots: server.roots,
            sampling: server.sampling,
            auth,
        }
    }
}
