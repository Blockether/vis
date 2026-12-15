//! Grants that need no person (SEP-1046, SEP-1933, SEP-990): the client gets the
//! token by itself, with no browser.

use super::{
    Login, Reply, auth_of, authorize_resource, client_auth, dpop, now, protected, refuse,
    secret_destination, text, token_auth_method, token_row, wants_dpop,
};
use serde_json::{Value, json};
use std::path::PathBuf;
use vis_gateway_core::{
    ApiError,
    mcp::{Definition, fault},
    store::SettingOwner,
};
use vis_llm_providers::ports::{Headers, Method};
use vis_mcp::{HttpMcp, challenge_param};

const JWT_BEARER: &str = "urn:ietf:params:oauth:grant-type:jwt-bearer";
const GRANTS: [&str; 3] = ["client_credentials", "jwt_bearer", "enterprise_managed"];

/// The grant of `def` that needs no person, if it has one.
pub(in crate::host::mcp) fn machine(def: &Definition) -> Option<&str> {
    text(auth_of(def), "grant").filter(|grant| GRANTS.contains(grant))
}

/// A refusal of the `auth` block of `server`, in the words of Vis.
fn failure(server: &str, message: &str) -> ApiError {
    fault(
        400,
        "mcp/oauth-failed",
        format!("MCP server '{server}': {message}"),
    )
}

/// The value of `key` when it is not an environment reference that the
/// gateway did not resolve.
fn plain<'a>(server: &str, auth: &'a Value, key: &str) -> Result<Option<&'a str>, ApiError> {
    match text(auth, key) {
        Some(value) if value.contains("${") => Err(failure(
            server,
            &format!("`auth.{key}` names an environment variable that the gateway does not set."),
        )),
        value => Ok(value),
    }
}

async fn read_file(path: PathBuf) -> Option<String> {
    crate::host::spawn_blocking(move || {
        use std::io::Read;
        let mut text = String::new();
        std::fs::File::open(path)
            .ok()?
            .take(64 * 1024)
            .read_to_string(&mut text)
            .ok()?;
        Some(text.trim().to_owned())
    })
    .await
    .ok()
    .flatten()
    .filter(|text| !text.is_empty())
}

/// The text under `key` of `auth`, or the text of the file under `<key>_file`.
/// A file is read for each grant: a platform replaces a workload token while
/// the gateway runs. Only a server of the user settings can name a file.
async fn configured_text(
    owner: &SettingOwner,
    server: &str,
    auth: &Value,
    key: &str,
) -> Result<String, ApiError> {
    if let Some(value) = plain(server, auth, key)? {
        return Ok(value.into());
    }
    let file = format!("{key}_file");
    let Some(path) = text(auth, &file) else {
        let grant = text(auth, "grant").unwrap_or_default();
        return Err(failure(
            server,
            &format!("`auth` has no `{key}` for the grant `{grant}`."),
        ));
    };
    if *owner != SettingOwner::Global {
        return Err(failure(
            server,
            &format!("only a server of the user settings can read `auth.{file}`."),
        ));
    }
    read_file(path.into())
        .await
        .ok_or_else(|| failure(server, &format!("cannot read `auth.{file}`.")))
}

fn granted(server: &str, step: &str, reply: Reply) -> Result<Value, ApiError> {
    match reply.body {
        Some(body) if reply.status < 400 && text(&body, "access_token").is_some() => Ok(body),
        body => {
            let error = body
                .as_ref()
                .and_then(|b| text(b, "error"))
                .filter(|e| e.len() <= 64 && e.bytes().all(|b| b.is_ascii_graphic()))
                .map(|e| format!(" ({e})"))
                .unwrap_or_default();
            Err(failure(
                server,
                &format!("the {step} answered HTTP {}{error}.", reply.status),
            ))
        }
    }
}

/// The client assertion that a private key signs (private_key_jwt).
async fn signed_client(
    owner: &SettingOwner,
    server: &str,
    grant: &str,
    auth: &Value,
    client: Option<&str>,
    issuer: &str,
) -> Result<String, ApiError> {
    let pem = configured_text(owner, server, auth, "private_key").await?;
    let client = client.ok_or_else(|| {
        failure(
            server,
            &format!("`auth` has no `client_id` for the grant `{grant}`."),
        )
    })?;
    dpop::client_assertion(client, issuer, &pem, text(auth, "signing_algorithm"), now())
        .map_err(|refusal| failure(server, &refusal.text()))
}

/// How the client of `def` authenticates at the token endpoint: a client
/// assertion that its private key signs, else its ID and its secret.
async fn client_fields(
    owner: &SettingOwner,
    def: &Definition,
    meta: &Value,
    server_url: &str,
    endpoint: &str,
) -> Result<(Vec<(String, String)>, Headers), ApiError> {
    let server = def.name.as_str();
    let auth = auth_of(def);
    let issuer = text(meta, "issuer").unwrap_or_default();
    let client = text(auth, "client_id");
    let secret = text(auth, "client_secret");
    if secret.is_some()
        && (client.is_none()
            || secret.is_some_and(|value| value.contains("${"))
            || !secret_destination(auth, server_url, issuer, endpoint))
    {
        return Err(refuse(
            "client credentials need a configured client and issuer",
        ));
    }
    let mut headers = Headers::new();
    if text(auth, "private_key").is_some() || text(auth, "private_key_file").is_some() {
        let grant = machine(def).unwrap_or_default();
        let assertion = signed_client(owner, server, grant, auth, client, issuer).await?;
        let kind = "urn:ietf:params:oauth:client-assertion-type:jwt-bearer";
        let fields = vec![
            ("client_assertion_type".into(), kind.into()),
            ("client_assertion".into(), assertion),
        ];
        return Ok((fields, headers));
    }
    let mut fields = Vec::new();
    if let Some(client) = client {
        let method = token_auth_method(meta, secret);
        client_auth(method, client, secret, &mut fields, &mut headers)?;
    }
    let fields = fields
        .into_iter()
        .map(|(k, v)| (k.to_owned(), v.to_owned()))
        .collect();
    Ok((fields, headers))
}

/// The token row of a grant. A grant has no refresh token: it runs again.
fn grant_row(
    server: &str,
    previous: &Value,
    reply: Reply,
    key: Option<&dpop::Key>,
) -> Result<Value, ApiError> {
    let status = reply.status;
    let mut body = granted(server, "token endpoint", reply)?;
    if let Some(fields) = body.as_object_mut() {
        fields.shift_remove("refresh_token");
    }
    token_row(
        previous,
        Reply {
            status,
            nonce: None,
            body: Some(body),
        },
        key,
    )
}

impl Login {
    /// Exchange the identity token of the person at the identity provider for an
    /// ID-JAG: a grant for the authorization server `issuer` and the MCP server
    /// `resource` (SEP-990, RFC 8693).
    async fn id_jag(
        &self,
        owner: &SettingOwner,
        server: &str,
        auth: &Value,
        issuer: &str,
        resource: &str,
        scope: Option<&str>,
    ) -> Result<String, ApiError> {
        let endpoint = match (text(auth, "idp_token_endpoint"), text(auth, "idp_issuer")) {
            (Some(endpoint), _) => Some(endpoint.to_owned()),
            (None, Some(idp)) => {
                let url = format!(
                    "{}/.well-known/openid-configuration",
                    idp.trim_end_matches('/')
                );
                let accept = Headers::from([("accept".into(), "application/json".into())]);
                self.request(Method::Get, &url, accept, vec![])
                    .await
                    .ok()
                    .flatten()
                    .and_then(|doc| text(&doc, "token_endpoint").map(str::to_owned))
            }
            (None, None) => None,
        }
        .filter(|url| protected(url).is_some())
        .ok_or_else(|| failure(server, "found no token endpoint of the identity provider."))?;
        let subject = configured_text(owner, server, auth, "idp_id_token").await?;
        let mut fields = vec![
            (
                "grant_type",
                "urn:ietf:params:oauth:grant-type:token-exchange",
            ),
            (
                "requested_token_type",
                "urn:ietf:params:oauth:token-type:id-jag",
            ),
            ("subject_token", subject.as_str()),
            (
                "subject_token_type",
                "urn:ietf:params:oauth:token-type:id_token",
            ),
            ("audience", issuer),
            ("resource", resource),
        ];
        if let Some(scope) = scope {
            fields.push(("scope", scope));
        }
        let mut headers = Headers::new();
        if let Some(client) = text(auth, "idp_client_id") {
            let secret = plain(server, auth, "idp_client_secret")?;
            let method = if secret.is_some() {
                "client_secret_basic"
            } else {
                "none"
            };
            client_auth(method, client, secret, &mut fields, &mut headers)?;
        }
        let reply = self
            .token_request(&endpoint, &headers, &fields, None)
            .await?;
        let body = granted(server, "identity provider", reply)?;
        text(&body, "access_token")
            .map(str::to_owned)
            .ok_or_else(|| refuse("missing access token"))
    }

    /// Get a token for `def` with the grant of its `auth` block and save it. One
    /// token request: a refusal is the answer, with no second try and no other grant.
    pub(in crate::host::mcp) async fn grant(
        &self,
        owner: &SettingOwner,
        def: &Definition,
        transport: &HttpMcp,
    ) -> Result<String, ApiError> {
        let server = def.name.as_str();
        let grant = machine(def).ok_or_else(|| refuse("no grant without a person"))?;
        let server_url = authorize_resource(def).ok_or_else(|| refuse("invalid server URL"))?;
        let auth = auth_of(def);
        let challenge = transport.challenge(server_url);
        let hint = challenge
            .as_deref()
            .and_then(|c| challenge_param(c, "resource_metadata"));
        let (meta, resource, resource_meta) = self.metadata(server_url, hint).await?;
        let issuer =
            text(&meta, "issuer").ok_or_else(|| refuse("metadata names another issuer"))?;
        let endpoint = text(&meta, "token_endpoint")
            .filter(|u| protected(u).is_some())
            .ok_or_else(|| refuse("invalid token endpoint"))?;
        let scope = self
            .scope(owner, def, challenge.as_deref(), &resource_meta, &meta)
            .await;
        let client = text(auth, "client_id");
        let owned = client_fields(owner, def, &meta, server_url, endpoint).await?;
        let mut fields: Vec<(&str, &str)> = owned
            .0
            .iter()
            .map(|(k, v)| (k.as_str(), v.as_str()))
            .collect();
        let token = match grant {
            "jwt_bearer" => configured_text(owner, server, auth, "assertion").await?,
            "enterprise_managed" => {
                self.id_jag(owner, server, auth, issuer, &resource, scope.as_deref())
                    .await?
            }
            _ => String::new(),
        };
        if grant == "client_credentials" {
            fields.push(("grant_type", "client_credentials"));
        } else {
            fields.push(("grant_type", JWT_BEARER));
            fields.push(("assertion", &token));
        }
        if let Some(scope) = &scope {
            fields.push(("scope", scope));
        }
        fields.push(("resource", &resource));
        let key = if wants_dpop(auth, challenge.as_deref(), &resource_meta, &meta) {
            Some(dpop::Key::generate().ok_or_else(|| refuse("cannot make a proof"))?)
        } else {
            None
        };
        let reply = self
            .token_request(endpoint, &owned.1, &fields, key.as_ref())
            .await?;
        let previous = json!({"grant":grant,"client_id":client,"server_url":server_url,"resource":resource,
            "issuer":issuer,"token_endpoint":endpoint,"dynamic_client":false,"requested_scope":scope});
        let row = grant_row(server, &previous, reply, key.as_ref())?;
        let access = text(&row, "access_token")
            .map(str::to_owned)
            .ok_or_else(|| refuse("missing access token"))?;
        self.save(owner, server, row).await?;
        Ok(access)
    }
}
