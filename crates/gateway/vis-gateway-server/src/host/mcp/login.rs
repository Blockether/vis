//! Native MCP sign-in and token exchange. Never send tokens across resources.

use hyper::Uri;
use serde_json::{Value, json};
use std::{
    collections::BTreeMap,
    future::poll_fn,
    io,
    path::PathBuf,
    sync::{Arc, Weak},
    time::Duration,
};
use tokio::{net::TcpListener, task::JoinHandle, time::timeout};
use vis_codec::lock::Lock;
use vis_gateway_core::{
    ApiError,
    mcp::{
        Definition, fault,
        oauth::{self, Action, CallbackMode, Pending},
    },
    store::SettingOwner,
};
use vis_llm_providers::ports::{BoxFuture, Headers, HttpPort, HttpRequest, Method, header};
use vis_mcp::challenge_param;

mod dpop;
#[cfg(test)]
mod flows;
mod grant;
pub(super) use grant::machine;

const APP: &str = "com.blockether.viscompanion://oauth/callback";
const FLOW_MS: u64 = 600_000;
/// Where the Client ID Metadata Document of Vis is published (`contract/oauth/mcp-client.json`).
const CLIENT_DOCUMENT: &str = "https://vis.blockether.com/oauth/mcp-client.json";

pub(super) struct Login {
    http: Arc<dyn HttpPort>,
    home: PathBuf,
    flows: Lock<BTreeMap<String, Flow>>,
    refresh: tokio::sync::Mutex<()>,
    /// The last `DPoP-Nonce` of each token endpoint.
    nonces: Lock<BTreeMap<String, String>>,
}

/// How a saved token goes to its server.
pub(super) enum Binding {
    Bearer,
    Bound(vis_mcp::Prover),
    /// A DPoP-bound token without a usable key. It cannot go out.
    Broken,
}

/// One answer of an OAuth endpoint.
struct Reply {
    status: u16,
    nonce: Option<String>,
    body: Option<Value>,
}

struct Flow {
    owner: SettingOwner,
    server: String,
    server_url: String,
    resource: String,
    client: String,
    dynamic_client: bool,
    client_secret: Option<String>,
    token_auth_method: &'static str,
    issuer: String,
    endpoint: String,
    scope: Option<String>,
    redirect: String,
    need_issuer: bool,
    /// The key of a DPoP-bound token, when the sign-in asks for one.
    dpop: Option<dpop::Key>,
    proof: Option<Pending>,
    row: Value,
    socket: Option<JoinHandle<()>>,
}

impl Drop for Flow {
    fn drop(&mut self) {
        if let Some(task) = self.socket.take() {
            task.abort();
        }
    }
}

use crate::server::wall_ms as now;

fn refuse(point: &str) -> ApiError {
    fault(
        400,
        "mcp/oauth-failed",
        format!("MCP sign-in failed: {point}."),
    )
}

fn text<'a>(row: &'a Value, key: &str) -> Option<&'a str> {
    row.get(key)?.as_str().filter(|s| !s.is_empty())
}

static NULL: Value = Value::Null;

fn auth_of(def: &Definition) -> &Value {
    def.spec.get("auth").unwrap_or(&NULL)
}

/// `scope` after the scopes of `previous` that it does not have. A server names
/// only the scope of the refused operation in a step-up (SEP-2350).
fn with_previous(scope: &str, previous: Option<&str>) -> String {
    let mut out: Vec<&str> = Vec::new();
    for part in previous
        .unwrap_or_default()
        .split_whitespace()
        .chain(scope.split_whitespace())
    {
        if !out.contains(&part) {
            out.push(part);
        }
    }
    out.join(" ")
}

/// `scope` with `offline_access` when the authorization server lists that scope
/// (SEP-2207). Many servers issue a refresh token only for it.
fn with_offline_access(scope: String, meta: &Value) -> String {
    let listed = meta
        .get("scopes_supported")
        .and_then(Value::as_array)
        .is_some_and(|all| all.iter().any(|s| s == "offline_access"));
    if listed && !scope.split_whitespace().any(|s| s == "offline_access") {
        format!("{scope} offline_access")
    } else {
        scope
    }
}

fn listed<'a>(row: &'a Value, key: &str) -> Vec<&'a str> {
    row.get(key)
        .and_then(Value::as_array)
        .map(|all| all.iter().filter_map(Value::as_str).collect::<Vec<_>>())
        .unwrap_or_default()
}

/// Whether the sign-in asks for a DPoP-bound token. `auth.dpop` decides when it is
/// set. Else the MCP server must ask for DPoP, in its challenge or its metadata,
/// and the authorization server must accept ES256 proofs.
fn wants_dpop(auth: &Value, challenge: Option<&str>, resource: &Value, meta: &Value) -> bool {
    if let Some(configured) = auth.get("dpop").and_then(Value::as_bool) {
        return configured;
    }
    let asked = challenge.is_some_and(|c| {
        c.split(',').any(|part| {
            let part = part.trim_start();
            part.get(..4)
                .is_some_and(|s| s.eq_ignore_ascii_case("dpop"))
                && part
                    .get(4..)
                    .is_some_and(|s| s.is_empty() || s.starts_with(char::is_whitespace))
        })
    });
    listed(meta, "dpop_signing_alg_values_supported").contains(&"ES256")
        && (asked
            || resource.get("dpop_bound_access_tokens_required") == Some(&Value::Bool(true))
            || !listed(resource, "dpop_signing_alg_values_supported").is_empty())
}

/// `redirect` without its port when it is a loopback address. An authorization
/// server accepts each port of a registered loopback redirect (RFC 8252 section 7.3).
fn without_loopback_port(redirect: &str) -> String {
    for host in ["http://127.0.0.1", "http://localhost", "http://[::1]"] {
        if let Some(rest) = redirect
            .strip_prefix(host)
            .and_then(|rest| rest.strip_prefix(':'))
        {
            let path = rest.trim_start_matches(|c: char| c.is_ascii_digit());
            if path.len() < rest.len() {
                return format!("{host}{path}");
            }
        }
    }
    redirect.into()
}

fn protected(url: &str) -> Option<(Uri, String)> {
    let uri: Uri = url.parse().ok()?;
    let host = uri.host()?;
    let path = uri.path().to_ascii_lowercase();
    if path.contains("%2e")
        || path.contains("%2f")
        || path.contains("%5c")
        || path.split('/').any(|p| matches!(p, "." | ".."))
    {
        return None;
    }
    if uri.authority()?.as_str().contains('@')
        || url.contains('#')
        || !match uri.scheme_str()? {
            "https" => true,
            "http" => matches!(host, "localhost" | "127.0.0.1" | "[::1]"),
            _ => false,
        }
    {
        return None;
    }
    let origin = format!("{}://{}", uri.scheme_str()?, uri.authority()?);
    Some((uri, origin))
}

fn well_known(url: &str, suffix: &str) -> Option<String> {
    let (uri, origin) = protected(url)?;
    Some(format!(
        "{origin}/.well-known/{suffix}{}",
        uri.path().trim_end_matches('/')
    ))
}

fn same_origin(a: &str, b: &str) -> bool {
    protected(a)
        .zip(protected(b))
        .is_some_and(|((_, a), (_, b))| a.eq_ignore_ascii_case(&b))
}

fn same_resource(server: &str, resource: &str) -> bool {
    let Some((server, origin)) = protected(server) else {
        return false;
    };
    let Some((resource, base)) = protected(resource) else {
        return false;
    };
    let path = resource.path().trim_end_matches('/');
    origin.eq_ignore_ascii_case(&base)
        && (server.path() == path
            || server
                .path()
                .strip_prefix(path)
                .is_some_and(|s| s.starts_with('/')))
}

fn encode(s: &str) -> String {
    let mut out = String::new();
    for b in s.bytes() {
        if b.is_ascii_alphanumeric() || matches!(b, b'-' | b'.' | b'_' | b'~') {
            out.push(b.into());
        } else {
            let _ = std::fmt::Write::write_fmt(&mut out, format_args!("%{b:02X}"));
        }
    }
    out
}

fn decode(s: &str) -> Option<String> {
    let mut bytes = s.bytes();
    let mut out = Vec::new();
    while let Some(b) = bytes.next() {
        out.push(match b {
            b'+' => b' ',
            b'%' => {
                ((bytes.next()? as char).to_digit(16)? * 16
                    + (bytes.next()? as char).to_digit(16)?) as u8
            }
            _ => b,
        });
    }
    String::from_utf8(out).ok()
}

fn form(fields: &[(&str, &str)]) -> String {
    fields
        .iter()
        .map(|(key, value)| format!("{key}={}", encode(value)))
        .collect::<Vec<_>>()
        .join("&")
}

pub(super) enum Vault {
    Read,
    Save(Value),
    Remove,
}

pub(super) async fn vault(path: PathBuf, action: Vault) -> io::Result<Value> {
    crate::host::spawn_blocking(move || {
        match action {
            Vault::Read => {
                use std::io::Read;
                if !path.symlink_metadata()?.is_file() {
                    return Err(io::Error::other("Invalid token file"));
                }
                let mut options = std::fs::OpenOptions::new();
                options.read(true);
                #[cfg(unix)]
                {
                    use std::os::unix::fs::OpenOptionsExt;
                    options.custom_flags(libc::O_NONBLOCK | libc::O_NOFOLLOW);
                }
                let file = options.open(path)?;
                if !file.metadata()?.is_file() {
                    return Err(io::Error::other("Invalid token file"));
                }
                let mut bytes = Vec::new();
                file.take(128 * 1024 + 1).read_to_end(&mut bytes)?;
                if bytes.len() > 128 * 1024 {
                    return Err(io::Error::other("Token file exceeds its limit"));
                }
                return serde_json::from_slice(&bytes).map_err(Into::into);
            }
            Vault::Save(row) => {
                let mut dir = std::fs::DirBuilder::new();
                dir.recursive(true);
                #[cfg(unix)]
                {
                    use std::os::unix::fs::DirBuilderExt;
                    dir.mode(0o700);
                }
                dir.create(
                    path.parent()
                        .ok_or_else(|| io::Error::other("Invalid token file"))?,
                )?;
                crate::discovery::write_atomic(&path, row.to_string().as_bytes())?;
            }
            Vault::Remove => match std::fs::remove_file(path) {
                Err(e) if e.kind() == io::ErrorKind::NotFound => {}
                outcome => outcome?,
            },
        }
        Ok(Value::Null)
    })
    .await
    .map_err(io::Error::other)?
}

fn authorize_resource(def: &Definition) -> Option<&str> {
    if vis_gateway_core::mcp::canonical_name(&def.name).as_deref() != Some(def.name.as_str()) {
        return None;
    }
    def.spec["url"].as_str().filter(|u| protected(u).is_some())
}

impl Login {
    pub(super) fn new(http: Arc<dyn HttpPort>, home: PathBuf) -> Self {
        Self {
            http,
            home,
            flows: Lock::default(),
            refresh: tokio::sync::Mutex::new(()),
            nonces: Lock::default(),
        }
    }

    /// Send one request and read its JSON answer of any status.
    #[inline(never)]
    fn fetch<'a>(
        &'a self,
        method: Method,
        url: &'a str,
        headers: Headers,
        body: Vec<u8>,
    ) -> BoxFuture<'a, Result<Reply, ApiError>> {
        Box::pin(async move {
            if protected(url).is_none() {
                return Err(refuse("invalid endpoint"));
            }
            timeout(Duration::from_secs(8), async {
                let mut response = self
                    .http
                    .send(HttpRequest {
                        method,
                        url: url.into(),
                        headers,
                        body,
                    })
                    .await
                    .map_err(|_| refuse("no endpoint reply"))?;
                let nonce = header(&response.headers, "dpop-nonce")
                    .filter(|n| n.len() <= 1024 && n.bytes().all(|b| (0x21..=0x7e).contains(&b)))
                    .map(str::to_owned);
                let mut data = Vec::new();
                while let Some(chunk) = poll_fn(|cx| response.chunks.as_mut().poll_chunk(cx)).await
                {
                    let chunk = chunk.map_err(|_| refuse("incomplete endpoint reply"))?;
                    if data.len() + chunk.len() > 128 * 1024 {
                        response.abort.abort();
                        return Err(refuse("the endpoint reply is too large"));
                    }
                    data.extend_from_slice(&chunk);
                }
                Ok(Reply {
                    status: response.status,
                    nonce,
                    body: serde_json::from_slice(&data).ok(),
                })
            })
            .await
            .map_err(|_| refuse("the endpoint timed out"))?
        })
    }

    async fn request(
        &self,
        method: Method,
        url: &str,
        headers: Headers,
        body: Vec<u8>,
    ) -> Result<Option<Value>, ApiError> {
        let reply = self.fetch(method, url, headers, body).await?;
        match reply.status {
            404 => Ok(None),
            200 => reply
                .body
                .map(Some)
                .ok_or_else(|| refuse("invalid endpoint reply")),
            201 if method == Method::Post => reply
                .body
                .map(Some)
                .ok_or_else(|| refuse("invalid endpoint reply")),
            _ => Err(refuse("the endpoint refused the request")),
        }
    }

    /// POST `fields` to the token endpoint. With `key` the request has a DPoP
    /// proof, and one `use_dpop_nonce` refusal goes again with the nonce of the
    /// server (RFC 9449 section 8).
    async fn token_request(
        &self,
        endpoint: &str,
        headers: &Headers,
        fields: &[(&str, &str)],
        key: Option<&dpop::Key>,
    ) -> Result<Reply, ApiError> {
        let mut retried = false;
        loop {
            let mut sent = headers.clone();
            sent.insert(
                "content-type".into(),
                "application/x-www-form-urlencoded".into(),
            );
            sent.insert("accept".into(), "application/json".into());
            if let Some(key) = key {
                let nonce = self.nonces.lock().get(endpoint).cloned();
                let proof = key
                    .proof("POST", endpoint, None, nonce.as_deref(), now())
                    .ok_or_else(|| refuse("cannot make a proof"))?;
                sent.insert("dpop".into(), proof);
            }
            let reply = self
                .fetch(Method::Post, endpoint, sent, form(fields).into_bytes())
                .await?;
            if let Some(nonce) = &reply.nonce {
                let mut nonces = self.nonces.lock();
                if nonces.len() < 64 || nonces.contains_key(endpoint) {
                    nonces.insert(endpoint.into(), nonce.clone());
                }
            }
            let wants_nonce =
                reply.body.as_ref().and_then(|body| text(body, "error")) == Some("use_dpop_nonce");
            if key.is_some() && wants_nonce && reply.nonce.is_some() && !retried {
                retried = true;
                continue;
            }
            return Ok(reply);
        }
    }

    /// The authorization server metadata, the audience and the protected
    /// resource metadata of the MCP server at `url`.
    async fn metadata(
        &self,
        url: &str,
        hint: Option<String>,
    ) -> Result<(Value, String, Value), ApiError> {
        let accept = || Headers::from([("accept".into(), "application/json".into())]);
        let (_, origin) = protected(url).ok_or_else(|| refuse("invalid resource URL"))?;
        let suffix = "oauth-protected-resource";
        let path = well_known(url, suffix).ok_or_else(|| refuse("invalid resource URL"))?;
        let host = format!("{origin}/.well-known/{suffix}");
        let hint = hint.filter(|hint| {
            protected(hint).is_some_and(|(_, base)| origin.eq_ignore_ascii_case(&base))
        });
        let mut resource = None;
        for candidate in hint.as_deref().into_iter().chain([path.as_str(), &host]) {
            if let Some(value) = self
                .request(Method::Get, candidate, accept(), vec![])
                .await?
            {
                resource = Some(value);
                break;
            }
        }
        let resource = resource.ok_or_else(|| refuse("no protected resource metadata"))?;
        let audience = text(&resource, "resource")
            .filter(|value| same_resource(url, value))
            .ok_or_else(|| refuse("resource metadata names another server"))?
            .to_owned();
        let issuer = resource["authorization_servers"]
            .get(0)
            .and_then(Value::as_str)
            .ok_or_else(|| refuse("no authorization server"))?;
        let meta = well_known(issuer, "oauth-authorization-server")
            .ok_or_else(|| refuse("invalid issuer URL"))?;
        let doc = self
            .request(Method::Get, &meta, accept(), vec![])
            .await?
            .ok_or_else(|| refuse("no authorization metadata"))?;
        if text(&doc, "issuer") != Some(issuer) {
            return Err(refuse("metadata names another issuer"));
        }
        Ok((doc, audience, resource))
    }

    /// The scope to ask for: the configured scope, then the scope that the server
    /// asked for, then each scope of the resource. A step-up keeps what the last
    /// sign-in at this authorization server asked for.
    async fn scope(
        &self,
        owner: &SettingOwner,
        def: &Definition,
        challenge: Option<&str>,
        resource: &Value,
        meta: &Value,
    ) -> Option<String> {
        if let Some(scope) = text(auth_of(def), "scope") {
            return Some(scope.into());
        }
        let asked = challenge
            .and_then(|c| challenge_param(c, "scope"))
            .or_else(|| {
                let all: Vec<&str> = resource
                    .get("scopes_supported")?
                    .as_array()?
                    .iter()
                    .filter_map(Value::as_str)
                    .collect();
                (!all.is_empty()).then(|| all.join(" "))
            })?;
        let mut previous = None;
        if challenge
            .and_then(|c| challenge_param(c, "error"))
            .as_deref()
            == Some("insufficient_scope")
            && let Ok(row) = vault(self.path(owner, &def.name), Vault::Read).await
        {
            let row = adopt_vis_row(row, Some(def));
            if text(&row, "issuer") == text(meta, "issuer") {
                previous = text(&row, "requested_scope").map(str::to_owned);
            }
        }
        Some(with_offline_access(
            with_previous(&asked, previous.as_deref()),
            meta,
        ))
    }

    /// Whether the Client ID Metadata Document of Vis is what an authorization
    /// server reads for a sign-in that returns to `redirect`: it is there, it names
    /// its own URL as `client_id` and it lists the redirect.
    async fn published(&self, redirect: &str) -> bool {
        let accept = Headers::from([("accept".into(), "application/json".into())]);
        let Ok(Some(document)) = self
            .request(Method::Get, CLIENT_DOCUMENT, accept, vec![])
            .await
        else {
            return false;
        };
        let bare = without_loopback_port(redirect);
        text(&document, "client_id") == Some(CLIENT_DOCUMENT)
            && document
                .get("redirect_uris")
                .and_then(Value::as_array)
                .is_some_and(|all| all.iter().any(|u| *u == *redirect || *u == *bare))
    }
}

impl Login {
    fn path(&self, owner: &SettingOwner, name: &str) -> PathBuf {
        debug_assert_eq!(
            vis_gateway_core::mcp::canonical_name(name).as_deref(),
            Some(name)
        );
        // A legacy name-only receipt belongs to the machine definition only.
        let file = if *owner == SettingOwner::Global {
            format!("{name}.json")
        } else {
            let key = json!([super::credential_scope(owner), name]);
            format!(
                "{}.scoped.json",
                vis_codec::etag::sha256_hex(key.to_string().as_bytes())
            )
        };
        self.home.join("mcp-tokens").join(file)
    }

    /// The saved sign-in. Vis keeps the sign-in of a project server in
    /// `<name>.json` too; read it when this owner has none. `matches_token` then
    /// keeps the token to the server origin of the sign-in, and a refresh saves it
    /// under this owner.
    async fn stored(&self, owner: &SettingOwner, name: &str) -> Option<Value> {
        let own = vault(self.path(owner, name), Vault::Read).await;
        if own.is_ok() || *owner == SettingOwner::Global {
            return own.ok();
        }
        vault(self.path(&SettingOwner::Global, name), Vault::Read)
            .await
            .ok()
    }

    pub(super) fn owner(&self, id: &str) -> Option<SettingOwner> {
        self.flows.lock().get(id).map(|flow| flow.owner.clone())
    }

    async fn save(&self, owner: &SettingOwner, name: &str, row: Value) -> Result<(), ApiError> {
        vault(self.path(owner, name), Vault::Save(row))
            .await
            .map(|_| ())
            .map_err(|_| refuse("cannot save credentials"))
    }

    pub(super) async fn status(
        &self,
        owner: &SettingOwner,
        name: &str,
        def: Option<&Definition>,
    ) -> Value {
        let Some(row) = self
            .stored(owner, name)
            .await
            .map(|row| adopt_vis_row(row, def))
            .filter(|row| matches_token(row, def))
        else {
            return oauth::signed_out(name);
        };
        json!({"server":name,"is_authorized":text(&row,"access_token").is_some(),
               "is_expired":row["expires_at"].as_u64().is_some_and(|at| at <= now()),
               "has_refresh_token":text(&row,"refresh_token").is_some(),
               "expires_at":row["expires_at"],"scope":row["scope"]})
    }

    pub(super) async fn forget(&self, owner: &SettingOwner, name: &str) -> io::Result<()> {
        self.flows
            .lock()
            .retain(|_, f| f.server != name || &f.owner != owner);
        let _lock = self.refresh.lock().await;
        // An empty record of a project owner keeps a Vis sign-in in `<name>.json`
        // from coming back (see `stored`).
        let action = if *owner == SettingOwner::Global {
            Vault::Remove
        } else {
            Vault::Save(json!({}))
        };
        vault(self.path(owner, name), action).await.map(|_| ())
    }

    pub(super) async fn start(
        self: &Arc<Self>,
        owner: SettingOwner,
        def: Definition,
        mode: CallbackMode,
        transport: &vis_mcp::HttpMcp,
    ) -> Result<Value, ApiError> {
        let server_url = authorize_resource(&def).ok_or_else(|| refuse("invalid server URL"))?;
        let auth = def.spec.get("auth").unwrap_or(&NULL);
        if let Some(grant) = machine(&def) {
            return Err(fault(
                400,
                "mcp/oauth-failed",
                format!(
                    "MCP server '{}' signs in without a browser: its `auth.grant` is {grant}.",
                    def.name
                ),
            ));
        }
        let configured_client = text(auth, "client_id");
        let expected_port = auth["callback_port"]
            .as_u64()
            .map(u16::try_from)
            .transpose()
            .map_err(|_| refuse("invalid callback port"))?;
        // The live challenge names the scope to ask for. A refusal for too little
        // scope (step-up) stays the challenge after the probe below.
        let earlier = transport
            .challenge(server_url)
            .filter(|c| challenge_param(c, "error").as_deref() == Some("insufficient_scope"));
        let hint = match timeout(Duration::from_secs(8), transport.connect(&def)).await {
            Ok(Ok(connection)) => {
                let hint = connection.resource_metadata();
                let _ = connection.close().await;
                hint
            }
            _ => None,
        };
        let challenge = earlier.or_else(|| transport.challenge(server_url));
        let (meta, resource, resource_meta) = self.metadata(server_url, hint).await?;
        let issuer =
            text(&meta, "issuer").ok_or_else(|| refuse("metadata names another issuer"))?;
        let authorize = text(&meta, "authorization_endpoint")
            .filter(|u| protected(u).is_some())
            .ok_or_else(|| refuse("invalid authorization endpoint"))?;
        let endpoint = text(&meta, "token_endpoint")
            .filter(|u| protected(u).is_some())
            .ok_or_else(|| refuse("invalid token endpoint"))?;
        let client_secret = text(auth, "client_secret");
        if client_secret.is_some()
            && (configured_client.is_none()
                || client_secret.is_some_and(|secret| secret.contains("${"))
                || !secret_destination(auth, server_url, issuer, endpoint))
        {
            return Err(refuse(
                "client credentials need a configured client and issuer",
            ));
        }
        let token_auth_method = token_auth_method(&meta, client_secret);
        let scope = self
            .scope(&owner, &def, challenge.as_deref(), &resource_meta, &meta)
            .await;
        let scope = scope.as_deref();
        let dpop = if wants_dpop(auth, challenge.as_deref(), &resource_meta, &meta) {
            Some(dpop::Key::generate().ok_or_else(|| refuse("cannot make a proof"))?)
        } else {
            None
        };
        let mut random = [[0; 32]; 3];
        for bytes in &mut random {
            getrandom::fill(bytes).map_err(|_| refuse("cannot make a proof"))?;
        }
        let [flow_id, state, verifier] = random;
        let id = oauth::base64url(&flow_id);
        let expires_at = now() + FLOW_MS;
        let proof = Pending::new(state, verifier, mode, expires_at);
        let listener = match mode {
            CallbackMode::Loopback => Some(
                TcpListener::bind((std::net::Ipv4Addr::LOCALHOST, expected_port.unwrap_or(0)))
                    .await
                    .map_err(|_| refuse("the callback port is in use"))?,
            ),
            CallbackMode::App => None,
        };
        let redirect = match &listener {
            Some(listener) => {
                let port = listener
                    .local_addr()
                    .map_err(|_| refuse("cannot read the callback port"))?
                    .port();
                if expected_port.is_some() {
                    format!("http://localhost:{port}/callback")
                } else {
                    format!("http://127.0.0.1:{port}/mcp-callback")
                }
            }
            None => APP.into(),
        };
        let registered;
        let document = match auth.get("client_metadata_url") {
            _ if configured_client.is_some()
                || meta.get("client_id_metadata_document_supported")
                    != Some(&Value::Bool(true)) =>
            {
                None
            }
            Some(Value::Bool(false)) => None,
            Some(Value::String(url)) => Some(url.clone()),
            _ => self
                .published(&redirect)
                .await
                .then(|| CLIENT_DOCUMENT.to_owned()),
        };
        let client = if let Some(client) = configured_client {
            client
        } else if let Some(document) = &document {
            document
        } else {
            let endpoint = text(&meta, "registration_endpoint")
                .filter(|url| same_origin(url, issuer) && same_origin(endpoint, issuer))
                .ok_or_else(|| refuse("set auth.client_id or publish a registration endpoint"))?;
            let mut body = json!({
                "client_name": text(auth, "client_name").unwrap_or("Claude Code"),
                "application_type": "native",
                "redirect_uris": [redirect],
                "grant_types": ["authorization_code", "refresh_token"],
                "response_types": ["code"],
                "token_endpoint_auth_method": "none",
            });
            if let Some(scope) = scope {
                body["scope"] = scope.into();
            }
            registered = self
                .request(
                    Method::Post,
                    endpoint,
                    Headers::from([("content-type".into(), "application/json".into())]),
                    body.to_string().into_bytes(),
                )
                .await?
                .ok_or_else(|| refuse("no registration endpoint"))?;
            text(&registered, "client_id")
                .filter(|id| id.len() <= 2048)
                .ok_or_else(|| refuse("registration did not return a client ID"))?
        };
        let challenge = proof.challenge();
        let mut params = vec![
            ("response_type", "code"),
            ("client_id", client),
            ("redirect_uri", &redirect),
            ("state", proof.state()),
            ("code_challenge", &challenge),
            ("code_challenge_method", "S256"),
            ("resource", &resource),
        ];
        if let Some(scope) = scope {
            params.push(("scope", scope));
        }
        let sep = if authorize.contains('?') { '&' } else { '?' };
        let url = format!("{authorize}{sep}{}", form(&params));
        let row = json!({"flow_id":id,"server":def.name,"kind":"pkce","url":url,"redirect_uri":redirect,
                         "callback_mode":if listener.is_some() { "loopback" } else { "app" },
                         "expires_at":expires_at,"status":"pending"});
        // The task looks up its flow, so the flow must be there before the task runs.
        let mut flows = self.flows.lock();
        let socket = listener.map(|socket| {
            tokio::spawn(callback(
                Arc::downgrade(self),
                id.clone(),
                redirect.clone(),
                socket,
            ))
        });
        flows.retain(|_, f| {
            (f.server != def.name || f.owner != owner)
                && f.row["expires_at"].as_u64().is_some_and(|at| at > now())
        });
        if flows.len() >= 32 {
            if let Some(socket) = socket {
                socket.abort();
            }
            return Err(refuse("too many sign-in requests"));
        }
        flows.insert(
            id,
            Flow {
                owner,
                server_url: server_url.into(),
                server: def.name,
                resource,
                client: client.into(),
                dynamic_client: configured_client.is_none(),
                client_secret: client_secret.map(str::to_owned),
                token_auth_method,
                issuer: issuer.into(),
                endpoint: endpoint.into(),
                scope: scope.map(str::to_owned),
                redirect,
                need_issuer: meta["authorization_response_iss_parameter_supported"] == true,
                dpop,
                proof: Some(proof),
                row: row.clone(),
                socket,
            },
        );
        Ok(row)
    }

    pub(super) async fn action(&self, id: &str, action: Action) -> Result<Value, ApiError> {
        match action {
            Action::Cancel => {
                self.flows.lock().remove(id);
                Ok(json!({"flow_id":id,"is_cancelled":true}))
            }
            Action::Poll => self
                .flows
                .lock()
                .get(id)
                .filter(|f| f.row["expires_at"].as_u64().is_some_and(|at| at > now()))
                .map(|f| f.row.clone())
                .ok_or_else(oauth::not_found),
            Action::Complete(input) => self.complete(id, &input).await,
        }
    }

    #[inline(never)]
    fn complete<'a>(
        &'a self,
        id: &'a str,
        input: &'a str,
    ) -> BoxFuture<'a, Result<Value, ApiError>> {
        Box::pin(async move {
            let (code, verifier, owner, server, attrs, redirect, secret, key) = {
                let mut flows = self.flows.lock();
                let flow = flows.get_mut(id).ok_or_else(oauth::not_found)?;
                let proof = flow.proof.as_ref().ok_or_else(oauth::not_found)?;
                let (code, state) = flow.callback(input, proof.mode)?;
                if (state.is_some() || proof.mode == CallbackMode::App)
                    && !proof.matches(state.as_deref())
                {
                    return Err(refuse("state does not match"));
                }
                let verifier = flow
                    .proof
                    .take()
                    .ok_or_else(oauth::not_found)?
                    .claim(now(), state.as_deref())?;
                let attrs = json!({"client_id":flow.client,"server_url":flow.server_url,"resource":flow.resource,"issuer":flow.issuer,
                "token_endpoint":flow.endpoint,"scope":flow.scope,"requested_scope":flow.scope,"dynamic_client":flow.dynamic_client,
                "token_auth_method":flow.token_auth_method});
                (
                    code,
                    verifier,
                    flow.owner.clone(),
                    flow.server.clone(),
                    attrs,
                    flow.redirect.clone(),
                    flow.client_secret.take(),
                    flow.dpop.take(),
                )
            };
            let locked = self.refresh.lock().await;
            let token = self
                .exchange(
                    &attrs,
                    &[
                        ("grant_type", "authorization_code"),
                        ("code", &code),
                        ("redirect_uri", &redirect),
                        ("code_verifier", &verifier),
                    ],
                    secret.as_deref(),
                    key.as_ref(),
                )
                .await;
            if !self.flows.lock().contains_key(id) {
                return Err(oauth::not_found());
            }
            let result = match token {
                Ok(row) => self.save(&owner, &server, row).await.map_err(|e| (Box::new(e), "Vis could not save your credentials. Check file permissions and try again.")),
                Err(e) => Err(e),
            };
            drop(locked);
            let mut flows = self.flows.lock();
            flows
                .get_mut(id)
                .ok_or_else(oauth::not_found)?
                .finish(result)
        })
    }

    async fn exchange(
        &self,
        previous: &Value,
        extra: &[(&str, &str)],
        secret: Option<&str>,
        key: Option<&dpop::Key>,
    ) -> Result<Value, (Box<ApiError>, &'static str)> {
        let config = |e| (Box::new(e), "Check the MCP client settings in Vis.");
        let client = text(previous, "client_id")
            .ok_or_else(|| refuse("missing client id"))
            .map_err(config)?;
        let endpoint = text(previous, "token_endpoint")
            .ok_or_else(|| refuse("missing token endpoint"))
            .map_err(config)?;
        let mut fields = extra.to_vec();
        if let Some(resource) = text(previous, "resource") {
            fields.push(("resource", resource));
        }
        let mut headers = Headers::new();
        let method = text(previous, "token_auth_method").unwrap_or("none");
        client_auth(method, client, secret, &mut fields, &mut headers).map_err(config)?;
        let reply = self
            .token_request(endpoint, &headers, &fields, key)
            .await
            .map_err(|e| {
                (
                    Box::new(e),
                    "Vis could not reach the token endpoint. Check your connection and try again.",
                )
            })?;
        // Never show provider-supplied text in the browser or poll result.
        let hint = match reply.body.as_ref().and_then(|b| text(b, "error")) {
            Some("invalid_grant") => {
                "The authorization code was rejected. Start sign-in again in Vis."
            }
            Some("invalid_client") => {
                "The server rejected the client. Check the MCP client settings in Vis."
            }
            Some("invalid_scope") => {
                "The server rejected the requested permissions. Check the MCP scopes in Vis."
            }
            _ if reply.status >= 400 => {
                "The server refused the token request. Start sign-in again in Vis."
            }
            _ => {
                "The server did not return a usable access token. Check the MCP server settings in Vis."
            }
        };
        token_row(previous, reply, key).map_err(|e| (Box::new(e), hint))
    }

    #[inline(never)]
    pub(super) fn bearer<'a>(
        &'a self,
        owner: &'a SettingOwner,
        def: &'a Definition,
        stale: Option<&'a str>,
    ) -> BoxFuture<'a, Option<String>> {
        Box::pin(async move {
            let resource = authorize_resource(def)?;
            if def.spec["headers"].as_object().is_some_and(|map| {
                map.keys()
                    .any(|key| key.eq_ignore_ascii_case("authorization"))
            }) {
                return None;
            }
            let _locked = self.refresh.lock().await;
            let row = adopt_vis_row(self.stored(owner, &def.name).await?, Some(def));
            if !matches_token(&row, Some(def))
                || !text(&row, "resource").is_some_and(|r| same_resource(resource, r))
            {
                return None;
            }
            let access = text(&row, "access_token").filter(|s| bearer(s))?;
            if stale != Some(access)
                && row["expires_at"]
                    .as_u64()
                    .is_none_or(|at| at > now() + 60_000)
            {
                return Some(access.into());
            }
            let refresh = text(&row, "refresh_token")?;
            let auth = &def.spec["auth"];
            let secret = text(auth, "client_secret");
            if secret.is_some_and(|value| value.contains("${"))
                || (secret.is_some()
                    && !secret_destination(
                        auth,
                        resource,
                        text(&row, "issuer")?,
                        text(&row, "token_endpoint")?,
                    ))
            {
                return None;
            }
            let key = row.get("dpop").and_then(dpop::Key::from_row);
            let updated = self
                .exchange(
                    &row,
                    &[("grant_type", "refresh_token"), ("refresh_token", refresh)],
                    secret,
                    key.as_ref(),
                )
                .await
                .ok()?;
            let value = text(&updated, "access_token")?.into();
            self.save(owner, &def.name, updated).await.ok()?;
            Some(value)
        })
    }
}

/// Add the client ID and the secret for the token endpoint `method` (RFC 6749
/// section 2.3.1).
fn client_auth<'a>(
    method: &str,
    client: &'a str,
    secret: Option<&'a str>,
    fields: &mut Vec<(&'a str, &'a str)>,
    headers: &mut Headers,
) -> Result<(), ApiError> {
    fields.push(("client_id", client));
    match (method, secret) {
        ("none", None) => {}
        ("client_secret_basic", Some(secret)) => {
            let credentials = format!("{}:{}", encode(client), encode(secret));
            headers.insert(
                "authorization".into(),
                format!(
                    "Basic {}",
                    vis_codec::base64::base64_encode(credentials.as_bytes())
                ),
            );
        }
        ("client_secret_post", Some(secret)) => fields.push(("client_secret", secret)),
        _ => return Err(refuse("client authentication is not available")),
    }
    Ok(())
}

/// How a client with `secret` authenticates at the token endpoint of `meta`. A
/// client without a secret is public: `none`. A client with a secret uses
/// `client_secret_basic`, unless the server lists only `client_secret_post`.
fn token_auth_method(meta: &Value, secret: Option<&str>) -> &'static str {
    let methods = meta
        .get("token_endpoint_auth_methods_supported")
        .and_then(Value::as_array);
    if secret.is_none() {
        "none"
    } else if methods.is_some_and(|m| {
        m.iter().any(|v| v == "client_secret_post") && !m.iter().any(|v| v == "client_secret_basic")
    }) {
        "client_secret_post"
    } else {
        "client_secret_basic"
    }
}

/// The token row of a token endpoint `reply` on top of `previous`. A DPoP-bound
/// token keeps the key that made its proofs.
fn token_row(previous: &Value, reply: Reply, key: Option<&dpop::Key>) -> Result<Value, ApiError> {
    let token = match reply.body {
        Some(body) if reply.status < 400 => body,
        body => {
            let error = body
                .as_ref()
                .and_then(|b| text(b, "error"))
                .filter(|e| e.len() <= 64 && e.bytes().all(|b| b.is_ascii_graphic()))
                .map(|e| format!(" ({e})"))
                .unwrap_or_default();
            return Err(refuse(&format!(
                "the token endpoint answered HTTP {}{error}",
                reply.status
            )));
        }
    };
    let access = text(&token, "access_token")
        .filter(|token| bearer(token))
        .ok_or_else(|| refuse("missing access token"))?;
    let kind = text(&token, "token_type").unwrap_or("Bearer");
    let bound = kind.eq_ignore_ascii_case("DPoP") && key.is_some();
    if !bound && !kind.eq_ignore_ascii_case("Bearer") {
        return Err(refuse("unsupported token type"));
    }
    let mut row = previous.clone();
    row["access_token"] = access.into();
    row["token_type"] = if bound { "DPoP" } else { "Bearer" }.into();
    row["expires_at"] = json!(
        token
            .get("expires_in")
            .and_then(Value::as_u64)
            .map(|sec| now().saturating_add(sec.saturating_mul(1000)))
    );
    if let Some(fields) = row.as_object_mut() {
        match key.filter(|_| bound) {
            Some(key) => {
                fields.insert("dpop".into(), key.to_row());
            }
            None => {
                fields.shift_remove("dpop");
            }
        }
        for field in ["scope", "refresh_token"] {
            if let Some(value) = text(&token, field) {
                fields.insert(field.into(), value.into());
            }
        }
    }
    Ok(row)
}

impl Login {
    /// How the saved token `access` of `def` goes out: as a bearer token, or
    /// with a DPoP proof of its key for each request.
    pub(super) async fn binding(
        &self,
        owner: &SettingOwner,
        def: &Definition,
        access: &str,
    ) -> Binding {
        let Ok(row) = vault(self.path(owner, &def.name), Vault::Read).await else {
            return Binding::Bearer;
        };
        let row = adopt_vis_row(row, Some(def));
        let bound = text(&row, "token_type").is_some_and(|k| k.eq_ignore_ascii_case("DPoP"))
            || row.get("dpop").is_some_and(|v| !v.is_null());
        if !bound {
            return Binding::Bearer;
        }
        if text(&row, "access_token") != Some(access) {
            return Binding::Broken;
        }
        let Some(key) = row.get("dpop").and_then(dpop::Key::from_row) else {
            return Binding::Broken;
        };
        let token = access.to_owned();
        Binding::Bound(Arc::new(move |method, url, nonce| {
            key.proof(method, url, Some(&token), nonce, now())
        }))
    }
}

fn secret_destination(auth: &Value, resource: &str, issuer: &str, endpoint: &str) -> bool {
    same_origin(issuer, endpoint)
        && text(auth, "issuer").map_or_else(
            || same_origin(resource, issuer),
            |expected| expected == issuer,
        )
}

/// Read a token file that an earlier Vis version wrote, so a sign-in survives the
/// upgrade. That version writes `token`, `authorization_server` and `server_origin`,
/// and binds the token to the origin of the server. A DPoP-bound token keeps its key
/// under `dpop`. Tokens of another type stay unused. Earlier rows name their instants
/// `*_at_ms`; they become `*_at`, and the next save writes them so. Other keys of a row
/// of this gateway do not change.
fn adopt_vis_row(mut row: Value, def: Option<&Definition>) -> Value {
    if let Some(fields) = row.as_object_mut() {
        for (old, new) in [("expires_at_ms", "expires_at"), ("saved_at_ms", "saved_at")] {
            if let Some(value) = fields.shift_remove(old) {
                fields.entry(new).or_insert(value);
            }
        }
    }
    let bound = row.get("dpop").is_some_and(|v| !v.is_null());
    if row.get("access_token").is_some()
        || text(&row, "token_type").is_some_and(|kind| {
            !kind.eq_ignore_ascii_case("Bearer") && !(bound && kind.eq_ignore_ascii_case("DPoP"))
        })
    {
        return row;
    }
    let Some(token) = text(&row, "token").map(str::to_owned) else {
        return row;
    };
    let server = def.and_then(authorize_resource);
    let saved = text(&row, "server_origin").or_else(|| text(&row, "resource"));
    let bound = match (server, saved) {
        (Some(server), Some(saved)) => same_origin(server, saved).then_some(server),
        (server, _) => server,
    };
    let configured = def
        .and_then(|def| def.spec.get("auth"))
        .and_then(|auth| text(auth, "client_id"));
    let dynamic = configured.is_none();
    let issuer = row.get("authorization_server").cloned();
    let Some(fields) = row.as_object_mut() else {
        return row;
    };
    fields.remove("token");
    fields.insert("access_token".into(), token.into());
    if let Some(issuer) = issuer {
        fields.insert("issuer".into(), issuer);
    }
    if let Some(server) = bound {
        fields.insert("server_url".into(), server.into());
        if !fields.get("resource").is_some_and(Value::is_string) {
            fields.insert("resource".into(), server.into());
        }
    }
    fields.insert("dynamic_client".into(), dynamic.into());
    row
}

fn matches_token(row: &Value, def: Option<&Definition>) -> bool {
    def.is_none_or(|def| {
        text(row, "server_url") == authorize_resource(def)
            && text(row, "server_url").is_some()
            && text(&def.spec["auth"], "issuer")
                .is_none_or(|issuer| text(row, "issuer") == Some(issuer))
            && client_matches(row, def)
    })
}

fn client_matches(row: &Value, def: &Definition) -> bool {
    let configured = text(auth_of(def), "client_id");
    // A token of a grant without a person belongs to that grant and client.
    if let Some(grant) = machine(def) {
        return text(row, "grant") == Some(grant) && text(row, "client_id") == configured;
    }
    row.get("grant").is_none()
        && text(row, "client_id").is_some_and(|client| match configured {
            Some(configured) => row["dynamic_client"] != true && client == configured,
            None => row["dynamic_client"] == true,
        })
}

fn bearer(value: &str) -> bool {
    !value.is_empty()
        && value.len() <= 8192
        && value
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || b"-._~+/=:".contains(&b))
}

impl Flow {
    fn finish(
        &mut self,
        result: Result<(), (Box<ApiError>, &'static str)>,
    ) -> Result<Value, ApiError> {
        self.row["status"] = json!(if result.is_ok() { "ok" } else { "error" });
        if let Err((error, hint)) = result {
            self.row["error"] = hint.into();
            return Err(*error);
        }
        Ok(self.row.clone())
    }

    fn callback(
        &self,
        input: &str,
        mode: CallbackMode,
    ) -> Result<(String, Option<String>), ApiError> {
        let bad = || refuse("invalid callback");
        let input = input.trim();
        if input.len() > 8192 || input.contains('#') {
            return Err(bad());
        }
        if let Some((base, query)) = input.split_once('?') {
            if base != self.redirect {
                return Err(bad());
            }
            let mut fields = BTreeMap::new();
            for (key, value) in query.split('&').filter_map(|s| s.split_once('=')) {
                if fields
                    .insert(decode(key).ok_or_else(bad)?, decode(value).ok_or_else(bad)?)
                    .is_some()
                {
                    return Err(bad());
                }
            }
            if fields.contains_key("error") {
                return Err(refuse("authorization was refused"));
            }
            if fields
                .get("iss")
                .map_or(self.need_issuer, |s| s != &self.issuer)
            {
                return Err(refuse("the callback names another issuer"));
            }
            let code = fields
                .remove("code")
                .filter(|s| !s.is_empty())
                .ok_or_else(bad)?;
            let state = fields
                .remove("state")
                .filter(|s| !s.is_empty())
                .ok_or_else(bad)?;
            return Ok((code, Some(state)));
        }
        if mode == CallbackMode::Loopback && !input.is_empty() && !input.contains("://") {
            return Ok((input.into(), None));
        }
        Err(bad())
    }
}

async fn callback(login: Weak<Login>, id: String, redirect: String, listener: TcpListener) {
    use vis_llm::native::oauth_loopback::Outcome;
    vis_llm::native::oauth_loopback::listen(
        listener,
        &redirect,
        Duration::from_millis(FLOW_MS),
        &|input| {
            let login = login.clone();
            let id = id.clone();
            Box::pin(async move {
                let login = login.upgrade()?;
                if login.complete(&id, &input).await.is_ok() {
                    return Some(Outcome::Complete);
                }
                let flows = login.flows.lock();
                let flow = flows.get(&id)?;
                if flow.proof.is_some() {
                    return Some(Outcome::Retry);
                }
                text(&flow.row, "error").map(|s| Outcome::Failed(s.into()))
            })
        },
    )
    .await;
}

#[cfg(test)]
mod tests {
    use super::*;

    struct NoHttp;
    impl HttpPort for NoHttp {
        fn send(
            &self,
            _: HttpRequest,
        ) -> BoxFuture<
            '_,
            Result<vis_llm_providers::ports::HttpResponse, vis_llm_providers::ports::PortError>,
        > {
            Box::pin(async { panic!("no HTTP in this test") })
        }
    }

    #[tokio::test]
    async fn a_vis_sign_in_of_a_project_server_carries_over_until_sign_out() {
        let home = std::env::temp_dir().join(format!("vis-mcp-move-{}", std::process::id()));
        std::fs::create_dir_all(home.join("mcp-tokens")).unwrap();
        // Vis keeps each sign-in in `<name>.json`, also for a project server.
        std::fs::write(
            home.join("mcp-tokens/docs.json"),
            serde_json::to_vec(&vis_row()).unwrap(),
        )
        .unwrap();
        let login = Login::new(Arc::new(NoHttp), home.clone());
        let project = SettingOwner::Project("p1".into());
        let def = def(json!({}));
        assert_eq!(
            login.status(&project, "docs", Some(&def)).await["is_authorized"],
            true
        );
        assert_eq!(
            login.bearer(&project, &def, None).await.as_deref(),
            Some("vis-access")
        );
        login.forget(&project, "docs").await.unwrap();
        assert_eq!(
            login.status(&project, "docs", Some(&def)).await["is_authorized"],
            false
        );
        // The machine definition of the same name keeps its sign-in.
        assert_eq!(
            login
                .status(&SettingOwner::Global, "docs", Some(&def))
                .await["is_authorized"],
            true
        );
        std::fs::remove_dir_all(&home).unwrap();
    }

    fn def(auth: Value) -> Definition {
        Definition {
            name: "docs".into(),
            spec: json!({"transport":"streamable_http","url":"https://mcp.example.test/mcp","auth":auth}),
            managed: false,
        }
    }

    /// The keys that an earlier Vis version writes to `mcp-tokens/<server>.json`.
    pub(super) fn vis_row() -> Value {
        json!({"token":"vis-access","refresh_token":"vis-refresh","token_type":"Bearer",
            "scope":"read","expires_at_ms":4_102_444_800_000_u64,"saved_at_ms":1,
            "client_id":"registered","token_auth_method":"none",
            "token_endpoint":"https://auth.example.test/token",
            "authorization_server":"https://auth.example.test",
            "resource":"https://mcp.example.test/mcp",
            "server_origin":"https://mcp.example.test"})
    }

    #[test]
    fn a_vis_token_file_keeps_its_sign_in() {
        let def = def(json!({}));
        let row = adopt_vis_row(vis_row(), Some(&def));
        assert!(matches_token(&row, Some(&def)), "{row}");
        assert_eq!(row["access_token"], "vis-access");
        assert_eq!(row["issuer"], "https://auth.example.test");
        assert_eq!(row["refresh_token"], "vis-refresh");
        assert_eq!(row["expires_at"], 4_102_444_800_000_u64);
        assert_eq!(row["saved_at"], 1);
        assert!(row.get("expires_at_ms").is_none() && row.get("saved_at_ms").is_none());
        let configured = self::def(json!({"client_id":"registered"}));
        assert!(matches_token(
            &adopt_vis_row(vis_row(), Some(&configured)),
            Some(&configured)
        ));
    }

    #[test]
    fn a_vis_token_for_another_origin_or_of_another_type_stays_unused() {
        let def = def(json!({}));
        let mut moved = vis_row();
        moved["server_origin"] = "https://old.example.test".into();
        assert!(!matches_token(
            &adopt_vis_row(moved, Some(&def)),
            Some(&def)
        ));
        let mut other = vis_row();
        other["token_type"] = "mac".into();
        assert!(!matches_token(
            &adopt_vis_row(other, Some(&def)),
            Some(&def)
        ));
        let ours = json!({"access_token":"a","server_url":"https://mcp.example.test/mcp"});
        assert_eq!(adopt_vis_row(ours.clone(), Some(&def)), ours);
        let mut earlier = ours.clone();
        earlier["expires_at_ms"] = 7.into();
        let mut renamed = ours;
        renamed["expires_at"] = 7.into();
        assert_eq!(adopt_vis_row(earlier, Some(&def)), renamed);
    }
}
