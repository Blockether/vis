//! Native MCP sign-in and token exchange. Never send tokens across resources.

use hyper::Uri;
use serde::{
    Deserialize as _, Serialize,
    de::{
        DeserializeOwned,
        value::{Error, MapDeserializer},
    },
};
use serde_json::Value;
use shapes::{
    Callback, Client, ClientAuth, Earlier, Registration, ResourceMeta, ServerMeta, SignIn,
    TokenAnswer,
};
use std::{
    collections::BTreeMap,
    future::poll_fn,
    io,
    path::PathBuf,
    sync::{Arc, Weak},
    time::Duration,
};
use tokio::{net::TcpListener, task::JoinHandle, time::timeout};
use vis_codec::{
    etag::{hex, json_sha256},
    lock::Lock,
};
use vis_contract::{
    config::{McpAuth, McpClientDocument},
    mcp::{
        McpAuthCancelled, McpAuthFlow, McpAuthKind, McpAuthStatus, McpCallbackMode, McpTokenStatus,
    },
};
use vis_gateway_core::{
    ApiError,
    mcp::{
        Definition, fault,
        oauth::{self, Action, Answer, Pending},
    },
    store::SettingOwner,
};
use vis_llm_providers::ports::{BoxFuture, Header, Headers, HttpPort, HttpRequest, Method};
use vis_mcp::challenge_param;

mod dpop;
#[cfg(test)]
mod flows;
mod grant;
mod shapes;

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
struct Raw {
    status: u16,
    nonce: Option<String>,
    data: Vec<u8>,
}

/// One answer of a token endpoint. A body that is not JSON is `None`.
struct Reply {
    status: u16,
    answer: Option<TokenAnswer>,
}

/// What the metadata of an MCP server and of its authorization server says.
struct Found {
    issuer: String,
    /// The resource that a token is for.
    audience: String,
    resource: ResourceMeta,
    server: ServerMeta,
}

struct Flow {
    owner: SettingOwner,
    /// What the token file gets beside the token.
    sign_in: SignIn,
    client_secret: Option<String>,
    need_issuer: bool,
    /// The key of a DPoP-bound token, when the sign-in asks for one.
    dpop: Option<dpop::Key>,
    proof: Option<Pending>,
    row: McpAuthFlow,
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

/// A remote server that can sign in. Its name is canonical and its URL is safe.
struct Target {
    url: String,
    auth: McpAuth,
    /// The definition has its own `Authorization` header.
    has_header: bool,
}

impl Target {
    fn of(def: &Definition) -> Result<Self, ApiError> {
        let is_canonical =
            vis_gateway_core::mcp::canonical_name(&def.name).as_ref() == Some(&def.name);
        let remote = def.spec.remote();
        let remote = remote.filter(|remote| is_canonical && protected(&remote.url).is_some());
        let remote = remote.ok_or_else(|| refuse("invalid server URL"))?;
        let mut headers = remote.headers.iter().flatten();
        Ok(Self {
            url: remote.url.clone(),
            auth: remote.auth.clone().unwrap_or_default(),
            has_header: headers.any(|(key, _)| Header::named(key) == Some(Header::Authorization)),
        })
    }

    /// The client secret, when it may go to `endpoint` of `issuer`.
    fn secret(&self, issuer: &str, endpoint: &str) -> Result<Option<&str>, ApiError> {
        let Some(secret) = self.auth.client_secret.as_deref() else {
            return Ok(None);
        };
        let expected = self.auth.issuer.as_ref();
        let is_issuer =
            expected.map_or_else(|| same_origin(&self.url, issuer), |name| name == issuer);
        (is_issuer
            && same_origin(issuer, endpoint)
            && self.auth.client_id.is_some()
            && !secret.contains("${"))
        .then_some(Some(secret))
        .ok_or_else(|| refuse("client credentials need a configured client and issuer"))
    }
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
fn with_offline_access(scope: String, server: &ServerMeta) -> String {
    let is_listed = server
        .scopes_supported
        .iter()
        .any(|s| s == "offline_access");
    if is_listed && !scope.split_whitespace().any(|s| s == "offline_access") {
        format!("{scope} offline_access")
    } else {
        scope
    }
}

/// Whether the sign-in asks for a DPoP-bound token. `auth.dpop` decides when it is
/// set. Else the MCP server must ask for DPoP, in its challenge or its metadata,
/// and the authorization server must accept ES256 proofs.
fn wants_dpop(auth: &McpAuth, challenge: Option<&str>, found: &Found) -> bool {
    if let Some(configured) = auth.dpop {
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
    let algorithms = &found.server.dpop_signing_alg_values_supported;
    algorithms.iter().any(|name| name == "ES256")
        && (asked
            || found.resource.dpop_bound_access_tokens_required == Some(true)
            || !found.resource.dpop_signing_alg_values_supported.is_empty())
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

async fn blocking<T: Send + 'static>(
    work: impl FnOnce() -> io::Result<T> + Send + 'static,
) -> io::Result<T> {
    crate::host::spawn_blocking(work)
        .await
        .map_err(io::Error::other)?
}

/// Read a file of the token folder.
pub(super) async fn read_vault<T: DeserializeOwned + Send + 'static>(
    path: PathBuf,
) -> io::Result<T> {
    blocking(move || {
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
        serde_json::from_slice(&bytes).map_err(Into::into)
    })
    .await
}

pub(super) async fn save_vault(path: PathBuf, row: &impl Serialize) -> io::Result<()> {
    let bytes = vis_codec::json::to_vec(row)?;
    blocking(move || {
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
        crate::discovery::write_atomic(&path, &bytes)
    })
    .await
}

async fn remove_vault(path: PathBuf) -> io::Result<()> {
    blocking(move || match std::fs::remove_file(path) {
        Err(e) if e.kind() == io::ErrorKind::NotFound => Ok(()),
        outcome => outcome,
    })
    .await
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

    /// Send one request and read its answer of any status.
    #[inline(never)]
    fn fetch<'a>(
        &'a self,
        method: Method,
        url: &'a str,
        headers: Headers,
        body: Vec<u8>,
    ) -> BoxFuture<'a, Result<Raw, ApiError>> {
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
                let nonce = response
                    .headers
                    .get(Header::DpopNonce)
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
                Ok(Raw {
                    status: response.status,
                    nonce,
                    data,
                })
            })
            .await
            .map_err(|_| refuse("the endpoint timed out"))?
        })
    }

    /// The JSON answer of an endpoint, or `None` when the endpoint does not exist.
    async fn request<T: DeserializeOwned>(
        &self,
        method: Method,
        url: &str,
        headers: Headers,
        body: Vec<u8>,
    ) -> Result<Option<T>, ApiError> {
        let is_post = method == Method::Post;
        let reply = self.fetch(method, url, headers, body).await?;
        match reply.status {
            404 => return Ok(None),
            200 => {}
            201 if is_post => {}
            _ => return Err(refuse("the endpoint refused the request")),
        }
        serde_json::from_slice(&reply.data)
            .map(Some)
            .map_err(|_| refuse("invalid endpoint reply"))
    }

    async fn get<T: DeserializeOwned>(&self, url: &str) -> Result<Option<T>, ApiError> {
        let accept = Headers::from([(Header::Accept, "application/json".into())]);
        self.request(Method::Get, url, accept, vec![]).await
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
            sent.insert(Header::ContentType, "application/x-www-form-urlencoded");
            sent.insert(Header::Accept, "application/json");
            if let Some(key) = key {
                let nonce = self.nonces.lock().get(endpoint).cloned();
                let proof = key
                    .proof("POST", endpoint, None, nonce.as_deref(), now())
                    .ok_or_else(|| refuse("cannot make a proof"))?;
                sent.insert(Header::Dpop, proof);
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
            let answer: Option<TokenAnswer> = serde_json::from_slice(&reply.data).ok();
            let error = answer.as_ref().and_then(|answer| answer.error.as_deref());
            let wants_nonce = error == Some("use_dpop_nonce");
            if key.is_some() && wants_nonce && reply.nonce.is_some() && !retried {
                retried = true;
                continue;
            }
            return Ok(Reply {
                status: reply.status,
                answer,
            });
        }
    }

    /// Read the metadata of the MCP server at `url`, then of its authorization server.
    async fn metadata(&self, url: &str, hint: Option<String>) -> Result<Found, ApiError> {
        let (_, origin) = protected(url).ok_or_else(|| refuse("invalid resource URL"))?;
        let suffix = "oauth-protected-resource";
        let path = well_known(url, suffix).ok_or_else(|| refuse("invalid resource URL"))?;
        let host = format!("{origin}/.well-known/{suffix}");
        let hint = hint.filter(|hint| {
            protected(hint).is_some_and(|(_, base)| origin.eq_ignore_ascii_case(&base))
        });
        let mut resource: Option<ResourceMeta> = None;
        for candidate in hint.as_deref().into_iter().chain([path.as_str(), &host]) {
            resource = self.get(candidate).await?;
            if resource.is_some() {
                break;
            }
        }
        let mut resource = resource.ok_or_else(|| refuse("no protected resource metadata"))?;
        let audience = resource
            .resource
            .take()
            .filter(|value| same_resource(url, value))
            .ok_or_else(|| refuse("resource metadata names another server"))?;
        let mut issuers = std::mem::take(&mut resource.authorization_servers).into_iter();
        let issuer = issuers
            .next()
            .ok_or_else(|| refuse("no authorization server"))?;
        let meta = well_known(&issuer, "oauth-authorization-server")
            .ok_or_else(|| refuse("invalid issuer URL"))?;
        let server: ServerMeta = self
            .get(&meta)
            .await?
            .ok_or_else(|| refuse("no authorization metadata"))?;
        if server.issuer.as_ref() != Some(&issuer) {
            return Err(refuse("metadata names another issuer"));
        }
        Ok(Found {
            issuer,
            audience,
            resource,
            server,
        })
    }

    /// The scope to ask for: the configured scope, then the scope that the server
    /// asked for, then each scope of the resource. A step-up keeps what the last
    /// sign-in at this authorization server asked for.
    async fn scope(
        &self,
        owner: &SettingOwner,
        name: &str,
        target: &Target,
        challenge: Option<&str>,
        found: &Found,
    ) -> Option<String> {
        if let Some(scope) = &target.auth.scope {
            return Some(scope.clone());
        }
        let all = &found.resource.scopes_supported;
        let asked = challenge
            .and_then(|c| challenge_param(c, "scope"))
            .or_else(|| (!all.is_empty()).then(|| all.join(" ")))?;
        let error = challenge.and_then(|c| challenge_param(c, "error"));
        let saved = if error.as_deref() == Some("insufficient_scope") {
            self.saved(owner, name, Some(target)).await.ok()
        } else {
            None
        };
        let saved = saved.filter(|row| row.issuer.as_ref() == Some(&found.issuer));
        let previous = saved.and_then(|row| row.requested_scope);
        Some(with_offline_access(
            with_previous(&asked, previous.as_deref()),
            &found.server,
        ))
    }

    /// Whether the Client ID Metadata Document of Vis is what an authorization
    /// server reads for a sign-in that returns to `redirect`: it is there, it names
    /// its own URL as `client_id` and it lists the redirect.
    async fn published(&self, redirect: &str) -> bool {
        let Ok(Some(document)) = self.get::<Client>(CLIENT_DOCUMENT).await else {
            return false;
        };
        let bare = without_loopback_port(redirect);
        document.client_id.as_deref() == Some(CLIENT_DOCUMENT)
            && document
                .redirect_uris
                .iter()
                .any(|uri| *uri == redirect || *uri == bare)
    }

    /// Register a client that returns to `redirect` (RFC 7591).
    async fn register(
        &self,
        target: &Target,
        found: &Found,
        redirect: &str,
        scope: Option<&str>,
    ) -> Result<String, ApiError> {
        let has_origin = |url: &String| same_origin(url, &found.issuer);
        let endpoint = found
            .server
            .registration_endpoint
            .as_ref()
            .filter(|url| {
                has_origin(url) && found.server.token_endpoint.as_ref().is_some_and(has_origin)
            })
            .ok_or_else(|| refuse("set auth.client_id or publish a registration endpoint"))?;
        let body = crate::json_text(&Registration {
            client_name: target.auth.client_name.as_deref().unwrap_or("Claude Code"),
            application_type: "native",
            redirect_uris: [redirect],
            grant_types: ["authorization_code", "refresh_token"],
            response_types: ["code"],
            token_endpoint_auth_method: "none",
            scope,
        });
        let json = Headers::from([(Header::ContentType, "application/json".into())]);
        self.request::<Client>(Method::Post, endpoint, json, body.into_bytes())
            .await?
            .ok_or_else(|| refuse("no registration endpoint"))?
            .client_id
            .filter(|id| id.len() <= 2048)
            .ok_or_else(|| refuse("registration did not return a client ID"))
    }

    /// The client of a sign-in: the configured one, a client document or a new registration.
    async fn client(
        &self,
        target: &Target,
        found: &Found,
        redirect: &str,
        scope: Option<&str>,
    ) -> Result<String, ApiError> {
        if let Some(client) = &target.auth.client_id {
            return Ok(client.clone());
        }
        if found.server.client_id_metadata_document_supported == Some(true) {
            match &target.auth.client_metadata_url {
                Some(McpClientDocument::Url(url)) => return Ok(url.clone()),
                Some(McpClientDocument::Is(false)) => {}
                Some(McpClientDocument::Is(true)) | None => {
                    if self.published(redirect).await {
                        return Ok(CLIENT_DOCUMENT.into());
                    }
                }
            }
        }
        self.register(target, found, redirect, scope).await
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
            let key = json_sha256(&(super::credential_scope(owner), name));
            format!("{}.scoped.json", hex(&key))
        };
        self.home.join("mcp-tokens").join(file)
    }

    /// The token file of this owner.
    async fn saved(
        &self,
        owner: &SettingOwner,
        name: &str,
        target: Option<&Target>,
    ) -> io::Result<SignIn> {
        let row = read_vault(self.path(owner, name)).await?;
        Ok(SignIn::read(row, target))
    }

    /// The saved sign-in. Vis keeps the sign-in of a project server in
    /// `<name>.json` too; read it when this owner has none. `belongs_to` then
    /// keeps the token to the server origin of the sign-in, and a refresh saves it
    /// under this owner.
    async fn stored(
        &self,
        owner: &SettingOwner,
        name: &str,
        target: Option<&Target>,
    ) -> Option<SignIn> {
        let own = self.saved(owner, name, target).await;
        if own.is_ok() || *owner == SettingOwner::Global {
            return own.ok();
        }
        self.saved(&SettingOwner::Global, name, target).await.ok()
    }

    pub(super) fn owner(&self, id: &str) -> Option<SettingOwner> {
        self.flows.lock().get(id).map(|flow| flow.owner.clone())
    }

    async fn save(&self, owner: &SettingOwner, name: &str, row: &SignIn) -> Result<(), ApiError> {
        save_vault(self.path(owner, name), row)
            .await
            .map_err(|_| refuse("cannot save credentials"))
    }

    pub(super) async fn status(
        &self,
        owner: &SettingOwner,
        name: &str,
        def: Option<&Definition>,
    ) -> McpTokenStatus {
        let Ok(target) = def.map(Target::of).transpose() else {
            return oauth::signed_out(name);
        };
        let row = self.stored(owner, name, target.as_ref()).await;
        let is_own = |row: &SignIn| target.as_ref().is_none_or(|target| row.belongs_to(target));
        let Some(row) = row.filter(is_own) else {
            return oauth::signed_out(name);
        };
        McpTokenStatus {
            server: name.into(),
            is_authorized: row.access_token.is_some(),
            is_expired: row.expires_at.is_some_and(|at| at <= now()),
            has_refresh_token: row.refresh_token.is_some(),
            expires_at: row.expires_at,
            scope: row.scope,
        }
    }

    pub(super) async fn forget(&self, owner: &SettingOwner, name: &str) -> io::Result<()> {
        self.flows
            .lock()
            .retain(|_, f| f.row.server != name || &f.owner != owner);
        let _lock = self.refresh.lock().await;
        // An empty record of a project owner keeps a Vis sign-in in `<name>.json`
        // from coming back (see `stored`).
        let path = self.path(owner, name);
        if *owner == SettingOwner::Global {
            remove_vault(path).await
        } else {
            save_vault(path, &SignIn::default()).await
        }
    }

    pub(super) async fn start(
        self: &Arc<Self>,
        owner: SettingOwner,
        def: Definition,
        mode: McpCallbackMode,
        transport: &vis_mcp::HttpMcp,
    ) -> Result<McpAuthFlow, ApiError> {
        let target = Target::of(&def)?;
        if let Some(grant) = target.auth.grant {
            return Err(fault(
                400,
                "mcp/oauth-failed",
                format!(
                    "MCP server '{}' signs in without a browser: its `auth.grant` is {}.",
                    def.name,
                    grant.wire()
                ),
            ));
        }
        let expected_port = target
            .auth
            .callback_port
            .map(u16::try_from)
            .transpose()
            .map_err(|_| refuse("invalid callback port"))?;
        // The live challenge names the scope to ask for. A refusal for too little
        // scope (step-up) stays the challenge after the probe below.
        let earlier = transport
            .challenge(&target.url)
            .filter(|c| challenge_param(c, "error").as_deref() == Some("insufficient_scope"));
        let hint = match timeout(Duration::from_secs(8), transport.connect(&def)).await {
            Ok(Ok(connection)) => {
                let hint = connection.resource_metadata();
                let _ = connection.close().await;
                hint
            }
            _ => None,
        };
        let challenge = earlier.or_else(|| transport.challenge(&target.url));
        let found = self.metadata(&target.url, hint).await?;
        let authorize = found
            .server
            .authorization_endpoint
            .as_deref()
            .filter(|u| protected(u).is_some())
            .ok_or_else(|| refuse("invalid authorization endpoint"))?;
        let endpoint = found.token_endpoint()?;
        let client_secret = target.secret(&found.issuer, endpoint)?;
        let scope = self
            .scope(&owner, &def.name, &target, challenge.as_deref(), &found)
            .await;
        let dpop = if wants_dpop(&target.auth, challenge.as_deref(), &found) {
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
            McpCallbackMode::Loopback => Some(
                TcpListener::bind((std::net::Ipv4Addr::LOCALHOST, expected_port.unwrap_or(0)))
                    .await
                    .map_err(|_| refuse("the callback port is in use"))?,
            ),
            McpCallbackMode::App => None,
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
        let client = self
            .client(&target, &found, &redirect, scope.as_deref())
            .await?;
        let challenge = proof.challenge();
        let mut params = vec![
            ("response_type", "code"),
            ("client_id", client.as_str()),
            ("redirect_uri", &redirect),
            ("state", proof.state()),
            ("code_challenge", &challenge),
            ("code_challenge_method", "S256"),
            ("resource", &found.audience),
        ];
        if let Some(scope) = &scope {
            params.push(("scope", scope));
        }
        let sep = if authorize.contains('?') { '&' } else { '?' };
        let row = McpAuthFlow {
            flow_id: id.clone(),
            server: def.name,
            kind: McpAuthKind::Pkce,
            url: format!("{authorize}{sep}{}", form(&params)),
            redirect_uri: redirect,
            callback_mode: mode,
            expires_at,
            status: McpAuthStatus::Pending,
            error: None,
        };
        let flow = Flow {
            owner,
            client_secret: client_secret.map(str::to_owned),
            need_issuer: found.server.authorization_response_iss_parameter_supported == Some(true),
            dpop,
            proof: Some(proof),
            row: row.clone(),
            socket: None,
            sign_in: SignIn {
                client_id: Some(client),
                dynamic_client: target.auth.client_id.is_none(),
                token_auth_method: Some(client_auth_method(&found.server, client_secret)),
                token_endpoint: Some(endpoint.into()),
                server_url: Some(target.url.clone()),
                resource: Some(found.audience.clone()),
                issuer: Some(found.issuer.clone()),
                requested_scope: scope.clone(),
                scope,
                ..SignIn::default()
            },
        };
        self.hold(id, flow, listener)?;
        Ok(row)
    }

    /// Keep `flow` until its answer comes. It replaces an earlier flow of the same server.
    fn hold(
        self: &Arc<Self>,
        id: String,
        mut flow: Flow,
        listener: Option<TcpListener>,
    ) -> Result<(), ApiError> {
        let mut flows = self.flows.lock();
        flows.retain(|_, other| {
            (other.row.server != flow.row.server || other.owner != flow.owner)
                && other.row.expires_at > now()
        });
        if flows.len() >= 32 {
            return Err(refuse("too many sign-in requests"));
        }
        // The task looks up its flow under this lock, so it finds the flow.
        flow.socket = listener.map(|socket| {
            let redirect = flow.row.redirect_uri.clone();
            tokio::spawn(callback(Arc::downgrade(self), id.clone(), redirect, socket))
        });
        flows.insert(id, flow);
        Ok(())
    }

    pub(super) async fn action(&self, id: &str, action: Action) -> Result<Answer, ApiError> {
        match action {
            Action::Cancel => {
                self.flows.lock().remove(id);
                Ok(Answer::Cancelled(McpAuthCancelled {
                    flow_id: id.into(),
                    is_cancelled: true,
                }))
            }
            Action::Poll => self
                .flows
                .lock()
                .get(id)
                .filter(|flow| flow.row.expires_at > now())
                .map(|flow| Answer::Flow(flow.row.clone()))
                .ok_or_else(oauth::not_found),
            Action::Complete(input) => self.complete(id, &input).await.map(Answer::Flow),
        }
    }

    #[inline(never)]
    fn complete<'a>(
        &'a self,
        id: &'a str,
        input: &'a str,
    ) -> BoxFuture<'a, Result<McpAuthFlow, ApiError>> {
        Box::pin(async move {
            let (code, verifier, owner, previous, row, secret, key) = {
                let mut flows = self.flows.lock();
                let flow = flows.get_mut(id).ok_or_else(oauth::not_found)?;
                let proof = flow.proof.as_ref().ok_or_else(oauth::not_found)?;
                let (code, state) = flow.callback(input, proof.mode)?;
                if (state.is_some() || proof.mode == McpCallbackMode::App)
                    && !proof.matches(state.as_deref())
                {
                    return Err(refuse("state does not match"));
                }
                let verifier = flow
                    .proof
                    .take()
                    .ok_or_else(oauth::not_found)?
                    .claim(now(), state.as_deref())?;
                (
                    code,
                    verifier,
                    flow.owner.clone(),
                    flow.sign_in.clone(),
                    flow.row.clone(),
                    flow.client_secret.take(),
                    flow.dpop.take(),
                )
            };
            let locked = self.refresh.lock().await;
            let token = self
                .exchange(
                    &previous,
                    &[
                        ("grant_type", "authorization_code"),
                        ("code", &code),
                        ("redirect_uri", &row.redirect_uri),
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
                Ok(sign_in) => self.save(&owner, &row.server, &sign_in).await.map_err(|e| (Box::new(e), "Vis could not save your credentials. Check file permissions and try again.")),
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
        previous: &SignIn,
        extra: &[(&str, &str)],
        secret: Option<&str>,
        key: Option<&dpop::Key>,
    ) -> Result<SignIn, (Box<ApiError>, &'static str)> {
        let config = |e| (Box::new(e), "Check the MCP client settings in Vis.");
        let missing = |what| config(refuse(what));
        let client = previous.client_id.as_deref();
        let client = client.ok_or_else(|| missing("missing client id"))?;
        let endpoint = previous.token_endpoint.as_deref();
        let endpoint = endpoint.ok_or_else(|| missing("missing token endpoint"))?;
        let mut fields = extra.to_vec();
        if let Some(resource) = &previous.resource {
            fields.push(("resource", resource));
        }
        let mut headers = Headers::new();
        let method = previous.token_auth_method.unwrap_or(ClientAuth::None);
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
        let error = reply
            .answer
            .as_ref()
            .and_then(|answer| answer.error.as_deref());
        let hint = match error {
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
        token_answer(reply)
            .and_then(|token| signed_in(previous, token, key))
            .map_err(|e| (Box::new(e), hint))
    }

    #[inline(never)]
    pub(super) fn bearer<'a>(
        &'a self,
        owner: &'a SettingOwner,
        def: &'a Definition,
        stale: Option<&'a str>,
    ) -> BoxFuture<'a, Option<String>> {
        Box::pin(async move {
            let target = Target::of(def).ok().filter(|target| !target.has_header)?;
            let _locked = self.refresh.lock().await;
            let row = self.stored(owner, &def.name, Some(&target)).await?;
            let is_for = |resource: &String| same_resource(&target.url, resource);
            if !row.belongs_to(&target) || !row.resource.as_ref().is_some_and(is_for) {
                return None;
            }
            let access = row.access_token.as_deref().filter(|s| bearer(s))?;
            if stale != Some(access) && row.expires_at.is_none_or(|at| at > now() + 60_000) {
                return Some(access.into());
            }
            let refresh = row.refresh_token.as_deref()?;
            let secret = if target.auth.client_secret.is_some() {
                target
                    .secret(row.issuer.as_deref()?, row.token_endpoint.as_deref()?)
                    .ok()?
            } else {
                None
            };
            let key = row.dpop.as_ref().and_then(dpop::Key::from_row);
            let updated = self
                .exchange(
                    &row,
                    &[("grant_type", "refresh_token"), ("refresh_token", refresh)],
                    secret,
                    key.as_ref(),
                )
                .await
                .ok()?;
            self.save(owner, &def.name, &updated).await.ok()?;
            updated.access_token
        })
    }
}

/// Add the client ID and the secret for the token endpoint `method` (RFC 6749
/// section 2.3.1).
fn client_auth<'a>(
    method: ClientAuth,
    client: &'a str,
    secret: Option<&'a str>,
    fields: &mut Vec<(&str, &'a str)>,
    headers: &mut Headers,
) -> Result<(), ApiError> {
    fields.push(("client_id", client));
    match (method, secret) {
        (ClientAuth::None, None) => {}
        (ClientAuth::ClientSecretBasic, Some(secret)) => {
            let credentials = format!("{}:{}", encode(client), encode(secret));
            headers.insert(
                Header::Authorization,
                format!(
                    "Basic {}",
                    vis_contract::base64::base64_encode(credentials.as_bytes())
                ),
            );
        }
        (ClientAuth::ClientSecretPost, Some(secret)) => fields.push(("client_secret", secret)),
        (ClientAuth::None, Some(_))
        | (ClientAuth::ClientSecretBasic | ClientAuth::ClientSecretPost, None) => {
            return Err(refuse("client authentication is not available"));
        }
    }
    Ok(())
}

/// How a client with `secret` authenticates at the token endpoint of `meta`. A
/// client without a secret is public: `none`. A client with a secret uses
/// `client_secret_basic`, unless the server lists only `client_secret_post`.
fn client_auth_method(server: &ServerMeta, secret: Option<&str>) -> ClientAuth {
    let methods = &server.token_endpoint_auth_methods_supported;
    let has = |method: &str| methods.iter().any(|name| name == method);
    if secret.is_none() {
        ClientAuth::None
    } else if has("client_secret_post") && !has("client_secret_basic") {
        ClientAuth::ClientSecretPost
    } else {
        ClientAuth::ClientSecretBasic
    }
}

impl Found {
    fn token_endpoint(&self) -> Result<&str, ApiError> {
        self.server
            .token_endpoint
            .as_deref()
            .filter(|url| protected(url).is_some())
            .ok_or_else(|| refuse("invalid token endpoint"))
    }
}

/// The error code of a refusal, as the end of a sentence.
fn error_code(answer: Option<&TokenAnswer>) -> String {
    answer
        .and_then(|answer| answer.error.as_deref())
        .filter(|error| error.len() <= 64 && error.bytes().all(|b| b.is_ascii_graphic()))
        .map(|error| format!(" ({error})"))
        .unwrap_or_default()
}

fn token_answer(reply: Reply) -> Result<TokenAnswer, ApiError> {
    match reply.answer {
        Some(answer) if reply.status < 400 => Ok(answer),
        answer => Err(refuse(&format!(
            "the token endpoint answered HTTP {}{}",
            reply.status,
            error_code(answer.as_ref())
        ))),
    }
}

/// `previous` with the new token. A DPoP-bound token keeps the key that made its proofs.
fn signed_in(
    previous: &SignIn,
    token: TokenAnswer,
    key: Option<&dpop::Key>,
) -> Result<SignIn, ApiError> {
    let access = token.access_token.filter(|token| bearer(token));
    let access = access.ok_or_else(|| refuse("missing access token"))?;
    let kind = token.token_type.as_deref().unwrap_or("Bearer");
    let key = key.filter(|_| kind.eq_ignore_ascii_case("DPoP"));
    if key.is_none() && !kind.eq_ignore_ascii_case("Bearer") {
        return Err(refuse("unsupported token type"));
    }
    let expires_in = token.expires_in.map(|seconds| seconds.saturating_mul(1000));
    Ok(SignIn {
        access_token: Some(access),
        token_type: Some(if key.is_some() { "DPoP" } else { "Bearer" }.into()),
        expires_at: expires_in.map(|ms| now().saturating_add(ms)),
        dpop: key.map(dpop::Key::to_row),
        scope: token.scope.or_else(|| previous.scope.clone()),
        refresh_token: token
            .refresh_token
            .or_else(|| previous.refresh_token.clone()),
        ..previous.clone()
    })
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
        let target = Target::of(def).ok();
        let Ok(row) = self.saved(owner, &def.name, target.as_ref()).await else {
            return Binding::Bearer;
        };
        if !row.is_bound() && row.dpop.is_none() {
            return Binding::Bearer;
        }
        if row.access_token.as_deref() != Some(access) {
            return Binding::Broken;
        }
        let Some(key) = row.dpop.as_ref().and_then(dpop::Key::from_row) else {
            return Binding::Broken;
        };
        let token = access.to_owned();
        Binding::Bound(Arc::new(move |method, url, nonce| {
            key.proof(method, url, Some(&token), nonce, now())
        }))
    }
}

impl SignIn {
    /// Read a token file, also one that an earlier Vis version wrote, so a sign-in
    /// survives the upgrade. That version writes `token`, `authorization_server` and
    /// `server_origin`, and binds the token to the origin of the server. A DPoP-bound
    /// token keeps its key under `dpop`. Tokens of another type stay unused. Earlier rows
    /// name their instants `*_at_ms`; the next save writes them as `*_at`.
    fn read(row: Value, target: Option<&Target>) -> Self {
        let earlier = Earlier::deserialize(&row).unwrap_or_default();
        let mut row: Self = serde_json::from_value(row).unwrap_or_default();
        row.expires_at = row.expires_at.or(earlier.expires_at_ms);
        row.saved_at = row.saved_at.or(earlier.saved_at_ms);
        let is_usable = match row.token_type.as_deref() {
            Some(kind) if !kind.eq_ignore_ascii_case("Bearer") => {
                row.is_bound() && row.dpop.is_some()
            }
            Some(_) | None => true,
        };
        if row.access_token.is_some() || !is_usable || earlier.token.is_none() {
            return row;
        }
        let saved = earlier.server_origin.as_ref().or(row.resource.as_ref());
        let server = target
            .map(|target| target.url.as_str())
            .filter(|server| saved.is_none_or(|saved| same_origin(server, saved)));
        if let Some(server) = server {
            row.server_url = Some(server.into());
            row.resource.get_or_insert_with(|| server.into());
        }
        row.access_token = earlier.token;
        row.issuer = earlier.authorization_server.or(row.issuer);
        row.dynamic_client = target.is_none_or(|target| target.auth.client_id.is_none());
        row
    }

    fn is_bound(&self) -> bool {
        self.token_type
            .as_ref()
            .is_some_and(|kind| kind.eq_ignore_ascii_case("DPoP"))
    }

    /// Whether the token is for this server, its authorization server and its client.
    fn belongs_to(&self, target: &Target) -> bool {
        let Target { url, auth, .. } = target;
        self.server_url.as_ref() == Some(url)
            && (auth.issuer.is_none() || self.issuer == auth.issuer)
            && self.is_of_client(auth)
    }

    fn is_of_client(&self, auth: &McpAuth) -> bool {
        // A token of a grant without a person belongs to that grant and client.
        if auth.grant.is_some() {
            return self.grant == auth.grant && self.client_id == auth.client_id;
        }
        self.grant.is_none()
            && self.client_id.is_some()
            && match &auth.client_id {
                Some(_) => !self.dynamic_client && self.client_id == auth.client_id,
                None => self.dynamic_client,
            }
    }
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
    ) -> Result<McpAuthFlow, ApiError> {
        if let Err((error, hint)) = result {
            self.row.status = McpAuthStatus::Error;
            self.row.error = Some(hint.into());
            return Err(*error);
        }
        self.row.status = McpAuthStatus::Ok;
        Ok(self.row.clone())
    }

    fn callback(
        &self,
        input: &str,
        mode: McpCallbackMode,
    ) -> Result<(String, Option<String>), ApiError> {
        let bad = || refuse("invalid callback");
        let input = input.trim();
        if input.len() > 8192 || input.contains('#') {
            return Err(bad());
        }
        if let Some((base, query)) = input.split_once('?') {
            if base != self.row.redirect_uri {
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
            let answer =
                Callback::deserialize(MapDeserializer::<_, Error>::new(fields.into_iter()));
            let answer = answer.map_err(|_| bad())?;
            if answer.error.is_some() {
                return Err(refuse("authorization was refused"));
            }
            let is_other = answer.iss.map_or(self.need_issuer, |issuer| {
                Some(issuer) != self.sign_in.issuer
            });
            if is_other {
                return Err(refuse("the callback names another issuer"));
            }
            if answer.code.is_empty() || answer.state.is_empty() {
                return Err(bad());
            }
            return Ok((answer.code, Some(answer.state)));
        }
        if mode == McpCallbackMode::Loopback && !input.is_empty() && !input.contains("://") {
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
                flow.row.error.clone().map(Outcome::Failed)
            })
        },
    )
    .await;
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;
    use vis_contract::config::McpServer;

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

    #[test]
    fn the_token_file_of_a_project_server_keeps_its_name() {
        let login = Login::new(Arc::new(NoHttp), "/home".into());
        let path = login.path(&SettingOwner::Project("p-1".into()), "docs");
        // The SHA-256 of `[["project","p-1"],"docs"]`.
        let hash = "50ccb0b9234d0945bf0a9edddd659fc8fae032857c6fcc0f5442ee3d2e7a0ec7";
        assert_eq!(
            path,
            PathBuf::from(format!("/home/mcp-tokens/{hash}.scoped.json"))
        );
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
        assert!(
            login
                .status(&project, "docs", Some(&def))
                .await
                .is_authorized
        );
        assert_eq!(
            login.bearer(&project, &def, None).await.as_deref(),
            Some("vis-access")
        );
        login.forget(&project, "docs").await.unwrap();
        assert!(
            !login
                .status(&project, "docs", Some(&def))
                .await
                .is_authorized
        );
        // The machine definition of the same name keeps its sign-in.
        assert!(
            login
                .status(&SettingOwner::Global, "docs", Some(&def))
                .await
                .is_authorized
        );
        std::fs::remove_dir_all(&home).unwrap();
    }

    fn def(auth: Value) -> Definition {
        Definition {
            name: "docs".into(),
            spec: McpServer::read(
                &json!({"transport":"streamable_http","url":"https://mcp.example.test/mcp","auth":auth}),
            )
            .unwrap(),
            managed: false,
        }
    }

    fn target(def: &Definition) -> Target {
        Target::of(def).unwrap()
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
        let sign_in = SignIn::read(vis_row(), Some(&target(&def)));
        assert!(sign_in.belongs_to(&target(&def)));
        let row = json!(sign_in);
        assert_eq!(row["access_token"], "vis-access");
        assert_eq!(row["issuer"], "https://auth.example.test");
        assert_eq!(row["refresh_token"], "vis-refresh");
        assert_eq!(row["expires_at"], 4_102_444_800_000_u64);
        assert_eq!(row["saved_at"], 1);
        assert!(row.get("expires_at_ms").is_none() && row.get("saved_at_ms").is_none());
        let configured = self::def(json!({"client_id":"registered"}));
        let configured = target(&configured);
        assert!(SignIn::read(vis_row(), Some(&configured)).belongs_to(&configured));
    }

    #[test]
    fn a_vis_token_for_another_origin_or_of_another_type_stays_unused() {
        let target = target(&def(json!({})));
        let mut moved = vis_row();
        moved["server_origin"] = "https://old.example.test".into();
        assert!(!SignIn::read(moved, Some(&target)).belongs_to(&target));
        let mut other = vis_row();
        other["token_type"] = "mac".into();
        assert!(!SignIn::read(other, Some(&target)).belongs_to(&target));
        let ours = json!({"access_token":"a","server_url":"https://mcp.example.test/mcp"});
        assert_eq!(json!(SignIn::read(ours.clone(), Some(&target))), ours);
        let mut earlier = ours.clone();
        earlier["expires_at_ms"] = 7.into();
        let mut renamed = ours;
        renamed["expires_at"] = 7.into();
        assert_eq!(json!(SignIn::read(earlier, Some(&target))), renamed);
    }
}
