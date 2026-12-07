//! Native MCP sign-in and token exchange. Never send tokens across resources.

use hyper::Uri;
use serde_json::{Value, json};
use std::{
    cell::RefCell,
    collections::BTreeMap,
    future::poll_fn,
    io,
    path::PathBuf,
    rc::{Rc, Weak},
    time::Duration,
};
use tokio::{net::TcpListener, task::JoinHandle, time::timeout};
use vis_core::{
    ApiError,
    mcp::{
        Definition, fault,
        oauth::{self, Action, CallbackMode, Pending},
    },
    store::SettingOwner,
};
use vis_providers::ports::{Headers, HttpPort, HttpRequest, LocalFuture, Method};

const APP: &str = "com.blockether.viscompanion://oauth/callback";
const FLOW_MS: u64 = 600_000;

pub(super) struct Login {
    http: Rc<dyn HttpPort>,
    home: PathBuf,
    flows: RefCell<BTreeMap<String, Flow>>,
    refresh: tokio::sync::Mutex<()>,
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
    if vis_core::mcp::canonical_name(&def.name).as_deref() != Some(def.name.as_str()) {
        return None;
    }
    def.spec["url"].as_str().filter(|u| protected(u).is_some())
}

impl Login {
    pub(super) fn new(http: Rc<dyn HttpPort>, home: PathBuf) -> Self {
        Self {
            http,
            home,
            flows: RefCell::default(),
            refresh: tokio::sync::Mutex::new(()),
        }
    }

    #[inline(never)]
    fn request<'a>(
        &'a self,
        method: Method,
        url: &'a str,
        headers: Headers,
        body: Vec<u8>,
    ) -> LocalFuture<'a, Result<Option<Value>, ApiError>> {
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
                if response.status == 404 {
                    response.abort.abort();
                    return Ok(None);
                }
                if response.status != 200 && !(method == Method::Post && response.status == 201) {
                    response.abort.abort();
                    return Err(refuse("the endpoint refused the request"));
                }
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
                let row =
                    serde_json::from_slice(&data).map_err(|_| refuse("invalid endpoint reply"))?;
                Ok(Some(row))
            })
            .await
            .map_err(|_| refuse("the endpoint timed out"))?
        })
    }

    async fn metadata(&self, url: &str, hint: Option<String>) -> Result<(Value, String), ApiError> {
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
            .ok_or_else(|| refuse("resource metadata names another server"))?;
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
        Ok((doc, audience.into()))
    }
}

impl Login {
    fn path(&self, owner: &SettingOwner, name: &str) -> PathBuf {
        debug_assert_eq!(vis_core::mcp::canonical_name(name).as_deref(), Some(name));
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

    pub(super) fn owner(&self, id: &str) -> Option<SettingOwner> {
        self.flows.borrow().get(id).map(|flow| flow.owner.clone())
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
        let Some(row) = vault(self.path(owner, name), Vault::Read)
            .await
            .ok()
            .map(|row| adopt_vis_row(row, def))
            .filter(|row| matches_token(row, def))
        else {
            return oauth::signed_out(name);
        };
        json!({"server":name,"is_authorized":text(&row,"access_token").is_some(),
               "is_expired":row["expires_at_ms"].as_u64().is_some_and(|at| at <= now()),
               "has_refresh_token":text(&row,"refresh_token").is_some(),
               "expires_at_ms":row["expires_at_ms"],"scope":row["scope"]})
    }

    pub(super) async fn forget(&self, owner: &SettingOwner, name: &str) -> io::Result<()> {
        self.flows
            .borrow_mut()
            .retain(|_, f| f.server != name || &f.owner != owner);
        let _lock = self.refresh.lock().await;
        vault(self.path(owner, name), Vault::Remove)
            .await
            .map(|_| ())
    }

    pub(super) async fn start(
        self: &Rc<Self>,
        owner: SettingOwner,
        def: Definition,
        mode: CallbackMode,
        transport: &vis_mcp_native::HttpMcp,
    ) -> Result<Value, ApiError> {
        let server_url = authorize_resource(&def).ok_or_else(|| refuse("invalid server URL"))?;
        let auth = &def.spec["auth"];
        if text(auth, "grant").is_some_and(|grant| grant != "authorization_code") {
            return Err(refuse("use a browser sign-in grant"));
        }
        let configured_client = text(auth, "client_id");
        let expected_port = auth["callback_port"]
            .as_u64()
            .map(u16::try_from)
            .transpose()
            .map_err(|_| refuse("invalid callback port"))?;
        let hint = match timeout(Duration::from_secs(8), transport.connect(&def)).await {
            Ok(Ok(connection)) => {
                let hint = connection.resource_metadata();
                let _ = connection.close().await;
                hint
            }
            _ => None,
        };
        let (meta, resource) = self.metadata(server_url, hint).await?;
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
        let methods = meta["token_endpoint_auth_methods_supported"].as_array();
        let token_auth_method = if client_secret.is_none() {
            "none"
        } else if methods.is_some_and(|m| {
            m.iter().any(|v| v == "client_secret_post")
                && !m.iter().any(|v| v == "client_secret_basic")
        }) {
            "client_secret_post"
        } else {
            "client_secret_basic"
        };
        let scope = text(auth, "scope");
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
        let client = if let Some(client) = configured_client {
            client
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
                         "expires_at_ms":expires_at,"status":"pending"});
        let socket = listener.map(|socket| {
            tokio::task::spawn_local(callback(
                Rc::downgrade(self),
                id.clone(),
                redirect.clone(),
                socket,
            ))
        });
        let mut flows = self.flows.borrow_mut();
        flows.retain(|_, f| {
            (f.server != def.name || f.owner != owner)
                && f.row["expires_at_ms"].as_u64().is_some_and(|at| at > now())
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
                self.flows.borrow_mut().remove(id);
                Ok(json!({"flow_id":id,"is_cancelled":true}))
            }
            Action::Poll => self
                .flows
                .borrow()
                .get(id)
                .filter(|f| f.row["expires_at_ms"].as_u64().is_some_and(|at| at > now()))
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
    ) -> LocalFuture<'a, Result<Value, ApiError>> {
        Box::pin(async move {
            let (code, verifier, owner, server, attrs, redirect, secret) = {
                let mut flows = self.flows.borrow_mut();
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
                "token_endpoint":flow.endpoint,"scope":flow.scope,"dynamic_client":flow.dynamic_client,
                "token_auth_method":flow.token_auth_method});
                (
                    code,
                    verifier,
                    flow.owner.clone(),
                    flow.server.clone(),
                    attrs,
                    flow.redirect.clone(),
                    flow.client_secret.take(),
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
                )
                .await;
            let present = self.flows.borrow().contains_key(id);
            let result = if present {
                match token {
                    Ok(row) => self.save(&owner, &server, row).await,
                    Err(e) => Err(e),
                }
            } else {
                return Err(oauth::not_found());
            };
            drop(locked);
            let mut flows = self.flows.borrow_mut();
            let flow = flows.get_mut(id).ok_or_else(oauth::not_found)?;
            flow.row["status"] = json!(if result.is_ok() { "ok" } else { "error" });
            if result.is_err() {
                flow.row["error"] = "MCP sign-in did not complete.".into();
            }
            result.map(|_| flow.row.clone())
        })
    }

    async fn exchange(
        &self,
        previous: &Value,
        extra: &[(&str, &str)],
        secret: Option<&str>,
    ) -> Result<Value, ApiError> {
        let client = text(previous, "client_id").ok_or_else(|| refuse("missing client id"))?;
        let endpoint =
            text(previous, "token_endpoint").ok_or_else(|| refuse("missing token endpoint"))?;
        let mut fields = extra.to_vec();
        fields.push(("client_id", client));
        if let Some(resource) = text(previous, "resource") {
            fields.push(("resource", resource));
        }
        let mut headers = Headers::from([(
            "content-type".into(),
            "application/x-www-form-urlencoded".into(),
        )]);
        match (
            text(previous, "token_auth_method").unwrap_or("none"),
            secret,
        ) {
            ("none", None) => {}
            ("client_secret_basic", Some(secret)) => {
                let credentials = format!("{}:{}", encode(client), encode(secret));
                let mut encoded = oauth::base64url(credentials.as_bytes())
                    .replace('-', "+")
                    .replace('_', "/");
                while !encoded.len().is_multiple_of(4) {
                    encoded.push('=');
                }
                headers.insert("authorization".into(), format!("Basic {encoded}"));
            }
            ("client_secret_post", Some(secret)) => fields.push(("client_secret", secret)),
            _ => return Err(refuse("client authentication is not available")),
        }
        let token = self
            .request(Method::Post, endpoint, headers, form(&fields).into_bytes())
            .await?
            .ok_or_else(|| refuse("no token endpoint"))?;
        let access = text(&token, "access_token")
            .filter(|token| bearer(token))
            .ok_or_else(|| refuse("missing access token"))?;
        if text(&token, "token_type").is_some_and(|kind| !kind.eq_ignore_ascii_case("Bearer")) {
            return Err(refuse("unsupported token type"));
        }
        let mut row = previous.clone();
        row["access_token"] = access.into();
        row["expires_at_ms"] = json!(
            token["expires_in"]
                .as_u64()
                .map(|sec| now().saturating_add(sec.saturating_mul(1000)))
        );
        for field in ["scope", "refresh_token"] {
            if let Some(value) = text(&token, field)
                && let Some(fields) = row.as_object_mut()
            {
                fields.insert(field.into(), value.into());
            }
        }
        Ok(row)
    }

    #[inline(never)]
    pub(super) fn bearer<'a>(
        &'a self,
        owner: &'a SettingOwner,
        def: &'a Definition,
        stale: Option<&'a str>,
    ) -> LocalFuture<'a, Option<String>> {
        Box::pin(async move {
            let resource = authorize_resource(def)?;
            if def.spec["headers"].as_object().is_some_and(|map| {
                map.keys()
                    .any(|key| key.eq_ignore_ascii_case("authorization"))
            }) {
                return None;
            }
            let _locked = self.refresh.lock().await;
            let row = adopt_vis_row(
                vault(self.path(owner, &def.name), Vault::Read).await.ok()?,
                Some(def),
            );
            if !matches_token(&row, Some(def))
                || !text(&row, "resource").is_some_and(|r| same_resource(resource, r))
            {
                return None;
            }
            let access = text(&row, "access_token").filter(|s| bearer(s))?;
            if stale != Some(access)
                && row["expires_at_ms"]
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
            let updated = self
                .exchange(
                    &row,
                    &[("grant_type", "refresh_token"), ("refresh_token", refresh)],
                    secret,
                )
                .await
                .ok()?;
            let value = text(&updated, "access_token")?.into();
            self.save(owner, &def.name, updated).await.ok()?;
            Some(value)
        })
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
/// upgrade. That version writes `token`, `authorization_server` and `server_origin`, and binds the
/// token to the origin of the server. Tokens bound to a DPoP key or of another
/// type stay unused. A row of this gateway does not change.
fn adopt_vis_row(mut row: Value, def: Option<&Definition>) -> Value {
    if row.get("access_token").is_some()
        || row.get("dpop").is_some_and(|v| !v.is_null())
        || text(&row, "token_type").is_some_and(|kind| !kind.eq_ignore_ascii_case("Bearer"))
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
            && text(row, "client_id").is_some_and(|client| {
                match text(&def.spec["auth"], "client_id") {
                    Some(configured) => row["dynamic_client"] != true && client == configured,
                    None => row["dynamic_client"] == true,
                }
            })
    })
}

fn bearer(value: &str) -> bool {
    !value.is_empty()
        && value.len() <= 8192
        && value
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || b"-._~+/=".contains(&b))
}

impl Flow {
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
    vis_providers_native::oauth_loopback::listen(
        listener,
        &redirect,
        Duration::from_millis(FLOW_MS),
        &|input| {
            let login = login.clone();
            let id = id.clone();
            Box::pin(async move {
                let login = login.upgrade()?;
                if login.complete(&id, &input).await.is_ok() {
                    Some(true)
                } else {
                    login
                        .flows
                        .borrow()
                        .get(&id)
                        .filter(|f| f.proof.is_some())
                        .map(|_| false)
                }
            })
        },
    )
    .await;
}

#[cfg(test)]
mod tests {
    use super::*;

    fn def(auth: Value) -> Definition {
        Definition {
            name: "docs".into(),
            spec: json!({"transport":"streamable_http","url":"https://mcp.example.test/mcp","auth":auth}),
            managed: false,
        }
    }

    /// The keys that an earlier Vis version writes to `mcp-tokens/<server>.json`.
    fn vis_row() -> Value {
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
        let configured = self::def(json!({"client_id":"registered"}));
        assert!(matches_token(
            &adopt_vis_row(vis_row(), Some(&configured)),
            Some(&configured)
        ));
    }

    #[test]
    fn a_vis_token_for_another_origin_or_a_dpop_key_stays_unused() {
        let def = def(json!({}));
        let mut moved = vis_row();
        moved["server_origin"] = "https://old.example.test".into();
        assert!(!matches_token(
            &adopt_vis_row(moved, Some(&def)),
            Some(&def)
        ));
        let mut bound = vis_row();
        bound["dpop"] = json!({"jwk":{"kty":"EC"}});
        assert!(!matches_token(
            &adopt_vis_row(bound, Some(&def)),
            Some(&def)
        ));
        let ours = json!({"access_token":"a","server_url":"https://mcp.example.test/mcp"});
        assert_eq!(adopt_vis_row(ours.clone(), Some(&def)), ours);
    }
}
