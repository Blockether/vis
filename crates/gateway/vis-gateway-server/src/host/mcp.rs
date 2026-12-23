//! Persistent MCP definitions and transport admission in the native gateway.

#[cfg(all(
    any(target_os = "macos", target_os = "linux"),
    any(target_arch = "aarch64", target_arch = "x86_64")
))]
mod process;
#[cfg(all(windows, any(target_arch = "x86_64", target_arch = "aarch64")))]
#[path = "mcp/process_windows.rs"]
mod process;

#[cfg(any(
    all(
        any(target_os = "macos", target_os = "linux"),
        any(target_arch = "aarch64", target_arch = "x86_64")
    ),
    all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
))]
pub(super) mod bindings;
#[cfg(any(
    all(
        any(target_os = "macos", target_os = "linux"),
        any(target_arch = "aarch64", target_arch = "x86_64")
    ),
    all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
))]
mod form;
#[cfg(any(
    all(
        any(target_os = "macos", target_os = "linux"),
        any(target_arch = "aarch64", target_arch = "x86_64")
    ),
    all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
))]
pub(super) mod resources;
#[cfg(any(
    all(
        any(target_os = "macos", target_os = "linux"),
        any(target_arch = "aarch64", target_arch = "x86_64")
    ),
    all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
))]
mod sampling;
#[cfg(any(
    all(
        any(target_os = "macos", target_os = "linux"),
        any(target_arch = "aarch64", target_arch = "x86_64")
    ),
    all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
))]
pub(super) use {
    form::{FormContext, session_roots},
    sampling::Model as SamplingModel,
};
mod favicon;
mod login;

use serde_json::{Value, json};
use std::{path::PathBuf, sync::Arc};
use vis_config::{Config, ConfigSources, Tier};
use vis_gateway_core::{
    ApiError,
    mcp::{self, Connection, Definition, Registry},
    ports::Clock,
    services::{ApiFuture, Configuration},
    store::{SettingOwner, Store},
};
use vis_llm_providers::ports::HttpPort;
use vis_mcp::HttpMcp;

struct Host {
    icons: favicon::Cache,
    configuration: Configuration,
    store: Arc<dyn Store>,
    http: HttpMcp,
    login: Arc<login::Login>,
    #[cfg(any(
        all(
            any(target_os = "macos", target_os = "linux"),
            any(target_arch = "aarch64", target_arch = "x86_64")
        ),
        all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
    ))]
    clock: Arc<dyn Clock>,
}

pub(super) fn registry(
    configuration: Configuration,
    store: Arc<dyn Store>,
    http: Arc<dyn HttpPort>,
    native_http: vis_llm::native::NativeHttp,
    clock: Arc<dyn Clock>,
) -> Registry {
    Registry::new(Arc::new(Host {
        icons: favicon::Cache::new(&configuration.paths.home, native_http),
        login: Arc::new(login::Login::new(
            http.clone(),
            PathBuf::from(&configuration.paths.home),
        )),
        configuration,
        store: store.clone(),
        http: HttpMcp::new(http, clock.clone())
            .with_spawner(Arc::new(crate::server::NativeSpawner)),
        #[cfg(any(
            all(
                any(target_os = "macos", target_os = "linux"),
                any(target_arch = "aarch64", target_arch = "x86_64")
            ),
            all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
        ))]
        clock,
    }))
    .with_scoped_store(store)
}

pub(super) fn supervise(registry: &Arc<Registry>) {
    let registry = Arc::downgrade(registry);
    crate::server::spawn_local(Box::pin(async move {
        // Connect at start, then check the pool every 30 seconds.
        loop {
            let Some(live) = registry.upgrade() else {
                break;
            };
            if let Err(error) = live.reconcile_global().await {
                glog!("Cannot reconcile MCP servers (status {}).", error.status);
            }
            drop(live);
            tokio::time::sleep(std::time::Duration::from_secs(30)).await;
        }
    }));
}

fn config_error() -> ApiError {
    mcp::fault(
        503,
        "mcp/config-unavailable",
        "Cannot use MCP configuration.",
    )
}

impl Host {
    async fn project_root(&self, id: String) -> Result<Option<String>, ApiError> {
        Ok(self.store.project_get(id).await?.and_then(|p| p.root))
    }

    async fn config(&self, owner: SettingOwner) -> Result<(Config, Tier), ApiError> {
        let mut paths = self.configuration.paths.clone();
        let tier = match owner {
            SettingOwner::Global => {
                paths.root = None;
                Tier::State
            }
            SettingOwner::Project(id) => {
                paths.root = self.project_root(id).await?;
                Tier::Overlay
            }
            SettingOwner::Session(_) => return Err(config_error()),
        };
        let config = Config::read(
            self.configuration.files.clone(),
            paths,
            ConfigSources::default(),
        )
        .await
        .map_err(|_| config_error())?;
        Ok((config, tier))
    }

    /// As Vis (`deep-interpolate`): replace each `${NAME}` in every string of the
    /// definition with the environment value. An unknown name stays as written.
    fn expand(&self, value: &mut Value) {
        match value {
            Value::String(text) => {
                if let Some(next) = interpolate(text, |name| self.configuration.files.env(name)) {
                    *text = next;
                }
            }
            Value::Array(items) => items.iter_mut().for_each(|v| self.expand(v)),
            Value::Object(fields) => fields.values_mut().for_each(|v| self.expand(v)),
            Value::Null | Value::Bool(_) | Value::Number(_) => {}
        }
    }

    /// Connect with the saved token `access`: as a bearer token, or with a DPoP
    /// proof for each request when the token is bound to a key.
    async fn connect_token(
        &self,
        owner: &SettingOwner,
        server: &Definition,
        access: &str,
    ) -> Result<Arc<dyn Connection>, ApiError> {
        match self.login.binding(owner, server, access).await {
            login::Binding::Bearer => self.http.connect_for(server, Some(access)).await,
            login::Binding::Bound(prover) => self.http.connect_bound(server, access, prover).await,
            login::Binding::Broken => self.http.connect(server).await,
        }
    }

    /// A new token from the grant without a person of `server`, if it has one.
    async fn machine_grant(&self, owner: &SettingOwner, server: &Definition) -> Option<String> {
        login::machine(server)?;
        self.login.grant(owner, server, &self.http).await.ok()
    }

    async fn resolve_client_secret(&self, owner: &SettingOwner, server: &mut Definition) {
        if *owner == SettingOwner::Global
            && let Some(auth) = server.spec.get_mut("auth").and_then(Value::as_object_mut)
        {
            for key in [
                "private_key",
                "assertion",
                "idp_client_secret",
                "idp_id_token",
            ] {
                if let Some(value) = auth.get_mut(key) {
                    self.expand(value);
                }
            }
        }
        if server.spec["auth"]["client_secret"].as_str().is_some() {
            return;
        }
        let Some(path) = self.secret_path(owner, &server.name, &server.spec) else {
            return;
        };
        if let Ok(row) = login::vault(path, login::Vault::Read).await
            && let Some(secret) = row["client_secret"].as_str()
        {
            server.spec["auth"]["client_secret"] = secret.into();
        }
    }

    fn secret_path(&self, owner: &SettingOwner, name: &str, spec: &Value) -> Option<PathBuf> {
        let url = spec["url"].as_str()?;
        let client = spec["auth"]["client_id"]
            .as_str()
            .filter(|s| !s.trim().is_empty())?;
        let scope = credential_scope(owner);
        let key = json!([scope, name, url, client, spec["auth"]["issuer"]]);
        let key = vis_codec::etag::sha256_hex(key.to_string().as_bytes());
        Some(
            PathBuf::from(&self.configuration.paths.home)
                .join("mcp-tokens")
                .join(format!("{key}.client-secret.json")),
        )
    }
}

/// The text with each `${NAME}` replaced by `lookup(NAME)`, or `None` when nothing
/// changed. NAME is `[A-Za-z_][A-Za-z0-9_]*`; an unknown name stays as written.
fn interpolate(text: &str, lookup: impl Fn(&str) -> Option<String>) -> Option<String> {
    let mut out = String::new();
    let mut rest = text;
    let mut changed = false;
    while let Some(start) = rest.find("${") {
        let (before, tail) = rest.split_at(start);
        out.push_str(before);
        let body = tail.get(2..).unwrap_or_default();
        let name_end = body.find('}');
        let name = name_end.and_then(|end| body.get(..end)).filter(|name| {
            let mut bytes = name.bytes();
            bytes
                .next()
                .is_some_and(|c| c.is_ascii_alphabetic() || c == b'_')
                && bytes.all(|c| c.is_ascii_alphanumeric() || c == b'_')
        });
        if let Some((name, value)) = name.and_then(|name| Some((name, lookup(name)?))) {
            out.push_str(&value);
            changed = true;
            rest = body.get(name.len().saturating_add(1)..).unwrap_or_default();
        } else {
            out.push_str("${");
            rest = body;
        }
    }
    out.push_str(rest);
    changed.then_some(out)
}

fn credential_scope(owner: &SettingOwner) -> [&str; 2] {
    match owner {
        SettingOwner::Global => ["global", ""],
        SettingOwner::Project(id) => ["project", id],
        SettingOwner::Session(id) => ["session", id],
    }
}

fn validate_token_name(name: &str) -> Result<(), ApiError> {
    (mcp::canonical_name(name).as_deref() == Some(name))
        .then_some(())
        .ok_or_else(mcp::unknown)
}

impl mcp::Host for Host {
    fn favicon(&self, url: &str, enabled: bool) -> (Option<String>, bool) {
        self.icons.lookup(url, enabled)
    }

    fn definitions(&self, owner: SettingOwner) -> ApiFuture<'_, Vec<Definition>> {
        Box::pin(async move {
            let (config, tier) = self.config(owner).await?;
            let raw = if tier == Tier::State {
                config.global_raw()
            } else {
                config.project_raw()
            };
            let managed = &config.layer(tier)["mcp"]["servers"];
            Ok(raw["mcp"]["servers"]
                .as_object()
                .into_iter()
                .flatten()
                .filter_map(|(name, spec)| {
                    let mut spec = spec.clone();
                    if spec["transport"] == "streamable-http" {
                        spec["transport"] = "streamable_http".into();
                    }
                    Some(Definition {
                        name: name.clone(),
                        spec: mcp::normalize_spec(&spec, None).ok()?,
                        managed: managed.get(name).is_some(),
                    })
                })
                .collect())
        })
    }

    fn write(&self, owner: SettingOwner, name: String, server: Option<Value>) -> ApiFuture<'_, ()> {
        Box::pin(async move {
            let (config, tier) = self.config(owner).await?;
            config
                .update(tier, move |raw| put_server(raw, name, server))
                .await
                .map_err(|e| match e {
                    vis_config::ConfigError::Conflict => {
                        mcp::fault(409, "settings-conflict", e.to_string())
                    }
                    _ => config_error(),
                })
        })
    }

    fn connect_for(
        &self,
        owner: SettingOwner,
        mut server: Definition,
    ) -> ApiFuture<'_, Arc<dyn Connection>> {
        Box::pin(async move {
            self.expand(&mut server.spec);
            if server.spec["transport"] != "stdio" {
                self.resolve_client_secret(&owner, &mut server).await;
                let Some(access) = self.login.bearer(&owner, &server, None).await else {
                    let conn = self.http.connect(&server).await?;
                    // A refusal proves that the server wants a token.
                    if conn.catalog().needs_auth
                        && let Some(next) = self.machine_grant(&owner, &server).await
                    {
                        return self.connect_token(&owner, &server, &next).await;
                    }
                    return Ok(conn);
                };
                let conn = self.connect_token(&owner, &server, &access).await?;
                if conn.catalog().needs_auth {
                    let next = match self.login.bearer(&owner, &server, Some(&access)).await {
                        Some(next) => Some(next),
                        None => self.machine_grant(&owner, &server).await,
                    };
                    if let Some(next) = next {
                        return self.connect_token(&owner, &server, &next).await;
                    }
                }
                return Ok(conn);
            }
            #[cfg(any(
                all(
                    any(target_os = "macos", target_os = "linux"),
                    any(target_arch = "aarch64", target_arch = "x86_64")
                ),
                all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
            ))]
            {
                let mut paths = self.configuration.paths.clone();
                paths.root = match owner {
                    SettingOwner::Project(id) => self.project_root(id).await?,
                    SettingOwner::Session(id) => {
                        self.store.session_get(id).await?.and_then(|f| f.root)
                    }
                    SettingOwner::Global => None,
                };
                let config = Config::read(
                    self.configuration.files.clone(),
                    paths.clone(),
                    ConfigSources::default(),
                )
                .await
                .map_err(|_| config_error())?;
                let jail = process::Jail {
                    home: paths.home.into(),
                    root: paths.root.map(PathBuf::from),
                    global: config.global_raw(),
                    raw: config.raw(),
                };
                vis_mcp::stdio::StdioMcp::new(Arc::new(jail), self.clock.clone())
                    .with_spawner(Arc::new(crate::server::NativeSpawner))
                    .connect(server)
                    .await
            }
            #[cfg(not(any(
                all(
                    any(target_os = "macos", target_os = "linux"),
                    any(target_arch = "aarch64", target_arch = "x86_64")
                ),
                all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
            )))]
            Err(mcp::fault(
                503,
                "mcp/unavailable",
                "The MCP process jail is not available.",
            ))
        })
    }

    fn save_client_secret<'a>(
        &'a self,
        owner: &'a SettingOwner,
        name: &'a str,
        spec: &'a Value,
        secret: String,
    ) -> ApiFuture<'a, ()> {
        Box::pin(async move {
            let path = self.secret_path(owner, name, spec).ok_or_else(|| {
                mcp::fault(
                    400,
                    "mcp/invalid-request",
                    "A client secret requires an OAuth client ID and server URL.",
                )
            })?;
            login::vault(path, login::Vault::Save(json!({"client_secret":secret})))
                .await
                .map(|_| ())
                .map_err(|_| {
                    mcp::fault(
                        503,
                        "mcp/vault-unavailable",
                        "Cannot save the MCP client secret.",
                    )
                })
        })
    }

    fn token_status(&self, name: String, server: Option<Definition>) -> ApiFuture<'_, Value> {
        self.scoped_token_status(SettingOwner::Global, name, server)
    }

    fn scoped_token_status(
        &self,
        owner: SettingOwner,
        name: String,
        server: Option<Definition>,
    ) -> ApiFuture<'_, Value> {
        Box::pin(async move {
            validate_token_name(&name)?;
            Ok(self.login.status(&owner, &name, server.as_ref()).await)
        })
    }

    fn begin_oauth_for(
        &self,
        owner: SettingOwner,
        mut def: Definition,
        mode: mcp::oauth::CallbackMode,
    ) -> ApiFuture<'_, Value> {
        Box::pin(async move {
            self.resolve_client_secret(&owner, &mut def).await;
            self.login.start(owner, def, mode, &self.http).await
        })
    }

    fn oauth_flow_owner(&self, id: &str) -> Option<SettingOwner> {
        self.login.owner(id)
    }

    fn oauth_flow(&self, id: String, action: mcp::oauth::Action) -> ApiFuture<'_, Value> {
        Box::pin(async move { self.login.action(&id, action).await })
    }

    fn forget_scoped_token(&self, owner: SettingOwner, name: String) -> ApiFuture<'_, ()> {
        Box::pin(async move {
            validate_token_name(&name)?;
            self.login.forget(&owner, &name).await.map_err(|_| {
                mcp::fault(503, "mcp/vault-unavailable", "Cannot remove the MCP token.")
            })
        })
    }
}

#[cfg(any(
    all(
        any(target_os = "macos", target_os = "linux"),
        any(target_arch = "aarch64", target_arch = "x86_64")
    ),
    all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
))]
pub(super) fn owners(facts: &vis_gateway_core::store::SessionFacts) -> Vec<SettingOwner> {
    crate::turns::mcp_owners(facts)
}

/// Put the values of the `[secret:NAME]` markers in the arguments of an MCP call back.
/// A server over HTTP reaches the host of its URL, so secrets listed for that host go
/// to it; a stdio server can reach any host, so such secrets keep their markers.
#[cfg(any(
    all(
        any(target_os = "macos", target_os = "linux"),
        any(target_arch = "aarch64", target_arch = "x86_64")
    ),
    all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
))]
async fn restore_secrets(
    registry: &Registry,
    owners: &[SettingOwner],
    server: &str,
    gateway: &std::sync::Weak<vis_gateway_core::Gateway>,
    sid: &str,
    arguments: &mut Value,
) -> Result<(), ApiError> {
    if !super::callbacks::secrets::has_marker(&arguments.to_string()) {
        return Ok(());
    }
    let Some(gw) = gateway.upgrade() else {
        return Ok(());
    };
    let hosts: Option<Vec<String>> = registry
        .effective(owners)
        .await?
        .get(server)
        .and_then(|(_, def)| def.spec.get("url")?.as_str().and_then(url_host))
        .map(|host| vec![host]);
    let tool = format!("mcp:{server}");
    super::callbacks::secrets::restore_value(&gw, sid, arguments, &tool, hosts.as_deref())
        .await
        .map_err(|message| ApiError::new(403, "secret-refused", message))
}

/// The host of an `http` or `https` URL, lower case and without its port.
fn url_host(url: &str) -> Option<String> {
    let rest = url
        .strip_prefix("https://")
        .or_else(|| url.strip_prefix("http://"))?;
    let authority = rest.split(['/', '?', '#']).next()?;
    let authority = authority.rsplit_once('@').map_or(authority, |(_, a)| a);
    let host = if let Some(v6) = authority.strip_prefix('[') {
        v6.split_once(']')?.0
    } else {
        authority.split(':').next()?
    };
    (!host.is_empty()).then(|| host.to_ascii_lowercase())
}

#[cfg(any(
    all(
        any(target_os = "macos", target_os = "linux"),
        any(target_arch = "aarch64", target_arch = "x86_64")
    ),
    all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
))]
pub(super) async fn tool_call(
    registry: &Registry,
    owners: &[SettingOwner],
    binding: &super::callbacks::McpTool,
    mut arguments: Value,
    context: FormContext<'_>,
) -> Result<Value, ApiError> {
    let server = binding.server.as_str();
    let (gateway, sid) = (context.gateway.clone(), context.sid.to_owned());
    let form = form::Form::new(context, server);
    restore_secrets(registry, owners, server, &gateway, &sid, &mut arguments).await?;
    let reply = registry
        .call_with_input(
            owners,
            server,
            "tools/call",
            json!({"name": binding.tool, "arguments": arguments}),
            false,
            Some(&form as &dyn mcp::CallInput),
        )
        .await?;
    let is_error = reply["isError"] == true;
    let mut result = json!({"op":"mcp/call","server":server,"tool":binding.tool,"content":reply["content"],"is_error":is_error});
    if let Some(content) = reply.get("structuredContent") {
        result["structured_content"] = content.clone();
    }
    Ok(result)
}

#[cfg(any(
    all(
        any(target_os = "macos", target_os = "linux"),
        any(target_arch = "aarch64", target_arch = "x86_64")
    ),
    all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
))]
/// Get one MCP prompt. MCP prompt arguments are strings: other values go as JSON.
pub(super) async fn prompt_call(
    registry: &Registry,
    owners: &[SettingOwner],
    binding: &super::callbacks::McpTool,
    arguments: Value,
) -> Result<Value, ApiError> {
    let server = binding.server.as_str();
    let arguments: serde_json::Map<String, Value> = arguments
        .as_object()
        .into_iter()
        .flatten()
        .map(|(key, value)| {
            let text = match value {
                Value::String(text) => text.clone(),
                other => other.to_string(),
            };
            (key.clone(), Value::String(text))
        })
        .collect();
    let reply = registry
        .call(
            owners,
            server,
            "prompts/get",
            json!({"name": binding.tool, "arguments": arguments}),
            false,
        )
        .await?;
    let messages = reply["messages"].as_array().cloned().unwrap_or_default();
    let text = messages
        .iter()
        .map(|message| {
            format!(
                "{}: {}",
                message["role"].as_str().unwrap_or("user"),
                content_text(&message["content"])
            )
        })
        .collect::<Vec<_>>()
        .join("\n\n");
    Ok(json!({
        "op": "mcp/prompt",
        "server": server,
        "prompt": binding.tool,
        "description": reply["description"],
        "messages": messages,
        "text": text,
    }))
}

/// One content of a prompt message as text: a text, the text of a resource,
/// or `[type mimeType]` for anything else.
fn content_text(content: &Value) -> String {
    if let Some(parts) = content.as_array() {
        return parts
            .iter()
            .map(content_text)
            .collect::<Vec<_>>()
            .join("\n\n");
    }
    if content["type"] == "text" {
        return content["text"].as_str().unwrap_or_default().to_owned();
    }
    if let Some(text) = content["resource"]["text"].as_str() {
        return text.to_owned();
    }
    let kind = content["type"].as_str().unwrap_or_default();
    let what = content["mimeType"]
        .as_str()
        .or_else(|| content["resource"]["uri"].as_str())
        .unwrap_or_default();
    let words: Vec<_> = [kind, what].into_iter().filter(|w| !w.is_empty()).collect();
    format!("[{}]", words.join(" "))
}

/// Set or remove one server. A hand-edited file can hold `mcp: 1`. Then leave the
/// file as it is: validation refuses it, and the request fails without a panic.
fn put_server(raw: &mut Value, name: String, server: Option<Value>) {
    let Some(spec) = server else {
        if let Some(servers) = raw
            .get_mut("mcp")
            .and_then(|mcp| mcp.get_mut("servers"))
            .and_then(Value::as_object_mut)
        {
            servers.shift_remove(&name);
        }
        return;
    };
    let mut at = raw;
    for key in ["mcp", "servers"] {
        if at.is_null() {
            *at = json!({});
        }
        let Some(map) = at.as_object_mut() else {
            return;
        };
        at = map.entry(key).or_insert(Value::Null);
    }
    if at.is_null() {
        *at = json!({});
    }
    if let Some(servers) = at.as_object_mut() {
        servers.insert(name, spec);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn prompt_contents_read_as_text_as_in_the_old_client() {
        assert_eq!(content_text(&json!({"type":"text","text":"hi"})), "hi");
        assert_eq!(
            content_text(&json!({"type":"resource","resource":{"uri":"u://a","text":"body"}})),
            "body"
        );
        assert_eq!(
            content_text(&json!({"type":"image","mimeType":"image/png","data":"x"})),
            "[image image/png]"
        );
        assert_eq!(
            content_text(&json!({"type":"resource","resource":{"uri":"u://a","blob":"eA=="}})),
            "[resource u://a]"
        );
        assert_eq!(
            content_text(&json!([{"type":"text","text":"a"},{"type":"text","text":"b"}])),
            "a\n\nb"
        );
    }

    #[test]
    fn every_var_in_a_string_expands_as_in_vis() {
        let env = |name: &str| (name == "TOKEN" || name == "_HOST").then(|| format!("<{name}>"));
        assert_eq!(
            interpolate("Bearer ${TOKEN}", env).as_deref(),
            Some("Bearer <TOKEN>")
        );
        assert_eq!(
            interpolate("https://${_HOST}/a?k=${TOKEN}&${MISSING}", env).as_deref(),
            Some("https://<_HOST>/a?k=<TOKEN>&${MISSING}")
        );
        assert_eq!(interpolate("${1X} ${} ${TOKEN", env), None);
        assert_eq!(interpolate("$${TOKEN}}", env).as_deref(), Some("$<TOKEN>}"));
        assert_eq!(interpolate("plain", env), None);
    }

    #[test]
    fn a_server_write_over_a_bad_state_file_does_not_panic() {
        for mut raw in [
            json!({"mcp": 1}),
            json!({"mcp": {"servers": []}}),
            json!([]),
        ] {
            let before = raw.clone();
            put_server(&mut raw, "x".into(), Some(json!({"command": "y"})));
            assert_eq!(raw, before);
        }
        let mut raw = json!({});
        put_server(&mut raw, "x".into(), Some(json!({"command": "y"})));
        assert_eq!(raw, json!({"mcp": {"servers": {"x": {"command": "y"}}}}));
    }
}

#[cfg(test)]
mod secret_door_tests {
    use super::url_host;

    #[test]
    fn url_host_reads_the_host_only() {
        assert_eq!(
            url_host("https://API.github.com/mcp").as_deref(),
            Some("api.github.com")
        );
        assert_eq!(
            url_host("http://u:p@h.example:8080/x").as_deref(),
            Some("h.example")
        );
        assert_eq!(url_host("http://[::1]:9/x").as_deref(), Some("::1"));
        assert_eq!(url_host("file:///etc"), None);
    }
}
