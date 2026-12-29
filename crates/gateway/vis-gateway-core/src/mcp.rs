//! MCP inventory and the host boundary. Credentials are not public inventory.

use crate::{ApiError, services::ApiFuture, store::SettingOwner};
use serde::{Deserialize, Serialize};
use serde_json::{Map, Value, json};
use std::{
    borrow::Cow,
    collections::BTreeMap,
    sync::{
        Arc,
        atomic::{AtomicU64, Ordering},
    },
};
use vis_codec::lock::Lock;
use vis_contract::{
    config::{McpServer, McpTransport},
    foreign,
    mcp::{
        McpAuthCancelled, McpAuthFlow, McpAuthStatus, McpCallbackMode, McpMethod, McpServerRow,
        McpServerStatus, McpTest, McpTestTool, McpTokenStatus,
    },
    open::Object,
    settings::SettingScope,
};

pub mod oauth;
pub mod rpc;
mod scoped;

pub fn fault(status: u16, code: &'static str, message: impl Into<String>) -> ApiError {
    // Wire errors use the keyword name without its namespace.
    ApiError::new(
        status,
        code.rsplit_once('/').map_or(code, |(_, name)| name),
        message,
    )
}

/// The scoped-setting ID for a canonical MCP server name.
pub fn resource_setting(name: &str) -> String {
    format!("mcp_{}", vis_codec::etag::sha256_hex(name.as_bytes()))
}

pub fn canonical_name(name: &str) -> Option<String> {
    let mut out = String::new();
    let mut split = false;
    for c in name.chars().flat_map(char::to_lowercase) {
        let letters = match c {
            'a'..='z' | '0'..='9' => {
                if split && !out.is_empty() {
                    out.push('-');
                }
                split = false;
                out.push(c);
                continue;
            }
            'à' | 'á' | 'â' | 'ã' | 'ä' | 'å' | 'ā' | 'ă' | 'ą' | 'ǎ' => "a",
            'ç' | 'ć' | 'ĉ' | 'ċ' | 'č' => "c",
            'ď' | 'đ' => "d",
            'è' | 'é' | 'ê' | 'ë' | 'ē' | 'ĕ' | 'ė' | 'ę' | 'ě' => "e",
            'ĝ' | 'ğ' | 'ġ' | 'ģ' => "g",
            'ĥ' => "h",
            'ì' | 'í' | 'î' | 'ï' | 'ĩ' | 'ī' | 'ĭ' | 'į' | 'ǐ' => "i",
            'ĵ' => "j",
            'ķ' => "k",
            'ĺ' | 'ļ' | 'ľ' | 'ł' => "l",
            'ñ' | 'ń' | 'ņ' | 'ň' => "n",
            'ò' | 'ó' | 'ô' | 'õ' | 'ö' | 'ø' | 'ō' | 'ŏ' | 'ő' | 'ǒ' => "o",
            'ŕ' | 'ŗ' | 'ř' => "r",
            'ś' | 'ŝ' | 'ş' | 'š' => "s",
            'ß' => "ss",
            'ţ' | 'ť' => "t",
            'ù' | 'ú' | 'û' | 'ü' | 'ũ' | 'ū' | 'ŭ' | 'ů' | 'ű' | 'ų' | 'ǔ' => "u",
            'ŵ' => "w",
            'ý' | 'ÿ' | 'ŷ' => "y",
            'ź' | 'ż' | 'ž' => "z",
            '\u{0300}'..='\u{036f}'
            | '\u{1ab0}'..='\u{1aff}'
            | '\u{1dc0}'..='\u{1dff}'
            | '\u{20d0}'..='\u{20ff}'
            | '\u{fe20}'..='\u{fe2f}' => continue,
            _ => {
                split = true;
                continue;
            }
        };
        if split && !out.is_empty() {
            out.push('-');
        }
        split = false;
        out.push_str(letters);
    }
    (!out.is_empty()).then_some(out)
}

#[derive(Clone, Debug, Default)]
pub struct Catalog {
    pub tools: Vec<Value>,
    pub resources: Vec<Value>,
    pub prompts: Vec<Value>,
    pub needs_auth: bool,
}

/// Input for one MCP call. The connection does not keep this port.
pub trait CallInput: Send + Sync {
    fn form(&self, params: Value) -> ApiFuture<'_, FormAnswer>;
    /// The MCP roots of the calling session. `None` keeps the roots that the
    /// connection has.
    fn roots(&self) -> Option<Vec<Root>> {
        None
    }
    /// The result of `sampling/createMessage`, or `None` when the person
    /// refuses the request or no model can answer it.
    fn sample(&self, _params: Value) -> ApiFuture<'_, Option<Sampled>> {
        Box::pin(async { Ok(None) })
    }
}

/// The result of `elicitation/create`.
#[derive(Clone, Debug, PartialEq, Serialize)]
#[serde(tag = "action", rename_all = "lowercase")]
pub enum FormAnswer {
    Accept { content: Map<String, Value> },
    Decline,
    Cancel,
}

/// A directory that a server may use.
#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
pub struct Root {
    pub uri: String,
    pub name: String,
}

/// The result of `sampling/createMessage`.
#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct Sampled {
    role: &'static str,
    content: SampledText,
    model: String,
    stop_reason: &'static str,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
struct SampledText {
    r#type: &'static str,
    text: String,
}

impl Sampled {
    /// The text of `model`. `is_cut` says that the model stopped at its token limit.
    pub fn new(model: String, text: String, is_cut: bool) -> Self {
        Self {
            role: "assistant",
            content: SampledText {
                r#type: "text",
                text,
            },
            model,
            stop_reason: if is_cut { "maxTokens" } else { "endTurn" },
        }
    }
}

pub trait Connection: Send + Sync {
    fn catalog(&self) -> &Catalog;
    /// Host-only resource metadata hint from an HTTP authorization challenge.
    fn resource_metadata(&self) -> Option<String> {
        None
    }
    /// A closed connection cannot accept another request. Busy is not closed.
    fn is_closed(&self) -> bool {
        false
    }
    /// Send a request. The method gives the shape of `params`, and the server defines the arguments
    /// and the answer.
    fn call(&self, method: McpMethod, params: Value) -> ApiFuture<'_, Value>;
    fn call_with_input<'a>(
        &'a self,
        method: McpMethod,
        params: Value,
        _input: Option<&'a dyn CallInput>,
    ) -> ApiFuture<'a, Value> {
        self.call(method, params)
    }
    fn close(&self) -> ApiFuture<'_, ()> {
        Box::pin(async { Ok(()) })
    }
}

/// The host owns persistent configuration, transport lifetimes, and secrets.
pub trait Host: Send + Sync {
    /// A cached PNG data URL and whether the native host is refreshing it.
    fn favicon(&self, _url: &str, _enabled: bool) -> (Option<String>, bool) {
        (None, false)
    }

    fn definitions(&self, _owner: SettingOwner) -> ApiFuture<'_, Vec<Definition>> {
        Box::pin(async { Ok(Vec::new()) })
    }
    fn write(
        &self,
        _owner: SettingOwner,
        _name: String,
        _server: Option<McpServer>,
    ) -> ApiFuture<'_, ()> {
        Box::pin(async {
            Err(fault(
                503,
                "mcp/config-unavailable",
                "MCP configuration is not available",
            ))
        })
    }
    /// Store a literal OAuth client secret outside a scoped definition.
    fn save_client_secret<'a>(
        &'a self,
        _owner: &'a SettingOwner,
        _name: &'a str,
        _spec: &'a McpServer,
        _secret: String,
    ) -> ApiFuture<'a, ()> {
        Box::pin(async {
            Err(fault(
                503,
                "mcp/vault-unavailable",
                "MCP secret storage is not available",
            ))
        })
    }
    fn connect(&self, _server: Definition) -> ApiFuture<'_, Arc<dyn Connection>> {
        Box::pin(async {
            Err(fault(
                400,
                "mcp/test-failed",
                "MCP transport is unavailable",
            ))
        })
    }
    /// Use the definition's owner to limit host credentials and process grants.
    fn connect_for(
        &self,
        _owner: SettingOwner,
        server: Definition,
    ) -> ApiFuture<'_, Arc<dyn Connection>> {
        self.connect(server)
    }
    fn token_status(
        &self,
        name: String,
        _server: Option<Definition>,
    ) -> ApiFuture<'_, McpTokenStatus> {
        Box::pin(async move { Ok(oauth::signed_out(&name)) })
    }
    fn scoped_token_status(
        &self,
        _owner: SettingOwner,
        name: String,
        def: Option<Definition>,
    ) -> ApiFuture<'_, McpTokenStatus> {
        self.token_status(name, def)
    }
    fn forget_token(&self, _name: String) -> ApiFuture<'_, ()> {
        Box::pin(async { Ok(()) })
    }
    fn forget_scoped_token(&self, _owner: SettingOwner, name: String) -> ApiFuture<'_, ()> {
        self.forget_token(name)
    }
    fn begin_oauth(
        &self,
        _server: Definition,
        _mode: McpCallbackMode,
    ) -> ApiFuture<'_, McpAuthFlow> {
        Box::pin(async { Err(fault(400, "mcp/oauth-failed", "MCP sign-in is unavailable")) })
    }
    fn begin_oauth_for(
        &self,
        _owner: SettingOwner,
        server: Definition,
        mode: McpCallbackMode,
    ) -> ApiFuture<'_, McpAuthFlow> {
        self.begin_oauth(server, mode)
    }
    fn oauth_flow_owner(&self, _id: &str) -> Option<SettingOwner> {
        None
    }
    fn oauth_flow(&self, id: String, action: oauth::Action) -> ApiFuture<'_, oauth::Answer> {
        Box::pin(async move {
            match action {
                oauth::Action::Cancel => Ok(oauth::Answer::Cancelled(McpAuthCancelled {
                    flow_id: id,
                    is_cancelled: true,
                })),
                _ => Err(oauth::not_found()),
            }
        })
    }
}

#[derive(Debug, Default)]
pub struct MemoryHost(Lock<BTreeMap<Key, Definition>>);
impl Host for MemoryHost {
    fn definitions(&self, owner: SettingOwner) -> ApiFuture<'_, Vec<Definition>> {
        Box::pin(async move {
            Ok(self
                .0
                .lock()
                .iter()
                .filter(|((o, _), _)| *o == owner)
                .map(|(_, def)| def.clone())
                .collect())
        })
    }
    fn write(
        &self,
        owner: SettingOwner,
        name: String,
        server: Option<McpServer>,
    ) -> ApiFuture<'_, ()> {
        Box::pin(async move {
            let key = (owner, name.clone());
            if let Some(spec) = server {
                self.0.lock().insert(
                    key,
                    Definition {
                        name,
                        spec,
                        managed: true,
                    },
                );
            } else {
                self.0.lock().remove(&key);
            }
            Ok(())
        })
    }
}

type Key = (SettingOwner, String);

#[derive(Clone)]
pub struct Definition {
    pub name: String,
    pub spec: McpServer,
    pub managed: bool,
}

impl std::fmt::Debug for Definition {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Definition")
            .field("name", &self.name)
            .field("managed", &self.managed)
            .finish_non_exhaustive()
    }
}

impl Definition {
    pub fn enabled(&self) -> bool {
        self.spec.is_enabled()
    }
}

enum Link {
    Killed,
    Connecting(Arc<()>),
    Failed,
    Connected(Arc<dyn Connection>),
}

struct Entry {
    source: SettingOwner,
    /// The definition of the link. A killed link has none.
    spec: Option<McpServer>,
    link: Link,
}

impl Entry {
    fn is_of(&self, source: &SettingOwner, def: &Definition) -> bool {
        self.source == *source && self.spec.as_ref() == Some(&def.spec)
    }
}

// A cancelled guest RPC must not leave this definition connecting forever.
struct ConnectGuard<'a> {
    links: &'a Lock<BTreeMap<Key, Entry>>,
    key: Key,
    marker: Arc<()>,
}

impl Drop for ConnectGuard<'_> {
    fn drop(&mut self) {
        let mut links = self.links.lock();
        if matches!(links.get(&self.key).map(|e| &e.link), Some(Link::Connecting(active)) if Arc::ptr_eq(active, &self.marker))
        {
            links.remove(&self.key);
        }
    }
}

/// The daemon pool is shared; every non-global pool belongs to one session.
fn link_owner(owners: &[SettingOwner], source: &SettingOwner) -> Option<SettingOwner> {
    if *source == SettingOwner::Global {
        return Some(SettingOwner::Global);
    }
    owners
        .last()
        .filter(|owner| matches!(owner, SettingOwner::Session(_)))
        .cloned()
}

pub struct Registry {
    host: Arc<dyn Host>,
    scoped_store: Option<Arc<dyn crate::store::Store>>,
    links: Lock<BTreeMap<Key, Entry>>,
    availability: Lock<BTreeMap<Key, bool>>,
    global_revision: AtomicU64,
}

impl std::fmt::Debug for Registry {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Registry { .. }")
    }
}

impl Default for Registry {
    fn default() -> Self {
        Self::new(Arc::new(MemoryHost::default()))
    }
}

impl Registry {
    pub fn new(host: Arc<dyn Host>) -> Self {
        Self {
            host,
            scoped_store: None,
            links: Lock::default(),
            availability: Lock::default(),
            global_revision: AtomicU64::default(),
        }
    }

    /// Store session overrides in the shared scoped-setting rows.
    /// Global and project definitions still use the host.
    pub fn with_scoped_store(mut self, store: Arc<dyn crate::store::Store>) -> Self {
        self.scoped_store = Some(store);
        self
    }

    pub async fn own(
        &self,
        owner: &SettingOwner,
    ) -> Result<BTreeMap<String, Definition>, ApiError> {
        let mut rows = BTreeMap::new();
        let definitions = if let Some(store) = self
            .scoped_store
            .as_deref()
            .filter(|_| scoped::applies(owner))
        {
            let snapshot = scoped::read(store, owner).await?;
            let mut availability = self.availability.lock();
            availability.retain(|(source, _), _| source != owner);
            availability.extend(
                snapshot
                    .availability
                    .into_iter()
                    .map(|(key, value)| ((owner.clone(), key), value)),
            );
            snapshot.definitions
        } else {
            self.host.definitions(owner.clone()).await?
        };
        for def in definitions {
            if let Some(name) = canonical_name(&def.name)
                && (name == def.name || !rows.contains_key(&name))
            {
                rows.insert(name.clone(), Definition { name, ..def });
            }
        }
        Ok(rows)
    }

    pub async fn effective(
        &self,
        owners: &[SettingOwner],
    ) -> Result<BTreeMap<String, (SettingOwner, Definition)>, ApiError> {
        let mut rows = BTreeMap::new();
        for owner in owners {
            for (name, def) in self.own(owner).await? {
                rows.insert(name, (owner.clone(), def));
            }
        }
        Ok(rows)
    }

    pub async fn write(
        &self,
        owner: SettingOwner,
        name: String,
        mut spec: Option<McpServer>,
    ) -> Result<(), ApiError> {
        let auth = spec.as_mut().and_then(McpServer::remote_mut);
        let secret = auth.and_then(|remote| {
            let secret = &mut remote.auth.as_mut()?.client_secret;
            secret.take_if(|secret| !secret.trim().is_empty() && !secret.contains("${"))
        });
        if let (Some(server), Some(secret)) = (&spec, secret) {
            self.host
                .save_client_secret(&owner, &name, server, secret)
                .await?;
        }
        if let Some(store) = self
            .scoped_store
            .as_deref()
            .filter(|_| scoped::applies(&owner))
        {
            scoped::write(store, &owner, &name, spec).await?;
        } else {
            self.host.write(owner.clone(), name.clone(), spec).await?;
        }
        self.revise_global(&owner);
        self.close_matching(|(pool, id), entry| {
            *id == name && (*pool == owner || entry.source == owner)
        })
        .await;
        Ok(())
    }

    pub async fn set_available(
        &self,
        owner: SettingOwner,
        name: String,
        available: bool,
    ) -> Result<(), ApiError> {
        let key = resource_setting(&name);
        if let Some(store) = self
            .scoped_store
            .as_deref()
            .filter(|_| scoped::applies(&owner))
        {
            scoped::save(store, &owner, |_| {
                [(key.clone(), Some(json!(available)))].into()
            })
            .await?;
        }
        self.revise_global(&owner);
        self.availability.lock().insert((owner, key), available);
        Ok(())
    }

    fn revise_global(&self, owner: &SettingOwner) {
        if *owner == SettingOwner::Global {
            self.global_revision.fetch_add(1, Ordering::SeqCst);
        }
    }

    pub fn enabled(&self, owners: &[SettingOwner], def: &Definition) -> bool {
        let flags = self.availability.lock();
        def.enabled()
            && (flags.is_empty() || {
                let key = resource_setting(&def.name);
                owners
                    .iter()
                    .rev()
                    .find_map(|owner| flags.get(&(owner.clone(), key.clone())).copied())
                    != Some(false)
            })
    }

    pub async fn disconnect(&self, owner: SettingOwner, name: String, killed: bool) {
        let removed = if killed {
            self.links.lock().insert(
                (owner.clone(), name),
                Entry {
                    source: owner,
                    spec: None,
                    link: Link::Killed,
                },
            )
        } else {
            self.links.lock().remove(&(owner, name))
        };
        if let Some(entry) = removed {
            close(entry.link).await;
        }
    }

    pub async fn release_session(&self, id: &str) {
        let closed =
            |owner: &SettingOwner| matches!(owner, SettingOwner::Session(sid) if sid == id);
        self.availability
            .lock()
            .retain(|(owner, _), _| !closed(owner));
        self.close_matching(|(owner, _), _| closed(owner)).await;
    }

    async fn close_matching(&self, select: impl Fn(&Key, &Entry) -> bool) {
        let removed = {
            let mut links = self.links.lock();
            let keys: Vec<_> = links
                .iter()
                .filter(|(key, entry)| select(key, entry))
                .map(|(key, _)| key.clone())
                .collect();
            keys.into_iter()
                .filter_map(|key| links.remove(&key))
                .collect::<Vec<_>>()
        };
        for entry in removed {
            close(entry.link).await;
        }
    }

    /// Refresh the daemon pool without waiting for a session. Reap dead scoped
    /// links but never start a scoped server without its owning session.
    pub async fn reconcile_global(&self) -> Result<(), ApiError> {
        let owner = SettingOwner::Global;
        let owners = std::slice::from_ref(&owner);
        let revision = self.global_revision.load(Ordering::SeqCst);
        let rows = self.own(&owner).await?;
        if self.global_revision.load(Ordering::SeqCst) != revision {
            return Ok(());
        }
        self.close_matching(|(pool, name), entry| {
            !matches!(entry.link, Link::Killed)
                && if *pool == owner {
                    rows.get(name)
                        .is_none_or(|def| !self.enabled(owners, def) || !entry.is_of(&owner, def))
                } else {
                    matches!(&entry.link, Link::Connected(conn) if conn.is_closed())
                }
        })
        .await;
        for def in rows.values() {
            if self.global_revision.load(Ordering::SeqCst) != revision {
                break;
            }
            if self.enabled(owners, def) {
                self.start_from(owner.clone(), &owner, def).await;
            }
        }
        Ok(())
    }

    pub async fn start(&self, owner: SettingOwner, def: Definition) {
        self.start_from(owner.clone(), &owner, &def).await;
    }

    pub(super) async fn reconcile_session(
        &self,
        owners: &[SettingOwner],
        source: &SettingOwner,
        def: &Definition,
    ) {
        if *source != SettingOwner::Global
            && let Some(pool) = link_owner(owners, source)
        {
            if self.enabled(owners, def) {
                self.start_from(pool, source, def).await;
            } else {
                self.disconnect(pool, def.name.clone(), false).await;
            }
        }
    }

    async fn start_from(&self, pool: SettingOwner, source: &SettingOwner, def: &Definition) {
        let key = (pool, def.name.clone());
        if !def.enabled() {
            return;
        }
        let marker = Arc::new(());
        let previous = {
            let mut links = self.links.lock();
            if links.get(&key).is_some_and(|entry| {
                matches!(entry.link, Link::Killed)
                    || (entry.is_of(source, def)
                        && match &entry.link {
                            Link::Connected(c) => !c.is_closed(),
                            Link::Connecting(_) => true,
                            Link::Failed | Link::Killed => false,
                        })
            }) {
                return;
            }
            links.insert(
                key.clone(),
                Entry {
                    source: source.clone(),
                    spec: Some(def.spec.clone()),
                    link: Link::Connecting(marker.clone()),
                },
            )
        };
        let guard = ConnectGuard {
            links: &self.links,
            key: key.clone(),
            marker,
        };
        if let Some(entry) = previous {
            close(entry.link).await;
        }
        let link = match self.host.connect_for(source.clone(), def.clone()).await {
            Ok(connection) => Link::Connected(connection),
            Err(_) => Link::Failed,
        };
        // A save, kill or replacement that interrupted this handshake wins.
        {
            let mut links = self.links.lock();
            if let Some(entry) = links.get_mut(&key)
                && matches!(&entry.link, Link::Connecting(active) if Arc::ptr_eq(active, &guard.marker))
            {
                entry.link = link;
                return;
            }
        }
        close(link).await;
    }

    pub async fn probe(&self, def: Definition) -> Result<McpTest, ApiError> {
        self.probe_for(SettingOwner::Global, def).await
    }

    pub async fn probe_for(
        &self,
        owner: SettingOwner,
        def: Definition,
    ) -> Result<McpTest, ApiError> {
        let name = def.name.clone();
        let connection = self.host.connect_for(owner, def).await?;
        let catalog = connection.catalog();
        let reply = McpTest {
            name,
            is_connected: !catalog.needs_auth,
            needs_auth: catalog.needs_auth,
            tools: catalog.tools.iter().map(probed).collect(),
        };
        let _ = connection.close().await;
        Ok(reply)
    }

    pub async fn token_status(&self, name: String) -> Result<McpTokenStatus, ApiError> {
        self.host.token_status(name, None).await
    }

    pub async fn scoped_token_status(
        &self,
        owner: &SettingOwner,
        name: String,
        def: Option<&Definition>,
    ) -> Result<McpTokenStatus, ApiError> {
        self.host
            .scoped_token_status(owner.clone(), name, def.cloned())
            .await
    }

    pub async fn begin_oauth(
        &self,
        owner: SettingOwner,
        def: Definition,
        mode: McpCallbackMode,
    ) -> Result<McpAuthFlow, ApiError> {
        self.host.begin_oauth_for(owner, def, mode).await
    }

    pub async fn oauth_flow(
        &self,
        id: String,
        action: oauth::Action,
    ) -> Result<oauth::Answer, ApiError> {
        let owner = self.host.oauth_flow_owner(&id);
        let answer = self.host.oauth_flow(id, action).await?;
        if let oauth::Answer::Flow(flow) = &answer
            && flow.status == McpAuthStatus::Ok
        {
            self.close_matching(|(_, name), entry| {
                *name == flow.server && owner.as_ref().is_none_or(|owner| *owner == entry.source)
            })
            .await;
        }
        Ok(answer)
    }

    pub async fn forget(&self, name: String) -> Result<McpTokenStatus, ApiError> {
        self.forget_for(SettingOwner::Global, name).await
    }

    pub async fn forget_for(
        &self,
        owner: SettingOwner,
        name: String,
    ) -> Result<McpTokenStatus, ApiError> {
        self.host
            .forget_scoped_token(owner.clone(), name.clone())
            .await?;
        self.close_matching(|(_, n), entry| {
            entry.source == owner && *n == name && !matches!(entry.link, Link::Killed)
        })
        .await;
        self.host.scoped_token_status(owner, name, None).await
    }

    pub fn summary(
        &self,
        owners: &[SettingOwner],
        owner: &SettingOwner,
        def: &Definition,
    ) -> McpServerRow {
        let scoped = owners.len() > 1;
        let enabled = self.enabled(owners, def);
        let links = self.links.lock();
        let link = link_owner(owners, owner)
            .and_then(|pool| links.get(&(pool, def.name.clone())))
            .filter(|entry| matches!(entry.link, Link::Killed) || entry.is_of(owner, def))
            .map(|entry| &entry.link);
        let killed = matches!(link, Some(Link::Killed));
        let catalog = match link {
            Some(Link::Connected(c)) if !c.is_closed() => Some(c.catalog()),
            _ => None,
        };
        let connected = enabled && catalog.is_some_and(|c| !c.needs_auth);
        let status = if connected {
            McpServerStatus::Connected
        } else if scoped {
            McpServerStatus::Disconnected
        } else if killed {
            McpServerStatus::Killed
        } else if !enabled {
            McpServerStatus::Disabled
        } else if matches!(link, Some(Link::Failed | Link::Connected(_))) {
            McpServerStatus::Unhealthy
        } else {
            McpServerStatus::Connecting
        };
        let spec = &def.spec;
        let mut row = McpServerRow {
            is_killed: (!scoped).then_some(killed),
            timeout_ms: spec.timeout_ms,
            source: scoped.then(|| owner_scope(owner)),
            is_override: scoped.then(|| owners.last() == Some(owner)),
            ..McpServerRow::new(
                def.name.clone(),
                spec.kind(),
                enabled,
                connected,
                status,
                scoped || def.managed,
                catalog.map_or(0, |c| c.tools.len()) as u64,
            )
        };
        let names = |map: &Option<BTreeMap<String, String>>| {
            let map = map.as_ref().filter(|map| !map.is_empty());
            map.map(|map| map.keys().cloned().collect())
        };
        if let Some(stdio) = spec.stdio() {
            row.command = Some(stdio.command.clone());
            row.args.clone_from(&stdio.args);
            row.args.take_if(|args| !scoped && args.is_empty());
            row.cwd.clone_from(&stdio.cwd);
            row.env_names = names(&stdio.env);
        }
        if let Some(remote) = spec.remote() {
            let (icon, pending) = self.host.favicon(&remote.url, enabled && !killed);
            row.url = Some(remote.url.clone());
            row.header_names = names(&remote.headers);
            row.favicon = icon;
            row.favicon_pending = pending.then_some(true);
            row.is_authorized = Some(false);
            row.needs_auth = Some(catalog.is_some_and(|c| c.needs_auth));
        }
        row
    }

    /// Read the cached catalog only if this definition is still admitted.
    pub fn cached_catalog(
        &self,
        owners: &[SettingOwner],
        source: &SettingOwner,
        def: &Definition,
    ) -> Option<Arc<dyn Connection>> {
        if !self.enabled(owners, def) {
            return None;
        }
        let pool = link_owner(owners, source)?;
        let links = self.links.lock();
        let entry = links.get(&(pool, def.name.clone()))?;
        match &entry.link {
            Link::Connected(conn)
                if entry.is_of(source, def) && !conn.is_closed() && !conn.catalog().needs_auth =>
            {
                Some(conn.clone())
            }
            _ => None,
        }
    }

    /// Neutral `host_call` seam. The caller supplies the authorized session scope.
    pub async fn call(
        &self,
        owners: &[SettingOwner],
        name: &str,
        method: McpMethod,
        params: Value,
        app: bool,
    ) -> Result<Value, ApiError> {
        self.call_with_input(owners, name, method, params, app, None)
            .await
    }

    pub async fn call_with_input(
        &self,
        owners: &[SettingOwner],
        name: &str,
        method: McpMethod,
        params: Value,
        app: bool,
        input: Option<&dyn CallInput>,
    ) -> Result<Value, ApiError> {
        require_method(method, app)?;
        let unavailable = || {
            fault(
                503,
                "mcp/unavailable",
                format!("MCP server '{name}' is not available."),
            )
        };
        let name = canonical_name(name).ok_or_else(unavailable)?;
        let (owner, def) = self
            .effective(owners)
            .await?
            .remove(&name)
            .filter(|(_, def)| self.enabled(owners, def))
            .ok_or_else(unavailable)?;
        let pool = link_owner(owners, &owner).ok_or_else(unavailable)?;
        let key = (pool.clone(), name.clone());
        self.start_from(pool, &owner, &def).await;
        let conn = self
            .links
            .lock()
            .get(&key)
            .and_then(|entry| match &entry.link {
                Link::Connected(c)
                    if entry.is_of(&owner, &def) && !c.catalog().needs_auth && !c.is_closed() =>
                {
                    Some(c.clone())
                }
                _ => None,
            })
            .ok_or_else(unavailable)?;
        let visible = |tool: &Value| visible_to(tool, if app { "app" } else { "model" });
        if method == McpMethod::ListTools {
            let tools = conn.catalog().tools.iter().filter(|tool| visible(tool));
            return Ok(json!(ToolList {
                tools: tools.collect(),
            }));
        }
        if method == McpMethod::CallTool {
            let ToolCall { name, .. } = foreign::view(&params);
            let name = name
                .ok_or_else(|| fault(403, "mcp-app/forbidden", "tools/call needs a tool name."))?;
            let quoted = json!(name);
            let tool = conn
                .catalog()
                .tools
                .iter()
                .find(|tool| ToolView::read(tool).name.as_ref() == Some(&name))
                .ok_or_else(|| {
                    fault(
                        403,
                        "mcp-app/forbidden",
                        format!("The server has no tool {quoted}."),
                    )
                })?;
            if !visible(tool) {
                let audience = if app { "apps" } else { "the model" };
                return Err(fault(
                    403,
                    "mcp-app/forbidden",
                    format!("The tool {quoted} is not visible to {audience}."),
                ));
            }
        }
        let params = if app && method == McpMethod::CallTool {
            let ToolCall { name, arguments } = foreign::view(&params);
            json!(AppCall {
                name,
                arguments: arguments.unwrap_or_default(),
            })
        } else {
            params
        };
        conn.call_with_input(method, params, input).await
    }
}

async fn close(link: Link) {
    if let Link::Connected(conn) = link {
        let _ = conn.close().await;
    }
}

/// Refuse a method that the caller may not use: an app, or the model.
fn require_method(method: McpMethod, app: bool) -> Result<(), ApiError> {
    match method {
        McpMethod::ListTools
        | McpMethod::CallTool
        | McpMethod::ListResources
        | McpMethod::ListTemplates
        | McpMethod::ReadResource => Ok(()),
        McpMethod::ListPrompts | McpMethod::GetPrompt if !app => Ok(()),
        _ if app => Err(fault(
            403,
            "mcp-app/forbidden",
            format!("An MCP App cannot send {:?} through Vis.", method.wire()),
        )),
        _ => Err(fault(
            403,
            "mcp/forbidden",
            "This MCP request is not available through Vis.",
        )),
    }
}

/// Check the audiences declared for an MCP tool.
pub fn visible_to(tool: &Value, audience: &str) -> bool {
    let visibility = ToolView::read(tool).meta.ui.visibility;
    visibility.is_empty() || visibility.iter().any(|v| v == audience)
}

fn probed(tool: &Value) -> McpTestTool {
    let ProbedTool { name, description } = foreign::view(tool);
    McpTestTool {
        name: name.map_or_else(String::new, Cow::into_owned),
        description: description.map(Cow::into_owned),
    }
}

/// A tool of a server that Vis tests.
#[derive(Default, Deserialize)]
#[serde(default)]
struct ProbedTool<'a> {
    #[serde(borrow, deserialize_with = "foreign::word")]
    name: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "foreign::word")]
    description: Option<Cow<'a, str>>,
}

/// The tools that an app or the model can call, as the server describes them.
#[derive(Serialize)]
struct ToolList<'a> {
    tools: Vec<&'a Value>,
}

/// The parameters of `tools/call` that an app can send. Vis drops the others.
#[derive(Serialize)]
struct AppCall<'a> {
    name: Option<Cow<'a, str>>,
    arguments: Map<String, Value>,
}

/// The parameters of `tools/call` that Vis checks for an app.
#[derive(Default, Deserialize)]
#[serde(default)]
struct ToolCall<'a> {
    #[serde(borrow, deserialize_with = "foreign::word")]
    name: Option<Cow<'a, str>>,
    #[serde(deserialize_with = "foreign::fields")]
    arguments: Option<Map<String, Value>>,
}

/// The part of a server's tool that Vis reads. Clients get the tool as it came.
#[derive(Default, Deserialize)]
#[serde(default)]
struct ToolView<'a> {
    #[serde(borrow, deserialize_with = "foreign::word")]
    name: Option<Cow<'a, str>>,
    #[serde(rename = "_meta", deserialize_with = "foreign::object")]
    meta: ToolMeta,
}

impl<'a> ToolView<'a> {
    fn read(tool: &'a Value) -> Self {
        foreign::view(tool)
    }
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct ToolMeta {
    #[serde(deserialize_with = "foreign::object")]
    ui: ToolUi,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct ToolUi {
    /// A value that is no text still limits the audience.
    #[serde(deserialize_with = "foreign::values")]
    visibility: Vec<Value>,
}

pub fn unknown() -> ApiError {
    fault(404, "mcp/not-found", "Unknown MCP server")
}

const fn owner_scope(owner: &SettingOwner) -> SettingScope {
    match owner {
        SettingOwner::Global => SettingScope::Global,
        SettingOwner::Project(_) => SettingScope::Project,
        SettingOwner::Session(_) => SettingScope::Session,
    }
}

/// The server that a client writes. `keep_env` and `keep_headers` name values of the saved server
/// that the written one gets. A map that the client leaves out keeps all its saved values.
#[derive(Default)]
pub(crate) struct Written {
    pub server: Object,
    pub keep_env: Option<Vec<String>>,
    pub keep_headers: Option<Vec<String>>,
}

impl Written {
    /// The whole definition. A name that the saved server does not have is an error, so a write
    /// never stores an empty secret. Saved values of another transport do not fit and go away.
    pub(crate) fn over(mut self, saved: Option<&McpServer>) -> Result<McpServer, ApiError> {
        // The client chooses the keys here. `read_exact` below names the wrong ones.
        // ast-grep-ignore: json-read-by-name
        self.server.shift_remove("name");
        let mut server = McpServer::read_exact(&Value::Object(self.server))
            .map_err(|_| invalid_server("Invalid MCP server definition".into()))?;
        let (mut no_env, mut no_headers) = (None, None);
        let (env, headers) = match &mut server.transport {
            McpTransport::Stdio(stdio) => (&mut stdio.env, &mut no_headers),
            McpTransport::StreamableHttp(remote) | McpTransport::Sse(remote) => {
                (&mut no_env, &mut remote.headers)
            }
        };
        let stdio = saved.and_then(McpServer::stdio);
        let remote = saved.and_then(McpServer::remote);
        let saved_env = stdio.and_then(|stdio| stdio.env.as_ref());
        let saved_headers = remote.and_then(|remote| remote.headers.as_ref());
        keep(env, "env", self.keep_env, saved_env)?;
        keep(headers, "headers", self.keep_headers, saved_headers)?;
        if let Some(written) = server.remote_mut()
            && written.auth.is_none()
        {
            written.auth = remote.and_then(|remote| remote.auth.clone());
        }
        Ok(server)
    }
}

/// Puts the `saved` values of `names` into `written`, the `key` map of a server.
fn keep(
    written: &mut Option<BTreeMap<String, String>>,
    key: &str,
    names: Option<Vec<String>>,
    saved: Option<&BTreeMap<String, String>>,
) -> Result<(), ApiError> {
    let Some(names) = names else {
        if written.is_none() {
            *written = saved.cloned();
        }
        return Ok(());
    };
    let written = written.get_or_insert_default();
    for name in names {
        let value = saved.and_then(|saved| saved.get(&name)).ok_or_else(|| {
            invalid_server(format!("The saved server has no {key} value named {name}"))
        })?;
        written.insert(name, value.clone());
    }
    Ok(())
}

fn invalid_server(message: String) -> ApiError {
    fault(400, "mcp/invalid-server", message)
}
