//! MCP inventory and the host boundary. Credentials are not public inventory.

use crate::{ApiError, services::ApiFuture, store::SettingOwner};
use serde_json::{Value, json};
use std::{
    cell::{Cell, RefCell},
    collections::BTreeMap,
    rc::Rc,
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
pub trait CallInput {
    fn form(&self, params: Value) -> ApiFuture<'_, Value>;
    /// The MCP roots of the calling session, each `{"uri","name"}`. `None`
    /// keeps the roots that the connection has.
    fn roots(&self) -> Option<Vec<Value>> {
        None
    }
    /// The result of `sampling/createMessage`, or `Value::Null` when the
    /// person refuses the request or no model can answer it.
    fn sample(&self, _params: Value) -> ApiFuture<'_, Value> {
        Box::pin(async { Ok(Value::Null) })
    }
}

pub trait Connection {
    fn catalog(&self) -> &Catalog;
    /// Host-only resource metadata hint from an HTTP authorization challenge.
    fn resource_metadata(&self) -> Option<String> {
        None
    }
    /// A closed connection cannot accept another request. Busy is not closed.
    fn is_closed(&self) -> bool {
        false
    }
    fn call<'a>(&'a self, method: &'a str, params: Value) -> ApiFuture<'a, Value>;
    fn call_with_input<'a>(
        &'a self,
        method: &'a str,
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
pub trait Host {
    fn definitions(&self, _owner: SettingOwner) -> ApiFuture<'_, Vec<Definition>> {
        Box::pin(async { Ok(Vec::new()) })
    }
    fn write(
        &self,
        _owner: SettingOwner,
        _name: String,
        _server: Option<Value>,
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
        _spec: &'a Value,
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
    fn connect(&self, _server: Definition) -> ApiFuture<'_, Rc<dyn Connection>> {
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
    ) -> ApiFuture<'_, Rc<dyn Connection>> {
        self.connect(server)
    }
    fn token_status(&self, name: String, _server: Option<Definition>) -> ApiFuture<'_, Value> {
        Box::pin(async move { Ok(oauth::signed_out(&name)) })
    }
    fn scoped_token_status(
        &self,
        _owner: SettingOwner,
        name: String,
        def: Option<Definition>,
    ) -> ApiFuture<'_, Value> {
        self.token_status(name, def)
    }
    fn forget_token(&self, _name: String) -> ApiFuture<'_, ()> {
        Box::pin(async { Ok(()) })
    }
    fn forget_scoped_token(&self, _owner: SettingOwner, name: String) -> ApiFuture<'_, ()> {
        self.forget_token(name)
    }
    fn begin_oauth(&self, _server: Definition, _mode: oauth::CallbackMode) -> ApiFuture<'_, Value> {
        Box::pin(async { Err(fault(400, "mcp/oauth-failed", "MCP sign-in is unavailable")) })
    }
    fn begin_oauth_for(
        &self,
        _owner: SettingOwner,
        server: Definition,
        mode: oauth::CallbackMode,
    ) -> ApiFuture<'_, Value> {
        self.begin_oauth(server, mode)
    }
    fn oauth_flow_owner(&self, _id: &str) -> Option<SettingOwner> {
        None
    }
    fn oauth_flow(&self, id: String, action: oauth::Action) -> ApiFuture<'_, Value> {
        Box::pin(async move {
            match action {
                oauth::Action::Cancel => Ok(json!({"flow_id":id,"is_cancelled":true})),
                _ => Err(oauth::not_found()),
            }
        })
    }
}

#[derive(Debug, Default)]
pub struct MemoryHost(RefCell<BTreeMap<Key, Definition>>);
impl Host for MemoryHost {
    fn definitions(&self, owner: SettingOwner) -> ApiFuture<'_, Vec<Definition>> {
        Box::pin(async move {
            Ok(self
                .0
                .borrow()
                .iter()
                .filter(|((o, _), _)| *o == owner)
                .map(|(_, def)| def.clone())
                .collect())
        })
    }
    fn write(&self, owner: SettingOwner, name: String, server: Option<Value>) -> ApiFuture<'_, ()> {
        Box::pin(async move {
            let key = (owner, name.clone());
            if let Some(spec) = server {
                self.0.borrow_mut().insert(
                    key,
                    Definition {
                        name,
                        spec,
                        managed: true,
                    },
                );
            } else {
                self.0.borrow_mut().remove(&key);
            }
            Ok(())
        })
    }
}

type Key = (SettingOwner, String);

#[derive(Clone)]
pub struct Definition {
    pub name: String,
    pub spec: Value,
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
        self.spec["enabled"] != false
    }
}

enum Link {
    Killed,
    Connecting(Rc<()>),
    Failed,
    Connected(Rc<dyn Connection>),
}

struct Entry {
    source: SettingOwner,
    spec: Value,
    link: Link,
}

// A cancelled guest RPC must not leave this definition connecting forever.
struct ConnectGuard<'a> {
    links: &'a RefCell<BTreeMap<Key, Entry>>,
    key: Key,
    marker: Rc<()>,
}

impl Drop for ConnectGuard<'_> {
    fn drop(&mut self) {
        let mut links = self.links.borrow_mut();
        if matches!(links.get(&self.key).map(|e| &e.link), Some(Link::Connecting(active)) if Rc::ptr_eq(active, &self.marker))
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
    host: Rc<dyn Host>,
    scoped_store: Option<Rc<dyn crate::store::Store>>,
    links: RefCell<BTreeMap<Key, Entry>>,
    availability: RefCell<BTreeMap<Key, bool>>,
    global_revision: Cell<u64>,
}

impl std::fmt::Debug for Registry {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Registry { .. }")
    }
}

impl Default for Registry {
    fn default() -> Self {
        Self::new(Rc::new(MemoryHost::default()))
    }
}

impl Registry {
    pub fn new(host: Rc<dyn Host>) -> Self {
        Self {
            host,
            scoped_store: None,
            links: RefCell::default(),
            availability: RefCell::default(),
            global_revision: Cell::default(),
        }
    }

    /// Store group and session overrides in the shared scoped-setting rows.
    /// Global and project definitions still use the host.
    pub fn with_scoped_store(mut self, store: Rc<dyn crate::store::Store>) -> Self {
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
            let mut availability = self.availability.borrow_mut();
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
        mut spec: Option<Value>,
    ) -> Result<(), ApiError> {
        if let Some(server) = spec.as_mut()
            && let Some(secret) = server["auth"]["client_secret"].as_str()
            && !secret.trim().is_empty()
            && !secret.contains("${")
        {
            self.host
                .save_client_secret(&owner, &name, server, secret.to_owned())
                .await?;
            if let Some(auth) = server["auth"].as_object_mut() {
                auth.shift_remove("client_secret");
            }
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
        self.availability
            .borrow_mut()
            .insert((owner, key), available);
        Ok(())
    }

    fn revise_global(&self, owner: &SettingOwner) {
        if *owner == SettingOwner::Global {
            self.global_revision
                .set(self.global_revision.get().wrapping_add(1));
        }
    }

    pub fn enabled(&self, owners: &[SettingOwner], def: &Definition) -> bool {
        let flags = self.availability.borrow();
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
            self.links.borrow_mut().insert(
                (owner.clone(), name),
                Entry {
                    source: owner,
                    spec: Value::Null,
                    link: Link::Killed,
                },
            )
        } else {
            self.links.borrow_mut().remove(&(owner, name))
        };
        if let Some(entry) = removed {
            close(entry.link).await;
        }
    }

    pub async fn release_session(&self, id: &str) {
        let closed =
            |owner: &SettingOwner| matches!(owner, SettingOwner::Session(sid) if sid == id);
        self.availability
            .borrow_mut()
            .retain(|(owner, _), _| !closed(owner));
        self.close_matching(|(owner, _), _| closed(owner)).await;
    }

    async fn close_matching(&self, select: impl Fn(&Key, &Entry) -> bool) {
        let removed = {
            let mut links = self.links.borrow_mut();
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
        let revision = self.global_revision.get();
        let rows = self.own(&owner).await?;
        if self.global_revision.get() != revision {
            return Ok(());
        }
        self.close_matching(|(pool, name), entry| {
            !matches!(entry.link, Link::Killed)
                && if *pool == owner {
                    rows.get(name)
                        .is_none_or(|def| !self.enabled(owners, def) || entry.spec != def.spec)
                } else {
                    matches!(&entry.link, Link::Connected(conn) if conn.is_closed())
                }
        })
        .await;
        for def in rows.values() {
            if self.global_revision.get() != revision {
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
        let marker = Rc::new(());
        let previous = {
            let mut links = self.links.borrow_mut();
            if links.get(&key).is_some_and(|entry| {
                matches!(entry.link, Link::Killed)
                    || (entry.source == *source
                        && entry.spec == def.spec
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
                    spec: def.spec.clone(),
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
            let mut links = self.links.borrow_mut();
            if let Some(entry) = links.get_mut(&key)
                && matches!(&entry.link, Link::Connecting(active) if Rc::ptr_eq(active, &guard.marker))
            {
                entry.link = link;
                return;
            }
        }
        close(link).await;
    }

    pub async fn probe(&self, def: Definition) -> Result<Value, ApiError> {
        self.probe_for(SettingOwner::Global, def).await
    }

    pub async fn probe_for(&self, owner: SettingOwner, def: Definition) -> Result<Value, ApiError> {
        let name = def.name.clone();
        let connection = self.host.connect_for(owner, def).await?;
        let catalog = connection.catalog();
        let tools: Vec<_> = catalog
            .tools
            .iter()
            .map(|t| json!({"name":t["name"],"description":t["description"]}))
            .collect();
        let reply = json!({"name":name,"is_connected":!catalog.needs_auth,"needs_auth":catalog.needs_auth,"tools":tools});
        let _ = connection.close().await;
        Ok(reply)
    }

    pub async fn token_status(&self, name: String) -> Result<Value, ApiError> {
        self.host.token_status(name, None).await
    }

    pub async fn scoped_token_status(
        &self,
        owner: &SettingOwner,
        name: String,
        def: Option<&Definition>,
    ) -> Result<Value, ApiError> {
        self.host
            .scoped_token_status(owner.clone(), name, def.cloned())
            .await
    }

    pub async fn begin_oauth(
        &self,
        owner: SettingOwner,
        def: Definition,
        mode: oauth::CallbackMode,
    ) -> Result<Value, ApiError> {
        self.host.begin_oauth_for(owner, def, mode).await
    }

    pub async fn oauth_flow(&self, id: String, action: oauth::Action) -> Result<Value, ApiError> {
        let owner = self.host.oauth_flow_owner(&id);
        let row = self.host.oauth_flow(id, action).await?;
        if row["status"] == "ok"
            && let Some(server) = row["server"].as_str()
        {
            self.close_matching(|(_, name), entry| {
                name == server && owner.as_ref().is_none_or(|owner| *owner == entry.source)
            })
            .await;
        }
        Ok(row)
    }

    pub async fn forget(&self, name: String) -> Result<Value, ApiError> {
        self.forget_for(SettingOwner::Global, name).await
    }

    pub async fn forget_for(&self, owner: SettingOwner, name: String) -> Result<Value, ApiError> {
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
        source: &str,
    ) -> Value {
        let scoped = owners.len() > 1;
        let enabled = self.enabled(owners, def);
        let links = self.links.borrow();
        let link = link_owner(owners, owner)
            .and_then(|pool| links.get(&(pool, def.name.clone())))
            .filter(|entry| {
                matches!(entry.link, Link::Killed)
                    || (entry.source == *owner && entry.spec == def.spec)
            })
            .map(|entry| &entry.link);
        let killed = matches!(link, Some(Link::Killed));
        let catalog = match link {
            Some(Link::Connected(c)) if !c.is_closed() => Some(c.catalog()),
            _ => None,
        };
        let connected = enabled && catalog.is_some_and(|c| !c.needs_auth);
        let status = if connected {
            "connected"
        } else if scoped {
            "disconnected"
        } else if killed {
            "killed"
        } else if !enabled {
            "disabled"
        } else if matches!(link, Some(Link::Failed | Link::Connected(_))) {
            "unhealthy"
        } else {
            "connecting"
        };
        let mut row = json!({"name":def.name,"transport":def.spec["transport"],"enabled":enabled,
            "is_connected":connected,"status":status,"is_managed":scoped || def.managed,
            "tools":catalog.map_or(0, |c| c.tools.len())});
        if scoped {
            row["source"] = json!(source);
            row["is_override"] = json!(owners.last() == Some(owner));
        } else {
            row["is_killed"] = json!(killed);
        }
        for k in ["command", "args", "cwd", "url", "timeout_ms"] {
            if let Some(v) = def
                .spec
                .get(k)
                .filter(|v| scoped || k != "args" || !v.as_array().is_some_and(Vec::is_empty))
            {
                row[k] = v.clone();
            }
        }
        for (k, public) in [("headers", "header_names"), ("env", "env_names")] {
            if let Some(map) = def.spec[k].as_object().filter(|m| !m.is_empty()) {
                let mut names: Vec<_> = map.keys().collect();
                names.sort_unstable();
                row[public] = json!(names);
            }
        }
        if def.spec["url"].is_string() {
            row["is_authorized"] = json!(false);
            row["needs_auth"] = json!(catalog.is_some_and(|c| c.needs_auth));
        }
        row
    }

    /// Read the cached catalog only if this definition is still admitted.
    pub fn cached_catalog(
        &self,
        owners: &[SettingOwner],
        source: &SettingOwner,
        def: &Definition,
    ) -> Option<Rc<dyn Connection>> {
        if !self.enabled(owners, def) {
            return None;
        }
        let pool = link_owner(owners, source)?;
        let links = self.links.borrow();
        let entry = links.get(&(pool, def.name.clone()))?;
        match &entry.link {
            Link::Connected(conn)
                if entry.source == *source
                    && entry.spec == def.spec
                    && !conn.is_closed()
                    && !conn.catalog().needs_auth =>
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
        method: &str,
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
        method: &str,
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
            .borrow()
            .get(&key)
            .and_then(|entry| match &entry.link {
                Link::Connected(c)
                    if entry.source == owner
                        && entry.spec == def.spec
                        && !c.catalog().needs_auth
                        && !c.is_closed() =>
                {
                    Some(c.clone())
                }
                _ => None,
            })
            .ok_or_else(unavailable)?;
        let visible = |tool: &Value| visible_to(tool, if app { "app" } else { "model" });
        if method == "tools/list" {
            return Ok(
                json!({"tools":conn.catalog().tools.iter().filter(|tool|visible(tool)).collect::<Vec<_>>()}),
            );
        }
        if method == "tools/call" {
            let tool_name = params["name"]
                .as_str()
                .ok_or_else(|| fault(403, "mcp-app/forbidden", "tools/call needs a tool name."))?;
            let quoted = json!(tool_name);
            let tool = conn
                .catalog()
                .tools
                .iter()
                .find(|t| t["name"] == tool_name)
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
        let params = if app && method == "tools/call" {
            let arguments = params["arguments"].as_object().cloned().unwrap_or_default();
            json!({"name":params["name"],"arguments":arguments})
        } else {
            params
        };
        let input = input.filter(|_| def.spec["elicitation"] != false);
        conn.call_with_input(method, params, input).await
    }
}

async fn close(link: Link) {
    if let Link::Connected(conn) = link {
        let _ = conn.close().await;
    }
}

pub(crate) fn require_method(method: &str, app: bool) -> Result<(), ApiError> {
    match method {
        "tools/list"
        | "tools/call"
        | "resources/list"
        | "resources/templates/list"
        | "resources/read" => Ok(()),
        "prompts/list" | "prompts/get" if !app => Ok(()),
        _ if app => Err(fault(
            403,
            "mcp-app/forbidden",
            format!("An MCP App cannot send {} through Vis.", json!(method)),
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
    tool["_meta"]["ui"]["visibility"]
        .as_array()
        .is_none_or(|a| a.is_empty() || a.iter().any(|v| v == audience))
}

pub fn unknown() -> ApiError {
    fault(404, "mcp/not-found", "Unknown MCP server")
}

/// The saved `env` and `headers` names that a write keeps: `keep_env` and `keep_headers`.
/// A client never gets the values, so an edit names the values that stay.
pub fn kept_names(body: &Value) -> Result<[(&'static str, Vec<String>); 2], ApiError> {
    let read = |key: &str| -> Result<Vec<String>, ApiError> {
        let invalid = || {
            fault(
                400,
                "mcp/invalid-server",
                format!("{key} must be a list of names"),
            )
        };
        let Some(value) = body.get(key).filter(|v| !v.is_null()) else {
            return Ok(Vec::new());
        };
        value
            .as_array()
            .ok_or_else(invalid)?
            .iter()
            .map(|n| n.as_str().map(str::to_owned))
            .collect::<Option<_>>()
            .ok_or_else(invalid)
    };
    Ok([
        ("env", read("keep_env")?),
        ("headers", read("keep_headers")?),
    ])
}

/// Copy the kept values of the saved server into the written server. A kept name that the
/// saved server does not have is an error, so a write never stores an empty secret.
pub fn keep_values(
    mut raw: Value,
    previous: Option<&Value>,
    keep: &[(&'static str, Vec<String>); 2],
) -> Result<Value, ApiError> {
    for (key, names) in keep {
        if names.is_empty() {
            continue;
        }
        let saved = previous
            .and_then(|p| p.get(*key))
            .and_then(Value::as_object);
        let object = raw
            .as_object_mut()
            .ok_or_else(|| fault(400, "mcp/invalid-server", "MCP server must be an object"))?;
        let entry = object.entry(*key).or_insert_with(|| json!({}));
        if !entry.is_object() {
            *entry = json!({});
        }
        let Some(target) = entry.as_object_mut() else {
            continue;
        };
        for name in names {
            let value = saved.and_then(|m| m.get(name)).ok_or_else(|| {
                fault(
                    400,
                    "mcp/invalid-server",
                    format!("The saved server has no {key} value named {name}"),
                )
            })?;
            target.insert(name.clone(), value.clone());
        }
    }
    Ok(raw)
}

pub fn normalize_spec(raw: &Value, previous: Option<&Value>) -> Result<Value, ApiError> {
    let error = || fault(400, "mcp/invalid-server", "Invalid MCP server definition");
    let mut spec = raw
        .as_object()
        .cloned()
        .ok_or_else(|| fault(400, "mcp/invalid-server", "MCP server must be an object"))?;
    spec.shift_remove("name");
    for key in ["env", "headers", "auth"] {
        if !spec.contains_key(key)
            && let Some(v) = previous.and_then(|v| v.get(key))
        {
            spec.insert(key.into(), v.clone());
        }
    }
    let stdio = match spec.get("transport").and_then(Value::as_str) {
        Some("stdio") => true,
        Some("streamable_http" | "sse") => false,
        _ => return Err(error()),
    };
    if spec
        .get(if stdio { "command" } else { "url" })
        .and_then(Value::as_str)
        .is_none_or(|s| s.trim().is_empty())
    {
        return Err(error());
    }
    for (key, value) in &spec {
        let valid = match key.as_str() {
            "transport" => true,
            "command" | "cwd" => stdio && value.as_str().is_some_and(|s| !s.trim().is_empty()),
            "url" => !stdio && value.as_str().is_some_and(|s| !s.trim().is_empty()),
            "args" => {
                stdio
                    && value
                        .as_array()
                        .is_some_and(|v| v.iter().all(Value::is_string))
            }
            "env" | "headers" => {
                stdio == (key == "env")
                    && value
                        .as_object()
                        .is_some_and(|v| v.values().all(Value::is_string))
            }
            "listen" => !stdio && value.is_boolean(),
            "enabled" | "roots" | "sampling" => value.is_boolean(),
            "timeout_ms" => value.as_u64().is_some_and(|n| n > 0),
            "auth" => !stdio && value.is_object(),
            _ => false,
        };
        if !valid {
            return Err(error());
        }
    }
    Ok(Value::Object(spec))
}
