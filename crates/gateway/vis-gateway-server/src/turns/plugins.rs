//! The registry owns executable packages. Per-plugin state survives uninstall.
mod network;
mod runtime;

use super::{ApiError, NativeTurns};
use serde::{Deserialize, Serialize};
use serde_json::Value;
use std::{
    collections::{BTreeMap, BTreeSet},
    sync::{Arc, Weak},
};
use tokio::sync::Mutex;
use vis_codec::{etag::sha256_hex, wire::json_len};
use vis_contract::extensions::{
    PluginCatalog, PluginCommand, PluginCommandOperation as Operation, PluginInvocation,
    PluginPackage, PluginSnapshot, PluginWorkerReply, PluginWorkerReplyKind,
};
use vis_contract::open::Object;
use vis_gateway_core::{store::Store, turns::State};

const KEY: &str = "snapshot";
const PACKAGES: &str = "@packages";
const LIMIT: usize = 64;
const STATE_LIMIT: usize = 1024 * 1024;

#[derive(Default)]
pub(super) struct Registry {
    lanes: Mutex<BTreeMap<String, Weak<Lane>>>,
    packages: Mutex<Option<Packages>>,
    runtime: runtime::Runtime,
    http: vis_llm::native::NativeHttp,
}

// Updates serialize with commits. Reading or disabling a plugin never waits for its tools.
#[derive(Default)]
struct Lane {
    changes: Mutex<()>,
    writes: Mutex<()>,
}

impl Registry {
    async fn lane(&self, id: &str) -> Arc<Lane> {
        let mut lanes = self.lanes.lock().await;
        if let Some(lane) = lanes.get(id).and_then(Weak::upgrade) {
            return lane;
        }
        lanes.retain(|_, lane| lane.strong_count() > 0);
        let lane = Arc::new(Lane::default());
        lanes.insert(id.to_owned(), Arc::downgrade(&lane));
        lane
    }
}

#[derive(Deserialize)]
struct Revision {
    revision: u64,
}

#[derive(Serialize)]
struct Initial {
    kind: Operation,
}

#[derive(Deserialize)]
struct Action {
    kind: String,
}

fn error(status: u16, text: &'static str) -> ApiError {
    ApiError::new(status, "plugin-error", text).public(text)
}

fn corrupt<T>(_: T) -> ApiError {
    error(500, "Invalid stored plugin.")
}
fn rejected<T>(_: T) -> ApiError {
    error(
        400,
        "The plugin rejected the request or exceeded its limits.",
    )
}
fn invalid() -> ApiError {
    error(400, "Invalid panel plugin package.")
}
fn changed() -> ApiError {
    error(409, "The plugin changed. Reopen its panel and try again.")
}

fn identifier(name: &str) -> bool {
    name.starts_with(|c: char| c.is_ascii_lowercase())
        && name.len() <= 64
        && name
            .bytes()
            .all(|c| c.is_ascii_lowercase() || c.is_ascii_digit())
}

fn word(name: &str) -> bool {
    name.starts_with(|c: char| c.is_ascii_alphabetic())
        && name.len() <= 48
        && name.bytes().all(|c| c.is_ascii_alphanumeric() || c == b'_')
}

fn validate(id: &str, p: &PluginPackage) -> Result<(), ApiError> {
    let m = &p.manifest;
    if m.id != id
        || !identifier(id)
        || m.title.trim().is_empty()
        || m.title.chars().count() > 60
        || m.description.trim().is_empty()
        || m.description.chars().count() > 512
        || m.icon.is_empty()
        || m.icon.len() > 48
        || !m
            .icon
            .bytes()
            .all(|c| c.is_ascii_alphanumeric() || c == b'-')
        || m.version.trim().is_empty()
        || m.version.len() > 40
        || m.surfaces.len() > 2
        || !m.surfaces.iter().any(|s| s == "sidebar")
        || m.surfaces
            .iter()
            .any(|s| !matches!(s.as_str(), "sidebar" | "fullscreen"))
        || m.actions.len() > 64
        || !m
            .actions
            .iter()
            .any(|a| a.kind == "read" && a.params.is_empty())
        || p.web.trim().is_empty()
        || p.web.len() > 2097152
        || p.backend.trim().is_empty()
        || p.backend.len() > 524288
        || p.worker
            .as_ref()
            .is_some_and(|s| s.trim().is_empty() || s.len() > 524288)
    {
        return Err(invalid());
    }
    let mut names = BTreeSet::new();
    for spec in &m.actions {
        let mut params = BTreeSet::new();
        if !names.insert(&spec.kind)
            || !word(&spec.kind)
            || spec.description.trim().is_empty()
            || spec.description.chars().count() > 512
            || spec.params.len() > 16
            || spec
                .params
                .iter()
                .any(|s| !word(s) || s == "kind" || !params.insert(s))
        {
            return Err(invalid());
        }
    }
    network::validate(p)
}

fn revision(state: &Value) -> Result<u64, ApiError> {
    Revision::deserialize(state)
        .map(|s| s.revision)
        .map_err(rejected)
}

type Packages = Vec<Arc<PluginPackage>>;
async fn load(host: &NativeTurns, cache: &mut Option<Packages>) -> Result<Packages, ApiError> {
    if let Some(list) = cache {
        return Ok(list.clone());
    }
    let rows = host
        .0
        .store
        .plugin_state(PACKAGES.into(), State::List)
        .await?
        .into_value();
    let map: BTreeMap<String, PluginPackage> = serde_json::from_value(rows).map_err(corrupt)?;
    let list: Packages = map.into_values().map(Arc::new).collect();
    *cache = Some(list.clone());
    Ok(list)
}

pub(super) async fn catalog(host: &NativeTurns) -> Result<PluginCatalog, ApiError> {
    let mut cache = host.0.plugins.packages.lock().await;
    let plugins = load(host, &mut cache)
        .await?
        .iter()
        .map(|p| p.manifest.clone())
        .collect();
    Ok(PluginCatalog { plugins })
}

async fn find(host: &NativeTurns, id: &str) -> Result<Option<Arc<PluginPackage>>, ApiError> {
    let mut cache = host.0.plugins.packages.lock().await;
    Ok(load(host, &mut cache)
        .await?
        .into_iter()
        .find(|p| p.manifest.id == id))
}

pub(super) async fn package(host: &NativeTurns, id: String) -> Result<PluginPackage, ApiError> {
    find(host, &id)
        .await?
        .ok_or_else(|| error(404, "Plugin is not installed."))
        .and_then(|p| {
            enabled(&p)?;
            Ok((*p).clone())
        })
}

async fn publish(
    host: &NativeTurns,
    id: String,
    p: Option<Arc<PluginPackage>>,
) -> Result<(), ApiError> {
    let mut cache = host.0.plugins.packages.lock().await;
    let mut list = load(host, &mut cache).await?;
    list.retain(|entry| entry.manifest.id != id);
    let op = if let Some(package) = p {
        if list.len() >= LIMIT {
            return Err(error(409, "Too many installed plugins."));
        }
        let value = serde_json::to_value(&*package).map_err(corrupt)?;
        list.push(package);
        list.sort_by(|a, b| a.manifest.id.cmp(&b.manifest.id));
        State::Set(id, value)
    } else {
        State::Delete(id)
    };
    // A cancelled request can still commit on the store thread.
    *cache = None;
    host.0.store.plugin_state(PACKAGES.into(), op).await?;
    *cache = Some(list);
    Ok(())
}

async fn save(host: &NativeTurns, id: String, snapshot: &PluginSnapshot) -> Result<(), ApiError> {
    let value = serde_json::to_value(snapshot).map_err(corrupt)?;
    host.0
        .store
        .plugin_state(id, State::Set(KEY.into(), value))
        .await?;
    Ok(())
}

fn enabled(package: &PluginPackage) -> Result<(), ApiError> {
    if package.manifest.disabled == Some(true) {
        return Err(error(409, "Enable this plugin first."));
    }
    Ok(())
}

async fn read(host: &NativeTurns, id: &str) -> Result<PluginSnapshot, ApiError> {
    let old = host
        .0
        .store
        .plugin_state(id.into(), State::Get(KEY.into()))
        .await?
        .into_value();
    if old.is_null() {
        return Ok(PluginSnapshot::new(false, None));
    }
    serde_json::from_value(old).map_err(corrupt)
}

fn digest(package: &PluginPackage) -> Result<&str, ApiError> {
    package.manifest.digest.as_deref().ok_or_else(changed)
}

// Include a fresh activation nonce. A stale tool grant cannot revive on re-enable or reinstall.
fn activate(package: &mut PluginPackage, disabled: bool) -> Result<(), ApiError> {
    package.manifest.disabled = disabled.then_some(true);
    package.manifest.digest = None;
    let mut nonce = [0; 16];
    getrandom::fill(&mut nonce).map_err(corrupt)?;
    let mut bytes = vis_codec::json::to_vec(package).map_err(rejected)?;
    bytes.extend_from_slice(&nonce);
    package.manifest.digest = Some(sha256_hex(&bytes));
    Ok(())
}

async fn open(host: &NativeTurns, p: &PluginPackage) -> Result<PluginSnapshot, ApiError> {
    let id = &p.manifest.id;
    let snapshot = read(host, id).await?;
    let request = serde_json::from_value(
        serde_json::to_value(Initial {
            kind: Operation::Read,
        })
        .map_err(corrupt)?,
    )
    .map_err(corrupt)?;
    let input = PluginInvocation::new(id.clone(), snapshot.state, request);
    let next = host
        .0
        .plugins
        .runtime
        .invoke(id, digest(p)?, None, &p.backend, &input)
        .await?;
    if let Some(state) = input.state {
        if state != next {
            return Err(error(409, "Plugin cannot open existing data."));
        }
        return Ok(PluginSnapshot::new(true, Some(next)));
    }
    if revision(&next)? != 0 {
        return Err(invalid());
    }
    let result = PluginSnapshot::new(true, Some(next));
    save(host, id.clone(), &result).await?;
    Ok(result)
}

async fn manage(
    host: &NativeTurns,
    command: PluginCommand,
    active: Option<&PluginPackage>,
) -> Result<PluginSnapshot, ApiError> {
    let id = command.id;
    let was_disabled = active.is_some_and(|p| p.manifest.disabled == Some(true));
    let disabled = match command.operation {
        Operation::Install | Operation::Permissions => was_disabled,
        Operation::Disable => true,
        Operation::Enable => false,
        Operation::Uninstall => {
            publish(host, id.clone(), None).await?;
            host.0.plugins.runtime.stop(&id).await;
            return Ok(PluginSnapshot::new(false, None));
        }
        Operation::Worker | Operation::Read | Operation::Dispatch => return Err(invalid()),
    };
    let mut package = if command.operation == Operation::Install {
        let p = command.package.ok_or_else(invalid)?;
        validate(&id, &p)?;
        p
    } else {
        active.ok_or_else(changed)?.clone()
    };
    if let Some(grants) = command.grants {
        network::replace(&mut package, grants)?;
    }
    activate(&mut package, disabled)?;
    let runtime = &host.0.plugins.runtime;
    runtime.stop(&id).await;
    // Updating a disabled package must never execute its code.
    let result = if disabled || command.operation == Operation::Permissions {
        PluginSnapshot::new(true, None)
    } else {
        match open(host, &package).await {
            Ok(snapshot) => snapshot,
            Err(reason) => {
                runtime.stop(&id).await;
                return Err(reason);
            }
        }
    };
    if let Err(reason) = publish(host, id.clone(), Some(Arc::new(package))).await {
        runtime.stop(&id).await;
        return Err(reason);
    }
    Ok(result)
}

fn check_action(p: &PluginPackage, request: &Object) -> Result<Action, ApiError> {
    if json_len(request) > 65536 {
        return Err(error(413, "Plugin action exceeds 64 KiB."));
    }
    let action = Action::deserialize(request).map_err(rejected)?;
    let spec = p
        .manifest
        .actions
        .iter()
        .find(|a| a.kind == action.kind)
        .ok_or_else(invalid)?;
    if request.len() != spec.params.len().saturating_add(1)
        || !spec.params.iter().all(|key| request.contains_key(key))
    {
        return Err(invalid());
    }
    Ok(action)
}

async fn current(host: &NativeTurns, id: &str, fingerprint: &str) -> Result<(), ApiError> {
    let active = find(host, id).await?.ok_or_else(changed)?;
    if digest(&active)? != fingerprint {
        return Err(changed());
    }
    Ok(())
}

// Enqueue under the same lock as stop(). Only the wait runs outside the lock.
// An old request can neither restart a disabled worker nor evict a new installation.
async fn call(
    host: &NativeTurns,
    lane: &Lane,
    fingerprint: &str,
    session: Option<&str>,
    source: &str,
    input: &PluginInvocation,
    permit: Option<network::Permit>,
) -> Result<Value, ApiError> {
    let pending = {
        let _guard = lane.changes.lock().await;
        current(host, &input.id, fingerprint).await?;
        host.0
            .plugins
            .runtime
            .enqueue_network(&input.id, fingerprint, session, source, input, permit)
            .await?
    };
    pending.wait().await
}

async fn dispatch(
    host: &NativeTurns,
    lane: &Lane,
    p: &PluginPackage,
    command: PluginCommand,
) -> Result<PluginSnapshot, ApiError> {
    let id = command.id;
    let fingerprint = digest(p)?;
    let request = command.action.ok_or_else(invalid)?;
    let action = check_action(p, &request)?;
    let permit = network::permit(host, p, &action.kind)?;
    let sid = if command.operation == Operation::Worker {
        let sid = command
            .sid
            .filter(|s| !s.is_empty() && s.len() <= 128)
            .ok_or_else(invalid)?;
        if host.0.store.session_scope(sid.clone()).await?.is_none() {
            return Err(error(404, "Unknown plugin session."));
        }
        Some(sid)
    } else {
        None
    };
    let observation = action.kind == "read";
    let _writer = if observation {
        None
    } else {
        Some(lane.writes.lock().await)
    };
    let snapshot = {
        let _guard = lane.changes.lock().await;
        current(host, &id, fingerprint).await?;
        read(host, &id).await?
    };
    let revision_before = revision(snapshot.state.as_ref().ok_or_else(invalid)?)?;
    if !observation && sid.is_none() && command.revision != Some(revision_before) {
        return Err(changed());
    }
    let mut input = PluginInvocation::new(id.clone(), snapshot.state, request);
    input.sid = sid;
    if let (Some(sid), Some(source)) = (&input.sid, &p.worker) {
        let response = call(host, lane, fingerprint, Some(sid), source, &input, None).await?;
        current(host, &id, fingerprint).await?;
        let reply: PluginWorkerReply = serde_json::from_value(response).map_err(rejected)?;
        match reply.kind {
            PluginWorkerReplyKind::Reply if reply.action.is_none() && !reply.result.is_absent() => {
                return Ok(PluginSnapshot {
                    result: reply.result,
                    ..PluginSnapshot::new(true, None)
                });
            }
            PluginWorkerReplyKind::Dispatch if !observation && reply.result.is_absent() => {
                let forwarded = reply.action.ok_or_else(invalid)?;
                if check_action(p, &forwarded)?.kind != action.kind {
                    return Err(rejected(()));
                }
                input.request = forwarded;
            }
            PluginWorkerReplyKind::Reply | PluginWorkerReplyKind::Dispatch => {
                return Err(rejected(()));
            }
        }
    }
    if observation {
        return Ok(PluginSnapshot::new(true, input.state));
    }
    let next = call(host, lane, fingerprint, None, &p.backend, &input, permit).await?;
    if revision(&next)? != revision_before.saturating_add(1)
        || revision_before >= 9_007_199_254_740_991
    {
        return Err(rejected(()));
    }
    let _commit = lane.changes.lock().await;
    current(host, &id, fingerprint).await?;
    let result = PluginSnapshot::new(true, Some(next));
    save(host, id, &result).await?;
    Ok(result)
}

pub(super) async fn run(
    host: &NativeTurns,
    command: PluginCommand,
) -> Result<PluginSnapshot, ApiError> {
    if !identifier(&command.id)
        || (command.operation != Operation::Install && command.package.is_some())
        || (command.operation != Operation::Worker && command.sid.is_some())
        || (command.operation == Operation::Permissions) != command.grants.is_some()
    {
        return Err(invalid());
    }
    let lane = host.0.plugins.lane(&command.id).await;
    let guard = lane.changes.lock().await;
    let active = find(host, &command.id).await?;
    if command.operation == Operation::Read && active.is_none() {
        return Ok(PluginSnapshot::new(false, None));
    }
    if command.operation != Operation::Install && active.is_none() {
        return Err(error(409, "Install this plugin first."));
    }
    if (command.operation != Operation::Read || command.digest.is_some())
        && active.as_ref().and_then(|p| p.manifest.digest.as_ref()) != command.digest.as_ref()
    {
        return Err(changed());
    }
    match command.operation {
        Operation::Install
        | Operation::Uninstall
        | Operation::Enable
        | Operation::Disable
        | Operation::Permissions => manage(host, command, active.as_deref()).await,
        Operation::Read | Operation::Dispatch | Operation::Worker => {
            let p = active.ok_or_else(changed)?;
            enabled(&p)?;
            if command.operation == Operation::Read {
                return read(host, &command.id).await;
            }
            drop(guard);
            // Stay inside the Companion and SDK request deadlines, including time queued.
            tokio::time::timeout(
                std::time::Duration::from_secs(28),
                dispatch(host, &lane, &p, command),
            )
            .await
            .map_err(|_| error(504, "The plugin exceeded its execution deadline."))?
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::turns::behavior_tests::{Harness, Home, Scripted};

    fn sample() -> PluginPackage {
        serde_json::from_str(r#"{
            "manifest":{"id":"counter","title":"Counter","description":"Count","version":"1","icon":"list",
                "surfaces":["sidebar"],"actions":[
                {"kind":"read","params":[],"description":"Read"},
                {"kind":"increment","params":[],"description":"Count"}]},
            "backend":"globalThis.invoke=({state,request})=>request.kind==='read'?(state??{revision:0}):{revision:state.revision+1}",
            "web":"document.body.textContent='Counter'"
        }"#).unwrap()
    }

    #[tokio::test]
    async fn install_replace_reject_stale_grants_and_recover_data() {
        let home = Home::new();
        let h = harness(&home).await;
        let command = |op| PluginCommand::new("counter".into(), op);
        let mut install = command(Operation::Install);
        install.package = Some(sample());
        assert!(catalog(&h.turns).await.unwrap().plugins.is_empty());
        let installed = run(&h.turns, install.clone()).await.unwrap();
        assert!(installed.installed);
        let digest = package(&h.turns, "counter".into())
            .await
            .unwrap()
            .manifest
            .digest;
        let mut add = command(Operation::Dispatch);
        add.action = Some(serde_json::from_str(r#"{"kind":"increment"}"#).unwrap());
        add.revision = Some(0);
        assert_eq!(run(&h.turns, add.clone()).await.unwrap_err().status, 409);
        add.digest = digest.clone();
        let saved = run(&h.turns, add.clone()).await.unwrap();
        assert_eq!(run(&h.turns, add.clone()).await.unwrap_err().status, 409);
        install.digest = digest.clone();
        let mut broken = install.clone();
        broken.package.as_mut().unwrap().backend = "globalThis.invoke=()=>({revision:0})".into();
        assert_eq!(run(&h.turns, broken).await.unwrap_err().status, 409);
        assert_eq!(
            run(&h.turns, command(Operation::Read)).await.unwrap(),
            saved
        );
        install.package.as_mut().unwrap().manifest.version = "2".into();
        assert_eq!(run(&h.turns, install.clone()).await.unwrap(), saved);
        add.operation = Operation::Worker;
        assert_eq!(run(&h.turns, add).await.unwrap_err().status, 409);
        *h.turns.0.plugins.packages.lock().await = None;
        let mut remove = command(Operation::Uninstall);
        remove.digest = catalog(&h.turns)
            .await
            .unwrap()
            .plugins
            .pop()
            .unwrap()
            .digest;
        assert_ne!(remove.digest, digest);
        assert!(!run(&h.turns, remove).await.unwrap().installed);
        assert!(
            run(&h.turns, command(Operation::Read))
                .await
                .unwrap()
                .state
                .is_none()
        );
        install.digest = None;
        assert_eq!(run(&h.turns, install).await.unwrap(), saved);
        h.stop().await;
    }
    #[tokio::test]
    async fn network_grants_are_local_to_an_activation_and_never_imported() {
        use vis_contract::extensions::{
            PluginNetworkRule as Rule, PluginNetworkRuleMethod as Verb,
        };
        let home = Home::new();
        let h = harness(&home).await;
        let mut p = sample();
        let mut rule = Rule::new(
            "increment".into(),
            Verb::POST,
            "https://api.example.org/send".into(),
        );
        rule.bearer = Some(true);
        p.manifest.network = Some(vec![rule.clone()]);
        p.manifest.grants = Some(vec![rule.action.clone()]);
        assert_eq!(update(&h, p.clone()).await.unwrap_err().status, 400);
        p.manifest.grants = None;
        for action in ["read", "unknown"] {
            let mut bad = rule.clone();
            bad.action = action.into();
            p.manifest.network = Some(vec![bad]);
            assert_eq!(update(&h, p.clone()).await.unwrap_err().status, 400);
        }
        p.manifest.network = Some(vec![rule.clone(), rule.clone()]);
        assert_eq!(update(&h, p.clone()).await.unwrap_err().status, 400);
        p.manifest.network = Some(vec![rule]);
        p.backend = "globalThis.invoke=async ({state,request},network)=>{if(request.kind==='read')return state??{revision:0};await network({text:'example'});return {revision:1}}".into();
        let initial = update(&h, p.clone()).await.unwrap();
        let mut call = command(&h, Operation::Dispatch).await;
        call.action = Some(serde_json::from_str(r#"{"kind":"increment"}"#).unwrap());
        call.revision = Some(0);
        assert_eq!(run(&h.turns, call.clone()).await.unwrap_err().status, 403);
        let mut grant = command(&h, Operation::Permissions).await;
        for invalid in [
            None,
            Some(vec!["unknown".into()]),
            Some(vec!["increment".into(); 2]),
        ] {
            grant.grants = invalid;
            assert_eq!(run(&h.turns, grant.clone()).await.unwrap_err().status, 400);
        }
        grant.grants = Some(vec!["increment".into()]);
        run(&h.turns, grant.clone()).await.unwrap();
        assert_eq!(run(&h.turns, grant.clone()).await.unwrap_err().status, 409);
        assert_eq!(run(&h.turns, call.clone()).await.unwrap_err().status, 409);
        *h.turns.0.plugins.packages.lock().await = None;
        let saved = package(&h.turns, "counter".into()).await.unwrap();
        assert_eq!(saved.manifest.grants, grant.grants);
        call.digest = saved.manifest.digest;
        // A missing credential never reaches the network or changes the state.
        assert_eq!(run(&h.turns, call.clone()).await.unwrap_err().status, 403);
        assert_eq!(
            run(&h.turns, command(&h, Operation::Read).await)
                .await
                .unwrap(),
            initial
        );
        run(&h.turns, command(&h, Operation::Disable).await)
            .await
            .unwrap();
        let mut revoke = command(&h, Operation::Permissions).await;
        revoke.grants = Some(Vec::new());
        run(&h.turns, revoke).await.unwrap();
        let disabled = catalog(&h.turns).await.unwrap().plugins.pop().unwrap();
        assert_eq!(disabled.disabled, Some(true));
        assert!(disabled.grants.is_none());
        run(&h.turns, command(&h, Operation::Enable).await)
            .await
            .unwrap();
        grant.digest = command(&h, Operation::Permissions).await.digest;
        run(&h.turns, grant).await.unwrap();
        update(&h, p).await.unwrap();
        let updated = package(&h.turns, "counter".into()).await.unwrap();
        assert!(updated.manifest.grants.is_none());
        call.digest = updated.manifest.digest;
        assert_eq!(run(&h.turns, call).await.unwrap_err().status, 403);
        h.stop().await;
    }

    async fn harness(home: &Home) -> Harness {
        Harness::start(
            home,
            Scripted {
                script: Default::default(),
                titles: false,
            },
            "{}",
        )
        .await
    }

    async fn command(h: &Harness, operation: Operation) -> PluginCommand {
        let mut command = PluginCommand::new("counter".into(), operation);
        command.digest = catalog(&h.turns)
            .await
            .unwrap()
            .plugins
            .pop()
            .and_then(|p| p.digest);
        command
    }

    async fn update(h: &Harness, pkg: PluginPackage) -> Result<PluginSnapshot, ApiError> {
        let mut install = command(h, Operation::Install).await;
        install.package = Some(pkg);
        run(&h.turns, install).await
    }

    #[tokio::test]
    async fn disable_persists_and_revokes_grants_without_running_an_update() {
        let home = Home::new();
        let h = harness(&home).await;
        let initial = update(&h, sample()).await.unwrap();
        let mut old = command(&h, Operation::Dispatch).await;
        old.revision = Some(0);
        old.action = Some(serde_json::from_str(r#"{"kind":"increment"}"#).unwrap());
        run(&h.turns, command(&h, Operation::Disable).await)
            .await
            .unwrap();
        *h.turns.0.plugins.packages.lock().await = None;
        let manifest = catalog(&h.turns).await.unwrap().plugins.pop().unwrap();
        assert_eq!(manifest.disabled, Some(true));
        assert_ne!(manifest.digest, old.digest);
        assert!(package(&h.turns, "counter".into()).await.is_err());
        assert!(
            run(&h.turns, command(&h, Operation::Read).await)
                .await
                .is_err()
        );
        let mut bad = sample();
        bad.backend = "throw Error('disabled')".into();
        assert!(update(&h, bad).await.unwrap().state.is_none());
        assert!(
            run(&h.turns, command(&h, Operation::Enable).await)
                .await
                .is_err()
        );
        assert!(update(&h, sample()).await.unwrap().state.is_none());
        assert_eq!(
            run(&h.turns, command(&h, Operation::Enable).await)
                .await
                .unwrap(),
            initial
        );
        assert_eq!(run(&h.turns, old).await.unwrap_err().status, 409);
        h.stop().await;
    }

    #[tokio::test]
    async fn workers_isolate_sessions_and_cannot_turn_reads_into_writes() {
        let home = Home::new();
        let h = harness(&home).await;
        let mut pkg = sample();
        pkg.worker = Some("let calls=0; globalThis.invoke=async ({sid,request})=>{
            if(!sid) throw Error();
            return request.kind==='read'?{kind:'reply',result:++calls}:{kind:'dispatch',action:request}
        }".into());
        let original = update(&h, pkg.clone()).await.unwrap();
        let mut tool = command(&h, Operation::Worker).await;
        tool.action = Some(serde_json::from_str(r#"{"kind":"read"}"#).unwrap());
        assert!(run(&h.turns, tool.clone()).await.is_err());
        tool.sid = Some("unknown".into());
        assert!(run(&h.turns, tool.clone()).await.is_err());
        let a = h.session(Some("one")).await;
        let b = h.session(Some("two")).await;
        for (sid, count) in [(&a, 1), (&b, 1), (&a, 2)] {
            tool.sid = Some(sid.clone());
            let reply = run(&h.turns, tool.clone()).await.unwrap();
            assert_eq!(reply.result.value(), Some(&Value::from(count)));
            assert!(reply.state.is_none());
        }
        let read = command(&h, Operation::Read).await;
        assert_eq!(run(&h.turns, read.clone()).await.unwrap(), original);
        let mut add = tool.clone();
        add.action = Some(serde_json::from_str(r#"{"kind":"increment"}"#).unwrap());
        let (first, second) = tokio::join!(run(&h.turns, add.clone()), run(&h.turns, add));
        assert!(first.is_ok() && second.is_ok());
        let saved = run(&h.turns, read).await.unwrap();
        assert_eq!(revision(saved.state.as_ref().unwrap()).unwrap(), 2);
        pkg.worker =
            Some("globalThis.invoke=()=>({kind:'dispatch',action:{kind:'increment'}})".into());
        update(&h, pkg).await.unwrap();
        tool.digest = command(&h, Operation::Worker).await.digest;
        assert!(run(&h.turns, tool).await.is_err());
        assert_eq!(
            run(&h.turns, command(&h, Operation::Read).await)
                .await
                .unwrap(),
            saved
        );
        h.stop().await;
    }

    #[tokio::test]
    async fn disabling_a_busy_server_cancels_the_write_without_losing_state() {
        let home = Home::new();
        let h = harness(&home).await;
        let mut pkg = sample();
        pkg.backend = "globalThis.invoke=async ({state,request})=>{
            if(request.kind==='read')return state??{revision:0};
            await new Promise(resolve=>setTimeout(resolve,3000));
            return {revision:state.revision+1}
        }"
        .into();
        let original = update(&h, pkg).await.unwrap();
        let mut add = command(&h, Operation::Dispatch).await;
        add.revision = Some(0);
        add.action = Some(serde_json::from_str(r#"{"kind":"increment"}"#).unwrap());
        let disable = command(&h, Operation::Disable).await;
        let host = h.turns.clone();
        let pending = tokio::spawn(async move { run(&host, add).await });
        tokio::time::sleep(std::time::Duration::from_millis(100)).await;
        tokio::time::timeout(std::time::Duration::from_secs(2), async {
            assert_eq!(
                run(&h.turns, command(&h, Operation::Read).await)
                    .await
                    .unwrap(),
                original
            );
            run(&h.turns, disable).await.unwrap();
            assert!(pending.await.unwrap().is_err());
        })
        .await
        .unwrap();
        assert_eq!(
            run(&h.turns, command(&h, Operation::Enable).await)
                .await
                .unwrap(),
            original
        );
        h.stop().await;
    }
}
