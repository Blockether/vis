//! The registry owns executable packages. Per-plugin state survives uninstall.
use super::{ApiError, NativeTurns};
use serde::{Deserialize, Serialize};
use serde_json::Value;
use std::{
    collections::BTreeSet,
    sync::Arc,
    time::{Duration, Instant},
};
use tokio::sync::Mutex;
use vis_codec::{etag::sha256_hex, wire::json_len};
use vis_contract::extensions::{
    PluginCatalog, PluginCommand, PluginCommandOperation as Operation, PluginInvocation,
    PluginManifest, PluginPackage, PluginSnapshot,
};
use vis_gateway_core::turns::State;

const KEY: &str = "snapshot";
const PACKAGES: &str = "@packages";
const LIMIT: usize = 64;
const STATE_LIMIT: usize = 1024 * 1024;

// A fixed set of lanes bounds both contention and the number of simultaneous VMs.
#[derive(Default)]
pub(super) struct Registry {
    lanes: [Mutex<()>; 4],
    packages: Mutex<Option<Vec<Arc<PluginPackage>>>>,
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
    Ok(())
}

fn revision(state: &Value) -> Result<u64, ApiError> {
    Revision::deserialize(state)
        .map(|s| s.revision)
        .map_err(rejected)
}

// No Node, module loader, filesystem, network or host functions. Only JSON crosses.
fn execute(source: &str, input: Vec<u8>) -> Result<Value, ApiError> {
    let runtime = rquickjs::Runtime::new().map_err(rejected)?;
    runtime.set_memory_limit(32 * 1024 * 1024);
    runtime.set_max_stack_size(384 * 1024);
    let start = Instant::now();
    runtime.set_interrupt_handler(Some(Box::new(move || {
        start.elapsed() >= Duration::from_millis(300)
    })));
    let context = rquickjs::Context::full(&runtime).map_err(rejected)?;
    let output = context
        .with(|ctx| -> rquickjs::Result<_> {
            let data = ctx.json_parse(input)?;
            ctx.eval::<(), _>(source)?;
            // `invoke` is a JavaScript global, not a key of a JSON object.
            // ast-grep-ignore: json-read-by-name
            let invoke: rquickjs::Function = ctx.globals().get("invoke")?;
            let result: rquickjs::Value = invoke.call((data,))?;
            ctx.json_stringify(result)?
                .map(|s| s.to_string())
                .transpose()
        })
        .map_err(rejected)?
        .ok_or_else(invalid)?;
    if output.len() > STATE_LIMIT {
        return Err(error(413, "Plugin state exceeds 1 MiB."));
    }
    serde_json::from_str(&output).map_err(rejected)
}

async fn invoke(p: Arc<PluginPackage>, input: PluginInvocation) -> Result<Value, ApiError> {
    let bytes = vis_codec::json::to_vec(&input).map_err(rejected)?;
    // Keep the permit with the VM even if the client drops the request.
    static POOL: tokio::sync::Semaphore = tokio::sync::Semaphore::const_new(4);
    let permit = POOL.acquire().await.map_err(rejected)?;
    tokio::task::spawn_blocking(move || {
        let _permit = permit;
        execute(&p.backend, bytes)
    })
    .await
    .map_err(rejected)?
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
    let map: std::collections::BTreeMap<String, PluginPackage> =
        serde_json::from_value(rows).map_err(corrupt)?;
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
        .map(|p| (*p).clone())
        .ok_or_else(|| error(404, "Plugin is not installed."))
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

async fn install(
    host: &NativeTurns,
    command: PluginCommand,
    active: Option<&PluginManifest>,
    snapshot: PluginSnapshot,
) -> Result<PluginSnapshot, ApiError> {
    let mut package = command.package.ok_or_else(invalid)?;
    validate(&command.id, &package)?;
    package.manifest.digest = None;
    let digest = sha256_hex(&vis_codec::json::to_vec(&package).map_err(rejected)?);
    if active.is_some_and(|m| m.digest.as_deref() == Some(&digest)) {
        return Ok(snapshot);
    }
    if active.and_then(|m| m.digest.as_ref()) != command.digest.as_ref() {
        return Err(changed());
    }
    package.manifest.digest = Some(digest);
    let p = Arc::new(package);
    let input = PluginInvocation {
        id: command.id.clone(),
        state: snapshot.state.clone(),
        request: serde_json::from_value(
            serde_json::to_value(Initial {
                kind: Operation::Read,
            })
            .map_err(corrupt)?,
        )
        .map_err(corrupt)?,
    };
    let next = invoke(p.clone(), input).await?;
    if let Some(state) = snapshot.state.as_ref() {
        if *state != next {
            return Err(error(409, "Plugin cannot open existing data."));
        }
    } else if revision(&next)? != 0 {
        return Err(invalid());
    }
    let result = PluginSnapshot {
        installed: true,
        state: Some(next),
    };
    if snapshot.state.is_none() {
        save(host, command.id.clone(), &result).await?;
    }
    publish(host, command.id, Some(p)).await?;
    Ok(result)
}

pub(super) async fn run(
    host: &NativeTurns,
    command: PluginCommand,
) -> Result<PluginSnapshot, ApiError> {
    if !identifier(&command.id) {
        return Err(invalid());
    }
    let lanes = &host.0.plugins.lanes;
    let bucket = command
        .id
        .bytes()
        .fold(0usize, |acc, c| acc.wrapping_add(usize::from(c)))
        % lanes.len();
    let _guard = lanes.get(bucket).ok_or_else(invalid)?.lock().await;
    let active = find(host, &command.id).await?;
    let old = host
        .0
        .store
        .plugin_state(command.id.clone(), State::Get(KEY.into()))
        .await?
        .into_value();
    let mut snapshot: PluginSnapshot = if old.is_null() {
        PluginSnapshot {
            installed: false,
            state: None,
        }
    } else {
        serde_json::from_value(old).map_err(corrupt)?
    };
    snapshot.installed = active.is_some();
    if command.operation == Operation::Install {
        return install(
            host,
            command,
            active.as_ref().map(|p| &p.manifest),
            snapshot,
        )
        .await;
    }
    if command.package.is_some() {
        return Err(invalid());
    }
    if command.operation == Operation::Read {
        if !snapshot.installed {
            snapshot.state = None;
        } else if command.digest.is_some()
            && active
                .as_ref()
                .is_some_and(|p| p.manifest.digest != command.digest)
        {
            return Err(changed());
        }
        return Ok(snapshot);
    }
    let package = active.ok_or_else(|| error(409, "Install this plugin first."))?;
    if package.manifest.digest != command.digest {
        return Err(changed());
    }
    if command.operation == Operation::Uninstall {
        publish(host, command.id, None).await?;
        return Ok(PluginSnapshot {
            installed: false,
            state: None,
        });
    }
    let request = command.action.ok_or_else(invalid)?;
    if json_len(&request) > 65536 {
        return Err(error(413, "Plugin action exceeds 64 KiB."));
    }
    let action = Action::deserialize(&request).map_err(rejected)?;
    let spec = package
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
    if action.kind == "read" {
        return Ok(snapshot);
    }
    let current = revision(snapshot.state.as_ref().ok_or_else(invalid)?)?;
    if command.operation == Operation::Dispatch && command.revision != Some(current) {
        return Err(changed());
    }
    let input = PluginInvocation {
        id: command.id.clone(),
        state: snapshot.state.take(),
        request,
    };
    let next = invoke(package, input).await?;
    if revision(&next)? != current.saturating_add(1) || current >= 9_007_199_254_740_991 {
        return Err(rejected(()));
    }
    snapshot.state = Some(next);
    save(host, command.id, &snapshot).await?;
    Ok(snapshot)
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

    #[test]
    fn workers_have_no_host_bindings_and_enforce_budgets() {
        for source in [
            "while(true){}",
            "globalThis.invoke=()=>process.env",
            "globalThis.invoke=()=>require('fs')",
            "globalThis.invoke=()=>fetch('http://localhost')",
            "globalThis.invoke=()=>new ArrayBuffer(64000000)",
            "globalThis.invoke=()=>invoke()",
            "globalThis.invoke=()=>'x'.repeat(1048576)",
        ] {
            assert!(execute(source, b"{}".to_vec()).is_err(), "{source}");
        }
    }

    #[tokio::test]
    async fn install_replace_reject_stale_grants_and_recover_data() {
        let home = Home::new();
        let h = Harness::start(
            &home,
            Scripted {
                script: Default::default(),
                titles: false,
            },
            "{}",
        )
        .await;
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
}
