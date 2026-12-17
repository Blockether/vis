//! Keep reviewed extension workers in the scope that admitted them.

use super::*;
use crate::host::extensions::{Installed as Workers, InstalledContext};
use std::collections::BTreeSet;
use tokio::sync::{OwnedMutexGuard, RwLock, RwLockReadGuard};
use vis_gateway_core::{
    services::ApiFuture,
    store::SettingOwner,
    views::{AppLauncher, ViewHost, ViewReload},
};

#[derive(Default)]
pub(super) struct Scopes {
    rows: RefCell<Vec<ScopeRow>>,
    loading: ScopeLoads,
    reload_barrier: RwLock<()>,
}

#[derive(PartialEq, Eq)]
struct Key {
    session: String,
    root: Option<PathBuf>,
    runtime: PathBuf,
    sources: ConfigSources,
}

struct ScopeRow {
    key: Key,
    catalog: Rc<Catalog>,
    used: Instant,
}

impl ScopeRow {
    /// Only the machine-wide host scope stays. A project host scope comes from
    /// a reload, and the next reload of its root replaces it.
    fn permanent(&self) -> bool {
        self.key.session.is_empty() && self.key.root.is_none()
    }
}

impl Drop for ScopeRow {
    fn drop(&mut self) {
        self.catalog.closed.set(true);
        self.catalog.workers.stop_provider_scope();
    }
}

pub(super) struct Catalog {
    pub workers: Rc<Workers>,
    pub declarations: Vec<Value>,
    pub failed: Vec<crate::host::extensions::LoadFailure>,
    pub attachments: AttachmentOwner,
    pub prompts: RefCell<Option<Vec<vis_engine::prompt::Extension>>>,
    context_digest: Value,
    closed: Cell<bool>,
}

impl Catalog {
    /// True when its scope ended or one of its workers was revoked. A reload
    /// revokes the workers before it drops the scope. They never start again.
    pub(super) fn is_closed(&self) -> bool {
        self.closed.get() || self.workers.is_revoked()
    }

    fn reload_report(
        &self,
        home: &Path,
        user: &Path,
        root: Option<&Path>,
        sources: ConfigSources,
    ) -> vis_gateway_core::extensions::Reload {
        let mut report = vis_gateway_core::extensions::Reload::default();
        let project_dir = root.map(|root| root.join(".vis/extensions"));
        for (scope, path) in super::super::extensions::directories(home, user, root) {
            let project = scope == "project";
            let enabled = if project {
                sources.project
            } else {
                sources.global
            };
            if !enabled {
                continue;
            }
            let names: Vec<_> = self
                .declarations
                .iter()
                .filter_map(|row| row.get("name")?.as_str())
                .filter(|name| self.workers.project_names.contains(*name) == project)
                .collect();
            let failed = self
                .failed
                .iter()
                .filter(|failure| {
                    failure
                        .file
                        .as_ref()
                        .zip(project_dir.as_ref())
                        .is_some_and(|(file, dir)| file.starts_with(dir))
                        == project
                })
                .count();
            report.loaded = report
                .loaded
                .saturating_add(u64::try_from(names.len()).unwrap_or(u64::MAX));
            report.failed = report
                .failed
                .saturating_add(u64::try_from(failed).unwrap_or(u64::MAX));
            report.scopes.push(json!({"scope":scope, "dirs":[path], "loaded":names.len(), "failed":failed, "extensions":names}));
        }
        report
    }
}

pub(super) fn context_digest(catalog: Option<&Catalog>) -> Value {
    catalog.map_or_else(|| extension_digest(&[]), |row| row.context_digest.clone())
}

fn extension_digest(declarations: &[Value]) -> Value {
    let aliases: BTreeSet<_> = declarations
        .iter()
        .filter_map(Workers::advertised_alias)
        .collect();
    json!({"active_count": declarations.len(), "aliases": aliases})
}

impl Scopes {
    async fn begin_load(&self, sid: &str) -> (OwnedMutexGuard<()>, RwLockReadGuard<'_, ()>) {
        let session = self.loading.lock(sid).await;
        (session, self.reload_barrier.read().await)
    }

    fn keep(&self, key: Key, catalog: Rc<Catalog>) {
        self.rows.borrow_mut().push(ScopeRow {
            key,
            catalog,
            used: Instant::now(),
        });
    }

    pub(super) fn admitted(
        &self,
        sid: &str,
        root: Option<&Path>,
        sources: ConfigSources,
        runtime: &Path,
    ) -> Option<Rc<Catalog>> {
        self.rows
            .borrow()
            .iter()
            .find(|row| {
                row.key.session == sid
                    && row.key.root.as_deref() == root
                    && row.key.sources == sources
                    && row.key.runtime == runtime
                    && row.catalog.workers.is_active()
            })
            .map(|row| row.catalog.clone())
    }

    /// Kept scopes and their live workers.
    /// Scopes, worker lanes and worker processes.
    pub(super) fn counts(&self) -> (usize, usize, usize) {
        let rows = self.rows.borrow();
        let (workers, processes) = rows.iter().fold((0_usize, 0_usize), |(lanes, procs), row| {
            let workers = &row.catalog.workers;
            (
                lanes.saturating_add(workers.live_workers()),
                procs.saturating_add(workers.live_processes()),
            )
        });
        (rows.len(), workers, processes)
    }

    #[cfg(test)]
    pub(super) fn loading_for(&self, sid: &str) -> bool {
        let gates = self.loading.sessions.borrow();
        gates.get(sid).is_some_and(|gate| gate.strong_count() != 0)
    }

    fn discard(&self, retain: impl FnMut(&ScopeRow) -> bool) {
        self.rows.borrow_mut().retain(retain);
    }

    pub(super) async fn reload(&self, root: Option<&Path>) {
        let _load = self.reload_barrier.write().await;
        let root = root.map(|root| root.canonicalize().unwrap_or_else(|_| root.into()));
        self.discard(|row| root.is_some() && row.key.root != root);
    }

    pub(super) async fn release(&self, sid: &str) {
        let _load = self.begin_load(sid).await;
        self.discard(|row| row.key.session != sid);
    }

    fn reap(&self, gateway: &vis_gateway_core::Gateway, ttl: Duration, max: usize) -> bool {
        let Ok(_load) = self.reload_barrier.try_write() else {
            return false;
        };
        let mut rows = self.rows.borrow_mut();
        let count = rows.len();
        expire(
            &mut rows,
            Instant::now(),
            ttl,
            max,
            |row| {
                gateway.services().events.working(&row.key.session)
                    || row.catalog.workers.is_busy()
                    || Rc::strong_count(&row.catalog) > 1
            },
            |row| gateway.views().owns_open_extension_view(&row.key.session),
        );
        rows.len() != count
    }
}

/// Drop the scopes idle for `ttl`, then the oldest idle ones above `max`.
fn expire(
    rows: &mut Vec<ScopeRow>,
    now: Instant,
    ttl: Duration,
    max: usize,
    busy: impl Fn(&ScopeRow) -> bool,
    viewed: impl Fn(&ScopeRow) -> bool,
) {
    let mut idle = Vec::new();
    let mut index = 0_usize;
    rows.retain_mut(|row| {
        if row.permanent() || busy(row) || viewed(row) {
            row.used = now;
        } else {
            if !ttl.is_zero() && now.duration_since(row.used) >= ttl {
                return false;
            }
            idle.push((row.used, index));
        }
        index = index.saturating_add(1);
        true
    });
    if max != 0 && idle.len() > max {
        idle.sort_unstable();
        idle.truncate(idle.len().saturating_sub(max));
        idle.sort_unstable_by_key(|&(_, i)| i);
        for (_, i) in idle.into_iter().rev() {
            rows.swap_remove(i);
        }
    }
}

impl Installed {
    pub(super) fn schedule_scope_reaper(self: &Rc<Self>) {
        let limit = |name, default| {
            env::var(name)
                .ok()
                .and_then(|value| value.trim().parse::<i64>().ok())
                .unwrap_or(default)
                .max(0) as u64
        };
        // The session sandbox has its own `VIS_ENV_*` limits in `retained`.
        let ttl = Duration::from_millis(limit("VIS_EXTENSION_IDLE_TTL_MS", 180_000));
        let max = limit("VIS_EXTENSION_CACHE_MAX", 8) as usize;
        let period = Duration::from_millis(limit("VIS_EXTENSION_REAPER_INTERVAL_MS", 15_000));
        if period.is_zero() || (ttl.is_zero() && max == 0) {
            return;
        }
        let weak = Rc::downgrade(self);
        crate::server::spawn_local(Box::pin(async move {
            loop {
                tokio::time::sleep(period).await;
                let Some(host) = weak.upgrade() else {
                    break;
                };
                let gateway = host.gateway.borrow().upgrade();
                let Some(gw) = gateway else {
                    break;
                };
                if host.extension_scopes.reap(&gw, ttl, max) {
                    host.provider_scopes.reap();
                    gw.views().retire_extension_views(&gw, None).await;
                }
            }
        }));
    }

    /// The live catalog of the session of a turn.
    pub(super) async fn turn_catalog(
        &self,
        facts: &SessionFacts,
        sources: ConfigSources,
        runtime: Arc<Package>,
    ) -> io::Result<Rc<Catalog>> {
        let root = facts.root.as_ref().map(PathBuf::from);
        self.extension_scope(&facts.session.id, root, sources, runtime)
            .await
    }

    pub(super) fn extension_scope<'a>(
        &'a self,
        sid: &'a str,
        root: Option<PathBuf>,
        sources: ConfigSources,
        runtime: Arc<Package>,
    ) -> vis_gateway_core::ports::LocalBoxFuture<'a, io::Result<Rc<Catalog>>> {
        Box::pin(async move {
            let resources = self
                .resources
                .as_deref()
                .ok_or_else(|| io::Error::other("The extension runtime is not available."))?;
            let key = Key {
                session: sid.into(),
                root: root.map(|root| root.canonicalize().unwrap_or(root)),
                runtime: runtime.root().into(),
                sources,
            };
            let scopes = &self.extension_scopes;
            let _load = scopes.begin_load(sid).await;
            if let Some(catalog) = scopes
                .rows
                .borrow_mut()
                .iter_mut()
                .find(|row| row.key == key && row.catalog.workers.is_active())
                .map(|row| {
                    row.used = Instant::now();
                    row.catalog.clone()
                })
            {
                return Ok(catalog);
            }
            scopes.discard(|row| {
                let other = sid.is_empty() || row.key.session != sid;
                // A turn can use a folder of the project as its root. Its scope
                // and the scope of the session root must not end each other.
                let held = row.key.root != key.root
                    && row.key.sources == key.sources
                    && row.key.runtime == key.runtime
                    && Rc::strong_count(&row.catalog) > 1;
                row.key != key && (other || held)
            });
            let attachments = AttachmentOwner::default();
            let (workers, declarations, failed) = Workers::load_report(
                self.home.clone(),
                key.root.clone(),
                resources,
                sources,
                runtime,
                InstalledContext {
                    store: self.store.clone(),
                    session: sid.into(),
                    attachments: attachments.clone(),
                    // A project-scoped host worker cannot open a machine-wide app.
                    gateway: if sid.is_empty() && key.root.is_some() {
                        Weak::new()
                    } else {
                        self.gateway.borrow().clone()
                    },
                },
            )
            .await?;
            crate::host::extensions::rebuild::start(&self.gateway.borrow());
            let catalog = Rc::new(Catalog {
                workers: Rc::new(workers),
                context_digest: extension_digest(&declarations),
                declarations,
                failed,
                attachments,
                prompts: RefCell::default(),
                closed: Cell::default(),
            });
            scopes.keep(key, catalog.clone());
            Ok(catalog)
        })
    }

    async fn command_scope(&self, facts: &SessionFacts) -> Result<Option<Rc<Catalog>>, ApiError> {
        let id = &facts.session.runtime_id;
        let Some(package) = self.package(id) else {
            return Ok(None);
        };
        if self.resources.is_none() {
            return Ok(None);
        }
        let sources = self.prompt_sources(facts).await?;
        self.extension_scope(
            &facts.session.id,
            facts.root.as_ref().map(PathBuf::from),
            sources,
            package,
        )
        .await
        .map(Some)
        .map_err(|_| runtime_unavailable(id))
    }

    pub(in crate::host) async fn command_rows(
        &self,
        facts: &SessionFacts,
    ) -> Result<Vec<Value>, ApiError> {
        Ok(self
            .command_scope(facts)
            .await?
            .map_or_else(Vec::new, |scope| scope.workers.command_rows()))
    }

    pub(in crate::host) async fn resolve_command(
        &self,
        facts: &SessionFacts,
        name: &str,
        raw: &str,
        args: &str,
    ) -> Result<Option<vis_gateway_core::extensions::CommandCall>, ApiError> {
        Ok(self
            .command_scope(facts)
            .await?
            .and_then(|scope| scope.workers.resolve_command(facts, name, raw, args)))
    }

    pub(crate) async fn reload_session(
        &self,
        sid: String,
    ) -> Result<vis_gateway_core::extensions::Reload, ApiError> {
        let _load = self.extension_reload.lock().await;
        let facts = self
            .store
            .session_get(sid.clone())
            .await?
            .ok_or_else(|| ApiError::new(404, "not-found", "Session not found"))?;
        let runtime = &facts.session.runtime_id;
        let package = self
            .package(runtime)
            .ok_or_else(|| runtime_unavailable(runtime))?;
        let sources = self.prompt_sources(&facts).await?;
        let root = facts.root.as_ref().map(PathBuf::from);
        let (home, user) = host_roots(&self.home).map_err(|_| config_error())?;

        self.retained.reload_session(&sid);
        self.prompt_cache.reload_session(&facts, sources);
        super::super::extensions::release_worker_views(&sid);
        self.release_extension_session(&sid).await;
        let catalog = self
            .extension_scope(&sid, root.clone(), sources, package)
            .await
            .map_err(|_| runtime_unavailable(runtime))?;
        Ok(catalog.reload_report(&home, &user, root.as_deref(), sources))
    }

    pub(crate) async fn release_extension_session(&self, sid: &str) {
        self.extension_scopes.release(sid).await;
        self.provider_scopes.release(sid);
        let gateway = self.gateway.borrow().upgrade();
        if let Some(gw) = gateway {
            gw.views().retire_extension_views(&gw, Some(sid)).await;
        }
    }

    async fn reconnect_extension(&self, call: ViewReload) -> Result<bool, ApiError> {
        if let Some(sid) = call.session.as_deref() {
            let Some(facts) = self.store.session_get(sid.into()).await? else {
                return Ok(false);
            };
            if self
                .gateway
                .borrow()
                .upgrade()
                .is_some_and(|gw| gw.services().events.working(sid))
            {
                return Ok(false);
            }
            let id = &facts.session.runtime_id;
            let Some(package) = self.package(id) else {
                return Ok(false);
            };
            let settings = self
                .store
                .settings_read(SettingOwner::Session(sid.into()))
                .await?;
            let sources = ConfigSources::from_saved(settings.get(vis_config::SESSION_SOURCES));
            let root = facts.root.as_ref().map(PathBuf::from);
            if let Ok(catalog) = self
                .extension_scope(sid, root.clone(), sources, package)
                .await
            {
                return Ok(catalog
                    .workers
                    .reopen_app(call, root.as_deref(), Some(&facts.session.channel))
                    .await);
            }
            return Ok(false);
        }
        for package in &self.packages {
            if let Ok(catalog) = self
                .extension_scope(
                    "",
                    None,
                    ConfigSources {
                        global: true,
                        project: false,
                    },
                    package.clone(),
                )
                .await
                && catalog
                    .declarations
                    .iter()
                    .any(|row| row["name"] == call.extension)
            {
                return Ok(catalog.workers.reopen_app(call, None, None).await);
            }
        }
        Ok(false)
    }
}

fn app_launcher(
    app: &Value,
    extension: &str,
    role: &str,
    workers: &Workers,
) -> Option<AppLauncher> {
    let key = app.get("key")?.as_str()?;
    if app.get("placement").and_then(Value::as_str) != Some("session")
        || app.pointer("/surfaces/session").and_then(Value::as_str) == Some("off")
        || app
            .get("roles")
            .and_then(Value::as_array)
            .is_some_and(|roles| !roles.iter().any(|one| one == role))
        || !workers.has_app(extension, key)
    {
        return None;
    }
    Some(AppLauncher {
        extension: extension.into(),
        key: key.into(),
        title: app.get("title")?.as_str()?.into(),
        icon: app.get("icon").and_then(Value::as_str).map(str::to_owned),
    })
}

impl ViewHost for Installed {
    fn launchers<'a>(
        &'a self,
        facts: &'a SessionFacts,
        role: &'a str,
    ) -> ApiFuture<'a, Vec<AppLauncher>> {
        Box::pin(async move {
            let runtime = &facts.session.runtime_id;
            let Some(package) = self.package(runtime) else {
                return Ok(Vec::new());
            };
            let sources = self.prompt_sources(facts).await?;
            let catalog = self
                .extension_scope(
                    &facts.session.id,
                    facts.root.as_ref().map(PathBuf::from),
                    sources,
                    package,
                )
                .await
                .map_err(|_| runtime_unavailable(runtime))?;
            Ok(catalog
                .declarations
                .iter()
                .flat_map(|declaration| {
                    let workers = &catalog.workers;
                    let extension = declaration.get("name").and_then(Value::as_str);
                    declaration
                        .get("apps")
                        .and_then(Value::as_array)
                        .into_iter()
                        .flatten()
                        .filter_map(move |app| app_launcher(app, extension?, role, workers))
                })
                .collect())
        })
    }

    fn reconnect(&self, call: ViewReload) -> ApiFuture<'_, bool> {
        Box::pin(self.reconnect_extension(call))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn row(session: &str, root: Option<&str>, used: Instant) -> ScopeRow {
        ScopeRow {
            key: Key {
                session: session.into(),
                root: root.map(PathBuf::from),
                runtime: PathBuf::from("/runtime"),
                sources: ConfigSources::default(),
            },
            catalog: Rc::new(Catalog {
                workers: Rc::default(),
                declarations: Vec::new(),
                failed: Vec::new(),
                attachments: AttachmentOwner::default(),
                prompts: RefCell::default(),
                context_digest: Value::Null,
                closed: Cell::default(),
            }),
            used,
        }
    }

    fn kept(rows: &[ScopeRow]) -> Vec<(&str, Option<&Path>)> {
        rows.iter()
            .map(|row| (row.key.session.as_str(), row.key.root.as_deref()))
            .collect()
    }

    #[tokio::test]
    async fn scope_load_blocks_only_its_session_and_reload() {
        use std::task::{Context, Waker};

        let scopes = Scopes::default();
        let first = scopes.begin_load("one").await;
        let mut cx = Context::from_waker(Waker::noop());
        let mut same = std::pin::pin!(scopes.begin_load("one"));
        assert!(same.as_mut().poll(&mut cx).is_pending());
        let mut other = std::pin::pin!(scopes.release("two"));
        assert!(other.as_mut().poll(&mut cx).is_ready());
        let mut reload = std::pin::pin!(scopes.reload(None));
        assert!(reload.as_mut().poll(&mut cx).is_pending());
        scopes
            .rows
            .borrow_mut()
            .push(row("one", None, Instant::now()));
        drop(first);
        reload.await;
        assert!(scopes.rows.borrow().is_empty());
        drop(same.await);
    }

    #[tokio::test]
    async fn reloading_a_session_keeps_its_neighbours_in_the_same_project() {
        let scopes = Scopes::default();
        let root = Some("/tmp/worktree");
        for sid in ["", "one", "two"] {
            scopes
                .rows
                .borrow_mut()
                .push(row(sid, root, Instant::now()));
        }
        scopes.release("one").await;
        let path = Some(Path::new("/tmp/worktree"));
        assert_eq!(kept(&scopes.rows.borrow()), [("", path), ("two", path)]);
    }

    #[test]
    fn an_idle_project_host_scope_stops_its_workers() {
        let ttl = Duration::from_secs(60);
        let now = Instant::now();
        let old = now.checked_sub(Duration::from_secs(120)).unwrap();
        let mut rows = vec![
            row("", None, old),
            row("", Some("/tmp/worktree"), old),
            row("s1", Some("/tmp/worktree"), old),
            row("s2", Some("/tmp/worktree"), now),
        ];
        expire(&mut rows, now, ttl, 0, |_| false, |_| false);
        assert_eq!(
            kept(&rows),
            [("", None), ("s2", Some(Path::new("/tmp/worktree")))]
        );
    }

    #[test]
    fn idle_limit_spares_busy_and_viewed_sessions() {
        let now = Instant::now();
        let mut rows = ["view", "busy", "old", "new"]
            .into_iter()
            .enumerate()
            .map(|(i, sid)| {
                row(
                    sid,
                    None,
                    now.checked_sub(Duration::from_secs(5 - i as u64)).unwrap(),
                )
            })
            .collect();
        expire(
            &mut rows,
            now,
            Duration::ZERO,
            1,
            |r| r.key.session == "busy",
            |r| r.key.session == "view",
        );
        let mut remaining = kept(&rows);
        remaining.sort();
        assert_eq!(remaining, [("busy", None), ("new", None), ("view", None)]);
    }

    #[test]
    fn project_host_scopes_count_against_the_cache_limit() {
        let now = Instant::now();
        let ago = |secs| now.checked_sub(Duration::from_secs(secs)).unwrap();
        let mut rows: Vec<_> = [10, 9, 8, 7]
            .into_iter()
            .enumerate()
            .map(|(n, secs)| row("", Some(&format!("/p{n}")), ago(secs)))
            .collect();
        rows.push(row("", None, ago(99)));
        expire(&mut rows, now, Duration::ZERO, 2, |_| false, |_| false);
        let mut roots: Vec<_> = kept(&rows).into_iter().map(|(_, root)| root).collect();
        roots.sort();
        assert_eq!(
            roots,
            [None, Some(Path::new("/p2")), Some(Path::new("/p3"))]
        );
    }

    #[tokio::test]
    async fn startup_catalog_load_keeps_the_scope_a_turn_holds() {
        let home = std::env::temp_dir().join(NativeRandom.uuid().unwrap());
        fs::create_dir_all(&home).unwrap();
        let (store, opened, worker) = NativeStore::start(":memory:".into(), home.clone()).unwrap();
        opened.await.unwrap().unwrap();
        let host = Installed {
            store: store.clone(),
            home: home.clone(),
            configuration: Default::default(),
            packages: Vec::new(),
            _runtime_store: None,
            resources: None,
            resources_error: None,
            active_prompts: Default::default(),
            setting_catalogs: Default::default(),
            shell_states: Default::default(),
            skill_gates: Default::default(),
            prompt_cache: Default::default(),
            prompt_counter: Default::default(),
            shells: Default::default(),
            shell_context: Default::default(),
            resource_cache: Default::default(),
            gateway: RefCell::default(),
            provider_scopes: Default::default(),
            automation_runtimes: Default::default(),
            extension_reload: Default::default(),
            extension_scopes: Default::default(),
            retained: Default::default(),
        };
        let held = row("turn", None, Instant::now());
        let catalog = held.catalog.clone();
        host.extension_scopes.rows.borrow_mut().push(held);
        // The startup load ran while resumed turns held their scopes and stopped their hooks.
        host.reload_extensions(None, false).await.unwrap();
        assert!(Rc::ptr_eq(
            &host.extension_scopes.rows.borrow()[0].catalog,
            &catalog
        ));
        host.reload_extensions(None, true).await.unwrap();
        assert!(host.extension_scopes.rows.borrow().is_empty());
        drop(host);
        drop(store);
        worker.join().unwrap();
        let _ = fs::remove_dir_all(home);
    }
}
