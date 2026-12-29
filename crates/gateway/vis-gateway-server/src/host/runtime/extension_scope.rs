//! Keep reviewed extension workers in the scope that admitted them.

use super::*;
use crate::host::extensions::{
    Installed as Workers, InstalledContext,
    package::manifest::{App, Declaration, Placement},
    reads,
};
use std::collections::BTreeSet;
use tokio::sync::Notify;
use vis_codec::future::BoxFuture;
use vis_contract::{
    context::Extensions,
    extensions::{ExtensionLayer, ReloadedScope},
    sessions::SlashCommand,
    view::SessionSurface,
};
use vis_gateway_core::{
    services::ApiFuture,
    store::SettingOwner,
    views::{AppLauncher, ViewHost, ViewReload},
};

#[derive(Default)]
pub(super) struct Scopes {
    rows: Lock<Vec<ScopeRow>>,
    pub(super) loading: ScopeLoads,
    /// The loads that run now. A reload starts those that it covers again, so it
    /// waits for no load and holds back no other session.
    running: Lock<Vec<(Option<PathBuf>, Weak<Notify>)>>,
    /// Ended scopes that work can still use, and running automations.
    held: Held,
}

/// Tells the scopes about the workers of a running automation.
type Watch = Box<dyn Fn(&Arc<Workers>) + Send + Sync>;
type Held = Arc<Lock<Vec<(Key, Weak<Workers>)>>>;

#[derive(Clone, PartialEq, Eq)]
struct Key {
    session: String,
    root: Option<PathBuf>,
    runtime: PathBuf,
    sources: ConfigSources,
}

struct ScopeRow {
    key: Key,
    catalog: Arc<Catalog>,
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
        self.catalog.workers.retire();
    }
}

pub(super) struct Catalog {
    pub workers: Arc<Workers>,
    pub declarations: Vec<Declaration>,
    pub failed: Vec<crate::host::extensions::LoadFailure>,
    pub attachments: AttachmentOwner,
    pub prompts: Lock<Option<Vec<prompt::Extension>>>,
    context_digest: Extensions,
}

impl Catalog {
    /// True when the next block must take a new scope: this one ended, or a
    /// cancelled tool stopped one of its workers.
    pub(super) fn is_closed(&self) -> bool {
        self.workers.is_retired() || self.workers.is_revoked()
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
        for (scope, path) in super::super::extensions::layers(home, user, root) {
            let project = scope == ExtensionLayer::Project;
            if !reads(sources, scope) {
                continue;
            }
            let names: Vec<_> = self
                .declarations
                .iter()
                .map(|row| &row.name)
                .filter(|name| self.workers.project_names.contains(*name) == project)
                .cloned()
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
            report.add(ReloadedScope {
                scope: scope.into(),
                dirs: vec![path.to_string_lossy().into_owned()],
                loaded: u64::try_from(names.len()).unwrap_or(u64::MAX),
                failed: u64::try_from(failed).unwrap_or(u64::MAX),
                extensions: names,
            });
        }
        report
    }
}

pub(super) fn context_digest(catalog: Option<&Catalog>) -> Extensions {
    catalog.map_or_else(|| extension_digest(&[]), |row| row.context_digest.clone())
}

fn extension_digest(declarations: &[Declaration]) -> Extensions {
    let aliases: BTreeSet<_> = declarations
        .iter()
        .filter_map(|row| Workers::advertised_alias(row))
        .collect();
    Extensions {
        active_count: u64::try_from(declarations.len()).unwrap_or(u64::MAX),
        aliases: aliases.into_iter().map(Into::into).collect(),
    }
}

impl Scopes {
    /// Run `load` from the start again each time that a reload covers `root`, then `keep`
    /// the result. A reload either starts the load again or ends the row that `keep` adds.
    async fn load_current<'a, T, R>(
        &self,
        root: Option<&Path>,
        load: impl Fn() -> BoxFuture<'a, T>,
        keep: impl FnOnce(T) -> R,
    ) -> R {
        loop {
            let stale = Arc::new(Notify::new());
            {
                let mut running = self.running.lock();
                running.retain(|(_, load)| load.strong_count() != 0);
                running.push((root.map(Path::to_owned), Arc::downgrade(&stale)));
            }
            let loaded = tokio::select! {
                biased;
                () = stale.notified() => continue,
                loaded = load() => loaded,
            };
            let running = self.running.lock();
            if running
                .iter()
                .any(|(_, load)| std::ptr::eq(load.as_ptr(), Arc::as_ptr(&stale)))
            {
                return keep(loaded);
            }
        }
    }

    fn keep(&self, key: Key, catalog: Arc<Catalog>) {
        self.rows.lock().push(ScopeRow {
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
    ) -> Option<Arc<Catalog>> {
        self.rows
            .lock()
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
        let rows = self.rows.lock();
        let (workers, processes) = rows.iter().fold((0_usize, 0_usize), |(lanes, procs), row| {
            let workers = &row.catalog.workers;
            (
                lanes.saturating_add(workers.live_workers()),
                procs.saturating_add(workers.live_processes()),
            )
        });
        (rows.len(), workers, processes)
    }

    fn discard(&self, mut retain: impl FnMut(&ScopeRow) -> bool) {
        self.rows.lock().retain(|row| {
            let keep = retain(row);
            if !keep {
                // A call that found this scope can still take a hold on it.
                let mut held = self.held.lock();
                held.retain(|(_, workers)| workers.strong_count() != 0);
                held.push((row.key.clone(), Arc::downgrade(&row.catalog.workers)));
            }
            keep
        });
    }

    /// Discard one catalog. Another request can have kept a newer one for the same root.
    pub(super) fn withdraw(&self, catalog: &Arc<Catalog>) {
        self.discard(|row| !Arc::ptr_eq(&row.catalog, catalog));
    }

    /// Register one running automation under the scope that approved it.
    pub(super) fn watch(
        &self,
        sid: &str,
        root: Option<PathBuf>,
        runtime: PathBuf,
        sources: ConfigSources,
    ) -> Watch {
        let held = self.held.clone();
        let key = Key {
            session: sid.into(),
            root: root.map(|root| root.canonicalize().unwrap_or(root)),
            runtime,
            sources,
        };
        Box::new(move |workers| {
            let mut held = held.lock();
            held.push((key.clone(), Arc::downgrade(workers)));
        })
    }

    pub(super) fn reload(&self, root: Option<&Path>) {
        let root = root.map(|root| root.canonicalize().unwrap_or_else(|_| root.into()));
        self.running.lock().retain(|(held, load)| {
            let covered = provider_scope::covers(root.as_deref(), held.as_deref());
            if covered && let Some(load) = load.upgrade() {
                load.notify_one();
            }
            !covered
        });
        self.discard(|row| !provider_scope::covers(root.as_deref(), row.key.root.as_deref()));
    }

    pub(super) async fn release(&self, sid: &str) {
        self.discard(|row| row.key.session != sid);
        // Once more for a load that began before this release.
        let _load = self.loading.lock(sid).await;
        self.discard(|row| row.key.session != sid);
    }

    fn reap(&self, gateway: &vis_gateway_core::Gateway, ttl: Duration, max: usize) -> bool {
        let mut rows = self.rows.lock();
        let count = rows.len();
        expire(
            &mut rows,
            Instant::now(),
            ttl,
            max,
            |row| {
                gateway.services().events.working(&row.key.session)
                    || row.catalog.workers.is_busy()
                    || row.catalog.workers.is_held()
                    || Arc::strong_count(&row.catalog) > 1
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

/// The names of the reviewed rows that are packages, not loose files.
fn approved_names(rows: &[(Declaration, bool)]) -> BTreeSet<String> {
    rows.iter()
        .filter(|(_, loose)| !loose)
        .map(|(row, _)| row.name.clone())
        .collect()
}

impl Installed {
    pub(super) fn schedule_scope_reaper(self: &Arc<Self>) {
        let limit = |name, default| {
            env::var(name)
                .ok()
                .and_then(|value| value.trim().parse::<i64>().ok())
                .unwrap_or(default)
                .try_into()
                .unwrap_or(0_u64)
        };
        // The session sandbox has its own `VIS_ENV_*` limits in `retained`.
        let ttl = Duration::from_millis(limit("VIS_EXTENSION_IDLE_TTL_MS", 180_000));
        let max = usize::try_from(limit("VIS_EXTENSION_CACHE_MAX", 8)).unwrap_or(usize::MAX);
        let period = Duration::from_millis(limit("VIS_EXTENSION_REAPER_INTERVAL_MS", 15_000));
        if period.is_zero() || (ttl.is_zero() && max == 0) {
            return;
        }
        let weak = Arc::downgrade(self);
        crate::server::spawn(Box::pin(async move {
            while Self::reap_after(&weak, period, ttl, max).await {}
        }));
    }

    /// Waits `period`, then makes one reaper pass. False once the host or its gateway is gone.
    async fn reap_after(weak: &Weak<Self>, period: Duration, ttl: Duration, max: usize) -> bool {
        tokio::time::sleep(period).await;
        let Some(host) = weak.upgrade() else {
            return false;
        };
        let gateway = host.gateway.lock().upgrade();
        let Some(gw) = gateway else {
            return false;
        };
        if host.extension_scopes.reap(&gw, ttl, max) {
            host.provider_scopes.reap();
            gw.views().retire_extension_views(&gw, None).await;
        }
        true
    }

    /// The names of the package's rows that the files approve now. None when they cannot be read.
    async fn approved_now(
        &self,
        package: Option<&Arc<Package>>,
        root: Option<PathBuf>,
        sources: ConfigSources,
    ) -> BTreeSet<String> {
        let Some((package, resources)) = package.zip(self.resources.as_deref()) else {
            return BTreeSet::new();
        };
        Workers::reviewed(self.home.clone(), root, resources, sources, package.clone())
            .await
            .map(|(rows, _)| approved_names(&rows))
            .unwrap_or_default()
    }

    /// Running work can finish on its old code after a reload, but not without an
    /// approval: stop each package that the files no longer approve. When Vis cannot
    /// read the approvals, no package keeps running.
    pub(super) async fn stop_unapproved(&self) {
        let held = {
            let mut held = self.extension_scopes.held.lock();
            held.retain(|(_, workers)| workers.strong_count() != 0);
            held.clone()
        };
        for (key, workers) in held {
            let package = self.packages.iter().find(|row| row.root() == key.runtime);
            let approved = self.approved_now(package, key.root, key.sources).await;
            if let Some(workers) = workers.upgrade() {
                workers.stop_unapproved(&approved);
            }
        }
    }

    /// The live catalog of the session of a turn.
    pub(super) async fn turn_catalog(
        &self,
        facts: &SessionFacts,
        sources: ConfigSources,
        runtime: Arc<Package>,
    ) -> io::Result<Arc<Catalog>> {
        let root = facts.root.as_ref().map(PathBuf::from);
        self.extension_scope(&facts.session.id, root, sources, runtime)
            .await
    }

    /// The empty id is the host scope. An unknown session opens nothing.
    async fn is_member_session(&self, sid: &str) -> io::Result<bool> {
        if sid.is_empty() {
            return Ok(false);
        }
        let facts = self.store.session_scope(sid.into()).await;
        let facts = facts.map_err(|_| io::Error::other("The session is not available."))?;
        facts
            .map(|facts| facts.is_member())
            .ok_or_else(|| io::Error::other("The session does not exist."))
    }

    fn no_extensions(&self, sid: &str) -> Catalog {
        let attachments = AttachmentOwner::default();
        let gateway = self.gateway.lock().clone();
        Catalog {
            workers: Arc::new(Workers::for_session(
                gateway,
                attachments.clone(),
                sid.into(),
            )),
            declarations: Vec::new(),
            failed: Vec::new(),
            attachments,
            prompts: Lock::default(),
            context_digest: extension_digest(&[]),
        }
    }

    pub(super) fn extension_scope<'a>(
        &'a self,
        sid: &'a str,
        root: Option<PathBuf>,
        sources: ConfigSources,
        runtime: Arc<Package>,
    ) -> BoxFuture<'a, io::Result<Arc<Catalog>>> {
        Box::pin(async move {
            let scopes = &self.extension_scopes;
            // Read the session under the lock: `release` waits for it, so the
            // scope of a deleted session cannot stay.
            let _load = scopes.loading.lock(sid).await;
            // Extension workers have the rights of the gateway owner.
            if self.is_member_session(sid).await? {
                return Ok(Arc::new(self.no_extensions(sid)));
            }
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
            if let Some(catalog) = scopes
                .rows
                .lock()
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
                    && Arc::strong_count(&row.catalog) > 1;
                row.key != key && (other || held)
            });
            // A project-scoped host worker cannot open a machine-wide app.
            let gateway = if sid.is_empty() && key.root.is_some() {
                Weak::new()
            } else {
                self.gateway.lock().clone()
            };
            let load = || -> BoxFuture<'_, io::Result<Catalog>> {
                Box::pin(async {
                    let attachments = AttachmentOwner::default();
                    let context = InstalledContext {
                        store: self.store.clone(),
                        session: sid.into(),
                        attachments: attachments.clone(),
                        gateway: gateway.clone(),
                    };
                    let report = Workers::load_report(
                        self.home.clone(),
                        key.root.clone(),
                        resources,
                        sources,
                        runtime.clone(),
                        context,
                    );
                    let (workers, declarations, failed) = report.await?;
                    // A session without a tool looks the same as one that never had it.
                    for failure in &failed {
                        glog!(session = sid; "Cannot load the extension {}: {}", failure.label(), failure.error);
                    }
                    Ok(Catalog {
                        workers: Arc::new(workers),
                        context_digest: extension_digest(&declarations),
                        declarations,
                        failed,
                        attachments,
                        prompts: Lock::default(),
                    })
                })
            };
            let keep = |loaded: io::Result<Catalog>| {
                let catalog = loaded.map(Arc::new);
                catalog.inspect(|catalog| scopes.keep(key.clone(), catalog.clone()))
            };
            let root = key.root.as_deref();
            let catalog = scopes.load_current(root, load, keep).await?;
            crate::host::extensions::rebuild::start(&self.gateway.lock());
            Ok(catalog)
        })
    }

    async fn command_scope(&self, facts: &SessionFacts) -> Result<Option<Arc<Catalog>>, ApiError> {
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
    ) -> Result<Vec<SlashCommand>, ApiError> {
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

        self.prompt_cache.reload_session(&facts, sources);
        self.release_extension_session(&sid).await;
        // After the scope ended: a worker that starts before this line can have old tools.
        self.retained.reload_session(&sid);
        // The rest changes other sessions and the automations of the gateway.
        if facts.is_member() {
            return Ok(Default::default());
        }
        self.stop_unapproved().await;
        let catalog = self
            .extension_scope(&sid, root.clone(), sources, package)
            .await
            .map_err(|_| runtime_unavailable(runtime))?;
        // The sessions share the automations, and nothing else here.
        let _sync = self.extension_reload.lock().await;
        self.refresh_automations(&home, &user, root.as_deref())
            .await?;
        Ok(catalog.reload_report(&home, &user, root.as_deref(), sources))
    }

    /// Register the automations that the files declare now. This starts no worker
    /// and leaves the machine-wide host scope alone.
    async fn refresh_automations(
        &self,
        home: &Path,
        user: &Path,
        root: Option<&Path>,
    ) -> Result<(), ApiError> {
        let Some(resources) = self.resources.as_deref() else {
            return Ok(());
        };
        for (scope, _) in super::super::extensions::layers(home, user, root) {
            let project = scope == ExtensionLayer::Project;
            let owner = root.filter(|_| project);
            let realm = ConfigSources {
                global: !project,
                project,
            };
            let (catalog, complete) = self.scope_catalog(owner, resources, realm).await;
            self.sync_automations(owner, catalog, complete).await?;
        }
        Ok(())
    }

    /// The reviewed rows of every package in one scope, by name, and whether all were read whole.
    async fn scope_catalog(
        &self,
        owner: Option<&Path>,
        resources: &Path,
        realm: ConfigSources,
    ) -> (BTreeMap<String, (String, Declaration)>, bool) {
        let mut catalog = BTreeMap::new();
        let mut complete = !self.packages.is_empty();
        for package in &self.packages {
            let read = Workers::reviewed(
                self.home.clone(),
                owner.map(Path::to_owned),
                resources,
                realm,
                package.clone(),
            );
            let Ok((rows, whole)) = read.await else {
                complete = false;
                continue;
            };
            complete &= whole;
            let runtime = &package.descriptor().id;
            let rows = rows.into_iter();
            catalog.extend(rows.map(|(row, _)| (row.name.clone(), (runtime.clone(), row))));
        }
        (catalog, complete)
    }

    pub(crate) async fn release_extension_session(&self, sid: &str) {
        // End a provider load first, so that it cannot keep an old catalog.
        self.provider_scopes.release(sid);
        self.extension_scopes.release(sid).await;
        // Once more for a load that took the old catalog between the two.
        self.provider_scopes.release(sid);
        let gateway = self.gateway.lock().upgrade();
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
                .lock()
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
                    .any(|row| row.name == call.extension)
            {
                return Ok(catalog.workers.reopen_app(call, None, None).await);
            }
        }
        Ok(false)
    }
}

fn app_launcher(app: &App, extension: &str, role: &str, workers: &Workers) -> Option<AppLauncher> {
    let surface = app.surfaces.as_ref().and_then(|row| row.session);
    let roles = app.roles.as_ref();
    if app.placement != Placement::Session
        || surface == Some(SessionSurface::Off)
        || roles.is_some_and(|roles| !roles.iter().any(|one| one == role))
        || !workers.has_app(extension, &app.key)
    {
        return None;
    }
    Some(AppLauncher {
        extension: extension.into(),
        key: app.key.clone(),
        title: app.title.clone(),
        icon: app.icon.clone(),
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
                    let apps = declaration.apps.iter();
                    apps.filter_map(move |app| app_launcher(app, &declaration.name, role, workers))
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
            catalog: Arc::new(Catalog {
                workers: Arc::default(),
                declarations: Vec::new(),
                failed: Vec::new(),
                attachments: AttachmentOwner::default(),
                prompts: Lock::default(),
                context_digest: extension_digest(&[]),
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
    async fn a_load_holds_back_only_its_own_session() {
        use std::task::{Context, Waker};

        let scopes = Scopes::default();
        let first = scopes.loading.lock("one").await;
        let mut cx = Context::from_waker(Waker::noop());
        let mut same = std::pin::pin!(scopes.release("one"));
        assert!(same.as_mut().poll(&mut cx).is_pending());
        let mut other = std::pin::pin!(scopes.release("two"));
        assert!(other.as_mut().poll(&mut cx).is_ready());
        drop(first);
        same.await;
    }

    #[tokio::test]
    async fn a_reload_starts_a_running_load_again_and_waits_for_none() {
        use std::sync::atomic::{AtomicUsize, Ordering};
        use std::task::{Context, Poll, Waker};

        let scopes = Scopes::default();
        let (starts, gate) = (AtomicUsize::new(0), Notify::new());
        let load = || -> BoxFuture<'_, usize> {
            Box::pin(async {
                starts.fetch_add(1, Ordering::SeqCst);
                let start = starts.load(Ordering::SeqCst);
                gate.notified().await;
                start
            })
        };
        let root = Path::new("/vis-test/one");
        let mut cx = Context::from_waker(Waker::noop());
        let mut run = std::pin::pin!(scopes.load_current(Some(root), load, |start| start));
        assert!(run.as_mut().poll(&mut cx).is_pending());
        scopes.reload(Some(Path::new("/vis-test/two")));
        assert!(run.as_mut().poll(&mut cx).is_pending());
        assert_eq!(starts.load(Ordering::SeqCst), 1);
        // The load ends at the same time as the reload: its result is old.
        scopes.reload(Some(root));
        gate.notify_one();
        assert_eq!(run.as_mut().poll(&mut cx), Poll::Ready(2));
    }

    /// A reload on another thread can come after the last step of the load.
    #[tokio::test]
    async fn a_reload_between_a_load_and_its_row_starts_the_load_again() {
        let scopes = Scopes::default();
        let root = Some(Path::new("/vis-test/one"));
        let starts = Lock::new(0);
        let load = || -> BoxFuture<'_, i32> {
            Box::pin(async {
                let start = *starts.lock() + 1;
                starts.set(start);
                if start == 1 {
                    scopes.reload(root);
                }
                start
            })
        };
        assert_eq!(scopes.load_current(root, load, |start| start).await, 2);
    }

    #[tokio::test]
    async fn reloading_a_session_keeps_its_neighbours_in_the_same_project() {
        let scopes = Scopes::default();
        let root = Some("/tmp/worktree");
        for sid in ["", "one", "two"] {
            scopes.rows.lock().push(row(sid, root, Instant::now()));
        }
        scopes.release("one").await;
        let path = Some(Path::new("/tmp/worktree"));
        assert_eq!(kept(&scopes.rows.lock()), [("", path), ("two", path)]);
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
            configuration: vis_gateway_core::services::Configuration {
                files: Arc::new(crate::config::NativeConfigFiles::default()),
                paths: vis_config::ConfigPaths {
                    home: home.to_str().unwrap().into(),
                    root: None,
                },
                ..Default::default()
            },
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
            shell_ends: Default::default(),
            resource_cache: Default::default(),
            gateway: Lock::default(),
            provider_scopes: Default::default(),
            automation_runtimes: Default::default(),
            extension_reload: Default::default(),
            extension_scopes: Default::default(),
            retained: Default::default(),
        };
        let held = row("turn", None, Instant::now());
        let catalog = held.catalog.clone();
        host.extension_scopes.rows.lock().push(held);
        // The startup load ran while resumed turns held their scopes and stopped their hooks.
        host.reload_extensions(None, false).await.unwrap();
        assert!(Arc::ptr_eq(
            &host.extension_scopes.rows.lock()[0].catalog,
            &catalog
        ));
        let config = home.join("config.yml");
        let invalid = "runtime: []\ntoggles: {bash: true}\n";
        fs::write(&config, invalid).unwrap();
        assert!(host.reload_extensions(None, true).await.is_err());
        assert_eq!(fs::read_to_string(&config).unwrap(), invalid);
        assert!(Arc::ptr_eq(
            &host.extension_scopes.rows.lock()[0].catalog,
            &catalog
        ));
        fs::remove_file(config).unwrap();
        host.reload_extensions(None, true).await.unwrap();
        assert!(host.extension_scopes.rows.lock().is_empty());
        drop(host);
        drop(store);
        worker.join().unwrap();
        let _ = fs::remove_dir_all(home);
    }
}
