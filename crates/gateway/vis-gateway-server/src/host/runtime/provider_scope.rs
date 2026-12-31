//! A provider registration belongs to one admitted session and worker generation.
mod absent;

use super::*;
use serde::Serialize;
use std::collections::BTreeSet;
use std::sync::{
    Arc, Mutex as SharedMutex, PoisonError, Weak,
    atomic::{AtomicBool, Ordering},
};
use tokio::sync::watch;
use vis_codec::lock::Lock;
use vis_contract::{
    extension::{Provider, ProviderSlot},
    worker::CallContext,
};
use vis_gateway_core::extensions::{
    AuthPrint, ProviderBindings, ProviderCallback, provider_handler,
};

/// The provider that `enrich_models_fn` completes.
#[derive(Serialize)]
struct EnrichRow<'a> {
    id: &'a str,
    models: Vec<NamedModel<'a>>,
}

#[derive(Serialize)]
struct NamedModel<'a> {
    name: &'a str,
}

const MAX_SCOPES: usize = 16;
/// How often one request loads a scope that a release ends during the load.
const LOADS: usize = 3;
const CALLBACK_MS: u64 = 5_000;

/// Lock order: `table`, then `absent`.
#[derive(Default)]
pub(super) struct Scopes {
    table: Lock<Table>,
    pub(super) loading: ScopeLoads,
    absent: absent::Absent,
}

#[derive(Default)]
struct Table {
    /// Counts the reloads. What a load found before a reload is not kept.
    generation: u64,
    rows: BTreeMap<String, Loaded>,
    /// The sessions that load a scope now. A release ends the load too.
    begun: BTreeSet<String>,
}

struct Loaded {
    root: Option<PathBuf>,
    runtime: String,
    sources: ConfigSources,
    used: Instant,
    lease: Arc<Lease>,
}

/// Whether a reload of `root` ends a scope at `held`. A turn can use a folder of
/// the project as its root. No `root` means every scope.
pub(super) fn covers(root: Option<&Path>, held: Option<&Path>) -> bool {
    root.is_none_or(|root| held.is_some_and(|held| held.starts_with(root)))
}

impl Drop for Loaded {
    fn drop(&mut self) {
        self.lease.active.store(false, Ordering::SeqCst);
    }
}

impl Scopes {
    pub(super) fn reap(&self) {
        self.table.lock().rows.retain(|_, entry| entry.lease.live());
    }

    pub(super) fn release(&self, sid: &str) {
        let mut table = self.table.lock();
        table.rows.remove(sid);
        table.begun.remove(sid);
    }

    /// End the kept scope. A load that runs now goes on.
    fn remove(&self, sid: &str) {
        self.table.lock().rows.remove(sid);
    }

    #[cfg(test)]
    pub(super) fn root_of(&self, sid: &str) -> Option<PathBuf> {
        self.table.lock().rows.get(sid)?.root.clone()
    }

    #[cfg(test)]
    pub(super) fn is_loading(&self, sid: &str) -> bool {
        self.table.lock().begun.contains(sid)
    }

    pub(super) fn invalidate(&self, root: Option<&Path>) {
        let root = root.map(|root| root.canonicalize().unwrap_or_else(|_| root.into()));
        let mut table = self.table.lock();
        table.generation = table.generation.wrapping_add(1);
        // A load that runs now can hold old files. It ends and loads again.
        table.begun.clear();
        self.absent.clear();
        table
            .rows
            .retain(|_, entry| !covers(root.as_deref(), entry.root.as_deref()));
    }

    /// Keep the scope that `session` loaded, unless a reload or a release came
    /// after the load began.
    fn admit(&self, generation: u64, session: &str, row: Loaded) -> bool {
        let mut table = self.table.lock();
        let is_current = table.begun.contains(session) && table.generation == generation;
        if is_current {
            insert(&mut table.rows, session, row);
        }
        is_current
    }

    /// Run `keep` on the rows, unless a reload came after `generation`.
    fn keep(&self, generation: u64, keep: impl FnOnce(&mut BTreeMap<String, Loaded>)) -> bool {
        let mut table = self.table.lock();
        let is_current = table.generation == generation;
        if is_current {
            keep(&mut table.rows);
        }
        is_current
    }
}

/// The mark of one load. It goes away with the load, also after an early return.
struct Begun<'a> {
    scopes: &'a Scopes,
    session: &'a str,
    /// Set when a release took the mark before the load was over.
    ended: &'a AtomicBool,
}

impl Drop for Begun<'_> {
    fn drop(&mut self) {
        if !self.scopes.table.lock().begun.remove(self.session) {
            self.ended.store(true, Ordering::SeqCst);
        }
    }
}

/// A kept scope whose session was not read again yet. It goes away with an error
/// or a cancelled request.
struct Unchecked<'a> {
    scopes: &'a Scopes,
    session: &'a str,
    lease: Option<Arc<Lease>>,
}

impl Unchecked<'_> {
    fn confirm(mut self) {
        self.lease = None;
    }
}

impl Drop for Unchecked<'_> {
    fn drop(&mut self) {
        let Some(lease) = self.lease.take() else {
            return;
        };
        let mut table = self.scopes.table.lock();
        let is_same = |row: &Loaded| Arc::ptr_eq(&row.lease, &lease);
        if table.rows.get(self.session).is_some_and(is_same) {
            table.rows.remove(self.session);
        }
    }
}

pub(in crate::host) struct Lease {
    session: String,
    active: AtomicBool,
    worker: Arc<crate::host::extensions::Installed>,
    probe: Lock<BTreeMap<(String, &'static str), Value>>,
    auth: Lock<BTreeMap<String, Weak<AuthFlight>>>,
}

type AuthResult = Result<Value, ApiError>;
type Printer = dyn Fn(&str) + Send + Sync;

#[derive(Default)]
struct AuthOutput {
    lines: Vec<String>,
    printers: Vec<Weak<Printer>>,
}

struct AuthFlight {
    output: Arc<SharedMutex<AuthOutput>>,
    done: watch::Sender<Option<AuthResult>>,
}

impl AuthFlight {
    fn follow(&self, print: Option<&AuthPrint>) {
        let Some(print) = print else { return };
        let mut output = self.output.lock().unwrap_or_else(PoisonError::into_inner);
        output.printers.retain(|old| old.strong_count() > 0);
        if output.printers.len() < 128 {
            for line in &output.lines {
                print(line);
            }
            output.printers.push(Arc::downgrade(print));
        }
    }

    fn printer(&self) -> AuthPrint {
        let output = self.output.clone();
        Arc::new(move |line| {
            let line = line.trim();
            let mut output = output.lock().unwrap_or_else(PoisonError::into_inner);
            if !line.is_empty() && line.len() <= 2048 && output.lines.len() < 16 {
                output.lines.push(line.into());
                output
                    .printers
                    .retain(|printer| printer.upgrade().map(|printer| printer(line)).is_some());
            }
        })
    }
}

/// The extensions, approvals and configuration that decide which packages a scope has.
fn reviewed_files(home: &Path, user: &Path, root: Option<&Path>) -> Vec<PathBuf> {
    let config = vis_config::ConfigPaths {
        home: home.to_string_lossy().into_owned(),
        root: root.map(|root| root.to_string_lossy().into_owned()),
    };
    let mut files: Vec<_> = crate::host::extensions::layers(home, user, root)
        .map(|(_, path)| path)
        .chain([home.join("extension-approvals")])
        .collect();
    config.each(|path| files.push(path.to_owned()));
    files
}

fn revoked() -> ApiError {
    ApiError::new(
        409,
        "extension-provider-revoked",
        "The provider registration is no longer active.",
    )
}

impl Lease {
    pub(in crate::host) fn session_default(&self, facts: &SessionFacts) -> Option<ModelPin> {
        let provider = facts.session.provider.as_ref()?;
        let model = facts.session.model.as_ref()?;
        self.provider(provider)?;
        Some(ModelPin {
            provider: provider.clone(),
            model: model.clone(),
        })
    }

    /// The sign-in of `id` that runs now, or a new one. True when the caller must run it.
    fn flight(&self, id: &str) -> (Arc<AuthFlight>, bool) {
        let mut auth = self.auth.lock();
        if let Some(current) = auth.get(id).and_then(Weak::upgrade) {
            return (current, false);
        }
        let flight = Arc::new(AuthFlight {
            output: Default::default(),
            done: watch::channel(None).0,
        });
        auth.insert(id.into(), Arc::downgrade(&flight));
        (flight, true)
    }

    fn managed(&self, id: &str) -> bool {
        self.provider(id).is_some_and(|provider| {
            provider.is_managed == Some(true)
                && provider_handler(provider, ProviderSlot::AuthFn).is_some()
                && provider_handler(provider, ProviderSlot::GetTokenFn).is_some()
        })
    }

    pub(in crate::host) async fn first_use_auth(&self, id: &str) -> Result<bool, ApiError> {
        if self.managed(id) {
            self.authorize_worker(id, None)
                .await
                .map(|outcome| outcome == true)
        } else {
            Ok(false)
        }
    }

    async fn authorize_worker(&self, id: &str, print: Option<AuthPrint>) -> AuthResult {
        if !self.managed(id) {
            return self
                .invoke_callback(id, ProviderSlot::AuthFn, Vec::new(), print)
                .await;
        }
        let (flight, is_new) = self.flight(id);
        flight.follow(print.as_ref());
        if !is_new {
            let mut done = flight.done.subscribe();
            drop(flight);
            let outcome = done
                .wait_for(Option::is_some)
                .await
                .map_err(|_| revoked())?;
            return outcome.clone().ok_or_else(revoked)?;
        }
        // A failed lookup is not evidence that a new sign-in is necessary.
        let known = async || {
            let token = self
                .invoke(id, ProviderSlot::GetTokenFn, Vec::new())
                .await?;
            Ok(crate::host::providers::project::credential(&token).is_some())
        };
        let result = async {
            if !known().await? {
                self.invoke_callback(id, ProviderSlot::AuthFn, Vec::new(), Some(flight.printer()))
                    .await?;
                return known().await.map(Value::Bool);
            }
            Ok(Value::Bool(true))
        }
        .await;
        self.probe.lock().retain(|(owner, _), _| owner != id);
        self.auth.lock().remove(id);
        flight.done.send_replace(Some(result.clone()));
        result
    }

    pub(in crate::host) fn ids(&self) -> impl Iterator<Item = &str> {
        self.worker.provider_ids().filter(|_| self.live())
    }

    pub(in crate::host) async fn invoke(
        &self,
        id: &str,
        slot: ProviderSlot,
        args: Vec<Value>,
    ) -> Result<Value, ApiError> {
        self.invoke_callback(id, slot, args, None).await
    }

    async fn invoke_callback(
        &self,
        id: &str,
        slot: ProviderSlot,
        args: Vec<Value>,
        print: Option<AuthPrint>,
    ) -> Result<Value, ApiError> {
        if !self.live() {
            return Err(revoked());
        }
        let context = CallContext::of_session(&self.session);
        let args = Object::from_iter([("args".into(), Value::Array(args))]);
        let limit = if slot == ProviderSlot::AuthFn {
            120_000
        } else {
            CALLBACK_MS
        };
        let result = tokio::time::timeout(
            Duration::from_millis(limit),
            self.worker.provider_call(id, slot, args, context, print),
        )
        .await;
        if !self.live() {
            return Err(revoked());
        }
        result.map_err(|_| {
            ApiError::new(
                504,
                "extension-provider-timeout",
                "The provider callback did not answer in time.",
            )
        })?
    }
}

impl Lease {
    pub(in crate::host) fn session(&self) -> &str {
        &self.session
    }
}

impl ProviderBindings for Lease {
    fn live(&self) -> bool {
        self.active.load(Ordering::SeqCst) && self.worker.is_active()
    }
    fn cached(&self, id: &str, callback: ProviderCallback) -> Option<Value> {
        self.probe
            .lock()
            .get(&(id.into(), callback.slot().wire()))
            .cloned()
    }

    fn provider(&self, id: &str) -> Option<&Provider> {
        self.live().then(|| self.worker.provider(id)).flatten()
    }

    fn authorize<'a>(
        &'a self,
        id: &'a str,
        print: AuthPrint,
    ) -> vis_gateway_core::services::ApiFuture<'a, Value> {
        Box::pin(async move {
            let answer = self.authorize_worker(id, Some(print)).await;
            self.probe.lock().retain(|(owner, _), _| owner != id);
            answer
        })
    }

    fn call<'a>(
        &'a self,
        id: &'a str,
        callback: ProviderCallback,
    ) -> vis_gateway_core::services::ApiFuture<'a, Value> {
        Box::pin(async move {
            // Do not call into a worker that is already waiting for sign-in.
            if callback == ProviderCallback::AuthPrompt
                && self
                    .auth
                    .lock()
                    .get(id)
                    .is_some_and(|flight| flight.strong_count() > 0)
            {
                return Ok(Value::Null);
            }
            let args = if callback == ProviderCallback::EnrichModels {
                let preset = self.provider(id).and_then(|row| row.preset.as_ref());
                let names = preset.and_then(|preset| preset.default_models.as_ref());
                let names = names.into_iter().flatten();
                let models = names.map(|name| NamedModel { name }).collect();
                let row = EnrichRow { id, models };
                vec![json!(row), Value::Object(Object::new())]
            } else {
                Vec::new()
            };
            let result = self.invoke(id, callback.slot(), args).await?;
            if matches!(
                callback,
                ProviderCallback::Limits
                    | ProviderCallback::Status
                    | ProviderCallback::EnrichModels
            ) {
                self.probe
                    .lock()
                    .insert((id.into(), callback.slot().wire()), result.clone());
            }
            if matches!(callback, ProviderCallback::Auth | ProviderCallback::Logout) {
                self.probe.lock().retain(|(owner, _), _| owner != id);
            }
            Ok(result)
        })
    }
}

impl Installed {
    /// True when no reviewed declaration of this scope has a provider.
    async fn lacks_provider(
        &self,
        root: Option<PathBuf>,
        sources: ConfigSources,
        package: &Arc<Package>,
        generation: u64,
        stamp: Option<absent::Stamp>,
    ) -> Result<bool, ApiError> {
        let scopes = &self.provider_scopes;
        let scope = absent::Scope {
            root: root.clone(),
            sources,
            runtime: package.root().to_owned(),
        };
        if stamp.is_some_and(|stamp| scopes.absent.holds(&scope, stamp)) {
            return Ok(true);
        }
        let resources = self.resources.as_deref().ok_or_else(config_error)?;
        let declares = crate::host::extensions::Installed::declares_providers(
            &self.store,
            self.home.clone(),
            root,
            resources,
            sources,
            Arc::clone(package),
        )
        .await
        .unwrap_or(true);
        if !declares && let Some(stamp) = stamp {
            scopes.keep(generation, |_| scopes.absent.note(scope, stamp));
        }
        Ok(!declares)
    }

    /// The provider lease of a session. A turn (`turn`) loads the extension
    /// scope anyway, so it starts the scope without a separate review.
    pub(in crate::host) async fn provider_scope(
        &self,
        session: &str,
        turn: bool,
    ) -> Result<Option<Arc<Lease>>, ApiError> {
        again(|ended| self.load_provider_scope(session, turn, ended)).await
    }

    async fn load_provider_scope(
        &self,
        session: &str,
        turn: bool,
        ended: Arc<AtomicBool>,
    ) -> Result<Option<Arc<Lease>>, ApiError> {
        let scopes = &self.provider_scopes;
        let _load = scopes.loading.lock(session).await;
        // Mark the load before the session is read. A deletion or a new root is
        // saved first and releases the scope after that: it is read here, or the
        // release ends this load.
        let generation = {
            let mut table = scopes.table.lock();
            table.begun.insert(session.into());
            table.generation
        };
        let _begun = Begun {
            scopes,
            session,
            ended: &ended,
        };
        // Read the settings first. Nothing waits between the session and the kept scope.
        let sources = self
            .store
            .settings_read(vis_gateway_core::store::SettingOwner::Session(
                session.into(),
            ))
            .await;
        let facts = self.store.session_scope(session.into()).await?;
        let Some(facts) = facts.filter(|facts| !facts.is_archived && !facts.is_member()) else {
            scopes.remove(session);
            return Ok(None);
        };
        if self.resources.is_none() || self.gateway.lock().strong_count() == 0 {
            return Ok(None);
        }
        let root = facts.root.as_ref().map(PathBuf::from);
        let root = root.map(|root| root.canonicalize().unwrap_or(root));
        let sources = ConfigSources::from_saved(sources?.get(vis_config::SESSION_SOURCES));
        let runtime = &facts.runtime_id;
        let (home, user) = host_roots(&self.home).map_err(|_| config_error())?;
        if !crate::host::extensions::layers(&home, &user, root.as_deref())
            .any(|(layer, path)| crate::host::extensions::reads(sources, layer) && path.is_dir())
        {
            scopes.remove(session);
            return Ok(None);
        }
        {
            let mut table = scopes.table.lock();
            let table = &mut *table;
            if let Some(row) = table.rows.get_mut(session).filter(|row| {
                row.runtime == *runtime
                    && row.root == root
                    && row.sources == sources
                    && row.lease.live()
            }) {
                row.used = Instant::now();
                // A release or a reload of this project would have removed the row,
                // so a reload of another project does not end this load.
                table.begun.insert(session.into());
                return Ok(Some(row.lease.clone()));
            }
            table.rows.remove(session);
        }
        let Some(package) = self.package(runtime).filter(|package| can_run(package)) else {
            return Ok(None);
        };
        // Listing providers must not start every extension worker of a session
        // that someone only looks at. Reuse a live scope, or start one only when
        // a reviewed declaration has a provider.
        let admitted =
            self.extension_scopes
                .admitted(session, root.as_deref(), sources, package.root());
        let starts = turn && package.descriptor().roles.contains(&Role::Extension);
        if admitted.is_none() && !starts {
            // Read before the review, so a change during the review asks for a new one.
            let stamp = absent::Stamp::of(reviewed_files(&home, &user, root.as_deref()));
            let lacks = self.lacks_provider(root.clone(), sources, &package, generation, stamp);
            if lacks.await? {
                return Ok(None);
            }
        }
        let catalog = match admitted {
            Some(catalog) => catalog,
            None => self
                .extension_scope(session, root.clone(), sources, package)
                .await
                .map_err(|_| revoked())?,
        };
        if !catalog.workers.is_active() {
            return Err(revoked());
        }
        let lease = Arc::new(Lease {
            session: session.into(),
            active: AtomicBool::new(true),
            worker: catalog.workers.clone(),
            probe: Default::default(),
            auth: Default::default(),
        });
        let row = Loaded {
            root: root.clone(),
            runtime: runtime.to_owned(),
            sources,
            used: Instant::now(),
            lease: lease.clone(),
        };
        if !scopes.admit(generation, session, row) {
            // The release may have come before the catalog of an old root was
            // kept. Another request may use a catalog of the current root.
            let now = self.store.session_scope(session.into()).await?;
            if now.is_none_or(|now| now.root != facts.root) {
                self.extension_scopes.withdraw(&catalog);
            }
            return Err(revoked());
        }
        // A cancelled request can delete the session or change its root without a release.
        let unchecked = Unchecked {
            scopes,
            session,
            lease: Some(lease.clone()),
        };
        let now = self.store.session_scope(session.into()).await?;
        if now.is_none_or(|now| now.root != facts.root || now.is_archived) {
            // Another request can use this catalog. It ends when it is idle.
            ended.store(true, Ordering::SeqCst);
            return Err(revoked());
        }
        unchecked.confirm();
        Ok(Some(lease))
    }
}

/// Load again when a release ended the load: a new root releases the scope, but the
/// session goes on. What an ended load read can be old, so its answer never counts.
async fn again<T, F: Future<Output = Result<T, ApiError>>>(
    load: impl Fn(Arc<AtomicBool>) -> F,
) -> Result<T, ApiError> {
    for _ in 0..LOADS {
        let ended = Arc::new(AtomicBool::new(false));
        let loaded = load(ended.clone()).await;
        if !ended.load(Ordering::SeqCst) {
            return loaded;
        }
    }
    Err(revoked())
}

/// Add the scope of a session. The scope that waited longest makes room for it.
fn insert(rows: &mut BTreeMap<String, Loaded>, session: &str, row: Loaded) {
    if rows.len() >= MAX_SCOPES
        && let Some(id) = rows
            .iter()
            .min_by_key(|(_, row)| row.used)
            .map(|(id, _)| id.clone())
    {
        rows.remove(&id);
    }
    rows.insert(session.into(), row);
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::atomic::AtomicUsize;
    use vis_gateway_core::testing::race;

    fn row() -> Loaded {
        Loaded {
            root: Some("/a".into()),
            runtime: "runtime".into(),
            sources: ConfigSources::default(),
            used: Instant::now(),
            lease: lease(),
        }
    }

    #[test]
    fn a_reload_of_another_project_makes_a_load_run_again() {
        let scopes = Scopes::default();
        let ended = AtomicBool::new(false);
        scopes.table.lock().begun.insert("s".into());
        let mark = Begun {
            scopes: &scopes,
            session: "s",
            ended: &ended,
        };
        scopes.invalidate(Some(Path::new("/b")));
        assert!(!scopes.admit(1, "s", row()));
        drop(mark);
        assert!(ended.load(Ordering::SeqCst));
    }

    #[test]
    fn a_scope_that_was_not_checked_goes_away_alone() {
        let scopes = Scopes::default();
        let keep = || {
            let row = row();
            let lease = row.lease.clone();
            scopes.table.lock().rows.insert("s".into(), row);
            Unchecked {
                scopes: &scopes,
                session: "s",
                lease: Some(lease),
            }
        };
        drop(keep());
        assert!(scopes.root_of("s").is_none());
        keep().confirm();
        assert!(scopes.root_of("s").is_some());
        // Another request replaced the scope: its row stays.
        let old = keep();
        scopes.table.lock().rows.insert("s".into(), row());
        drop(old);
        assert!(scopes.root_of("s").is_some());
    }

    fn lease() -> Arc<Lease> {
        Arc::new(Lease {
            session: "s".into(),
            active: AtomicBool::new(true),
            worker: Arc::default(),
            probe: Default::default(),
            auth: Default::default(),
        })
    }

    #[test]
    fn a_project_reload_covers_the_folders_of_the_project() {
        let path = |text| Some(Path::new(text));
        assert!(covers(None, None) && covers(None, path("/a")));
        assert!(covers(path("/a"), path("/a")) && covers(path("/a"), path("/a/b")));
        assert!(!covers(path("/a"), path("/ab")) && !covers(path("/a/b"), path("/a")));
        assert!(!covers(path("/a"), None));
    }

    #[tokio::test]
    async fn the_answer_of_an_ended_load_never_counts() {
        for (releases, expected) in [(0, Some(1)), (2, Some(3)), (LOADS, None)] {
            let loads = AtomicUsize::new(0);
            let load = |ended: Arc<AtomicBool>| {
                let count = loads.fetch_add(1, Ordering::SeqCst);
                ended.store(count < releases, Ordering::SeqCst);
                std::future::ready(Ok(count + 1))
            };
            assert_eq!(again(load).await.ok(), expected);
        }
    }

    #[test]
    fn a_release_ends_a_scope_that_loads_at_the_same_time() {
        let row = || Loaded {
            root: None,
            runtime: "runtime".into(),
            sources: ConfigSources {
                global: true,
                project: true,
            },
            used: Instant::now(),
            lease: lease(),
        };
        let scopes = Scopes::default();
        scopes
            .table
            .lock()
            .begun
            .extend(["s".into(), "other".into()]);
        scopes.release("s");
        assert!(!scopes.admit(0, "s", row()));
        assert!(scopes.admit(0, "other", row()));
        let table = scopes.table.lock();
        assert!(table.rows.keys().eq(["other"]) && !table.begun.contains("s"));
    }

    #[test]
    fn a_reload_ends_a_scope_that_loads_at_the_same_time() {
        race(
            || (Scopes::default(), lease()),
            |(scopes, lease)| {
                let row = Loaded {
                    root: None,
                    runtime: "runtime".into(),
                    sources: ConfigSources::default(),
                    used: Instant::now(),
                    lease: lease.clone(),
                };
                scopes.keep(0, |rows| insert(rows, "s", row));
            },
            |(scopes, _)| scopes.invalidate(None),
            |(scopes, lease)| {
                assert!(scopes.table.lock().rows.is_empty());
                assert!(!lease.live());
            },
        );
    }

    #[test]
    fn two_first_callers_share_one_sign_in() {
        let join = |(lease, flights, starts): &(Arc<Lease>, Lock<Vec<_>>, AtomicUsize)| {
            let (flight, is_new) = lease.flight("one");
            starts.fetch_add(usize::from(is_new), Ordering::SeqCst);
            flights.lock().push(flight);
        };
        race(
            || (lease(), Lock::default(), AtomicUsize::new(0)),
            join,
            join,
            |(_, flights, starts)| {
                assert_eq!(starts.into_inner(), 1);
                let flights = flights.into_inner();
                assert!(Arc::ptr_eq(&flights[0], &flights[1]));
            },
        );
    }
}
