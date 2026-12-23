//! A provider registration belongs to one admitted session and worker generation.
mod absent;

use super::*;
use std::{
    cell::Cell,
    rc::Weak,
    sync::{Arc, Mutex as SharedMutex, PoisonError, Weak as SharedWeak},
};
use tokio::sync::watch;
use vis_gateway_core::extensions::{AuthPrint, ProviderBindings, ProviderCallback};

const MAX_SCOPES: usize = 16;
const CALLBACK_MS: u64 = 5_000;

#[derive(Default)]
pub(super) struct Scopes {
    generation: Cell<u64>,
    loaded: RefCell<BTreeMap<String, Loaded>>,
    loading: ScopeLoads,
    absent: absent::Absent,
}

struct Loaded {
    root: Option<PathBuf>,
    runtime: String,
    sources: ConfigSources,
    used: Instant,
    lease: Rc<Lease>,
}

/// Whether a reload of `root` ends a scope at `held`. A turn can use a folder of
/// the project as its root. No `root` means every scope.
pub(super) fn covers(root: Option<&Path>, held: Option<&Path>) -> bool {
    root.is_none_or(|root| held.is_some_and(|held| held.starts_with(root)))
}

impl Drop for Loaded {
    fn drop(&mut self) {
        self.lease.active.set(false);
    }
}

impl Scopes {
    pub(super) fn reap(&self) {
        self.loaded
            .borrow_mut()
            .retain(|_, entry| entry.lease.live());
    }

    pub(super) fn release(&self, sid: &str) {
        self.loaded.borrow_mut().remove(sid);
    }

    pub(super) fn invalidate(&self, root: Option<&Path>) {
        self.generation.set(self.generation.get().wrapping_add(1));
        self.absent.clear();
        let root = root.map(|root| root.canonicalize().unwrap_or_else(|_| root.into()));
        self.loaded
            .borrow_mut()
            .retain(|_, entry| !covers(root.as_deref(), entry.root.as_deref()));
    }
}

pub(in crate::host) struct Lease {
    session: String,
    active: Cell<bool>,
    worker: Rc<crate::host::extensions::Installed>,
    probe: RefCell<BTreeMap<(String, &'static str), Value>>,
    auth: RefCell<BTreeMap<String, Weak<AuthFlight>>>,
}

type AuthResult = Result<Value, ApiError>;
type Printer = dyn Fn(&str) + Send + Sync;

#[derive(Default)]
struct AuthOutput {
    lines: Vec<String>,
    printers: Vec<SharedWeak<Printer>>,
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
    crate::host::extensions::directories(home, user, root)
        .map(|(_, path)| path)
        .chain([home.join("extension-approvals")])
        .chain(config.all().into_iter().map(PathBuf::from))
        .collect()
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

    fn managed(&self, id: &str) -> bool {
        self.provider(id).is_some_and(|row| {
            row["is_managed"] == true
                && row["callbacks"].get("auth_fn").is_some()
                && row["callbacks"].get("get_token_fn").is_some()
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
            return self.invoke_callback(id, "auth_fn", Vec::new(), print).await;
        }
        let current = self.auth.borrow().get(id).and_then(Weak::upgrade);
        if let Some(current) = current {
            current.follow(print.as_ref());
            let mut done = current.done.subscribe();
            drop(current);
            let outcome = done
                .wait_for(Option::is_some)
                .await
                .map_err(|_| revoked())?;
            return outcome.clone().ok_or_else(revoked)?;
        }
        let flight = Rc::new(AuthFlight {
            output: Default::default(),
            done: watch::channel(None).0,
        });
        flight.follow(print.as_ref());
        self.auth
            .borrow_mut()
            .insert(id.into(), Rc::downgrade(&flight));
        // A failed lookup is not evidence that a new sign-in is necessary.
        let known = async || {
            let token = self.invoke(id, "get_token_fn", Vec::new()).await?;
            Ok(crate::host::providers::project::credential(&token).is_some())
        };
        let result = async {
            if !known().await? {
                self.invoke_callback(id, "auth_fn", Vec::new(), Some(flight.printer()))
                    .await?;
                return known().await.map(Value::Bool);
            }
            Ok(Value::Bool(true))
        }
        .await;
        self.probe.borrow_mut().retain(|(owner, _), _| owner != id);
        self.auth.borrow_mut().remove(id);
        flight.done.send_replace(Some(result.clone()));
        result
    }

    pub(in crate::host) fn ids(&self) -> impl Iterator<Item = &str> {
        self.worker.provider_ids().filter(|_| self.live())
    }

    pub(in crate::host) async fn invoke(
        &self,
        id: &str,
        slot: &str,
        args: Vec<Value>,
    ) -> Result<Value, ApiError> {
        self.invoke_callback(id, slot, args, None).await
    }

    async fn invoke_callback(
        &self,
        id: &str,
        slot: &str,
        args: Vec<Value>,
        print: Option<AuthPrint>,
    ) -> Result<Value, ApiError> {
        if !self.live() {
            return Err(revoked());
        }
        let context = SessionContext::extension(&self.session);
        let args = Object::from_iter([("args".into(), Value::Array(args))]);
        let limit = if slot == "auth_fn" {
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
        self.active.get() && self.worker.is_active()
    }
    fn cached(&self, id: &str, callback: ProviderCallback) -> Option<Value> {
        self.probe
            .borrow()
            .get(&(id.into(), callback.slot()))
            .cloned()
    }

    fn provider(&self, id: &str) -> Option<&Value> {
        self.live().then(|| self.worker.provider(id)).flatten()
    }

    fn authorize<'a>(
        &'a self,
        id: &'a str,
        print: AuthPrint,
    ) -> vis_gateway_core::services::ApiFuture<'a, Value> {
        Box::pin(async move {
            let answer = self.authorize_worker(id, Some(print)).await;
            self.probe.borrow_mut().retain(|(owner, _), _| owner != id);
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
                    .borrow()
                    .get(id)
                    .is_some_and(|flight| flight.strong_count() > 0)
            {
                return Ok(Value::Null);
            }
            let args = if callback == ProviderCallback::EnrichModels {
                let names = self
                    .provider(id)
                    .and_then(|row| row["preset"]["default_models"].as_array());
                let models: Vec<_> = names
                    .into_iter()
                    .flatten()
                    .map(|name| json!({"name":name}))
                    .collect();
                vec![
                    json!({"id":id,"models":models}),
                    Value::Object(Object::new()),
                ]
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
                    .borrow_mut()
                    .insert((id.into(), callback.slot()), result.clone());
            }
            if matches!(callback, ProviderCallback::Auth | ProviderCallback::Logout) {
                self.probe.borrow_mut().retain(|(owner, _), _| owner != id);
            }
            Ok(result)
        })
    }
}

impl Installed {
    /// The provider lease of a session. A turn (`turn`) loads the extension
    /// scope anyway, so it starts the scope without a separate review.
    pub(in crate::host) async fn provider_scope(
        &self,
        session: &str,
        turn: bool,
    ) -> Result<Option<Rc<Lease>>, ApiError> {
        let Some(facts) = self.store.session_scope(session.into()).await? else {
            return Ok(None);
        };
        if facts.session.archived_at.is_some() {
            self.provider_scopes.loaded.borrow_mut().remove(session);
            return Ok(None);
        }
        if self.resources.is_none() || self.gateway.borrow().strong_count() == 0 {
            return Ok(None);
        }
        let root = facts.root.as_ref().map(PathBuf::from);
        let root = root.map(|root| root.canonicalize().unwrap_or(root));
        let sources = self
            .store
            .settings_read(vis_gateway_core::store::SettingOwner::Session(
                session.into(),
            ))
            .await?;
        let sources = ConfigSources::from_saved(sources.get(vis_config::SESSION_SOURCES));
        let runtime = &facts.session.runtime_id;
        let (home, user) = host_roots(&self.home).map_err(|_| config_error())?;
        if !crate::host::extensions::directories(&home, &user, root.as_deref()).any(
            |(scope, path)| {
                (if scope == "global" {
                    sources.global
                } else {
                    sources.project
                }) && path.is_dir()
            },
        ) {
            self.provider_scopes.loaded.borrow_mut().remove(session);
            return Ok(None);
        }
        let scopes = &self.provider_scopes;
        let _load = scopes.loading.lock(session).await;
        {
            let mut rows = scopes.loaded.borrow_mut();
            if let Some(row) = rows.get_mut(session).filter(|row| {
                row.runtime == *runtime
                    && row.root == root
                    && row.sources == sources
                    && row.lease.live()
            }) {
                row.used = Instant::now();
                return Ok(Some(row.lease.clone()));
            }
            rows.remove(session);
        }
        let generation = scopes.generation.get();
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
            let scope = absent::Scope {
                root: root.clone(),
                sources,
                runtime: package.root().to_owned(),
            };
            // Read before the review, so a change during the review asks for a new one.
            let stamp = absent::Stamp::of(reviewed_files(&home, &user, root.as_deref()));
            if stamp.is_some_and(|stamp| scopes.absent.holds(&scope, stamp)) {
                return Ok(None);
            }
            let resources = self.resources.as_deref().ok_or_else(config_error)?;
            let declares = crate::host::extensions::Installed::declares_providers(
                self.home.clone(),
                root.clone(),
                resources,
                sources,
                package.clone(),
            )
            .await
            .unwrap_or(true);
            if !declares {
                if let Some(stamp) = stamp
                    && generation == scopes.generation.get()
                {
                    scopes.absent.note(scope, stamp);
                }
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
        if generation != scopes.generation.get() || !catalog.workers.is_active() {
            return Err(revoked());
        }
        let lease = Rc::new(Lease {
            session: session.into(),
            active: Cell::new(true),
            worker: catalog.workers.clone(),
            probe: Default::default(),
            auth: Default::default(),
        });
        let mut rows = scopes.loaded.borrow_mut();
        if rows.len() >= MAX_SCOPES
            && let Some(id) = rows
                .iter()
                .min_by_key(|(_, row)| row.used)
                .map(|(id, _)| id.clone())
        {
            rows.remove(&id);
        }
        rows.insert(
            session.into(),
            Loaded {
                root,
                runtime: runtime.to_owned(),
                sources,
                used: Instant::now(),
                lease: lease.clone(),
            },
        );
        Ok(Some(lease))
    }
}

#[cfg(test)]
#[test]
fn a_project_reload_covers_the_folders_of_the_project() {
    let path = |text| Some(Path::new(text));
    assert!(covers(None, None) && covers(None, path("/a")));
    assert!(covers(path("/a"), path("/a")) && covers(path("/a"), path("/a/b")));
    assert!(!covers(path("/a"), path("/ab")) && !covers(path("/a/b"), path("/a")));
    assert!(!covers(path("/a"), None));
}
