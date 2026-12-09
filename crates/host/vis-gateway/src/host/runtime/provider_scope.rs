//! A provider registration belongs to one admitted session and worker generation.
use super::*;
use std::{
    cell::Cell,
    rc::Weak,
    sync::{Arc, Mutex as SharedMutex, PoisonError, Weak as SharedWeak},
};
use tokio::sync::watch;
use vis_core::extensions::{AuthPrint, ProviderBindings, ProviderCallback};

const MAX_SCOPES: usize = 16;
const CALLBACK_MS: u64 = 5_000;

#[derive(Default)]
pub(super) struct Scopes {
    generation: Cell<u64>,
    loaded: RefCell<BTreeMap<String, Loaded>>,
    loading: Mutex<()>,
}

struct Loaded {
    root: Option<PathBuf>,
    pin: Option<String>,
    sources: ConfigSources,
    used: Instant,
    lease: Rc<Lease>,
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
        let root = root.map(|root| root.canonicalize().unwrap_or_else(|_| root.into()));
        self.loaded
            .borrow_mut()
            .retain(|_, entry| root.is_some() && root != entry.root);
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
                output.printers.retain(|printer| {
                    if let Some(printer) = printer.upgrade() {
                        printer(line);
                        true
                    } else {
                        false
                    }
                });
            }
        })
    }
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
        let context = Object::from_iter([("session_id".into(), Value::from(self.session.clone()))]);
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
    ) -> vis_core::services::ApiFuture<'a, Value> {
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
    ) -> vis_core::services::ApiFuture<'a, Value> {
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
    pub(in crate::host) async fn provider_scope(
        &self,
        session: &str,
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
            .settings_read(vis_core::store::SettingOwner::Session(session.into()))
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
        let pin = facts.session.runtime_artifact_digest.as_deref();
        let scopes = &self.provider_scopes;
        let _load = scopes.loading.lock().await;
        {
            let mut rows = scopes.loaded.borrow_mut();
            if let Some(row) = rows.get_mut(session).filter(|row| {
                row.pin.as_deref() == pin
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
        let package = if let Some(pin) = pin {
            let Ok((package, _)) = self.select_pin(runtime, pin).await else {
                return Ok(None);
            };
            package
        } else {
            // A snapshot does not bring its old machine's runtime artifact.
            let Some(package) = self.package(runtime).filter(|package| can_run(package)) else {
                return Ok(None);
            };
            package
        };
        // Listing providers must not start every extension worker of a session
        // that someone only looks at. Reuse a live scope, or start one only when
        // a reviewed declaration has a provider.
        let admitted =
            self.extension_scopes
                .admitted(session, root.as_deref(), sources, package.root());
        if admitted.is_none() {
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
                pin: pin.map(str::to_owned),
                sources,
                used: Instant::now(),
                lease: lease.clone(),
            },
        );
        Ok(Some(lease))
    }
}
