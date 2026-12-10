//! Start the installed worker on its first tool call. Text turns need no worker.

mod automation;
pub(in crate::host) mod bindings;
#[cfg(any(target_os = "macos", target_os = "linux", windows, test))]
pub(in crate::host) mod catalog;
pub(crate) mod checkpoint;
mod cli;
mod digest;
pub(crate) mod doctor;
#[cfg(unix)]
mod egress;
mod extension_scope;
mod format;
pub(in crate::host) mod interpreter;
pub(crate) mod managed;
mod migration;
mod prompt_cache;
mod prompt_inspector;
#[cfg(test)]
mod proof;
pub(super) mod provider_scope;
mod retained;
mod sandbox_rules;
pub(crate) mod scratch;
mod sdk_shell;
mod session_facts;
mod session_peer;
#[cfg(any(target_os = "macos", target_os = "linux", windows, test))]
mod session_prompt;
pub(super) mod setting_owner;
mod skills;
pub(crate) mod store_cleanup;
pub(crate) use cli::run as cli;

use super::callbacks::TaskHandles;
#[cfg(windows)]
use crate::compat::fs::{DirBuilderExt, canonicalize};
use crate::{policy_settings, server::NativeRandom};
use serde_json::{Value, json};
use std::{
    cell::{Cell, RefCell},
    collections::BTreeMap,
    env, fs, io,
    path::{Path, PathBuf},
    rc::{Rc, Weak},
    sync::Arc,
    time::{Duration, Instant},
};
#[cfg(unix)]
use std::{fs::canonicalize, os::unix::fs::DirBuilderExt};
use tokio::sync::Mutex;
use vis_config::{Config, ConfigSources};
use vis_core::{
    ApiError,
    ports::{Clock, Random},
    services::Configuration,
    store::{ModelPin, NewSession, SessionFacts, Store},
};
use vis_engine::{
    driver::{Cancel, Invocation, Run, Tools},
    prompt,
    transcript::ToolResult,
};
use vis_guest::jail::files::{Authority, Identity};
#[cfg(unix)]
use vis_guest::jail::{Jail, Launcher};
use vis_guest::native::{Package, PackageRuntime, Target};
use vis_guest::{
    Namespace,
    runtime::{self, Descriptor, Object, Operation, Role, StateFormat, package},
};
/// Windows loads one copy-in jail per spawn from these resources.
#[cfg(windows)]
type Jail = PathBuf;
#[cfg(target_os = "linux")]
use vis_policy::Egress;
use vis_policy::{Access, Policy, Rule};
use vis_providers::{canonical::ToolDefinition, ports::LocalFuture};
use vis_tools::native::{RuntimeFactory, Scope, Session, ToolPorts};
#[cfg(target_os = "linux")]
use {vis_guest::native::LaunchPurpose, vis_policy::WorkerPaths};

use crate::store::{
    NativeStore,
    guest_files::{Active as AttachmentOwner, GuestFiles},
};

pub(crate) struct Installed {
    store: NativeStore,
    home: PathBuf,
    configuration: Configuration,
    packages: Vec<Arc<Package>>,
    pinned_versions: RefCell<BTreeMap<(String, String), Arc<Package>>>,
    active_prompts: RefCell<BTreeMap<String, Weak<crate::turns::LiveCapabilities>>>,
    resources: Option<PathBuf>,
    /// Why `resources` is absent, with the path that the gateway looked for.
    resources_error: Option<String>,
    /// The provider driver that counts inspected prompts, set after providers start.
    prompt_counter: RefCell<Option<vis_model::ModelDriver>>,
    pub(crate) shells: sdk_shell::Shells,
    shell_context: vis_tools::native::ShellContext,
    gateway: RefCell<Weak<vis_core::Gateway>>,
    provider_scopes: provider_scope::Scopes,
    retained: retained::Cache,
    automation_runtimes: RefCell<automation::RuntimeCatalog>,
    extension_reload: Mutex<()>,
    extension_scopes: extension_scope::Scopes,
    /// The skill view of each session that its worker shares.
    skill_gates: RefCell<BTreeMap<String, vis_tools::native::SkillGate>>,
    prompt_cache: prompt_cache::Cache,
    _runtime_store: Option<fs::File>,
}

type Tool = (
    Rc<LazyWorker>,
    ToolDefinition,
    String,
    String,
    crate::turns::RuntimePrompt,
);

impl Installed {
    pub(super) async fn discover(
        home: PathBuf,
        configuration: Configuration,
        store: NativeStore,
    ) -> Self {
        vis_tools::native::keep_nested_projects_in(home.join("cache").join("nested-projects"));
        vis_tools::native::on_nested_projects(crate::host::prompt_watch::nested_ready);
        let discover_from = home.clone();
        let (packages, resources, runtime_store) =
            crate::host::spawn_blocking(move || discover_at_startup(&discover_from))
                .await
                .unwrap_or_else(|error| (Vec::new(), Err(error.to_string()), None));
        Self {
            store,
            home,
            configuration,
            packages: packages.into_iter().map(Arc::new).collect(),
            _runtime_store: runtime_store,
            pinned_versions: Default::default(),
            resources_error: resources.as_ref().err().cloned(),
            resources: resources.ok(),
            active_prompts: Default::default(),
            skill_gates: Default::default(),
            prompt_counter: Default::default(),
            shells: Default::default(),
            shell_context: Default::default(),
            gateway: RefCell::default(),
            provider_scopes: Default::default(),
            retained: Default::default(),
            automation_runtimes: Default::default(),
            extension_reload: Default::default(),
            extension_scopes: Default::default(),
            prompt_cache: Default::default(),
        }
    }

    pub(super) fn attach(self: &Rc<Self>, gateway: &Rc<vis_core::Gateway>) {
        let previous = self.gateway.replace(Rc::downgrade(gateway));
        if previous.strong_count() == 0 {
            self.schedule_scope_reaper();
            self.start_prompt_warmer();
        }
    }

    /// Live resources for `/metrics`.
    pub(crate) fn gauges(&self) -> Vec<(&'static str, usize)> {
        let (scopes, workers) = self.extension_scopes.counts();
        vec![
            ("env_cache_size", self.retained.idle()),
            ("extension_scopes", scopes),
            ("extension_workers", workers),
        ]
    }

    pub(crate) fn start_shell_retention(self: &Rc<Self>) {
        sdk_shell::Shells::start_retention(self);
    }

    pub(crate) async fn release_session(&self, id: &str) {
        drop(self.shell_context.owner_ended(id).await);
        self.retained.release(id);
        self.prompt_cache.release(id);
        self.skill_gates.borrow_mut().remove(id);
        self.shells.release(|(_, session)| session == id);
        super::extensions::release_worker_views(id);
    }

    pub(super) fn reload_extensions<'a>(
        &'a self,
        root_dir: Option<String>,
    ) -> vis_core::services::ApiFuture<'a, vis_core::extensions::Reload> {
        Box::pin(async move {
            use super::extensions::directories;
            let _load = self.extension_reload.lock().await;
            crate::host::prompt_watch::bump();
            let failed = || {
                ApiError::new(
                    503,
                    "extensions-unavailable",
                    "The extension runtime is not available",
                )
            };
            let mut paths = self.configuration.paths.clone();
            paths.root.clone_from(&root_dir);
            let id = Config::read(
                self.configuration.files.clone(),
                paths,
                ConfigSources::default(),
            )
            .await
            .map_err(|error| config_read_error(&error))?
            .runtime()
            .map_err(|_| config_error())?;
            let root = root_dir.map(PathBuf::from);
            self.retained.clear();
            self.provider_scopes.invalidate(root.as_deref());
            super::extensions::clear_loose_discovery();
            let canonical = root.as_deref().and_then(|path| canonicalize(path).ok());
            super::extensions::reload_worker_views(canonical.as_deref().or(root.as_deref()));
            self.extension_scopes.reload(root.as_deref()).await;
            let gateway = self.gateway.borrow().upgrade();
            if let Some(gw) = &gateway {
                gw.views().retire_extension_views(gw, None).await;
            }
            let (home, user) = host_roots(&self.home).map_err(|_| failed())?;
            let mut report = vis_core::extensions::Reload::default();
            for (scope, path) in directories(&home, &user, root.as_deref()) {
                let mut catalog = BTreeMap::new();
                let mut complete = self.resources.is_some() && !self.packages.is_empty();
                let mut loaded = Vec::new();
                let mut failed_count = 0;
                for package in &self.packages {
                    if self.resources.is_some() {
                        let scope_root = root.clone().filter(|_| scope == "project");
                        let bound = self
                            .extension_scope(
                                "",
                                scope_root,
                                ConfigSources {
                                    global: scope == "global",
                                    project: scope == "project",
                                },
                                package.clone(),
                            )
                            .await
                            .map_err(|_| failed())?;
                        let rows = &bound.declarations;
                        let failures = bound.failed.len();
                        let runtime = &package.descriptor().id;
                        if runtime == &id {
                            loaded = rows
                                .iter()
                                .filter_map(|row| row["name"].as_str().map(str::to_owned))
                                .collect();
                            failed_count = failures;
                        }
                        complete &= failures == 0;
                        for row in rows {
                            if let Some(name) = row["name"].as_str() {
                                catalog.insert(name.to_owned(), (runtime.clone(), row.clone()));
                            }
                        }
                    }
                }
                let owner_root = root.as_deref().filter(|_| scope == "project");
                self.sync_automations(owner_root, catalog, complete).await?;
                report.loaded += loaded.len() as u64;
                report.failed += failed_count as u64;
                report.scopes.push(json!({"scope":scope,"dirs":[path],"loaded":loaded.len(),"failed":failed_count,"extensions":loaded}));
            }
            crate::host::prompt_watch::bump();
            Ok(report)
        })
    }

    pub(crate) fn runtimes(&self) -> Vec<Value> {
        let mut rows = BTreeMap::new();
        for package in self.packages.iter().filter(|p| can_run(p)) {
            let desc = package.descriptor();
            if let Some(session) = &desc.session {
                let persistent = matches!(&session.state, package::State::Stored { .. });
                rows.insert(
                    desc.id.clone(),
                    public_descriptor(
                        desc,
                        &session.tool.name,
                        persistent,
                        self.resources.is_some(),
                    ),
                );
            }
        }
        rows.into_values().collect()
    }

    pub(crate) async fn prepare_session(
        &self,
        mut input: NewSession,
    ) -> Result<NewSession, ApiError> {
        let mut paths = self.configuration.paths.clone();
        if input.root.is_some() {
            paths.root.clone_from(&input.root);
        }
        let raw_sources = input.sources.as_ref().map(|value| json!(value));
        let sources = ConfigSources::from_saved(raw_sources.as_ref());
        let config = Config::read(self.configuration.files.clone(), paths, sources)
            .await
            .map_err(|error| config_read_error(&error))?;
        let id = match input.runtime_id.take() {
            Some(id) => id,
            None => config.runtime().map_err(|_| config_error())?,
        };
        let package = if let Some(pin) = input.runtime_artifact_digest.take() {
            let (package, _) = self.select_pin(&id, &pin).await?;
            input.runtime_artifact_digest = Some(pin);
            package
        } else if let Some(package) = self.package(&id) {
            if !can_run(&package) {
                return Err(runtime_unavailable(&id));
            }
            if let Some(error) = self.resources_error.as_deref() {
                return Err(ApiError::new(
                    400,
                    "runtime-unavailable",
                    format!("Session runtime is not available: {}. {error}", json!(id)),
                )
                .extra("runtime_id", id.as_str()));
            }
            let store = self.home.join("runtimes");
            let selected = Arc::clone(&package);
            let pin = crate::host::spawn_blocking(move || {
                let digest = selected.review_and_pin(&store)?;
                Ok::<_, io::Error>(format!("{}/{}", selected.descriptor().version, digest))
            })
            .await
            .ok()
            .and_then(Result::ok)
            .ok_or_else(|| runtime_unavailable(&id))?;
            input.runtime_artifact_digest = Some(pin);
            package
        } else {
            return Err(ApiError::new(
                400,
                "unknown-runtime",
                format!("Unknown session runtime: {}", json!(id)),
            )
            .extra("runtime_id", id));
        };
        let package = interpreter::bind_scope(package, &self.home)
            .await
            .map_err(|error| {
                ApiError::new(400, "runtime-unavailable", error.to_string())
                    .extra("runtime_id", id.as_str())
            })?;
        let mut names = super::extensions::builtin_names();
        let root = input.root.as_deref().map(PathBuf::from);
        if let Some(resources) = &self.resources
            && package.descriptor().roles.contains(&Role::Extension)
            && (input.client_extensions.is_some()
                || package.descriptor().discovery.is_some()
                    && input.model.is_none()
                    && input.model_pref.is_none()
                    && default_needs_extensions(config.providers().default_provider.as_deref()))
        {
            let (installed, extensions, _) = super::extensions::Installed::load_report(
                self.home.clone(),
                root,
                resources,
                sources,
                package,
                super::extensions::InstalledContext {
                    store: self.store.clone(),
                    session: String::new(),
                    attachments: Default::default(),
                    gateway: Weak::new(),
                },
            )
            .await
            .map_err(|_| config_error())?;
            if input.client_extensions.is_some() {
                names.extensions = extensions
                    .iter()
                    .filter_map(|row| row["name"].as_str().map(str::to_owned))
                    .collect();
                names
                    .symbols
                    .extend(installed.names().map(|name| name.replace('/', ".")));
            }
            if input.model.is_none() && input.model_pref.is_none() {
                let config = config.providers();
                let provider = config.default_provider.as_deref().or_else(|| {
                    installed.provider_ids().find(|id| {
                        installed
                            .provider(id)
                            .is_some_and(|row| row["is_managed"] == true)
                            || config.providers.iter().any(|entry| entry.id == *id)
                    })
                });
                if let Some(provider) = provider
                    && let Some(row) = installed.provider(provider)
                    && let Some(model) = config.default_model.as_deref().or_else(|| {
                        row["preset"]["default_models"]
                            .get(0)
                            .and_then(Value::as_str)
                    })
                {
                    input.model = Some(ModelPin {
                        provider: provider.into(),
                        model: model.into(),
                    });
                }
            }
        }
        if let Some(wire) = input.client_extensions.as_ref() {
            vis_core::extensions::client::Manifest::check(wire.clone(), &names)?;
        }
        input.runtime_id = Some(id);
        Ok(input)
    }

    pub(super) async fn session_extension_names(
        &self,
        facts: &SessionFacts,
        names: &mut vis_core::extensions::Names,
    ) -> Result<(), ApiError> {
        let Some(resources) = &self.resources else {
            return Ok(());
        };
        let id = &facts.session.runtime_id;
        let selected = if let Some(pin) = &facts.session.runtime_artifact_digest {
            Some(self.select_pin(id, pin).await?.0)
        } else {
            self.package(id)
        };
        let Some(package) = selected else {
            return Ok(());
        };
        let settings = self
            .store
            .settings_read(vis_core::store::SettingOwner::Session(
                facts.session.id.clone(),
            ))
            .await?;
        super::extensions::loose_names(
            &self.home,
            facts.root.as_deref().map(Path::new),
            &package,
            resources,
            ConfigSources::from_saved(settings.get(vis_config::SESSION_SOURCES)),
            names,
        )
        .await
        .map_err(|_| config_error())
    }

    pub(crate) async fn run_block(
        &self,
        facts: SessionFacts,
        source: String,
    ) -> Result<(String, bool), ApiError> {
        let id = NativeRandom
            .uuid()
            .ok_or_else(|| ApiError::new(500, "internal-error", "Cannot make a block ID."))?;
        let (worker, definition, _, _, _) =
            self.tool(&facts, &id, None, None).await?.ok_or_else(|| {
                ApiError::new(
                    503,
                    "runtime-unavailable",
                    "Select an available session runtime.",
                )
            })?;
        let result = worker
            .evaluate(
                Invocation {
                    run: vis_engine::driver::Run {
                        session_id: facts.session.id,
                        turn_id: id.clone(),
                        run_id: id.clone(),
                    },
                    iteration: 0,
                    index: 0,
                    call: vis_providers::canonical::ToolCall {
                        id,
                        name: definition.name,
                        input: Value::Null,
                    },
                    source,
                    provider: None,
                },
                None,
            )
            .await
            .map_err(|_| migration::failed(&facts.session.runtime_id))?;
        let mut output = result.stdout.unwrap_or_default();
        output.truncate(output.trim_end().len());
        let is_error = result.error.is_some();
        if let Some(error) = result.error {
            if !output.is_empty() {
                output.push('\n');
            }
            output.push_str(&error);
        }
        Ok((output, is_error))
    }

    fn package(&self, id: &str) -> Option<Arc<Package>> {
        self.packages
            .iter()
            .find(|p| p.descriptor().id == id)
            .cloned()
    }

    async fn pinned(&self, id: &str, pin: &str) -> Result<Arc<Package>, ApiError> {
        let unavailable =
            || migration::unavailable(id, pin.rsplit_once('/').map_or(pin, |(_, digest)| digest));
        let (version, digest) = pin.split_once('/').ok_or_else(unavailable)?;
        let digest = runtime::Sha256::try_from(digest.to_owned()).map_err(|_| unavailable())?;
        let digest = digest.as_str();
        let key = (id.to_owned(), version.to_owned());
        let same_version = self
            .package(id)
            .filter(|p| p.descriptor().version == version)
            .or_else(|| self.pinned_versions.borrow().get(&key).cloned());
        let cached = same_version.is_some();
        let (home, runtime_id, version, digest) = (
            self.home.clone(),
            id.to_owned(),
            version.to_owned(),
            digest.to_owned(),
        );
        let package = crate::host::spawn_blocking(move || {
            let package = match same_version {
                Some(package) => package,
                None => Arc::new(
                    Package::resolve_at(&home, &runtime_id, &version, Target::host()?)
                        .ok()?
                        .with_sha256(digest::sha256),
                ),
            };
            if !can_run(&package) {
                return None;
            }
            package
                .verify_admission(&home.join("runtimes"), &digest)
                .ok()?;
            Some(package)
        })
        .await
        .ok()
        .flatten()
        .ok_or_else(unavailable)?;
        if !cached {
            let mut versions = self.pinned_versions.borrow_mut();
            if versions.len() >= 8 {
                versions.pop_first();
            }
            versions.insert(key, package.clone());
        }
        Ok(package)
    }

    /// The pin of a package that passes review, to move the session `pin` to.
    async fn reviewed_pin(&self, package: &Arc<Package>, pin: &str) -> Option<migration::Pin> {
        let path = self.home.join("runtimes");
        let candidate = Arc::clone(package);
        let digest = crate::host::spawn_blocking(move || candidate.review(&path))
            .await
            .ok()?
            .ok()?;
        Some(migration::Pin {
            old: pin.to_owned(),
            new: format!("{}/{}", package.descriptor().version, digest),
        })
    }

    async fn select_pin(
        &self,
        id: &str,
        pin: &str,
    ) -> Result<(Arc<Package>, Option<migration::Pin>), ApiError> {
        if let Some(target) = migration::configured(id, pin) {
            if !pin.contains('/') {
                migration::verify_archive(&self.home, id, pin).await?;
            } else if !store_cleanup::is_retired(&self.home, id, pin) {
                self.pinned(id, pin).await?;
            }
            let package = self.pinned(id, &target).await?;
            let stored = package
                .descriptor()
                .session
                .as_ref()
                .is_some_and(|s| matches!(&s.state, package::State::Stored { .. }));
            if !stored {
                return Err(migration::failed(id));
            }
            return Ok((
                package,
                Some(migration::Pin {
                    old: pin.to_owned(),
                    new: target,
                }),
            ));
        }
        let managed = managed::overrides(&self.home.join("runtimes"), id);
        if let Some(package) = self
            .package(id)
            .filter(|p| !managed && migration::accepts(p, pin))
        {
            migration::verify_archive(&self.home, id, pin).await?;
            let migration = self
                .reviewed_pin(&package, pin)
                .await
                .ok_or_else(|| migration::unavailable(id, pin))?;
            return Ok((package, Some(migration)));
        }
        let old = match self.pinned(id, pin).await {
            Ok(old) => old,
            Err(error) => return self.retired_pin(id, pin).await.ok_or(error),
        };
        // A session pin is set at creation, not chosen. When the newest
        // installed package of the runtime keeps the same state format, the
        // session moves to it and keeps its saved state.
        // A package that does not pass review leaves the session on its pin.
        if let Some(package) = self
            .package(id)
            .filter(|package| !managed && migration::same_state(package, &old))
            && let Some(migration) = self.reviewed_pin(&package, pin).await
        {
            return Ok((package, Some(migration)));
        }
        Ok((old, None))
    }

    async fn retired_pin(
        &self,
        id: &str,
        pin: &str,
    ) -> Option<(Arc<Package>, Option<migration::Pin>)> {
        let target = store_cleanup::retired_target(&self.home, id, pin)?;
        let package = self.pinned(id, &target).await.ok()?;
        Some((
            package,
            Some(migration::Pin {
                old: pin.to_owned(),
                new: target,
            }),
        ))
    }

    pub(crate) async fn prepare_fork(
        &self,
        id: String,
        through: Option<String>,
    ) -> Result<(), ApiError> {
        let facts = self
            .store
            .fork_facts(id, through)
            .await
            .map_err(|_| ApiError::new(409, "fork-failed", "Could not fork this session"))?;
        let Some(facts) = facts else { return Ok(()) };
        let runtime = &facts.session.runtime_id;
        if let Some(pin) = &facts.session.runtime_artifact_digest {
            let (_, migration) = self.select_pin(runtime, pin).await?;
            if migration.is_some() {
                self.tool(&facts, "fork", None, None).await?;
            }
        }
        Ok(())
    }

    pub(super) async fn tool(
        &self,
        facts: &SessionFacts,
        activation: &str,
        turn: Option<&vis_engine::queue::Turn>,
        sampling: Option<Rc<super::mcp::SamplingModel>>,
    ) -> Result<Option<Tool>, ApiError> {
        let id = &facts.session.runtime_id;
        let (package, migration) = if let Some(pin) = &facts.session.runtime_artifact_digest {
            self.select_pin(id, pin).await?
        } else if let Some(package) = self.package(id) {
            (package, None)
        } else {
            return Ok(None);
        };
        if !can_run(&package) {
            return Err(runtime_unavailable(id));
        }
        let Some(resources) = &self.resources else {
            return if migration.is_some() {
                Err(migration::failed(id))
            } else {
                Ok(None)
            };
        };
        let (mut definition, source_key, language, mut prompt) =
            package_tool(package.descriptor()).ok_or_else(|| runtime_unavailable(id))?;
        let gateway = self.gateway.borrow().clone();
        shell_rules(
            &gateway,
            &facts.session.id,
            package.descriptor(),
            &mut prompt,
        )
        .await;
        let base = self.prompt_base(facts).await?;
        let (lease, prior) = self.retained.checkout(&facts.session.id);
        // A block run without a turn uses the kept worker too. Each run saves the state.
        let prior = prior.filter(|_| migration.is_none());
        let sources = base.sources;
        let catalog = if package.descriptor().roles.contains(&Role::Extension) {
            self.extension_scope(
                &facts.session.id,
                facts.root.as_ref().map(PathBuf::from),
                sources,
                package.clone(),
            )
            .await
            .ok()
        } else {
            None
        };
        let (extensions, attachment_owner) = if let Some(catalog) = &catalog {
            (catalog.workers.clone(), catalog.attachments.clone())
        } else {
            let attachments = prior
                .as_ref()
                .map_or_else(AttachmentOwner::default, |entry| entry.owner.clone());
            let extensions = super::extensions::Installed::builtin_only(
                self.home.clone(),
                &super::extensions::InstalledContext {
                    store: self.store.clone(),
                    session: facts.session.id.clone(),
                    attachments: attachments.clone(),
                    gateway: gateway.clone(),
                },
            );
            (Rc::new(extensions), attachments)
        };
        if let Some(text) = &mut definition.description {
            extensions.description(text);
        }
        let live = Rc::new(RefCell::new(None));
        let folds = Rc::default();
        let mut lazy = LazyWorker {
            store: self.store.clone(),
            attachment_owner,
            home: self.home.clone(),
            configuration: self.configuration.clone(),
            facts: facts.clone(),
            package,
            resources: resources.clone(),
            tool_name: definition.name.clone(),
            worker: Mutex::new(None),
            lease,
            prior: RefCell::new(prior),
            extensions,
            catalog,
            gateway,
            activation: activation.into(),
            turn_id: turn.map(|turn| turn.turn_id.clone()),
            live_turn: turn.is_some(),
            position: turn.and_then(|turn| turn.position),
            session_context: Default::default(),
            shell_context: self.shell_context.clone(),
            live: live.clone(),
            folds: Rc::clone(&folds),
            bound_tools: RefCell::default(),
            fold_count: Rc::default(),
            sampling,
            skills: self.skill_gate(&facts.session.id),
        };
        if let Some(pin) = migration {
            lazy.migrate(id, &pin).await?;
        }
        let (base, mut input, standing) = self
            .prompt_parts(facts, &lazy.extensions.guidance_roots)
            .await?;
        let child = standing
            .get("agent")
            .is_some_and(|agent| agent.get("role").and_then(Value::as_str) == Some("subagent"));
        input.extensions = lazy.extensions.prompts(facts, child).await;
        if let Some(catalog) = &lazy.catalog {
            catalog.prompts.replace(Some(input.extensions.clone()));
        }
        base.guides.add(&mut input, &prompt, &standing, false);
        prompt_inspector::apply_standing(&mut input, &standing, &prompt);
        let mut active = self.active_prompts.borrow_mut();
        active.retain(|_, entry| entry.strong_count() != 0);
        active.insert(facts.session.id.clone(), Rc::downgrade(&live));
        let lazy = Rc::new(lazy);
        if lazy.live_turn {
            lazy.prestart();
        }
        Ok(Some((
            lazy,
            definition,
            source_key,
            language,
            crate::turns::RuntimePrompt {
                runtime: prompt,
                input,
                live,
                folds,
            },
        )))
    }
}

fn can_run(package: &Package) -> bool {
    session_peer::available(package.descriptor())
        && !package.operation_unavailable(package::PackageOperation::Session)
}

fn config_read_error(error: &vis_config::ConfigError) -> ApiError {
    if let vis_config::ConfigError::Invalid { .. } = error {
        let message = error.to_string();
        return ApiError::new(400, "invalid-config", &message).public(message);
    }
    config_error()
}

fn config_error() -> ApiError {
    ApiError::new(
        400,
        "invalid-runtime",
        "Select a valid session runtime in the configuration.",
    )
}

fn runtime_unavailable(id: &str) -> ApiError {
    ApiError::new(
        400,
        "runtime-unavailable",
        format!("Session runtime is not available: {}", json!(id)),
    )
    .extra("runtime_id", id)
}

fn public_descriptor(d: &Descriptor, tool_name: &str, persistent: bool, available: bool) -> Value {
    json!({"id":d.id,"display_name":d.display_name,"language":d.language,"version":d.version,
        "guest_protocol":d.protocol_for(Role::Session),"tool_name":tool_name,
        "persistence":if persistent { "persistent" } else { "ephemeral" },"available":available})
}

/// The sandbox rules for a session that turned shell commands off.
async fn shell_rules(
    gateway: &Weak<vis_core::Gateway>,
    sid: &str,
    desc: &Descriptor,
    prompt: &mut prompt::Runtime,
) {
    if let Some(session) = &desc.session
        && !shell_on(gateway, sid).await
    {
        prompt.sandbox_body = sandbox_rules::render(
            &session.prompts.capabilities,
            sandbox_rules::Facts { shell_on: false },
        );
    }
}

/// Whether the session setting `bash` lets the model run shell commands. Unknown means on.
async fn shell_on(gateway: &Weak<vis_core::Gateway>, sid: &str) -> bool {
    let Some(gateway) = gateway.upgrade() else {
        return true;
    };
    vis_core::session_setting(&gateway, sid, "bash")
        .await
        .ok()
        .and_then(|value| value.as_bool())
        .unwrap_or(true)
}

fn package_tool(desc: &Descriptor) -> Option<(ToolDefinition, String, String, prompt::Runtime)> {
    let session = desc.session.as_ref()?;
    let tool = &session.tool;
    let core = &session.prompts.core;
    let prompt = prompt::Runtime {
        id: desc.id.clone(),
        display_name: desc.display_name.clone(),
        tool_name: tool.name.clone(),
        core: [core.clone(), core.clone()],
        sandbox_tag: "sandbox-shims".into(),
        sandbox_body: sandbox_rules::render(
            &session.prompts.capabilities,
            sandbox_rules::Facts { shell_on: true },
        ),
        presentation: session
            .presentation
            .as_ref()
            .map_or_else(Default::default, |value| {
                use prompt::Guide;
                let mut guides: [Option<String>; 8] = Default::default();
                #[expect(
                    clippy::indexing_slicing,
                    reason = "Guide has eight values and the array has eight slots"
                )]
                if let Some(value) = &value.guides {
                    guides[Guide::CouncilLead as usize] = value.council_lead.clone();
                    guides[Guide::CouncilChild as usize] = value.council_child.clone();
                    guides[Guide::ParentHistory as usize] = value.parent_history_hint.clone();
                    guides[Guide::Shell as usize] = value.shell.clone();
                    guides[Guide::CouncilMessages as usize] = value.council_messages.clone();
                    guides[Guide::CouncilReply as usize] = value.council_reply.clone();
                    guides[Guide::History as usize] = value.history.clone();
                    guides[Guide::Mcp as usize] = value.mcp.clone();
                }
                prompt::Presentation {
                    context_intro: value.context_intro.clone(),
                    fold_call: value.fold_call.clone(),
                    guides,
                }
            }),
    };
    let key = tool.source_parameter.clone();
    let definition = ToolDefinition {
        name: tool.name.clone(),
        description: Some(tool.description.clone()),
        schema: json!({"type":"object","properties":{(&key):{"type":"string"}}, "required":[key], "additionalProperties":false}),
    };
    Some((definition, key, desc.language.clone(), prompt))
}

pub(super) fn bundle_resources(bundle: &Path) -> io::Result<PathBuf> {
    let path = env::var_os("VIS_GATEWAY_RESOURCES")
        .map(PathBuf::from)
        .unwrap_or_else(|| {
            if bundle.join("vis-jail").is_dir() {
                bundle.to_owned()
            } else {
                bundle.join("resources")
            }
        });
    path.canonicalize().map_err(|error| {
        io::Error::new(
            error.kind(),
            format!(
                "Cannot find the gateway resources {}: {error}. Set VIS_GATEWAY_RESOURCES.",
                path.display()
            ),
        )
    })
}

/// Copy each version of the runtime `id` that the gateway bundle carries to
/// `home/runtimes/<id>/<version>`. Staging does not replace existing bytes.
/// Return true when a version was copied. A clean Vis home can then install
/// extensions without a separate runtime install.
pub(super) fn stage_bundled(bundle: &Path, home: &Path, id: &str) -> io::Result<bool> {
    let source = bundle.join("runtimes").join(id);
    if !package::valid_id(id) || !source.is_dir() {
        return Ok(false);
    }
    let parent = home.join("runtimes").join(id);
    let mut staged = false;
    for entry in fs::read_dir(&source)? {
        let entry = entry?;
        if !entry.file_type()?.is_dir() || !entry.path().join("vis-runtime.json").is_file() {
            continue;
        }
        let destination = parent.join(entry.file_name());
        if destination.exists() {
            continue;
        }
        fs::DirBuilder::new()
            .recursive(true)
            .mode(0o700)
            .create(&parent)?;
        let id = NativeRandom
            .uuid()
            .ok_or_else(|| io::Error::other("Cannot make a staging name."))?;
        let scratch = parent.join(format!(".stage-{id}"));
        let result =
            copy_tree(&entry.path(), &scratch).and_then(|()| fs::rename(&scratch, &destination));
        if result.is_err() {
            let _ = fs::remove_dir_all(&scratch);
        }
        result?;
        staged = true;
    }
    Ok(staged)
}

/// Copy a runtime package. A link in a package is an error.
fn copy_tree(from: &Path, to: &Path) -> io::Result<()> {
    fs::create_dir(to)?;
    for entry in fs::read_dir(from)? {
        let entry = entry?;
        let kind = entry.file_type()?;
        let target = to.join(entry.file_name());
        if kind.is_dir() {
            copy_tree(&entry.path(), &target)?;
        } else if kind.is_symlink() {
            return Err(io::Error::other(format!(
                "Invalid file in a runtime package: {}",
                entry.path().display()
            )));
        } else {
            fs::copy(entry.path(), &target)?;
        }
    }
    Ok(())
}

fn discover(home: &Path) -> (Vec<Package>, Result<PathBuf, String>) {
    let exe = env::current_exe();
    let bundle = exe.as_ref().ok().and_then(|path| path.parent());
    let resources = exe.as_ref().map_err(ToString::to_string).and_then(|path| {
        bundle_resources(path.parent().unwrap_or(path)).map_err(|error| error.to_string())
    });
    let packages = store_cleanup::selected_packages(home, bundle).unwrap_or_default();
    (packages, resources)
}

fn discover_at_startup(home: &Path) -> (Vec<Package>, Result<PathBuf, String>, Option<fs::File>) {
    if let Ok(exe) = env::current_exe()
        && let Some(bundle) = exe.parent()
    {
        store_cleanup::at_startup(home, bundle);
    }
    scratch::sweep_at_startup();
    let locked = match store_cleanup::hold(home) {
        Ok(lock) => lock,
        Err(error) => {
            return (Vec::new(), Err(error.to_string()), None);
        }
    };
    let (packages, resources) = discover(home);
    (packages, resources, Some(locked))
}

pub(super) struct LazyWorker {
    store: NativeStore,
    attachment_owner: AttachmentOwner,
    home: PathBuf,
    configuration: Configuration,
    facts: SessionFacts,
    package: Arc<Package>,
    resources: PathBuf,
    tool_name: String,
    worker: Mutex<Option<(retained::Worker, Value)>>,
    lease: retained::Lease,
    prior: RefCell<Option<retained::Entry>>,
    extensions: Rc<super::extensions::Installed>,
    catalog: Option<Rc<extension_scope::Catalog>>,
    gateway: Weak<vis_core::Gateway>,
    activation: String,
    turn_id: Option<String>,
    live_turn: bool,
    position: Option<u64>,
    session_context: RefCell<Value>,
    shell_context: vis_tools::native::ShellContext,
    live: Rc<crate::turns::LiveCapabilities>,
    folds: Rc<RefCell<Vec<vis_engine::fold::Intent>>>,
    fold_count: Rc<Cell<u64>>,
    bound_tools: RefCell<Object>,
    /// The model of the turn, for an MCP sampling request.
    sampling: Option<Rc<super::mcp::SamplingModel>>,
    skills: vis_tools::native::SkillGate,
}

impl Drop for LazyWorker {
    fn drop(&mut self) {
        let entry = if let Some((mut worker, _)) = self.worker.get_mut().take() {
            if let Some(saved) = &mut worker.continuity {
                saved.capabilities.clone_from(&self.live.borrow());
            }
            worker.retire(self.attachment_owner.clone())
        } else {
            self.prior.get_mut().take()
        };
        if let Some(entry) = entry {
            self.lease.park(entry);
            self.lease.arm();
        }
    }
}

impl Tools for LazyWorker {
    fn preflight(&self, call: &Invocation) -> Option<String> {
        (call.run.session_id != self.facts.session.id || call.call.name != self.tool_name)
            .then(|| "This tool cannot run in this session.".into())
    }
    fn cancelled_activity(&self, run: &Run, iteration: u64, index: usize) -> Option<Value> {
        self.extensions.cancelled_activity(run, iteration, index)
    }
    fn display_source(&self, call: &Invocation) -> LocalFuture<'_, Option<String>> {
        let source = call.source.clone();
        Box::pin(async move {
            if source.len() > 1_048_576 {
                return None;
            }
            let slot = self.worker.lock().await;
            // The slot lock keeps the next run from taking the kept worker during the request.
            let kept = self.prior.take();
            let running = slot.as_ref().map(|(worker, _)| worker);
            let formatted =
                display_with(running, kept.as_ref().map(|entry| &entry.worker), &source).await;
            self.prior.replace(kept);
            if let Some(formatted) = formatted {
                return formatted;
            }
            drop(slot);
            format::package_display(
                &self.home,
                &self.resources,
                Arc::clone(&self.package),
                source,
            )
            .await
        })
    }
    fn run(&self, call: Invocation) -> LocalFuture<'_, ToolResult> {
        Box::pin(async move {
            self.evaluate(call, None)
                .await
                .unwrap_or_else(|error| failed(error.to_string()))
        })
    }

    fn run_cancellable<'a>(
        &'a self,
        call: Invocation,
        cancel: &'a Cancel,
    ) -> LocalFuture<'a, Option<ToolResult>> {
        Box::pin(async move {
            let interrupt = EvalInterrupt::default();
            let mut run = self.evaluate(call, Some(&interrupt));
            if let Some(result) = cancel.race(&mut run).await {
                return Some(result.unwrap_or_else(|error| failed(error.to_string())));
            }
            // Keep the invocation and activation alive for the peer's unwind fence.
            // Keep a finished block's result even when its checkpoint is cancelled.
            if cancel.parking() || !interrupt.send() {
                return None;
            }
            let settled = interrupt.settled.get();
            let result = run.await;
            settled.then(|| result.unwrap_or_else(|error| failed(error.to_string())))
        })
    }
}

#[derive(Default)]
struct EvalInterrupt {
    sent: Cell<bool>,
    settled: Cell<bool>,
    #[cfg(any(target_os = "macos", target_os = "linux", windows))]
    capture_cancel: tokio::sync::Notify,
    #[cfg(any(target_os = "macos", target_os = "linux", windows))]
    peer: Cell<Option<Rc<session_peer::live::Peer>>>,
}

impl EvalInterrupt {
    fn bind(&self, worker: &retained::Worker) {
        #[cfg(any(target_os = "macos", target_os = "linux", windows))]
        self.peer
            .set(worker.peer.as_ref().map(|live| live.peer.clone()));
        #[cfg(not(any(target_os = "macos", target_os = "linux", windows)))]
        let _ = worker;
    }

    fn unbind(&self) -> bool {
        #[cfg(any(target_os = "macos", target_os = "linux", windows))]
        self.peer.take();
        self.sent.get()
    }

    fn send(&self) -> bool {
        #[cfg(any(target_os = "macos", target_os = "linux", windows))]
        if let Some(peer) = self.peer.take() {
            self.sent.set(true);
            if self.settled.get() {
                self.capture_cancel.notify_one();
            } else {
                peer.interrupt();
            }
            return true;
        }
        false
    }
}

/// Ask the running or the kept session worker for the display form of a
/// source. Return `None` if neither is live; the caller then starts a worker.
async fn display_with(
    running: Option<&retained::Worker>,
    kept: Option<&retained::Worker>,
    source: &str,
) -> Option<Option<String>> {
    let worker = running
        .into_iter()
        .chain(kept)
        .find(|worker| !worker.is_stopped())?;
    if !worker
        .package_capabilities()
        .is_some_and(|cap| cap.supports(runtime::FORMAT_SOURCE))
    {
        return Some(None);
    }
    let reply = worker
        .worker()
        .request(Operation::FormatSource {
            source: source.to_owned(),
        })
        .await;
    Some(
        reply
            .ok()
            .and_then(|reply| format_display_code(source, reply)),
    )
}

impl LazyWorker {
    /// Start the worker on the new pin of a runtime migration.
    async fn migrate(&mut self, id: &str, pin: &migration::Pin) -> Result<(), ApiError> {
        self.facts.session.runtime_artifact_digest = Some(pin.new.clone());
        let files = self.files().await.map_err(|_| migration::failed(id))?;
        let worker = self.start(&files, Some(pin)).await.map_err(|error| {
            glog!(session = self.facts.session.id; "Cannot migrate the session runtime: {error}");
            migration::failed(id)
        })?;
        *self.worker.get_mut() = Some((worker, files));
        Ok(())
    }

    /// Start the session worker while the model writes its first reply, so the
    /// first tool call does not wait for the start. The tool call takes the same
    /// slot: it waits for a start in progress, and it starts the worker again
    /// when this start failed or the file grants changed.
    fn prestart(self: &Rc<Self>) {
        let lazy = Rc::downgrade(self);
        crate::server::spawn_local(Box::pin(async move {
            let Some(lazy) = lazy.upgrade() else { return };
            let mut slot = lazy.worker.lock().await;
            if slot.is_some() {
                return;
            }
            let Ok(files) = lazy.files().await else {
                return;
            };
            lazy.live.replace(None);
            if let Ok(worker) = lazy.start(&files, None).await {
                *slot = Some((worker, files));
            }
        }));
    }

    fn evaluate<'a>(
        &'a self,
        call: Invocation,
        interrupt: Option<&'a EvalInterrupt>,
    ) -> LocalFuture<'a, Result<ToolResult, checkpoint::Unimported>> {
        Box::pin(async move {
            if let Some(error) = self.preflight(&call) {
                return Ok(failed(error));
            }
            let mut slot = self.worker.lock().await;
            let Ok(files) = self.files().await else {
                self.prior.replace(None);
                *slot = None;
                return Ok(failed("Cannot load the session file grants.".into()));
            };
            if slot
                .as_ref()
                .is_none_or(|(worker, applied)| worker.is_stopped() || applied != &files)
            {
                *slot = None;
                self.live.replace(None);
                match self.start(&files, None).await {
                    Ok(worker) => *slot = Some((worker, files)),
                    Err(error) => {
                        glog!(session = self.facts.session.id; "Cannot start the confined worker: {error}");
                        if let Some(refusal) = checkpoint::Unimported::from_io(&error) {
                            return Err(refusal);
                        }
                        return Ok(worker_start_failure(&error));
                    }
                }
            }
            #[expect(
                clippy::expect_used,
                reason = "the block above sets the slot or returns"
            )]
            let (worker, _) = slot.as_mut().expect("Session worker");
            worker.saved = false;
            if let Some(cap) = worker.package_capabilities()
                && cap.supports(runtime::SESSION_SERVICES)
                && let Some(gw) = self.gateway.upgrade()
            {
                let owners = crate::turns::mcp_owners(&self.facts);
                let catalogs = super::mcp::catalogs(&gw.services().mcp, &owners).await;
                if let Err(fault) = worker
                    .worker()
                    .request(Operation::BindData {
                        slots: Object::from_iter([("session_mcp_catalogs".into(), catalogs)]),
                    })
                    .await
                {
                    *slot = None;
                    self.live.replace(None);
                    return Ok(failed(fault.message));
                }
            }
            if worker.has_context()
                && let Err(error) = self.refresh_session_context(worker, &call).await
            {
                glog!(session = self.facts.session.id; "Cannot bind the session context: {error}");
                *slot = None;
                self.live.replace(None);
                return Ok(failed("Cannot bind the session context.".into()));
            }
            let op = call.call.name.clone();
            let mut hook = self
                .extensions
                .has_op_hooks(&op)
                .then(|| hook_payload(&call));
            if let Some(payload) = &hook
                && let Some(reason) = self.extensions.before_op(&op, payload).await
            {
                return Ok(failed(reason));
            }
            let owner = self.attachment_owner.begin(&call);
            self.fold_count.set(0);
            #[cfg(any(target_os = "macos", target_os = "linux", windows))]
            if let Some(peer) = worker.peer.as_mut()
                && let Err(error) = peer.before_eval()
            {
                glog!(session = self.facts.session.id; "Cannot begin a session checkpoint: {error}");
                *slot = None;
                self.live.replace(None);
                return Ok(failed("Cannot start a block in this session peer.".into()));
            }
            if let Some(interrupt) = interrupt {
                interrupt.bind(worker);
            }
            let mut result = worker.run(call).await;
            if let Some(interrupt) = interrupt {
                interrupt.settled.set(true);
            }
            #[cfg(any(target_os = "macos", target_os = "linux", windows))]
            let capture_cancel = interrupt
                .filter(|interrupt| !interrupt.sent.get())
                .map(|interrupt| &interrupt.capture_cancel);
            #[cfg(any(target_os = "macos", target_os = "linux", windows))]
            let retire_peer = self.settle_peer(worker, &mut result, capture_cancel).await;
            #[cfg(not(any(target_os = "macos", target_os = "linux", windows)))]
            let retire_peer = false;
            if interrupt.is_some_and(EvalInterrupt::unbind) {
                hook = None;
            }
            if let Some(payload) = &mut hook {
                hook_result(payload, &result);
            }
            result.fold_count = self.fold_count.replace(0);
            self.extensions.clear_activity();
            drop(owner);
            if retire_peer || !result.fatal && worker.is_stopped() {
                // The worker is no longer safe to reuse, but the block already settled.
                *slot = None;
                self.live.replace(None);
                if let Some(payload) = &hook {
                    self.extensions.after_op(&op, payload).await;
                }
                return Ok(result);
            }
            if !result.fatal
                && let (Some(format), Some(cap)) =
                    (self.state_format(), worker.package_capabilities())
                && checkpoint::save(
                    &self.store,
                    &self.home,
                    &self.facts.session.id,
                    self.turn_id.clone(),
                    &format,
                    cap,
                    worker.worker(),
                )
                .await
                .is_err()
            {
                // A failed capture can leave an incomplete transfer. Restart from the old state.
                *slot = None;
                self.live.replace(None);
                return Ok(failed("Cannot save the session runtime state.".into()));
            }
            if !result.fatal {
                self.refresh_prompt(worker).await;
                worker.saved = true;
            } else {
                self.live.replace(None);
            }
            if let Some(payload) = &hook {
                self.extensions.after_op(&op, payload).await;
            }
            Ok(result)
        })
    }
}

/// Seconds since the Unix epoch, as the hook payload of the extension host gives them.
fn epoch_seconds() -> f64 {
    std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map_or(0.0, |elapsed| elapsed.as_secs_f64())
}

/// Add the result of the operation to the `after` hook payload.
fn hook_result(payload: &mut Object, result: &ToolResult) {
    let value = if result.fatal {
        Value::Null
    } else {
        json!({"output": result.stdout, "error": result.error})
    };
    payload.insert("result".into(), value);
    payload.insert("ended_at".into(), json!(epoch_seconds()));
}

/// The `before` payload of an operation hook: the operation, its arguments and
/// the call identity (`extension-host.json#/$defs/hook_payload`).
fn hook_payload(call: &Invocation) -> Object {
    Object::from_iter([
        ("op".into(), json!(call.call.name)),
        ("args".into(), json!([call.source])),
        ("session_id".into(), json!(call.run.session_id)),
        ("iteration".into(), json!(call.iteration)),
        ("call_id".into(), json!(call.call.id)),
        ("started_at".into(), json!(epoch_seconds())),
    ])
}

#[inline(never)]
fn text_fields(value: Value, keys: &[&str], out: &mut [String]) -> Option<()> {
    debug_assert_eq!(keys.len(), out.len());
    match value {
        Value::Object(mut object) if object.len() == keys.len() => {
            for (key, slot) in keys.iter().zip(out) {
                let Value::String(value) = object.remove(*key)? else {
                    return None;
                };
                *slot = value;
            }
        }
        Value::Array(values) if values.len() == keys.len() => {
            for (value, slot) in values.into_iter().zip(out) {
                let Value::String(value) = value else {
                    return None;
                };
                *slot = value;
            }
        }
        _ => return None,
    }
    Some(())
}

fn prompt_capabilities(value: Value) -> Option<String> {
    let mut fields = [String::new(), String::new()];
    text_fields(value, &["core", "capabilities"], &mut fields)?;
    let [core, capabilities] = fields;
    let within_limit = [core.as_str(), capabilities.as_str()]
        .into_iter()
        .all(|text| text.chars().take(32_769).count() <= 32_768);
    within_limit.then_some(capabilities)
}

fn format_display_code(source: &str, value: Value) -> Option<String> {
    let mut replacement = String::new();
    text_fields(value, &["source"], std::slice::from_mut(&mut replacement))?;
    (!replacement.trim().is_empty() && replacement != source).then_some(replacement)
}

/// A new directory for the output logs and hang evidence of one session worker:
/// `logs/<UTC date>/runtime-<uuid>` under the Vis home.
pub(crate) fn worker_log_dir(home: &Path) -> Option<PathBuf> {
    let now = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .ok()?
        .as_millis() as u64;
    let id = NativeRandom.uuid()?;
    Some(
        home.join("logs")
            .join(crate::client::utc_date(now))
            .join(format!("runtime-{id}")),
    )
}

/// Add the boolean settings of one runtime to its worker hello limits. Other
/// values can hold credentials or host paths, so they stay in the host.
pub(crate) fn worker_settings(raw: &Value, runtime: &str, limits: &mut Object) {
    let Some(settings) = raw["runtime_settings"]
        .get(runtime)
        .and_then(Value::as_object)
    else {
        return;
    };
    let flags: Object = settings
        .iter()
        .filter(|(_, value)| value.is_boolean())
        .map(|(key, value)| (key.clone(), value.clone()))
        .collect();
    if !flags.is_empty() {
        limits.insert("settings".into(), Value::Object(flags));
    }
}

/// Keep the temporary directories writable for the sandbox interpreter.
/// Each path is canonical, so `/tmp` on macOS adds `/private/tmp`.
fn extend_temp_roots(write: &mut Vec<PathBuf>, tmpdir: Option<std::ffi::OsString>) {
    let candidates = [Some(env::temp_dir()), tmpdir.map(PathBuf::from)]
        .into_iter()
        .flatten()
        .chain(cfg!(unix).then(|| PathBuf::from("/tmp")));
    for path in candidates.filter_map(|path| canonicalize(path).ok()) {
        if !write.contains(&path) {
            write.push(path);
        }
    }
}

#[cfg(any(target_os = "macos", target_os = "linux", windows))]
const CHECKPOINT_WARNING: &str = "The runtime checkpoint did not advance. This live session keeps its state, but a restart would lose changes since the last saved checkpoint.";

#[cfg(any(target_os = "macos", target_os = "linux", windows))]
const CHECKPOINT_RESTART_WARNING: &str = "The runtime checkpoint did not advance. The next block starts from the last saved state, if any.";

#[cfg(any(target_os = "macos", target_os = "linux", windows))]
const INTERRUPT_RESTART_WARNING: &str = "The session runtime could not resume after interruption. The next block starts from the last checkpoint, if any. Unsaved changes were lost.";

#[cfg(any(target_os = "macos", target_os = "linux", windows))]
fn checkpoint_failure(result: &mut ToolResult, warning: &str) {
    let text = result.replay_text();
    let separator = if text.is_empty() { "" } else { "\n\n" };
    result.model_text = Some(format!("{text}{separator}Warning: {warning}"));
}

#[cfg(all(test, any(target_os = "macos", target_os = "linux", windows)))]
#[test]
fn checkpoint_failure_keeps_the_settled_block_result() {
    let mut result = ToolResult {
        stdout: Some("printed before capture".into()),
        error: Some("block error".into()),
        attachments: vec![json!({"id": "attachment"})],
        ..ToolResult::default()
    };
    let original = result.clone();
    checkpoint_failure(&mut result, CHECKPOINT_WARNING);
    let report = result.replay_text();
    assert!(report.contains("checkpoint did not advance"));
    assert!(report.contains("block error"));
    assert!(report.contains("printed before capture"));
    result.model_text = original.model_text.clone();
    assert_eq!(result, original);
}

fn failed(error: String) -> ToolResult {
    ToolResult {
        error: Some(error),
        ..Default::default()
    }
}

#[cold]
#[inline(never)]
fn start_fault(phase: &'static str, fault: runtime::Fault) -> io::Error {
    let kind = if fault.code == "runtime-timeout" {
        io::ErrorKind::TimedOut
    } else {
        io::ErrorKind::Other
    };
    io::Error::new(kind, format!("{phase} ({}): {}", fault.code, fault.message))
}

#[cold]
#[inline(never)]
fn failed_start(error: &io::Error) -> ToolResult {
    if error.kind() == io::ErrorKind::TimedOut {
        return ToolResult {
            is_timeout: true,
            ..failed("Cannot start the confined session worker before its deadline.".into())
        };
    }
    failed("Cannot start the confined session worker.".into())
}

/// When Linux refuses the user namespace of the jail, no worker of this session can
/// start. End the turn with the cause and the fix, so the model cannot hide it.
fn worker_start_failure(error: &io::Error) -> ToolResult {
    if error
        .get_ref()
        .is_some_and(|cause| cause.is::<interpreter::Unavailable>())
    {
        return ToolResult {
            fatal: true,
            ..failed(error.to_string())
        };
    }
    let namespaces = if cfg!(target_os = "linux") {
        vis_guest::jail::userns::probe()
    } else {
        vis_guest::jail::userns::Namespaces::Available
    };
    start_failure(error, &namespaces, &env::current_exe().unwrap_or_default())
}

fn start_failure(
    error: &io::Error,
    namespaces: &vis_guest::jail::userns::Namespaces,
    exe: &Path,
) -> ToolResult {
    match vis_guest::jail::userns::diagnose(namespaces, exe) {
        Some(found) => ToolResult {
            fatal: true,
            ..failed(format!(
                "Cannot start the confined session worker. {}\n{}",
                found.problem, found.fix
            ))
        },
        None => removed_program_folder(exe).map_or_else(
            || failed_start(error),
            |folder| ToolResult {
                fatal: true,
                ..failed(format!(
                    "Cannot start the confined session worker: the folder of the gateway \
                     program, {}, was removed. An install or update replaced it. Restart the \
                     gateway: vis-agent gateway stop, then start it again.",
                    folder.display()
                ))
            },
        ),
    }
}

/// Linux adds " (deleted)" to an unlinked file's name. Its parent stays the same.
fn removed_program_folder(exe: &Path) -> Option<&Path> {
    let folder = exe.parent()?;
    (!folder.as_os_str().is_empty() && matches!(folder.try_exists(), Ok(false))).then_some(folder)
}

impl LazyWorker {
    #[cfg(any(target_os = "macos", target_os = "linux", windows))]
    async fn settle_peer(
        &self,
        worker: &mut retained::Worker,
        result: &mut ToolResult,
        capture_cancel: Option<&tokio::sync::Notify>,
    ) -> bool {
        let fatal = result.fatal;
        let reusable = |worker: &retained::Worker| {
            self.lease.current() && !fatal && !worker.is_stopped() && worker.worker().is_active()
        };
        let reusable_before_capture = reusable(worker);
        let Some(peer) = worker.peer.as_mut() else {
            return false;
        };
        let saved = peer
            .settle(self, reusable_before_capture, capture_cancel)
            .await;
        let interrupted = peer.peer.interrupted();
        let retire = !reusable_before_capture || !reusable(worker);
        if let Err(error) = saved {
            glog!(session = self.facts.session.id; "Cannot save the session peer state: {error}");
            let warning = if retire {
                CHECKPOINT_RESTART_WARNING
            } else {
                CHECKPOINT_WARNING
            };
            checkpoint_failure(result, warning);
            self.warn_runtime("runtime-checkpoint", warning).await;
        } else if retire && interrupted {
            self.warn_runtime("runtime-interrupt", INTERRUPT_RESTART_WARNING)
                .await;
        }
        retire
    }

    #[cfg(any(target_os = "macos", target_os = "linux", windows))]
    async fn warn_runtime(&self, id: &str, warning: &str) {
        let Some(gw) = self.gateway.upgrade() else {
            return;
        };
        let sid = &self.facts.session.id;
        let fields = vis_events::Fields::from_iter([
            ("text".into(), json!(warning)),
            ("level".into(), json!("warn")),
            ("scope".into(), json!("session")),
            ("notice_id".into(), json!(id)),
        ]);
        if let Some(fields) = gw.events().hold_notice(sid, fields)
            && let Err(error) = gw
                .services()
                .events
                .publish_view(
                    Some(sid),
                    vis_events::Kind::Notification,
                    gw.ports().clock.wall_ms(),
                    fields,
                    false,
                )
                .await
        {
            glog!(session = sid; "Cannot publish the session runtime warning: {error:?}");
        }
    }

    fn state_format(&self) -> Option<StateFormat> {
        let descriptor = self.package.descriptor();
        let package::State::Stored {
            format_id,
            format_version,
            ..
        } = &descriptor.session.as_ref()?.state
        else {
            return None;
        };
        Some(StateFormat {
            runtime_id: descriptor.id.clone(),
            format_id: format_id.clone(),
            format_version: (*format_version).try_into().ok()?,
        })
    }

    async fn refresh_session_context(
        &self,
        worker: &retained::Worker,
        call: &Invocation,
    ) -> io::Result<()> {
        let Some(gw) = self.gateway.upgrade() else {
            return Ok(());
        };
        let sid = &self.facts.session.id;
        let mut data = self.session_context.borrow().clone();
        let Some(fields) = data["session"].as_object_mut() else {
            return Ok(());
        };
        if let Some(measured) = self
            .store
            .session_utilization(sid.clone())
            .await
            .map_err(|error| io::Error::other(format!("{error:?}")))?
        {
            fields.insert("utilization".into(), measured);
        }
        self.shell_context.sample(sid).await;
        fields.insert("shells".into(), self.shell_context.current(sid));
        if let Some(position) = self.position {
            fields.insert("turn".into(), json!(position));
            fields.insert(
                "scope".into(),
                json!({
                    "turn":position,"iter":call.iteration,"next_form":call.index.saturating_add(1),
                }),
            );
        }
        if let Some(facts) = gw
            .services()
            .store
            .session_scope(sid.clone())
            .await
            .map_err(|error| io::Error::other(format!("{error:?}")))?
            && let Some(goal) = facts.session.goal
        {
            crate::turns::goals::context_fields(fields, &goal);
        }
        let child = self.store.agent_get(sid.clone()).await.ok().flatten();
        let mut agent = json!({
            "role": if child.is_some() { "subagent" } else { "leader" },
            "session_id":sid, "leader_id":sid, "interactive":self.facts.session.channel != "cli",
        });
        if let Some(child) = child {
            for key in [
                "parent_id",
                "leader_id",
                "team_id",
                "iteration_budget",
                "iterations_used",
                "status",
                "allowed_models",
                "files",
            ] {
                if let Some(value) = child.get(key)
                    && let Some(agent) = agent.as_object_mut()
                {
                    agent.insert(key.into(), value.clone());
                }
            }
            if let (Some(limit), Some(used)) = (
                child["iteration_budget"].as_i64(),
                child["iterations_used"].as_i64(),
            ) && let Some(notice) = vis_core::agents::budget_notice(limit, used)
            {
                agent["budget_notice"] = notice.into();
            }
        }
        fields.insert("agent".into(), agent);
        if let Ok(group) = vis_core::council::group(&gw, sid, None).await {
            let mut pending = self
                .store
                .guest_council_replies(sid.clone(), self.activation.clone(), group.clone())
                .await
                .map_err(|error| io::Error::other(format!("{error:?}")))?;
            for reply in &mut pending {
                reply["due_iteration"] = call.iteration.saturating_add(1).into();
            }
            fields.insert(
                "council".into(),
                json!({"default_group_id":group,"pending_replies":pending}),
            );
        }
        // The worker's admitted session root, not a path it cannot read.
        let root = fields
            .get("access")
            .and_then(|access| access.pointer("/filesystem_roots/0/path"))
            .and_then(Value::as_str)
            .map(PathBuf::from);
        let mut environment =
            session_facts::environment(root, ToolClock(Instant::now()).wall_ms()).await;
        if let Some(facts) = environment.as_object_mut() {
            facts.insert(
                "extensions".into(),
                extension_scope::context_digest(self.catalog.as_deref()),
            );
        }
        let mut public = Object::from_iter([("session_env".into(), environment.clone())]);
        fields.insert("env".into(), environment);
        if let Some(is_jailed) = fields
            .get("access")
            .and_then(|access| access["is_jailed"].as_bool())
        {
            public.insert(
                "session_access".into(),
                json!({"is_jailed":is_jailed,"changes_require":"reload"}),
            );
        }
        public.insert(
            "session_council".into(),
            fields.get("council").cloned().unwrap_or(Value::Null),
        );
        worker.configure_context(data).await?;
        if self.live_turn
            && let Err(error) = self
                .store
                .merge_turn_context(call.run.clone(), public)
                .await
        {
            glog!(session = call.run.session_id; "Cannot save the session context: {error:?}");
        }
        Ok(())
    }

    async fn refresh_prompt(&self, worker: &Session) {
        if !worker
            .package_capabilities()
            .is_some_and(|caps| caps.supports(runtime::PROMPT_SECTIONS))
        {
            return;
        }
        let facts = self.bound_tools.borrow().clone();
        let result = worker
            .worker()
            .request(Operation::PromptSections { facts })
            .await;
        let body = result.ok().and_then(prompt_capabilities);
        self.live.replace(body);
    }

    async fn files(&self) -> Result<Value, ApiError> {
        let Some(gw) = self.gateway.upgrade() else {
            return Ok(Value::Null);
        };
        Ok(gw
            .services()
            .store
            .agent_get(self.facts.session.id.clone())
            .await?
            .map_or(Value::Null, |mut row| row["files"].take()))
    }

    async fn bindings(&self) -> super::callbacks::Bindings {
        let mut bindings = super::callbacks::Bindings::default();
        if let Some(gw) = self.gateway.upgrade() {
            let sid = &self.facts.session.id;
            let owners = super::mcp::owners(&self.facts);
            let configured = gw
                .services()
                .mcp
                .effective(&owners)
                .await
                .is_ok_and(|rows| !rows.is_empty());
            bindings = super::callbacks::Bindings::from_client(&gw, sid);
            bindings.council = vis_core::council::enabled(&gw).await.unwrap_or(false);
            bindings.subagents = vis_core::agents::enabled(&gw, &self.facts).await.is_ok();
            bindings.history = vis_core::agent_can_read_history(&gw, sid)
                .await
                .unwrap_or(false);
            bindings.manual_history = (!self.live_turn).then(|| self.attachment_owner.clone());
            bindings.goal = true;
            bindings.task_door = bindings.subagents;
            if bindings.task_door && self.live_turn {
                bindings.ticker = Some(super::callbacks::TaskTicker::new(
                    self.attachment_owner.clone(),
                    self.package.descriptor().language.clone(),
                ));
            }
            bindings.fold = Some(super::callbacks::FoldBinding {
                store: self.store.clone(),
                active: self.attachment_owner.clone(),
                ledger: Rc::clone(&self.folds),
                count: Rc::clone(&self.fold_count),
            });
            bindings.mcp = configured.then_some(owners);
            bindings.mcp_sampling.clone_from(&self.sampling);
        }
        bindings.installed = Some(self.extensions.clone());
        bindings
    }

    fn callbacks(
        &self,
        bindings: super::callbacks::Bindings,
    ) -> Arc<dyn vis_guest::native::HostCalls> {
        super::callbacks::start(
            self.gateway.clone(),
            self.facts.session.id.clone(),
            self.activation.clone(),
            bindings,
        )
    }

    async fn start(
        &self,
        files: &Value,
        migration: Option<&migration::Pin>,
    ) -> io::Result<retained::Worker> {
        let _lock = if let Some(pin) = migration {
            let id = &self.facts.session.id;
            let lock = checkpoint::lock(&self.home, id).await?;
            let observed = self
                .store
                .session_get(id.clone())
                .await
                .map_err(|_| io::Error::other("Cannot read the session package pin."))?
                .and_then(|row| row.session.runtime_artifact_digest);
            if !matches!(observed.as_ref(), Some(value) if value == &pin.old || value == &pin.new) {
                return Err(io::Error::other(
                    "The session package pin changed before migration.",
                ));
            }
            Some(lock)
        } else {
            None
        };

        let mut paths = self.configuration.paths.clone();
        paths.root = self.facts.root.clone();
        let config = Config::read(
            self.configuration.files.clone(),
            paths,
            ConfigSources::default(),
        )
        .await
        .map_err(io::Error::other)?;
        let global = config.global_raw();
        let raw = config.raw();
        let package = interpreter::bind_scope(self.package.clone(), &self.home).await?;
        let interpreter = package.interpreter_executable().map(Path::to_owned);
        let mut limits = Object::new();
        worker_settings(&raw, &self.facts.session.runtime_id, &mut limits);
        let resources = self.resources.clone();
        let home = self.home.clone();
        let root_dir = self.facts.root.as_ref().map(PathBuf::from);
        let sid = self.facts.session.id.clone();
        let files = files.clone();
        let pinned = self.facts.session.runtime_artifact_digest.as_deref();
        let wire = {
            let package = self.package.clone();
            let store = self.home.join("runtimes");
            let pin = pinned.map(str::to_owned);
            let migrate = migration.is_some();
            crate::host::spawn_blocking(move || {
                session_peer::reviewed_wire(&package, &store, pin.as_deref(), migrate)
            })
            .await
            .map_err(io::Error::other)??
        };
        let mut bindings = self.bindings().await;
        let declarations = bindings.declarations();
        let shell_on = shell_on(&self.gateway, &sid).await;
        let pin = pinned.filter(|_| files.is_null() && self.state_format().is_some());
        let prior = self.prior.take();
        if let Some(mut entry) = prior
            && let Some(pin) = pin
            && entry.live()
            // The worker reads attachments through the owner it started with.
            && entry.owner.same(&self.attachment_owner)
            && let Some(saved) = entry.worker.continuity.as_mut()
        {
            let key = &saved.key;
            if key.pin == pin
                && key.runtime_id == self.facts.session.runtime_id
                && key.interpreter == interpreter
                && key.tool == self.tool_name
                && key.declarations == declarations
                && key.shell_on == shell_on
                && key.session_root.as_deref() == self.facts.root.as_deref()
            {
                let root = root_dir.clone();
                let saved_root = key.root.clone();
                let state = home.clone();
                let global = global.clone();
                let raw = raw.clone();
                let admitted = crate::host::spawn_blocking(move || {
                    let (state, home) = host_roots(&state)?;
                    let root = root.map_or(Ok(saved_root), canonicalize)?;
                    let policy = filesystem_policy(&state, &home, &root, &global, &raw)?;
                    let inode = retained::inode(&root)?;
                    Ok::<_, io::Error>((home, root, policy, inode))
                })
                .await
                .map_err(io::Error::other)?;
                if let Ok((home, root, policy, inode)) = admitted
                    && key.root_inode == Some(inode)
                    && key.permits(&home, &root, &policy)
                    && self.lease.current()
                {
                    bindings.handles = saved.handles.clone();
                    let root_dir = self.facts.root.as_ref().map(|_| root.as_path());
                    bindings.mcp_roots = super::mcp::session_roots(root_dir, &policy);
                    self.session_context.replace(saved.context.clone());
                    self.bound_tools.replace(saved.bound_tools.clone());
                    self.live.replace(saved.capabilities.take());
                    #[cfg(any(target_os = "macos", target_os = "linux", windows))]
                    if let Some(peer) = &entry.worker.peer {
                        peer.peer.bind(self, bindings, shell_on)?;
                        return Ok(entry.worker);
                    }
                    saved.relay.replace(Some(self.callbacks(bindings)));
                    return Ok(entry.worker);
                }
            }
        }
        let runtime_id = self.facts.session.runtime_id.clone();
        let (jail, scope, authority, scratch, named_roots) =
            crate::host::spawn_blocking(move || {
                let (jail, scope, mut authority, scratch) =
                    prepare(&home, root_dir, sid, &resources, &global, &raw)?;
                super::files::search_settings(&home, &scope.root, &raw);
                vis_tools::native::index::prewarm(scope.root.clone());
                if !files.is_null() {
                    let grants = super::files::grants(&files, &scope.root, &scope.home)?;
                    authority.policy = authority.policy.restrict(grants, &scope.root);
                }
                let named_roots = (
                    named_roots(&raw, &scope, &authority.policy, &runtime_id)?,
                    policy_settings::builtin_roots(&authority.policy, &scope.home),
                );
                Ok::<_, io::Error>((jail, scope, authority, scratch, named_roots))
            })
            .await
            .map_err(io::Error::other)??;
        let authority = Arc::new(authority);
        let launcher = Arc::new(launcher(
            jail.clone(),
            scope.clone(),
            authority.clone(),
            scratch.clone(),
            package.boot_paths(),
        ));
        let namespace = scope.namespace.clone();
        let descriptor = package.descriptor().clone();
        let (cwd, run, user) = (scope.root.clone(), scratch.clone(), scope.home.clone());
        let logs = worker_log_dir(&self.home);
        #[cfg(any(target_os = "macos", target_os = "linux", windows))]
        let peer_factory = (wire == session_peer::Wire::Peer)
            .then(|| session_peer::live::factory(package.clone(), launcher.clone(), scope.clone()));
        let worker_factory: RuntimeFactory = Box::new(move |host| {
            let runtime =
                PackageRuntime::new(package, cwd, run, launcher, host, namespace).with_home(user);
            Box::new(match logs {
                Some(logs) => runtime.with_logs(logs),
                None => runtime,
            })
        });
        let root_dir = scope.root.clone();
        let policy = authority.policy();
        let admitted = |access| {
            policy
                .file_refusal(
                    vis_policy::Scope {
                        root: &root_dir,
                        scratch: Some(&scratch),
                    },
                    &root_dir,
                    access,
                    false,
                )
                .is_none()
        };
        let (can_read, can_write) = (admitted(Access::Read), admitted(Access::Write));
        let authority_enabled = policy.enabled;
        bindings.mcp_roots = super::mcp::session_roots(
            self.facts.root.as_ref().map(|_| root_dir.as_path()),
            &policy,
        );
        let mut continuity = pin.map(|pin| retained::Continuity {
            key: retained::Key {
                home: scope.home.clone(),
                root: root_dir.clone(),
                session_root: self.facts.root.clone(),
                root_inode: retained::inode(&root_dir).ok(),
                policy: policy.clone(),
                pin: pin.into(),
                runtime_id: self.facts.session.runtime_id.clone(),
                interpreter,
                tool: self.tool_name.clone(),
                declarations: declarations.clone(),
                shell_on,
            },
            relay: Arc::default(),
            handles: bindings.handles.clone(),
            context: Value::Null,
            bound_tools: Object::new(),
            capabilities: None,
        });
        let mut write = policy.read_write;
        #[cfg(unix)]
        let proxy = egress::start(authority.clone(), self.home.clone()).await?;
        #[cfg(unix)]
        let launcher: Box<dyn vis_tools::native::Launcher + Send> =
            Box::new(vis_tools::native::PolicyShell {
                jailed: vis_tools::native::JailedShell {
                    jail,
                    scope: scope.clone(),
                    authority: authority.clone(),
                    temp: scratch.clone(),
                    environment: Box::new(
                        ShellEnv::new(scope.home.clone()).with_proxy(proxy.clone()),
                    ),
                    unix_connect: vec![],
                    egress: egress::egress(&proxy),
                },
                host: vis_tools::native::HostShell {
                    scope: scope.clone(),
                    authority: authority.clone(),
                    environment: Box::new(UserEnv),
                },
            });
        #[cfg(unix)]
        let shell = Some((launcher, scratch));
        #[cfg(windows)]
        let shell = Some((
            Box::new(vis_tools::native::PolicyShell {
                jailed: vis_tools::native::JailedShell {
                    resources: jail,
                    scope: scope.clone(),
                    authority: authority.clone(),
                    environment: Box::new(ShellEnv::new(scope.home.clone())),
                },
                host: vis_tools::native::HostShell {
                    scope: scope.clone(),
                    authority: authority.clone(),
                    environment: Box::new(UserEnv),
                },
            }) as Box<dyn vis_tools::native::Launcher + Send>,
            scratch,
        ));
        #[cfg(not(any(unix, windows)))]
        let shell = None;
        // The `bash` setting off binds no shell verb and lets no process start.
        let shell = shell.filter(|_| shell_on);
        let has_shell = shell.is_some();
        let mut bindings = Some(bindings);
        #[expect(
            clippy::excessive_nesting,
            reason = "retained worker callbacks must replace the existing relay before publication"
        )]
        let callbacks = if wire == session_peer::Wire::Worker {
            bindings.take().map(|bindings| {
                let bridge = self.callbacks(bindings);
                if let Some(saved) = &continuity {
                    saved.relay.replace(Some(bridge));
                    saved.relay.clone()
                } else {
                    bridge
                }
            })
        } else {
            None
        };
        #[cfg(any(target_os = "macos", target_os = "linux", windows))]
        let (factory, started) = match peer_factory {
            Some((factory, started)) => (factory, Some(started)),
            None => (worker_factory, None),
        };
        #[cfg(not(any(target_os = "macos", target_os = "linux", windows)))]
        let factory = worker_factory;
        let ports = ToolPorts {
            authority,
            random: Box::new(NativeRandom),
            clock: Box::new(ToolClock(Instant::now())),
            shell,
            bridge: Some(vis_tools::native::bridge::directory(&self.home)),
            shell_logs: Some(sdk_shell::log_files(self.home.clone())),
            task_number: Some(self.store.shell_task_number()),
            shell_context: Some(self.shell_context.clone()),
            attachments: Some(Box::new(GuestFiles {
                store: self.store.clone(),
                active: self.attachment_owner.clone(),
            })),
            other_callbacks: callbacks,
            skills: Some(self.skills.clone()),
        };
        let mut session = Session::start(
            scope,
            ports,
            factory,
            descriptor.clone(),
            self.tool_name.clone(),
            Object::from_iter([("timeout_ms".into(), 300_000.into())]),
            |_, _| {},
        )
        .await
        .map_err(|fault| start_fault("Start worker", fault))?;
        if can_write && !write.contains(&root_dir) {
            write.push(root_dir.clone());
        }
        extend_temp_roots(&mut write, env::var_os("TMPDIR"));
        let mut read: Vec<PathBuf> = can_read.then(|| root_dir.clone()).into_iter().collect();
        if can_read {
            read.extend(policy.read_only.iter().cloned());
        }
        limits.insert("filesystem".into(), json!({"read":read, "write":write}));
        let cap = if wire == session_peer::Wire::Worker {
            Some(
                session
                    .worker()
                    .hello(runtime::Hello {
                        role: Role::Session,
                        protocol_version: runtime::PROTOCOL_VERSION,
                        limits,
                    })
                    .await
                    .map_err(|fault| start_fault("Worker hello", fault))?,
            )
        } else {
            None
        };
        if cap
            .as_ref()
            .is_none_or(|cap| cap.supports(runtime::SESSION_CONTEXT))
        {
            let filesystem_roots = if can_read {
                let mut rows = vec![
                    json!({"name":"project_root_path","path":root_dir,"mode":if can_write { "read-write" } else { "read-only" }}),
                ];
                rows.extend(named_roots.0);
                rows
            } else {
                vec![]
            };
            let sid = &self.facts.session.id;
            let id = &self.facts.session.runtime_id;
            self.session_context.replace(
                json!({"session":{"id":sid,"runtime_id":id,"root":root_dir,
                    "vc":{"kind":root_dir.to_str().map_or("none", crate::host::vc::vcs_kind)},
                    "access":{"is_jailed":authority_enabled,"builtin_roots":named_roots.1,
                        "filesystem_roots":filesystem_roots}},
                    "filesystem_roots":filesystem_roots}),
            );
        }
        #[cfg(any(target_os = "macos", target_os = "linux", windows))]
        if let Some(started) = started {
            let peer = started
                .take()
                .ok_or_else(|| io::Error::other("Session peer did not start."))?;
            let bindings = bindings
                .take()
                .ok_or_else(|| io::Error::other("Missing session peer bindings."))?;
            peer.bind(self, bindings, has_shell)?;
            let context = self.session_context.borrow().clone();
            peer.configure(context).await?;
            let live = session_peer::live::Live::start(peer, self).await?;
            self.save_context(&mut continuity);
            return Ok(retained::Worker {
                session,
                continuity,
                saved: false,
                peer: Some(live),
            });
        }
        let cap = cap.ok_or_else(|| io::Error::other("Missing worker capabilities."))?;
        let add = if cap.supports(runtime::SESSION_SERVICES) {
            bindings::with_session_services(declarations, has_shell)
        } else {
            declarations
        };
        if cap.supports(runtime::PROMPT_SECTIONS) {
            let mut ids: Vec<_> = add.iter().map(|binding| binding.tool.as_str()).collect();
            ids.sort_unstable();
            ids.dedup();
            self.bound_tools.replace(if ids.len() <= 1024 {
                Object::from_iter([("bound_tools".into(), json!(ids))])
            } else {
                Object::new()
            });
        }
        if !add.is_empty() {
            session
                .worker()
                .request(Operation::BindTools {
                    add,
                    remove: vec![],
                })
                .await
                .map_err(|fault| start_fault("Bind worker tools", fault))?;
        }
        if let Some(format) = self.state_format() {
            checkpoint::restore(
                &self.home,
                &self.facts.session.id,
                &format,
                &cap,
                session.worker(),
            )
            .await?;
        }
        session.use_package(cap);
        if let Some(pin) = migration
            && !self
                .store
                .compare_runtime_pin(
                    self.facts.session.id.clone(),
                    pin.old.clone(),
                    pin.new.clone(),
                )
                .await
                .map_err(|_| io::Error::other("Cannot save the migrated package pin."))?
        {
            return Err(io::Error::other(
                "The session package pin changed during migration.",
            ));
        }
        self.save_context(&mut continuity);
        Ok(retained::Worker {
            session,
            continuity,
            saved: false,
            #[cfg(any(target_os = "macos", target_os = "linux", windows))]
            peer: None,
        })
    }

    fn save_context(&self, continuity: &mut Option<retained::Continuity>) {
        if let Some(saved) = continuity {
            saved.context.clone_from(&self.session_context.borrow());
            saved.bound_tools.clone_from(&self.bound_tools.borrow());
        }
    }
}

/// Check the pinned package before a worker starts. A migration pins the new bytes.
/// Otherwise the verified cache gives the digest while the file stamps are the same.
/// A changed size, time or inode reads the whole package again.
fn admit_pin(package: &Package, store: &Path, pin: &str, migrate: bool) -> io::Result<()> {
    let (_, expected) = pin
        .rsplit_once('/')
        .ok_or_else(|| io::Error::other("Invalid package pin."))?;
    if migrate {
        package.pin(store, expected)
    } else {
        package.verify_admission(store, expected)
    }
}

type Prepared = (Jail, Scope, WorkerAuthority, PathBuf);

pub(super) fn prepare(
    state: &Path,
    root_dir: Option<PathBuf>,
    sid: String,
    resources: &Path,
    global: &Value,
    raw: &Value,
) -> io::Result<Prepared> {
    let (state, home) = host_roots(state)?;
    let (namespace, scratch) = turn_scratch()?;
    let cleanup = ScratchDir(scratch.clone());
    let root_dir = root_dir.map_or_else(|| Ok(scratch.clone()), canonicalize)?;
    let policy = filesystem_policy(&state, &home, &root_dir, global, raw)?;
    let scope = Scope {
        session: sid,
        namespace,
        root: root_dir,
        scratch: Some(scratch.clone()),
        home,
    };
    #[cfg(unix)]
    let jail = Jail::load(resources, &scratch)?;
    #[cfg(windows)]
    let jail = resources.to_path_buf();
    Ok((
        jail,
        scope,
        WorkerAuthority {
            _scratch: Some(cleanup),
            ..WorkerAuthority::new(policy, None)
        },
        scratch,
    ))
}

fn turn_scratch() -> io::Result<(Namespace, PathBuf)> {
    let (id, scratch) = scratch::create("vis-turn-")?;
    Ok((Namespace(id), scratch))
}

/// The `Path` bindings of the declared roots that the worker policy grants.
/// A root with search off has a name only from its `root_alias`.
fn named_roots(
    raw: &Value,
    scope: &Scope,
    policy: &Policy,
    runtime: &str,
) -> io::Result<Vec<Value>> {
    let mut names = vec!["project_root_path".to_owned()];
    let mut rows = Vec::new();
    // With the jail off, each declared root applies, not only the allowed roots.
    for declared in policy_settings::declared_roots(raw, &scope.root, &scope.home, policy.enabled)?
    {
        let mode = if policy.read_write.contains(&declared.path) {
            "read-write"
        } else if policy.read_only.contains(&declared.path) {
            "read-only"
        } else {
            continue;
        };
        let Some(name) = policy_settings::root_name(&declared, runtime) else {
            continue;
        };
        if names.contains(&name) {
            continue;
        }
        names.push(name.clone());
        let mut row = Object::from_iter([
            ("name".into(), name.into()),
            ("path".into(), json!(declared.path)),
            ("mode".into(), mode.into()),
        ]);
        if let Some(description) = declared.description {
            row.insert("description".into(), description.into());
        }
        rows.push(Value::Object(row));
    }
    Ok(rows)
}

pub(super) fn host_roots(state: &Path) -> io::Result<(PathBuf, PathBuf)> {
    let state = canonicalize(state)?;
    let home = canonicalize(
        env::var_os("HOME")
            .map(PathBuf::from)
            .unwrap_or_else(|| state.clone()),
    )?;
    Ok((state, home))
}

/// Whether a new session must start its extension workers to find its default model.
/// Each worker start costs about one second. A built-in default provider never comes
/// from an extension, so the session keeps the router default without them.
fn default_needs_extensions(default_provider: Option<&str>) -> bool {
    default_provider.is_none_or(|id| vis_providers::presets::preset(id).is_none())
}

pub(super) fn filesystem_policy(
    state: &Path,
    home: &Path,
    root_dir: &Path,
    global: &Value,
    raw: &Value,
) -> io::Result<Policy> {
    if !root_dir.is_dir()
        || root_dir.starts_with(state)
        || state.starts_with(root_dir)
        || home.starts_with(root_dir)
    {
        return Err(io::Error::new(
            io::ErrorKind::PermissionDenied,
            "The session root must not contain the user home or overlap gateway state.",
        ));
    }
    // The jail is off unless a configuration sets `jail.enabled` to true.
    let global = policy_settings::policy(global, root_dir, home, state)?;
    let mut policy = policy_settings::policy(raw, root_dir, home, state)?;
    global
        .require_bounded(&policy, root_dir)
        .map_err(io::Error::other)?;
    for paths in [&mut policy.read_write, &mut policy.read_only] {
        paths.retain(|p| !p.starts_with(state) && !state.starts_with(p));
    }
    policy
        .deny_write
        .push(Rule::literal(state.to_owned()).map_err(io::Error::other)?);
    Ok(policy)
}

/// A scoped `fs/access` runner for a worker or session file grant. Calls can
/// run off the gateway thread. A refusal cannot expand the native policy.
pub(crate) trait FileGate: Send + Sync {
    fn check(&self, access: Access, path: &Path) -> Result<(), String>;
}

pub(crate) struct WorkerAuthority {
    policy: Policy,
    gate: Option<Arc<dyn FileGate>>,
    // The launcher and the tool dispatcher both hold this authority.
    _scratch: Option<ScratchDir>,
}

struct ScratchDir(PathBuf);

impl Drop for ScratchDir {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

impl WorkerAuthority {
    pub(crate) fn new(policy: Policy, gate: Option<Arc<dyn FileGate>>) -> Self {
        Self {
            policy,
            gate,
            _scratch: None,
        }
    }
}

impl Authority for WorkerAuthority {
    fn policy(&self) -> Policy {
        self.policy.clone()
    }
    fn held(&self, _: &Path, _: Option<Identity>) -> bool {
        false
    }
    fn gate(&self, access: Access, path: &Path) -> Result<(), String> {
        self.gate
            .as_ref()
            .map_or(Ok(()), |gate| gate.check(access, path))
    }
}

#[cfg(target_os = "macos")]
fn launcher(
    jail: Jail,
    scope: Scope,
    authority: Arc<dyn Authority + Send + Sync>,
    scratch: PathBuf,
    boot: Vec<PathBuf>,
) -> Launcher {
    if !authority.policy().enabled {
        return Launcher::unconfined(jail, scope.home, scratch);
    }
    vis_tools::native::worker_launcher(jail, scope, authority, scratch, boot, None)
}

#[cfg(windows)]
fn launcher(
    jail: Jail,
    scope: Scope,
    authority: Arc<dyn Authority + Send + Sync>,
    _scratch: PathBuf,
    boot: Vec<PathBuf>,
) -> vis_tools::native::WorkerLauncher {
    vis_tools::native::worker_launcher(jail, scope, authority, boot)
}

#[cfg(target_os = "linux")]
fn launcher(
    jail: Jail,
    scope: Scope,
    authority: Arc<dyn Authority + Send + Sync>,
    scratch: PathBuf,
    boot: Vec<PathBuf>,
) -> Launcher {
    let home = scope.home.clone();
    if !authority.policy().enabled {
        return Launcher::unconfined(jail, home, scratch);
    }
    Launcher::new(
        jail,
        move |purpose: &LaunchPurpose| {
            let mut profile = authority
                .policy()
                .profile(
                    std::slice::from_ref(&scope.root),
                    scope.scratch.as_deref(),
                    Egress::Off,
                )
                .ok_or_else(|| {
                    io::Error::new(
                        io::ErrorKind::PermissionDenied,
                        "The worker jail is not enabled.",
                    )
                })?;
            if let LaunchPurpose::Worker {
                control_socket,
                run_dir,
            } = purpose
            {
                let paths = WorkerPaths {
                    run_directory: run_dir.clone(),
                    control_socket: control_socket.clone(),
                    boot_read_paths: boot.clone(),
                };
                profile = profile
                    .for_worker(&paths, &paths, None)
                    .map_err(io::Error::other)?;
            } else {
                profile.read_only.extend(boot.iter().cloned());
            }
            Ok(profile)
        },
        home,
        scratch,
    )
}

struct ToolClock(Instant);
impl Clock for ToolClock {
    fn wall_ms(&self) -> u64 {
        crate::server::wall_ms()
    }
    fn monotonic_ms(&self) -> u64 {
        self.0.elapsed().as_millis().try_into().unwrap_or(u64::MAX)
    }
    fn sleep(&self, ms: u64) -> LocalFuture<'_, ()> {
        Box::pin(tokio::time::sleep(Duration::from_millis(ms)))
    }
}

/// An unconfined shell gets the environment of the user, as in a terminal.
struct UserEnv;
impl vis_tools::native::Environment for UserEnv {
    fn base(
        &self,
        _: &vis_tools::Caller,
        _: &Path,
    ) -> Result<BTreeMap<String, String>, vis_tools::Error> {
        Ok(env::vars()
            .filter(|(key, _)| !key.starts_with("VIS_"))
            .collect())
    }
    fn source(
        &self,
        _: &vis_tools::Caller,
        _: &Path,
        _: &str,
        _: &str,
        _: &serde_json::Map<String, Value>,
    ) -> Option<String> {
        None
    }
}

/// The jailed Bash `PATH`: the user Rust tools first, then the gateway `PATH`
/// (the login shell `PATH`, see `login_env`) and the package managers, then the
/// system folders. The jail still decides what can run.
#[cfg(not(windows))]
fn jailed_path(home: &Path) -> String {
    let system = ["/usr/bin", "/bin"].map(PathBuf::from);
    let inherited: Vec<PathBuf> = env::var_os("PATH")
        .map(|path| env::split_paths(&path).collect())
        .unwrap_or_default();
    let mut dirs: Vec<PathBuf> = Vec::new();
    for dir in [home.join(".cargo/bin")]
        .into_iter()
        .chain(inherited)
        .chain(["/opt/homebrew/bin", "/usr/local/bin"].map(PathBuf::from))
        .filter(|dir| dir.is_absolute() && dir.is_dir() && !system.contains(dir))
        .chain(system.clone())
    {
        if !dirs.contains(&dir) {
            dirs.push(dir);
        }
    }
    dirs.iter()
        .map(|dir| dir.to_string_lossy().into_owned())
        .collect::<Vec<_>>()
        .join(":")
}

/// The base environment of a jailed shell. With a session proxy, it also
/// names the proxy, and it keeps the proxy open while the shell lives.
struct ShellEnv {
    home: PathBuf,
    #[cfg(not(windows))]
    proxy: Vec<(String, String)>,
    _keep: Option<Arc<dyn std::any::Any + Send + Sync>>,
}

impl ShellEnv {
    fn new(home: PathBuf) -> Self {
        Self {
            home,
            #[cfg(not(windows))]
            proxy: Vec::new(),
            _keep: None,
        }
    }

    #[cfg(unix)]
    fn with_proxy(mut self, proxy: Arc<crate::host::extensions::Proxy>) -> Self {
        self.proxy = egress::variables(&proxy).collect();
        self._keep = Some(proxy);
        self
    }
}

impl vis_tools::native::Environment for ShellEnv {
    fn base(
        &self,
        _: &vis_tools::Caller,
        _: &Path,
    ) -> Result<std::collections::BTreeMap<String, String>, vis_tools::Error> {
        #[cfg(windows)]
        {
            let home = self.home.to_string_lossy().into_owned();
            let system = std::env::var("SystemRoot").unwrap_or_else(|_| r"C:\Windows".into());
            let programs =
                std::env::var("ProgramFiles").unwrap_or_else(|_| r"C:\Program Files".into());
            let path = format!(
                r"{programs}\PowerShell\7;{system}\System32;{system};{system}\System32\WindowsPowerShell\v1.0"
            );
            Ok([
                ("HOME", home.clone()),
                ("USERPROFILE", home),
                ("PATH", path),
                ("PATHEXT", ".COM;.EXE;.BAT;.CMD;.PS1".into()),
                ("SystemRoot", system.clone()),
                ("windir", system.clone()),
                ("ComSpec", format!(r"{system}\System32\cmd.exe")),
                ("ProgramFiles", programs),
            ]
            .map(|(key, value)| (key.into(), value))
            .into())
        }
        #[cfg(not(windows))]
        {
            // The gateway variables that a jailed command may read: no secret,
            // proxy, loader or Vis name (`requestable_cli_env`), so `JAVA_HOME`
            // and the locale reach Bash as in a terminal.
            let mut env: BTreeMap<String, String> = env::vars()
                .filter(|(key, _)| vis_guest::native::requestable_cli_env(key))
                .collect();
            env.insert("HOME".into(), self.home.to_string_lossy().into_owned());
            env.insert("PATH".into(), jailed_path(&self.home));
            env.extend(self.proxy.iter().cloned());
            if let Ok(developer) = env::var("DEVELOPER_DIR") {
                env.insert("DEVELOPER_DIR".into(), developer);
            }
            Ok(env)
        }
    }
    fn source(
        &self,
        _: &vis_tools::Caller,
        _: &Path,
        _: &str,
        _: &str,
        _: &serde_json::Map<String, Value>,
    ) -> Option<String> {
        None
    }
}

#[cfg(test)]
mod file_gate_tests {
    use super::*;

    #[test]
    #[cfg(not(windows))]
    fn the_jailed_path_puts_the_cargo_tools_first() {
        let home = std::env::temp_dir().join(format!("vis-jail-path-{}", std::process::id()));
        fs::create_dir_all(home.join(".cargo/bin")).unwrap();
        let path = jailed_path(&home);
        let bare = jailed_path(&home.join("none"));
        let _ = fs::remove_dir_all(&home);
        assert!(path.starts_with(&format!("{}:", home.join(".cargo/bin").display())));
        assert!(path.ends_with(":/usr/bin:/bin"));
        assert!(!bare.contains(&home.join("none/.cargo").display().to_string()));
        // The gateway PATH (the login shell PATH) reaches the jail.
        let inherited = env::var_os("PATH")
            .map(|path| env::split_paths(&path).collect::<Vec<_>>())
            .unwrap_or_default();
        for dir in inherited
            .iter()
            .filter(|dir| dir.is_absolute() && dir.is_dir())
        {
            assert!(
                bare.split(':').any(|part| Path::new(part) == dir),
                "{dir:?} in {bare}"
            );
        }
    }

    #[test]
    fn the_jail_is_off_unless_a_config_turns_it_on() {
        let dir = std::env::temp_dir().join(format!("vis-jail-default-{}", std::process::id()));
        let (state, home, work) = (dir.join("state"), dir.join("home"), dir.join("work"));
        for path in [&state, &home, &work] {
            fs::create_dir_all(path).unwrap();
        }
        let on = json!({"jail":{"enabled":true}});
        let policy = |global: &Value, raw: &Value| {
            filesystem_policy(&state, &home, &work, global, raw)
                .unwrap()
                .enabled
        };
        let enabled = [
            policy(&json!({}), &json!({})),
            policy(&json!({}), &json!({"jail":{"enabled":false}})),
            policy(&on, &on),
            policy(&json!({}), &on),
        ];
        let _ = fs::remove_dir_all(&dir);
        assert_eq!(enabled, [false, false, true, true]);
    }

    #[test]
    fn machine_settings_stay_outside_session_file_grants() {
        let dir = std::env::temp_dir().join(format!("vis-state-file-{}", std::process::id()));
        let (state, home, work) = (dir.join("state"), dir.join("home"), dir.join("work"));
        for path in [&state, &home, &work] {
            fs::create_dir_all(path).unwrap();
        }
        fs::write(state.join("state.yml"), "toggles: {}\n").unwrap();
        let policy = filesystem_policy(&state, &home, &work, &json!({}), &json!({})).unwrap();
        let _ = fs::remove_dir_all(&dir);
        assert!(!policy.read_only.iter().any(|p| p.starts_with(&state)));
        assert!(!policy.read_write.iter().any(|p| p.starts_with(&state)));
        assert!(!policy.read_only.contains(&state));
        assert!(
            policy
                .deny_write
                .iter()
                .any(|rule| rule.covers(&state.join("state.yml")))
        );
    }

    #[test]
    fn session_create_starts_extension_workers_only_for_an_extension_default() {
        // A worker cannot change a built-in default provider.
        for (provider, expected) in [
            (Some("anthropic-coding-plan"), false),
            (Some("openai-codex"), false),
            (None, true),
            (Some("restore-proof"), true),
        ] {
            assert_eq!(default_needs_extensions(provider), expected, "{provider:?}");
        }
    }

    #[test]
    fn prompt_sections_require_bounded_text_fields() {
        let text = "ą".repeat(32_768);
        assert_eq!(
            prompt_capabilities(json!({"core":"Fixed rules", "capabilities":text})),
            Some(text.clone())
        );
        for value in [
            json!({"core":text.clone() + "!", "capabilities":"Tools"}),
            json!({"core":"Fixed rules", "capabilities":text + "!"}),
            json!({"capabilities":"Missing rules"}),
            json!({"core":"Fixed rules", "capabilities":[]} ),
        ] {
            assert_eq!(prompt_capabilities(value), None);
        }
    }

    #[test]
    fn formatted_display_requires_changed_source() {
        let source = "x=1";
        assert_eq!(
            format_display_code(source, json!({"source":"x = 1"})).as_deref(),
            Some("x = 1")
        );
        for value in [
            json!({"source":source}),
            json!({"source":"  "}),
            json!({"source":0}),
            Value::Null,
        ] {
            assert_eq!(format_display_code(source, value), None);
        }
    }

    #[test]
    fn cold_text_replies_accept_the_same_values_as_serde() {
        for value in [
            json!({"core":"Rules", "capabilities":"Tools"}),
            json!({"capabilities":"Tools", "core":"Rules"}),
            json!(["Rules", "Tools"]),
            json!(["Rules"]),
            json!(["Rules", "Tools", "Extra"]),
            json!({"core":"Rules", "other":"Tools"}),
            json!({"core":"Rules", "capabilities":"Tools", "extra":"text"}),
            json!({"core":123, "capabilities":"Tools"}),
            json!("Rules"),
            Value::Null,
        ] {
            let derived = serde_json::from_value::<runtime::PromptSections>(value.clone())
                .ok()
                .map(|reply| reply.capabilities);
            assert_eq!(prompt_capabilities(value), derived);
        }
        for value in [
            json!({"source":"updated"}),
            json!(["updated"]),
            json!({"source":"original"}),
            json!({"source":" "}),
            json!({"source":null}),
            json!({"source":"updated", "extra":"text"}),
            json!({"other":"updated"}),
            json!([]),
            json!(["updated", "extra"]),
            Value::Null,
        ] {
            let derived = serde_json::from_value::<runtime::Source>(value.clone())
                .ok()
                .map(|reply| reply.source)
                .filter(|text| !text.trim().is_empty() && text != "original");
            assert_eq!(format_display_code("original", value), derived);
        }
    }

    struct Gate;
    impl FileGate for Gate {
        fn check(&self, access: Access, path: &Path) -> Result<(), String> {
            if access == Access::Write && path.ends_with("blocked") {
                Err("The installed gate refused this write.".into())
            } else {
                Ok(())
            }
        }
    }

    #[test]
    fn delegates_only_when_a_scoped_gate_is_installed() {
        let path = Path::new("/fixture/blocked");
        let authority = WorkerAuthority::new(Policy::default(), Some(Arc::new(Gate)));
        assert!(authority.gate(Access::Write, path).is_err());
        assert!(authority.gate(Access::Read, path).is_ok());
        assert!(
            WorkerAuthority::new(Policy::default(), None)
                .gate(Access::Write, path)
                .is_ok()
        );
    }
}

#[cfg(test)]
mod worker_settings_tests {
    use super::*;

    #[test]
    fn hello_limits_carry_only_the_boolean_settings_of_the_runtime() {
        let raw = json!({"runtime_settings":{
            "python":{"strict":true,"debug":false,"token":"secret","root_alias":"notes","depth":2},
            "other":{"strict":false}}});
        let mut limits = Object::from_iter([("timeout_ms".into(), 5.into())]);
        worker_settings(&raw, "python", &mut limits);
        assert_eq!(
            Value::Object(limits),
            json!({"timeout_ms":5,"settings":{"strict":true,"debug":false}})
        );
        let mut limits = Object::new();
        worker_settings(
            &json!({"runtime_settings":{"python":{"token":"x"}}}),
            "python",
            &mut limits,
        );
        worker_settings(&json!({}), "python", &mut limits);
        assert!(limits.is_empty());
    }

    #[cfg(unix)]
    #[test]
    fn sandbox_write_roots_keep_the_temporary_directories() {
        let tmp = canonicalize("/tmp").unwrap();
        let own = canonicalize(env::temp_dir()).unwrap();
        let mut write = vec![tmp.clone()];
        extend_temp_roots(&mut write, Some("/tmp".into()));
        assert_eq!(write.iter().filter(|p| **p == tmp).count(), 1);
        assert!(write.contains(&own));
        let mut write = Vec::new();
        extend_temp_roots(&mut write, Some("/vis-missing-tmpdir".into()));
        assert!(write.contains(&tmp));
        assert!(write.iter().all(|p| p.is_absolute() && p.exists()));
    }
}

#[cfg(test)]
mod repair_tests {
    use super::*;
    use vis_engine::driver::{Invocation, Run};
    use vis_guest::runtime::{
        Capabilities, Descriptor, Operation, Role, Runtime, RuntimeFuture, RuntimeWorker,
    };

    struct Worker;
    impl RuntimeWorker for Worker {
        fn abort(&self) {}
        fn request(&self, op: Operation) -> RuntimeFuture<'_, Value> {
            let reply = match op {
                Operation::CheckSource(_) => {
                    json!({"problems":[],"source":"print(sum([1,\n 1\n]))"})
                }
                Operation::Eval(_) => json!({"stdout":"2\n","settled":true}),
                other => panic!("Unexpected operation {other:?}"),
            };
            Box::pin(async move { Ok(reply) })
        }
    }
    struct Start;
    impl Runtime for Start {
        fn start(&self, _: Descriptor, _: Role) -> RuntimeFuture<'_, Box<dyn RuntimeWorker>> {
            Box::pin(async { Ok(Box::new(Worker) as Box<dyn RuntimeWorker>) })
        }
    }

    #[tokio::test]
    async fn a_repaired_block_tells_the_model_what_the_runtime_added() {
        let root = std::env::temp_dir();
        let descriptor: Descriptor = serde_json::from_value(json!({
            "descriptor_version":1,"id":"fixture","version":"0.1.0","display_name":"Fixture",
            "language":"fixture","protocol_version":runtime::PROTOCOL_VERSION,"roles":["session"]
        }))
        .unwrap();
        let mut session = Session::start(
            Scope {
                session: "session".into(),
                namespace: Namespace("worker".into()),
                root: root.clone(),
                scratch: None,
                home: root,
            },
            ToolPorts {
                authority: Arc::new(WorkerAuthority::new(Policy::default(), None)),
                random: Box::new(NativeRandom),
                clock: Box::new(ToolClock(Instant::now())),
                shell: None,
                bridge: None,
                shell_logs: None,
                task_number: None,
                shell_context: None,
                attachments: None,
                other_callbacks: None,
                skills: None,
            },
            Box::new(|_| Box::new(Start)),
            descriptor,
            "eval".into(),
            Object::new(),
            |_, _| {},
        )
        .await
        .unwrap();
        session.use_package(Capabilities {
            protocol_version: runtime::PROTOCOL_VERSION,
            capabilities: vec![runtime::CHECK_SOURCE.into()],
        });
        let result = session
            .run(Invocation {
                run: Run {
                    session_id: "session".into(),
                    turn_id: "turn".into(),
                    run_id: "run".into(),
                },
                iteration: 1,
                index: 0,
                call: vis_providers::canonical::ToolCall {
                    id: "call".into(),
                    name: "eval".into(),
                    input: json!({}),
                },
                source: "print(sum([1,\n 1".into(),
                provider: None,
            })
            .await;
        assert_eq!(result.error, None);
        assert_eq!(
            result.stdout.as_deref(),
            Some("Vis repaired this block before running it. It added `]))` at the end.\n2\n")
        );
        assert!(result.is_repaired, "{result:?}");
        assert_eq!(result.error, None);
    }
}

#[cfg(test)]
mod display_tests {
    use super::*;
    use vis_guest::runtime::{
        Capabilities, Descriptor, Operation, Role, Runtime, RuntimeFuture, RuntimeWorker,
    };

    struct Formatter;
    impl RuntimeWorker for Formatter {
        fn abort(&self) {}
        fn request(&self, op: Operation) -> RuntimeFuture<'_, Value> {
            let Operation::FormatSource { source } = op else {
                panic!("Use the formatter operation only.");
            };
            assert_eq!(source, "x=1");
            Box::pin(async { Ok(json!({"source":"x = 1"})) })
        }
    }
    struct Start;
    impl Runtime for Start {
        fn start(&self, _: Descriptor, _: Role) -> RuntimeFuture<'_, Box<dyn RuntimeWorker>> {
            Box::pin(async { Ok(Box::new(Formatter) as Box<dyn RuntimeWorker>) })
        }
    }

    async fn kept_worker() -> retained::Worker {
        let root = std::env::temp_dir();
        let descriptor: Descriptor = serde_json::from_value(json!({
            "descriptor_version":1,"id":"fixture","version":"0.1.0","display_name":"Fixture",
            "language":"fixture","protocol_version":runtime::PROTOCOL_VERSION,"roles":["session"]
        }))
        .unwrap();
        let mut session = Session::start(
            Scope {
                session: "session".into(),
                namespace: Namespace("worker".into()),
                root: root.clone(),
                scratch: None,
                home: root,
            },
            ToolPorts {
                authority: Arc::new(WorkerAuthority::new(Policy::default(), None)),
                random: Box::new(NativeRandom),
                clock: Box::new(ToolClock(Instant::now())),
                shell: None,
                bridge: None,
                shell_logs: None,
                task_number: None,
                shell_context: None,
                attachments: None,
                other_callbacks: None,
                skills: None,
            },
            Box::new(|_| Box::new(Start)),
            descriptor,
            "eval".into(),
            Object::new(),
            |_, _| {},
        )
        .await
        .unwrap();
        session.use_package(Capabilities {
            protocol_version: runtime::PROTOCOL_VERSION,
            capabilities: vec![runtime::FORMAT_SOURCE.into()],
        });
        retained::Worker {
            session,
            continuity: None,
            saved: true,
            #[cfg(any(target_os = "macos", target_os = "linux", windows))]
            peer: None,
        }
    }

    #[tokio::test]
    async fn display_uses_the_kept_worker_before_a_new_one() {
        let kept = kept_worker().await;
        assert_eq!(
            display_with(None, Some(&kept), "x=1").await,
            Some(Some("x = 1".into())),
            "a kept worker must format the display source"
        );
        assert_eq!(display_with(None, None, "x=1").await, None);
    }
}

#[cfg(test)]
mod start_failure_tests {
    use super::*;
    use vis_guest::jail::userns::Namespaces;

    #[test]
    fn a_refused_user_namespace_ends_the_turn_with_the_fix() {
        let error = io::Error::other("bwrap: setting up uid map: Permission denied");
        let exe = Path::new("/home/ann/.vis/install/bundles/v1.vis.2/vis-agent-native");
        let result = start_failure(&error, &Namespaces::AppArmor, exe);
        assert!(result.fatal, "the model must not drop the tool and go on");
        let text = result.error.unwrap();
        assert!(
            text.contains("apparmor_restrict_unprivileged_userns"),
            "{text}"
        );
        assert!(text.contains("vis-agent apparmor"), "{text}");
        assert!(!text.contains("sysctl -w"), "{text}");

        let present = env::current_exe().unwrap();
        let other = start_failure(&error, &Namespaces::Available, &present);
        assert!(!other.fatal);
        assert_eq!(
            other.error.as_deref(),
            Some("Cannot start the confined session worker.")
        );
    }

    /// User report: an install removed the bundle of the running gateway, and each
    /// session failed with the generic worker error.
    #[test]
    fn a_removed_program_folder_names_the_cause_and_the_fix() {
        let error = io::Error::other("No such file or directory");
        let folder = env::temp_dir().join(format!("vis-removed-bundle-{}", std::process::id()));
        let exe = folder.join("vis-agent-native (deleted)");
        let result = start_failure(&error, &Namespaces::Available, &exe);
        assert!(result.fatal);
        let text = result.error.unwrap();
        assert!(text.contains(&folder.display().to_string()), "{text}");
        assert!(text.contains("vis-agent gateway stop"), "{text}");
    }
}

#[cfg(all(test, unix))]
mod named_roots_tests {
    use super::*;

    #[test]
    fn the_runtime_gets_a_named_path_for_each_granted_searchable_or_aliased_root() {
        let dir = env::temp_dir()
            .canonicalize()
            .unwrap()
            .join(format!("vis-named-roots-{}", std::process::id()));
        let _ = fs::remove_dir_all(&dir);
        let (home, work) = (dir.join("home"), dir.join("work"));
        for sub in ["library", "reference", "npm", "hidden"] {
            fs::create_dir_all(home.join(sub)).unwrap();
        }
        fs::create_dir_all(&work).unwrap();
        let raw = json!({
            "filesystem":{"roots":[
                {"id":"lib","path":"~/library","description":"Shared code."},
                {"id":"ref","path":"~/reference","access":"read-only",
                 "runtime_settings":{"demo":{"root_alias":"reference_path"}}},
                {"id":"npm","path":"~/npm","search":false},
                {"id":"hidden","path":"~/hidden","search":false,
                 "runtime_settings":{"demo":{"root_alias":"hidden_path"}}},
                {"id":"unlisted","path":"~/library"}
            ]},
            "jail":{"filesystem":{"allow":["lib","ref","npm","hidden"]}}
        });
        let policy = Policy {
            enabled: true,
            read_write: vec![home.join("library"), home.join("npm"), home.join("hidden")],
            read_only: vec![home.join("reference")],
            ..Policy::default()
        };
        let scope = Scope {
            session: "s".into(),
            namespace: Namespace("s".into()),
            root: work,
            scratch: None,
            home: home.clone(),
        };
        let rows = named_roots(&raw, &scope, &policy, "demo").unwrap();
        assert_eq!(
            rows,
            [
                json!({"name":"library_path","path":home.join("library"),"mode":"read-write","description":"Shared code."}),
                json!({"name":"reference_path","path":home.join("reference"),"mode":"read-only"}),
                json!({"name":"hidden_path","path":home.join("hidden"),"mode":"read-write"}),
            ]
        );
        let narrowed = Policy {
            read_write: vec![home.join("npm")],
            ..policy
        };
        let rows = named_roots(&raw, &scope, &narrowed, "demo").unwrap();
        assert_eq!(
            rows.len(),
            1,
            "a root the policy does not grant has no name: {rows:?}"
        );
        // With the jail off, a root that the allow list does not name also gets a name.
        let mut off_raw = raw.clone();
        off_raw["jail"] = json!({});
        let off =
            policy_settings::policy(&off_raw, &scope.root, &home, &dir.join("state")).unwrap();
        let names: Vec<_> = named_roots(&off_raw, &scope, &off, "demo")
            .unwrap()
            .into_iter()
            .map(|row| row["name"].as_str().unwrap().to_owned())
            .collect();
        assert_eq!(names, ["library_path", "reference_path", "hidden_path"]);
        fs::remove_dir_all(dir).unwrap();
    }
}

#[cfg(all(test, unix))]
mod admit_pin_tests {
    use super::*;
    use std::sync::atomic::{AtomicUsize, Ordering};
    use vis_guest::native::{PackageDigestInput, Target};

    static HASHES: AtomicUsize = AtomicUsize::new(0);

    fn count(input: PackageDigestInput<'_>) -> io::Result<String> {
        HASHES.fetch_add(1, Ordering::Relaxed);
        digest::sha256(input)
    }

    #[test]
    #[cfg(unix)]
    fn a_new_worker_reuses_the_verified_digest_until_the_package_changes() {
        let dir = env::temp_dir().join(format!("vis-admit-pin-{}", std::process::id()));
        let _ = fs::remove_dir_all(&dir);
        fs::create_dir_all(&dir).unwrap();
        let store = canonicalize(&dir).unwrap().join("runtimes");
        let root = store.join("example/1.0.0");
        fs::create_dir_all(root.join("bin")).unwrap();
        fs::write(root.join("bin/example"), b"original").unwrap();
        let fixture = vis_testkit::load_fixture("runtime-package");
        let descriptor = fixture
            .pointer("/valid/An extension role with terminal grants/value")
            .unwrap();
        fs::write(
            root.join("vis-runtime.json"),
            serde_json::to_vec(descriptor).unwrap(),
        )
        .unwrap();
        // The file stamps ignore entries that changed in the last second.
        std::thread::sleep(Duration::from_millis(1100));
        let package = Package::read_at(&root, Target::LinuxArm64)
            .unwrap()
            .with_sha256(count);
        let digest = package.review_and_pin(&store).unwrap();
        let pin = format!("1.0.0/{digest}");
        let before = HASHES.load(Ordering::Relaxed);
        for _ in 0..3 {
            admit_pin(&package, &store, &pin, false).unwrap();
        }
        assert_eq!(
            HASHES.load(Ordering::Relaxed),
            before,
            "a new worker reads no package bytes while the stamps are the same"
        );
        fs::write(root.join("bin/example"), b"changed!").unwrap();
        assert!(
            admit_pin(&package, &store, &pin, false).is_err(),
            "changed bytes fail the pin"
        );
        assert!(HASHES.load(Ordering::Relaxed) > before);
        let _ = fs::remove_dir_all(&dir);
    }
}

#[cfg(test)]
mod hook_tests {
    use super::*;
    use vis_engine::driver::Run;

    #[test]
    fn an_operation_hook_gets_the_contract_payload() {
        let call = Invocation {
            run: Run {
                session_id: "session".into(),
                turn_id: "turn".into(),
                run_id: "run".into(),
            },
            iteration: 2,
            index: 0,
            call: vis_providers::canonical::ToolCall {
                id: "call".into(),
                name: "py3".into(),
                input: json!({}),
            },
            source: "open('a.txt', 'w').write('x')".into(),
            provider: None,
        };
        let mut payload = hook_payload(&call);
        assert_eq!(payload["op"], "py3");
        assert_eq!(payload["args"], json!(["open('a.txt', 'w').write('x')"]));
        let schema = |payload: &Object| {
            vis_testkit::assert_schema(
                "extension-host",
                "hook_payload",
                &Value::Object(payload.clone()),
            );
        };
        schema(&payload);
        payload.insert("result".into(), json!({"output": "1", "error": null}));
        payload.insert("ended_at".into(), json!(epoch_seconds()));
        schema(&payload);
    }
}

#[cfg(all(test, unix))]
mod stage_tests {
    use super::*;

    #[cfg(unix)]
    #[test]
    fn a_clean_home_gets_the_bundled_runtime() {
        // User report: a clean VIS_HOME could not install an extension until the
        // runtimes were copied into it by hand.
        let base = env::temp_dir().join(format!("vis-stage-{}", NativeRandom.uuid().unwrap()));
        let package = base.join("bundle/runtimes/rt-test/0.5.71");
        fs::create_dir_all(package.join("lib")).unwrap();
        fs::write(package.join("vis-runtime.json"), "{}").unwrap();
        fs::write(package.join("lib/a.py"), "x = 1\n").unwrap();
        let home = base.join("home");
        let staged = stage_bundled(&base.join("bundle"), &home, "rt-test").unwrap();
        let copied = fs::read_to_string(home.join("runtimes/rt-test/0.5.71/lib/a.py"));
        // A second call keeps the installed version.
        let again = stage_bundled(&base.join("bundle"), &home, "rt-test").unwrap();
        let other = stage_bundled(&base.join("bundle"), &home, "../rt-test").unwrap();
        let leftovers = fs::read_dir(home.join("runtimes/rt-test")).unwrap().count();
        fs::remove_dir_all(&base).unwrap();
        assert!(staged);
        assert_eq!(copied.unwrap(), "x = 1\n");
        assert!(!again && !other);
        assert_eq!(leftovers, 1);
    }
}
