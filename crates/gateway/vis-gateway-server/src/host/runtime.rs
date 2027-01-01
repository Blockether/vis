//! Start the installed worker on its first tool call. Text turns need no worker.

mod automation;
pub(in crate::host) mod bindings;
#[cfg(any(target_os = "macos", target_os = "linux", windows, test))]
pub(in crate::host) mod catalog;
pub(crate) mod checkpoint;
mod digest;
pub(crate) mod doctor;
mod egress;
mod extension_scope;
pub(in crate::host) mod interpreter;

/// Use the built-in SDK's project interpreter for the native HTTP integration test.
#[cfg(all(
    test,
    debug_assertions,
    feature = "identity-bootstrap",
    any(target_os = "macos", target_os = "linux")
))]
pub(crate) fn sdk_fixture() -> (PathBuf, PathBuf) {
    let cwd = std::env::current_dir().unwrap();
    let project = format!("crates/gateway/vis-{}-runtime", interpreter::SYSTEM);
    let dir = cwd
        .ancestors()
        .map(|dir| dir.join(&project))
        .find(|dir| dir.join("sdk/src/blockether/vis").is_dir())
        .unwrap();
    (interpreter::virtualenv::interpreter(&dir), dir)
}

pub(crate) mod managed;
#[cfg(feature = "identity-bootstrap")]
pub(crate) mod member;
mod prompt_cache;
mod prompt_inspector;
#[cfg(test)]
pub(super) mod proof;
pub(super) mod provider_scope;
mod resources;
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

#[cfg(windows)]
use crate::compat::fs::{DirBuilderExt, canonicalize};
use crate::{
    host::{environment, extensions::reads, project_work},
    policy_settings,
    server::NativeRandom,
};
use serde::{Deserialize, Serialize};
use serde_json::{Value, json};
use std::{
    collections::BTreeMap,
    env, fs, io,
    path::{Path, PathBuf},
    sync::{
        Arc, Weak,
        atomic::{AtomicBool, Ordering},
    },
    time::{Duration, Instant},
};
#[cfg(unix)]
use std::{fs::canonicalize, os::unix::fs::DirBuilderExt};
use tokio::sync::Mutex;
use vis_codec::lock::Lock;
use vis_config::{Config, ConfigSources, ProviderConfig, Sandboxes};
use vis_contract::{
    activity::Projection,
    agents::Agent,
    calls::Unfinished,
    config::Sandbox,
    context::{Environment, VersionControlKind},
    event::{NoticeLevel, Notification, Payload},
    extensions::{ExtensionLayer, ReloadedScope},
    foreign,
    open::{self, Object},
    package::{self, Descriptor, Role, Target},
    runtime::{RuntimeDescriptor, RuntimeDescriptorPersistence, ToolBinding},
    services::shell::EnvSource,
    session_peer::context::{
        self as peer, AllowedCall, Deny, DueReply, Network, NetworkRule, RootMode, RootSource,
    },
    sessions::Reach,
    worker::{Fault, HelloLimits},
};
use vis_contract::{env::Var, worker::Namespace};
#[cfg(any(target_os = "macos", target_os = "linux", windows))]
use vis_engine::{
    context::{Root, SessionContext},
    driver::{Cancel, Invocation, Run, Tools},
    prompt,
    transcript::ToolResult,
};
use vis_gateway_core::{
    ApiError,
    ports::{Clock, Random},
    services::{Configuration, ExtensionCounts},
    store::{Binding, ModelPin, NewSession, SessionFacts, Store},
};
use vis_tools::jail::files::{Authority, Identity};
#[cfg(unix)]
use vis_tools::jail::{Jail, Launcher};
use vis_tools::worker::host::{ChangedPackage, Package, forget_review};
/// Windows loads one copy-in jail per spawn from these resources.
#[cfg(windows)]
type Jail = PathBuf;
use vis_llm_providers::{canonical::ToolDefinition, ports::BoxFuture};
#[cfg(target_os = "linux")]
use vis_policy::Egress;
#[cfg(target_os = "linux")]
use vis_policy::WorkerPaths;
use vis_policy::{Access, Policy, Rule};
use vis_tools::native::{RuntimeFactory, Scope, Session, ToolPorts};
#[cfg(target_os = "linux")]
use vis_tools::worker::host::LaunchPurpose;

use crate::store::{
    BlockInputs, NativeStore,
    guest_files::{Active as AttachmentOwner, GuestFiles},
};

fn project_changed() -> ApiError {
    ApiError::new(
        409,
        "session/project-changed",
        "The project of this session changed. Run the block again in an open project.",
    )
}

fn check_project_generation(facts: &SessionFacts) -> Result<(), ApiError> {
    project_work::current(facts)
        .then_some(())
        .ok_or_else(project_changed)
}

async fn direct_block<T>(
    facts: &SessionFacts,
    work: impl Future<Output = Result<T, ApiError>>,
) -> Result<T, ApiError> {
    let _active = project_work::DirectBlock::begin(facts).ok_or_else(project_changed)?;
    // The select owns the work, so it drops before the acknowledgement.
    let result = tokio::select! {
        biased;
        // Dropping the work also drops its invocation guard and stops the old worker.
        () = project_work::changed(&facts.session.id, facts.project_epoch) => {
            return Err(project_changed());
        }
        result = work => result,
    };
    // The generation may have changed during the last poll of the block.
    project_work::hand_over(|| {
        check_project_generation(facts)?;
        result
    })
}

/// Keep a session's gate alive only while a load holds or awaits it.
#[derive(Default)]
struct ScopeLoads {
    sessions: Lock<BTreeMap<String, Weak<Mutex<()>>>>,
}

impl ScopeLoads {
    async fn lock(&self, sid: &str) -> tokio::sync::OwnedMutexGuard<()> {
        let gate = {
            let mut sessions = self.sessions.lock();
            sessions.retain(|_, gate| gate.strong_count() != 0);
            let entry = sessions.entry(sid.to_owned()).or_default();
            entry.upgrade().unwrap_or_else(|| {
                let gate = Arc::new(Mutex::new(()));
                *entry = Arc::downgrade(&gate);
                gate
            })
        };
        gate.lock_owned().await
    }
}

pub(crate) struct Installed {
    store: NativeStore,
    home: PathBuf,
    configuration: Configuration,
    packages: Vec<Arc<Package>>,
    active_prompts: Lock<BTreeMap<String, Weak<crate::turns::LiveCapabilities>>>,
    resources: Option<PathBuf>,
    /// Why `resources` is absent, with the path that the gateway looked for.
    resources_error: Option<String>,
    /// The provider driver that counts inspected prompts, set after providers start.
    prompt_counter: Lock<Option<vis_llm::ModelDriver>>,
    pub(crate) shells: sdk_shell::Shells,
    shell_context: vis_tools::native::ShellContext,
    shell_news: Arc<sdk_shell::News>,
    resource_cache: resources::Cache,
    gateway: Lock<Weak<vis_gateway_core::Gateway>>,
    provider_scopes: provider_scope::Scopes,
    retained: retained::Cache,
    automation_runtimes: Lock<automation::RuntimeCatalog>,
    extension_reload: Mutex<()>,
    extension_scopes: extension_scope::Scopes,
    /// The skill view of each session that its worker shares.
    skill_gates: skills::SkillGates,
    setting_catalogs: setting_owner::CatalogCache,
    shell_states: ShellStates,
    prompt_cache: prompt_cache::Cache,
    _runtime_store: Option<store_cleanup::Locked>,
}

type Tool = (
    Arc<LazyWorker>,
    ToolDefinition,
    String,
    String,
    crate::turns::RuntimePrompt,
);

impl Installed {
    pub(super) fn browser_root(&self, sid: &str) -> PathBuf {
        let session = vis_codec::etag::hex(sid.as_bytes());
        self.home.join("browser").join("engines").join(session)
    }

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
        let (shell_context, shell_news) = sdk_shell::News::open(sdk_shell::SETTLE);
        Self {
            store,
            home,
            configuration,
            packages: packages.into_iter().map(Arc::new).collect(),
            _runtime_store: runtime_store,
            resources_error: resources.as_ref().err().cloned(),
            resources: resources.ok(),
            active_prompts: Default::default(),
            skill_gates: Default::default(),
            setting_catalogs: Default::default(),
            shell_states: Default::default(),
            prompt_counter: Default::default(),
            shells: Default::default(),
            shell_context,
            shell_news,
            resource_cache: Default::default(),
            gateway: Lock::default(),
            provider_scopes: Default::default(),
            retained: Default::default(),
            automation_runtimes: Default::default(),
            extension_reload: Default::default(),
            extension_scopes: Default::default(),
            prompt_cache: Default::default(),
        }
    }

    pub(super) fn attach(self: &Arc<Self>, gateway: &Arc<vis_gateway_core::Gateway>) {
        let previous = self.gateway.replace(Arc::downgrade(gateway));
        let watching = Arc::downgrade(gateway);
        self.retained.watch(move || {
            watching
                .upgrade()
                .map(|gateway| gateway.events().held_sessions())
                .unwrap_or_default()
        });
        if previous.strong_count() == 0 {
            self.schedule_scope_reaper();
            self.start_prompt_warmer();
            crate::server::spawn(Box::pin(
                self.shell_news
                    .clone()
                    .send_tasks(self.shell_context.clone(), Arc::downgrade(gateway)),
            ));
        }
    }

    /// Live resources for `/metrics`.
    pub(crate) fn extension_counts(&self) -> ExtensionCounts {
        let (scopes, workers, processes) = self.extension_scopes.counts();
        ExtensionCounts {
            kept_guests: self.retained.idle(),
            scopes,
            workers,
            processes,
        }
    }

    pub(crate) fn start_shell_retention(self: &Arc<Self>) {
        sdk_shell::Shells::start_retention(self);
    }

    pub(crate) fn sweep_session_caches(&self) {
        self.skill_gates.sweep();
    }

    pub(crate) async fn release_session(&self, id: &str) {
        drop(self.shell_context.owner_ended(id).await);
        self.retained.release(id);
        self.prompt_cache.release(id);
        self.shell_states.rows.lock().remove(id);
        self.skill_gates.release(id);
        self.shells.release(|(_, session)| session == id);
        super::extensions::release_worker_views(id);
    }

    /// Load the extension catalog and sync automations. `revoke` first drops the
    /// scopes, workers and views of `root_dir`; a running turn takes the new ones
    /// at its next block.
    pub(super) fn reload_extensions<'a>(
        &'a self,
        root_dir: Option<String>,
        revoke: bool,
    ) -> vis_gateway_core::services::ApiFuture<'a, vis_gateway_core::extensions::Reload> {
        Box::pin(async move {
            use super::extensions::layers;
            let _load = self.extension_reload.lock().await;
            crate::host::prompt_watch::bump();
            let failed = || {
                ApiError::new(
                    503,
                    "extensions-unavailable",
                    "The plugin runtime is not available",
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
            if revoke {
                self.provider_scopes.invalidate(root.as_deref());
                super::extensions::clear_loose_discovery();
                self.extension_scopes.reload(root.as_deref());
                // After the scopes ended: a worker that starts before this line can have old tools.
                self.retained.clear();
                self.stop_unapproved().await;
                let gateway = self.gateway.lock().upgrade();
                if let Some(gw) = &gateway {
                    gw.views().retire_extension_views(gw, None).await;
                }
            }
            let (home, user) = host_roots(&self.home).map_err(|_| failed())?;
            let mut report = vis_gateway_core::extensions::Reload::default();
            for (scope, path) in layers(&home, &user, root.as_deref()) {
                let mut catalog = BTreeMap::new();
                let mut complete = self.resources.is_some() && !self.packages.is_empty();
                let mut loaded = Vec::new();
                let mut failed_count = 0;
                for package in &self.packages {
                    if self.resources.is_some() {
                        let scope_root = root.clone().filter(|_| scope == ExtensionLayer::Project);
                        let bound = self
                            .extension_scope(
                                "",
                                scope_root,
                                ConfigSources {
                                    global: scope == ExtensionLayer::Global,
                                    project: scope == ExtensionLayer::Project,
                                },
                                package.clone(),
                            )
                            .await
                            .map_err(|_| failed())?;
                        let rows = &bound.declarations;
                        let failures = bound.failed.len();
                        let runtime = &package.descriptor().id;
                        if runtime == &id {
                            loaded = rows.iter().map(|row| row.name.clone()).collect();
                            failed_count = failures;
                        }
                        complete &= failures == 0;
                        for row in rows {
                            catalog.insert(row.name.clone(), (runtime.clone(), row.clone()));
                        }
                    }
                }
                let owner_root = root.as_deref().filter(|_| scope == ExtensionLayer::Project);
                self.sync_automations(owner_root, catalog, complete).await?;
                report.add(ReloadedScope {
                    scope,
                    dirs: vec![path.to_string_lossy().into_owned()],
                    loaded: loaded.len() as u64,
                    failed: failed_count as u64,
                    extensions: loaded,
                });
            }
            crate::host::prompt_watch::bump();
            Ok(report)
        })
    }

    pub(crate) async fn runtimes(&self) -> Vec<RuntimeDescriptor> {
        let mut rows = BTreeMap::new();
        for package in self.packages.iter().filter(|p| can_run(p)) {
            let desc = package.descriptor();
            if let Some(session) = &desc.session
                && let Some(protocol) = desc.protocol_for(Role::Session)
            {
                // Report this package only, never its new-session fallback or probe errors.
                let available = self.resources.is_some()
                    && interpreter::bind_scope(Arc::clone(package), &self.home)
                        .await
                        .is_ok();
                let row = RuntimeDescriptor {
                    id: desc.id.clone(),
                    display_name: desc.display_name.clone(),
                    language: desc.language.clone(),
                    version: desc.version.clone(),
                    guest_protocol: protocol.into(),
                    tool_name: session.tool.name.clone(),
                    persistence: persistence(&session.state),
                    available,
                };
                rows.insert(desc.id.clone(), row);
            }
        }
        rows.into_values().collect()
    }

    async fn session_fallback(
        &self,
        input: &NewSession,
        sources: ConfigSources,
        config: &Config,
    ) -> Option<Arc<Package>> {
        if input.runtime_id.is_some()
            || input.client_extensions.is_some()
            || config.provenance(&["runtime"]).is_some()
        {
            return None;
        }
        let portable = self.package(interpreter::PORTABLE)?;
        if let Some(names) = &input.extensions {
            return names.is_empty().then_some(portable);
        }
        // A missing extension list requests discovery. Never silently omit a package.
        let state = self.home.clone();
        let root = input.root.as_ref().map(PathBuf::from);
        crate::host::spawn_blocking(move || {
            let (home, user) = host_roots(&state).ok()?;
            super::extensions::layers(&home, &user, root.as_deref())
                .filter(|(layer, _)| reads(sources, *layer))
                .all(|(_, dir)| match fs::read_dir(dir) {
                    Ok(mut entries) => entries.next().is_none(),
                    Err(error) => error.kind() == io::ErrorKind::NotFound,
                })
                .then_some(portable)
        })
        .await
        .ok()
        .flatten()
    }

    async fn bind_session_package(
        &self,
        id: String,
        portable: Option<Arc<Package>>,
    ) -> Result<Arc<Package>, ApiError> {
        let package = if let Some(package) = self.package(&id) {
            if !can_run(&package) {
                return Err(runtime_unavailable(&id));
            }
            if let Some(error) = self.resources_error.as_deref() {
                return Err(ApiError::new(
                    400,
                    "runtime-unavailable",
                    format!(
                        "Session runtime is not available: {}. {error}",
                        crate::json_text(&id)
                    ),
                )
                .detail(|error| error.runtime_id = Some(id.as_str().into())));
            }
            package
        } else {
            return Err(ApiError::new(
                400,
                "unknown-runtime",
                format!("Unknown session runtime: {}", crate::json_text(&id)),
            )
            .detail(|error| error.runtime_id = Some(id)));
        };
        interpreter::bind_session(package, &self.home, portable)
            .await
            .map_err(|error| {
                ApiError::new(400, "runtime-unavailable", error.to_string())
                    .detail(|error| error.runtime_id = Some(id.as_str().into()))
            })
    }

    pub(crate) async fn prepare_session(
        &self,
        mut input: NewSession,
    ) -> Result<NewSession, ApiError> {
        // The files in the project of a member set nothing on this machine, and
        // no extension runs for a member.
        let is_member = input.is_member();
        if is_member {
            if input.client_extensions.is_some() {
                return Err(ApiError::new(
                    403,
                    "session/owner-only",
                    "Only the gateway owner can add plugins to a session.",
                ));
            }
            input.extensions = Some(Vec::new());
        }
        #[cfg(all(
            feature = "identity-bootstrap",
            any(target_os = "linux", target_os = "macos")
        ))]
        if !is_member
            && let Some(root) = input
                .root
                .as_deref()
                .or(self.configuration.paths.root.as_deref())
            && !crate::server::identity::project_allowed(Path::new(root))
        {
            return Err(ApiError::new(
                403,
                "host/folders-closed",
                "Host folders are not available.",
            ));
        }
        // Refuse before anything reads the folder.
        #[cfg(feature = "identity-bootstrap")]
        if !is_member
            && input
                .root
                .as_deref()
                .is_some_and(|root| member::owns(Path::new(root)))
        {
            return Err(ApiError::new(
                403,
                "session/member-folder",
                "This folder belongs to a member.",
            ));
        }
        let mut paths = self.configuration.paths.clone();
        if is_member {
            paths.root = None;
        } else if input.root.is_some() {
            paths.root.clone_from(&input.root);
        }
        let sources = ConfigSources::of(input.sources.as_deref());
        let config = Config::read(self.configuration.files.clone(), paths, sources)
            .await
            .map_err(|error| config_read_error(&error))?;
        // No worker of the session can start without its sandbox. Say so before there is one.
        config
            .sandboxes()
            .map_err(|error| config_read_error(&error))?;
        let portable = self.session_fallback(&input, sources, &config).await;
        let id = match input.runtime_id.take() {
            Some(id) => id,
            None => config.runtime().map_err(|_| config_error())?,
        };
        let package = self.bind_session_package(id, portable).await?;
        let id = package.descriptor().id.clone();
        let mut names = vis_gateway_core::extensions::Names {
            reserved: super::callbacks::reserved_names(package.descriptor()),
            ..Default::default()
        };
        let root = input.root.as_deref().map(PathBuf::from);
        if let Some(resources) = &self.resources
            && !is_member
            && package.descriptor().roles.contains(&Role::Extension)
            && (input.client_extensions.is_some()
                || package.descriptor().discovery.is_some()
                    && input.model.is_none()
                    && input.model_pref.is_none()
                    && default_needs_extensions(
                        config
                            .providers()
                            .default_models
                            .default_provider
                            .as_deref(),
                    ))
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
                names.extensions = extensions.iter().map(|row| row.name.clone()).collect();
                names.tools.extend(installed.names());
            }
            if input.model.is_none() && input.model_pref.is_none() {
                input.model = default_model(&installed, &config.providers());
            }
        }
        if let Some(manifest) = &input.client_extensions {
            manifest.fits(&names)?;
        }
        input.runtime_id = Some(id);
        Ok(input)
    }

    /// A shared turn may use an existing provider catalog as data, but cannot load it.
    /// Cold admission uses static and exact cached declarations, never interpreter probes.
    pub(super) async fn shared_uses_native_provider(
        &self,
        facts: &SessionFacts,
        provider: &str,
    ) -> Result<bool, ApiError> {
        let runtime = &facts.session.runtime_id;
        let Some(package) = self.package(runtime).filter(|package| can_run(package)) else {
            return Ok(true);
        };
        if facts.is_member() || self.resources.is_none() {
            return Ok(true);
        }
        let sid = &facts.session.id;
        let saved = self
            .store
            .settings_read(vis_gateway_core::store::SettingOwner::Session(sid.clone()))
            .await?;
        let sources = ConfigSources::from_saved(saved.get(vis_config::SESSION_SOURCES));
        let root = facts.root.as_ref().map(PathBuf::from);
        let root = root.map(|root| root.canonicalize().unwrap_or(root));
        if let Some(catalog) =
            self.extension_scopes
                .admitted(sid, root.as_deref(), sources, package.root())
        {
            return Ok(!catalog
                .workers
                .provider_ids()
                .any(|id| id.trim() == provider));
        }
        Ok(matches!(
            super::extensions::Installed::cold_declares_provider(
                self.home.clone(),
                root,
                sources,
                package,
                provider,
            )
            .await,
            Ok(false)
        ))
    }

    pub(super) async fn session_extension_names(
        &self,
        facts: &SessionFacts,
        names: &mut vis_gateway_core::extensions::Names,
    ) -> Result<(), ApiError> {
        let Some(package) = self.package(&facts.session.runtime_id) else {
            return Ok(());
        };
        names.reserved = super::callbacks::reserved_names(package.descriptor());
        let Some(resources) = &self.resources else {
            return Ok(());
        };
        let settings = self
            .store
            .settings_read(vis_gateway_core::store::SettingOwner::Session(
                facts.session.id.clone(),
            ))
            .await?;
        // The client can declare its own tools again.
        let gateway = self.gateway.lock().upgrade();
        if let Some(gateway) = gateway {
            let clients = &gateway.services().client_extensions;
            names.tools = clients.held_tools(&facts.session.id);
        }
        let own = names.tools.len();
        super::extensions::Installed::declared_names(
            &self.store,
            self.home.clone(),
            facts.root.as_deref().map(PathBuf::from),
            resources,
            ConfigSources::from_saved(settings.get(vis_config::SESSION_SOURCES)),
            package,
            names,
        )
        .await
        .map_err(|_| config_error())?;
        names.tools.drain(..own);
        Ok(())
    }

    pub(crate) async fn run_block(
        self: &Arc<Self>,
        facts: SessionFacts,
        id: String,
        source: String,
    ) -> Result<(String, bool), ApiError> {
        direct_block(&facts, self.evaluate_block(&facts, id, source)).await
    }

    fn direct_invocation(
        facts: &SessionFacts,
        id: String,
        source: String,
        name: String,
    ) -> Invocation {
        Invocation {
            run: Run {
                session_id: facts.session.id.clone(),
                turn_id: id.clone(),
                run_id: id.clone(),
            }
            .into(),
            iteration: 0,
            index: 0,
            call: vis_llm_providers::canonical::ToolCall {
                id,
                name: name,
                input: Value::Null,
            },
            source,
            provider: None,
        }
    }

    pub(crate) async fn run_tool(
        self: &Arc<Self>,
        facts: SessionFacts,
        id: String,
        request: vis_contract::extensions::SessionToolRequest,
    ) -> Result<Value, ApiError> {
        Box::pin(direct_block(&facts, async {
            let worker = self
                .worker(&facts, &id, None, None)
                .await?
                .ok_or_else(|| runtime_unavailable(&facts.session.runtime_id))?;
            let source = vis_codec::json::to_string(&request).map_err(|_| {
                ApiError::new(400, "invalid-arguments", "Cannot encode tool input.")
            })?;
            let mut invocation =
                Self::direct_invocation(&facts, id, source, worker.tool_name.clone());
            let mut slot = worker.worker.lock().await;
            let Admitted { op, mut hook, hold } = worker
                .prepare_evaluation(&mut slot, &mut invocation)
                .await
                .map_err(|result| {
                    ApiError::new(
                        409,
                        "tool-refused",
                        result.error.unwrap_or_else(|| "Tool unavailable.".into()),
                    )
                })?;
            let active = slot
                .as_mut()
                .ok_or_else(|| runtime_unavailable(&facts.session.runtime_id))?;
            let peer = active
                .peer
                .as_ref()
                .ok_or_else(|| runtime_unavailable(&facts.session.runtime_id))?
                .peer
                .clone();
            let own = active.link.owner.clone();
            let attachments = worker.attachment_owner();
            let owner = (own.begin(&invocation), attachments.begin(&invocation));
            let result = active
                .session
                .with_tool_lease(&invocation, |block| peer.sdk_tool(block, request))
                .await;
            // Direct tools never mutate the guest checkpoint.
            active.saved = !active.is_stopped();
            drop(owner);
            if let Some(payload) = &mut hook {
                let output = ToolResult {
                    stdout: result
                        .as_ref()
                        .ok()
                        .and_then(|v| vis_codec::json::to_string(v).ok()),
                    error: result.as_ref().err().map(|e| e.message().to_owned()),
                    ..Default::default()
                };
                hook_result(payload, &output);
                worker.extensions().after_op(&op, payload).await;
            }
            drop(hold);
            worker.close_retired_views();
            result
        }))
        .await
    }

    async fn evaluate_block(
        self: &Arc<Self>,
        facts: &SessionFacts,
        id: String,
        source: String,
    ) -> Result<(String, bool), ApiError> {
        let worker = self.worker(facts, &id, None, None).await?.ok_or_else(|| {
            ApiError::new(
                503,
                "runtime-unavailable",
                "Select an available session runtime.",
            )
        })?;
        let result = worker
            .evaluate(
                Self::direct_invocation(facts, id, source, worker.tool_name.clone()),
                None,
            )
            .await;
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

    /// A direct block needs the live worker and its grants. Only a model turn
    /// needs a tool description, standing prompt and extension prompt callbacks.
    async fn worker(
        self: &Arc<Self>,
        facts: &SessionFacts,
        activation: &str,
        turn: Option<&vis_engine::queue::Turn>,
        sampling: Option<Arc<super::mcp::SamplingModel>>,
    ) -> Result<Option<Arc<LazyWorker>>, ApiError> {
        let id = &facts.session.runtime_id;
        let Some(package) = self.package(id) else {
            return Ok(None);
        };
        if !can_run(&package) {
            return Err(runtime_unavailable(id));
        }
        let Some(resources) = &self.resources else {
            return Ok(None);
        };
        let tool_name = package
            .descriptor()
            .session
            .as_ref()
            .ok_or_else(|| runtime_unavailable(id))?
            .tool
            .name
            .clone();
        let gateway = self.gateway.lock().clone();

        let base = self.prompt_base(facts).await?;
        let (lease, prior) = project_work::hand_over(|| {
            check_project_generation(facts).map(|()| self.retained.checkout(&facts.session.id))
        })?;
        // A block run without a turn uses the kept worker too. Each run saves the state.
        let sources = base.sources;
        let extends = package.descriptor().roles.contains(&Role::Extension);
        let catalog = if extends {
            let loaded = self.turn_catalog(facts, sources, package.clone()).await;
            loaded
                .inspect_err(|error| {
                    glog!(session = facts.session.id; "Cannot load the plugins of a turn: {error}");
                })
                .ok()
        } else {
            None
        };
        let scope = match catalog {
            Some(catalog) => TurnScope::new(catalog),
            None => {
                let owner = prior
                    .as_ref()
                    .map_or_else(AttachmentOwner::default, |entry| {
                        entry.worker.link.owner.clone()
                    });
                TurnScope {
                    extensions: Arc::new(super::extensions::Installed::for_session(
                        gateway.clone(),
                        owner.clone(),
                        facts.session.id.clone(),
                    )),
                    owner,
                    missing: extends,
                    catalog: None,
                }
            }
        };
        let live = Arc::new(Lock::new(None));
        let lazy = LazyWorker {
            host: Arc::downgrade(self),
            sources,
            scope: Lock::new(scope),
            notice: Lock::default(),
            store: self.store.clone(),
            home: self.home.clone(),
            configuration: self.configuration.clone(),
            facts: facts.clone(),
            package,
            resources: resources.clone(),
            tool_name,
            worker: Mutex::new(None),
            lease,
            prior: Lock::new(prior),
            gateway,
            activation: activation.into(),
            turn_id: turn.map(|turn| turn.turn_id.clone()),
            live_turn: turn.is_some(),
            position: turn.and_then(|turn| turn.position),
            automation: turn.is_some_and(|turn| turn.input.automation),
            session_context: Default::default(),
            shell_context: self.shell_context.clone(),
            live: live.clone(),
            audit: Arc::default(),
            folds: Arc::default(),
            block_folds: Arc::default(),
            sampling,
            skills: self.skill_gate(facts),
        };
        let mut active = self.active_prompts.lock();
        active.retain(|_, entry| entry.strong_count() != 0);
        active.insert(facts.session.id.clone(), Arc::downgrade(&live));
        Ok(Some(Arc::new(lazy)))
    }

    pub(super) async fn tool(
        self: &Arc<Self>,
        facts: &SessionFacts,
        activation: &str,
        turn: Option<&vis_engine::queue::Turn>,
        sampling: Option<Arc<super::mcp::SamplingModel>>,
    ) -> Result<Option<Tool>, ApiError> {
        let Some(lazy) = self.worker(facts, activation, turn, sampling).await? else {
            return Ok(None);
        };
        let scope = lazy.scope.lock().clone();
        let (mut definition, source_key, language, prompt) = package_tool(
            lazy.package.descriptor(),
            self.shell_on(&facts.session.id).await,
            facts.root.as_deref(),
        )
        .ok_or_else(|| runtime_unavailable(&facts.session.runtime_id))?;
        if let Some(text) = &mut definition.description {
            scope
                .extensions
                .description(text, prompt.presentation.project.as_ref());
        }
        let (base, mut input, mut standing) = self
            .prompt_parts(facts, &scope.extensions.guidance_roots)
            .await?;
        if lazy.automation
            && let Some(session) = &mut standing
        {
            session.session_agent.interactive = false;
        }
        let child = prompt_inspector::is_subagent(standing.as_ref());
        input.extensions = scope.extensions.prompts(facts, child).await;
        if let Some(catalog) = &scope.catalog {
            catalog.prompts.replace(Some(input.extensions.clone()));
        }
        scope
            .extensions
            .add_project_guide(prompt.presentation.project.as_ref(), &mut input.extensions);
        base.guides.add(&mut input, &prompt, child);
        prompt_inspector::apply_standing(&mut input, standing.as_ref(), &prompt);
        if lazy.live_turn {
            lazy.prestart();
        }
        Ok(Some((
            Arc::clone(&lazy),
            definition,
            source_key,
            language,
            crate::turns::RuntimePrompt {
                runtime: prompt,
                input,
                live: Arc::clone(&lazy.live),
                audit: Arc::clone(&lazy.audit),
                folds: Arc::clone(&lazy.folds),
            },
        )))
    }
}

/// The model of a new session that names none: the default provider of the config, or the
/// first one of an extension that has an entry in the config, or is managed and not hidden.
fn default_model(
    installed: &super::extensions::Installed,
    config: &ProviderConfig,
) -> Option<ModelPin> {
    let usable = |id: &&str| {
        let declared = installed.provider(id);
        declared.is_some_and(|row| {
            row.is_managed == Some(true) && !super::providers::project::is_hidden(row)
        }) || config.providers.iter().any(|entry| entry.id == *id)
    };
    let defaults = &config.default_models;
    let provider = defaults
        .default_provider
        .as_deref()
        .or_else(|| installed.provider_ids().find(usable))?;
    let preset = installed.provider(provider)?.preset.as_ref();
    let model = defaults
        .default_model
        .clone()
        .or_else(|| preset?.default_models.as_ref()?.first().cloned())?;
    Some(ModelPin {
        provider: provider.into(),
        model,
    })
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
        format!(
            "Session runtime is not available: {}",
            crate::json_text(&id)
        ),
    )
    .detail(|error| error.runtime_id = Some(id.into()))
}

const fn persistence(state: &package::State) -> RuntimeDescriptorPersistence {
    match state {
        package::State::Stored { .. } => RuntimeDescriptorPersistence::Persistent,
        package::State::Ephemeral { .. } => RuntimeDescriptorPersistence::Ephemeral,
    }
}

/// The session setting `bash` of each session, kept until the configuration changes.
#[derive(Default)]
struct ShellStates {
    admission: Lock<vis_config::settings::ShellSwitch>,
    rows: Lock<BTreeMap<String, (u64, bool)>>,
}

impl ShellStates {
    /// The kept value for this configuration generation, if the session has one.
    fn kept(&self, sid: &str, generation: u64) -> Option<bool> {
        self.rows
            .lock()
            .get(sid)
            .filter(|(kept, _)| *kept == generation)
            .map(|(_, value)| *value)
    }

    fn keep(&self, sid: &str, generation: u64, value: bool) {
        self.rows.lock().insert(sid.into(), (generation, value));
    }
}

impl Installed {
    /// Whether the session setting `bash` lets the model run shell commands.
    /// Prompt rendering keeps this until the next write. Worker admission reads it again.
    async fn shell_on(&self, sid: &str) -> bool {
        let generation = crate::host::prompt_watch::generation();
        if let Some(value) = self.shell_states.kept(sid, generation) {
            return value;
        }
        let gateway = self.gateway.lock().clone();
        let value = read_shell_on(&gateway, sid).await;
        self.shell_states.keep(sid, generation, value);
        value
    }
}

async fn read_shell_on(gateway: &Weak<vis_gateway_core::Gateway>, sid: &str) -> bool {
    let Some(gateway) = gateway.upgrade() else {
        return true;
    };
    vis_gateway_core::session_setting(&gateway, sid, "bash")
        .await
        .ok()
        .and_then(|value| value.as_bool())
        .unwrap_or(true)
}

fn package_tool(
    desc: &Descriptor,
    shell_on: bool,
    root: Option<&str>,
) -> Option<(ToolDefinition, String, String, prompt::Runtime)> {
    let session = desc.session.as_ref()?;
    let tool = &session.tool;
    let core = bindings::core_rules(&session.prompts.core);
    let home = vis_contract::env::home();
    let session_root = root.map_or_else(String::new, |root| {
        crate::store::context::home_relative(Path::new(root), home.as_deref())
    });
    let prompt = prompt::Runtime {
        id: desc.id.clone(),
        display_name: desc.display_name.clone(),
        tool_name: tool.name.clone(),
        core,
        sandbox_tag: "sandbox-shims".into(),
        sandbox_body: sandbox_rules::render(
            &session.prompts.capabilities,
            sandbox_rules::Facts {
                shell_on,
                session_root: &session_root,
            },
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
                    project: value
                        .guides
                        .as_ref()
                        .and_then(|g| g.project.as_ref())
                        .map(|g| prompt::ProjectGuide {
                            separator: g.separator.clone(),
                            example: g.example.clone(),
                            usage: g.usage.clone(),
                        }),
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
        schema: source_schema(&key),
    };
    Some((definition, key, desc.language.clone(), prompt))
}

/// The schema of a tool that takes one text with the name `key`.
pub(crate) fn source_schema(key: &str) -> Value {
    #[derive(Serialize)]
    struct Schema<'a> {
        r#type: &'static str,
        properties: BTreeMap<&'a str, Text>,
        required: [&'a str; 1],
        #[serde(rename = "additionalProperties")]
        additional_properties: bool,
    }
    #[derive(Serialize)]
    struct Text {
        r#type: &'static str,
    }
    json!(Schema {
        r#type: "object",
        properties: BTreeMap::from([(key, Text { r#type: "string" })]),
        required: [key],
        additional_properties: false,
    })
}

/// The jail resources of the running gateway bundle.
#[cfg(unix)]
pub(crate) fn gateway_resources() -> io::Result<PathBuf> {
    let exe = env::current_exe()?;
    bundle_resources(exe.parent().unwrap_or(&exe))
}

pub(super) fn bundle_resources(bundle: &Path) -> io::Result<PathBuf> {
    let path = Var::GatewayResources.path().unwrap_or_else(|| {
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
    stage_versions(bundle, home, id, false)
}

/// Stage like [`stage_bundled`] and also replace a version whose files differ from
/// the bundle. The version does not change with each SDK change, and an old SDK
/// does not fit a new gateway. The next review then approves the files of the bundle.
/// The caller holds the store lock, so nobody uses it.
fn refresh_bundled(bundle: &Path, home: &Path, id: &str) -> io::Result<bool> {
    let replace = !managed::overrides(&home.join("runtimes"), id);
    stage_versions(bundle, home, id, replace)
}

fn stage_versions(bundle: &Path, home: &Path, id: &str, replace: bool) -> io::Result<bool> {
    let source = bundle.join("runtimes").join(id);
    if !package::valid_id(id) || !source.is_dir() {
        return Ok(false);
    }
    let store = home.join("runtimes");
    let parent = store.join(id);
    let mut staged = false;
    for entry in fs::read_dir(&source)? {
        let entry = entry?;
        if !entry.file_type()?.is_dir() || !entry.path().join("vis-runtime.json").is_file() {
            continue;
        }
        let destination = parent.join(entry.file_name());
        let is_old = destination.exists();
        let is_current = is_old && (!replace || same_tree(&entry.path(), &destination)?);
        if replace && is_current {
            forget_review(&store, id, &entry.file_name().to_string_lossy())?;
        }
        if is_current {
            continue;
        }
        fs::DirBuilder::new()
            .recursive(true)
            .mode(0o700)
            .create(&parent)?;
        let stage = NativeRandom
            .uuid()
            .ok_or_else(|| io::Error::other("Cannot make a staging name."))?;
        let scratch = parent.join(format!(".stage-{stage}"));
        let result = copy_tree(&entry.path(), &scratch)
            .and_then(|()| swap_in(&scratch, &destination, is_old));
        if result.is_err() {
            let _ = fs::remove_dir_all(&scratch);
        }
        result?;
        if replace {
            forget_review(&store, id, &entry.file_name().to_string_lossy())?;
        }
        staged = true;
    }
    Ok(staged)
}

/// Move `scratch` to `destination`. An old tree is set aside first and comes back if the move fails.
fn swap_in(scratch: &Path, destination: &Path, is_old: bool) -> io::Result<()> {
    let old = if is_old {
        store_cleanup::tombstone(destination)?
    } else {
        None
    };
    let moved = fs::rename(scratch, destination);
    let Some(old) = old else {
        return moved;
    };
    if moved.is_err() {
        fs::rename(&old, destination)?;
    } else if let Err(error) = fs::remove_dir_all(&old) {
        glog!(
            "Cannot remove the replaced runtime {}: {error}",
            old.display()
        );
    }
    moved
}

/// True when `to` holds the files of `from` with the same bytes, and no other files.
/// The review of a package counts each file.
fn same_tree(from: &Path, to: &Path) -> io::Result<bool> {
    if fs::read_dir(from)?.count() != fs::read_dir(to)?.count() {
        return Ok(false);
    }
    for entry in fs::read_dir(from)? {
        let entry = entry?;
        let (source, target) = (entry.path(), to.join(entry.file_name()));
        let same = if entry.file_type()?.is_dir() {
            target.is_dir() && same_tree(&source, &target)?
        } else {
            target.is_file()
                && fs::metadata(&target)?.len() == entry.metadata()?.len()
                && fs::read(&source)? == fs::read(&target)?
        };
        if !same {
            return Ok(false);
        }
    }
    Ok(true)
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

fn discover_at_startup(
    home: &Path,
) -> (
    Vec<Package>,
    Result<PathBuf, String>,
    Option<store_cleanup::Locked>,
) {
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
    // Do not choose while an installation is half done.
    let installer = store_cleanup::installing(home);
    let (packages, resources) = discover(home);
    drop(installer);
    (packages, resources, Some(locked))
}

/// The extensions that the next block of a turn uses. A reload ends them all after
/// the running block: hooks, tools and workers. The turn then takes the new ones as one unit.
#[derive(Clone, Default)]
struct TurnScope {
    catalog: Option<Arc<extension_scope::Catalog>>,
    extensions: Arc<super::extensions::Installed>,
    owner: AttachmentOwner,
    /// The first load failed. The next block tries again.
    missing: bool,
}

impl TurnScope {
    fn new(catalog: Arc<extension_scope::Catalog>) -> Self {
        Self {
            extensions: catalog.workers.clone(),
            owner: catalog.attachments.clone(),
            catalog: Some(catalog),
            missing: false,
        }
    }
}

pub(super) struct LazyWorker {
    host: Weak<Installed>,
    sources: ConfigSources,
    scope: Lock<TurnScope>,
    /// What a reload changed. The next block result tells the model.
    notice: Lock<Option<String>>,
    store: NativeStore,
    home: PathBuf,
    configuration: Configuration,
    facts: SessionFacts,
    package: Arc<Package>,
    resources: PathBuf,
    tool_name: String,
    worker: Mutex<Option<retained::Worker>>,
    lease: retained::Lease,
    prior: Lock<Option<retained::Entry>>,
    gateway: Weak<vis_gateway_core::Gateway>,
    activation: String,
    turn_id: Option<String>,
    live_turn: bool,
    position: Option<u64>,
    automation: bool,
    session_context: Lock<SessionContext>,
    shell_context: vis_tools::native::ShellContext,
    live: Arc<crate::turns::LiveCapabilities>,
    audit: Arc<crate::turns::FoldAudit>,
    folds: Arc<vis_engine::fold::Ledger>,
    block_folds: Arc<crate::store::folds::BlockFolds>,
    /// The model of the turn, for an MCP sampling request.
    sampling: Option<Arc<super::mcp::SamplingModel>>,
    skills: vis_tools::native::SkillGate,
}

impl Drop for LazyWorker {
    fn drop(&mut self) {
        let entry = if let Some(mut worker) = self.worker.get_mut().take() {
            if let Some(saved) = &mut worker.continuity {
                saved.capabilities.clone_from(&self.live.lock());
            }
            worker.retire()
        } else {
            self.prior.get_mut().take()
        };
        let Some(entry) = entry else {
            return;
        };
        let stale = project_work::hand_over(|| self.park(entry));
        if stale.is_none() {
            self.lease.arm();
        }
    }
}

impl LazyWorker {
    /// Put a worker back into the idle pool. After a fence it is stale and comes back.
    fn park(&self, entry: retained::Entry) -> Option<retained::Entry> {
        if !project_work::current(&self.facts) {
            return Some(entry);
        }
        self.lease.park(entry);
        None
    }
}

impl Tools for LazyWorker {
    fn preflight(&self, call: &Invocation) -> Option<String> {
        (call.run.session_id != self.facts.session.id || call.call.name != self.tool_name)
            .then(|| "This tool cannot run in this session.".into())
    }
    fn cancelled_activity(&self, run: &Run, iteration: u64, index: u64) -> Option<Projection> {
        self.extensions().cancelled_activity(run, iteration, index)
    }
    fn run(&self, call: Invocation) -> BoxFuture<'_, ToolResult> {
        self.evaluate(call, None)
    }

    fn run_cancellable<'a>(
        &'a self,
        call: Invocation,
        cancel: &'a Cancel,
    ) -> BoxFuture<'a, Option<ToolResult>> {
        Box::pin(async move {
            let interrupt = EvalInterrupt::default();
            let mut run = self.evaluate(call, Some(&interrupt));
            if let Some(result) = cancel.race(&mut run).await {
                return Some(result);
            }
            // Keep the invocation and activation alive for the peer's unwind fence.
            // Keep a finished block's result even when its checkpoint is cancelled.
            if cancel.parking() || !interrupt.send() {
                // Close the invocation before waiting for its detached saves.
                drop(run);
                drop(crate::store::folds::publication(&self.folds).await);
                // The block finished. Only its `after` hooks were cancelled.
                let finished = interrupt.finished.take();
                return finished.filter(|_| !cancel.parking());
            }
            let settled = interrupt.settled.load(Ordering::SeqCst);
            let result = run.await;
            Some(if settled {
                result
            } else {
                // The error is only the interrupt itself. The output tells what the block did.
                ToolResult {
                    stdout: result.stdout,
                    unfinished: Some(Unfinished::Interrupted),
                    ..ToolResult::default()
                }
            })
        })
    }
}

async fn take_folds(
    ledger: &Arc<vis_engine::fold::Ledger>,
    block: &crate::store::folds::BlockFolds,
) -> (u64, Option<std::ops::Range<usize>>) {
    let _guard = crate::store::folds::publication(ledger).await;
    block.take()
}

#[cfg(test)]
#[tokio::test]
async fn settlement_counts_only_committed_folds_after_callback_cancellation() {
    async {
        let ledger = Arc::new(vis_engine::fold::Ledger::default());
        let block = Arc::new(crate::store::folds::BlockFolds::default());
        for commit in [true, false] {
            let (release, wait) = tokio::sync::oneshot::channel();
            let guard = crate::store::folds::publication(&ledger).await;
            let reply = guard.publish(Some(block.issued(Some(4..9))), async move {
                wait.await.unwrap();
                let intent = vis_engine::fold::Intent {
                    compaction: None,
                    issued_turn: 2,
                    issued_iteration: Some(1),
                    turns: [1].into(),
                    scopes: Default::default(),
                    gist: None,
                };
                let snapshot = vis_engine::fold::FoldSnapshot::new(1, vec![intent]);
                commit.then_some((String::new(), snapshot)).ok_or(())
            });
            drop(reply);
            let mut settlement = Box::pin(take_folds(&ledger, &block));
            tokio::select! {
                biased;
                _ = &mut settlement => panic!("settled with a save in flight"),
                () = std::future::ready(()) => {}
            }
            release.send(()).unwrap();
            assert_eq!(
                settlement.await,
                (u64::from(commit), commit.then_some(4..9))
            );
            assert_eq!(ledger.revision(), 1);
            assert_eq!(ledger.snapshot().intents().len(), 1);
            assert_eq!(take_folds(&ledger, &block).await, (0, None));
        }
    }
    .await;
}

#[derive(Default)]
struct EvalInterrupt {
    sent: AtomicBool,
    settled: AtomicBool,
    /// The result of a block whose `after` hooks still run.
    finished: Lock<Option<ToolResult>>,
    #[cfg(any(target_os = "macos", target_os = "linux", windows))]
    capture_cancel: tokio::sync::Notify,
    #[cfg(any(target_os = "macos", target_os = "linux", windows))]
    peer: Lock<Option<Arc<session_peer::live::Peer>>>,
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
        self.sent.load(Ordering::SeqCst)
    }

    fn send(&self) -> bool {
        #[cfg(any(target_os = "macos", target_os = "linux", windows))]
        if let Some(peer) = self.peer.take() {
            self.sent.store(true, Ordering::SeqCst);
            if self.settled.load(Ordering::SeqCst) {
                self.capture_cancel.notify_one();
            } else {
                peer.interrupt();
            }
            return true;
        }
        false
    }
}

impl LazyWorker {
    fn extensions(&self) -> Arc<super::extensions::Installed> {
        self.scope.lock().extensions.clone()
    }

    fn attachment_owner(&self) -> AttachmentOwner {
        self.scope.lock().owner.clone()
    }

    fn is_scope_closed(&self) -> bool {
        let scope = self.scope.lock();
        let catalog = scope.catalog.as_ref();
        scope.missing || catalog.is_some_and(|catalog| catalog.is_closed())
    }

    /// Close the views of the extensions that stopped with this block.
    fn close_retired_views(&self) {
        if !self.is_scope_closed() {
            return;
        }
        if let Some(gw) = self.gateway.upgrade() {
            let sid = self.facts.session.id.clone();
            crate::server::spawn(Box::pin(async move {
                gw.views().retire_extension_views(&gw, Some(&sid)).await;
            }));
        }
    }

    /// Take the new extensions after a reload closed the ones this turn holds.
    /// Old hooks, tools and workers go as one unit. The load checks each approval
    /// again. The session worker keeps its values and shells and gets the new tools.
    /// Returns false when the turn has no live scope.
    async fn renew_scope(&self, slot: &mut Option<retained::Worker>) -> bool {
        if !self.is_scope_closed() {
            return true;
        }
        // Never load extensions again for a session that closed or moved.
        let Some(host) = self.host.upgrade().filter(|_| !self.lease.released()) else {
            return false;
        };
        let next = host
            .turn_catalog(&self.facts, self.sources, self.package.clone())
            .await;
        let catalog = match next {
            Ok(catalog) => catalog,
            Err(error) => {
                glog!(session = self.facts.session.id; "Cannot load the plugins after a reload: {error}");
                return false;
            }
        };
        let failed = catalog.failed.iter().map(|failure| {
            let file = failure.file.as_ref().map(|file| file.display().to_string());
            let name = failure.extension.clone().or(file);
            name.unwrap_or_else(|| "a plugin".into())
        });
        let failed: Vec<_> = failed.collect();
        let scope = TurnScope::new(catalog);
        let (mut bindings, help) = self.bindings(&scope).await;
        let notice = reload_notice(&self.extensions(), &scope.extensions, &failed);
        // No await from here: a cancel must not leave the scope without the tools of the
        // worker. The caller holds the worker slot, so no other task sees them apart.
        self.scope.replace(scope);
        if notice.is_some() {
            self.notice.replace(notice);
        }
        if let Some(worker) = slot {
            let link = worker.link.clone();
            bindings.handles = link.handles;
            bindings.mcp_roots = link.mcp_roots;
            link.mcp_help.set(help);
            let declarations = catalog::Declarations::capture(&bindings, None);
            if let Some(saved) = &mut worker.continuity {
                saved.key.declarations.clone_from(&declarations);
            }
            let bound = match &worker.peer {
                Some(live) => live.peer.bind(self, bindings, declarations, link.shell),
                None => Err(io::Error::other("Missing session peer.")),
            };
            if let Err(error) = bound {
                glog!(session = self.facts.session.id; "Cannot bind the reloaded plugins: {error}");
                *slot = None;
                self.live.replace(None);
            }
        }
        true
    }

    /// Start the session worker while the model writes its first reply, so the
    /// first tool call does not wait for the start. The tool call takes the same
    /// slot: it waits for a start in progress, and it starts the worker again
    /// when this start failed.
    fn prestart(self: &Arc<Self>) {
        let lazy = Arc::downgrade(self);
        crate::server::spawn(Box::pin(async move {
            let Some(lazy) = lazy.upgrade() else { return };
            let mut slot = lazy.worker.lock().await;
            if slot.is_some() {
                return;
            }
            let Ok((_, config, shell_on)) = lazy.block_inputs().await else {
                return;
            };
            lazy.live.replace(None);
            match lazy.timed_start("prestart", config, shell_on).await {
                Ok(worker) => *slot = Some(worker),
                Err(error) => lazy.log_start_failure("prestart", &error),
            }
        }));
    }

    /// Start the worker and log a slow start. In the `evaluate` phase a block waits for it.
    async fn timed_start(
        &self,
        phase: &str,
        config: Config,
        shell_on: bool,
    ) -> io::Result<retained::Worker> {
        let begun = Instant::now();
        let started = self.start(config, shell_on).await;
        let took = begun.elapsed().as_millis();
        if took >= 500 {
            glog!(session = self.facts.session.id; "The worker start took {took} ms: phase={phase}");
        }
        started
    }

    fn log_start_failure(&self, phase: &str, error: &io::Error) {
        let session = &self.facts.session;
        glog!(session = session.id; "Cannot start the confined worker: phase={phase} runtime={} root={:?} {error}", session.runtime_id, self.facts.root);
    }

    /// Put the values of the secret markers in the source of `call` back.
    async fn restore_secrets(&self, call: &mut Invocation) -> Result<(), String> {
        if !super::callbacks::secrets::has_marker(&call.source) {
            return Ok(());
        }
        let Some(gw) = self.gateway.upgrade() else {
            return Ok(());
        };
        let sid = call.run.session_id.clone();
        call.source =
            super::callbacks::secrets::restore(&gw, &sid, &call.source, "block", None).await?;
        Ok(())
    }

    /// The start failure that the user of this session can read.
    fn start_refusal(&self, error: &io::Error) -> ToolResult {
        let failure = worker_start_failure(error);
        if self.facts.is_member() {
            unnamed_failure(failure)
        } else {
            failure
        }
    }

    async fn evaluation_worker<'a>(
        &self,
        slot: &'a mut Option<retained::Worker>,
        call: &Invocation,
    ) -> Result<&'a mut retained::Worker, Box<ToolResult>> {
        let Ok((inputs, config, shell_on)) = self.block_inputs().await else {
            self.prior.replace(None);
            *slot = None;
            return Err(Box::new(failed("Cannot load the session settings.".into())));
        };
        if slot
            .as_ref()
            .is_none_or(|worker| worker.is_stopped() || worker.link.shell != shell_on)
        {
            *slot = None;
            self.live.replace(None);
            match self.timed_start("evaluate", config, shell_on).await {
                Ok(worker) => *slot = Some(worker),
                Err(error) => {
                    self.log_start_failure("evaluate", &error);
                    return Err(Box::new(self.start_refusal(&error)));
                }
            }
        }
        let worker = slot
            .as_mut()
            .ok_or_else(|| Box::new(failed("Session worker is unavailable.".into())))?;
        worker.saved = false;
        if let Err(error) = self
            .refresh_session_context(worker, call, inputs.agent.as_ref())
            .await
        {
            glog!(session = self.facts.session.id; "Cannot bind the session context: {error}");
            *slot = None;
            self.live.replace(None);
            return Err(Box::new(bind_failure(&error)));
        }
        slot.as_mut()
            .ok_or_else(|| Box::new(failed("Session worker is unavailable.".into())))
    }

    /// Take the newest extensions, hold them for the whole block and run its `before`
    /// hooks. A reload does not wait, but the held workers live on next to the new ones,
    /// so the block ends on the code it started with.
    async fn admit(
        &self,
        slot: &mut Option<retained::Worker>,
        call: &Invocation,
    ) -> Result<Admitted, Box<ToolResult>> {
        let op = call.call.name.clone();
        for _ in 0..RENEW_LIMIT {
            let live = self.renew_scope(slot).await;
            let extensions = self.extensions();
            let hold = extensions.hold();
            self.evaluation_worker(slot, call).await?;
            if !live {
                if extensions.guards(&op) {
                    return Err(Box::new(failed(GUARD_LOST.into())));
                }
                // An `after` hook can still hold the old workers. This block is a
                // later one and must not call them.
                extensions.stop();
                return Ok(Admitted {
                    op,
                    hook: None,
                    hold,
                });
            }
            let hook = extensions.has_op_hooks(&op).then(|| hook_payload(call));
            if let Some(payload) = &hook
                && let Some(reason) = extensions.before_op(&op, payload).await
            {
                return Err(Box::new(failed(reason)));
            }
            // A reload before the hold, or a closed session, stopped the workers.
            if !extensions.is_revoked() {
                return Ok(Admitted { op, hook, hold });
            }
        }
        Err(Box::new(failed(RELOAD_BUSY.into())))
    }

    async fn prepare_evaluation(
        &self,
        slot: &mut Option<retained::Worker>,
        call: &mut Invocation,
    ) -> Result<Admitted, Box<ToolResult>> {
        let admitted = self.admit(slot, call).await?;
        // A model writes markers, never values: the block runs with the values back,
        // after the hooks saw the markers. Values go only into a jailed worker; a
        // secret with a host list keeps its marker, since a block reaches any host.
        if let Err(error) = self.restore_secrets(call).await {
            return Err(Box::new(failed(error)));
        }
        // A dropped evaluation may have left a save in flight.
        take_folds(&self.folds, &self.block_folds).await;
        // A kept worker does not see that the project of a member closed meanwhile.
        if let Err(error) = check_open_project(&self.store, self.facts.binding()).await {
            *slot = None;
            self.live.replace(None);
            self.prior.replace(None);
            return Err(Box::new(failed(error.to_string())));
        }
        Ok(admitted)
    }

    async fn run_evaluation(
        &self,
        worker: &mut retained::Worker,
        call: Invocation,
        interrupt: Option<&EvalInterrupt>,
    ) -> (ToolResult, bool) {
        if let Some(interrupt) = interrupt {
            interrupt.bind(worker);
        }
        let extensions = self.extensions();
        let mut result = worker
            .run_with_activity(call, |view| Box::pin(extensions.native_activity(view)))
            .await;
        if let Some(interrupt) = interrupt {
            interrupt.settled.store(true, Ordering::SeqCst);
        }
        #[cfg(any(target_os = "macos", target_os = "linux", windows))]
        let capture_cancel = interrupt
            .filter(|interrupt| !interrupt.sent.load(Ordering::SeqCst))
            .map(|interrupt| &interrupt.capture_cancel);
        #[cfg(any(target_os = "macos", target_os = "linux", windows))]
        let retire_peer = self.settle_peer(worker, &mut result, capture_cancel).await;
        #[cfg(not(any(target_os = "macos", target_os = "linux", windows)))]
        let retire_peer = false;
        (result, retire_peer)
    }

    fn evaluate<'a>(
        &'a self,
        mut call: Invocation,
        interrupt: Option<&'a EvalInterrupt>,
    ) -> BoxFuture<'a, ToolResult> {
        Box::pin(async move {
            if let Some(error) = self.preflight(&call) {
                return failed(error);
            }
            let mut slot = self.worker.lock().await;
            let has_secrets = super::callbacks::secrets::has_marker(&call.source);
            let Admitted { op, mut hook, hold } =
                match self.prepare_evaluation(&mut slot, &mut call).await {
                    Ok(prepared) => prepared,
                    Err(result) => return *result,
                };
            let Some(worker) = slot.as_mut() else {
                return failed("Session worker is unavailable.".into());
            };
            let attachments = self.attachment_owner();
            // After a reload the worker and the new extensions have different owners.
            let own = worker.link.owner.clone();
            let owner = (own.begin(&call), attachments.begin(&call));
            #[cfg(any(target_os = "macos", target_os = "linux", windows))]
            if let Some(peer) = worker.peer.as_mut()
                && let Err(error) = peer.before_eval()
            {
                glog!(session = self.facts.session.id; "Cannot begin a session checkpoint: {error}");
                *slot = None;
                self.live.replace(None);
                return failed("Cannot start a block in this session peer.".into());
            }
            let (mut result, retire_peer) = self.run_evaluation(worker, call, interrupt).await;
            let (count, span) = take_folds(&self.folds, &self.block_folds).await;
            result.fold_count = count;
            if !has_secrets
                && !result.is_repaired
                && !result.fatal
                && !result.is_timeout
                && result.error.is_none()
            {
                result.fold_span = span;
            }
            if interrupt.is_some_and(EvalInterrupt::unbind) {
                hook = None;
            }
            if let Some(payload) = &mut hook {
                hook_result(payload, &result);
            }
            self.extensions().finish_activity(&mut result.activity);
            drop(owner);
            if retire_peer || !result.fatal && worker.is_stopped() {
                // The worker is no longer safe to reuse, but the block already settled.
                *slot = None;
                self.live.replace(None);
            } else if result.fatal {
                self.live.replace(None);
            } else {
                worker.saved = true;
            }
            if let Some(payload) = &hook {
                if let Some(interrupt) = interrupt {
                    interrupt.finished.replace(Some(result.clone()));
                }
                // A cancelled tool stops its worker for good. Only then do these
                // hooks need new extensions.
                if !self.extensions().is_revoked() || self.renew_scope(&mut slot).await {
                    let extensions = self.extensions();
                    let _hold = extensions.hold();
                    extensions.after_op(&op, payload).await;
                }
            }
            drop(hold);
            self.close_retired_views();
            if let Some(notice) = self.notice.take() {
                append_note(&mut result, &notice);
            }
            result
        })
    }
}

/// A block that its `before` hooks let through.
struct Admitted {
    op: String,
    hook: Option<Object>,
    hold: super::extensions::Hold,
}

/// How often one block takes new extensions before it gives up.
const RENEW_LIMIT: usize = 4;
const GUARD_LOST: &str = "The block did not run. Its plugin hooks stopped and Vis could not load them again. Fix the plugins, run /reload, and try again.";
const RELOAD_BUSY: &str =
    "The block did not run, because the plugins reloaded several times. Try again.";

/// Tell the model which tools a reload added or removed, and what did not load.
fn reload_notice(
    old: &super::extensions::Installed,
    new: &super::extensions::Installed,
    failed: &[String],
) -> Option<String> {
    use std::collections::BTreeSet;
    let names = |scope: &super::extensions::Installed| -> BTreeSet<String> {
        scope.declarations().map(|row| row.tool).collect()
    };
    let (old, new) = (names(old), names(new));
    let mut parts = Vec::new();
    for (label, rows) in [
        ("New tools", new.difference(&old).cloned().collect()),
        ("Removed tools", old.difference(&new).cloned().collect()),
        ("Not loaded", failed.to_vec()),
    ] {
        if !rows.is_empty() {
            parts.push(format!("{label}: {}.", rows.join(", ")));
        }
    }
    (!parts.is_empty()).then(|| format!("Note: The plugins reloaded. {}", parts.join(" ")))
}

fn append_note(result: &mut ToolResult, note: &str) {
    let text = result.replay_text();
    let separator = if text.is_empty() { "" } else { "\n\n" };
    result.model_text = Some(format!("{text}{separator}{note}"));
}

/// Milliseconds since the Unix epoch, as the hook payload of the extension host gives them.
fn epoch_ms() -> u64 {
    std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map_or(0, |elapsed| {
            u64::try_from(elapsed.as_millis()).unwrap_or(u64::MAX)
        })
}

/// The part of the `after` hook payload that the `before` payload does not have.
#[derive(Serialize)]
struct HookEnd<'a> {
    /// Null when the runtime did not answer.
    result: Option<HookOutput<'a>>,
    ended_at: u64,
}

#[derive(Serialize)]
struct HookOutput<'a> {
    output: Option<&'a str>,
    error: Option<&'a str>,
}

/// Add the result of the operation to the `after` hook payload.
fn hook_result(payload: &mut Object, result: &ToolResult) {
    let output = HookOutput {
        output: result.stdout.as_deref(),
        error: result.error.as_deref(),
    };
    payload.extend(open::fields_of(HookEnd {
        result: (!result.fatal).then_some(output),
        ended_at: epoch_ms(),
    }));
}

#[derive(Serialize)]
struct HookStart<'a> {
    op: &'a str,
    args: [&'a str; 1],
    session_id: &'a str,
    iteration: u64,
    call_id: &'a str,
    started_at: u64,
}

/// The `before` payload of an operation hook: the operation, its arguments and
/// the call identity (`extension-host.json#/$defs/hook_payload`).
fn hook_payload(call: &Invocation) -> Object {
    open::fields_of(HookStart {
        op: &call.call.name,
        args: [&call.source],
        session_id: &call.run.session_id,
        iteration: call.iteration,
        call_id: &call.call.id,
        started_at: epoch_ms(),
    })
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
        crate::runtime_dir::logs(home)
            .join(crate::client::utc_date(now))
            .join(format!("runtime-{id}")),
    )
}

/// The requests that the next step after `iteration` must answer.
fn due(pending: Vec<vis_store::OpenRequest>, iteration: u64) -> Vec<DueReply> {
    let due_iteration = iteration.saturating_add(1);
    let rows = pending.into_iter().map(|request| DueReply {
        entry_id: request.entry_id.cast_unsigned(),
        thread_id: request.thread_id.cast_unsigned(),
        author_session_id: request.author_session_id,
        due_iteration,
    });
    rows.collect()
}

/// The settings of the runtime `id` in a configuration. A runtime names its own keys.
fn runtime_settings(raw: &Value, id: &str) -> Object {
    #[derive(Default, Deserialize)]
    #[serde(default)]
    struct Settings {
        #[serde(deserialize_with = "foreign::object")]
        runtime_settings: Object,
    }
    let Settings {
        mut runtime_settings,
    } = foreign::view(raw);
    runtime_settings
        .get_mut(id)
        .and_then(Value::as_object_mut)
        .map(std::mem::take)
        .unwrap_or_default()
}

/// The limits of a worker with the boolean settings of its runtime. Other values can hold
/// credentials or host paths, so they stay in the host.
pub(crate) fn hello_limits(raw: &Value, runtime: &str) -> HelloLimits {
    let settings = runtime_settings(raw, runtime).into_iter();
    let settings: BTreeMap<_, _> = settings
        .filter_map(|(name, value)| Some((name, value.as_bool()?)))
        .collect();
    HelloLimits {
        settings: Some(settings).filter(|settings| !settings.is_empty()),
        ..HelloLimits::default()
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
    append_note(result, &format!("Warning: {warning}"));
}

#[cfg(any(target_os = "macos", target_os = "linux", windows))]
fn settle_notice(
    result: &mut ToolResult,
    checkpoint_failed: bool,
    retire: bool,
    interrupted: bool,
) -> Option<(&'static str, &'static str)> {
    if checkpoint_failed {
        let warning = if retire {
            CHECKPOINT_RESTART_WARNING
        } else {
            CHECKPOINT_WARNING
        };
        checkpoint_failure(result, warning);
        return None;
    }
    (retire && interrupted).then_some(("runtime-interrupt", INTERRUPT_RESTART_WARNING))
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

#[cfg(all(test, any(target_os = "macos", target_os = "linux", windows)))]
#[test]
fn checkpoint_failures_only_inform_the_model() {
    for retire in [false, true] {
        let mut result = ToolResult::default();
        assert_eq!(settle_notice(&mut result, true, retire, false), None);
        assert!(result.replay_text().contains("checkpoint did not advance"));
    }
    assert_eq!(
        settle_notice(&mut ToolResult::default(), false, true, true),
        Some(("runtime-interrupt", INTERRUPT_RESTART_WARNING))
    );
}

fn bind_failure(error: &io::Error) -> ToolResult {
    // Host errors can include private paths or context. Keep the detail in the log.
    let cause = bind_cause(error);
    failed(format!(
        "Cannot bind the session context: {cause}. The block did not run. The runtime stopped. The next block starts from the last checkpoint, if any."
    ))
}

fn bind_cause(error: &io::Error) -> String {
    #[cfg(any(target_os = "macos", target_os = "linux", windows))]
    {
        use vis_tools::worker::host::session_peer::supervise::SessionError;
        if let Some(peer) = error
            .get_ref()
            .and_then(|e| e.downcast_ref::<SessionError>())
        {
            return match peer {
                SessionError::Io(e) => e.kind().to_string(),
                SessionError::Lost(_) => "runtime connection lost".into(),
                SessionError::Busy => "runtime busy".into(),
                SessionError::Peer(_) => "runtime rejected the context".into(),
            };
        }
    }
    error.kind().to_string()
}

#[test]
fn bind_failure_names_the_reset_without_exposing_host_details() {
    let error = io::Error::new(io::ErrorKind::TimedOut, "private host details");
    let report = bind_failure(&error).replay_text();
    assert!(report.contains("timed out"));
    assert!(report.contains("did not run"));
    assert!(report.contains("checkpoint"));
    assert!(!report.contains("private host details"));
    use vis_tools::worker::host::session_peer::supervise::SessionError;
    let error = io::Error::other(SessionError::Lost("private host details".into()));
    assert_eq!(bind_cause(&error), "runtime connection lost");
}

fn failed(error: String) -> ToolResult {
    ToolResult {
        error: Some(error),
        ..Default::default()
    }
}

#[cold]
#[inline(never)]
fn start_fault(phase: &'static str, fault: Fault) -> io::Error {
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

/// The cause can name paths of this machine, so a member reads only the kind.
fn unnamed_failure(failure: ToolResult) -> ToolResult {
    ToolResult {
        error: Some("Cannot start the confined session worker.".into()),
        ..failure
    }
}

#[test]
fn a_member_reads_no_path_of_the_host_when_a_worker_does_not_start() {
    let cause = failed("Looked for rt-test at: /Users/alice/bin/rt-test.".into());
    let shown = unnamed_failure(ToolResult {
        fatal: true,
        ..cause
    });
    assert!(shown.fatal, "each later call would fail too");
    assert!(!shown.replay_text().contains("alice"));
}

/// End the turn when no later call can start a worker either.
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
    if error
        .get_ref()
        .is_some_and(|cause| cause.is::<ChangedPackage>())
    {
        return ToolResult {
            fatal: true,
            ..failed(format!("Cannot start the confined session worker. {error}"))
        };
    }
    #[cfg(all(
        target_os = "linux",
        any(target_arch = "aarch64", target_arch = "x86_64")
    ))]
    if error
        .get_ref()
        .is_some_and(|cause| cause.is::<vis_tools::jail::LinuxPolicyRefusal>())
    {
        return ToolResult {
            fatal: true,
            ..failed(error.to_string())
        };
    }
    let namespaces = if cfg!(target_os = "linux") {
        vis_tools::jail::userns::probe()
    } else {
        vis_tools::jail::userns::Namespaces::Available
    };
    start_failure(
        error,
        &namespaces,
        vis_tools::jail::userns::landlock_available(),
        &env::current_exe().unwrap_or_default(),
    )
}

fn start_failure(
    error: &io::Error,
    namespaces: &vis_tools::jail::userns::Namespaces,
    landlock: bool,
    exe: &Path,
) -> ToolResult {
    match vis_tools::jail::userns::diagnose(namespaces, landlock) {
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

async fn configure_public(
    lease: &retained::Lease,
    events: &vis_events::Hub,
    sid: &str,
    configure: impl Future<Output = io::Result<()>>,
    publish: impl FnOnce(),
) -> io::Result<()> {
    configure.await?;
    // Deletion clears the cache before the host releases the lease.
    if lease.current() && !events.attach_fenced(sid) {
        publish();
    }
    Ok(())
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
        if let Err(error) = &saved {
            glog!(session = self.facts.session.id; "Cannot save the session peer state: {error}");
        }
        if let Some((id, warning)) = settle_notice(result, saved.is_err(), retire, interrupted) {
            self.warn_runtime(id, warning).await;
        }
        retire
    }

    #[cfg(any(target_os = "macos", target_os = "linux", windows))]
    async fn warn_runtime(&self, id: &str, warning: &str) {
        let Some(gw) = self.gateway.upgrade() else {
            return;
        };
        let sid = &self.facts.session.id;
        let notice = Notification {
            notice_id: Some(id.to_owned()),
            ..Notification::new(warning.to_owned(), NoticeLevel::Warn, Reach::Session)
        };
        if let Some(notice) = gw.events().hold_notice(sid, notice)
            && let Err(error) = gw
                .services()
                .events
                .publish_view(
                    Some(sid),
                    gw.ports().clock.wall_ms(),
                    Payload::Notification(notice),
                    false,
                )
                .await
        {
            glog!(session = sid; "Cannot publish the session runtime warning: {error:?}");
        }
    }

    async fn refresh_session_context(
        &self,
        worker: &retained::Worker,
        call: &Invocation,
        child: Option<&Agent>,
    ) -> io::Result<()> {
        let Some(gw) = self.gateway.upgrade() else {
            return Ok(());
        };
        let sid = &self.facts.session.id;
        // The worker sets the project root. Sampling it does not depend on the
        // store snapshot, shell status or Council membership.
        let root = self
            .session_context
            .lock()
            .project_root()
            // The host does not look into the folder of a member.
            .filter(|_| !self.facts.is_member())
            .map(PathBuf::from);
        let (snapshot, _, environment, council) = tokio::join!(
            self.store.session_context(sid.clone()),
            self.shell_context.sample(sid),
            session_facts::environment(root),
            vis_gateway_core::council::scopes(&gw, sid),
        );
        let snapshot = snapshot.map_err(|error| io::Error::other(format!("{error:?}")))?;
        let mut data = snapshot
            .map(SessionContext::from_snapshot)
            .unwrap_or_default()
            .with_worker(&self.session_context.lock());
        data.set_shells(self.shell_context.current(sid));
        if let Some(position) = self.position {
            data.set_scope(position, call.iteration, call.index.saturating_add(1));
        }
        data.set_agent(
            !self.automation
                && vis_gateway_core::store::context::interactive(
                    &self.facts.session.channel,
                    child.is_some(),
                ),
            child,
        );
        if let Ok(council) = council {
            let pending = self
                .store
                .guest_council_replies(sid.clone(), self.activation.clone(), council.active())
                .await
                .map_err(|error| io::Error::other(format!("{error:?}")))?;
            data.set_council(council.spaces, due(pending, call.iteration));
        }
        let extensions = extension_scope::context_digest(self.scope.lock().catalog.as_deref());
        data.set_environment(
            Environment {
                extensions: Some(extensions),
                ..environment
            },
            session_facts::clock(ToolClock(Instant::now()).wall_ms()),
        );
        let facts = data.public_facts();
        let configure = worker.configure_context(data.runtime());
        if !self.live_turn {
            return configure.await;
        }
        configure_public(&self.lease, gw.events(), sid, configure, || {
            self.store.set_session_public(sid, facts);
        })
        .await
    }

    /// Check the actual store and file inputs before reusing a worker. Watcher
    /// events may arrive after the next block has already started.
    async fn block_inputs(&self) -> io::Result<(BlockInputs, Config, bool)> {
        let mut paths = self.configuration.paths.clone();
        // The files in the project of a member set nothing on this machine.
        let is_member = self.facts.is_member();
        paths.root = self.facts.root.clone().filter(|_| !is_member);
        let files = self.configuration.files.clone();
        let (inputs, config) = tokio::join!(
            self.store.block_inputs(self.facts.session.id.clone()),
            Config::read(files.clone(), paths.clone(), ConfigSources::default()),
        );
        let inputs = inputs.map_err(|error| io::Error::other(format!("{error:?}")))?;
        let config = config.map_err(io::Error::other)?;
        let sources = ConfigSources::from_saved(inputs.session.get(vis_config::SESSION_SOURCES));
        let scoped;
        let settings =
            if is_member || sources == ConfigSources::default() && inputs.root == paths.root {
                &config
            } else {
                paths.root.clone_from(&inputs.root);
                scoped = Config::read(files, paths, sources)
                    .await
                    .map_err(io::Error::other)?;
                &scoped
            };
        if let Some(gw) = self.gateway.upgrade() {
            if is_member {
                // Only the own secrets, so that an expired one goes away.
                gw.secrets().lock().refresh_jailed(&self.facts.session.id);
            } else {
                gw.set_secrets_redact(vis_gateway_core::secrets::redact_setting(
                    &settings.global_raw(),
                ));
                gw.secrets().lock().reset();
            }
        }
        let host = self
            .host
            .upgrade()
            .ok_or_else(|| io::Error::other("Session host stopped."))?;
        let shell_on = host
            .shell_states
            .admission
            .lock()
            .resolve(settings, &inputs.session)
            .ok_or_else(|| io::Error::other("Invalid bash setting."))?;
        Ok((inputs, config, shell_on))
    }

    /// The bindings of the session, and the help of MCP tools that the worker cannot hold.
    async fn bindings(
        &self,
        scope: &TurnScope,
    ) -> (super::callbacks::Bindings, Vec<super::mcp::Page>) {
        let mut bindings = super::callbacks::Bindings::default();
        let mut help = Vec::new();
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
            bindings.council = true;
            bindings.subagents = true;
            bindings.history = true;
            bindings.manual_history = (!self.live_turn).then(|| scope.owner.clone());
            bindings.goal = true;
            bindings.task_door = true;
            bindings.fold = Some(super::callbacks::FoldBinding {
                store: self.store.clone(),
                active: scope.owner.clone(),
                audit: Arc::clone(&self.audit),
                ledger: Arc::clone(&self.folds),
                block: Arc::clone(&self.block_folds),
            });
            bindings.mcp_sampling.clone_from(&self.sampling);
            bindings.installed = Some(scope.extensions.clone());
            if configured {
                let descriptor = self.package.descriptor();
                let language = interpreter::language(descriptor);
                let mut rows = bindings::with_session_services(bindings.declarations(), true);
                rows.extend(bindings::session_services(true));
                let bound = super::mcp::bindings::tool_bindings(
                    &gw.services().mcp,
                    &owners,
                    bound_roots(&rows),
                    language.session.as_ref(),
                    catalog::mcp_room(rows),
                )
                .await;
                bindings.mcp_tools = bound.tools;
                help = bound.pages;
                bindings.mcp = Some(owners);
            }
        } else {
            bindings.installed = Some(scope.extensions.clone());
        }
        (bindings, help)
    }

    /// True when this turn would start a worker with the same key.
    fn is_same_worker(
        &self,
        key: &retained::Key,
        interpreter: Option<&interpreter::WorkerIdentity>,
        declarations: &Arc<catalog::Declarations>,
        shell_on: bool,
    ) -> bool {
        key.runtime_id == self.facts.session.runtime_id
            && key.interpreter.as_ref() == interpreter
            && key.tool == self.tool_name
            && key.declarations.same_rows(declarations)
            && key.shell_on == shell_on
            && key.session_root.as_deref() == self.facts.root.as_deref()
    }

    /// The root and the policy of a kept worker, or nothing when its files or rights changed.
    async fn readmit(
        &self,
        key: &retained::Key,
        sandboxes: &Sandboxes,
    ) -> io::Result<Option<(PathBuf, Policy)>> {
        let root = self.facts.root.as_ref().map(PathBuf::from);
        let identity = self.store.has_identity();
        let (saved_root, state) = (key.root.clone(), self.home.clone());
        let sandboxes = sandboxes.clone();
        let admitted = crate::host::spawn_blocking(move || {
            let (state, home) = host_roots(&state)?;
            let root = root.map_or(Ok(saved_root), |root| session_root(&root))?;
            let policy = session_policy(&state, &home, &root, &sandboxes, identity)?;
            let inode = retained::inode(&root)?;
            Ok::<_, io::Error>((home, root, policy, inode))
        })
        .await
        .map_err(io::Error::other)?;
        Ok(admitted
            .ok()
            .filter(|(home, root, policy, inode)| {
                key.root_inode == Some(*inode)
                    && key.permits(home, root, policy)
                    && self.lease.current()
            })
            .map(|(_, root, policy, _)| (root, policy)))
    }

    async fn start(&self, config: Config, shell_on: bool) -> io::Result<retained::Worker> {
        check_open_project(&self.store, self.facts.binding()).await?;
        let sandboxes = config.sandboxes().map_err(io::Error::other)?;
        let raw = config.raw();
        let package = interpreter::bind_scope(self.package.clone(), &self.home).await?;
        #[cfg(feature = "identity-bootstrap")]
        if self.store.has_identity() || self.facts.is_member() {
            member::check_boot(&self.home, &package.boot_paths())?;
        }
        let interpreter = interpreter::worker_identity(&package);
        let resources = self.resources.clone();
        let home = self.home.clone();
        let root_dir = self.facts.root.as_ref().map(PathBuf::from);
        let identity = self.store.has_identity();
        let is_member = self.facts.is_member();
        let sid = self.facts.session.id.clone();
        let reviewed = self.package.clone();
        let store = self.home.join("runtimes");
        let review = crate::host::spawn_blocking(move || session_peer::review(&reviewed, &store));
        let scope = self.scope.lock().clone();
        let (mut bindings, help) = self.bindings(&scope).await;
        review.await.map_err(io::Error::other)??;
        let reusable = interpreter
            .as_ref()
            .is_none_or(interpreter::WorkerIdentity::reusable);
        let prior = self.prior.take();
        let saved = prior
            .as_ref()
            .and_then(|entry| entry.worker.continuity.as_ref());
        let declarations =
            catalog::Declarations::capture(&bindings, saved.map(|s| &s.key.declarations));
        if let Some(mut entry) = prior
            && reusable
            && entry.live()
            && let Some(saved) = entry.worker.continuity.as_mut()
            && self.is_same_worker(&saved.key, interpreter.as_ref(), &declarations, shell_on)
            && let Some((root, policy)) = self.readmit(&saved.key, &sandboxes).await?
        {
            let root_dir = self.facts.root.as_ref().map(|_| root.as_path());
            bindings.mcp_roots = super::mcp::session_roots(root_dir, &policy);
            let link = &mut entry.worker.link;
            bindings.handles = link.handles.clone();
            link.mcp_roots.clone_from(&bindings.mcp_roots);
            link.mcp_help.set(help);
            saved.key.declarations = Arc::clone(&declarations);
            self.session_context.replace(saved.context.clone());
            self.live.replace(saved.capabilities.take());
            if let Some(peer) = &entry.worker.peer {
                peer.peer.bind(self, bindings, declarations, shell_on)?;
            }
            return Ok(entry.worker);
        }
        let (jail, scope, authority, scratch, named_roots) =
            crate::host::spawn_blocking(move || {
                let (jail, scope, authority, scratch) =
                    prepare_session(&home, root_dir, sid, &resources, &sandboxes, identity)?;
                // The host does not index the folder of a member on its own.
                if !is_member {
                    super::files::search_settings(&home, &scope.root, &raw);
                    vis_tools::native::index::prewarm(scope.root.clone());
                }
                let named_roots = (
                    named_roots(&sandboxes.session, &scope, &authority.policy)?,
                    policy_settings::builtin_roots(&authority.policy, &scope.home),
                );
                Ok::<_, io::Error>((jail, scope, authority, scratch, named_roots))
            })
            .await
            .map_err(io::Error::other)??;
        let authority = Arc::new(authority);
        let session_temp = session_temp(&authority.policy, &scratch);
        // One descriptor channel per session: the guest sends `pass_fds`,
        // and the jailed or the host shell maps them into the child.
        #[cfg(unix)]
        let (descriptors, guest_end) = vis_tools::native::FdChannel::pair()?;
        #[cfg(unix)]
        let descriptors = Arc::new(descriptors);
        let session_launcher = launcher(
            jail.clone(),
            scope.clone(),
            authority.clone(),
            scratch.clone(),
            package.boot_paths(),
        );
        #[cfg(unix)]
        let session_launcher = session_launcher.with_session_channel(guest_end);
        let descriptor = package.descriptor().clone();
        let launcher = vis_tools::native::track_workers(
            session_peer::live::fenced_launcher(Arc::new(session_launcher), &self.facts),
            &self.facts.session.id,
            &format!("{} runtime", descriptor.display_name),
        );
        let mut peer_scope = scope.clone();
        if identity {
            peer_scope.home.clone_from(&scope.root);
        }
        let (start_peer, started) = session_peer::live::factory(package, launcher, peer_scope);
        let mcp_help = Arc::<super::mcp::Help>::default();
        mcp_help.set(help);
        let help = Arc::clone(&mcp_help);
        let factory: RuntimeFactory =
            Box::new(move |calls| start_peer(Arc::new(super::mcp::Helped { calls, help })));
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
        if let Some(gw) = self.gateway.upgrade() {
            gw.secrets()
                .lock()
                .set_jailed(&self.facts.session.id, authority_enabled);
        }
        bindings.mcp_roots = super::mcp::session_roots(
            self.facts.root.as_ref().map(|_| root_dir.as_path()),
            &policy,
        );
        let mut continuity = reusable.then(|| retained::Continuity {
            key: retained::Key {
                home: scope.home.clone(),
                root: root_dir.clone(),
                session_root: self.facts.root.clone(),
                root_inode: retained::inode(&root_dir).ok(),
                policy: policy.clone(),
                runtime_id: self.facts.session.runtime_id.clone(),
                interpreter,
                tool: self.tool_name.clone(),
                declarations: declarations.clone(),
                shell_on,
            },
            context: SessionContext::default(),
            capabilities: None,
        });
        let proxy = egress::session_proxy(authority.clone(), self.home.clone()).await?;
        let variables = (!identity && !is_member).then(|| {
            let root = self.facts.root.clone();
            let origin = environment::Origin::new(&self.configuration, root, self.sources);
            environment::Reader::new(origin)
        });
        #[cfg(unix)]
        let launcher: Box<dyn vis_tools::native::Launcher + Send> =
            Box::new(vis_tools::native::PolicyShell {
                jailed: vis_tools::native::JailedShell {
                    descriptors: Some(descriptors.clone()),
                    jail,
                    scope: scope.clone(),
                    authority: authority.clone(),
                    temp: scratch.clone(),
                    environment: Box::new(
                        ShellEnv::of(&scope, identity || is_member)
                            .with_variables(variables.clone())
                            .with_proxy(proxy.clone()),
                    ),
                    egress: egress::egress(proxy.as_deref()),
                },
                host: vis_tools::native::HostShell {
                    scope: scope.clone(),
                    authority: authority.clone(),
                    environment: Box::new(UserEnv { variables }),
                    descriptors: Some(descriptors),
                },
            });
        #[cfg(unix)]
        let shell = Some((launcher, scratch));
        #[cfg(windows)]
        let shell = Some((
            Box::new(vis_tools::native::PolicyShell {
                jailed: vis_tools::native::JailedShell {
                    prepare_shell: interpreter::prepare_shell,
                    descriptors: None,
                    resources: jail,
                    scope: scope.clone(),
                    authority: authority.clone(),
                    environment: Box::new(
                        ShellEnv::of(&scope, identity || is_member)
                            .with_variables(variables.clone())
                            .with_proxy(proxy.clone()),
                    ),
                    egress: egress::egress(proxy.as_deref()),
                },
                host: vis_tools::native::HostShell {
                    scope: scope.clone(),
                    authority: authority.clone(),
                    environment: Box::new(UserEnv { variables }),
                },
            }) as Box<dyn vis_tools::native::Launcher + Send>,
            scratch,
        ));
        #[cfg(not(any(unix, windows)))]
        let shell = None;
        // The `bash` setting off binds no shell verb and lets no process start.
        let shell = shell.filter(|_| shell_on);
        let has_shell = shell.is_some();
        let link = retained::Link {
            owner: self.attachment_owner(),
            handles: bindings.handles.clone(),
            mcp_roots: bindings.mcp_roots.clone(),
            mcp_help,
            shell: has_shell,
        };
        let ports = ToolPorts {
            authority,
            random: Box::new(NativeRandom),
            clock: Box::new(ToolClock(Instant::now())),
            shell,
            bridge: Some(vis_tools::native::bridge::directory(&self.home)),
            shell_logs: Some(sdk_shell::log_files(self.home.clone())),
            task_number: Some(self.store.shell_task_number()),
            shell_context: Some(self.shell_context.clone()),
            extension: None,
            attachments: Some(Box::new(GuestFiles {
                store: self.store.clone(),
                active: link.owner.clone(),
            })),
            skills: Some(self.skills.clone()),
        };
        let start = Session::start(scope, ports, factory, descriptor, self.tool_name.clone());
        let session = if self.live_turn {
            start.await
        } else {
            let starting = project_work::DirectBlock::begin(&self.facts)
                .ok_or_else(|| io::Error::other(project_changed().message()))?;
            // Launch uses a blocking thread. If the block drops the join, let this
            // task finish and drop the orphaned session before acknowledging.
            let (session, _starting) = tokio::spawn(async move { (start.await, starting) })
                .await
                .map_err(io::Error::other)?;
            session
        }
        .map_err(|fault| start_fault("Start worker", fault))?;
        let filesystem_roots = if can_read {
            let mut rows = vec![Root {
                name: "project".into(),
                path: root_dir.clone(),
                source: RootSource::Project,
                mode: Some(if can_write {
                    RootMode::ReadWrite
                } else {
                    RootMode::ReadOnly
                }),
                description: None,
            }];
            rows.extend(named_roots.0);
            // Without a project the scratch directory is the project row already.
            rows.extend(session_temp.filter(|temp| rows.iter().all(|row| row.path != temp.path)));
            add_worker_roots(&mut rows, worker_temp(&self.home, &policy), named_roots.1);
            rows
        } else {
            vec![]
        };
        let sid = &self.facts.session.id;
        let id = &self.facts.session.runtime_id;
        // The host does not look into the folder of a member.
        let own_root = root_dir.to_str().filter(|_| !self.facts.is_member());
        let vc = own_root.map_or(VersionControlKind::None, crate::host::vc::vcs_kind);
        self.session_context.replace(
            SessionContext::live(
                sid,
                Some(id.clone()),
                Some(vc),
                worker_access(&policy),
                filesystem_roots,
            )
            .map_err(io::Error::other)?,
        );
        let peer = started
            .take()
            .ok_or_else(|| io::Error::other("Session peer did not start."))?;
        peer.bind(self, bindings, declarations, has_shell)?;
        let context = self.session_context.lock().clone();
        peer.configure(context.runtime()).await?;
        let live = session_peer::live::Live::start(peer, self).await?;
        if let Some(saved) = &mut continuity {
            saved.context.clone_from(&self.session_context.lock());
        }
        Ok(retained::Worker {
            session,
            link,
            continuity,
            // No block ran yet, so a turn without a tool call keeps this worker for the next one.
            saved: true,
            peer: Some(live),
        })
    }
}

type Prepared = (Jail, Scope, WorkerAuthority, PathBuf);

pub(super) fn prepare(
    state: &Path,
    root_dir: Option<PathBuf>,
    sid: String,
    resources: &Path,
    sandboxes: &Sandboxes,
) -> io::Result<Prepared> {
    prepare_session(state, root_dir, sid, resources, sandboxes, false)
}

fn prepare_session(
    state: &Path,
    root_dir: Option<PathBuf>,
    sid: String,
    resources: &Path,
    sandboxes: &Sandboxes,
    identity: bool,
) -> io::Result<Prepared> {
    let (state, home) = host_roots(state)?;
    let settings_root = root_dir.as_deref().unwrap_or(&state);
    #[cfg(feature = "identity-bootstrap")]
    let is_member = member::owns(settings_root);
    #[cfg(not(feature = "identity-bootstrap"))]
    let is_member = false;
    let (namespace, scratch) = if identity
        || is_member
        || policy_settings::policy(&sandboxes.session, settings_root, &home, &state)?.enabled
    {
        jailed_scratch()?
    } else {
        turn_scratch()?
    };
    let cleanup = ScratchDir(scratch.clone());
    let root_dir = root_dir.map_or_else(|| Ok(scratch.clone()), |root| session_root(&root))?;
    let policy = session_policy(&state, &home, &root_dir, sandboxes, identity)?;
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

/// The files choose the sandbox of a session, so a member must have the folder that
/// the host gave to this owner. Any other folder would get the sandbox of the gateway owner.
pub(super) fn check_member_root(session: Binding<'_>) -> io::Result<()> {
    #[cfg(feature = "identity-bootstrap")]
    let is_own = session
        .root
        .zip(session.owner_id)
        .is_some_and(|(root, owner)| member::belongs(root, owner));
    #[cfg(not(feature = "identity-bootstrap"))]
    let is_own = false;
    #[cfg(feature = "identity-bootstrap")]
    let is_foreign = !session.is_member()
        && session
            .root
            .is_some_and(|root| member::owns(Path::new(root)));
    #[cfg(not(feature = "identity-bootstrap"))]
    let is_foreign = false;
    if is_foreign || (session.is_member() && !is_own) {
        return Err(io::Error::new(
            io::ErrorKind::PermissionDenied,
            "This session does not belong to its folder.",
        ));
    }
    Ok(())
}

/// Check the folder, and for a member also that the project of the session is still
/// open. The facts of a session can be older than a change of its project.
pub(super) async fn check_open_project(store: &dyn Store, session: Binding<'_>) -> io::Result<()> {
    if !project_work::is_bound(session) {
        return Err(io::Error::from(io::ErrorKind::PermissionDenied));
    }
    check_member_root(session)?;
    if !session.is_member() {
        return Ok(());
    }
    let failed = |_| io::Error::other("Cannot read the project of the session.");
    let live = store
        .session_scope(session.id.to_owned())
        .await
        .map_err(failed)?
        .filter(|live| {
            let live = live.binding();
            live.root == session.root
                && live.owner_id == session.owner_id
                && live.project_id == session.project_id
                && project_work::is_bound(live)
        });
    let project = match live.and_then(|live| live.project_id) {
        Some(id) => store.project_get(id).await.map_err(failed)?,
        None => None,
    };
    let is_open = project.is_some_and(|project| {
        project.archived_at.is_none()
            && Some(project.owner_id.as_str()) == session.owner_id
            && project.root.as_deref() == session.root
    });
    if is_open && project_work::is_bound(session) {
        return Ok(());
    }
    Err(io::Error::new(
        io::ErrorKind::PermissionDenied,
        "The project of this session is not open.",
    ))
}

/// The real path of a session root.
fn session_root(root: &Path) -> io::Result<PathBuf> {
    let real = canonicalize(root)?;
    #[cfg(feature = "identity-bootstrap")]
    member::keep_real(root, &real)?;
    Ok(real)
}

fn turn_scratch() -> io::Result<(Namespace, PathBuf)> {
    let (id, scratch) = scratch::create("vis-turn-")?;
    Ok((Namespace(id), scratch))
}

/// The scratch of a session that has a jail now or can get one later.
fn jailed_scratch() -> io::Result<(Namespace, PathBuf)> {
    let (id, scratch) = scratch::create_jailed("vis-turn-")?;
    Ok((Namespace(id), scratch))
}

/// Whether `path` lies in `dir`, comparing real paths (/tmp is /private/tmp on macOS).
#[cfg(unix)]
fn under(path: &Path, dir: &Path) -> bool {
    canonicalize(path).map_or_else(|_| path.starts_with(dir), |real| real.starts_with(dir))
}

/// System temp as a session root, writable unless the policy closes it.
/// Shell output is served by task ID, never by a log directory grant.
fn worker_temp(_state: &Path, policy: &Policy) -> Vec<(PathBuf, RootMode)> {
    #[cfg_attr(not(unix), expect(unused_mut, reason = "only Unix adds /tmp"))]
    let mut paths: Vec<PathBuf> = Vec::new();
    #[cfg(unix)]
    if !policy.enabled
        && let Ok(tmp) = canonicalize("/tmp")
        && !under(_state, &tmp)
    {
        paths.push(tmp);
    }
    let allowed = |path: &Path, access| {
        policy
            .file_refusal(
                vis_policy::Scope {
                    root: Path::new(""),
                    scratch: None,
                },
                path,
                access,
                false,
            )
            .is_none()
    };
    paths
        .into_iter()
        .filter(|path| allowed(path, Access::Read))
        .map(|path| {
            let mode = if policy.read_write.contains(&path) && allowed(&path, Access::Write) {
                RootMode::ReadWrite
            } else {
                RootMode::ReadOnly
            };
            (path, mode)
        })
        .collect()
}

/// The private temp directory of a jailed session. The shared /tmp is closed there, so
/// the agent must learn this path.
fn session_temp(policy: &Policy, scratch: &Path) -> Option<Root> {
    policy.enabled.then(|| Root {
        name: "session_tmp".into(),
        source: RootSource::Session,
        path: scratch.to_owned(),
        mode: Some(RootMode::ReadWrite),
        description: Some("Private temporary files of this session. Use it, not /tmp.".into()),
    })
}

fn add_worker_roots(rows: &mut Vec<Root>, temp: Vec<(PathBuf, RootMode)>, caches: Vec<PathBuf>) {
    for (path, mode) in temp {
        if !rows.iter().any(|row| row.path == path) {
            rows.push(Root {
                name: "system_tmp".into(),
                source: RootSource::Session,
                path,
                mode: Some(mode),
                description: None,
            });
        }
    }
    // Cache inventory is descriptive. Never turn it into a file-tool grant.
    for cache in caches {
        let Some(path) = cache.to_str() else {
            continue;
        };
        if !rows.iter().any(|row| row.path == cache) {
            let hash = vis_codec::etag::sha256_hex(path.as_bytes());
            rows.push(Root {
                name: format!("cache_{hash:.16}"),
                source: RootSource::BuiltIn,
                path: cache,
                mode: None,
                description: None,
            });
        }
    }
}

fn allowed_call(call: &vis_policy::Method) -> AllowedCall {
    AllowedCall {
        method: call.method.clone(),
        path: call.path.clone(),
    }
}

fn worker_access(policy: &Policy) -> peer::Access {
    let texts = |rules: &[Rule]| rules.iter().map(|rule| rule.as_str().to_owned()).collect();
    let mut access = peer::Access {
        jailed: policy.enabled,
        deny: Deny {
            read: texts(&policy.deny_read),
            write: texts(&policy.deny_write),
            exec: texts(&policy.deny_exec),
        },
        ..peer::Access::default()
    };
    let net = &policy.network;
    if *net != Default::default() {
        let rules = net.rules.iter().map(|rule| NetworkRule {
            host: rule.host.clone(),
            methods: rule.methods.clone(),
            ports: rule.ports.clone(),
            allow: rule.allow.iter().map(allowed_call).collect(),
        });
        access.network = Some(Network {
            allowed_domains: net.allowed_domains.clone(),
            denied_domains: net.denied_domains.clone(),
            exclude_domains: net.exclude_domains.clone(),
            allow_private: net.allow_private,
            inbound_ports: net.inbound.clone(),
            rules: rules.collect(),
        });
    }
    access
}

/// Search preferences do not change the worker's file grants.
fn named_roots(config: &Sandbox, scope: &Scope, policy: &Policy) -> io::Result<Vec<Root>> {
    let mut names = vec![
        "project".to_owned(),
        "system_tmp".to_owned(),
        "session_tmp".to_owned(),
    ];
    let mut rows = Vec::new();
    // With the jail off, each declared root applies, not only the allowed roots.
    for declared in
        policy_settings::declared_roots(config, &scope.root, &scope.home, policy.enabled)?
    {
        let mode = if policy.read_write.contains(&declared.path) {
            RootMode::ReadWrite
        } else if policy.read_only.contains(&declared.path) {
            RootMode::ReadOnly
        } else {
            continue;
        };
        let name = declared.id;
        if names.contains(&name)
            || name.strip_prefix("cache_").is_some_and(|suffix| {
                suffix.len() == 16 && suffix.bytes().all(|b| b.is_ascii_hexdigit())
            })
        {
            return Err(io::Error::other("Duplicate or reserved filesystem ID"));
        }
        names.push(name.clone());
        rows.push(Root {
            name,
            source: RootSource::Declared,
            path: declared.path,
            mode: Some(mode),
            description: declared.description,
        });
    }
    Ok(rows)
}

pub(super) fn host_roots(state: &Path) -> io::Result<(PathBuf, PathBuf)> {
    let state = canonicalize(state)?;
    let home = canonicalize(crate::shell_profile::home().unwrap_or_else(|| state.clone()))?;
    Ok((state, home))
}

/// Whether a new session must start its extension workers to find its default model.
/// Each worker start costs about one second. A built-in default provider never comes
/// from an extension, so the session keeps the router default without them.
fn default_needs_extensions(default_provider: Option<&str>) -> bool {
    default_provider.is_none_or(|id| vis_llm_providers::presets::preset(id).is_none())
}

pub(super) fn session_policy(
    state: &Path,
    home: &Path,
    root_dir: &Path,
    sandboxes: &Sandboxes,
    identity: bool,
) -> io::Result<Policy> {
    let configured = filesystem_policy(state, home, root_dir, sandboxes)?;
    if !identity {
        return Ok(configured);
    }
    #[cfg(feature = "identity-bootstrap")]
    {
        let mut policy = member::member_policy(state, home, root_dir)?;
        policy.deny_read = configured.deny_read;
        policy.deny_write = configured.deny_write;
        policy.deny_exec = configured.deny_exec;
        policy.write_rules = configured.write_rules;
        policy.no_search = configured.no_search;
        Ok(policy)
    }
    #[cfg(not(feature = "identity-bootstrap"))]
    Err(io::ErrorKind::PermissionDenied.into())
}

pub(super) fn filesystem_policy(
    state: &Path,
    home: &Path,
    root_dir: &Path,
    sandboxes: &Sandboxes,
) -> io::Result<Policy> {
    #[cfg(feature = "identity-bootstrap")]
    if member::owns(root_dir) {
        return member::member_policy(state, home, root_dir);
    }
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
    let host = policy_settings::policy(&sandboxes.host, root_dir, home, state)?;
    let mut policy = policy_settings::policy(&sandboxes.session, root_dir, home, state)?;
    host.require_bounded(&policy, root_dir)
        .map_err(io::Error::other)?;
    for paths in [&mut policy.read_write, &mut policy.read_only] {
        paths.retain(|p| !p.starts_with(state) && !state.starts_with(p));
    }
    if policy.enabled {
        policy.read_only.extend(state_reads(state));
    }
    // Without a jail, scratch files go to the shared /tmp. Keep it closed when gateway
    // state lives in it. A jailed session has its own temp folder (USER-23).
    #[cfg(unix)]
    if !policy.enabled
        && let Ok(tmp) = canonicalize("/tmp")
        && !under(state, &tmp)
        && !policy.read_write.contains(&tmp)
    {
        policy.read_write.push(tmp);
    }
    policy
        .deny_write
        .push(Rule::literal(state.to_owned()).map_err(io::Error::other)?);
    Ok(policy)
}

/// The entries of the gateway state directory that a jailed process may read: all but
/// the ones that hold credentials, keys or the database. Each entry is its own grant,
/// because Landlock cannot deny a path inside a grant. An entry made later stays closed
/// until the next worker start.
fn state_reads(state: &Path) -> Vec<PathBuf> {
    let Ok(entries) = fs::read_dir(state) else {
        return Vec::new();
    };
    let mut reads: Vec<PathBuf> = entries
        .filter_map(Result::ok)
        .filter(|entry| {
            entry
                .file_name()
                .to_str()
                .is_some_and(|name| !credential(name))
        })
        .map(|entry| entry.path())
        .collect();
    reads.sort();
    reads
}

/// Whether an entry of the state directory holds a credential, a key, the secrets or
/// the database. Unreadable names count as credentials.
/// The first name of every binding but MCP, as a runtime binds it. A session
/// service binds as its member and its domain, such as `ls` or `app`.
fn bound_roots(rows: &[ToolBinding]) -> std::collections::BTreeSet<String> {
    rows.iter()
        .flat_map(|row| {
            let name = row.tool.replace('-', "_").replace('/', ".");
            let mut parts = name.split('.');
            let root = parts.next().unwrap_or_default().to_owned();
            let member = if root == "session" {
                parts.next().unwrap_or_default().to_owned()
            } else {
                String::new()
            };
            let domain = member.split('_').next().unwrap_or_default().to_owned();
            [root, member, domain]
        })
        .filter(|name| !name.is_empty())
        .collect()
}

fn credential(name: &str) -> bool {
    const NAMES: &[&str] = &[
        "secret.key",
        "gateway.token",
        "devices.json",
        "config.edn",
        "pairing",
        "mcp-tokens",
        "machine-order.json",
        "runtime-state",
        "extension-approvals",
        "relay.json",
        "web-push",
        "trust",
        "auth",
    ];
    const PREFIXES: &[&str] = &[
        "vis.db",
        "vis.mdb",
        "state.yml",
        "gateway-pair-",
        "recovery-",
    ];
    const SUFFIXES: &[&str] = &[".token", "-auth.json", ".key", ".pem"];
    NAMES.contains(&name)
        || PREFIXES.iter().any(|p| name.starts_with(p))
        || SUFFIXES.iter().any(|s| name.ends_with(s))
}

/// A scoped `fs/access` runner for a worker or session file grant. Calls can
/// run on any thread. A refusal cannot expand the native policy.
pub(crate) trait FileGate: Send + Sync {
    fn check(&self, access: Access, path: &Path) -> Result<(), String>;
}

pub(crate) struct WorkerAuthority {
    policy: Arc<Policy>,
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
    pub(crate) fn new(policy: impl Into<Arc<Policy>>, gate: Option<Arc<dyn FileGate>>) -> Self {
        Self {
            policy: policy.into(),
            gate,
            _scratch: None,
        }
    }
}

impl Authority for WorkerAuthority {
    fn policy(&self) -> Arc<Policy> {
        Arc::clone(&self.policy)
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
            if let Some(run_dir) = purpose.run_dir() {
                let paths = WorkerPaths {
                    run_directory: run_dir.to_owned(),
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
    fn sleep(&self, ms: u64) -> BoxFuture<'_, ()> {
        Box::pin(tokio::time::sleep(Duration::from_millis(ms)))
    }
}

/// An unconfined shell gets the environment of the user, as in a terminal.
struct UserEnv {
    variables: Option<environment::Reader>,
}
impl vis_tools::native::Environment for UserEnv {
    fn base(
        &self,
        _: &vis_tools::Caller,
        _: &Path,
    ) -> Result<BTreeMap<String, String>, vis_tools::Error> {
        let mut values = environment::of_user();
        apply_variables(self.variables.as_ref(), false, &mut values)?;
        Ok(values)
    }
    fn source(
        &self,
        _: &vis_tools::Caller,
        name: &str,
        source: &EnvSource,
    ) -> Result<String, String> {
        named_source(self.variables.as_ref(), false, name, source)
    }
}

/// Put the variables of the project and the configuration over `values`. A session without a
/// reader belongs to a member and gets nothing of this machine.
fn apply_variables(
    variables: Option<&environment::Reader>,
    is_jailed: bool,
    values: &mut BTreeMap<String, String>,
) -> Result<(), vis_tools::Error> {
    variables.map_or(Ok(()), |variables| {
        let applied = variables.apply(is_jailed, values);
        applied.map_err(vis_tools::Error::tool)
    })
}

fn named_source(
    variables: Option<&environment::Reader>,
    is_jailed: bool,
    name: &str,
    source: &EnvSource,
) -> Result<String, String> {
    let closed = || Err("this session cannot read variables of the gateway computer.".to_owned());
    variables.map_or_else(closed, |variables| {
        variables.source(is_jailed, name, source)
    })
}

/// The jailed Bash `PATH`: the user Rust tools first, then the gateway `PATH`
/// (the login shell `PATH`, see `login_env`) and the package managers, then the
/// system folders. The virtualenv of the project is before them all, as if a person
/// activated it. The jail still decides what can run. A shell without a jail does not get
/// the virtualenv: a repository could bring its own `git` there.
#[cfg(not(windows))]
fn jailed_path(home: &Path, cwd: &Path) -> String {
    let system = ["/usr/bin", "/bin"].map(PathBuf::from);
    let mut dirs: Vec<PathBuf> = Vec::new();
    for dir in interpreter::virtualenv::programs(cwd)
        .into_iter()
        .chain([home.join(".cargo/bin")])
        .chain(crate::shell_profile::paths_for(Some(home)))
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
    #[cfg_attr(
        windows,
        expect(dead_code, reason = "a command there gets no variable of the gateway")
    )]
    is_member: bool,
    variables: Option<environment::Reader>,
    proxy: Vec<(String, String)>,
    _keep: Option<Arc<dyn std::any::Any + Send + Sync>>,
}

impl ShellEnv {
    /// `scope.home` is the home of the gateway owner. The home of a member is the own folder.
    fn of(scope: &Scope, is_member: bool) -> Self {
        let home = if is_member { &scope.root } else { &scope.home };
        Self::new(home.clone(), is_member)
    }

    fn new(home: PathBuf, is_member: bool) -> Self {
        Self {
            home,
            is_member,
            variables: None,
            proxy: Vec::new(),
            _keep: None,
        }
    }

    fn with_variables(mut self, variables: Option<environment::Reader>) -> Self {
        self.variables = variables;
        self
    }

    fn with_proxy(mut self, proxy: Option<Arc<crate::host::extensions::Proxy>>) -> Self {
        if let Some(proxy) = proxy {
            self.proxy = egress::variables(&proxy).collect();
            self._keep = Some(proxy);
        }
        self
    }

    /// The variables of the gateway that a command may read. A member gets only names of
    /// a short list: a value of the host can hold a key under any other name.
    #[cfg(not(windows))]
    fn inherited(&self, vars: impl Iterator<Item = (String, String)>) -> BTreeMap<String, String> {
        vars.filter(|(key, _)| {
            if self.is_member {
                crate::shell_profile::is_harmless(key)
            } else {
                vis_tools::worker::host::requestable_worker_env(key)
            }
        })
        .collect()
    }
}

impl vis_tools::native::Environment for ShellEnv {
    fn base(
        &self,
        _: &vis_tools::Caller,
        cwd: &Path,
    ) -> Result<BTreeMap<String, String>, vis_tools::Error> {
        #[cfg(windows)]
        {
            let home = self.home.to_string_lossy().into_owned();
            let system = Var::SystemRoot
                .text()
                .unwrap_or_else(|| r"C:\Windows".into());
            let programs = Var::ProgramFiles
                .text()
                .unwrap_or_else(|| r"C:\Program Files".into());
            let path = format!(
                r"{programs}\PowerShell\7;{system}\System32;{system};{system}\System32\WindowsPowerShell\v1.0"
            );
            let mut dirs = Vec::new();
            for dir in interpreter::virtualenv::programs(cwd)
                .into_iter()
                .chain(crate::shell_profile::paths_for(Some(&self.home)))
                .chain(env::split_paths(&path))
            {
                if dir.is_absolute() && !dirs.contains(&dir) {
                    dirs.push(dir);
                }
            }
            let path = env::join_paths(dirs).map_or(path, |v| v.to_string_lossy().into_owned());
            let mut values = crate::shell_profile::windows_values(&self.home);
            apply_variables(self.variables.as_ref(), true, &mut values)?;
            values.extend(
                [
                    (Var::Home, home.clone()),
                    (Var::UserProfile, home),
                    (Var::Path, path),
                    (Var::PathExt, ".COM;.EXE;.BAT;.CMD;.PS1".into()),
                    (Var::SystemRoot, system.clone()),
                    (Var::WinDir, system.clone()),
                    (Var::ComSpec, format!(r"{system}\System32\cmd.exe")),
                    (Var::ProgramFiles, programs),
                ]
                .map(|(key, value)| (key.into(), value)),
            );
            values.extend(self.proxy.iter().cloned());
            Ok(values)
        }
        #[cfg(not(windows))]
        {
            // The gateway variables that a jailed command may read: no secret,
            // proxy, loader or Vis name (`requestable_worker_env`), so `JAVA_HOME`
            // and the locale reach Bash as in a terminal.
            let mut env = self.inherited(vis_contract::env::texts());
            crate::shell_profile::extend(&mut env, &self.home);
            if self.is_member {
                // The profile of the owner names folders and accounts of the host.
                env = self.inherited(env.into_iter());
                crate::shell_profile::config_defaults(&mut env, &self.home);
            }
            apply_variables(self.variables.as_ref(), true, &mut env)?;
            env.insert(Var::Home.into(), self.home.to_string_lossy().into_owned());
            env.insert(Var::Path.into(), jailed_path(&self.home, cwd));
            env.extend(self.proxy.iter().cloned());
            if let Some(developer) = Var::DeveloperDir.text() {
                env.insert(Var::DeveloperDir.into(), developer);
            }
            Ok(env)
        }
    }
    fn source(
        &self,
        _: &vis_tools::Caller,
        name: &str,
        source: &EnvSource,
    ) -> Result<String, String> {
        named_source(self.variables.as_ref(), true, name, source)
    }
}

#[cfg(test)]
mod file_gate_tests {
    use super::*;

    #[test]
    #[cfg(not(windows))]
    fn a_jailed_command_takes_the_programs_of_the_project_virtualenv() {
        use vis_tools::native::Environment as _;
        let base = std::env::temp_dir().join(format!("vis-shell-venv-{}", std::process::id()));
        let project = base.join("project");
        let program = interpreter::virtualenv::interpreter(&project);
        fs::create_dir_all(program.parent().unwrap()).unwrap();
        fs::write(program, "").unwrap();
        let caller = vis_tools::Caller {
            session: "session".into(),
            namespace: vis_contract::worker::Namespace("sdk".into()),
            call: None,
        };
        let is_first = |cwd: &Path| {
            let env = ShellEnv::new(base.clone(), false)
                .base(&caller, cwd)
                .unwrap();
            env["PATH"].starts_with(&*project.to_string_lossy())
        };
        let found = [is_first(&project), is_first(&base)];
        let _ = fs::remove_dir_all(&base);
        assert_eq!(found, [true, false]);
    }

    #[test]
    #[cfg(unix)]
    fn a_command_of_the_first_turn_gets_the_environment_of_the_login_shell() {
        let name = "host::runtime::file_gate_tests::a_command_of_the_first_turn_gets_the_environment_of_the_login_shell";
        if !crate::login_env::tests::is_own_process(name) {
            return;
        }
        use vis_tools::native::Environment as _;
        crate::login_env::begin();
        let caller = vis_tools::Caller {
            session: "session".into(),
            namespace: vis_contract::worker::Namespace("sdk".into()),
            call: None,
        };
        let home = vis_contract::env::home().unwrap();
        let env = ShellEnv::new(home.clone(), false)
            .base(&caller, &home)
            .unwrap();
        assert_eq!(env["JAVA_HOME"], "/jdk");
    }

    #[tokio::test]
    async fn each_shell_gets_the_variables_of_the_project() {
        let root = std::env::temp_dir().join(format!("vis-shell-project-{}", std::process::id()));
        fs::create_dir_all(&root).unwrap();
        fs::write(root.join(".env"), "TEST_KEY=sk-1\nHOME=/container\n").unwrap();
        let files = Arc::new(vis_config::MemoryConfigFiles::default());
        let project = root.to_string_lossy().into_owned();
        let config = json!({"environment": {"RENAMED": {"dotenv": "TEST_KEY"}}}).to_string();
        let path = format!("{project}/vis.yml");
        files.values.lock().text.extend([(path, config)]);
        let reader = environment::Reader::new(environment::Origin {
            files,
            paths: vis_config::ConfigPaths {
                home: "/h".into(),
                root: Some(project),
            },
            sources: ConfigSources::default(),
        });
        let folder = root.clone();
        // A shell starts on a thread of its own, without an async runtime.
        let read = move || {
            let caller = vis_tools::Caller {
                session: "session".into(),
                namespace: vis_contract::worker::Namespace("sdk".into()),
                call: None,
            };
            let variables = Some(reader);
            let open = UserEnv {
                variables: variables.clone(),
            };
            let jailed = ShellEnv::new("/home/alice".into(), false).with_variables(variables);
            let member = ShellEnv::new("/home/bob".into(), true);
            let key = EnvSource::Dotenv("TEST_KEY".into());
            [
                &open as &dyn vis_tools::native::Environment,
                &jailed,
                &member,
            ]
            .map(|shell| {
                let env = shell.base(&caller, &folder).unwrap();
                let read = |name: &str| env.get(name).cloned();
                let named = shell.source(&caller, "X", &key).ok();
                (read("TEST_KEY"), read("RENAMED"), named, read("HOME"))
            })
        };
        let found = tokio::task::spawn_blocking(read).await.unwrap();
        let _ = fs::remove_dir_all(&root);
        for (file, renamed, named, home) in found.iter().take(2) {
            for value in [file, renamed, named] {
                assert_eq!(value.as_deref(), Some("sk-1"));
            }
            assert_ne!(home.as_deref(), Some("/container"));
        }
        let member = &found[2];
        assert_eq!((&member.0, &member.1, &member.2), (&None, &None, &None));
    }

    #[test]
    #[cfg(not(windows))]
    fn a_command_of_a_member_reads_no_variable_of_the_host() {
        let host = [
            ("OPENAI_KEY", "sk-host"),
            ("GITHUB_PAT", "pat-host"),
            ("REDIS_URL", "redis://user:pass@host"),
            ("JAVA_HOME", "/Users/alice/java"),
            ("XDG_RUNTIME_DIR", "/run/user/1000"),
            ("LANG", "pl_PL.UTF-8"),
            ("LC_ALL", "C"),
            ("TERM", "xterm"),
        ];
        let read = |is_member| {
            let vars = host.map(|(key, value)| (key.to_owned(), value.to_owned()));
            let env = ShellEnv::new("/home/bob".into(), is_member).inherited(vars.into_iter());
            env.into_keys().collect::<Vec<_>>()
        };
        assert_eq!(read(true), ["LANG", "LC_ALL", "TERM"]);
        assert_eq!(read(false).len(), host.len());

        let scope = Scope {
            session: "s".into(),
            namespace: vis_contract::worker::Namespace("s".into()),
            root: "/personal/bob".into(),
            scratch: None,
            home: "/home/alice".into(),
        };
        assert_eq!(ShellEnv::of(&scope, true).home, Path::new("/personal/bob"));
        assert_eq!(ShellEnv::of(&scope, false).home, Path::new("/home/alice"));

        // The whole environment, with the profile and the variables of this process.
        let caller = vis_tools::Caller {
            session: "s".into(),
            namespace: vis_contract::worker::Namespace("s".into()),
            call: None,
        };
        let env = ShellEnv::new("/home/bob".into(), true);
        let env = vis_tools::native::Environment::base(&env, &caller, Path::new("/")).unwrap();
        for (key, value) in env {
            let is_set_here = matches!(&*key, "HOME" | "PATH" | "DEVELOPER_DIR")
                || value.starts_with("/home/bob")
                // Fixed defaults, never the value of the host.
                || (key == "XDG_CONFIG_DIRS" && value == "/etc/xdg")
                || (key == "XDG_DATA_DIRS" && value == "/usr/local/share:/usr/share");
            assert!(
                is_set_here || crate::shell_profile::is_harmless(&key),
                "{key}"
            );
        }
    }

    #[test]
    #[cfg(not(windows))]
    fn the_jailed_path_puts_the_cargo_tools_first() {
        let home = std::env::temp_dir().join(format!("vis-jail-path-{}", std::process::id()));
        fs::create_dir_all(home.join(".cargo/bin")).unwrap();
        fs::create_dir_all(home.join(".local/bin")).unwrap();
        let path = jailed_path(&home, &home);
        let bare = jailed_path(&home.join("none"), &home);
        let _ = fs::remove_dir_all(&home);
        assert!(path.starts_with(&format!("{}:", home.join(".cargo/bin").display())));
        assert!(
            path.split(':')
                .any(|dir| Path::new(dir) == home.join(".local/bin"))
        );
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
        let policy = |host: Value, session: Value| {
            let sandboxes = Sandboxes {
                host: Sandbox::read(&host).unwrap(),
                session: Sandbox::read(&session).unwrap(),
            };
            let policy = filesystem_policy(&state, &home, &work, &sandboxes);
            policy.unwrap().enabled
        };
        let on = json!({"jail":{"enabled":true}});
        let enabled = [
            policy(json!({}), json!({})),
            policy(json!({}), json!({"jail":{"enabled":false}})),
            policy(on.clone(), on.clone()),
            policy(json!({}), on),
        ];
        let _ = fs::remove_dir_all(&dir);
        assert_eq!(enabled, [false, false, true, true]);
    }

    #[cfg(unix)]
    #[test]
    fn worker_reads_system_temp_but_never_shell_logs() {
        let tmp = canonicalize("/tmp").unwrap();
        let state = Path::new("/home/test/.vis");
        let mut policy = Policy::default();
        let roots = worker_temp(state, &policy);
        assert!(matches!(&roots[..], [(path, RootMode::ReadOnly)] if *path == tmp));
        policy.deny_read.push(Rule::literal(tmp.clone()).unwrap());
        assert!(worker_temp(state, &policy).is_empty());
    }

    // User report: py3 could not write /tmp/x.patch, "outside the writable roots".
    #[cfg(unix)]
    #[test]
    fn a_session_writes_system_temp() {
        let dir = std::env::temp_dir().join(format!("vis-tmp-grant-{}", std::process::id()));
        let (state, home, work) = (dir.join("state"), dir.join("home"), dir.join("work"));
        for path in [&state, &home, &work] {
            fs::create_dir_all(path).unwrap();
        }
        let tmp = canonicalize("/tmp").unwrap();
        let inside = canonicalize(&state).unwrap().starts_with(&tmp);
        let policy = filesystem_policy(&state, &home, &work, &Sandboxes::default());
        let _ = fs::remove_dir_all(&dir);
        let mut policy = policy.unwrap();
        // Gateway state under /tmp keeps it closed; elsewhere it opens.
        assert_eq!(policy.read_write.contains(&tmp), !inside);
        if inside {
            policy.read_write.push(tmp.clone());
        }
        let elsewhere = Path::new("/home/test/.vis");
        let open = worker_temp(elsewhere, &policy);
        assert!(matches!(&open[..], [(path, RootMode::ReadWrite)] if *path == tmp));
        policy.deny_write.push(Rule::literal(tmp.clone()).unwrap());
        let closed = worker_temp(elsewhere, &policy);
        assert!(matches!(&closed[..], [(path, RootMode::ReadOnly)] if *path == tmp));
    }

    #[test]
    fn machine_settings_stay_outside_session_file_grants() {
        let dir = std::env::temp_dir().join(format!("vis-state-file-{}", std::process::id()));
        let (state, home, work) = (dir.join("state"), dir.join("home"), dir.join("work"));
        for path in [&state, &home, &work] {
            fs::create_dir_all(path).unwrap();
        }
        fs::write(state.join("state.yml"), "toggles: {}\n").unwrap();
        let policy = filesystem_policy(&state, &home, &work, &Sandboxes::default()).unwrap();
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
mod public_context_tests {
    use super::*;
    use std::sync::atomic::Ordering;

    #[tokio::test]
    async fn failed_configure_keeps_previous_public_facts() {
        let cache = retained::Cache::default();
        let hub = vis_events::Hub::default();
        let (lease, _) = cache.checkout("s");
        let configure = async { Err(io::Error::other("configure failed")) };
        let result = configure_public(&lease, &hub, "s", configure, || panic!("published")).await;
        assert!(result.is_err());
    }

    #[tokio::test]
    async fn late_configure_cannot_replace_the_next_turns_public_facts() {
        let cache = retained::Cache::default();
        let hub = vis_events::Hub::default();
        let (old, _) = cache.checkout("s");
        let public = Lock::new("");
        let configure = async {
            let (new, _) = cache.checkout("s");
            configure_public(&new, &hub, "s", async { Ok(()) }, || public.set("new")).await
        };
        configure_public(&old, &hub, "s", configure, || public.set("old"))
            .await
            .unwrap();
        assert_eq!(public.get(), "new");
    }

    #[tokio::test]
    async fn deletion_blocks_public_facts_before_and_after_runtime_release() {
        let cache = retained::Cache::default();
        let hub = vis_events::Hub::default();
        let (lease, _) = cache.checkout("s");
        let mut fence = None;
        let configure = async {
            fence = Some(hub.attach_delete_fence(&["s".into()]));
            Ok(())
        };
        let published = AtomicBool::new(false);
        let publish = || published.store(true, Ordering::SeqCst);
        configure_public(&lease, &hub, "s", configure, publish)
            .await
            .unwrap();
        assert!(!published.load(Ordering::SeqCst));
        cache.release("s");
        drop(fence);
        configure_public(&lease, &hub, "s", async { Ok(()) }, publish)
            .await
            .unwrap();
        assert!(!published.load(Ordering::SeqCst));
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
        let limits = |raw: &Value, stream| {
            let limits = HelloLimits {
                gateway_stream: stream,
                ..hello_limits(raw, "python")
            };
            json!(limits)
        };
        let settings = json!({"settings":{"strict":true,"debug":false}});
        assert_eq!(limits(&raw, None), settings);
        assert_eq!(
            limits(&raw, Some(true)).to_string(),
            r#"{"settings":{"debug":false,"strict":true},"gateway_stream":true}"#
        );
        let secret = json!({"runtime_settings":{"python":{"token":"x"}}});
        for raw in [
            secret,
            json!({}),
            json!({"runtime_settings":{"python":[true]}}),
        ] {
            assert_eq!(limits(&raw, None), json!({}));
        }
    }
}

#[cfg(test)]
mod repair_tests {
    use super::*;
    use vis_contract::{
        package::{Descriptor, Role},
        runtime::{Eval, Evaluation},
        worker::Operation,
    };
    use vis_engine::driver::{Invocation, Run};
    use vis_tools::worker::runtime::{Runtime, RuntimeFuture, RuntimeWorker};

    struct Worker;
    impl RuntimeWorker for Worker {
        fn abort(&self) {}
        fn request(&self, op: Operation) -> RuntimeFuture<'_, Value> {
            panic!("Unexpected operation {op:?}");
        }
        fn eval_with_repair(&self, eval: Eval) -> RuntimeFuture<'_, (Evaluation, Option<String>)> {
            Box::pin(async move {
                let repaired = format!("{}\n]))", eval.source);
                Ok((
                    Evaluation {
                        stdout: "2\n".into(),
                        error: None,
                        settled: true,
                    },
                    Some(repaired),
                ))
            })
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
            "descriptor_version":3,"id":"fixture","version":"0.1.0","display_name":"Fixture",
            "language":"fixture","protocols":{"session":2},"roles":["session"]
        }))
        .unwrap();
        let session = Session::start(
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
                extension: None,
                attachments: None,
                skills: None,
            },
            Box::new(|_| Box::new(Start)),
            descriptor,
            "eval".into(),
        )
        .await
        .unwrap();
        let result = session
            .run(Invocation {
                run: Run {
                    session_id: "session".into(),
                    turn_id: "turn".into(),
                    run_id: "run".into(),
                }
                .into(),
                iteration: 1,
                index: 0,
                call: vis_llm_providers::canonical::ToolCall {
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
mod start_failure_tests {
    use super::*;
    use vis_tools::jail::userns::Namespaces;

    #[test]
    fn a_refused_user_namespace_ends_the_turn_with_the_cause() {
        let error = io::Error::other("visjail: setting up uid map: Permission denied");
        let exe = env::current_exe().unwrap();
        let unavailable = Namespaces::Unavailable("cannot change mounts in the namespace".into());
        let result = start_failure(&error, &unavailable, false, &exe);
        assert!(result.fatal, "the model must not drop the tool and go on");
        let text = result.error.unwrap();
        assert!(
            text.contains("cannot change mounts in the namespace"),
            "{text}"
        );
        assert!(text.contains("Run Vis on a Linux host or VM"), "{text}");

        let present = env::current_exe().unwrap();
        let other = start_failure(&error, &Namespaces::Available, false, &present);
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
        let result = start_failure(&error, &Namespaces::Available, false, &exe);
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
    fn system_temp_is_a_read_only_session_grant() {
        let mut rows = Vec::new();
        let temp = worker_temp(Path::new("/home/test/.vis"), &Policy::default());
        add_worker_roots(&mut rows, temp, vec![]);
        assert_eq!(rows.len(), 1);
        assert_eq!(rows[0].path, canonicalize("/tmp").unwrap());
        let wire = SessionContext::live("s", None, None, peer::Access::default(), rows)
            .unwrap()
            .runtime();
        let wire = json!(wire);
        assert_eq!(wire["filesystem"]["system_tmp"]["source"], "session");
        assert_eq!(wire["access"]["filesystem"]["system_tmp"], "read-only");
    }

    #[test]
    fn a_jailed_session_names_its_private_temp_and_not_the_shared_one() {
        let scratch = Path::new("/var/tmp/vis-turn-test");
        assert!(session_temp(&Policy::default(), scratch).is_none());
        let jailed = Policy {
            enabled: true,
            ..Policy::default()
        };
        let mut rows = Vec::from_iter(session_temp(&jailed, scratch));
        let shared = worker_temp(Path::new("/home/test/.vis"), &jailed);
        add_worker_roots(&mut rows, shared, vec![]);
        let wire = SessionContext::live("s", None, None, peer::Access::default(), rows)
            .unwrap()
            .runtime();
        let wire = json!(wire);
        assert_eq!(
            wire["filesystem"]["session_tmp"]["path"],
            "/var/tmp/vis-turn-test"
        );
        assert_eq!(wire["access"]["filesystem"]["session_tmp"], "read-write");
        assert!(wire["filesystem"].get("system_tmp").is_none());
    }

    #[test]
    fn declared_ids_survive_search_settings_and_policy_narrowing() {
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
        let config = Sandbox::read(&raw).unwrap();
        let rows = named_roots(&config, &scope, &policy).unwrap();
        let context = SessionContext::live("s", None, None, worker_access(&policy), rows).unwrap();
        let wire = json!(context.runtime());
        assert_eq!(
            wire["filesystem"],
            json!({
                "lib":{"source":"declared","path":home.join("library"),"description":"Shared code."},
                "ref":{"source":"declared","path":home.join("reference")},
                "npm":{"source":"declared","path":home.join("npm")},
                "hidden":{"source":"declared","path":home.join("hidden")}
            })
        );
        assert_eq!(
            wire["access"]["filesystem"],
            json!({
                "lib":"read-write","ref":"read-only","npm":"read-write","hidden":"read-write"
            })
        );
        for id in [
            "project",
            "system_tmp",
            "session_tmp",
            "cache_0123456789abcdef",
        ] {
            let reserved = json!({"filesystem":{"roots":[{"id":id,"path":"~/npm"}]},
                "jail":{"filesystem":{"allow":[id]}}});
            let reserved = Sandbox::read(&reserved).unwrap();
            assert!(named_roots(&reserved, &scope, &policy).is_err());
        }
        let narrowed = Policy {
            read_write: vec![home.join("npm")],
            ..policy
        };
        let rows = named_roots(&config, &scope, &narrowed).unwrap();
        assert_eq!(
            rows.len(),
            2,
            "a root the policy does not grant has no name: {rows:?}"
        );
        // With the jail off, a root that the allow list does not name also gets a name.
        let unlisted = Sandbox {
            jail: Default::default(),
            ..config
        };
        let off =
            policy_settings::policy(&unlisted, &scope.root, &home, &dir.join("state")).unwrap();
        let names: Vec<_> = named_roots(&unlisted, &scope, &off)
            .unwrap()
            .into_iter()
            .map(|row| row.name)
            .collect();
        assert_eq!(names, ["lib", "ref", "npm", "hidden", "unlisted"]);
        fs::remove_dir_all(dir).unwrap();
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
            }
            .into(),
            iteration: 2,
            index: 0,
            call: vis_llm_providers::canonical::ToolCall {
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
        payload.insert("ended_at".into(), json!(epoch_ms()));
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

#[cfg(test)]
mod state_read_tests {
    use super::{credential, state_reads};

    #[test]
    fn a_jailed_process_reads_the_state_but_no_credential() {
        let dir = std::env::temp_dir().join(format!("vis-state-reads-{}", std::process::id()));
        std::fs::create_dir_all(dir.join("logs")).unwrap();
        for name in [
            "vis.log",
            "secret.key",
            "gateway.token",
            "vis.mdb",
            "openai-auth.json",
        ] {
            std::fs::write(dir.join(name), "x").unwrap();
        }
        let names: Vec<String> = state_reads(&dir)
            .iter()
            .filter_map(|p| p.file_name()?.to_str().map(str::to_owned))
            .collect();
        std::fs::remove_dir_all(&dir).unwrap();
        assert_eq!(names, ["logs", "vis.log"]);
        assert!(credential("state.yml.bak") && credential("gateway-pair-1.2.0.txt"));
        assert!(!credential("tool-output"));
        assert!(credential("auth"), "account sign-ins live in auth/");
    }
}

#[cfg(test)]
mod shell_state_tests {
    use super::ShellStates;

    #[test]
    fn a_shell_switch_is_read_once_for_each_configuration_generation() {
        let states = ShellStates::default();
        assert_eq!(states.kept("s1", 7), None);
        states.keep("s1", 7, false);
        assert_eq!(states.kept("s1", 7), Some(false));
        assert_eq!(states.kept("s1", 8), None);
        assert_eq!(states.kept("s2", 7), None);
    }
}
