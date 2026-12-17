//! Start the installed worker on its first tool call. Text turns need no worker.

mod automation;
pub(in crate::host) mod bindings;
#[cfg(any(target_os = "macos", target_os = "linux", windows, test))]
pub(in crate::host) mod catalog;
pub(crate) mod checkpoint;
mod digest;
pub(crate) mod doctor;
#[cfg(unix)]
mod egress;
mod extension_scope;
pub(in crate::host) mod interpreter;
pub(crate) mod managed;
mod prompt_cache;
mod prompt_inspector;
#[cfg(test)]
mod proof;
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
use vis_engine::{
    context::{Root, RootMode, RootSource, SessionContext, WorkerAccess},
    driver::{Cancel, Invocation, Run, Tools},
    prompt,
    transcript::ToolResult,
};
use vis_gateway_core::{
    ApiError,
    ports::{Clock, Random},
    services::Configuration,
    store::{ModelPin, NewSession, SessionFacts, Store},
};
use vis_guest::jail::files::{Authority, Identity};
#[cfg(unix)]
use vis_guest::jail::{Jail, Launcher};
use vis_guest::native::{Package, Target};
use vis_guest::{
    Namespace,
    runtime::{self, Descriptor, Object, Role, package},
};
/// Windows loads one copy-in jail per spawn from these resources.
#[cfg(windows)]
type Jail = PathBuf;
use vis_llm_providers::{canonical::ToolDefinition, ports::LocalFuture};
#[cfg(target_os = "linux")]
use vis_policy::Egress;
use vis_policy::{Access, Policy, Rule};
use vis_tools::native::{Scope, Session, ToolPorts};
#[cfg(target_os = "linux")]
use {vis_guest::native::LaunchPurpose, vis_policy::WorkerPaths};

use crate::store::{
    NativeStore,
    guest_files::{Active as AttachmentOwner, GuestFiles},
};

/// Keep a session's gate alive only while a load holds or awaits it.
#[derive(Default)]
struct ScopeLoads {
    sessions: RefCell<BTreeMap<String, std::sync::Weak<Mutex<()>>>>,
}

impl ScopeLoads {
    async fn lock(&self, sid: &str) -> tokio::sync::OwnedMutexGuard<()> {
        let gate = {
            let mut sessions = self.sessions.borrow_mut();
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
    active_prompts: RefCell<BTreeMap<String, Weak<crate::turns::LiveCapabilities>>>,
    resources: Option<PathBuf>,
    /// Why `resources` is absent, with the path that the gateway looked for.
    resources_error: Option<String>,
    /// The provider driver that counts inspected prompts, set after providers start.
    prompt_counter: RefCell<Option<vis_llm::ModelDriver>>,
    pub(crate) shells: sdk_shell::Shells,
    shell_context: vis_tools::native::ShellContext,
    resource_cache: resources::Cache,
    gateway: RefCell<Weak<vis_gateway_core::Gateway>>,
    provider_scopes: provider_scope::Scopes,
    retained: retained::Cache,
    automation_runtimes: RefCell<automation::RuntimeCatalog>,
    extension_reload: Mutex<()>,
    extension_scopes: extension_scope::Scopes,
    /// The skill view of each session that its worker shares.
    skill_gates: skills::SkillGates,
    setting_catalogs: setting_owner::CatalogCache,
    shell_states: ShellStates,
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
            resources_error: resources.as_ref().err().cloned(),
            resources: resources.ok(),
            active_prompts: Default::default(),
            skill_gates: Default::default(),
            setting_catalogs: Default::default(),
            shell_states: Default::default(),
            prompt_counter: Default::default(),
            shells: Default::default(),
            shell_context: Default::default(),
            resource_cache: Default::default(),
            gateway: RefCell::default(),
            provider_scopes: Default::default(),
            retained: Default::default(),
            automation_runtimes: Default::default(),
            extension_reload: Default::default(),
            extension_scopes: Default::default(),
            prompt_cache: Default::default(),
        }
    }

    pub(super) fn attach(self: &Rc<Self>, gateway: &Rc<vis_gateway_core::Gateway>) {
        let previous = self.gateway.replace(Rc::downgrade(gateway));
        if previous.strong_count() == 0 {
            self.schedule_scope_reaper();
            self.start_prompt_warmer();
        }
    }

    /// Live resources for `/metrics`.
    pub(crate) fn gauges(&self) -> Vec<(&'static str, usize)> {
        let (scopes, workers, processes) = self.extension_scopes.counts();
        vec![
            ("env_cache_size", self.retained.idle()),
            ("extension_scopes", scopes),
            ("extension_workers", workers),
            ("extension_processes", processes),
        ]
    }

    pub(crate) fn start_shell_retention(self: &Rc<Self>) {
        sdk_shell::Shells::start_retention(self);
    }

    pub(crate) fn sweep_session_caches(&self) {
        self.skill_gates.sweep();
    }

    pub(crate) async fn release_session(&self, id: &str) {
        drop(self.shell_context.owner_ended(id).await);
        self.retained.release(id);
        self.prompt_cache.release(id);
        self.skill_gates.release(id);
        self.shells.release(|(_, session)| session == id);
        super::extensions::release_worker_views(id);
    }

    /// Load the extension catalog and sync automations. `revoke` first drops the
    /// scopes, workers and views of `root_dir`; a turn that holds one loses its hooks.
    pub(super) fn reload_extensions<'a>(
        &'a self,
        root_dir: Option<String>,
        revoke: bool,
    ) -> vis_gateway_core::services::ApiFuture<'a, vis_gateway_core::extensions::Reload> {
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
            if revoke {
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
            }
            let (home, user) = host_roots(&self.home).map_err(|_| failed())?;
            let mut report = vis_gateway_core::extensions::Reload::default();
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

    pub(crate) async fn runtimes(&self) -> Vec<Value> {
        let mut rows = BTreeMap::new();
        for package in self.packages.iter().filter(|p| can_run(p)) {
            let desc = package.descriptor();
            if let Some(session) = &desc.session {
                let persistent = matches!(&session.state, package::State::Stored { .. });
                // Report this package only, never its new-session fallback or probe errors.
                let available = self.resources.is_some()
                    && interpreter::bind_scope(Arc::clone(package), &self.home)
                        .await
                        .is_ok();
                rows.insert(
                    desc.id.clone(),
                    public_descriptor(desc, &session.tool.name, persistent, available),
                );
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
            super::extensions::directories(&home, &user, root.as_deref())
                .filter(|(scope, _)| discovery_enabled(scope, sources))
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
                    format!("Session runtime is not available: {}. {error}", json!(id)),
                )
                .extra("runtime_id", id.as_str()));
            }
            package
        } else {
            return Err(ApiError::new(
                400,
                "unknown-runtime",
                format!("Unknown session runtime: {}", json!(id)),
            )
            .extra("runtime_id", id));
        };
        interpreter::bind_session(package, &self.home, portable)
            .await
            .map_err(|error| {
                ApiError::new(400, "runtime-unavailable", error.to_string())
                    .extra("runtime_id", id.as_str())
            })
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
        let portable = self.session_fallback(&input, sources, &config).await;
        let id = match input.runtime_id.take() {
            Some(id) => id,
            None => config.runtime().map_err(|_| config_error())?,
        };
        let package = self.bind_session_package(id, portable).await?;
        let id = package.descriptor().id.clone();
        let mut names = super::extensions::builtin_names();
        let root = input.root.as_deref().map(PathBuf::from);
        if let Some(resources) = &self.resources
            && package.descriptor().roles.contains(&Role::Extension)
            && (input.client_extensions.is_some()
                || package.descriptor().discovery.is_som
… stdout clipped …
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
                    self.live.replace(saved.capabilities.take());
                    if let Some(peer) = &entry.worker.peer {
                        peer.peer.bind(self, bindings, shell_on)?;
                    }
                    return Ok(entry.worker);
                }
            }
        }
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
                    named_roots(&raw, &scope, &authority.policy)?,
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
        let descriptor = package.descriptor().clone();
        let (factory, started) = session_peer::live::factory(package, launcher, scope.clone());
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
                .borrow_mut()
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
            handles: bindings.handles.clone(),
            context: SessionContext::default(),
            capabilities: None,
        });
        #[cfg(unix)]
        let proxy = egress::session_proxy(authority.clone(), self.home.clone()).await?;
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
                    egress: egress::egress(proxy.as_deref()),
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
            other_callbacks: None,
            skills: Some(self.skills.clone()),
        };
        let session = Session::start(
            scope,
            ports,
            factory,
            descriptor,
            self.tool_name.clone(),
            Object::from_iter([("timeout_ms".into(), 300_000.into())]),
            |_, _| {},
        )
        .await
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
            add_worker_roots(&mut rows, worker_reads(&self.home, &policy), named_roots.1);
            rows
        } else {
            vec![]
        };
        let sid = &self.facts.session.id;
        let id = &self.facts.session.runtime_id;
        let vc = root_dir.to_str().map_or("none", crate::host::vc::vcs_kind);
        self.session_context.replace(
            SessionContext::live(
                sid,
                Some(id.clone()),
                Some(vc.into()),
                worker_access(&policy),
                filesystem_roots,
            )
            .map_err(io::Error::other)?,
        );
        let peer = started
            .take()
            .ok_or_else(|| io::Error::other("Session peer did not start."))?;
        peer.bind(self, bindings, has_shell)?;
        let context = self.session_context.borrow().clone();
        peer.configure(context.runtime()).await?;
        let live = session_peer::live::Live::start(peer, self).await?;
        if let Some(saved) = &mut continuity {
            saved.context.clone_from(&self.session_context.borrow());
        }
        Ok(retained::Worker {
            session,
            continuity,
            saved: false,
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

/// Shell output is served by task ID, never by a log directory grant.
fn worker_reads(_state: &Path, policy: &Policy) -> Vec<PathBuf> {
    let mut paths: Vec<PathBuf> = Vec::new();
    #[cfg(unix)]
    if let Ok(tmp) = canonicalize("/tmp")
        && !_state.starts_with(&tmp)
    {
        paths.push(tmp);
    }
    paths.retain(|path| {
        policy
            .file_refusal(
                vis_policy::Scope {
                    root: Path::new(""),
                    scratch: None,
                },
                path,
                Access::Read,
                false,
            )
            .is_none()
    });
    paths
}

fn add_worker_roots(rows: &mut Vec<Root>, reads: Vec<PathBuf>, caches: Vec<Value>) {
    for path in reads {
        if !rows.iter().any(|row| row.path == path) {
            rows.push(Root {
                name: "system_tmp".into(),
                source: RootSource::Session,
                path,
                mode: Some(RootMode::ReadOnly),
                description: None,
            });
        }
    }
    // Cache inventory is descriptive. Never turn it into a file-tool grant.
    for cache in caches {
        let Some(path) = cache.get("path").and_then(Value::as_str) else {
            continue;
        };
        if !rows.iter().any(|row| row.path == Path::new(path)) {
            let hash = vis_codec::etag::sha256_hex(path.as_bytes());
            rows.push(Root {
                name: format!("cache_{hash:.16}"),
                source: RootSource::BuiltIn,
                path: path.into(),
                mode: None,
                description: None,
            });
        }
    }
}

fn worker_access(policy: &Policy) -> WorkerAccess {
    let mut access = WorkerAccess {
        jailed: policy.enabled,
        ..WorkerAccess::default()
    };
    for (key, rules) in [
        ("read", &policy.deny_read),
        ("write", &policy.deny_write),
        ("exec", &policy.deny_exec),
    ] {
        if !rules.is_empty() {
            access.deny.insert(
                key.into(),
                rules.iter().map(|rule| rule.as_str().to_owned()).collect(),
            );
        }
    }
    let net = &policy.network;
    if *net != Default::default() {
        let rules: Vec<_> = net
            .rules
            .iter()
            .map(|rule| {
                let allow: Vec<_> = rule
                    .allow
                    .iter()
                    .map(|item| json!({"method":item.method,"path":item.path}))
                    .collect();
                json!({"host":rule.host,"methods":rule.methods,"ports":rule.ports,"allow":allow})
            })
            .collect();
        access.network = Some(Object::from_iter([
            ("allowed_domains".into(), json!(net.allowed_domains)),
            ("denied_domains".into(), json!(net.denied_domains)),
            ("exclude_domains".into(), json!(net.exclude_domains)),
            ("allow_private".into(), json!(net.allow_private)),
            ("inbound_ports".into(), json!(net.inbound)),
            ("rules".into(), Value::Array(rules)),
        ]));
    }
    access
}

/// Search preferences do not change the worker's file grants.
fn named_roots(raw: &Value, scope: &Scope, policy: &Policy) -> io::Result<Vec<Root>> {
    let mut names = vec!["project".to_owned(), "system_tmp".to_owned()];
    let mut rows = Vec::new();
    // With the jail off, each declared root applies, not only the allowed roots.
    for declared in policy_settings::declared_roots(raw, &scope.root, &scope.home, policy.enabled)?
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
    if policy.enabled {
        policy.read_only.extend(state_reads(state));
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
        let vars = env::vars();
        #[cfg(windows)]
        let vars = vars.map(|(key, value)| (key.to_ascii_uppercase(), value));
        let mut values: BTreeMap<_, _> = vars.filter(|(key, _)| !key.starts_with("VIS_")).collect();
        if let Some(home) = crate::shell_profile::home() {
            crate::shell_profile::extend(&mut values, &home);
            values.insert("HOME".into(), home.to_string_lossy().into_owned());
        }
        let dirs = crate::shell_profile::paths();
        if !dirs.is_empty()
            && let Ok(path) = env::join_paths(dirs)
        {
            values.insert("PATH".into(), path.to_string_lossy().into_owned());
        }
        Ok(values)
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
    let mut dirs: Vec<PathBuf> = Vec::new();
    for dir in [home.join(".cargo/bin")]
        .into_iter()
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
    fn with_proxy(mut self, proxy: Option<Arc<crate::host::extensions::Proxy>>) -> Self {
        if let Some(proxy) = proxy {
            self.proxy = egress::variables(&proxy).collect();
            self._keep = Some(proxy);
        }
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
            let mut dirs = Vec::new();
            for dir in crate::shell_profile::paths_for(Some(&self.home))
                .into_iter()
                .chain(env::split_paths(&path))
            {
                if dir.is_absolute() && !dirs.contains(&dir) {
                    dirs.push(dir);
                }
            }
            let path = env::join_paths(dirs).map_or(path, |v| v.to_string_lossy().into_owned());
            let mut values = crate::shell_profile::windows_values(&self.home);
            values.extend(
                [
                    ("HOME", home.clone()),
                    ("USERPROFILE", home),
                    ("PATH", path),
                    ("PATHEXT", ".COM;.EXE;.BAT;.CMD;.PS1".into()),
                    ("SystemRoot", system.clone()),
                    ("windir", system.clone()),
                    ("ComSpec", format!(r"{system}\System32\cmd.exe")),
                    ("ProgramFiles", programs),
                ]
                .map(|(key, value)| (key.to_owned(), value)),
            );
            Ok(values)
        }
        #[cfg(not(windows))]
        {
            // The gateway variables that a jailed command may read: no secret,
            // proxy, loader or Vis name (`requestable_worker_env`), so `JAVA_HOME`
            // and the locale reach Bash as in a terminal.
            let mut env: BTreeMap<String, String> = env::vars()
                .filter(|(key, _)| vis_guest::native::requestable_worker_env(key))
                .collect();
            crate::shell_profile::extend(&mut env, &self.home);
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
        fs::create_dir_all(home.join(".local/bin")).unwrap();
        let path = jailed_path(&home);
        let bare = jailed_path(&home.join("none"));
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

    #[cfg(unix)]
    #[test]
    fn worker_reads_system_temp_but_never_shell_logs() {
        let tmp = canonicalize("/tmp").unwrap();
        let state = Path::new("/home/test/.vis");
        let mut policy = Policy::default();
        let roots = worker_reads(state, &policy);
        assert!(roots.contains(&tmp));
        assert_eq!(roots.len(), 1);
        assert!(
            !roots
                .iter()
                .any(|path| path.ends_with("shell") || path.ends_with("shell/two"))
        );
        policy.deny_read.push(Rule::literal(tmp.clone()).unwrap());
        assert!(!worker_reads(state, &policy).contains(&tmp));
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
        let public = Cell::new("");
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
        let published = Cell::new(false);
        let publish = || published.set(true);
        configure_public(&lease, &hub, "s", configure, publish)
            .await
            .unwrap();
        assert!(!published.get());
        cache.release("s");
        drop(fence);
        configure_public(&lease, &hub, "s", async { Ok(()) }, publish)
            .await
            .unwrap();
        assert!(!published.get());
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
}

#[cfg(test)]
mod repair_tests {
    use super::*;
    use vis_engine::driver::{Invocation, Run};
    use vis_guest::runtime::{
        Descriptor, Eval, Evaluation, Operation, Role, Runtime, RuntimeFuture, RuntimeWorker,
    };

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
                        value: None,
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
        let result = session
            .run(Invocation {
                run: Run {
                    session_id: "session".into(),
                    turn_id: "turn".into(),
                    run_id: "run".into(),
                },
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
    use vis_guest::jail::userns::Namespaces;

    #[test]
    fn a_refused_user_namespace_ends_the_turn_with_the_cause() {
        let error = io::Error::other("bwrap: setting up uid map: Permission denied");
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
        let reads = worker_reads(Path::new("/home/test/.vis"), &Policy::default());
        add_worker_roots(&mut rows, reads, vec![]);
        assert_eq!(rows.len(), 1);
        assert_eq!(rows[0].path, canonicalize("/tmp").unwrap());
        let wire = SessionContext::live("s", None, None, WorkerAccess::default(), rows)
            .unwrap()
            .runtime();
        assert_eq!(wire["filesystem"]["system_tmp"]["source"], "session");
        assert_eq!(wire["access"]["filesystem"]["system_tmp"], "read-only");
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
        let rows = named_roots(&raw, &scope, &policy).unwrap();
        let context = SessionContext::live("s", None, None, worker_access(&policy), rows).unwrap();
        let wire = context.runtime();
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
        for id in ["project", "system_tmp", "cache_0123456789abcdef"] {
            let reserved = json!({"filesystem":{"roots":[{"id":id,"path":"~/npm"}]},
                "jail":{"filesystem":{"allow":[id]}}});
            assert!(named_roots(&reserved, &scope, &policy).is_err());
        }
        let narrowed = Policy {
            read_write: vec![home.join("npm")],
            ..policy
        };
        let rows = named_roots(&raw, &scope, &narrowed).unwrap();
        assert_eq!(
            rows.len(),
            2,
            "a root the policy does not grant has no name: {rows:?}"
        );
        // With the jail off, a root that the allow list does not name also gets a name.
        let mut off_raw = raw.clone();
        off_raw["jail"] = json!({});
        let off =
            policy_settings::policy(&off_raw, &scope.root, &home, &dir.join("state")).unwrap();
        let names: Vec<_> = named_roots(&off_raw, &scope, &off)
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
            },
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
