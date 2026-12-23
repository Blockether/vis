//! Restart a loose peer when its worker exits.

use super::*;
use crate::host::extensions::loose_review::worker::{
    Access, Environment, Launch, Proxy, Services, ShellHost, Shells,
};
use std::sync::atomic::{AtomicBool, Ordering};
use vis_codec::lock::Lock;
use vis_guest::runtime::{Fault, RuntimeFuture};

pub(in super::super) struct WorkerLaunch {
    pub runtime: Arc<Package>,
    pub home: PathBuf,
    pub identity: loose_review::Identity,
    pub user: PathBuf,
    pub root: Option<PathBuf>,
    pub sources: ConfigSources,
    pub jail: Jail,
    pub run: PathBuf,
    pub policy: Policy,
    pub boot: Vec<PathBuf>,
    pub bind: Bind,
    pub hello_limits: Object,
    pub session: String,
    pub namespace: Namespace,
    pub services: Arc<dyn HostCalls>,
    /// The shared process of the session, when the jail is off.
    #[cfg(unix)]
    pub shared: Option<Shared>,
}

/// A loose extension that binds as a lane of the session's shared process.
/// Each restart takes a new lane name: a process does not reuse one.
#[cfg(unix)]
pub(in super::super) struct Shared {
    pub pool: Arc<pool::Pool>,
    pub resources: PathBuf,
    pub owner: String,
    pub lanes: std::sync::atomic::AtomicU32,
}

struct Live {
    wire: Arc<dyn RuntimeWorker>,
    _files: Scratch,
}

struct Managed {
    launch: WorkerLaunch,
    live: Lock<Live>,
    bound: Bound,
    hello: Capabilities,
    closed: AtomicBool,
    restart: tokio::sync::Mutex<()>,
}

impl WorkerLaunch {
    pub async fn start(self) -> io::Result<(Box<dyn RuntimeWorker>, Capabilities, Bound)> {
        let (live, hello, bound) = self.launch().await?;
        let worker = Box::new(Managed {
            launch: self,
            live: Lock::new(live),
            bound: bound.clone(),
            hello: hello.clone(),
            closed: AtomicBool::new(false),
            restart: tokio::sync::Mutex::new(()),
        });
        Ok((worker, hello, bound))
    }

    async fn worker_access(&self) -> io::Result<(Arc<Access>, Policy)> {
        let (home, user, identity, declaration, runtime, mut policy) = (
            self.home.clone(),
            self.user.clone(),
            self.identity.clone(),
            Value::Object(self.bind.declaration.clone()),
            self.runtime.clone(),
            self.policy.clone(),
        );
        let environment = if declaration
            .pointer("/permissions/env")
            .unwrap_or(&Value::Null)
            .as_array()
            .is_some_and(|names| !names.is_empty())
        {
            Environment::load(&home, self.root.as_deref(), self.sources).await
        } else {
            None
        };
        #[cfg(unix)]
        if let JailMode::On(network) =
            jail_mode(&self.home, self.root.as_deref(), self.sources).await
        {
            policy.network = network;
        }
        let root = self.root.clone();
        tokio::task::spawn_blocking(move || {
            // A frozen declaration may finish binding after an edit, without new grants.
            let declaration = if identity.source_current() {
                declaration
            } else {
                Value::Null
            };
            let files = grants::policy(
                grants::rows(&declaration)?,
                root.as_deref(),
                None,
                &user,
                &home,
            )?;
            policy.read_only.extend(files.read_only);
            policy.read_write.extend(files.read_write);
            let access = Access::start(
                home,
                user,
                identity,
                &declaration,
                &policy,
                &runtime,
                environment,
            )?;
            Ok::<_, io::Error>((access, policy))
        })
        .await
        .map_err(io::Error::other)?
    }

    async fn launch(&self) -> io::Result<(Live, Capabilities, Bound)> {
        let (access, mut policy) = self.worker_access().await?;
        let id = crate::server::NativeRandom
            .uuid()
            .ok_or_else(|| bad("Cannot generate a worker authority ID."))?;
        let path = self
            .run
            .parent()
            .ok_or_else(|| bad("Use a private worker directory."))?
            .join(id);
        fs::DirBuilder::new().mode(0o700).create(&path)?;
        let files = Scratch(path);
        let path = Launch::path(access.approved_programs(), &files.0, &mut policy)?;
        let (proxy, egress) = {
            let proxy = Arc::new(Proxy::start(self.home.clone(), policy.network.clone()).await?);
            let egress = Egress::Proxy {
                port: proxy.port,
                loopback: false,
                loopback_deny: vec![],
            };
            (Some(proxy), egress)
        };
        let mut programs = access.programs();
        programs.extend(interpreter::programs(&self.runtime));
        let profile = restricted_profile(&policy, &self.boot, &self.run, egress, &programs)?;
        let shells = Shells::start(
            ShellHost {
                jail: self.jail.clone(),
                profile: profile.clone(),
                user: self.user.clone(),
                run: self.run.clone(),
                logs: files.0.join("shell-logs"),
                session: self.session.clone(),
                namespace: self.namespace.clone(),
                path: path.clone(),
                proxy: proxy.clone(),
            },
            access.clone(),
        )?;
        let jail = launcher(
            self.jail.clone(),
            self.user.clone(),
            &self.run,
            self.boot.clone(),
            profile,
        );
        let services = Arc::new(Services {
            inner: self.services.clone(),
            access: access.clone(),
            _proxy: proxy.clone(),
            shells,
        });
        #[cfg(unix)]
        if let Some(shared) = &self.shared
            && let Some((wire, hello)) = self
                .lane(shared, &access, proxy.as_deref(), services.clone())
                .await?
        {
            // An older runtime refuses a loose lane: give it its own worker.
            match wire.bind(self.bind.clone()).await {
                Err(error) if error.code == "unsupported" => wire.abort(),
                bound => {
                    let bound = bound.map_err(fault_io)?;
                    check_bind(&Value::Object(self.bind.declaration.clone()), &bound)?;
                    if let Some(proxy) = proxy {
                        proxy.bind();
                    }
                    return Ok((
                        Live {
                            wire: Arc::new(wire),
                            _files: files,
                        },
                        hello,
                        bound,
                    ));
                }
            }
        }
        let launcher = Arc::new(Launch {
            jail,
            access: Some(access.clone()),
            programs: BTreeMap::new(),
            proxy: proxy.clone(),
            path: Some(path),
            homes: Default::default(),
        });
        let wire = PackageRuntime::new(
            self.runtime.clone(),
            self.run.clone(),
            self.run.clone(),
            launcher,
            services,
            self.namespace.clone(),
        )
        .start(self.runtime.descriptor().clone(), Role::Extension)
        .await
        .map_err(fault_io)?;
        let hello = wire
            .hello(Hello {
                protocol_version: PROTOCOL_VERSION,
                role: Role::Extension,
                limits: self.hello_limits.clone(),
            })
            .await
            .map_err(fault_io)?;
        let bound = wire.bind(self.bind.clone()).await.map_err(fault_io)?;
        check_bind(&Value::Object(self.bind.declaration.clone()), &bound)?;
        if let Some(proxy) = proxy {
            proxy.bind();
        }
        Ok((
            Live {
                wire: Arc::from(wire),
                _files: files,
            },
            hello,
            bound,
        ))
    }
}

#[cfg(unix)]
impl WorkerLaunch {
    /// Reserve a new lane in the shared process. The lane gets what the
    /// launch of its own worker would set: scratch, approved environment,
    /// reviewed programs and proxy.
    async fn lane(
        &self,
        shared: &Shared,
        access: &Access,
        proxy: Option<&Proxy>,
        services: Arc<Services>,
    ) -> io::Result<Option<(vis_guest::native::SharedPackage, Capabilities)>> {
        let run = text(&self.run)?.to_owned();
        let mut environment = access.environment().clone();
        environment.insert("TMPDIR".into(), run.clone());
        environment.insert("VIS_HOME".into(), run);
        environment.insert(
            "VIS_EXTENSION_EXECUTABLES".into(),
            json!(access.approved_programs()).to_string(),
        );
        if let Some(proxy) = proxy {
            environment.extend(proxy.environment());
        }
        let lane = shared.lanes.fetch_add(1, Ordering::SeqCst);
        let owner = pool::Owner {
            runtime: self.runtime.clone(),
            resources: &shared.resources,
            user: &self.user,
            home: Some(&self.home),
            hello_limits: &self.hello_limits,
        };
        shared
            .pool
            .lane(
                owner,
                format!("{}#{lane}", shared.owner),
                services,
                self.namespace.clone(),
                environment,
            )
            .await
    }
}

fn fault_io(error: Fault) -> io::Error {
    io::Error::other(error.message)
}

fn fault(error: io::Error) -> Fault {
    Fault {
        code: "extension-worker".into(),
        message: error.to_string(),
        data: None,
    }
}

impl Managed {
    fn wire(&self) -> Arc<dyn RuntimeWorker> {
        self.live.lock().wire.clone()
    }

    async fn current(&self) -> Result<Arc<dyn RuntimeWorker>, Fault> {
        let _restart = self.restart.lock().await;
        if self.closed.load(Ordering::SeqCst) {
            return Err(fault(bad("The extension scope is closed.")));
        }
        let prior = self.wire();
        if prior.is_active() {
            return Ok(prior);
        }
        prior.abort();
        let (next, hello, bound) = self
            .launch
            .launch()
            .await
            .inspect_err(|error| {
                vis_guest::log::line(
                    Some(&self.launch.session),
                    format_args!("Could not restart loose extension: {error}"),
                );
            })
            .map_err(fault)?;
        if self.closed.load(Ordering::SeqCst) || self.hello != hello || self.bound != bound {
            next.wire.abort();
            let error = if self.closed.load(Ordering::SeqCst) {
                "The extension scope is closed."
            } else {
                "The runtime binding changed after restart."
            };
            vis_guest::log::line(
                Some(&self.launch.session),
                format_args!("Could not restart loose extension: {error}"),
            );
            return Err(fault(bad(error)));
        }
        let wire = next.wire.clone();
        self.live.replace(next);
        Ok(wire)
    }
}

impl RuntimeWorker for Managed {
    fn abort(&self) {
        self.closed.store(true, Ordering::SeqCst);
        self.wire().abort();
    }
    fn is_active(&self) -> bool {
        !self.closed.load(Ordering::SeqCst) && self.wire().is_active()
    }
    fn is_busy(&self) -> bool {
        self.wire().is_busy()
    }
    fn request(&self, op: Frame) -> RuntimeFuture<'_, Value> {
        Box::pin(async move { self.current().await?.request(op).await })
    }
    fn timed_call(&self, call: Call, timeout_ms: u64) -> RuntimeFuture<'_, Value> {
        Box::pin(async move { self.current().await?.timed_call(call, timeout_ms).await })
    }
    fn nested_call(&self, call: Call, parent: Option<CallId>) -> RuntimeFuture<'_, Value> {
        Box::pin(async move {
            let peer = if parent.is_some() {
                self.wire()
            } else {
                self.current().await?
            };
            peer.nested_call(call, parent).await
        })
    }
}
