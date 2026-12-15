//! Share one unconfined runtime process among the installed packages of one session.

#[cfg(not(unix))]
#[derive(Default)]
pub(super) struct Pool;
#[cfg(not(unix))]
impl Pool {
    pub(super) fn new(_: &[super::Snapshot], _: &str) -> Self {
        Self
    }
}

#[cfg(unix)]
pub(super) use unix::{Owner, Pool};

#[cfg(unix)]
mod unix {
    use super::super::*;
    use std::cell::{Cell, RefCell};
    use tokio::sync::Mutex;
    use vis_guest::native::{
        CallbackCancel, HostCalls, HostFailure, HostRequest, SharedExtension, SharedPackage,
    };
    use vis_guest::runtime::{Capabilities, Fault, RuntimeFuture};

    #[derive(Default)]
    enum Process {
        #[default]
        Empty,
        Unsupported,
        Live(SharedExtension),
    }

    /// The unconfined worker of the session, shared when two or more packages
    /// can use it. With the jail off, the grants do not change the process:
    /// it runs as the user. Each package gets its programs in its own lane.
    #[derive(Default)]
    pub(in super::super) struct Pool {
        packages: usize,
        process: Mutex<Process>,
        session: String,
    }

    struct ProcessHost {
        scratch: Scratch,
    }
    impl HostCalls for ProcessHost {
        fn call(
            &self,
            _: HostRequest,
            _: CallbackCancel,
        ) -> Result<vis_guest::HostResult, HostFailure> {
            Err(HostFailure)
        }
    }

    fn failure(fault: Fault) -> io::Error {
        io::Error::other(fault.message)
    }

    impl Pool {
        /// Count the packages that can share: installed packages and loose files.
        pub(in super::super) fn new(snapshots: &[Snapshot], session: &str) -> Self {
            Self {
                packages: snapshots
                    .iter()
                    .filter(|item| {
                        item.native_entry.is_none()
                            && (item.loose_review.is_some()
                                || item.vis_home.is_some() && item.source_dir.is_none())
                    })
                    .count(),
                process: Mutex::default(),
                session: session.to_owned(),
            }
        }

        fn log(&self, message: std::fmt::Arguments<'_>) {
            vis_guest::log::line(Some(&self.session), message);
        }

        async fn process(&self, owner: Owner<'_>) -> io::Result<Option<SharedExtension>> {
            if self.packages < 2 {
                return Ok(None);
            }
            let mut slot = self.process.lock().await;
            match &*slot {
                Process::Unsupported => return Ok(None),
                Process::Live(process) if process.is_active() => return Ok(Some(process.clone())),
                Process::Empty | Process::Live(_) => {}
            }
            if matches!(*slot, Process::Live(_)) {
                self.log(format_args!(
                    "Respawning shared extension worker: previous worker stopped."
                ));
            }
            let process = start(owner).await.inspect_err(|error| {
                self.log(format_args!(
                    "Could not start shared extension worker: {error}"
                ));
            })?;
            *slot = process.clone().map_or(Process::Unsupported, Process::Live);
            Ok(process)
        }

        pub(in super::super) async fn package(
            self: &Rc<Self>,
            runtime: Arc<Package>,
            resources: &Path,
            prepared: &Prepared,
        ) -> io::Result<Option<(Box<dyn RuntimeWorker>, Capabilities)>> {
            if self.packages < 2 {
                return Ok(None);
            }
            let mut environment =
                BTreeMap::from([("TMPDIR".into(), text(&prepared.run)?.to_owned())]);
            if let Some(directory) = &prepared.state_directory {
                environment.insert("VIS_HOME".into(), directory.clone());
            }
            if !prepared.programs.is_empty() {
                environment.insert(
                    "VIS_EXTENSION_EXECUTABLES".into(),
                    json!(prepared.programs).to_string(),
                );
            }
            let lane = InstalledLane {
                pool: self.clone(),
                runtime,
                resources: resources.to_owned(),
                user: prepared.user.clone(),
                home: prepared.vis_home.clone(),
                hello_limits: prepared.hello_limits.clone(),
                name: prepared.owner.clone(),
                next: Cell::new(0),
                services: prepared.services.clone(),
                namespace: prepared.namespace.clone(),
                environment,
                bind: prepared.bind.clone(),
            };
            let Some((wire, hello)) = lane.open().await? else {
                return Ok(None);
            };
            let worker = Installed {
                lane,
                live: RefCell::new(Rc::new(wire)),
                hello: hello.clone(),
                bound: RefCell::new(None),
                closed: Cell::new(false),
                restart: Mutex::new(()),
            };
            Ok(Some((Box::new(worker), hello)))
        }

        /// Reserve the lane `name` in the current shared process.
        /// `None` when this session does not share, or the runtime cannot.
        pub(in super::super) async fn lane(
            &self,
            owner: Owner<'_>,
            name: String,
            host: Arc<dyn HostCalls>,
            namespace: Namespace,
            environment: BTreeMap<String, String>,
        ) -> io::Result<Option<(SharedPackage, Capabilities)>> {
            let Some(process) = self.process(owner).await? else {
                return Ok(None);
            };
            let package = process
                .package(name, host, namespace, environment)
                .map_err(failure)?;
            Ok(Some((package, process.capabilities().map_err(failure)?)))
        }
    }

    /// The original bind and host authority of an installed package.
    struct InstalledLane {
        pool: Rc<Pool>,
        runtime: Arc<Package>,
        resources: PathBuf,
        user: PathBuf,
        home: Option<PathBuf>,
        hello_limits: Object,
        name: String,
        next: Cell<u32>,
        services: Arc<dyn HostCalls>,
        namespace: Namespace,
        environment: BTreeMap<String, String>,
        bind: Bind,
    }

    impl InstalledLane {
        async fn open(&self) -> io::Result<Option<(SharedPackage, Capabilities)>> {
            let index = self.next.get();
            self.next.set(index.saturating_add(1));
            self.pool
                .lane(
                    Owner {
                        runtime: self.runtime.clone(),
                        resources: &self.resources,
                        user: &self.user,
                        home: self.home.as_deref(),
                        hello_limits: &self.hello_limits,
                    },
                    format!("{}#{index}", self.name),
                    self.services.clone(),
                    self.namespace.clone(),
                    self.environment.clone(),
                )
                .await
        }
    }

    struct Installed {
        lane: InstalledLane,
        live: RefCell<Rc<SharedPackage>>,
        hello: Capabilities,
        bound: RefCell<Option<Value>>,
        closed: Cell<bool>,
        restart: Mutex<()>,
    }

    fn worker_fault(message: impl Into<String>) -> Fault {
        Fault {
            code: "extension-worker".into(),
            message: message.into(),
            data: None,
        }
    }

    impl Installed {
        async fn current(&self) -> Result<Rc<SharedPackage>, Fault> {
            let _restart = self.restart.lock().await;
            if self.closed.get() {
                return Err(worker_fault("The extension scope is closed."));
            }
            let prior = self.live.borrow().clone();
            if prior.is_active() {
                return Ok(prior);
            }
            // Finish closing the old lane before the new one can use its host services.
            prior.abort();
            let next = self.rebind().await.inspect_err(|error| {
                self.lane.pool.log(format_args!(
                    "Could not rebind extension {:?}: {}",
                    self.lane.name, error.message
                ));
            })?;
            self.live.replace(next.clone());
            Ok(next)
        }

        async fn rebind(&self) -> Result<Rc<SharedPackage>, Fault> {
            let Some((next, hello)) = self
                .lane
                .open()
                .await
                .map_err(|err| worker_fault(err.to_string()))?
            else {
                return Err(worker_fault("The replacement worker cannot host packages."));
            };
            if hello != self.hello || self.closed.get() {
                return Err(worker_fault(
                    "The runtime capabilities changed after restart.",
                ));
            }
            let bound = next.request(Frame::Bind(self.lane.bind.clone())).await?;
            if self.bound.borrow().as_ref() != Some(&bound) || self.closed.get() {
                return Err(worker_fault("The runtime binding changed after restart."));
            }
            Ok(Rc::new(next))
        }

        async fn exchange(&self, op: Frame) -> Result<Value, Fault> {
            if matches!(op, Frame::Stop {}) {
                self.abort();
                return Ok(Value::Null);
            }
            if matches!(op, Frame::Cancel { .. }) {
                let wire = self.live.borrow().clone();
                return wire.request(op).await;
            }
            let binding = matches!(op, Frame::Bind(_));
            let value = self.current().await?.request(op).await?;
            if binding {
                // `finish` still validates the original bind and installs its grants.
                self.bound.replace(Some(value.clone()));
            }
            Ok(value)
        }

        async fn nested(&self, call: Call, parent: Option<CallId>) -> Result<Value, Fault> {
            let wire = if parent.is_some() {
                self.live.borrow().clone()
            } else {
                self.current().await?
            };
            wire.nested_call(call, parent).await
        }
    }

    impl RuntimeWorker for Installed {
        fn abort(&self) {
            self.closed.set(true);
            self.live.borrow().abort();
        }

        fn is_active(&self) -> bool {
            !self.closed.get() && self.live.borrow().is_active()
        }

        fn process_key(&self) -> usize {
            self.live.borrow().process_key()
        }

        fn is_busy(&self) -> bool {
            self.live.borrow().is_busy()
        }

        fn request(&self, op: Frame) -> RuntimeFuture<'_, Value> {
            Box::pin(self.exchange(op))
        }

        fn timed_call(&self, call: Call, timeout_ms: u64) -> RuntimeFuture<'_, Value> {
            Box::pin(async move { self.current().await?.timed_call(call, timeout_ms).await })
        }

        fn nested_call(&self, call: Call, parent: Option<CallId>) -> RuntimeFuture<'_, Value> {
            Box::pin(self.nested(call, parent))
        }
    }

    /// What the shared process needs from the package that starts it.
    pub(in super::super) struct Owner<'a> {
        pub runtime: Arc<Package>,
        pub resources: &'a Path,
        pub user: &'a Path,
        /// The Vis home. Without it the process cannot run without the jail.
        pub home: Option<&'a Path>,
        pub hello_limits: &'a Object,
    }

    async fn start(owner: Owner<'_>) -> io::Result<Option<SharedExtension>> {
        let Owner {
            runtime,
            resources,
            user,
            home,
            hello_limits,
        } = owner;
        let (id, path) = crate::host::runtime::scratch::create("vis-ext-")?;
        let host = Arc::new(ProcessHost {
            scratch: Scratch(path),
        });
        let run = host.scratch.0.clone();
        let launch = installed_launch(InstalledLaunch {
            resources,
            run: &run,
            user: user.to_owned(),
            boot: runtime.boot_paths(),
            policy: Policy::default(),
            state_directory: None,
            programs: BTreeMap::new(),
            mode: JailMode::Off,
            home: home.map(Path::to_owned),
        })
        .await?;
        let mut peer = PackageRuntime::new(
            runtime,
            run.clone(),
            run,
            Arc::new(launch),
            host,
            Namespace(id),
        );
        if let Some(logs) = home.and_then(crate::host::runtime::worker_log_dir) {
            peer = peer.with_logs(logs);
        }
        let hello = Hello {
            protocol_version: PROTOCOL_VERSION,
            role: Role::Extension,
            limits: hello_limits.clone(),
        };
        match SharedExtension::start(peer, hello).await {
            Ok(process) => Ok(Some(process)),
            Err(fault) if fault.code == "unsupported" => Ok(None),
            Err(fault) => Err(failure(fault)),
        }
    }
}

#[cfg(all(unix, test))]
mod tests;
