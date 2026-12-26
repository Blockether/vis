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
    use std::sync::atomic::{AtomicU32, Ordering};
    use tokio::sync::Mutex;
    use vis_guest::native::{
        CallbackCancel, HostCalls, HostFailure, HostRequest, SharedExtension, SharedPackage,
    };
    use vis_guest::runtime::{Capabilities, Fault};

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
                            && item.built_in.is_none()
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
            let process = start(owner, &self.session).await.inspect_err(|error| {
                self.log(format_args!(
                    "Could not start shared extension worker: {error}"
                ));
            })?;
            *slot = process.clone().map_or(Process::Unsupported, Process::Live);
            Ok(process)
        }

        pub(in super::super) async fn package(
            self: &Arc<Self>,
            runtime: Arc<Package>,
            resources: &Path,
            prepared: &Prepared,
        ) -> io::Result<Option<(Box<dyn RuntimeWorker>, Capabilities)>> {
            if self.packages < 2 {
                return Ok(None);
            }
            let mut environment = prepared.variables.clone();
            environment.insert("TMPDIR".into(), text(&prepared.run)?.to_owned());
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
                next: AtomicU32::new(0),
                services: prepared.services.clone(),
                namespace: prepared.namespace.clone(),
                environment,
            };
            let Some((wire, hello)) = lane.open().await? else {
                return Ok(None);
            };
            let lane = Arc::new(lane);
            let worker = installed::supervise(
                Arc::new(wire),
                hello.clone(),
                self.session.clone(),
                lane.name.clone(),
                move || Box::pin(lane.clone().reopen()),
            );
            Ok(Some((worker, hello)))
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

    /// The host authority of an installed package.
    struct InstalledLane {
        pool: Arc<Pool>,
        runtime: Arc<Package>,
        resources: PathBuf,
        user: PathBuf,
        home: Option<PathBuf>,
        hello_limits: Object,
        name: String,
        next: AtomicU32,
        services: Arc<dyn HostCalls>,
        namespace: Namespace,
        environment: BTreeMap<String, String>,
    }

    impl InstalledLane {
        async fn reopen(self: Arc<Self>) -> Result<(Arc<dyn RuntimeWorker>, Capabilities), Fault> {
            let (wire, hello) = self
                .open()
                .await
                .map_err(|err| installed::worker_fault(err.to_string()))?
                .ok_or_else(|| {
                    installed::worker_fault("The replacement worker cannot host packages.")
                })?;
            Ok((Arc::new(wire), hello))
        }

        async fn open(&self) -> io::Result<Option<(SharedPackage, Capabilities)>> {
            let index = self.next.fetch_add(1, Ordering::SeqCst);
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

    /// What the shared process needs from the package that starts it.
    pub(in super::super) struct Owner<'a> {
        pub runtime: Arc<Package>,
        pub resources: &'a Path,
        pub user: &'a Path,
        /// The Vis home. Without it the process cannot run without the jail.
        pub home: Option<&'a Path>,
        pub hello_limits: &'a Object,
    }

    async fn start(owner: Owner<'_>, session: &str) -> io::Result<Option<SharedExtension>> {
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
            variables: BTreeMap::new(),
            mode: JailMode::Off,
            home: home.map(Path::to_owned),
        })
        .await?;
        let mut peer = PackageRuntime::new(
            runtime,
            run.clone(),
            run,
            vis_tools::native::track_workers(Arc::new(launch), session, "Shared extensions"),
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
