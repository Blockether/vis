//! Share one unconfined runtime process among the installed packages of one session.

#[cfg(not(unix))]
#[derive(Default)]
pub(super) struct Pool;
#[cfg(not(unix))]
impl Pool {
    pub(super) fn new(_: &[super::Snapshot]) -> Self {
        Self
    }
}

#[cfg(unix)]
pub(super) use unix::Pool;

#[cfg(unix)]
mod unix {
    use super::super::*;
    use tokio::sync::OnceCell;
    use vis_guest::native::{CallbackCancel, HostCalls, HostFailure, HostRequest, SharedExtension};
    use vis_guest::runtime::{Capabilities, Fault};

    type Process = Rc<OnceCell<Option<SharedExtension>>>;

    /// The unconfined worker of the session, shared when two or more packages
    /// can use it. With the jail off, the grants do not change the process:
    /// it runs as the user. Each package gets its programs in its own lane.
    #[derive(Default)]
    pub(in super::super) struct Pool {
        packages: usize,
        process: Process,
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
        pub(in super::super) fn new(snapshots: &[Snapshot]) -> Self {
            Self {
                packages: snapshots
                    .iter()
                    .filter(|item| {
                        item.vis_home.is_some()
                            && item.loose_review.is_none()
                            && item.source_dir.is_none()
                    })
                    .count(),
                process: Process::default(),
            }
        }

        fn process(&self) -> Option<&Process> {
            (self.packages > 1).then_some(&self.process)
        }

        pub(in super::super) async fn package(
            &self,
            runtime: Arc<Package>,
            resources: &Path,
            prepared: &Prepared,
        ) -> io::Result<Option<(Box<dyn RuntimeWorker>, Capabilities)>> {
            let Some(cell) = self.process() else {
                return Ok(None);
            };
            let Some(process) = cell
                .get_or_try_init(|| start(runtime, resources, prepared))
                .await?
            else {
                return Ok(None);
            };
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
            let package = process
                .package(
                    prepared.owner.clone(),
                    prepared.services.clone(),
                    prepared.namespace.clone(),
                    environment,
                )
                .map_err(failure)?;
            Ok(Some((
                Box::new(package),
                process.capabilities().map_err(failure)?,
            )))
        }
    }

    async fn start(
        runtime: Arc<Package>,
        resources: &Path,
        prepared: &Prepared,
    ) -> io::Result<Option<SharedExtension>> {
        let id = crate::server::NativeRandom
            .uuid()
            .ok_or_else(|| bad("Cannot generate a worker directory ID."))?;
        let path = env::temp_dir().canonical()?.join(format!("vis-ext-{id}"));
        fs::DirBuilder::new().mode(0o700).create(&path)?;
        let host = Arc::new(ProcessHost {
            scratch: Scratch(path),
        });
        let run = host.scratch.0.clone();
        let launch = installed_launch(InstalledLaunch {
            resources,
            run: &run,
            user: prepared.user.clone(),
            boot: Vec::new(),
            policy: Policy::default(),
            state_directory: None,
            programs: BTreeMap::new(),
            mode: JailMode::Off,
            home: prepared.vis_home.clone(),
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
        if let Some(logs) = prepared
            .vis_home
            .as_deref()
            .and_then(crate::host::runtime::worker_log_dir)
        {
            peer = peer.with_logs(logs);
        }
        let hello = Hello {
            protocol_version: PROTOCOL_VERSION,
            role: Role::Extension,
            limits: prepared.hello_limits.clone(),
        };
        match SharedExtension::start(peer, hello).await {
            Ok(process) => Ok(Some(process)),
            Err(fault) if fault.code == "unsupported" => Ok(None),
            Err(fault) => Err(failure(fault)),
        }
    }

    #[cfg(test)]
    mod tests {
        use super::*;

        #[test]
        fn one_session_shares_one_process_whatever_the_grants() {
            let pool = Pool {
                packages: 1,
                process: Process::default(),
            };
            assert!(pool.process().is_none());
            let pool = Pool {
                packages: 3,
                process: Process::default(),
            };
            assert!(Rc::ptr_eq(pool.process().unwrap(), pool.process().unwrap()));
            let another_session = Pool {
                packages: 3,
                process: Process::default(),
            };
            assert!(!Rc::ptr_eq(
                pool.process().unwrap(),
                another_session.process().unwrap()
            ));
        }
    }
}

#[cfg(all(unix, test))]
mod tests;
