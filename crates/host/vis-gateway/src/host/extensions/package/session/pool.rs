//! Share an unconfined runtime within one session and one set of reviewed grants.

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

    #[derive(PartialEq, Eq)]
    struct Authority {
        policy: Policy,
        programs: BTreeMap<String, PathBuf>,
        environment: BTreeSet<String>,
    }

    impl Authority {
        fn from(
            policy: &Policy,
            programs: &BTreeMap<String, PathBuf>,
            declaration: &Value,
        ) -> Self {
            Self {
                policy: policy.clone(),
                programs: programs.clone(),
                environment: declaration
                    .get("env")
                    .and_then(Value::as_array)
                    .into_iter()
                    .flatten()
                    .filter_map(Value::as_str)
                    .map(str::to_owned)
                    .collect(),
            }
        }
    }

    type Process = Rc<OnceCell<Option<SharedExtension>>>;

    #[derive(Default)]
    pub(in super::super) struct Pool(Vec<(Authority, usize, Process)>);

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
            let mut pool = Self::default();
            for snapshot in snapshots.iter().filter(|item| {
                item.vis_home.is_some() && item.loose_review.is_none() && item.source_dir.is_none()
            }) {
                pool.count(Authority::from(
                    &snapshot.policy,
                    &snapshot.programs,
                    &snapshot.declaration,
                ));
            }
            pool
        }

        fn count(&mut self, authority: Authority) {
            if let Some((_, count, _)) = self.0.iter_mut().find(|(key, _, _)| key == &authority) {
                *count = count.saturating_add(1);
            } else {
                self.0.push((authority, 1, Rc::new(OnceCell::new())));
            }
        }

        fn process(&self, authority: &Authority) -> Option<&Process> {
            self.0
                .iter()
                .find(|(key, count, _)| key == authority && *count > 1)
                .map(|(_, _, process)| process)
        }

        pub(in super::super) async fn package(
            &self,
            runtime: Arc<Package>,
            resources: &Path,
            prepared: &Prepared,
        ) -> io::Result<Option<(Box<dyn RuntimeWorker>, Capabilities)>> {
            let authority =
                Authority::from(&prepared.policy, &prepared.programs, &prepared.declaration);
            let Some(cell) = self.process(&authority) else {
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
            policy: prepared.policy.clone(),
            state_directory: None,
            programs: prepared.programs.clone(),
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

        fn authority() -> Authority {
            Authority {
                policy: Default::default(),
                programs: Default::default(),
                environment: Default::default(),
            }
        }

        #[test]
        fn packages_share_only_within_one_session_and_grant_set() {
            let mut pool = Pool::default();
            pool.count(authority());
            assert!(pool.process(&authority()).is_none());
            pool.count(authority());
            let first = pool.process(&authority()).unwrap();
            assert!(Rc::ptr_eq(first, pool.process(&authority()).unwrap()));
            let mut another_session = Pool::default();
            another_session.count(authority());
            another_session.count(authority());
            assert!(!Rc::ptr_eq(
                first,
                another_session.process(&authority()).unwrap()
            ));
            let mut other = authority();
            other.policy.read_only.push("/project".into());
            assert!(pool.process(&other).is_none());
            let mut other = authority();
            other.environment.insert("SECRET".into());
            assert!(pool.process(&other).is_none());
            let mut other = authority();
            other.programs.insert("git".into(), "/usr/bin/git".into());
            assert!(pool.process(&other).is_none());
        }
    }
}

#[cfg(all(unix, test))]
mod tests;
