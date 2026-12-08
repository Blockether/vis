//! Pinned and confined worker for the one scripted tool call.
use super::{Invocation, LocalFuture, ToolResult, Tools};
use std::{
    env, fs, io,
    path::{Path, PathBuf},
    sync::Arc,
};
use vis_guest::native::{
    CallbackCancel, HostCalls, HostFailure, HostRequest, LaunchPurpose, Package, PackageRuntime,
    Target,
};
use vis_guest::{
    HostResult, Namespace,
    runtime::{self, Role, Runtime},
};
use vis_jail_native::{Jail, Launcher};
use vis_policy::{Profile, WorkerPaths};

struct NoCalls;
impl HostCalls for NoCalls {
    fn call(&self, _: HostRequest, _: CallbackCancel) -> Result<HostResult, HostFailure> {
        Err(HostFailure)
    }
}

pub(super) struct Pinned {
    adapter: PackageRuntime,
    descriptor: runtime::Descriptor,
}

impl Pinned {
    pub(super) fn from_env(home: &Path) -> io::Result<Option<Self>> {
        let Some(resources) = env::var_os("VIS_TEST_JAIL_RESOURCES") else {
            return Ok(None);
        };
        let require = |name| {
            env::var_os(name)
                .map(PathBuf::from)
                .ok_or_else(|| io::Error::other(format!("Set {name}.")))
        };
        let package = Arc::new(Package::read_at(
            &require("VIS_TEST_SESSION_PACKAGE")?,
            Target::host().ok_or_else(|| io::Error::other("Unsupported runtime platform."))?,
        )?);
        let descriptor = package.descriptor().clone();
        let root = home.join("fixture-worker");
        fs::create_dir_all(&root)?;
        let root = root.canonicalize()?;
        let boot = vec![package.root().to_owned()];
        let profile = Profile {
            read_write: vec![root.clone()],
            read_only: boot.clone(),
            ..Default::default()
        };
        let approved_root = root.clone();
        let launcher = Launcher::new(
            Jail::load(&PathBuf::from(resources), &root).map_err(io::Error::other)?,
            move |purpose: &LaunchPurpose| match purpose {
                LaunchPurpose::Version => Ok(profile.clone()),
                LaunchPurpose::Worker {
                    control_socket,
                    run_dir,
                } => {
                    if run_dir != &approved_root {
                        return Err(io::Error::from(io::ErrorKind::PermissionDenied));
                    }
                    let paths = WorkerPaths {
                        run_directory: run_dir.clone(),
                        control_socket: control_socket.clone(),
                        boot_read_paths: boot.clone(),
                    };
                    profile
                        .clone()
                        .for_worker(&paths, &paths, None)
                        .map_err(io::Error::other)
                }
            },
            root.clone(),
            root.clone(),
        );
        let adapter = PackageRuntime::new(
            package,
            root.clone(),
            root,
            Arc::new(launcher),
            Arc::new(NoCalls),
            Namespace("script".into()),
        );
        Ok(Some(Self {
            adapter,
            descriptor,
        }))
    }
}

impl Tools for Pinned {
    fn run(&self, call: Invocation) -> LocalFuture<'_, ToolResult> {
        Box::pin(async move {
            match self.eval(call).await {
                Ok(stdout) => ToolResult {
                    stdout: Some(stdout),
                    ..Default::default()
                },
                Err(error) => ToolResult {
                    error: Some(error),
                    ..Default::default()
                },
            }
        })
    }
}

impl Pinned {
    async fn eval(&self, call: Invocation) -> Result<String, String> {
        if call.source.trim() != "print(6 * 7)" {
            return Err("The fixture cannot run this source.".into());
        }
        let worker = self
            .adapter
            .start(self.descriptor.clone(), Role::Session)
            .await
            .map_err(|e| format!("{e:?}"))?;
        let result = async {
            worker
                .hello(runtime::Hello {
                    role: Role::Session,
                    protocol_version: 1,
                    limits: Default::default(),
                })
                .await?;
            worker
                .eval(runtime::Eval {
                    block: call.call.id,
                    source: call.source,
                    limits: Default::default(),
                })
                .await
        }
        .await;
        let stopped = worker.stop().await;
        let result = result.map_err(|e| format!("{e:?}"))?;
        stopped.map_err(|e| format!("{e:?}"))?;
        if let Some(error) = result.error {
            return Err(error.message);
        }
        Ok(result.stdout)
    }
}
