use crate::native::Scope;
use std::{io, path::PathBuf, sync::Arc};
use vis_guest::jail::{Jail, Launcher, files::Authority};
use vis_guest::native::LaunchPurpose;
use vis_policy::{Egress, WorkerPaths};

/// Resolve live policy at every worker spawn. The host chooses boot paths and
/// the CA path. A disabled jail policy does not select an unconfined launcher.
pub fn worker_launcher(
    jail: Jail,
    scope: Scope,
    live: Arc<dyn Authority + Send + Sync>,
    temp: PathBuf,
    boot_read_paths: Vec<PathBuf>,
    ca: Option<PathBuf>,
) -> Launcher {
    let home = scope.home.clone();
    Launcher::new(
        jail,
        move |purpose: &LaunchPurpose| {
            let mut profile = live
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
                    boot_read_paths: boot_read_paths.clone(),
                };
                profile = profile
                    .for_worker(&paths, &paths, ca.as_deref())
                    .map_err(io::Error::other)?;
            } else {
                profile.read_only.extend(boot_read_paths.iter().cloned());
            }
            Ok(profile)
        },
        home,
        temp,
    )
}

use crate::native::{FileAuthority, shell};
use crate::{
    Access, Caller, Error, Policy as _, ShellDoor, ShellRequest,
    native::{OwnedShell, ShellChild},
};
use std::{os::unix::fs::FileTypeExt, path::Path, process::ExitStatus};
use vis_guest::native::{StopScope, WorkerProcess};

/// The host supplies the exact Unix endpoints approved for this session.
/// A request cannot add a write root or grant access to an arbitrary socket.
#[expect(
    missing_debug_implementations,
    reason = "trait object fields have no Debug"
)]
pub struct JailedShell {
    pub jail: Jail,
    pub scope: Scope,
    pub authority: Arc<dyn Authority + Send + Sync>,
    pub temp: PathBuf,
    pub environment: Box<dyn shell::Environment>,
    pub unix_connect: Vec<PathBuf>,
    pub egress: Egress,
    /// The session descriptor socket. Without it a launch refuses `pass_fds`.
    pub descriptors: Option<Arc<crate::native::FdChannel>>,
}

/// Map checked launch steps to the jail ABI. Unlimited takes the current hard limit.
fn jail_launch_ops(ops: &[crate::ShellLaunchOp]) -> Result<Vec<vis_policy::LaunchOp>, Error> {
    use crate::{RlimitResource, ShellLaunchOp};
    use rustix::process::{Resource, getrlimit};
    use vis_policy::LaunchOp;
    ops.iter()
        .map(|op| {
            Ok(match *op {
                ShellLaunchOp::Setpgid => LaunchOp::SetPgid,
                ShellLaunchOp::Umask(mask) => LaunchOp::Umask(mask),
                ShellLaunchOp::Nice(step) => LaunchOp::Nice(step),
                ShellLaunchOp::ResetSignal(signal) => LaunchOp::ResetSignal(signal),
                ShellLaunchOp::Setrlimit {
                    resource,
                    soft,
                    hard,
                } => {
                    let native = match resource {
                        RlimitResource::As => Resource::As,
                        RlimitResource::Core => Resource::Core,
                        RlimitResource::Cpu => Resource::Cpu,
                        RlimitResource::Fsize => Resource::Fsize,
                        RlimitResource::Nofile => Resource::Nofile,
                        RlimitResource::Data
                        | RlimitResource::Memlock
                        | RlimitResource::Nproc
                        | RlimitResource::Stack => {
                            return Err(Error::tool(
                                "setrlimit: the jail sets only as, core, cpu, fsize and nofile.",
                            ));
                        }
                    };
                    let unlimited = || {
                        Error::tool(
                            "setrlimit: the jail cannot set an unlimited value; give a number.",
                        )
                    };
                    let hard = match hard {
                        Some(hard) => hard,
                        None => getrlimit(native).maximum.ok_or_else(unlimited)?,
                    };
                    let soft = soft.unwrap_or(hard);
                    if i64::try_from(hard).is_err() || soft > hard {
                        return Err(unlimited());
                    }
                    LaunchOp::SetRlimit {
                        resource: native as i32,
                        soft,
                        hard,
                    }
                }
            })
        })
        .collect()
}

struct Terminal(Box<dyn WorkerProcess>);
impl OwnedShell for Terminal {
    fn reaped(&self) -> bool {
        self.0.reaped()
    }
    fn id(&self) -> u32 {
        self.0.id()
    }
    fn signal_tree(&mut self, force: bool) -> io::Result<()> {
        self.0.signal(StopScope::Tree, force)
    }
    fn try_wait(&mut self) -> io::Result<Option<ExitStatus>> {
        self.0.try_wait()
    }
    fn wait(&mut self) -> io::Result<ExitStatus> {
        self.0.wait()
    }
}

impl crate::native::Launcher for JailedShell {
    fn launch(
        &self,
        caller: &Caller,
        request: &ShellRequest,
        output: crate::native::Output,
    ) -> Result<ShellChild, Error> {
        let authority = FileAuthority {
            scope: &self.scope,
            live: self.authority.as_ref(),
        };
        let cwd = authority.path(caller, Access::Execute, &request.cwd.path)?;
        shell::check_cwd(&cwd.path, &request.cwd.path)?;
        if request.door == ShellDoor::TrustedExtension {
            return Err(Error::tool(
                "This session does not allow an unconfined shell.",
            ));
        }
        let policy = self.authority.policy();
        let mut profile = policy
            .profile(
                std::slice::from_ref(&self.scope.root),
                self.scope.scratch.as_deref(),
                self.egress.clone(),
            )
            .ok_or_else(|| Error::tool("The bash jail is not enabled."))?;
        profile.start_new_session = request.session == crate::ShellSession::New;
        profile.explicit_env = request.environment == crate::ShellEnvironment::Replace;
        profile.landlock_shell = request.door == ShellDoor::Sandbox;
        profile.launch_ops = jail_launch_ops(&request.launch_ops)?;
        profile
            .launch_ops
            .push(vis_policy::LaunchOp::Nice(shell::COMMAND_NICE));
        // Keep the received descriptors open until the spawn returns.
        let passed = if request.pass_fds.is_empty() {
            Vec::new()
        } else {
            self.descriptors
                .as_ref()
                .ok_or_else(|| Error::tool("pass_fds: this session has no descriptor channel."))?
                .receive(request.pass_fds.len())?
        };
        profile.pass_fds = passed
            .iter()
            .zip(&request.pass_fds)
            .map(|(source, &target)| vis_policy::PassFd {
                source: std::os::fd::AsRawFd::as_raw_fd(source),
                target,
            })
            .collect();
        for (kind, paths) in &request.jail_requests {
            if request.door != ShellDoor::JailedExtension {
                return Err(Error::tool("This shell door does not take jail grants."));
            }
            for path in paths
                .as_array()
                .ok_or_else(|| Error::tool(format!("{kind} must be a list of paths.")))?
            {
                let requested = path
                    .as_str()
                    .ok_or_else(|| Error::tool(format!("{kind} must be a list of paths.")))?;
                match kind.as_str() {
                    "allow_read_write" => {
                        // Check the request but use the existing bounded profile.
                        authority.path(caller, Access::Write, requested)?;
                    }
                    "unix_connect" => {
                        let allowed = authority.path(caller, Access::Read, requested)?;
                        let path = PathBuf::from(allowed.path);
                        if !self.unix_connect.contains(&path)
                            || !path
                                .metadata()
                                .is_ok_and(|meta| meta.file_type().is_socket())
                        {
                            return Err(Error::tool(
                                "The host did not grant access to this Unix socket.",
                            ));
                        }
                        profile.unix_connect.push(path);
                    }
                    _ => return Err(Error::tool("Unknown bash jail grant.")),
                }
            }
        }
        let env = shell::resolve(
            self.environment.as_ref(),
            caller,
            Path::new(&cwd.path),
            request,
            self.scope.scratch.as_deref(),
        )?;
        let command = shell::command(request, Path::new(&cwd.path), env)?;
        let (home, temp) = (&self.scope.home, &self.temp);
        let (child, input) = if request.tty {
            vis_guest::jail::spawn_terminal(
                &self.jail, command, &profile, home, temp, output.log, true,
            )
        } else {
            output.sinks().and_then(|(stdout, stderr)| {
                vis_guest::jail::spawn_piped(
                    &self.jail, command, &profile, home, temp, stdout, stderr,
                )
            })
        }
        .map_err(|error| shell::launch_error(&error))?;
        drop(passed);
        Ok(ShellChild {
            child: Box::new(Terminal(child)),
            stdin: input.map(|f| Box::new(f) as _),
        })
    }
}
