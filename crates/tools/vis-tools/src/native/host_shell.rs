use crate::native::{FileAuthority, Scope, shell};
use crate::{
    Access, Caller, Error, Policy as _, ShellDoor, ShellRequest,
    native::{Launcher, ShellChild},
};
#[cfg(unix)]
use std::process::Command;
use std::{fs::File, path::Path, sync::Arc};
use vis_jail_native::files::Authority;

/// A session shell without the OS jail. The host selects it only when the
/// configuration does not turn on `jail.enabled`, as the manual describes:
/// Bash (PowerShell on Windows) then runs with the permissions and the environment of the user. The
/// Vis file rules still check the working folder.
#[expect(missing_debug_implementations, reason = "dyn fields")]
pub struct HostShell {
    pub scope: Scope,
    pub authority: Arc<dyn Authority + Send + Sync>,
    pub environment: Box<dyn shell::Environment>,
}

impl Launcher for HostShell {
    fn launch(
        &self,
        caller: &Caller,
        request: &ShellRequest,
        output: File,
    ) -> Result<ShellChild, Error> {
        let authority = FileAuthority {
            scope: &self.scope,
            live: self.authority.as_ref(),
        };
        let cwd = authority.path(caller, Access::Execute, &request.cwd.path)?;
        shell::check_cwd(&cwd.path, &request.cwd.path)?;
        if !request.jail_requests.is_empty() && request.door != ShellDoor::JailedExtension {
            return Err(Error::tool("This shell door does not take jail grants."));
        }
        let env = shell::resolve(
            self.environment.as_ref(),
            caller,
            Path::new(&cwd.path),
            &request.env,
            self.scope.scratch.as_deref(),
        )?;
        #[cfg(windows)]
        return crate::native::windows::host_shell(request, Path::new(&cwd.path), env, output);
        #[cfg(unix)]
        bash(request, Path::new(&cwd.path), env, output)
    }
}

/// Run the command in Bash in its own process group.
#[cfg(unix)]
fn bash(
    request: &ShellRequest,
    cwd: &Path,
    env: std::collections::BTreeMap<String, String>,
    output: File,
) -> Result<ShellChild, Error> {
    use std::{os::unix::process::CommandExt, process::Stdio};
    let script = if request.tty {
        request.command.clone()
    } else {
        format!("exec 0</dev/null; {}", request.command)
    };
    let stderr = output
        .try_clone()
        .map_err(|error| Error::tool(error.to_string()))?;
    let child = Command::new("/bin/bash")
        .args(["--noprofile", "--norc", "-lc", &script])
        .current_dir(cwd)
        .env_clear()
        .envs(env)
        .stdin(if request.tty {
            Stdio::piped()
        } else {
            Stdio::null()
        })
        .stdout(output)
        .stderr(stderr)
        .process_group(0)
        .spawn()
        .map_err(|error| Error::tool(error.to_string()))?;
    ShellChild::from_group(child)
}

/// A shell that follows the live policy at each launch: the jail when
/// `jail.enabled` is on, else the host shell.
#[expect(missing_debug_implementations, reason = "dyn fields")]
pub struct PolicyShell {
    pub jailed: crate::native::JailedShell,
    pub host: HostShell,
}

impl Launcher for PolicyShell {
    fn launch(
        &self,
        caller: &Caller,
        request: &ShellRequest,
        output: File,
    ) -> Result<ShellChild, Error> {
        if self.host.authority.policy().enabled {
            self.jailed.launch(caller, request, output)
        } else {
            self.host.launch(caller, request, output)
        }
    }
}

#[cfg(all(test, unix))]
mod tests {
    use super::*;
    use crate::{Namespace, PathGrant};
    use serde_json::{Map, Value};
    use std::{collections::BTreeMap, fs, path::PathBuf};
    use vis_jail_native::files::Identity;

    struct Live(vis_policy::Policy);
    impl Authority for Live {
        fn policy(&self) -> vis_policy::Policy {
            self.0.clone()
        }
        fn held(&self, _: &Path, _: Option<Identity>) -> bool {
            false
        }
        fn gate(&self, _: vis_policy::Access, _: &Path) -> Result<(), String> {
            Ok(())
        }
    }
    struct Env;
    impl shell::Environment for Env {
        fn base(&self, _: &Caller, _: &Path) -> Result<BTreeMap<String, String>, Error> {
            Ok([("PATH".to_owned(), "/usr/bin:/bin".to_owned())].into())
        }
        fn source(
            &self,
            _: &Caller,
            _: &Path,
            _: &str,
            _: &str,
            _: &Map<String, Value>,
        ) -> Option<String> {
            None
        }
    }

    #[test]
    fn bash_reads_outside_the_workspace_without_the_jail() {
        let temp = std::env::temp_dir().join(format!("vis-host-shell-{}", std::process::id()));
        let (workspace, outside) = (temp.join("project"), temp.join("outside"));
        for dir in [&workspace, &outside] {
            fs::create_dir_all(dir).unwrap();
        }
        let workspace = fs::canonicalize(workspace).unwrap();
        fs::write(outside.join("note.txt"), "outside\n").unwrap();
        let scope = Scope {
            session: "s".into(),
            namespace: Namespace("ns".into()),
            workspace: workspace.clone(),
            scratch: None,
            home: temp.clone(),
        };
        let shell = HostShell {
            scope,
            authority: Arc::new(Live(vis_policy::Policy {
                enabled: true,
                ..vis_policy::Policy::default()
            })),
            environment: Box::new(Env),
        };
        let caller = Caller {
            session: "s".into(),
            namespace: Namespace("ns".into()),
            call: None,
        };
        let log = temp.join("out.log");
        let request = |command: String, cwd: &Path| ShellRequest {
            door: ShellDoor::Sandbox,
            id: "1".into(),
            command,
            cwd: PathGrant {
                path: cwd.to_string_lossy().into_owned(),
                display: String::new(),
            },
            env: Map::new(),
            jail_requests: Map::new(),
            tty: false,
            timeout_ms: None,
            timeout_secs: None,
        };
        let read = format!("cat {}", outside.join("note.txt").display());
        let mut child = shell
            .launch(
                &caller,
                &request(read.clone(), &workspace),
                File::create(&log).unwrap(),
            )
            .unwrap();
        assert!(child.child.wait().unwrap().success());
        assert_eq!(fs::read_to_string(&log).unwrap(), "outside\n");
        let refused = shell.launch(
            &caller,
            &request(read, &PathBuf::from("/")),
            File::create(&log).unwrap(),
        );
        let _ = fs::remove_dir_all(&temp);
        assert!(refused.is_err());
    }

    #[test]
    fn the_policy_shell_follows_jail_enabled_at_each_launch() {
        let Some(resources) = std::env::var_os("VIS_JAIL_TEST_RESOURCES") else {
            eprintln!("Skip: set VIS_JAIL_TEST_RESOURCES.");
            return;
        };
        let temp = std::env::temp_dir().join(format!("vis-policy-shell-{}", std::process::id()));
        let (workspace, outside) = (temp.join("project"), temp.join("outside"));
        for dir in [&workspace, &outside] {
            fs::create_dir_all(dir).unwrap();
        }
        let (workspace, outside) = (
            fs::canonicalize(workspace).unwrap(),
            fs::canonicalize(outside).unwrap(),
        );
        let scope = Scope {
            session: "s".into(),
            namespace: Namespace("ns".into()),
            workspace: workspace.clone(),
            scratch: Some(workspace.clone()),
            home: temp.clone(),
        };
        let run = |enabled: bool| {
            let authority: Arc<dyn Authority + Send + Sync> = Arc::new(Live(vis_policy::Policy {
                enabled,
                ..vis_policy::Policy::default()
            }));
            let shell = PolicyShell {
                jailed: crate::native::JailedShell {
                    jail: vis_jail_native::Jail::load(Path::new(&resources), &workspace).unwrap(),
                    scope: scope.clone(),
                    authority: authority.clone(),
                    temp: workspace.clone(),
                    environment: Box::new(Env),
                    unix_connect: vec![],
                    egress: vis_policy::Egress::Off,
                },
                host: HostShell {
                    scope: scope.clone(),
                    authority,
                    environment: Box::new(Env),
                },
            };
            let caller = Caller {
                session: "s".into(),
                namespace: Namespace("ns".into()),
                call: None,
            };
            let request = ShellRequest {
                door: ShellDoor::Sandbox,
                id: "1".into(),
                command: format!("ls {}", outside.display()),
                cwd: PathGrant {
                    path: workspace.to_string_lossy().into_owned(),
                    display: String::new(),
                },
                env: Map::new(),
                jail_requests: Map::new(),
                tty: false,
                timeout_ms: None,
                timeout_secs: None,
            };
            let log = workspace.join(format!("log-{enabled}"));
            let mut child = shell
                .launch(&caller, &request, File::create(&log).unwrap())
                .unwrap();
            child.child.wait().unwrap().success()
        };
        let modes = [run(false), run(true)];
        let _ = fs::remove_dir_all(&temp);
        assert_eq!(modes, [true, false]);
    }
}
