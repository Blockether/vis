//! Run newline frames on an owned child, with an optional session root jail.

use std::{
    env, fs, io,
    path::{Path, PathBuf},
    process::Command,
};
use tokio::{
    io::{AsyncReadExt, AsyncWriteExt},
    net::unix::pipe::{Receiver, Sender},
};
use vis_config::Sandboxes;
use vis_contract::config::McpStdio;
use vis_gateway_core::{
    ApiError,
    mcp::{Definition, fault},
    services::ApiFuture,
};
use vis_guest::jail::{Launcher, ProcessPipe, blocked_env, files::Authority};
use vis_guest::native::WorkerProcess;
use vis_mcp::stdio::{self, ChildPipe};
use vis_policy::Egress;

use crate::host::runtime::WorkerAuthority;

pub(super) struct Jail {
    pub home: PathBuf,
    pub root: Option<PathBuf>,
    /// With `jail.mcp_stdio` of the host, the server runs in the jail of the operating system.
    pub sandboxes: Sandboxes,
}

struct Scratch(PathBuf);
impl Drop for Scratch {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

struct Pipe {
    input: Sender,
    output: Receiver,
    _child: Box<dyn WorkerProcess>,
    _scratch: Option<Held>,
}

/// The scratch folder of a jailed server. The authority removes the folder when it drops,
/// so both must live as long as the process.
type Held = (Scratch, WorkerAuthority);

fn failed() -> ApiError {
    fault(400, "mcp/stdio-closed", "Cannot use the MCP stdio pipe.")
}

impl ChildPipe for Pipe {
    fn write(&mut self, frame: Vec<u8>) -> ApiFuture<'_, ()> {
        Box::pin(async move { self.input.write_all(&frame).await.map_err(|_| failed()) })
    }

    fn read(&mut self) -> ApiFuture<'_, Option<Vec<u8>>> {
        Box::pin(async move {
            let mut chunk = vec![0; 8192];
            let n = self.output.read(&mut chunk).await.map_err(|_| failed())?;
            chunk.truncate(n);
            Ok((n != 0).then_some(chunk))
        })
    }
}

impl stdio::Jail for Jail {
    fn open(&self, definition: Definition) -> ApiFuture<'_, Box<dyn ChildPipe>> {
        Box::pin(async move {
            let home = self.home.clone();
            let root = self.root.clone();
            let confined = self.sandboxes.host.jail.mcp_stdio;
            let policy = confined.then(|| self.sandboxes.clone());
            let start = crate::host::spawn_blocking(move || {
                let spec = definition.spec.stdio();
                let spec = spec.ok_or(io::ErrorKind::InvalidInput)?;
                spawn(&home, root, policy.as_ref(), spec)
            })
            .await;
            let (
                scratch,
                ProcessPipe {
                    stdin,
                    stdout,
                    child,
                },
            ) = start.ok().and_then(Result::ok).ok_or_else(|| {
                fault(
                    400,
                    "mcp/test-failed",
                    if confined {
                        "Cannot start the MCP server inside the OS jail."
                    } else {
                        "Cannot start the MCP server."
                    },
                )
            })?;
            let pipe: Box<dyn ChildPipe> = Box::new(Pipe {
                input: Sender::from_owned_fd(stdin.into()).map_err(|_| failed())?,
                output: Receiver::from_owned_fd(stdout.into()).map_err(|_| failed())?,
                _child: child,
                _scratch: scratch,
            });
            Ok(pipe)
        })
    }
}

/// Start the server of `spec`. With `policy`, it runs in the jail.
fn spawn(
    state: &Path,
    root: Option<PathBuf>,
    policy: Option<&Sandboxes>,
    spec: &McpStdio,
) -> io::Result<(Option<Held>, ProcessPipe)> {
    let bad = || io::Error::other("Invalid MCP launch configuration.");
    // The settings of the owner cannot start a program outside the jail for a member.
    #[cfg(feature = "identity-bootstrap")]
    if policy.is_none()
        && root
            .as_deref()
            .is_some_and(crate::host::runtime::member::owns)
    {
        return Err(io::ErrorKind::PermissionDenied.into());
    }
    let resources = super::super::runtime::gateway_resources()?;
    let name = Path::new(&spec.command);
    let executable = if name.is_absolute() {
        name.canonicalize()?
    } else if name.components().count() == 1 {
        ["/usr/bin", "/bin", "/usr/local/bin", "/opt/homebrew/bin"]
            .iter()
            .find_map(|dir| {
                Path::new(dir)
                    .join(name)
                    .canonicalize()
                    .ok()
                    .filter(|p| p.is_file())
            })
            .ok_or_else(bad)?
    } else {
        return Err(bad());
    };
    let Some(sandboxes) = policy else {
        let temp = env::temp_dir().canonicalize()?;
        let home = env::var_os("HOME")
            .map(PathBuf::from)
            .unwrap_or_else(|| state.to_owned());
        let cwd = spec
            .cwd
            .as_ref()
            .and_then(|cwd| Path::new(cwd).canonicalize().ok())
            .filter(|cwd| cwd.is_dir())
            .map_or_else(env::current_dir, Ok)?;
        let path = env::var_os("PATH");
        let command = command(executable, cwd, &home, &temp, path.as_deref(), spec);
        let jail = vis_guest::jail::Jail::load(&resources, &temp)?;
        return Ok((None, jail.spawn_owned_pipe(&command)?));
    };
    let (jail, scope, authority, scratch) =
        super::super::runtime::prepare(state, root, "mcp".into(), &resources, sandboxes)?;
    let scratch = Scratch(scratch);
    let mut profile = authority
        .policy()
        .profile(&[], Some(&scratch.0), Egress::Off)
        .ok_or_else(bad)?;
    if scope.root != scratch.0 {
        profile.read_only.push(scope.root.clone());
    }
    let cwd = spec.cwd.as_ref().map_or_else(
        || Ok(scope.root.clone()),
        |text| Path::new(text).canonicalize(),
    )?;
    if !cwd.is_dir()
        || (!cwd.starts_with(&scope.root)
            && !profile
                .read_only
                .iter()
                .chain(&profile.read_write)
                .any(|p| cwd.starts_with(p)))
    {
        return Err(bad());
    }
    let mut command = command(executable, cwd, &scratch.0, &scratch.0, None, spec);
    if authority.policy().enabled {
        // Some programs read these names and fall back to the closed /tmp.
        for name in ["TMP", "TEMP"] {
            if !spec.env.iter().flatten().any(|(key, _)| key == name) {
                command.env(name, &scratch.0);
            }
        }
    }
    let launcher = Launcher::new(
        jail,
        |_: &vis_guest::native::LaunchPurpose| {
            Err(io::Error::other("MCP uses the admitted process profile."))
        },
        scope.home,
        scratch.0.clone(),
    );
    let process = launcher.spawn_pipe(command, &profile)?;
    Ok((Some((scratch, authority)), process))
}

fn command(
    executable: PathBuf,
    cwd: PathBuf,
    home: &Path,
    temp: &Path,
    path: Option<&std::ffi::OsStr>,
    spec: &McpStdio,
) -> Command {
    let mut command = Command::new(executable);
    command
        .env_clear()
        .current_dir(cwd)
        .env("HOME", home)
        .env("TMPDIR", temp)
        .env(
            "PATH",
            path.unwrap_or_else(|| std::ffi::OsStr::new("/usr/bin:/bin")),
        )
        .args(spec.args.iter().flatten());
    for (name, value) in spec.env.iter().flatten() {
        if !blocked_env(name.as_bytes()) && !matches!(name.as_str(), "HOME" | "TMPDIR" | "PATH") {
            command.env(name, value);
        }
    }
    command
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::{
        io::Read,
        process, thread,
        time::{Duration, Instant},
    };
    use vis_gateway_core::ports::Random;

    #[cfg(feature = "identity-bootstrap")]
    #[test]
    fn a_member_server_never_starts_on_the_host() {
        let parent = Scratch(env::temp_dir().join(crate::server::NativeRandom.uuid().unwrap()));
        let (state, root) = (parent.0.join("state"), parent.0.join("people/bob/files"));
        for dir in [&state, &root] {
            fs::create_dir_all(dir).unwrap();
        }
        crate::host::runtime::member::reserve(&parent.0.join("people")).unwrap();
        let spec = McpStdio {
            command: "/bin/sh".into(),
            args: Some(vec!["-c".into(), "echo open".into()]),
            ..McpStdio::default()
        };
        let refused = spawn(&state, Some(root), None, &spec).err().unwrap();
        assert_eq!(refused.kind(), io::ErrorKind::PermissionDenied);
        assert!(spawn(&state, Some(state.clone()), None, &spec).is_ok());
    }

    /// Production code, not a model. A jailed MCP server shares no `/tmp` file with
    /// another server or the host. Without a session jail it does not start. Keep it:
    /// it is evidence for USER-23.
    #[test]
    #[ignore = "needs VIS_GATEWAY_RESOURCES with the pinned native jail"]
    fn two_jailed_servers_do_not_share_temp_files() {
        // Not under /tmp: gateway state there closes /tmp and hides the shared folder.
        let base = env::current_exe().unwrap().parent().unwrap().to_owned();
        let parent = Scratch(base.join(crate::server::NativeRandom.uuid().unwrap()));
        let state = parent.0.join("state");
        fs::create_dir_all(&state).unwrap();
        let on = vis_contract::config::Sandbox::read(&serde_json::json!({"jail":{"enabled":true}}))
            .unwrap();
        let enabled = Sandboxes {
            session: on.clone(),
            host: on,
        };
        let name = format!("vis-two-servers-{}", process::id());
        let host = Path::new("/tmp").join(format!("{name}-host"));
        fs::write(&host, "host").unwrap();
        let run = |script: String| {
            let spec = McpStdio {
                command: "/bin/sh".into(),
                args: Some(vec!["-c".into(), script]),
                ..McpStdio::default()
            };
            let (scratch, mut pipe) = spawn(&state, None, Some(&enabled), &spec).unwrap();
            let end = Instant::now() + Duration::from_secs(5);
            let (mut buf, mut line) = ([0; 64], Vec::new());
            while !line.ends_with(b"\n") {
                assert!(Instant::now() < end, "MCP child did not report its result");
                match pipe.stdout.read(&mut buf) {
                    Ok(0) => panic!("MCP child closed its output"),
                    Ok(n) => line.extend(&buf[..n]),
                    Err(e) if e.kind() == io::ErrorKind::WouldBlock => {
                        thread::sleep(Duration::from_millis(5))
                    }
                    Err(e) => panic!("{e}"),
                }
            }
            (scratch, pipe, String::from_utf8(line).unwrap())
        };
        // Control: the server writes its own temp folder. It stays alive for the second one.
        let first = run(format!(
            "printf own > \"$TMPDIR/own\" && echo ok; printf first > /tmp/{name}; exec /bin/sleep 60"
        ));
        assert_eq!(first.2.trim(), "ok");
        thread::sleep(Duration::from_millis(200));
        let own = first.0.as_ref().unwrap().0.0.join("own");
        assert_eq!(fs::read_to_string(&own).unwrap(), "own");
        let second = run(format!(
            "for f in /tmp/{name} /tmp/{name}-host '{}'; do test -n \"$(cat \"$f\" 2>/dev/null)\" && printf '%s ' \"$f\"; done; echo end; exec /bin/sleep 60",
            own.display()
        ));
        let leaked = Path::new("/tmp").join(&name).exists();
        let _ = fs::remove_file(Path::new("/tmp").join(&name));
        fs::remove_file(&host).unwrap();
        assert_eq!(second.2.trim(), "end", "the second server read these files");
        assert!(!leaked, "the first server wrote to the shared /tmp");

        // Without a session jail there is no profile. The server must not start open.
        let spec = McpStdio {
            command: "/bin/sh".into(),
            args: Some(vec!["-c".into(), "echo open".into()]),
            ..McpStdio::default()
        };
        assert!(spawn(&state, None, Some(&Sandboxes::default()), &spec).is_err());
    }

    #[test]
    #[ignore = "needs VIS_GATEWAY_RESOURCES with the pinned native jail"]
    fn stdio_owns_the_group_in_both_policy_modes() {
        let parent = Scratch(env::temp_dir().join(crate::server::NativeRandom.uuid().unwrap()));
        let state = parent.0.join("state");
        fs::create_dir_all(&state).unwrap();
        let marker = state.join("marker");
        let script =
            "if printf marker >\"$1\"; then echo yes; else echo no; fi; exec /bin/sleep 60";
        let args = ["-c", script, "test", marker.to_str().unwrap()];
        let spec = McpStdio {
            command: "/bin/sh".into(),
            args: Some(args.map(str::to_owned).into()),
            ..McpStdio::default()
        };
        let on = vis_contract::config::Sandbox::read(&serde_json::json!({"jail":{"enabled":true}}))
            .unwrap();
        let enabled = Sandboxes {
            session: on.clone(),
            host: on,
        };
        for (policy, output) in [(None, "yes"), (Some(&enabled), "no")] {
            let (scratch, mut pipe) = spawn(&state, None, policy, &spec).unwrap();
            let pid = pipe.child.id();
            let end = Instant::now() + Duration::from_secs(5);
            let mut buf = [0; 16];
            let mut line = Vec::new();
            while !line.ends_with(b"\n") {
                assert!(Instant::now() < end, "MCP child did not report its result");
                match pipe.stdout.read(&mut buf) {
                    Ok(0) => panic!("MCP child closed its output"),
                    Ok(n) => line.extend(&buf[..n]),
                    Err(e) if e.kind() == io::ErrorKind::WouldBlock => {
                        thread::sleep(Duration::from_millis(5))
                    }
                    Err(e) => panic!("{e}"),
                }
            }
            assert_eq!(String::from_utf8(line).unwrap().trim(), output);
            assert_eq!(scratch.is_some(), output == "no");
            assert_eq!(marker.exists(), output == "yes");
            if marker.exists() {
                fs::remove_file(&marker).unwrap();
            }
            drop(pipe);
            assert!(
                !Command::new("/bin/kill")
                    .arg("-0")
                    .arg(pid.to_string())
                    .stderr(process::Stdio::null())
                    .status()
                    .unwrap()
                    .success()
            );
        }
    }
}
