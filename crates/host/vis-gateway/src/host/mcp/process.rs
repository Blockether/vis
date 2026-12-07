//! Run newline frames on an owned child, with an optional workspace jail.

use serde_json::Value;
use std::{
    env, fs, io,
    path::{Path, PathBuf},
    process::Command,
};
use tokio::{
    io::{AsyncReadExt, AsyncWriteExt},
    net::unix::pipe::{Receiver, Sender},
};
use vis_core::{
    ApiError,
    mcp::{Definition, fault},
    services::ApiFuture,
};
use vis_guest_native::WorkerProcess;
use vis_jail_native::{Launcher, ProcessPipe, blocked_env, files::Authority};
use vis_mcp_native::stdio::{self, ChildPipe};
use vis_policy::Egress;

pub(super) struct Jail {
    pub home: PathBuf,
    pub root: Option<PathBuf>,
    pub global: Value,
    pub raw: Value,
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
    _scratch: Option<Scratch>,
}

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
            let global = self.global.clone();
            let raw = self.raw.clone();
            let confined = harden(&global);
            let start = crate::host::spawn_blocking(move || {
                spawn(&home, root, &global, &raw, &definition.spec)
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

fn harden(global: &Value) -> bool {
    global["jail"]["mcp_stdio"] == true
}

fn spawn(
    state: &Path,
    root: Option<PathBuf>,
    global: &Value,
    raw: &Value,
    spec: &Value,
) -> io::Result<(Option<Scratch>, ProcessPipe)> {
    let bad = || io::Error::other("Invalid MCP launch configuration.");
    let resources = env::var_os("VIS_GATEWAY_RESOURCES")
        .map(PathBuf::from)
        .or_else(|| {
            env::current_exe()
                .ok()
                .and_then(|path| path.parent().map(|p| p.join("resources")))
        })
        .ok_or_else(bad)?;
    let name = Path::new(spec["command"].as_str().ok_or_else(bad)?);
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
    if !harden(global) {
        let temp = env::temp_dir().canonicalize()?;
        let home = env::var_os("HOME")
            .map(PathBuf::from)
            .unwrap_or_else(|| state.to_owned());
        let cwd = spec["cwd"]
            .as_str()
            .and_then(|cwd| Path::new(cwd).canonicalize().ok())
            .filter(|cwd| cwd.is_dir())
            .map_or_else(env::current_dir, Ok)?;
        let path = env::var_os("PATH");
        let command = command(executable, cwd, &home, &temp, path.as_deref(), spec)?;
        let jail = vis_jail_native::Jail::load(&resources, &temp)?;
        return Ok((None, jail.spawn_owned_pipe(command)?));
    }
    let (jail, scope, authority, scratch) =
        super::super::runtime::prepare(state, root, "mcp".into(), &resources, global, raw)?;
    let scratch = Scratch(scratch);
    let mut profile = authority
        .policy()
        .profile(&[], Some(&scratch.0), Egress::Off)
        .ok_or_else(bad)?;
    if scope.workspace != scratch.0 {
        profile.read_only.push(scope.workspace.clone());
    }
    let cwd = spec["cwd"].as_str().map_or_else(
        || Ok(scope.workspace.clone()),
        |text| Path::new(text).canonicalize(),
    )?;
    if !cwd.is_dir()
        || (!cwd.starts_with(&scope.workspace)
            && !profile
                .read_only
                .iter()
                .chain(&profile.read_write)
                .any(|p| cwd.starts_with(p)))
    {
        return Err(bad());
    }
    let command = command(executable, cwd, &scratch.0, &scratch.0, None, spec)?;
    let launcher = Launcher::new(
        jail,
        |_: &vis_guest_native::LaunchPurpose| {
            Err(io::Error::other("MCP uses the admitted process profile."))
        },
        scope.home,
        scratch.0.clone(),
    );
    let process = launcher.spawn_pipe(command, &profile)?;
    Ok((Some(scratch), process))
}

fn command(
    executable: PathBuf,
    cwd: PathBuf,
    home: &Path,
    temp: &Path,
    path: Option<&std::ffi::OsStr>,
    spec: &Value,
) -> io::Result<Command> {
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
        .args(
            spec["args"]
                .as_array()
                .into_iter()
                .flatten()
                .filter_map(Value::as_str),
        );
    for (name, value) in spec["env"].as_object().into_iter().flatten() {
        if !blocked_env(name.as_bytes()) && !matches!(name.as_str(), "HOME" | "TMPDIR" | "PATH") {
            let value = value
                .as_str()
                .ok_or_else(|| io::Error::other("Invalid MCP environment value."))?;
            command.env(name, value);
        }
    }
    Ok(command)
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;
    use std::{
        io::Read,
        process::Stdio,
        thread,
        time::{Duration, Instant},
    };
    use vis_core::ports::Random;

    #[test]
    #[ignore = "needs VIS_GATEWAY_RESOURCES with the pinned native jail"]
    fn stdio_owns_the_group_in_both_policy_modes() {
        let parent = Scratch(env::temp_dir().join(crate::server::NativeRandom.uuid().unwrap()));
        let state = parent.0.join("state");
        fs::create_dir_all(&state).unwrap();
        let marker = state.join("marker");
        let spec = json!({
            "command": "/bin/sh",
            "args": ["-c", "if printf marker >\"$1\"; then echo yes; else echo no; fi; exec /bin/sleep 60", "test", marker]
        });
        for (global, output) in [
            (json!({}), "yes"),
            (json!({"jail":{"mcp_stdio":true}}), "no"),
        ] {
            let (scratch, mut pipe) = spawn(&state, None, &global, &global, &spec).unwrap();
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
                    .stderr(Stdio::null())
                    .status()
                    .unwrap()
                    .success()
            );
        }
    }
}
