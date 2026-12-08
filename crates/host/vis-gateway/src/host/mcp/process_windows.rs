//! Run newline frames on an owned child. A hardened server runs in the
//! Windows LPAC jail with the workspace read-only and a private scratch root.

use serde_json::Value;
use std::{
    env, fs,
    io::{self, Read, Write},
    path::{Path, PathBuf},
    process::{Command, Stdio},
    thread,
};
use tokio::sync::mpsc;
use vis_core::{
    ApiError,
    mcp::{Definition, fault},
    services::ApiFuture,
};
use vis_guest_native::{StopScope, WorkerProcess, blocked_env};
use vis_jail_native::files::Authority;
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

/// The child dies with the pipe. Blocking pipe ends run on their own threads.
enum Owned {
    Jailed(Box<dyn WorkerProcess>),
    Plain(std::process::Child),
}

impl Drop for Owned {
    fn drop(&mut self) {
        match self {
            Self::Jailed(child) => {
                let _ = child.signal(StopScope::Tree, true);
                let _ = child.wait();
            }
            Self::Plain(child) => {
                let _ = child.kill();
                let _ = child.wait();
            }
        }
    }
}

struct Pipe {
    input: mpsc::UnboundedSender<Vec<u8>>,
    output: mpsc::Receiver<Vec<u8>>,
    _child: Owned,
    _scratch: Option<Scratch>,
}

fn failed() -> ApiError {
    fault(400, "mcp/stdio-closed", "Cannot use the MCP stdio pipe.")
}

impl ChildPipe for Pipe {
    fn write(&mut self, frame: Vec<u8>) -> ApiFuture<'_, ()> {
        Box::pin(async move { self.input.send(frame).map_err(|_| failed()) })
    }

    /// A channel receive is cancel safe: an unread chunk stays queued.
    fn read(&mut self) -> ApiFuture<'_, Option<Vec<u8>>> {
        Box::pin(async move { Ok(self.output.recv().await) })
    }
}

type Bridge = (mpsc::UnboundedSender<Vec<u8>>, mpsc::Receiver<Vec<u8>>);

fn bridge(
    mut stdin: Box<dyn Write + Send>,
    mut stdout: Box<dyn Read + Send>,
) -> io::Result<Bridge> {
    let (input, mut frames) = mpsc::unbounded_channel::<Vec<u8>>();
    let (chunks, output) = mpsc::channel(16);
    thread::Builder::new()
        .name("vis-mcp-stdin".into())
        .spawn(move || {
            while let Some(frame) = frames.blocking_recv() {
                if stdin
                    .write_all(&frame)
                    .and_then(|()| stdin.flush())
                    .is_err()
                {
                    break;
                }
            }
        })?;
    thread::Builder::new()
        .name("vis-mcp-stdout".into())
        .spawn(move || {
            let mut buffer = vec![0; 8192];
            loop {
                match stdout.read(&mut buffer) {
                    Ok(0) | Err(_) => break,
                    Ok(n) => {
                        if chunks
                            .blocking_send(buffer.get(..n).unwrap_or_default().to_vec())
                            .is_err()
                        {
                            break;
                        }
                    }
                }
            }
        })?;
    Ok((input, output))
}

struct Started {
    scratch: Option<Scratch>,
    stdin: Box<dyn Write + Send>,
    stdout: Box<dyn Read + Send>,
    child: Owned,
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
            let started = match start {
                Ok(Ok(started)) => started,
                Ok(Err(error)) => {
                    eprintln!("Cannot start the MCP server: {error}");
                    return Err(start_fault(confined));
                }
                Err(_) => return Err(start_fault(confined)),
            };
            let (input, output) = bridge(started.stdin, started.stdout).map_err(|_| failed())?;
            let pipe: Box<dyn ChildPipe> = Box::new(Pipe {
                input,
                output,
                _child: started.child,
                _scratch: started.scratch,
            });
            Ok(pipe)
        })
    }
}

fn start_fault(confined: bool) -> ApiError {
    fault(
        400,
        "mcp/test-failed",
        if confined {
            "Cannot start the MCP server inside the OS jail."
        } else {
            "Cannot start the MCP server."
        },
    )
}

fn harden(global: &Value) -> bool {
    global["jail"]["mcp_stdio"] == true
}

/// Find a bare command name on the host PATH with the PATHEXT extensions.
fn resolve(name: &Path) -> Option<PathBuf> {
    let extensions: Vec<String> = env::var("PATHEXT")
        .unwrap_or_else(|_| ".COM;.EXE;.BAT;.CMD".into())
        .split(';')
        .filter(|ext| !ext.is_empty())
        .map(str::to_owned)
        .collect();
    let path = env::var_os("PATH")?;
    env::split_paths(&path).find_map(|dir| {
        let base = dir.join(name);
        let mut names = vec![];
        if name.extension().is_some() {
            names.push(base.clone());
        }
        for ext in &extensions {
            let mut file = base.clone().into_os_string();
            file.push(ext);
            names.push(PathBuf::from(file));
        }
        names
            .into_iter()
            .find(|candidate| candidate.is_file())
            .and_then(|found| crate::compat::fs::canonicalize(&found).ok())
    })
}

fn spawn(
    state: &Path,
    root: Option<PathBuf>,
    global: &Value,
    raw: &Value,
    spec: &Value,
) -> io::Result<Started> {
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
        crate::compat::fs::canonicalize(name)?
    } else if name.components().count() == 1 {
        resolve(name).ok_or_else(bad)?
    } else {
        return Err(bad());
    };
    if !harden(global) {
        let temp = crate::compat::fs::canonicalize(env::temp_dir())?;
        let home = env::var_os("USERPROFILE")
            .map(PathBuf::from)
            .unwrap_or_else(|| state.to_owned());
        let cwd = spec["cwd"]
            .as_str()
            .and_then(|cwd| crate::compat::fs::canonicalize(Path::new(cwd)).ok())
            .filter(|cwd| cwd.is_dir())
            .map_or_else(env::current_dir, Ok)?;
        let mut command = command(executable, cwd, &home, &temp, spec)?;
        for name in [
            "PATH",
            "PATHEXT",
            "SystemRoot",
            "SystemDrive",
            "ProgramFiles",
            "APPDATA",
            "LOCALAPPDATA",
            "USERNAME",
            "COMSPEC",
        ] {
            if let Some(value) = env::var_os(name) {
                command.env(name, value);
            }
        }
        let mut child = command
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::null())
            .spawn()?;
        let (Some(stdin), Some(stdout)) = (child.stdin.take(), child.stdout.take()) else {
            return Err(io::Error::other("The MCP server has no pipes."));
        };
        return Ok(Started {
            scratch: None,
            stdin: Box::new(stdin),
            stdout: Box::new(stdout),
            child: Owned::Plain(child),
        });
    }
    let (resources, scope, authority, scratch) =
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
        |text| crate::compat::fs::canonicalize(Path::new(text)),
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
    let mut command = command(executable, cwd, &scratch.0, &scratch.0, spec)?;
    for name in ["PATH", "PATHEXT", "COMSPEC"] {
        if let Some(value) = env::var_os(name) {
            command.env(name, value);
        }
    }
    let jail = vis_tools::native::Jail::load(&resources, &scratch.0)?;
    let pipe = vis_tools::native::spawn_pipe(&jail, command, &profile)?;
    Ok(Started {
        scratch: Some(scratch),
        stdin: pipe.stdin,
        stdout: pipe.stdout,
        child: Owned::Jailed(pipe.child),
    })
}

/// The provider sets SystemRoot, TEMP, TMP and LOCALAPPDATA inside the jail.
fn command(
    executable: PathBuf,
    cwd: PathBuf,
    home: &Path,
    temp: &Path,
    spec: &Value,
) -> io::Result<Command> {
    let mut command = Command::new(executable);
    command
        .env_clear()
        .current_dir(cwd)
        .env("USERPROFILE", home)
        .env("TEMP", temp)
        .env("TMP", temp)
        .args(
            spec["args"]
                .as_array()
                .into_iter()
                .flatten()
                .filter_map(Value::as_str),
        );
    for (name, value) in spec["env"].as_object().into_iter().flatten() {
        let reserved = ["USERPROFILE", "TEMP", "TMP", "PATH"]
            .iter()
            .any(|key| key.eq_ignore_ascii_case(name));
        if !blocked_env(name.as_bytes()) && !reserved {
            let value = value
                .as_str()
                .ok_or_else(|| io::Error::other("Invalid MCP environment value."))?;
            command.env(name, value);
        }
    }
    Ok(command)
}
