use super::{Approved, CallbackCancel, Value};
use crate::host::extensions::approval::{self, Program};
use serde::Deserialize;
use serde_json::json;
use std::{
    collections::BTreeMap,
    fs::{self, File, OpenOptions},
    io::{self, Read, Write},
    os::unix::{fs::OpenOptionsExt, process::CommandExt},
    path::{Path, PathBuf},
    process::{Command, ExitStatus},
    sync::atomic::{AtomicU64, Ordering},
    time::{Duration, Instant},
};
use vis_guest::native::{StopScope, WorkerProcess};

const OUTPUT_BYTES: u64 = 512 * 1024;

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Request {
    name: String,
    #[serde(default)]
    args: Vec<String>,
    cwd: Option<PathBuf>,
    #[serde(default)]
    env: BTreeMap<String, String>,
    stdin: Option<String>,
    timeout_ms: Option<u64>,
}

fn short(text: &str, max: usize) -> bool {
    text.len() <= max && !text.contains('\0')
}

impl Request {
    fn bounds(&self) -> bool {
        self.args.len() <= 256
            && self.args.iter().all(|a| short(a, 16_384))
            && self
                .cwd
                .as_deref()
                .is_none_or(|p| p.is_absolute() && p.to_str().is_some_and(|s| short(s, 4096)))
            && self.env.len() <= 32
            && self.env.values().all(|v| short(v, 16_384))
            && self.stdin.as_ref().is_none_or(|s| s.len() <= 256 * 1024)
            && self.timeout_ms.is_none_or(|ms| (1..=910_000).contains(&ms))
    }
}

pub(super) fn run(
    approved: &Approved,
    payload: Value,
    cancel: &CallbackCancel,
) -> io::Result<Value> {
    let input: Request = serde_json::from_value(payload)?;
    if !input.bounds() {
        return Err(io::Error::other(
            "Invalid host-exec arguments, cwd, environment, stdin or timeout.",
        ));
    }
    let pin = approved.programs.get(&input.name).ok_or_else(|| {
        io::Error::other("The program is not declared in permissions.executables and approved.")
    })?;
    if let Some(key) = input
        .env
        .keys()
        .find(|key| !approval::allowed_host_env(key))
    {
        return Err(io::Error::other(format!(
            "Forbidden host-exec environment name {key:?}."
        )));
    }
    if cancel.is_cancelled() {
        return Err(cancelled());
    }
    let dirs = Dirs::open(approved, pin)?;
    tokio::runtime::Builder::new_current_thread()
        .enable_all()
        .build()?
        .block_on(execute(approved, pin, &dirs, input, cancel))
}

mod isolation;
mod jailed;
pub(super) use isolation::Dirs;
use isolation::command;
#[cfg(test)]
pub(super) use isolation::private_tmp;
#[cfg(test)]
pub(super) use jailed::profile;

fn verify_pin(pin: &Program) -> io::Result<()> {
    match approval::executable_pin(&pin.path) {
        Ok((path, sha256, size))
            if path == pin.path && sha256 == pin.sha256 && size == pin.size =>
        {
            Ok(())
        }
        _ => Err(io::Error::other(format!(
            "Approved host program {:?} changed or is missing. Reinstall the extension to review it again.",
            pin.name
        ))),
    }
}

fn cancelled() -> io::Error {
    io::Error::new(
        io::ErrorKind::Interrupted,
        "The host program was cancelled.",
    )
}

/// Host-only files for one call: the jail cannot see them, and a daemon that keeps
/// its output open cannot hold the call.
struct Io {
    paths: [PathBuf; 3],
}

impl Io {
    fn new(dir: &Path, stdin: Option<&str>) -> io::Result<Self> {
        static NEXT: AtomicU64 = AtomicU64::new(0);
        let stem = format!(
            "{}-{}",
            std::process::id(),
            NEXT.fetch_add(1, Ordering::Relaxed)
        );
        let io = Self {
            paths: ["stdin", "stdout", "stderr"].map(|kind| dir.join(format!("{stem}.{kind}"))),
        };
        for path in &io.paths {
            fs::remove_file(path).unwrap_or_default();
        }
        create(&io.paths[0])?.write_all(stdin.unwrap_or_default().as_bytes())?;
        Ok(io)
    }

    fn input(&self) -> io::Result<File> {
        File::open(&self.paths[0])
    }

    fn output(&self, stream: usize) -> io::Result<File> {
        create(self.path(stream)?)
    }

    fn path(&self, stream: usize) -> io::Result<&Path> {
        self.paths
            .get(stream)
            .map(PathBuf::as_path)
            .ok_or_else(|| io::Error::other("No such host program stream."))
    }

    fn too_large(&self) -> bool {
        self.paths[1..]
            .iter()
            .any(|path| fs::metadata(path).is_ok_and(|meta| meta.len() > OUTPUT_BYTES))
    }

    fn read(&self, stream: usize) -> io::Result<String> {
        let mut buffer = Vec::new();
        File::open(self.path(stream)?)?
            .take(OUTPUT_BYTES + 1)
            .read_to_end(&mut buffer)?;
        if u64::try_from(buffer.len()).unwrap_or(u64::MAX) > OUTPUT_BYTES {
            return Err(too_large());
        }
        Ok(String::from_utf8_lossy(&buffer).into_owned())
    }
}

impl Drop for Io {
    fn drop(&mut self) {
        for path in &self.paths {
            fs::remove_file(path).unwrap_or_default();
        }
    }
}

fn create(path: &Path) -> io::Result<File> {
    OpenOptions::new()
        .write(true)
        .create_new(true)
        .mode(0o600)
        .open(path)
}

fn too_large() -> io::Error {
    io::Error::other("Host program output exceeded 512 KiB on one stream.")
}

/// A started program: in its jail, or in its own process group on the host.
enum Running {
    Jailed(Box<dyn WorkerProcess>),
    Host {
        child: std::process::Child,
        group: i32,
    },
}

impl Running {
    fn try_wait(&mut self) -> io::Result<Option<ExitStatus>> {
        match self {
            Self::Jailed(child) => child.try_wait(),
            Self::Host { child, .. } => child.try_wait(),
        }
    }

    /// Stop the whole tree, after a failure, a timeout or a cancel.
    fn kill(self) {
        match self {
            Self::Jailed(mut child) => {
                child.signal(StopScope::Tree, true).unwrap_or_default();
            }
            Self::Host { mut child, group } => {
                // SAFETY: this child started its own process group. Signal that group, not the gateway's.
                unsafe { libc::killpg(group, libc::SIGKILL) };
                child.wait().map(drop).unwrap_or_default();
            }
        }
    }

    /// End the call. A background program keeps its descendants until the session ends.
    fn finish(self, approved: &Approved, background: bool) {
        match self {
            Self::Jailed(mut child) => {
                if background {
                    // The jail keeps the retired tree; its launcher stops it with the session.
                    child
                        .capture_descendants(StopScope::Worker)
                        .map(drop)
                        .unwrap_or_default();
                }
            }
            Self::Host { group, .. } if background => {
                if let Ok(mut groups) = approved.live.groups.lock() {
                    groups.push(group);
                }
            }
            Self::Host { group, .. } => {
                // SAFETY: this child started its own process group. Signal that group, not the gateway's.
                unsafe { libc::killpg(group, libc::SIGKILL) };
            }
        }
    }
}

fn start(
    approved: &Approved,
    pin: &Program,
    dirs: &Dirs,
    mut command: Command,
    io: &Io,
    network: &jailed::Network,
) -> io::Result<Running> {
    if pin.jail {
        return jailed::spawn(approved, pin, dirs, command, io, network).map(Running::Jailed);
    }
    command
        .process_group(0)
        .stdin(io.input()?)
        .stdout(io.output(1)?)
        .stderr(io.output(2)?);
    let child = command.spawn()?;
    let group =
        i32::try_from(child.id()).map_err(|_| io::Error::other("No host process group."))?;
    Ok(Running::Host { child, group })
}

async fn execute(
    approved: &Approved,
    pin: &Program,
    dirs: &Dirs,
    input: Request,
    cancel: &CallbackCancel,
) -> io::Result<Value> {
    let begin = Instant::now();
    verify_pin(pin)?;
    if cancel.is_cancelled() {
        return Err(cancelled());
    }
    let network = jailed::Network::start(approved, pin).await?;
    let command = command(approved, pin, dirs, &input, &network.environment())?;
    let io = Io::new(&dirs.io, input.stdin.as_deref())?;
    let mut running = start(approved, pin, dirs, command, &io, &network)?;
    let timeout = Duration::from_millis(input.timeout_ms.unwrap_or(300_000));
    let status = loop {
        let failure = if cancel.is_cancelled() {
            Some(cancelled())
        } else if begin.elapsed() > timeout {
            Some(io::Error::new(
                io::ErrorKind::TimedOut,
                "The host program timed out.",
            ))
        } else if io.too_large() {
            Some(too_large())
        } else {
            None
        };
        if let Some(error) = failure {
            running.kill();
            return Err(error);
        }
        match running.try_wait() {
            Ok(Some(status)) => break status,
            Ok(None) => tokio::time::sleep(Duration::from_millis(10)).await,
            Err(error) => {
                running.kill();
                return Err(error);
            }
        }
    };
    running.finish(approved, pin.background);
    let (stdout, stderr) = (io.read(1)?, io.read(2)?);
    Ok(json!({
        "path": pin.path,
        "home_mode": pin.home,
        "jailed": pin.jail,
        "exit_code": status.code(),
        "stdout": stdout,
        "stderr": stderr,
        "duration_ms": u64::try_from(begin.elapsed().as_millis()).unwrap_or(u64::MAX),
    }))
}
