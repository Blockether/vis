use super::{Approved, CallbackCancel, Value};
use crate::host::extensions::approval;
use serde::Deserialize;
use serde_json::json;
use std::{
    collections::BTreeMap,
    env, io,
    path::{Path, PathBuf},
    process::Stdio,
    time::{Duration, Instant},
};
use tokio::{
    io::{AsyncRead, AsyncReadExt, AsyncWriteExt},
    process::Command,
};

const OUTPUT_BYTES: usize = 512 * 1024;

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

fn allowed_env(key: &str) -> bool {
    key.len() <= 128
        && key
            .as_bytes()
            .first()
            .is_some_and(|b| b.is_ascii_alphabetic() || *b == b'_')
        && key.bytes().all(|b| b.is_ascii_alphanumeric() || b == b'_')
        && !["LD_", "DYLD_", "LDR_", "_RLD", "BASH_FUNC_"]
            .iter()
            .any(|prefix| key.starts_with(prefix))
        && !matches!(key, "PATH" | "HOME" | "BASH_ENV" | "ENV" | "SHELLOPTS")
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
            && self
                .env
                .iter()
                .all(|(k, v)| allowed_env(k) && short(v, 16_384))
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
        io::Error::other("The program is not declared and approved for unjailed execution.")
    })?;
    let path_env = env::join_paths(
        env::split_paths(&env::var_os("PATH").unwrap_or_default()).filter(|dir| dir.is_absolute()),
    )
    .map_err(io::Error::other)?;
    let (path, _) = approval::resolve_program(&input.name, &path_env)
        .ok().filter(|(path, digest)| *path == pin.path && *digest == pin.sha256)
        .ok_or_else(|| io::Error::other(format!("Approved host program {:?} changed or is no longer on PATH. Reinstall the extension to review it again.", input.name)))?;
    if cancel.is_cancelled() {
        return Err(cancelled());
    }
    let mut command = Command::new(&path);
    command
        .args(&input.args)
        .current_dir(input.cwd.as_deref().unwrap_or(&approved.cwd))
        .env_clear()
        .env("HOME", &approved.home)
        .env("PATH", path_env)
        .envs(host_env())
        .envs(&input.env)
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .process_group(0)
        .kill_on_drop(true);
    tokio::runtime::Builder::new_current_thread()
        .enable_all()
        .build()?
        .block_on(execute(command, &path, input, cancel))
}

fn host_env() -> impl Iterator<Item = (&'static str, std::ffi::OsString)> {
    [
        "USER",
        "LOGNAME",
        "LANG",
        "LC_ALL",
        "TMPDIR",
        "DISPLAY",
        "WAYLAND_DISPLAY",
        "XDG_RUNTIME_DIR",
        "XDG_CONFIG_HOME",
        "XDG_CACHE_HOME",
        "XDG_DATA_HOME",
        "PLAYWRIGHT_BROWSERS_PATH",
    ]
    .into_iter()
    .filter_map(|key| env::var_os(key).map(|value| (key, value)))
}

fn cancelled() -> io::Error {
    io::Error::new(
        io::ErrorKind::Interrupted,
        "The host program was cancelled.",
    )
}

async fn capture(mut pipe: impl AsyncRead + Unpin) -> io::Result<String> {
    let mut buffer = Vec::new();
    (&mut pipe)
        .take(u64::try_from(OUTPUT_BYTES + 1).unwrap_or(u64::MAX))
        .read_to_end(&mut buffer)
        .await?;
    if buffer.len() > OUTPUT_BYTES {
        return Err(io::Error::other(
            "Host program output exceeded 512 KiB on one stream.",
        ));
    }
    Ok(String::from_utf8_lossy(&buffer).into_owned())
}

async fn execute(
    mut command: Command,
    path: &Path,
    input: Request,
    cancel: &CallbackCancel,
) -> io::Result<Value> {
    let start = Instant::now();
    let mut child = command.spawn()?;
    let group = child
        .id()
        .and_then(|id| i32::try_from(id).ok())
        .ok_or_else(|| io::Error::other("No host process group."))?;
    let mut stdin = child
        .stdin
        .take()
        .ok_or_else(|| io::Error::other("No stdin pipe."))?;
    let stdout = child
        .stdout
        .take()
        .ok_or_else(|| io::Error::other("No stdout pipe."))?;
    let stderr = child
        .stderr
        .take()
        .ok_or_else(|| io::Error::other("No stderr pipe."))?;
    let send = async move {
        match stdin
            .write_all(input.stdin.as_deref().unwrap_or_default().as_bytes())
            .await
        {
            Err(error) if error.kind() == io::ErrorKind::BrokenPipe => Ok(()),
            result => result,
        }
    };
    let timeout = Duration::from_millis(input.timeout_ms.unwrap_or(60_000));
    let wait = async { tokio::try_join!(capture(stdout), capture(stderr), send, child.wait()) };
    let result = tokio::select! {
        biased;
        () = interruption(cancel) => Err(cancelled()),
        result = tokio::time::timeout(timeout, wait) => result.unwrap_or_else(|_| Err(io::Error::new(io::ErrorKind::TimedOut, "The host program timed out."))),
    };
    let (stdout, stderr, (), status) = match result {
        Ok(output) => output,
        Err(error) => {
            // SAFETY: this child started its own process group. Signal that group, not the gateway's.
            unsafe { libc::killpg(group, libc::SIGKILL) };
            let _ = child.wait().await;
            return Err(error);
        }
    };
    Ok(
        json!({"path":path,"exit_code":status.code(),"stdout":stdout,"stderr":stderr,
        "duration_ms":u64::try_from(start.elapsed().as_millis()).unwrap_or(u64::MAX)}),
    )
}

async fn interruption(cancel: &CallbackCancel) {
    while !cancel.is_cancelled() {
        tokio::time::sleep(Duration::from_millis(20)).await;
    }
}
