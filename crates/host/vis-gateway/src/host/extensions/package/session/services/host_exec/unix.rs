use super::{Approved, CallbackCancel, Value};
use crate::host::extensions::approval::{self, HomeMode, UnjailedProgram};
use serde::Deserialize;
use serde_json::json;
use std::{
    collections::BTreeMap,
    io,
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
        io::Error::other("The program is not declared and approved for unjailed execution.")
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
    let mut command = command(approved, pin, &input)?;
    command.process_group(0).kill_on_drop(true);
    tokio::runtime::Builder::new_current_thread()
        .enable_all()
        .build()?
        .block_on(execute(command, pin, input, cancel))
}

mod isolation;
use isolation::command;

fn verify_pin(pin: &UnjailedProgram) -> io::Result<()> {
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
    pin: &UnjailedProgram,
    input: Request,
    cancel: &CallbackCancel,
) -> io::Result<Value> {
    let start = Instant::now();
    verify_pin(pin)?;
    if cancel.is_cancelled() {
        return Err(cancelled());
    }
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
    let timeout = Duration::from_millis(input.timeout_ms.unwrap_or(300_000));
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
        json!({"path":pin.path,"home_mode":pin.home,"exit_code":status.code(),"stdout":stdout,"stderr":stderr,
        "duration_ms":u64::try_from(start.elapsed().as_millis()).unwrap_or(u64::MAX)}),
    )
}

async fn interruption(cancel: &CallbackCancel) {
    while !cancel.is_cancelled() {
        tokio::time::sleep(Duration::from_millis(20)).await;
    }
}
