//! Run a project toolchain in the session jail and read all of its output.

use std::{
    fmt,
    future::IntoFuture,
    io,
    path::{Path, PathBuf},
    pin::Pin,
    time::{Duration, Instant},
};
use vis_extension::{CallContext, Error, services::ShellTask};

/// How long a toolchain run may take unless the caller sets [`Run::timeout`].
pub const DEFAULT_TIMEOUT: Duration = Duration::from_secs(300);

#[cfg(not(windows))]
/// Mirror both streams to the task log. Pipelines wait for both copies before
/// the worker reads the files. FD 3 routes stdout around the stderr pipe.
const BASH: &str = r#"vis_run() {
    { "$@" 2>&1 >&3 3>&- | tee "$VIS_LANG_ERR" >&2; exit "${PIPESTATUS[0]}"; } 3>&1 | tee "$VIS_LANG_OUT"
    return "${PIPESTATUS[0]}"
}; vis_run"#;

#[cfg(windows)]
/// PowerShell: the same, and exit 127 like Bash when the program is missing.
const POWERSHELL: &str = "function vis-run { $p, $r = $args; \
if (-not (Get-Command -Name $p -CommandType Application -ErrorAction Ignore)) { \
\"${p}: command not found\" > $env:VIS_LANG_ERR; exit 127 }; \
& $p @r > $env:VIS_LANG_OUT 2> $env:VIS_LANG_ERR; exit $LASTEXITCODE }; vis-run";

/// The last `limit` characters: what a stopped run did at the end.
fn ending(text: &str, limit: usize) -> &str {
    let start = text.char_indices().rev().nth(limit.saturating_sub(1));
    start.and_then(|(at, _)| text.get(at..)).unwrap_or(text)
}

/// What a command wrote, for an error message: stdout, then stderr.
pub async fn said(task: &ShellTask<'_>) -> String {
    let stdout = task.stdout().await.unwrap_or_default();
    stdout + &task.stderr().await.unwrap_or_default()
}

/// A finished toolchain run. The output is complete, not clipped.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct ToolRun {
    pub command: Vec<String>,
    pub exit_code: i32,
    pub out: String,
    pub err: String,
    pub duration_ms: u64,
}

/// Keep the cause at the top and the final status below a long stack trace.
pub(crate) fn excerpt(text: &str) -> std::borrow::Cow<'_, str> {
    clip(text, 1_000)
}

/// Like [`excerpt`], with about `limit` characters: 70 % from the top.
pub(crate) fn clip(text: &str, limit: usize) -> std::borrow::Cow<'_, str> {
    let below = limit.saturating_mul(3) / 10;
    let Some((head, _)) = text.char_indices().nth(limit.saturating_sub(below)) else {
        return text.into();
    };
    let tail = text
        .char_indices()
        .rev()
        .nth(below.saturating_sub(1))
        .map_or(0, |(at, _)| at);
    if tail <= head {
        return text.into();
    }
    let part = |range| text.get(range).unwrap_or_default();
    format!("{}\n…\n{}", part(0..head), part(tail..text.len())).into()
}

impl ToolRun {
    /// Evidence for a missing or invalid tool report. Never print the environment.
    #[must_use]
    pub fn failure_details(&self, root: &Path) -> String {
        let mut message = format!(
            "Command: {}\nDirectory: {}\nExit code: {}",
            excerpt(&format!("{:?}", self.command)),
            root.display(),
            self.exit_code
        );
        for (label, stream) in [("stderr", &self.err), ("stdout", &self.out)] {
            let stream = stream.trim();
            if !stream.is_empty() {
                message.push_str(&format!("\n{label}: {}", excerpt(stream)));
            }
        }
        message
    }

    #[must_use]
    pub fn is_ok(&self) -> bool {
        self.exit_code == 0
    }
}

/// The end of both streams of a stopped run. A host fault holds at most 4,096 characters.
fn endings(out: &str, err: &str) -> String {
    let mut text = String::new();
    for (label, stream) in [("stderr", err), ("stdout", out)] {
        let stream = stream.trim();
        if !stream.is_empty() {
            text.push_str(&format!("\n{label}: {}", ending(stream, 1_500)));
        }
    }
    text
}

/// Why a toolchain run gave no result.
#[derive(Debug)]
pub enum RunError {
    /// The program is not installed or not on `PATH`.
    Missing(String),
    /// The run passed its time limit and was stopped.
    Timeout {
        program: String,
        limit: Duration,
        /// The end of both streams, for the reader of the error.
        output: String,
    },
    /// The host refused or lost the run.
    Host(Error),
}

impl fmt::Display for RunError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Missing(program) => write!(f, "{program} is not installed or not on PATH."),
            Self::Timeout {
                program,
                limit,
                output,
            } => {
                write!(
                    f,
                    "{program} ran longer than {} s and was stopped.{output}",
                    limit.as_secs()
                )
            }
            Self::Host(error) => error.fmt(f),
        }
    }
}

impl std::error::Error for RunError {}

impl From<Error> for RunError {
    fn from(error: Error) -> Self {
        Self::Host(error)
    }
}

impl From<io::Error> for RunError {
    fn from(error: io::Error) -> Self {
        Self::Host(Error::Transport(error))
    }
}

impl From<RunError> for Error {
    fn from(error: RunError) -> Self {
        match error {
            RunError::Host(error) => error,
            RunError::Missing(_) => Self::fault("tool-missing", error.to_string(), None),
            RunError::Timeout { .. } => Self::fault("tool-timeout", error.to_string(), None),
        }
    }
}

/// Run `argv` in the session jail: `run(cx, ["ruff", "check", "."]).cwd(root).await`.
pub fn run<I, S>(cx: &CallContext, argv: I) -> Run<'_>
where
    I: IntoIterator<Item = S>,
    S: Into<String>,
{
    Run {
        cx,
        argv: argv.into_iter().map(Into::into).collect(),
        cwd: None,
        env: Vec::new(),
        env_remove: Vec::new(),
        stdin: None,
        timeout: DEFAULT_TIMEOUT,
    }
}

/// A toolchain run to start. Await it for the [`ToolRun`].
#[must_use = "a run starts only when awaited"]
#[derive(Debug)]
pub struct Run<'a> {
    cx: &'a CallContext,
    argv: Vec<String>,
    cwd: Option<String>,
    env: Vec<(String, String)>,
    env_remove: Vec<String>,
    stdin: Option<String>,
    timeout: Duration,
}

impl Run<'_> {
    pub fn cwd(mut self, dir: impl Into<PathBuf>) -> Self {
        self.cwd = Some(dir.into().to_string_lossy().into_owned());
        self
    }

    pub fn env(mut self, name: impl Into<String>, value: impl Into<String>) -> Self {
        self.env.push((name.into(), value.into()));
        self
    }

    pub fn env_remove(mut self, name: impl Into<String>) -> Self {
        self.env_remove.push(name.into());
        self
    }

    pub fn stdin(mut self, text: impl Into<String>) -> Self {
        self.stdin = Some(text.into());
        self
    }

    pub fn timeout(mut self, limit: Duration) -> Self {
        self.timeout = limit;
        self
    }

    async fn start(self) -> Result<ToolRun, RunError> {
        let program = self
            .argv
            .first()
            .cloned()
            .ok_or_else(|| RunError::Missing(String::new()))?;
        let work = Work::new(&self.cx.temp_dir().await?)?;
        let (out, err) = (work.0.join("out"), work.0.join("err"));
        #[cfg(windows)]
        let shell = self.cx.powershell(POWERSHELL);
        #[cfg(not(windows))]
        let shell = self.cx.bash(BASH);
        let mut shell = shell
            .args(self.argv.iter().cloned())
            .env(crate::Var::LangOut, out.to_string_lossy())
            .env(crate::Var::LangErr, err.to_string_lossy())
            .timeout(self.timeout)
            .wait(None);
        if let Some(dir) = self.cwd {
            shell = shell.cwd(dir);
        }
        for (name, value) in self.env {
            shell = shell.env(name, value);
        }
        for name in self.env_remove {
            shell = shell.env_remove(name);
        }
        if let Some(text) = self.stdin {
            shell = shell.stdin(text);
        }
        let started = Instant::now();
        let task = shell.await?;
        let duration_ms = u64::try_from(started.elapsed().as_millis()).unwrap_or(u64::MAX);
        let read = |path: &PathBuf| {
            crate::fs::read(path)
                .map(|bytes| String::from_utf8_lossy(&bytes).into_owned())
                .unwrap_or_default()
        };
        let (out, err) = (read(&out), read(&err));
        if task.timed_out() {
            return Err(RunError::Timeout {
                program,
                limit: self.timeout,
                output: endings(&out, &err),
            });
        }
        let exit_code = task.returncode().unwrap_or(-1);
        if exit_code == 127 && err.contains("not found") {
            return Err(RunError::Missing(program));
        }
        Ok(ToolRun {
            command: self.argv,
            exit_code,
            out,
            err,
            duration_ms,
        })
    }
}

impl<'a> IntoFuture for Run<'a> {
    type Output = Result<ToolRun, RunError>;
    type IntoFuture = Pin<Box<dyn Future<Output = Self::Output> + 'a>>;

    fn into_future(self) -> Self::IntoFuture {
        Box::pin(self.start())
    }
}

/// A private directory for one run's output, removed when the run ends.
struct Work(PathBuf);

impl Work {
    fn new(scratch: &Path) -> io::Result<Self> {
        let base = scratch.join("vis-lang");
        crate::fs::create_dir_all(&base)?;
        let nanos = std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .map_or(0, |d| d.as_nanos());
        for attempt in 0..16_u32 {
            let path = base.join(format!("run-{}-{nanos}-{attempt}", std::process::id()));
            match crate::fs::create_dir(&path) {
                Ok(()) => return Ok(Self(path)),
                Err(e) if e.kind() == io::ErrorKind::AlreadyExists => {}
                Err(e) => return Err(e),
            }
        }
        Err(io::Error::new(
            io::ErrorKind::AlreadyExists,
            "no free run directory",
        ))
    }
}

impl Drop for Work {
    fn drop(&mut self) {
        // A run directory left behind is scratch the host clears with the worker.
        crate::fs::remove_dir_all(&self.0).ok();
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_stopped_run_shows_the_end_of_its_output() {
        let stopped = |out: &str, err: &str| {
            RunError::Timeout {
                program: "cargo".into(),
                limit: Duration::from_secs(900),
                output: endings(out, err),
            }
            .to_string()
        };
        let quiet = "cargo ran longer than 900 s and was stopped.";
        assert_eq!(stopped("", " \n"), quiet);
        let shown = stopped("test a ... ok\ntest slow ... ", "Compiling fixture\n");
        assert_eq!(
            shown,
            format!("{quiet}\nstderr: Compiling fixture\nstdout: test a ... ok\ntest slow ...")
        );
        let long = stopped(
            &format!("{}last test", "ż".repeat(9_000)),
            &"ƛ".repeat(9_000),
        );
        assert!(long.ends_with("last test"));
        assert!(long.chars().count() < 4_000);
    }

    #[test]
    fn runner_evidence_keeps_the_cause_and_end_of_both_streams() {
        let run = ToolRun {
            command: vec!["vitest".into(), "run".into()],
            exit_code: 1,
            err: format!("Missing config\n{}\nlast frame", "ż".repeat(3000)),
            out: format!("Starting\n{}\nStopped", "ƛ".repeat(3000)),
            ..ToolRun::default()
        };
        let details = run.failure_details(Path::new("pkg"));
        for part in [
            "vitest",
            "pkg",
            "Exit code: 1",
            "stderr: Missing config",
            "last frame",
            "stdout: Starting",
            "Stopped",
        ] {
            assert!(details.contains(part), "{part}");
        }
        assert!(details.chars().count() < 2200);
    }
}
