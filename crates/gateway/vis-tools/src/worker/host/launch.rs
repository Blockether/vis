#[derive(Clone, Debug, Eq, PartialEq)]
pub enum LaunchPurpose {
    Version,
    Session { run_dir: PathBuf },
    Extension { run_dir: PathBuf },
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum StopScope {
    Worker,
    Tree,
}

impl LaunchPurpose {
    pub fn run_dir(&self) -> Option<&Path> {
        match self {
            Self::Version => None,
            Self::Session { run_dir } | Self::Extension { run_dir } => Some(run_dir),
        }
    }
}

/// The host ends of the child’s stdin and stdout. Stderr is never protocol.
pub struct ControlPipes {
    pub write: Box<dyn io::Write + Send>,
    pub read: Box<dyn io::Read + Send>,
}

impl fmt::Debug for ControlPipes {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.debug_struct("ControlPipes").finish_non_exhaustive()
    }
}

impl ControlPipes {
    pub fn new(
        write: impl io::Write + Send + 'static,
        read: impl io::Read + Send + 'static,
    ) -> Self {
        Self {
            write: Box::new(write),
            read: Box::new(read),
        }
    }
}

/// Host-owned log files. Protocol launches use stdin and stdout as pipes.
#[derive(Debug, Default)]
pub struct LaunchStdio {
    pub stdout: Option<File>,
    pub stderr: Option<super::LaunchStderr>,
}

impl LaunchStdio {
    /// Set all three streams on a standard command (for example in a test adapter).
    pub fn apply_for(self, command: &mut Command, purpose: &LaunchPurpose) -> io::Result<()> {
        self.apply(command)?;
        if purpose.run_dir().is_some() {
            command.stdin(Stdio::piped()).stdout(Stdio::piped());
        }
        Ok(())
    }

    pub fn apply(self, command: &mut Command) -> io::Result<()> {
        command
            .stdin(Stdio::null())
            .stdout(self.stdout.map_or_else(Stdio::null, Stdio::from))
            .stderr(
                self.stderr
                    .map(super::LaunchStderr::into_stdio)
                    .transpose()?
                    .unwrap_or_else(Stdio::null),
            );
        Ok(())
    }
}

/// The host supplies the OS jail. There is no unjailed production launcher
/// here. The launcher must apply the host's policy to both launch purposes,
/// preserve explicit stderr and supply control pipes for sessions and extensions.
/// Each spawn runs off the calling thread, including artifact checks.
pub trait Launcher: Send + Sync + 'static {
    /// Direct workers must preserve duplicate-key evidence before map decoding.
    fn extension_decoder(&self) -> fn(&[u8]) -> Option<serde_json::Value> {
        |raw| serde_json::from_slice(raw).ok()
    }

    /// Wrap the extension input so the host can fence the actual write on
    /// the pump thread, not just the earlier request submission.
    fn extension_input(&self, pipe: Box<dyn io::Write + Send>) -> Box<dyn io::Write + Send> {
        pipe
    }

    fn spawn(
        &self,
        command: Command,
        purpose: LaunchPurpose,
        stdio: LaunchStdio,
    ) -> io::Result<Box<dyn WorkerProcess>>;
}

/// Process ownership returned by the jail adapter. `signal(Tree, ...)` must
/// use handles for descendants, including those outside the original group.
/// Do not signal a reused PID. A worker-only stop leaves its descendants with
/// the jail adapter for later cleanup.
/// Methods other than `wait` must not wait for the process to exit.
pub trait WorkerProcess: Send + fmt::Debug {
    /// True if the PID was released before the output pumps finished.
    fn reaped(&self) -> bool {
        false
    }
    fn id(&self) -> u32;
    fn take_control(&mut self) -> Option<ControlPipes> {
        None
    }
    fn try_wait(&mut self) -> io::Result<Option<ExitStatus>>;
    /// Save stable process handles before the gateway closes the peer.
    fn capture_descendants(&mut self, scope: StopScope) -> io::Result<()>;
    fn signal(&mut self, scope: StopScope, force: bool) -> io::Result<()>;
    fn wait(&mut self) -> io::Result<ExitStatus>;
}
