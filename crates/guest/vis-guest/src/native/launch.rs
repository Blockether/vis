#[derive(Clone, Debug, Eq, PartialEq)]
pub enum LaunchPurpose {
    Version,
    Worker {
        control_socket: PathBuf,
        run_dir: PathBuf,
    },
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum StopScope {
    Worker,
    Tree,
}

/// Host-owned output files. Input is always closed for worker launches.
/// `None` discards a stream. File handles are not inherited from the host.
#[derive(Debug, Default)]
pub struct LaunchStdio {
    pub stdout: Option<File>,
    pub stderr: Option<File>,
}

impl LaunchStdio {
    /// Set all three streams on a standard command (for example in a test adapter).
    pub fn apply(self, command: &mut Command) {
        command
            .stdin(Stdio::null())
            .stdout(self.stdout.map_or_else(Stdio::null, Stdio::from))
            .stderr(self.stderr.map_or_else(Stdio::null, Stdio::from));
    }
}

/// The host supplies the OS jail. There is no unjailed production launcher
/// here. The launcher must apply the host's policy to both launch purposes,
/// preserve explicit stdio, and arrange the worker's socket access.
/// `Worker` runs each spawn off the calling thread, including artifact checks.
pub trait Launcher: Send + Sync + 'static {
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
    fn id(&self) -> u32;
    /// Match the process identity supplied by the kernel for the control socket.
    fn is_peer_pid(&self, pid: u32) -> bool {
        pid == self.id()
    }
    fn try_wait(&mut self) -> io::Result<Option<ExitStatus>>;
    /// Save stable process handles before the gateway closes the peer.
    fn capture_descendants(&mut self, scope: StopScope) -> io::Result<()>;
    fn signal(&mut self, scope: StopScope, force: bool) -> io::Result<()>;
    fn wait(&mut self) -> io::Result<ExitStatus>;
}
