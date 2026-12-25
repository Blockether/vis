//! Confined child and platform-specific ownership of descendants.

mod leaf;

use super::abi::{Jail, LaunchPolicy, Started, invalid};
use crate::native::{
    CommandPaths, ControlPipes, LaunchPurpose, LaunchStdio, Package, PackageEnvironment,
    PackageOperation, StopScope, WorkerProcess, exit,
};
use rustix::{
    event::{PollFd, PollFlags, Timespec, poll},
    io::Errno,
};
use std::{
    fmt,
    fs::File,
    io::{self, Read, Write},
    os::{fd::AsRawFd, unix::process::ExitStatusExt},
    path::PathBuf,
    process::{Command, ExitStatus},
    sync::{
        Arc,
        atomic::{AtomicBool, Ordering},
    },
    thread::{self, JoinHandle},
    time::{Duration, Instant},
};
use vis_policy::{Profile, Rule};
#[cfg(target_os = "macos")]
use {
    super::macos::seatbelt,
    std::{
        ffi::{CStr, CString},
        sync::{Mutex, PoisonError},
    },
};

pub trait PolicyProvider: Send + Sync + 'static {
    /// Resolve live host authority before each launch. A worker manifest cannot
    /// confer access. Use `Profile::for_worker` to check one against host paths.
    fn profile(&self, purpose: &LaunchPurpose) -> io::Result<Profile>;
}

impl<F> PolicyProvider for F
where
    F: Fn(&LaunchPurpose) -> io::Result<Profile> + Send + Sync + 'static,
{
    fn profile(&self, purpose: &LaunchPurpose) -> io::Result<Profile> {
        self(purpose)
    }
}

#[derive(Clone)]
pub struct Launcher {
    owned: Arc<Owned>,
    policy: Arc<dyn PolicyProvider>,
    home: PathBuf,
    temp: PathBuf,
    confined: bool,
    nonblocking_input: bool,
    /// The runtime end of the session descriptor socket.
    channel: Option<Arc<std::os::fd::OwnedFd>>,
}

/// The descriptor number of the session channel in a session worker.
pub const SESSION_CHANNEL_FD: i32 = 3;
/// The variable that names the session channel descriptor.
pub const SESSION_CHANNEL_ENV: &str = "VIS_FD_CHANNEL";

impl fmt::Debug for Launcher {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.debug_struct("Launcher")
            .field("jail", &self.owned.jail)
            .finish_non_exhaustive()
    }
}

impl Launcher {
    pub fn new(jail: Jail, policy: impl PolicyProvider, home: PathBuf, temp: PathBuf) -> Self {
        Self {
            owned: Arc::new(Owned {
                jail,
                #[cfg(target_os = "macos")]
                retired: Mutex::new(Vec::new()),
            }),
            policy: Arc::new(policy),
            home,
            temp,
            confined: true,
            nonblocking_input: false,
            channel: None,
        }
    }

    /// Direct calls must not hold an approval lock while waiting for capacity.
    #[must_use]
    pub fn with_nonblocking_input(mut self) -> Self {
        self.nonblocking_input = true;
        self
    }

    /// Give each session worker this socket as descriptor
    /// `SESSION_CHANNEL_FD` and name it in `SESSION_CHANNEL_ENV`.
    #[must_use]
    pub fn with_session_channel(mut self, runtime: std::os::fd::OwnedFd) -> Self {
        self.channel = Some(Arc::new(runtime));
        self
    }

    /// A launcher for a host whose configuration turns the jail off. The child
    /// owns its process group only: it gets the files, the network and the
    /// `PATH` of the user.
    pub fn unconfined(jail: Jail, home: PathBuf, temp: PathBuf) -> Self {
        Self {
            confined: false,
            ..Self::new(jail, |_: &LaunchPurpose| Ok(Profile::default()), home, temp)
        }
    }

    /// Run one package tool inside the jail with one JSON request and reply.
    /// Validate snapshots, artifacts, and approval before supplying the profile.
    pub fn run_package_tool(&self, tool: PackageTool<'_>) -> io::Result<serde_json::Value> {
        if tool.output_limit == 0 {
            return Err(io::Error::new(
                io::ErrorKind::InvalidInput,
                "Set a positive package tool output limit",
            ));
        }
        if tool.deadline <= Instant::now() {
            return Err(package_timeout());
        }
        let mut profile = tool.profile;
        let mut command = tool.package.package_command(tool.operation, tool.paths)?;
        for path in std::iter::once(tool.package.root())
            .chain(tool.package.interpreter_paths())
            .chain(tool.environment.read_only().iter().map(PathBuf::as_path))
        {
            profile.read_only.push(path.to_owned());
            profile
                .deny_write
                .push(Rule::literal(path.to_owned()).map_err(io::Error::other)?);
        }
        tool.environment.apply(&mut command);
        let mut input = serde_json::to_vec(tool.request).map_err(io::Error::other)?;
        input.push(b'\n');
        let mode = if self.confined {
            "confined worker"
        } else {
            "unconfined worker"
        };
        let (mut child, streams) = self.start(command, &profile, false).map_err(stage(mode))?;
        let (bytes, status) = exchange_package(
            &mut child,
            streams,
            &input,
            tool.deadline,
            tool.output_limit,
        )?;
        let reply: serde_json::Value = serde_json::from_slice(&bytes).map_err(io::Error::other)?;
        let refusal = match reply.get("ok").and_then(serde_json::Value::as_bool) {
            Some(true) if status.success() => return Ok(reply),
            Some(true) => "Make the package tool exit with status zero on success.",
            Some(false) => reply
                .get("error")
                .and_then(|error| error.get("message"))
                .and_then(serde_json::Value::as_str)
                .filter(|s| !s.trim().is_empty())
                .unwrap_or("The package tool refused the operation. Check its error reply."),
            None => "Set ok to true or false in the package tool reply.",
        };
        Err(io::Error::other(refusal.to_owned()))
    }

    fn start(
        &self,
        command: Command,
        profile: &Profile,
        terminal: bool,
    ) -> io::Result<(Child, Streams)> {
        if !self.confined {
            return unconfined(&self.owned, command, profile);
        }
        start(
            &self.owned,
            command,
            profile,
            &self.home,
            &self.temp,
            terminal,
        )
    }

    /// Start a confined stdio service. Its protocol pipes are nonblocking;
    /// Drop stops the namespace workload or the private group for Landlock
    /// and unconfined services. A daemon outside that group is not covered.
    pub fn spawn_pipe(&self, command: Command, profile: &Profile) -> io::Result<ProcessPipe> {
        pipe(self.start(command, profile, false)?)
    }

    /// Stop descendants of workers previously stopped with worker-only scope.
    pub fn end_retired(&self) -> io::Result<()> {
        #[cfg(target_os = "macos")]
        return self.owned.end_retired();
        // Linux rejects worker-only stop before it can retire a tree.
        // Active children still belong to their individual process handles.
        #[cfg(target_os = "linux")]
        Ok(())
    }
}

impl Jail {
    /// Start a host-approved stdio service in its own process group. This
    /// owns its lifetime only; it does not restrict filesystem or network access.
    pub fn spawn_owned_pipe(&self, command: &Command) -> io::Result<ProcessPipe> {
        let stop = Stop::new().map_err(stage("create stop pipe"))?;
        let started = self.spawn(command, &LaunchPolicy::default(), false)?;
        pipe(child_streams(
            stop,
            started,
            #[cfg(target_os = "macos")]
            true,
            #[cfg(target_os = "macos")]
            None,
        )?)
    }
}

fn pipe((mut child, streams): (Child, Streams)) -> io::Result<ProcessPipe> {
    let stdin = streams
        .stdin
        .ok_or_else(|| io::Error::other("Missing child input."))?;
    let stdout = streams
        .stdout
        .ok_or_else(|| io::Error::other("Missing child output."))?;
    nonblocking(&stdin)?;
    nonblocking(&stdout)?;
    if let Some(stderr) = streams.stderr {
        child
            .pumps
            .push(pump(stderr, Vec::<File>::new(), Arc::clone(&child.stop))?);
    }
    Ok(ProcessPipe {
        stdin,
        stdout,
        child: Box::new(child),
    })
}

fn start(
    owned: &Arc<Owned>,
    command: Command,
    profile: &Profile,
    home: &std::path::Path,
    temp: &std::path::Path,
    terminal: bool,
) -> io::Result<(Child, Streams)> {
    #[cfg(target_os = "macos")]
    let owner = owner_service().map_err(stage("create Seatbelt owner"))?;
    #[cfg(target_os = "macos")]
    let launch = LaunchPolicy {
        confined: true,
        explicit_env: profile.explicit_env,
        profile: Some(
            seatbelt::compile(profile, &owner, home, temp).map_err(stage("compile profile"))?,
        ),
        ..LaunchPolicy::default()
    };
    #[cfg(target_os = "linux")]
    let mut command = command;
    #[cfg(target_os = "linux")]
    let namespace = super::userns::proxy_available();
    #[cfg(target_os = "linux")]
    let launch = if namespace {
        super::linux::compile(profile, home, temp, &mut command)?
    } else {
        super::linux::landlock::compile(profile, home, temp, &mut command)?
    };
    #[cfg(target_os = "macos")]
    let group = terminal;
    let launch = launch.with_launch(profile)?;
    let (child, streams) = child_streams(
        Stop::new().map_err(stage("create stop pipe"))?,
        owned
            .jail
            .spawn(&command, &launch, terminal)
            .map_err(stage("spawn jailed child"))?,
        #[cfg(target_os = "macos")]
        group,
        #[cfg(target_os = "macos")]
        Some((Arc::clone(owned), owner)),
    )?;
    Ok((child, streams))
}

/// Start a child without confinement. It still gets the profile's launch
/// steps and passed descriptors, such as the session channel.
fn unconfined(
    owned: &Arc<Owned>,
    mut command: Command,
    profile: &Profile,
) -> io::Result<(Child, Streams)> {
    if let Some(path) = std::env::var_os("PATH") {
        command.env("PATH", path);
    }
    let launch = LaunchPolicy::default().with_launch(profile)?;
    child_streams(
        Stop::new().map_err(stage("create stop pipe"))?,
        owned
            .jail
            .spawn(&command, &launch, false)
            .map_err(stage("spawn unconfined child"))?,
        #[cfg(target_os = "macos")]
        true,
        #[cfg(target_os = "macos")]
        None,
    )
}

// Allocate the stop pipe before spawn. Once the PID exists, take ownership
// before any fallible operation so every error kills and reaps the child.
#[cfg_attr(
    target_os = "linux",
    expect(
        clippy::unnecessary_wraps,
        reason = "The shared constructor verifies the private process group on macOS"
    )
)]
fn child_streams(
    stop: Arc<Stop>,
    Started {
        pid,
        #[cfg(target_os = "linux")]
        managed,
        stdin,
        stdout,
        stderr,
    }: Started,
    #[cfg(target_os = "macos")] group: bool,
    #[cfg(target_os = "macos")] owner: Option<(Arc<Owned>, CString)>,
) -> io::Result<(Child, Streams)> {
    let child = Child {
        #[cfg(target_os = "macos")]
        owner,
        pid,
        #[cfg(target_os = "macos")]
        group: false,
        #[cfg(target_os = "linux")]
        managed,
        status: None,
        #[cfg(target_os = "macos")]
        preserve: false,
        stop,
        pumps: Vec::new(),
        control: None,
    };
    #[cfg(target_os = "macos")]
    let mut child = child;
    #[cfg(target_os = "macos")]
    {
        if group {
            // SAFETY: the PID is held by the child until it is reaped.
            let found = unsafe { libc::getpgid(pid) };
            // A child that already ended has no group. Keep it: its owner
            // reads the exit status and the output that names the cause.
            let ended =
                found == -1 && io::Error::last_os_error().raw_os_error() == Some(libc::ESRCH);
            if found != pid && !ended {
                return Err(io::Error::other("The process has no private group."));
            }
        }
        child.group = group;
    }
    Ok((
        child,
        Streams {
            stdin,
            stdout: Some(stdout),
            stderr,
        },
    ))
}

impl Launcher {
    /// Launch only a reviewed program. The caller owns the namespace and
    /// reads the principal status separately from the namespace exit.
    #[cfg(target_os = "linux")]
    pub fn spawn_background(
        &self,
        mut command: Command,
        profile: &Profile,
        input: File,
    ) -> io::Result<(Box<dyn WorkerProcess>, File, [File; 2])> {
        if !self.confined || !profile.program || !super::userns::proxy_available() {
            return Err(invalid("Background programs require Linux namespaces"));
        }
        let mut policy = super::linux::compile(profile, &self.home, &self.temp, &mut command)?
            .with_launch(profile)?;
        let stop = Stop::new()?;
        let (reader, writer) = io::pipe()?;
        let report = File::from(std::os::fd::OwnedFd::from(reader));
        nonblocking(&report)?;
        policy.report_to(writer.as_raw_fd())?;
        let started = self.owned.jail.spawn(&command, &policy, false);
        drop(writer);
        let (mut child, streams) = child_streams(stop, started?)?;
        let stdin = streams
            .stdin
            .ok_or_else(|| invalid("Missing program input"))?;
        let stdout = streams
            .stdout
            .ok_or_else(|| invalid("Missing program output"))?;
        let stderr = streams
            .stderr
            .ok_or_else(|| invalid("Missing program diagnostics"))?;
        nonblocking(&stdout)?;
        nonblocking(&stderr)?;
        child
            .pumps
            .push(pump_input(input, stdin, Arc::clone(&child.stop))?);
        Ok((Box::new(child), report, [stdout, stderr]))
    }

    /// Start a confined command with separate streams and optional approved input.
    pub fn spawn_command(
        &self,
        command: Command,
        profile: &Profile,
        stdio: LaunchStdio,
        input: Option<File>,
    ) -> io::Result<Box<dyn WorkerProcess>> {
        let (
            mut child,
            Streams {
                stdin,
                stdout,
                stderr,
            },
        ) = self.start(command, profile, false)?;
        if let (Some(input), Some(stdin)) = (input, stdin) {
            child
                .pumps
                .push(pump_input(input, stdin, Arc::clone(&child.stop))?);
        }
        if let Some(stdout) = stdout {
            child.pumps.push(pump(
                stdout,
                stdio.stdout.into_iter().collect(),
                Arc::clone(&child.stop),
            )?);
        }
        if let Some(stderr) = stderr {
            child.pumps.push(pump(
                stderr,
                stdio.stderr.into_iter().collect(),
                Arc::clone(&child.stop),
            )?);
        }
        Ok(Box::new(child))
    }
}

fn stage(name: &'static str) -> impl FnOnce(io::Error) -> io::Error {
    move |error| io::Error::new(error.kind(), format!("{name}: {error}"))
}

impl crate::native::Launcher for Launcher {
    fn spawn(
        &self,
        mut command: Command,
        purpose: LaunchPurpose,
        stdio: LaunchStdio,
    ) -> io::Result<Box<dyn WorkerProcess>> {
        let mut profile = self
            .policy
            .profile(&purpose)
            .map_err(stage("build jail policy"))?;
        if let (Some(channel), LaunchPurpose::Session { .. }) = (&self.channel, &purpose) {
            profile.pass_fds.push(vis_policy::PassFd {
                source: channel.as_raw_fd(),
                target: SESSION_CHANNEL_FD,
            });
            command.env(SESSION_CHANNEL_ENV, SESSION_CHANNEL_FD.to_string());
        }
        if purpose.run_dir().is_none() {
            return self.spawn_command(command, &profile, stdio, None);
        }
        let mode = if self.confined {
            "confined worker"
        } else {
            "unconfined worker"
        };
        let (mut child, streams) = self.start(command, &profile, false).map_err(stage(mode))?;
        let write = streams
            .stdin
            .ok_or_else(|| io::Error::other("Missing child input"))?;
        let read = streams
            .stdout
            .ok_or_else(|| io::Error::other("Missing child output"))?;
        if self.nonblocking_input {
            nonblocking(&write)?;
        }
        child.control = Some(ControlPipes::new(write, read));
        if let Some(stderr) = streams.stderr {
            child.pumps.push(
                pump(
                    stderr,
                    stdio.stderr.into_iter().collect(),
                    Arc::clone(&child.stop),
                )
                .map_err(stage("start stderr pump"))?,
            );
        }
        Ok(Box::new(child))
    }
}

/// Host-validated options for a one-shot request. The deadline covers I/O and exit.
pub struct PackageTool<'a> {
    pub package: &'a Package,
    pub operation: PackageOperation,
    pub paths: CommandPaths<'a>,
    pub request: &'a serde_json::Map<String, serde_json::Value>,
    pub profile: Profile,
    pub environment: &'a PackageEnvironment,
    pub deadline: Instant,
    pub output_limit: usize,
}

impl fmt::Debug for PackageTool<'_> {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.debug_struct("PackageTool")
            .field("operation", &self.operation)
            .finish_non_exhaustive()
    }
}

pub struct ProcessPipe {
    pub stdin: File,
    pub stdout: File,
    pub child: Box<dyn WorkerProcess>,
}

impl fmt::Debug for ProcessPipe {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.debug_struct("ProcessPipe").finish_non_exhaustive()
    }
}

struct Streams {
    stdin: Option<File>,
    stdout: Option<File>,
    stderr: Option<File>,
}

fn receive(stream: &mut Option<File>, buf: &mut [u8]) -> io::Result<usize> {
    let Some(file) = stream else { return Ok(0) };
    match file.read(buf) {
        Ok(0) => {
            *stream = None;
            Ok(0)
        }
        Ok(n) => Ok(n),
        Err(error)
            if matches!(
                error.kind(),
                io::ErrorKind::WouldBlock | io::ErrorKind::Interrupted
            ) =>
        {
            Ok(0)
        }
        Err(error) => Err(error),
    }
}

fn package_timeout() -> io::Error {
    io::Error::new(
        io::ErrorKind::TimedOut,
        "The package tool timed out. Check the command or increase the deadline.",
    )
}

/// Sleep until a stream is ready. Without a stream only the end of the tool is left.
fn await_streams(child: &Child, streams: &Streams, time: Duration) -> io::Result<()> {
    let output = [&streams.stdout, &streams.stderr];
    let mut files: Vec<_> = output
        .into_iter()
        .flatten()
        .map(|file| PollFd::new(file, PollFlags::IN))
        .chain(
            streams
                .stdin
                .iter()
                .map(|file| PollFd::new(file, PollFlags::OUT)),
        )
        .collect();
    if files.is_empty() {
        return exit::wait(child.id(), time).map(drop);
    }
    match poll(&mut files, Timespec::try_from(time).ok().as_ref()) {
        Ok(_) | Err(Errno::INTR) => Ok(()),
        Err(error) => Err(error.into()),
    }
}

fn exchange_package(
    child: &mut Child,
    mut streams: Streams,
    mut input: &[u8],
    deadline: Instant,
    output_limit: usize,
) -> io::Result<(Vec<u8>, ExitStatus)> {
    for file in [&streams.stdin, &streams.stdout, &streams.stderr]
        .into_iter()
        .flatten()
    {
        nonblocking(file)?;
    }
    let mut output = Vec::new();
    let mut buffer = [0; 8192];
    loop {
        let remaining = deadline.saturating_duration_since(Instant::now());
        if remaining.is_zero() {
            return Err(package_timeout());
        }
        let written = if let Some(file) = &mut streams.stdin {
            match file.write(input) {
                Ok(n) if n > 0 => {
                    input = &input[n..];
                    n
                }
                Ok(_) => return Err(io::ErrorKind::WriteZero.into()),
                Err(error)
                    if matches!(
                        error.kind(),
                        io::ErrorKind::WouldBlock | io::ErrorKind::Interrupted
                    ) =>
                {
                    0
                }
                Err(error) => return Err(error),
            }
        } else {
            0
        };
        if input.is_empty() {
            streams.stdin = None;
        }
        let stdout = receive(&mut streams.stdout, &mut buffer)?;
        if stdout > output_limit.saturating_sub(output.len()) {
            return Err(io::Error::new(
                io::ErrorKind::InvalidData,
                "The package tool output is too large",
            ));
        }
        output.extend_from_slice(&buffer[..stdout]);
        let stderr = receive(&mut streams.stderr, &mut buffer)?;
        if let Some(status) = child.reap(true)?
            && streams.stdout.is_none()
            && streams.stderr.is_none()
        {
            return Ok((output, status));
        }
        if stdout == 0 && stderr == 0 && written == 0 {
            await_streams(child, &streams, remaining)?;
        }
    }
}

#[cfg(target_os = "macos")]
fn owner_service() -> io::Result<CString> {
    let mut random = [0u8; 16];
    // SAFETY: this buffer is writable, and the length is below getentropy's limit.
    if unsafe { libc::getentropy(random.as_mut_ptr().cast(), random.len()) } != 0 {
        return Err(io::Error::last_os_error());
    }
    let id = u128::from_be_bytes(random);
    CString::new(format!("com.blockether.vis.jail.owner.{id:032x}"))
        .map_err(|_| invalid("Jail owner is not a valid service name"))
}

#[derive(Debug)]
struct Owned {
    jail: Jail,
    #[cfg(target_os = "macos")]
    retired: Mutex<Vec<CString>>,
}
#[cfg(target_os = "macos")]
impl Owned {
    fn end(&self, owner: &CStr) -> io::Result<()> {
        // Stop by kernel label, not by a cached list of PIDs. A descendant can
        // fork between two scans. Scan again after reaping the leader on drop.
        for _ in 0..4 {
            if self.jail.end(owner)? == 0 {
                break;
            }
        }
        Ok(())
    }
    fn end_retired(&self) -> io::Result<()> {
        let mut retired = self.retired.lock().unwrap_or_else(PoisonError::into_inner);
        let mut problem = Ok(());
        retired.retain(|owner| match self.end(owner) {
            Ok(()) => false,
            Err(error) => {
                problem = Err(error);
                true
            }
        });
        problem
    }
}
#[cfg(target_os = "macos")]
impl Drop for Owned {
    fn drop(&mut self) {
        let _ = self.end_retired();
    }
}

#[derive(Debug)]
struct Child {
    #[cfg(target_os = "macos")]
    owner: Option<(Arc<Owned>, CString)>,
    pid: libc::pid_t,
    #[cfg(target_os = "macos")]
    group: bool,
    #[cfg(target_os = "linux")]
    managed: super::abi::Managed,
    status: Option<ExitStatus>,
    #[cfg(target_os = "macos")]
    preserve: bool,
    stop: Arc<Stop>,
    pumps: Vec<JoinHandle<io::Result<()>>>,
    control: Option<ControlPipes>,
}

impl Child {
    fn reap(&mut self, nohang: bool) -> io::Result<Option<ExitStatus>> {
        if self.status.is_some() {
            return Ok(self.status);
        }
        #[cfg(target_os = "linux")]
        {
            self.status = self.managed.wait(nohang)?.map(ExitStatus::from_raw);
            if self.status.is_some() {
                self.stop.set();
            }
            Ok(self.status)
        }
        #[cfg(target_os = "macos")]
        loop {
            let mut status = 0;
            // SAFETY: this is our direct child; this object owns its one wait slot.
            let waited = unsafe {
                libc::waitpid(
                    self.pid,
                    &mut status,
                    if nohang { libc::WNOHANG } else { 0 },
                )
            };
            if waited == self.pid {
                self.status = Some(ExitStatus::from_raw(status));
                self.stop.set();
                return Ok(self.status);
            }
            if waited == 0 {
                return Ok(None);
            }
            let error = io::Error::last_os_error();
            if error.kind() == io::ErrorKind::Interrupted {
                continue;
            }
            if error.raw_os_error() == Some(libc::ECHILD) {
                // Never signal a PID when the OS says the child slot is gone.
                self.status = Some(ExitStatus::from_raw(1 << 8));
                self.stop.set();
            }
            return Err(error);
        }
    }

    #[cfg(target_os = "linux")]
    fn group_or_root_signal(&mut self, signal: i32, tree: bool) -> io::Result<()> {
        if !tree {
            return Err(io::ErrorKind::Unsupported.into());
        }
        self.managed.signal(signal)
    }
    #[cfg(target_os = "macos")]
    fn root_signal(&mut self, signal: i32) -> io::Result<()> {
        if self.reap(true)?.is_some() {
            return Ok(());
        }
        // SAFETY: the PID is held by the unreaped child slot, even after exit.
        if unsafe { libc::kill(self.pid, signal) } == 0 {
            return Ok(());
        }
        let error = io::Error::last_os_error();
        if error.raw_os_error() == Some(libc::ESRCH) {
            Ok(())
        } else {
            Err(error)
        }
    }

    #[cfg(target_os = "macos")]
    fn leader_only(&self) -> bool {
        let mut members: [libc::pid_t; 2] = [0; 2];
        let Ok(bytes) = libc::c_int::try_from(size_of_val(&members)) else {
            return false;
        };
        // SAFETY: the buffer holds two PIDs and bytes is its full size.
        let count =
            unsafe { libc::proc_listpgrppids(self.pid, members.as_mut_ptr().cast(), bytes) };
        count == 1 && members[0] == self.pid
    }

    #[cfg(target_os = "macos")]
    fn group_or_root_signal(&mut self, signal: i32, tree: bool) -> io::Result<()> {
        if self.group && tree && self.status.is_none() {
            // SAFETY: the unreaped child slot holds the private group ID.
            if unsafe { libc::kill(-self.pid, signal) } == 0 {
                return Ok(());
            }
            let error = io::Error::last_os_error();
            // Darwin can return EPERM while the last member is exiting, even
            // before waitpid sees it. Only fall back if the leader is alone.
            #[cfg(target_os = "macos")]
            if error.raw_os_error() == Some(libc::EPERM) && self.leader_only() {
                return self.root_signal(signal);
            }
            if error.raw_os_error() != Some(libc::ESRCH) {
                return Err(error);
            }
        }
        self.root_signal(signal)
    }

    fn finish_pumps(&mut self) -> io::Result<()> {
        let mut result = Ok(());
        for pump in self.pumps.drain(..) {
            let finished = pump
                .join()
                .map_err(|_| io::Error::other("Jail output thread failed"))
                .and_then(|r| r);
            result = result.and(finished);
        }
        result
    }
}

impl WorkerProcess for Child {
    fn reaped(&self) -> bool {
        self.status.is_some()
    }
    fn id(&self) -> u32 {
        self.pid as u32
    }

    fn take_control(&mut self) -> Option<ControlPipes> {
        self.control.take()
    }

    fn try_wait(&mut self) -> io::Result<Option<ExitStatus>> {
        let status = self.reap(true)?;
        if status.is_none() || !self.pumps.iter().all(JoinHandle::is_finished) {
            return Ok(None);
        }
        self.finish_pumps()?;
        Ok(status)
    }

    fn capture_descendants(&mut self, scope: StopScope) -> io::Result<()> {
        #[cfg(target_os = "macos")]
        {
            self.preserve = scope == StopScope::Worker;
        }
        #[cfg(target_os = "linux")]
        if scope == StopScope::Worker {
            return Err(io::Error::new(
                io::ErrorKind::Unsupported,
                "Linux supports only backend-wide stop, not worker-only stop",
            ));
        }
        Ok(())
    }

    fn signal(&mut self, scope: StopScope, force: bool) -> io::Result<()> {
        self.capture_descendants(scope)?;
        let signal = if force { libc::SIGKILL } else { libc::SIGTERM };
        let root = self
            .group_or_root_signal(signal, scope == StopScope::Tree)
            .map_err(|error| {
                io::Error::new(
                    error.kind(),
                    format!(
                        "stop worker pid={} signal={signal} scope={scope:?}: {error}",
                        self.pid
                    ),
                )
            });
        #[cfg(target_os = "macos")]
        if scope == StopScope::Tree
            && force
            && let Some((owned, owner)) = &self.owner
        {
            return root.and(owned.end(owner));
        }
        root
    }

    fn wait(&mut self) -> io::Result<ExitStatus> {
        let status = self
            .reap(false)?
            .ok_or_else(|| io::Error::other("The jailed process has no exit status"))?;
        self.finish_pumps()?;
        Ok(status)
    }
}

impl Drop for Child {
    fn drop(&mut self) {
        #[cfg(target_os = "macos")]
        {
            let _ = self.group_or_root_signal(libc::SIGKILL, !self.preserve);
            let _ = self.wait();
        }
        #[cfg(target_os = "linux")]
        self.managed.retire();
        self.stop.set();
        #[cfg(target_os = "macos")]
        let _ = self.finish_pumps();
        // Explicit wait joins the pumps. Drop must not wait on a blocked sink.
        #[cfg(target_os = "linux")]
        self.pumps.clear();
        #[cfg(target_os = "macos")]
        if let Some((owned, owner)) = &self.owner
            && (self.preserve || owned.end(owner).is_err())
        {
            owned
                .retired
                .lock()
                .unwrap_or_else(PoisonError::into_inner)
                .push(owner.clone());
        }
    }
}

/// Start a confined terminal. The PTY output is copied to the host-owned log.
/// The owned child can stop descendants, even after they leave its group.
pub fn spawn_terminal(
    jail: &Jail,
    command: Command,
    policy: &Profile,
    home: &std::path::Path,
    temp: &std::path::Path,
    output: File,
    interactive: bool,
) -> io::Result<(Box<dyn WorkerProcess>, Option<File>)> {
    let owned = Arc::new(Owned {
        jail: jail.clone(),
        #[cfg(target_os = "macos")]
        retired: Mutex::new(Vec::new()),
    });
    let (mut child, streams) = start(&owned, command, policy, home, temp, true)?;
    let stdout = streams
        .stdout
        .ok_or_else(|| io::Error::other("The jailed terminal has no output"))?;
    let input = if interactive {
        Some(streams.stdin.map_or_else(|| stdout.try_clone(), Ok)?)
    } else {
        None
    };
    if let Some(input) = &input {
        nonblocking(input)?;
    }
    if let Some(stderr) = streams.stderr {
        child.pumps.push(pump(
            stderr,
            vec![output.try_clone()?],
            Arc::clone(&child.stop),
        )?);
    }
    child
        .pumps
        .push(pump(stdout, vec![output], Arc::clone(&child.stop))?);
    Ok((Box::new(child), input))
}

/// Start a confined command without a terminal. Each stream is copied to
/// every file of its list; the returned pipe is its stdin. Dropping it ends
/// the input.
pub fn spawn_piped(
    jail: &Jail,
    command: Command,
    policy: &Profile,
    home: &std::path::Path,
    temp: &std::path::Path,
    stdout: Vec<File>,
    stderr: Vec<File>,
) -> io::Result<(Box<dyn WorkerProcess>, Option<File>)> {
    let (out_sinks, err_sinks) = (stdout, stderr);
    let owned = Arc::new(Owned {
        jail: jail.clone(),
        #[cfg(target_os = "macos")]
        retired: Mutex::new(Vec::new()),
    });
    let (mut child, streams) = start(&owned, command, policy, home, temp, false)?;
    if let Some(input) = &streams.stdin {
        nonblocking(input)?;
    }
    if let Some(stderr) = streams.stderr {
        child
            .pumps
            .push(pump(stderr, err_sinks, Arc::clone(&child.stop))?);
    }
    if let Some(stdout) = streams.stdout {
        child
            .pumps
            .push(pump(stdout, out_sinks, Arc::clone(&child.stop))?);
    }
    Ok((Box::new(child), streams.stdin))
}

fn nonblocking(file: &File) -> io::Result<()> {
    // SAFETY: file owns the descriptor for this call.
    if unsafe { libc::fcntl(file.as_raw_fd(), libc::F_SETFL, libc::O_NONBLOCK) } < 0 {
        return Err(io::Error::last_os_error());
    }
    Ok(())
}

fn pump(
    mut source: File,
    mut sinks: Vec<impl Write + Send + 'static>,
    stop: Arc<Stop>,
) -> io::Result<JoinHandle<io::Result<()>>> {
    nonblocking(&source).map_err(stage("set output pipe nonblocking"))?;
    let fd = source.as_raw_fd();
    thread::Builder::new()
        .name("vis-jail-output".into())
        .spawn(move || {
            let mut buffer = [0; 8192];
            let mut final_reads = 0;
            loop {
                if stop.is_set() {
                    final_reads += 1;
                    if final_reads > 16 {
                        return Ok(());
                    }
                }
                match source.read(&mut buffer) {
                    Ok(0) => return Ok(()),
                    Ok(count) => {
                        for sink in &mut sinks {
                            sink.write_all(&buffer[..count])?;
                        }
                    }
                    Err(error) if error.kind() == io::ErrorKind::WouldBlock => {
                        if stop.is_set() {
                            return Ok(());
                        }
                        wait_io(fd, libc::POLLIN, &stop);
                    }
                    Err(error) if error.raw_os_error() == Some(libc::EIO) => return Ok(()),
                    Err(error) if error.kind() == io::ErrorKind::Interrupted => {}
                    Err(error) => return Err(error),
                }
            }
        })
}

/// The end of a child's output. Setting it wakes each pump at once, so a pump
/// can sleep in `poll` until data, end of file or this mark.
#[derive(Debug)]
struct Stop {
    flag: AtomicBool,
    read: File,
    write: File,
}

impl Stop {
    fn new() -> io::Result<Arc<Self>> {
        let mut fds = [0; 2];
        // SAFETY: fds is writable for two descriptors.
        if unsafe { libc::pipe(fds.as_mut_ptr()) } < 0 {
            return Err(io::Error::last_os_error());
        }
        // SAFETY: the pipe just returned this descriptor, and nothing else owns it.
        let read = unsafe { <File as std::os::fd::FromRawFd>::from_raw_fd(fds[0]) };
        // SAFETY: the pipe just returned this descriptor, and nothing else owns it.
        let write = unsafe { <File as std::os::fd::FromRawFd>::from_raw_fd(fds[1]) };
        for file in [&read, &write] {
            // SAFETY: file owns the descriptor for this call.
            if unsafe { libc::fcntl(file.as_raw_fd(), libc::F_SETFD, libc::FD_CLOEXEC) } < 0 {
                return Err(io::Error::last_os_error());
            }
        }
        nonblocking(&write)?;
        Ok(Arc::new(Self {
            flag: AtomicBool::new(false),
            read,
            write,
        }))
    }

    fn set(&self) {
        if !self.flag.swap(true, Ordering::AcqRel) {
            // Nobody reads the byte, so the pipe stays readable for every pump.
            let _ = (&self.write).write(&[1]);
        }
    }

    fn is_set(&self) -> bool {
        self.flag.load(Ordering::Acquire)
    }
}

/// Wait until `fd` is ready or `stop` is set. True when `fd` is ready.
fn wait_io(fd: libc::c_int, events: libc::c_short, stop: &Stop) -> bool {
    let mut entries = [
        libc::pollfd {
            fd,
            events,
            revents: 0,
        },
        libc::pollfd {
            fd: stop.read.as_raw_fd(),
            events: libc::POLLIN,
            revents: 0,
        },
    ];
    // SAFETY: the caller holds both descriptors and entries is writable for this call.
    let ready = unsafe { libc::poll(entries.as_mut_ptr(), 2, -1) };
    ready > 0 && entries[0].revents != 0
}

fn pump_input(
    mut source: File,
    mut sink: File,
    stop: Arc<Stop>,
) -> io::Result<JoinHandle<io::Result<()>>> {
    nonblocking(&sink)?;
    thread::Builder::new()
        .name("vis-jail-input".into())
        .spawn(move || {
            let mut buffer = [0; 4096];
            while !stop.is_set() {
                if !wait_io(source.as_raw_fd(), libc::POLLIN, &stop) {
                    continue;
                }
                let count = match source.read(&mut buffer) {
                    Ok(0) => break,
                    Ok(n) => n,
                    Err(error)
                        if matches!(
                            error.kind(),
                            io::ErrorKind::Interrupted | io::ErrorKind::WouldBlock
                        ) =>
                    {
                        continue;
                    }
                    Err(error) => return Err(error),
                };
                let mut input = &buffer[..count];
                while !input.is_empty() && !stop.is_set() {
                    match sink.write(input) {
                        Ok(0) => return Err(io::ErrorKind::WriteZero.into()),
                        Ok(wrote) => input = &input[wrote..],
                        Err(error) if error.kind() == io::ErrorKind::WouldBlock => {
                            wait_io(sink.as_raw_fd(), libc::POLLOUT, &stop);
                        }
                        Err(error) if error.kind() == io::ErrorKind::Interrupted => (),
                        Err(error) if error.kind() == io::ErrorKind::BrokenPipe => return Ok(()),
                        Err(error) => return Err(error),
                    }
                }
            }
            Ok(())
        })
}

#[cfg(test)]
mod stop_tests {
    use super::*;
    use std::time::{Duration, Instant};

    #[test]
    fn worker_stderr_drains_past_the_cap_and_stops_with_an_open_writer() {
        let dir = tempfile::tempdir().unwrap();
        let log = LaunchStdio::worker_logs(dir.path()).stderr.unwrap();
        let (reader, mut writer) = io::pipe().unwrap();
        let source = File::from(std::os::fd::OwnedFd::from(reader));
        let stop = Stop::new().unwrap();
        let drain = pump(source, vec![log], Arc::clone(&stop)).unwrap();
        writer.write_all(&vec![b'x'; 1024 * 1024]).unwrap();
        stop.set();
        drain.join().unwrap().unwrap();
        drop(writer);
        assert_eq!(
            std::fs::read(dir.path().join("worker.log")).unwrap(),
            vec![b'x'; 64 * 1024]
        );
    }

    #[test]
    fn an_idle_pump_sleeps_until_data_or_stop() {
        let (mut read, mut write) = {
            let mut fds = [0; 2];
            // SAFETY: fds is writable for two descriptors.
            assert_eq!(unsafe { libc::pipe(fds.as_mut_ptr()) }, 0);
            use std::os::fd::FromRawFd;
            // SAFETY: the pipe just returned this descriptor.
            let read = unsafe { File::from_raw_fd(fds[0]) };
            // SAFETY: the pipe just returned this descriptor.
            (read, unsafe { File::from_raw_fd(fds[1]) })
        };
        let stop = Stop::new().unwrap();
        // Data wakes the pump.
        write.write_all(b"x").unwrap();
        assert!(wait_io(read.as_raw_fd(), libc::POLLIN, &stop));
        let mut byte = [0];
        read.read_exact(&mut byte).unwrap();
        // With no data, the pump sleeps until stop, not for a short tick.
        let setter = Arc::clone(&stop);
        let started = Instant::now();
        let thread = thread::spawn(move || {
            thread::sleep(Duration::from_millis(200));
            setter.set();
        });
        assert!(!wait_io(read.as_raw_fd(), libc::POLLIN, &stop));
        assert!(started.elapsed() >= Duration::from_millis(150));
        thread.join().unwrap();
        // A set stop stays ready for every later wait.
        assert!(!wait_io(read.as_raw_fd(), libc::POLLIN, &stop));
        assert!(stop.is_set());
    }
}

#[cfg(test)]
mod channel_tests {
    use super::*;
    use crate::native::Launcher as _;
    use std::os::unix::net::UnixDatagram;
    use vis_policy::WorkerPaths;

    #[test]
    fn a_session_worker_inherits_the_descriptor_channel_and_its_number() {
        let Some(resources) = std::env::var_os("VIS_JAIL_TEST_RESOURCES") else {
            eprintln!("Skip: set VIS_JAIL_TEST_RESOURCES.");
            return;
        };
        let private = tempfile::tempdir_in("/tmp").unwrap();
        let root = private.path().canonicalize().unwrap();
        let jail = super::super::Jail::load(std::path::Path::new(&resources), &root).unwrap();
        let (gateway, runtime) = UnixDatagram::pair().unwrap();
        let launcher = Launcher::new(
            jail,
            |purpose: &LaunchPurpose| {
                let run = purpose.run_dir().unwrap().to_owned();
                let paths = WorkerPaths {
                    run_directory: run,
                    boot_read_paths: vec![],
                };
                Profile::default()
                    .for_worker(&paths, &paths, None)
                    .map_err(io::Error::other)
            },
            root.clone(),
            root.clone(),
        )
        .with_session_channel(runtime.into());
        let mut command = Command::new("/bin/sh");
        command
            .current_dir(&root)
            .args(["-c", r#"printf '%s' "$VIS_FD_CHANNEL" >&"$VIS_FD_CHANNEL""#]);
        let mut child = launcher
            .spawn(
                command,
                LaunchPurpose::Session {
                    run_dir: root.clone(),
                },
                LaunchStdio::default(),
            )
            .unwrap();
        assert!(child.wait().unwrap().success());
        gateway
            .set_read_timeout(Some(Duration::from_secs(5)))
            .unwrap();
        let mut got = [0_u8; 8];
        let size = gateway.recv(&mut got).unwrap();
        assert_eq!(&got[..size], SESSION_CHANNEL_FD.to_string().as_bytes());
    }

    #[test]
    fn an_unconfined_session_worker_inherits_the_descriptor_channel() {
        let Some(resources) = std::env::var_os("VIS_JAIL_TEST_RESOURCES") else {
            eprintln!("Skip: set VIS_JAIL_TEST_RESOURCES.");
            return;
        };
        let private = tempfile::tempdir_in("/tmp").unwrap();
        let root = private.path().canonicalize().unwrap();
        let jail = super::super::Jail::load(std::path::Path::new(&resources), &root).unwrap();
        let (gateway, runtime) = UnixDatagram::pair().unwrap();
        let launcher = Launcher::unconfined(jail, root.clone(), root.clone())
            .with_session_channel(runtime.into());
        let mut command = Command::new("/bin/sh");
        command
            .current_dir(&root)
            .args(["-c", r#"printf '%s' "$VIS_FD_CHANNEL" >&"$VIS_FD_CHANNEL""#]);
        let mut child = launcher
            .spawn(
                command,
                LaunchPurpose::Session {
                    run_dir: root.clone(),
                },
                LaunchStdio::default(),
            )
            .unwrap();
        assert!(child.wait().unwrap().success());
        gateway
            .set_read_timeout(Some(Duration::from_secs(5)))
            .unwrap();
        let mut got = [0_u8; 8];
        let size = gateway.recv(&mut got).unwrap();
        assert_eq!(&got[..size], SESSION_CHANNEL_FD.to_string().as_bytes());
    }
}
