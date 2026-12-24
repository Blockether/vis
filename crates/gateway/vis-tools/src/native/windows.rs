//! Run the package worker and the model shell in the Windows copy-in LPAC jail.
//! The jail has no path policy: the host grants each approved root before spawn.

use crate::native::{FileAuthority, Scope, shell};
use crate::{
    Access, Caller, Error, Policy as _, ShellDoor, ShellRequest,
    native::{OwnedShell, ShellChild},
};
use serde::Deserialize;
use std::{
    ffi::{OsStr, OsString},
    fmt,
    io::{self, Read, Write},
    path::{Path, PathBuf},
    process::{Command, ExitStatus},
    sync::Arc,
    thread,
    time::{Duration, Instant},
};
use vis_contract::shell::{LaunchOp, Rlimit};
use vis_guest::jail::{Sealed, WindowsJail, WindowsProcess, WindowsStdio, files::Authority};
use vis_guest::native::ControlPipes;
use vis_guest::native::{
    CommandPaths, LaunchPurpose, LaunchStdio, Package, PackageEnvironment, PackageOperation,
    StopScope, WorkerProcess, windows_python_jail_error,
};
use vis_policy::{Egress, Profile};

/// The process drops before its jail. The jail context owns the native job.
struct Jailed {
    process: WindowsProcess,
    _jail: WindowsJail<Sealed>,
}

impl fmt::Debug for Jailed {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.debug_struct("Jailed").finish_non_exhaustive()
    }
}

impl WorkerProcess for Jailed {
    fn take_control(&mut self) -> Option<ControlPipes> {
        Some(ControlPipes::new(
            self.process.stdin.take()?,
            self.process.stdout.take()?,
        ))
    }

    fn id(&self) -> u32 {
        self.process.id()
    }
    fn try_wait(&mut self) -> io::Result<Option<ExitStatus>> {
        self.process.try_wait()
    }
    fn capture_descendants(&mut self, scope: StopScope) -> io::Result<()> {
        self.process.capture_descendants(scope)
    }
    fn signal(&mut self, scope: StopScope, force: bool) -> io::Result<()> {
        self.process.signal(scope, force)
    }
    fn wait(&mut self) -> io::Result<ExitStatus> {
        self.process.wait()
    }
}

impl OwnedShell for Jailed {
    fn id(&self) -> u32 {
        self.process.id()
    }
    fn signal_tree(&mut self, force: bool) -> io::Result<()> {
        self.process.signal(StopScope::Tree, force)
    }
    fn try_wait(&mut self) -> io::Result<Option<ExitStatus>> {
        self.process.try_wait()
    }
    fn wait(&mut self) -> io::Result<ExitStatus> {
        self.process.wait()
    }
}

/// Remove the verbatim prefix of a disk path. The provider and the policy use
/// plain drive paths.
fn plain(path: &Path) -> PathBuf {
    let text = path.to_string_lossy();
    match text.strip_prefix(r"\\?\") {
        Some(rest) if rest.as_bytes().get(1) == Some(&b':') => PathBuf::from(rest),
        _ => path.to_owned(),
    }
}

/// An LPAC process cannot ask LSA for its account. The host gives the names.
/// The account of the host process from its token. A remote shell can set
/// `USERDOMAIN` to the workgroup, so the token is the source.
fn account() -> Option<&'static (OsString, OsString)> {
    use std::{os::windows::ffi::OsStringExt, ptr, sync::OnceLock};
    use windows_sys::Win32::{
        Foundation::{CloseHandle, HANDLE},
        Security::{
            GetTokenInformation, LookupAccountSidW, SID_NAME_USE, TOKEN_QUERY, TOKEN_USER,
            TokenUser,
        },
        System::Threading::{GetCurrentProcess, OpenProcessToken},
    };
    static ACCOUNT: OnceLock<Option<(OsString, OsString)>> = OnceLock::new();
    ACCOUNT
        .get_or_init(|| {
            let mut token: HANDLE = ptr::null_mut();
            let mut buffer = [0u64; 64];
            let mut used = 0;
            // SAFETY: Each pointer refers to a live local of the given size. The
            // SID stays in `buffer` while it is read.
            unsafe {
                if OpenProcessToken(GetCurrentProcess(), TOKEN_QUERY, &mut token) == 0 {
                    return None;
                }
                let read = GetTokenInformation(
                    token,
                    TokenUser,
                    buffer.as_mut_ptr().cast(),
                    std::mem::size_of_val(&buffer) as u32,
                    &mut used,
                );
                CloseHandle(token);
                if read == 0 {
                    return None;
                }
                let sid = (*buffer.as_ptr().cast::<TOKEN_USER>()).User.Sid;
                let (mut name, mut domain) = ([0u16; 256], [0u16; 256]);
                let (mut name_len, mut domain_len) = (256u32, 256u32);
                let mut kind: SID_NAME_USE = 0;
                if LookupAccountSidW(
                    ptr::null(),
                    sid,
                    name.as_mut_ptr(),
                    &mut name_len,
                    domain.as_mut_ptr(),
                    &mut domain_len,
                    &mut kind,
                ) == 0
                {
                    return None;
                }
                Some((
                    OsString::from_wide(name.get(..name_len as usize)?),
                    OsString::from_wide(domain.get(..domain_len as usize)?),
                ))
            }
        })
        .as_ref()
}

/// The account names for a jailed process. LPAC cannot ask LSA for them.
fn identity() -> Vec<(&'static str, OsString)> {
    let mut names = Vec::new();
    match account() {
        Some((user, domain)) => {
            names.push(("USERNAME", user.clone()));
            names.push(("USERDOMAIN", domain.clone()));
        }
        None => names.extend(
            ["USERNAME", "USERDOMAIN"]
                .into_iter()
                .filter_map(|name| Some((name, std::env::var_os(name)?))),
        ),
    }
    names.extend(std::env::var_os("COMPUTERNAME").map(|value| ("COMPUTERNAME", value)));
    names
}

/// Remove the verbatim prefix from each path value of a command, and add the
/// account names that the command does not set.
fn plain_command(command: &Command) -> Command {
    let swap = |value: &OsStr| -> OsString { plain(Path::new(value)).into_os_string() };
    let mut out = Command::new(swap(command.get_program()));
    out.args(command.get_args().map(swap));
    for (name, value) in identity() {
        let set = command
            .get_envs()
            .any(|(key, _)| key.eq_ignore_ascii_case(name));
        if !set {
            out.env(name, value);
        }
    }
    for (key, value) in command.get_envs() {
        match value {
            Some(value) => out.env(key, swap(value)),
            None => out.env_remove(key),
        };
    }
    if let Some(cwd) = command.get_current_dir() {
        out.current_dir(plain(cwd));
    }
    out
}

/// Copy a command with another program.
fn with_program(command: &Command, program: &Path) -> Command {
    let mut out = Command::new(program);
    out.args(command.get_args());
    for (key, value) in command.get_envs() {
        match value {
            Some(value) => out.env(key, value),
            None => out.env_remove(key),
        };
    }
    if let Some(cwd) = command.get_current_dir() {
        out.current_dir(cwd);
    }
    out
}

// The LPAC provider grants directory ACLs. The executable inherits the
// read/execute grant from its directory if it is outside both Python prefixes.
fn runtime_read_roots<'a>(
    paths: impl IntoIterator<Item = &'a Path>,
) -> impl Iterator<Item = PathBuf> {
    paths
        .into_iter()
        .filter_map(|path| {
            if path.is_file() {
                path.parent()
            } else {
                Some(path)
            }
        })
        .map(plain)
}

/// Grant read-only access to the interpreter before sealing a CLI jail.
pub fn grant_runtime_read_paths<'a>(
    jail: &mut WindowsJail,
    paths: impl IntoIterator<Item = &'a Path>,
) -> io::Result<()> {
    let mut roots: Vec<_> = runtime_read_roots(paths).collect();
    roots.sort_by_key(|path| path.components().count());
    let mut granted: Vec<PathBuf> = Vec::new();
    for root in roots {
        if !granted.iter().any(|done| root.starts_with(done)) {
            jail.grant_read_root(&root)?;
            granted.push(root);
        }
    }
    Ok(())
}

/// Grant each root once. A root under a granted root needs no grant, and the
/// provider refuses a nested grant. Write grants come first.
fn open(resources: &Path, write: &[PathBuf], read: &[PathBuf]) -> io::Result<WindowsJail> {
    let mut jail = WindowsJail::load(resources, &std::env::temp_dir())?;
    let mut roots: Vec<(PathBuf, bool)> = write
        .iter()
        .map(|path| (plain(path), true))
        .chain(read.iter().map(|path| (plain(path), false)))
        .filter(|(path, _)| path.is_dir())
        .collect();
    roots.sort_by_key(|(path, write)| (path.components().count(), !*write));
    let mut granted: Vec<PathBuf> = Vec::new();
    for (root, write) in roots {
        if granted.iter().any(|done| root.starts_with(done)) {
            continue;
        }
        if write {
            jail.grant_project_root(&root)?;
        } else {
            jail.grant_read_root(&root)?;
        }
        granted.push(root);
    }
    Ok(jail)
}

fn profile(scope: &Scope, live: &dyn Authority, egress: Egress) -> Option<Profile> {
    live.policy().profile(
        std::slice::from_ref(&scope.root),
        scope.scratch.as_deref(),
        egress,
    )
}

/// Seal a jail. A proxy profile reaches the gateway proxy through the
/// provider's relay; every other network stays closed.
fn seal(jail: WindowsJail, egress: &Egress) -> io::Result<WindowsJail<Sealed>> {
    let mut jail = jail.seal()?;
    if let Egress::Proxy { port, .. } = egress {
        jail.route_proxy(*port);
    }
    Ok(jail)
}

/// The Windows jail reaches the network only through the gateway proxy.
/// Direct network access is refused.
fn offline(profile: &Profile) -> io::Result<()> {
    if profile.egress == Egress::Open {
        return Err(io::Error::new(
            io::ErrorKind::Unsupported,
            "The Windows jail has no network access. Direct network access for a jailed process is not available on Windows.",
        ));
    }
    Ok(())
}

/// The prebuilt jail provider. Each spawn opens a new jail context.
#[derive(Clone, Debug)]
pub struct Jail {
    resources: PathBuf,
}

impl Jail {
    /// Find the provider below `resources`. The parent is not used on Windows.
    pub fn load(resources: &Path, _parent: &Path) -> io::Result<Self> {
        let dll = resources
            .join("vis-jail")
            .join("prebuilds")
            .join(if cfg!(target_arch = "aarch64") {
                "windows-arm64"
            } else {
                "windows-x64"
            })
            .join("visjail.dll");
        if !dll.is_file() {
            return Err(io::Error::new(
                io::ErrorKind::NotFound,
                "The Windows jail provider is not installed.",
            ));
        }
        Ok(Self {
            resources: resources.to_owned(),
        })
    }
}

/// A started process and the input stream of its pseudo console.
pub type TerminalChild = (Box<dyn WorkerProcess>, Option<Box<dyn Write + Send>>);

/// Start one command in a new jail context with the roots of the profile.
/// A terminal command gets a pseudo console and an input stream.
pub fn spawn_terminal(
    jail: &Jail,
    command: Command,
    profile: &Profile,
    output: super::Output,
    tty: bool,
) -> io::Result<TerminalChild> {
    offline(profile)?;
    let mut context = seal(
        open(&jail.resources, &profile.read_write, &profile.read_only)?,
        &profile.egress,
    )?;
    let mut process = context.spawn(&plain_command(&command), stdio(tty))?;
    // Without a terminal, the caller drops the input after any stdin bytes.
    let input = process
        .stdin
        .take()
        .map(|stream| Box::new(stream) as Box<dyn Write + Send>);
    // The copies of a jailed worker end with its pipes, after the child.
    drop(copy_output(&mut process, output, tty)?);
    Ok((
        Box::new(Jailed {
            process,
            _jail: context,
        }),
        input,
    ))
}

/// The provider starts a program only from the staged app, System32 or Program Files. Stage a program below the package; it reads the rest in place.
/// The program's own folder comes first on PATH, so the loader takes its
/// libraries from there and a runtime finds its home next to them.
fn staged(
    jail: &mut WindowsJail,
    command: &Command,
    package: Option<&Path>,
) -> io::Result<Command> {
    let command = plain_command(command);
    let program = PathBuf::from(command.get_program());
    let (Some(package), Some(folder), Some(name)) = (
        package,
        program.parent(),
        program.file_name().and_then(OsStr::to_str),
    ) else {
        return Ok(command);
    };
    if !program.starts_with(plain(package)) {
        return Ok(command);
    }
    let staged = jail.stage(&program, &format!("runtime/{name}"))?;
    let mut out = with_program(&command, &staged);
    let path = command
        .get_envs()
        .find(|(key, _)| key.eq_ignore_ascii_case("PATH"))
        .and_then(|(_, value)| value);
    let mut search = folder.as_os_str().to_owned();
    if let Some(path) = path.filter(|path| !path.is_empty()) {
        search.push(";");
        search.push(path);
    }
    out.env("PATH", search);
    Ok(out)
}

/// One package tool operation. The tool reads one JSON request line and writes one JSON reply.
#[expect(
    missing_debug_implementations,
    reason = "trait object fields have no Debug"
)]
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

/// The keys of a package tool reply that say how the operation ended.
#[derive(Default, Deserialize)]
struct PackageReply {
    ok: Option<bool>,
    #[serde(default)]
    error: serde_json::Value,
}

#[derive(Default, Deserialize)]
struct PackageError {
    message: String,
}

/// Run one package tool operation in a new jail context with no network.
pub fn run_package_tool(jail: &Jail, tool: PackageTool<'_>) -> io::Result<serde_json::Value> {
    if tool.output_limit == 0 {
        return Err(io::Error::new(
            io::ErrorKind::InvalidInput,
            "Set a positive package tool output limit",
        ));
    }
    let timeout = || io::Error::new(io::ErrorKind::TimedOut, "The package tool timed out");
    if tool.deadline <= Instant::now() {
        return Err(timeout());
    }
    offline(&tool.profile)?;
    let mut command = tool.package.package_command(tool.operation, tool.paths)?;
    tool.environment.apply(&mut command);
    let mut read = tool.profile.read_only.clone();
    read.push(tool.package.root().to_owned());
    read.extend(runtime_read_roots(tool.package.interpreter_paths()));
    read.extend(tool.environment.read_only().iter().cloned());
    let interpreter = tool.package.python().map(|info| info.executable.as_path());
    let refusal = |error| windows_python_jail_error(interpreter, error);
    let mut context = open(&jail.resources, &tool.profile.read_write, &read).map_err(refusal)?;
    let mut command = staged(&mut context, &command, Some(tool.package.root()))?;
    let mut context = seal(context, &tool.profile.egress)?;
    // The provider starts a process only in its private folders or a write
    // grant. The package root is read only, so the tool runs in the work folder.
    command.current_dir("");
    let mut input = serde_json::to_vec(tool.request).map_err(io::Error::other)?;
    input.push(b'\n');
    let mut process = context
        .spawn(&command, WindowsStdio::Pipes)
        .map_err(refusal)?;
    let (Some(mut stdin), Some(stdout)) = (process.stdin.take(), process.stdout.take()) else {
        return Err(io::Error::other("The package tool has no pipes."));
    };
    if let Some(mut stderr) = process.stderr.take() {
        thread::Builder::new()
            .name("vis-package-stderr".into())
            .spawn(move || {
                let _ = io::copy(&mut stderr, &mut io::sink());
            })?;
    }
    thread::Builder::new()
        .name("vis-package-stdin".into())
        .spawn(move || {
            let _ = stdin.write_all(&input);
        })?;
    let limit = tool.output_limit;
    let reader = thread::Builder::new()
        .name("vis-package-stdout".into())
        .spawn(move || -> io::Result<Vec<u8>> {
            let mut bytes = Vec::new();
            stdout.take(limit as u64 + 1).read_to_end(&mut bytes)?;
            Ok(bytes)
        })?;
    let status = loop {
        if let Some(status) = process.try_wait()? {
            break status;
        }
        if Instant::now() >= tool.deadline {
            let _ = process.signal(StopScope::Tree, true);
            let _ = process.wait();
            return Err(timeout());
        }
        thread::sleep(Duration::from_millis(10));
    };
    let bytes = reader
        .join()
        .map_err(|_| io::Error::other("The package tool reader failed."))??;
    drop(context);
    if bytes.len() > limit {
        return Err(io::Error::new(
            io::ErrorKind::InvalidData,
            "The package tool output is too large",
        ));
    }
    let reply: serde_json::Value = serde_json::from_slice(&bytes).map_err(io::Error::other)?;
    let outcome = PackageReply::deserialize(&reply).unwrap_or_default();
    let error;
    let refusal = match outcome.ok {
        Some(true) if status.success() => return Ok(reply),
        Some(true) => "Make the package tool exit with status zero on success.",
        Some(false) => {
            error = PackageError::deserialize(&outcome.error).unwrap_or_default();
            Some(error.message.as_str())
                .filter(|s| !s.trim().is_empty())
                .unwrap_or("The package tool refused the operation. Check its error reply.")
        }
        None => "Set ok to true or false in the package tool reply.",
    };
    Err(io::Error::other(refusal.to_owned()))
}

/// A jailed process with separate pipes. The host discards its error stream.
#[expect(
    missing_debug_implementations,
    reason = "trait object fields have no Debug"
)]
pub struct JailedPipe {
    pub stdin: Box<dyn Write + Send>,
    pub stdout: Box<dyn Read + Send>,
    pub child: Box<dyn WorkerProcess>,
}

/// The provider starts System32 and Program Files programs in place.
fn installed(program: &Path) -> bool {
    ["SystemRoot", "ProgramFiles", "ProgramFiles(x86)"]
        .iter()
        .filter_map(std::env::var_os)
        .any(|root| program.starts_with(plain(Path::new(&root))))
}

/// Start one stdio server in a new jail context with no network. A program
/// outside System32 and Program Files is staged into the jail.
pub fn spawn_pipe(jail: &Jail, command: Command, profile: &Profile) -> io::Result<JailedPipe> {
    offline(profile)?;
    let program = plain(Path::new(command.get_program()));
    let folder = program.parent().filter(|_| !installed(&program));
    // A staged program loads its libraries from its own folder on PATH.
    let mut read = profile.read_only.clone();
    read.extend(folder.map(Path::to_path_buf));
    let mut context = open(&jail.resources, &profile.read_write, &read)?;
    let command = match folder {
        Some(folder) => staged(&mut context, &command, Some(folder))?,
        None => plain_command(&command),
    };
    let mut context = seal(context, &profile.egress)?;
    let mut process = context.spawn(&command, WindowsStdio::Pipes)?;
    let (Some(stdin), Some(stdout)) = (process.stdin.take(), process.stdout.take()) else {
        return Err(io::Error::other("The jailed process has no pipes."));
    };
    if let Some(mut stderr) = process.stderr.take() {
        thread::Builder::new()
            .name("vis-pipe-stderr".into())
            .spawn(move || {
                // The server log goes to the gateway log.
                let _ = io::copy(&mut stderr, &mut io::stderr());
            })?;
    }
    Ok(JailedPipe {
        stdin: Box::new(stdin),
        stdout: Box::new(stdout),
        child: Box::new(Jailed {
            process,
            _jail: context,
        }),
    })
}

/// A pseudo console for a terminal, else one pipe for each stream.
fn stdio(tty: bool) -> WindowsStdio {
    if tty {
        WindowsStdio::Terminal {
            rows: 40,
            columns: 120,
        }
    } else {
        WindowsStdio::Pipes
    }
}

/// Copy a terminal into the log, or each pipe into the log and its own file.
fn copy_output(
    process: &mut WindowsProcess,
    output: super::Output,
    tty: bool,
) -> io::Result<Vec<std::sync::mpsc::Receiver<()>>> {
    if tty {
        drain_output(process.stdout.take(), Some(output.log))?;
        return Ok(Vec::new());
    }
    let (stdout, stderr) = output.sinks()?;
    let mut copies = Vec::new();
    if let Some(source) = process.stdout.take() {
        copies.push(super::processes::tee(source, stdout)?);
    }
    if let Some(source) = process.stderr.take() {
        copies.push(super::processes::tee(source, stderr)?);
    }
    Ok(copies)
}

/// Copy merged output to the host file, or discard it.
fn drain_output(
    source: Option<vis_guest::jail::WindowsStream>,
    output: Option<impl Write + Send + 'static>,
) -> io::Result<()> {
    if let Some(mut source) = source {
        thread::Builder::new()
            .name("vis-jail-output".into())
            .spawn(move || match output {
                Some(mut file) => {
                    let _ = io::copy(&mut source, &mut file);
                }
                None => {
                    let _ = io::copy(&mut source, &mut io::sink());
                }
            })?;
    }
    Ok(())
}

/// Resolve live policy at every worker spawn. The host chooses the package
/// root. When the session policy turns the jail off, the worker runs with the
/// rights and the environment of the user. A fixed or prepared profile always
/// uses the jail.
pub struct WorkerLauncher {
    resources: PathBuf,
    source: Source,
    package: Option<PathBuf>,
    read: Vec<PathBuf>,
}

/// A session worker reads its live grant at spawn; an extension worker has a fixed policy.
enum Source {
    Session(Scope, Arc<dyn Authority + Send + Sync>),
    Fixed(vis_policy::Policy),
    Profile(Profile),
}

impl fmt::Debug for WorkerLauncher {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.debug_struct("WorkerLauncher").finish_non_exhaustive()
    }
}

/// `resources` holds `vis-jail/prebuilds/windows-x64`. The first boot path is
/// the package root: the jail starts only staged programs.
pub fn worker_launcher(
    resources: PathBuf,
    scope: Scope,
    live: Arc<dyn Authority + Send + Sync>,
    boot_read_paths: Vec<PathBuf>,
) -> WorkerLauncher {
    WorkerLauncher {
        resources,
        source: Source::Session(scope, live),
        package: boot_read_paths.first().cloned(),
        read: boot_read_paths.into_iter().skip(1).collect(),
    }
}

/// Start a worker with a prepared profile. The first boot path is the package root.
pub fn profile_launcher(
    jail: &Jail,
    profile: Profile,
    boot_read_paths: Vec<PathBuf>,
) -> WorkerLauncher {
    WorkerLauncher {
        resources: jail.resources.clone(),
        source: Source::Profile(profile),
        package: boot_read_paths.first().cloned(),
        read: boot_read_paths.into_iter().skip(1).collect(),
    }
}

/// Start an extension worker with a fixed policy and no session root.
pub fn policy_launcher(
    resources: PathBuf,
    policy: vis_policy::Policy,
    boot_read_paths: Vec<PathBuf>,
) -> WorkerLauncher {
    WorkerLauncher {
        resources,
        source: Source::Fixed(policy),
        package: boot_read_paths.first().cloned(),
        read: boot_read_paths.into_iter().skip(1).collect(),
    }
}

impl vis_guest::native::Launcher for WorkerLauncher {
    fn spawn(
        &self,
        command: Command,
        purpose: LaunchPurpose,
        stdio: LaunchStdio,
    ) -> io::Result<Box<dyn WorkerProcess>> {
        if let Source::Session(_, live) = &self.source
            && !live.policy().enabled
        {
            return host_worker(command, &purpose, stdio);
        }
        let profile = match &self.source {
            Source::Session(scope, live) => profile(scope, live.as_ref(), Egress::Off),
            Source::Fixed(policy) => policy.profile(&[], None, Egress::Off),
            Source::Profile(profile) => Some(profile.clone()),
        };
        let profile = profile.ok_or_else(|| {
            io::Error::new(
                io::ErrorKind::PermissionDenied,
                "The worker jail is not enabled.",
            )
        })?;
        offline(&profile)?;
        let mut write = profile.read_write.clone();
        if let Some(run_dir) = purpose.run_dir() {
            write.push(run_dir.to_owned());
        }
        // The installed package is immutable after review: grant it in place.
        // A copy of the whole runtime on each spawn exceeds the start deadline.
        let mut read = profile.read_only.clone();
        read.extend(runtime_read_roots(
            self.package.iter().chain(&self.read).map(PathBuf::as_path),
        ));
        let interpreter = command
            .get_envs()
            .any(|(key, _)| key == "VIS_PYTHON_INFO")
            .then(|| self.read.iter().find(|path| path.is_file()))
            .flatten()
            .map(PathBuf::as_path);
        let refusal = |error| windows_python_jail_error(interpreter, error);
        let mut jail = open(&self.resources, &write, &read).map_err(refusal)?;
        let command = staged(&mut jail, &command, self.package.as_deref())?;
        let mut jail = seal(jail, &profile.egress)?;
        let protocol = purpose.run_dir().is_some();
        let streams = if protocol {
            WindowsStdio::Pipes
        } else {
            WindowsStdio::Merged
        };
        let mut process = jail.spawn(&command, streams).map_err(refusal)?;
        if protocol {
            drain_output(process.stderr.take(), stdio.stderr)?;
        } else {
            drop(process.stdin.take());
            drain_output(process.stdout.take(), stdio.stdout)?;
        }
        Ok(Box::new(Jailed {
            process,
            _jail: jail,
        }))
    }
}

/// A Job Object that ends its process tree when the host closes it.
struct Job(windows_sys::Win32::Foundation::HANDLE);

// SAFETY: a Job Object handle is a kernel handle. Any thread can use it.
unsafe impl Send for Job {}

impl Drop for Job {
    fn drop(&mut self) {
        // SAFETY: this value owns the handle and closes it once.
        unsafe { windows_sys::Win32::Foundation::CloseHandle(self.0) };
    }
}

/// A process tree with the rights of the user, for a host with the jail off.
/// The child drops before its job, and the job ends the tree.
struct Host {
    child: std::process::Child,
    job: Job,
}

impl fmt::Debug for Host {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.debug_struct("Host").finish_non_exhaustive()
    }
}

/// A new job that ends its whole tree when its last handle closes.
fn job() -> io::Result<Job> {
    use windows_sys::Win32::System::JobObjects::{
        CreateJobObjectW, JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE, JOBOBJECT_EXTENDED_LIMIT_INFORMATION,
        JobObjectExtendedLimitInformation, SetInformationJobObject,
    };
    // SAFETY: null attributes and a null name make an unnamed job.
    let handle = unsafe { CreateJobObjectW(std::ptr::null(), std::ptr::null()) };
    if handle.is_null() {
        return Err(io::Error::last_os_error());
    }
    let job = Job(handle);
    // SAFETY: an all-zero limit structure is valid; the flag is set below.
    let mut limits: JOBOBJECT_EXTENDED_LIMIT_INFORMATION = unsafe { std::mem::zeroed() };
    limits.BasicLimitInformation.LimitFlags = JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE;
    // SAFETY: `limits` is a live structure of the given size.
    let set = unsafe {
        SetInformationJobObject(
            job.0,
            JobObjectExtendedLimitInformation,
            (&raw const limits).cast(),
            u32::try_from(size_of::<JOBOBJECT_EXTENDED_LIMIT_INFORMATION>())
                .map_err(io::Error::other)?,
        )
    };
    if set == 0 {
        return Err(io::Error::last_os_error());
    }
    Ok(job)
}

impl Host {
    fn spawn(command: &mut Command) -> io::Result<Self> {
        use std::os::windows::io::AsRawHandle;
        use windows_sys::Win32::System::JobObjects::AssignProcessToJobObject;
        let job = job()?;
        let mut child = command.spawn()?;
        // SAFETY: the child owns its process handle while this call runs.
        if unsafe { AssignProcessToJobObject(job.0, child.as_raw_handle()) } == 0 {
            let error = io::Error::last_os_error();
            let _ = child.kill();
            let _ = child.wait();
            return Err(error);
        }
        Ok(Self { child, job })
    }

    fn stop(&mut self, scope: StopScope) -> io::Result<()> {
        if scope == StopScope::Worker {
            return if self.child.try_wait()?.is_none() {
                self.child.kill()
            } else {
                Ok(())
            };
        }
        // SAFETY: the job handle is open while `self` lives.
        if unsafe { windows_sys::Win32::System::JobObjects::TerminateJobObject(self.job.0, 1) } == 0
        {
            return Err(io::Error::last_os_error());
        }
        Ok(())
    }
}

impl WorkerProcess for Host {
    fn take_control(&mut self) -> Option<ControlPipes> {
        Some(ControlPipes::new(
            self.child.stdin.take()?,
            self.child.stdout.take()?,
        ))
    }

    fn id(&self) -> u32 {
        self.child.id()
    }
    fn try_wait(&mut self) -> io::Result<Option<ExitStatus>> {
        self.child.try_wait()
    }
    fn capture_descendants(&mut self, _: StopScope) -> io::Result<()> {
        // The job holds each descendant from its start.
        Ok(())
    }
    fn signal(&mut self, scope: StopScope, _: bool) -> io::Result<()> {
        self.stop(scope)
    }
    fn wait(&mut self) -> io::Result<ExitStatus> {
        self.child.wait()
    }
}

impl OwnedShell for Host {
    fn id(&self) -> u32 {
        self.child.id()
    }
    fn signal_tree(&mut self, _: bool) -> io::Result<()> {
        self.stop(StopScope::Tree)
    }
    fn try_wait(&mut self) -> io::Result<Option<ExitStatus>> {
        self.child.try_wait()
    }
    fn wait(&mut self) -> io::Result<ExitStatus> {
        self.child.wait()
    }
}

/// Give a worker command the environment of the user. The package command
/// clears the environment, so each user value that it does not set comes back.
/// The user `PATH` follows the `PATH` of the package.
fn user_environment(command: &mut Command) {
    let set: Vec<String> = command
        .get_envs()
        .map(|(key, _)| key.to_string_lossy().to_ascii_uppercase())
        .collect();
    let package_path = command
        .get_envs()
        .find(|(key, _)| key.eq_ignore_ascii_case("PATH"))
        .and_then(|(_, value)| value.map(OsStr::to_owned));
    for (key, value) in std::env::vars_os() {
        let upper = key.to_string_lossy().to_ascii_uppercase();
        if upper == "PATH" {
            let mut path = package_path.clone().unwrap_or_default();
            if !path.is_empty() {
                path.push(";");
            }
            path.push(value);
            command.env(key, path);
        } else if !set.contains(&upper) && !upper.starts_with("VIS_") {
            command.env(key, value);
        }
    }
}

/// Start a session worker with the rights of the user.
fn host_worker(
    mut command: Command,
    purpose: &LaunchPurpose,
    stdio: LaunchStdio,
) -> io::Result<Box<dyn WorkerProcess>> {
    user_environment(&mut command);
    stdio.apply_for(&mut command, purpose)?;
    Ok(Box::new(Host::spawn(&mut command)?))
}

fn boxed_input(stream: std::process::ChildStdin) -> Box<dyn Write + Send> {
    Box::new(stream)
}

/// Run one model command in PowerShell 7 with the rights of the user. With a
/// terminal, PowerShell runs on a pseudo console.
pub(crate) fn host_shell(
    request: &ShellRequest,
    cwd: &Path,
    env: std::collections::BTreeMap<String, String>,
    output: super::Output,
) -> Result<ShellChild, Error> {
    use std::process::Stdio;
    let failed = |error| shell::launch_error(&error);
    let program_files = std::env::var("ProgramFiles").ok();
    let argv = crate::powershell::request_argv(
        &crate::powershell::executable(program_files.as_deref()),
        request,
    );
    if request.tty {
        return conpty::spawn(&argv, &plain(cwd), &env, output.log).map_err(failed);
    }
    let (program, args) = argv
        .split_first()
        .ok_or_else(|| Error::tool("The PowerShell command is empty."))?;
    let mut command = Command::new(program);
    command
        .args(args)
        .current_dir(plain(cwd))
        .env_clear()
        .envs(env)
        .stdin(if request.stdin_open || request.stdin.is_some() {
            Stdio::piped()
        } else {
            Stdio::null()
        });
    super::spawn_copied(&mut command, output, |command| {
        let mut child = Host::spawn(command).map_err(failed)?;
        let stdin = child.child.stdin.take().map(boxed_input);
        Ok(ShellChild {
            child: Box::new(child),
            stdin,
        })
    })
}

/// Host PowerShell on a pseudo console, for a host with the jail off.
mod conpty {
    use super::Job;
    use crate::native::{OwnedShell, ShellChild};
    use std::{
        collections::BTreeMap,
        ffi::c_void,
        fs::File,
        io::{self, Read, Write},
        os::windows::{
            ffi::OsStrExt,
            io::{AsRawHandle, FromRawHandle, OwnedHandle},
            process::ExitStatusExt,
        },
        path::Path,
        process::ExitStatus,
        thread::{self, JoinHandle},
    };
    use windows_sys::Win32::{
        Foundation::{HANDLE, INVALID_HANDLE_VALUE, WAIT_OBJECT_0, WAIT_TIMEOUT},
        System::{
            Console::{COORD, ClosePseudoConsole, CreatePseudoConsole, HPCON},
            JobObjects::{AssignProcessToJobObject, TerminateJobObject},
            Pipes::CreatePipe,
            Threading::{
                CREATE_SUSPENDED, CREATE_UNICODE_ENVIRONMENT, CreateProcessW,
                DeleteProcThreadAttributeList, EXTENDED_STARTUPINFO_PRESENT, GetExitCodeProcess,
                INFINITE, InitializeProcThreadAttributeList, PROC_THREAD_ATTRIBUTE_PSEUDOCONSOLE,
                PROCESS_INFORMATION, ResumeThread, STARTF_USESTDHANDLES, STARTUPINFOEXW,
                TerminateProcess, UpdateProcThreadAttribute, WaitForSingleObject,
            },
        },
    };

    const ROWS: i16 = 40;
    const COLUMNS: i16 = 120;

    /// A process tree on a pseudo console. The job ends the tree; closing the
    /// console ends the output copy.
    struct Terminal {
        process: OwnedHandle,
        pid: u32,
        job: Job,
        console: Option<HPCON>,
        copy: Option<JoinHandle<()>>,
    }

    // SAFETY: the process, job and console handles are kernel handles. Any thread can use them.
    unsafe impl Send for Terminal {}

    impl Terminal {
        fn status(&mut self, wait: u32) -> io::Result<Option<ExitStatus>> {
            // SAFETY: the process handle is open while `self` lives.
            match unsafe { WaitForSingleObject(self.process.as_raw_handle(), wait) } {
                WAIT_OBJECT_0 => {}
                WAIT_TIMEOUT => return Ok(None),
                _ => return Err(io::Error::last_os_error()),
            }
            let mut code = 0;
            // SAFETY: the handle is open and `code` is writable.
            if unsafe { GetExitCodeProcess(self.process.as_raw_handle(), &mut code) } == 0 {
                return Err(io::Error::last_os_error());
            }
            self.close();
            Ok(Some(ExitStatus::from_raw(code)))
        }

        fn close(&mut self) {
            if let Some(console) = self.console.take() {
                // SAFETY: this value owns the console and closes it once.
                unsafe { ClosePseudoConsole(console) };
            }
            if let Some(copy) = self.copy.take() {
                let _ = copy.join();
            }
        }
    }

    impl Drop for Terminal {
        fn drop(&mut self) {
            self.close();
        }
    }

    impl OwnedShell for Terminal {
        fn id(&self) -> u32 {
            self.pid
        }
        fn signal_tree(&mut self, _: bool) -> io::Result<()> {
            // SAFETY: the job handle is open while `self` lives.
            if unsafe { TerminateJobObject(self.job.0, 1) } == 0 {
                return Err(io::Error::last_os_error());
            }
            Ok(())
        }
        fn wait(&mut self) -> io::Result<ExitStatus> {
            self.status(INFINITE)?
                .ok_or_else(|| io::Error::other("The process did not exit."))
        }
        fn try_wait(&mut self) -> io::Result<Option<ExitStatus>> {
            self.status(0)
        }
    }

    fn pipe() -> io::Result<(OwnedHandle, OwnedHandle)> {
        let (mut read, mut write): (HANDLE, HANDLE) = (std::ptr::null_mut(), std::ptr::null_mut());
        // SAFETY: both outputs are writable; null attributes make private handles.
        if unsafe { CreatePipe(&mut read, &mut write, std::ptr::null(), 0) } == 0 {
            return Err(io::Error::last_os_error());
        }
        // SAFETY: CreatePipe returned two new handles that nothing else owns.
        let read = unsafe { OwnedHandle::from_raw_handle(read) };
        // SAFETY: the other end is a distinct, newly owned handle.
        let write = unsafe { OwnedHandle::from_raw_handle(write) };
        Ok((read, write))
    }

    fn wide(text: &std::ffi::OsStr) -> Vec<u16> {
        text.encode_wide().chain([0]).collect()
    }

    /// One argument as CreateProcess splits it.
    fn quoted(argument: &str, line: &mut String) {
        if !line.is_empty() {
            line.push(' ');
        }
        if !argument.is_empty() && !argument.contains([' ', '\t', '"']) {
            line.push_str(argument);
            return;
        }
        line.push('"');
        let mut slashes = 0;
        for mark in argument.chars() {
            if mark == '\\' {
                slashes += 1;
                continue;
            }
            let count = if mark == '"' {
                slashes * 2 + 1
            } else {
                slashes
            };
            line.extend(std::iter::repeat_n('\\', count));
            line.push(mark);
            slashes = 0;
        }
        line.extend(std::iter::repeat_n('\\', slashes * 2));
        line.push('"');
    }

    /// Start `argv` on a pseudo console of 40 rows by 120 columns, in a new job.
    pub(super) fn spawn(
        argv: &[String],
        cwd: &Path,
        env: &BTreeMap<String, String>,
        output: File,
    ) -> io::Result<ShellChild> {
        let (input_read, input_write) = pipe()?;
        let (output_read, output_write) = pipe()?;
        let mut console: HPCON = 0;
        // SAFETY: the pipe handles are open and `console` is writable.
        let status = unsafe {
            CreatePseudoConsole(
                COORD {
                    X: COLUMNS,
                    Y: ROWS,
                },
                input_read.as_raw_handle(),
                output_write.as_raw_handle(),
                0,
                &mut console,
            )
        };
        if status < 0 {
            return Err(io::Error::from_raw_os_error(status));
        }
        // The console holds its own copies of its pipe ends.
        drop((input_read, output_write));
        let started = start(argv, cwd, env, console);
        let (process, pid, job) = match started {
            Ok(started) => started,
            Err(error) => {
                // SAFETY: the console was created above and is closed once.
                unsafe { ClosePseudoConsole(console) };
                return Err(error);
            }
        };
        let mut source = File::from(output_read);
        let mut sink = output;
        let copy = thread::Builder::new()
            .name("vis-powershell-conpty".into())
            .spawn(move || {
                let mut buffer = [0; 8192];
                while let Ok(count) = source.read(&mut buffer) {
                    let Some(bytes) = buffer.get(..count) else {
                        break;
                    };
                    if bytes.is_empty() || sink.write_all(bytes).is_err() {
                        break;
                    }
                }
            });
        let mut terminal = Terminal {
            process,
            pid,
            job,
            console: Some(console),
            copy: None,
        };
        match copy {
            Ok(copy) => terminal.copy = Some(copy),
            Err(error) => {
                let _ = terminal.signal_tree(true);
                return Err(error);
            }
        }
        Ok(ShellChild {
            child: Box::new(terminal),
            stdin: Some(Box::new(File::from(input_write))),
        })
    }

    fn start(
        argv: &[String],
        cwd: &Path,
        env: &BTreeMap<String, String>,
        console: HPCON,
    ) -> io::Result<(OwnedHandle, u32, Job)> {
        struct List(*mut c_void);
        impl Drop for List {
            fn drop(&mut self) {
                // SAFETY: the list was initialized and is deleted once.
                unsafe { DeleteProcThreadAttributeList(self.0) };
            }
        }
        let mut size = 0;
        // SAFETY: a null list asks only for the size of one attribute.
        unsafe { InitializeProcThreadAttributeList(std::ptr::null_mut(), 1, 0, &mut size) };
        let mut list = vec![0u8; size];
        let attributes = list.as_mut_ptr().cast::<c_void>();
        // SAFETY: `list` has the size that the first call asked for.
        if unsafe { InitializeProcThreadAttributeList(attributes, 1, 0, &mut size) } == 0 {
            return Err(io::Error::last_os_error());
        }
        let _list = List(attributes);
        // SAFETY: the attribute value is the console handle itself, as documented.
        if unsafe {
            UpdateProcThreadAttribute(
                attributes,
                0,
                PROC_THREAD_ATTRIBUTE_PSEUDOCONSOLE as usize,
                console as *const c_void,
                size_of::<HPCON>(),
                std::ptr::null_mut(),
                std::ptr::null(),
            )
        } == 0
        {
            return Err(io::Error::last_os_error());
        }
        // SAFETY: an all-zero STARTUPINFOEXW is valid before its fields are set.
        let mut startup: STARTUPINFOEXW = unsafe { std::mem::zeroed() };
        startup.StartupInfo.cb =
            u32::try_from(size_of::<STARTUPINFOEXW>()).map_err(io::Error::other)?;
        // Do not let the child take the gateway's own standard handles.
        startup.StartupInfo.dwFlags = STARTF_USESTDHANDLES;
        startup.StartupInfo.hStdInput = INVALID_HANDLE_VALUE;
        startup.StartupInfo.hStdOutput = INVALID_HANDLE_VALUE;
        startup.StartupInfo.hStdError = INVALID_HANDLE_VALUE;
        startup.lpAttributeList = attributes;
        let program = wide(std::ffi::OsStr::new(
            argv.first().map_or("", String::as_str),
        ));
        let mut line = String::new();
        for argument in argv {
            quoted(argument, &mut line);
        }
        let mut line = wide(std::ffi::OsStr::new(&line));
        let mut block: Vec<u16> = env
            .iter()
            .flat_map(|(key, value)| {
                format!("{key}={value}\0")
                    .encode_utf16()
                    .collect::<Vec<_>>()
            })
            .collect();
        block.extend([0, 0]);
        let cwd = wide(cwd.as_os_str());
        // SAFETY: an all-zero PROCESS_INFORMATION is valid output space.
        let mut info: PROCESS_INFORMATION = unsafe { std::mem::zeroed() };
        // SAFETY: each string is NUL-terminated and lives through the call.
        if unsafe {
            CreateProcessW(
                program.as_ptr(),
                line.as_mut_ptr(),
                std::ptr::null(),
                std::ptr::null(),
                0,
                EXTENDED_STARTUPINFO_PRESENT | CREATE_UNICODE_ENVIRONMENT | CREATE_SUSPENDED,
                block.as_ptr().cast(),
                cwd.as_ptr(),
                &startup.StartupInfo,
                &mut info,
            )
        } == 0
        {
            return Err(io::Error::last_os_error());
        }
        // SAFETY: CreateProcessW returned two new handles that nothing else owns.
        let process = unsafe { OwnedHandle::from_raw_handle(info.hProcess) };
        // SAFETY: the new thread handle is independent of the process handle.
        let thread = unsafe { OwnedHandle::from_raw_handle(info.hThread) };
        let job = super::job().and_then(|job| {
            // SAFETY: both handles are open; the child is still suspended.
            if unsafe { AssignProcessToJobObject(job.0, process.as_raw_handle()) } == 0 {
                Err(io::Error::last_os_error())
            } else {
                Ok(job)
            }
        });
        let job = match job {
            Ok(job) => job,
            Err(error) => {
                // SAFETY: the process handle is open; the child has not run.
                unsafe { TerminateProcess(process.as_raw_handle(), 1) };
                return Err(error);
            }
        };
        // SAFETY: the thread handle is open and names the suspended main thread.
        if unsafe { ResumeThread(thread.as_raw_handle()) } == u32::MAX {
            let error = io::Error::last_os_error();
            // SAFETY: the job handle is open.
            unsafe { TerminateJobObject(job.0, 1) };
            return Err(error);
        }
        Ok((process, info.dwProcessId, job))
    }
}

/// Run each model command in PowerShell 7 in a new jail context. The host
/// grants the session root and the session scratch directory.
#[expect(
    missing_debug_implementations,
    reason = "trait object fields have no Debug"
)]
pub struct JailedShell {
    /// Prepare the interpreter environment after resolving the shell request.
    pub prepare_shell: fn(&Path, &mut std::collections::BTreeMap<String, String>) -> io::Result<()>,
    pub resources: PathBuf,
    pub scope: Scope,
    pub authority: Arc<dyn Authority + Send + Sync>,
    pub environment: Box<dyn shell::Environment>,
    /// The session runtime process. Without it a launch refuses `pass_fds`.
    pub descriptors: Option<Arc<SessionHandles>>,
    /// The network of each command: the session proxy, or none.
    pub egress: Egress,
}

/// The session runtime process, as the only source of the handles that
/// `pass_fds` names. It is built only from a process this gateway started.
#[derive(Debug)]
pub struct SessionHandles(std::os::windows::io::OwnedHandle);

impl SessionHandles {
    /// Take handles from the jailed session runtime that this gateway spawned.
    pub fn new(session: &WindowsProcess) -> io::Result<Self> {
        session.duplicate_rights().map(Self)
    }

    /// Copy each named handle of the session into the gateway, in order. The
    /// copies are not inheritable, so a concurrent spawn cannot leak them; the
    /// provider gives each one to the child at its value or refuses the launch.
    fn take(&self, values: &[i32]) -> Result<Vec<std::os::windows::io::OwnedHandle>, Error> {
        use std::os::windows::io::{AsRawHandle, FromRawHandle, OwnedHandle};
        use windows_sys::Win32::Foundation::{DUPLICATE_SAME_ACCESS, DuplicateHandle};
        use windows_sys::Win32::System::Threading::GetCurrentProcess;
        check_handle_values(values)?;
        values
            .iter()
            .map(|&value| {
                let mut copy = std::ptr::null_mut();
                // SAFETY: GetCurrentProcess takes no input and returns a pseudo handle.
                let current = unsafe { GetCurrentProcess() };
                // SAFETY: the source is our PROCESS_DUP_HANDLE handle of the
                // session. The value is only read in that process; a stale or
                // foreign value fails with an error and copies nothing.
                let done = unsafe {
                    DuplicateHandle(
                        self.0.as_raw_handle(),
                        value as isize as _,
                        current,
                        &mut copy,
                        0,
                        0,
                        DUPLICATE_SAME_ACCESS,
                    )
                };
                if done == 0 {
                    return Err(Error::tool(format!(
                        "pass_fds: the session has no handle {value}: {}",
                        io::Error::last_os_error()
                    )));
                }
                // SAFETY: DuplicateHandle made a new handle that nothing else owns.
                Ok(unsafe { OwnedHandle::from_raw_handle(copy) })
            })
            .collect()
    }
}

/// Handle values are positive multiples of 4, each named once.
fn check_handle_values(values: &[i32]) -> Result<(), Error> {
    for (index, &value) in values.iter().enumerate() {
        if value <= 0 || value % 4 != 0 {
            return Err(Error::tool(format!(
                "pass_fds: {value} is not a Windows handle value."
            )));
        }
        if values
            .get(..index)
            .is_some_and(|seen| seen.contains(&value))
        {
            return Err(Error::tool(format!(
                "pass_fds: handle {value} is named twice."
            )));
        }
    }
    Ok(())
}

/// Map checked launch steps to `visjail_launch_op` as `(kind, target, value, hard)`.
/// Windows has no current limit to read, so a limit must be a number. A
/// resource keeps its Linux number; the provider refuses what it cannot apply.
fn windows_launch_ops(ops: &[LaunchOp]) -> Result<Vec<(i32, i32, i64, i64)>, Error> {
    ops.iter()
        .map(|op| {
            Ok(match *op {
                LaunchOp::Setpgid {} => (1, 0, 0, 0),
                LaunchOp::Umask { value: mask } => (2, 0, i64::from(mask), 0),
                LaunchOp::Nice { value: step } => (5, 0, i64::from(step), 0),
                LaunchOp::ResetSignal { signal } => (4, signal, 0, 0),
                LaunchOp::Setrlimit {
                    resource,
                    soft,
                    hard,
                } => {
                    let target = match resource {
                        Rlimit::Cpu => 0,
                        Rlimit::Fsize => 1,
                        Rlimit::Core => 4,
                        Rlimit::Nofile => 7,
                        Rlimit::As => 9,
                        Rlimit::Data
                        | Rlimit::Memlock
                        | Rlimit::Nproc
                        | Rlimit::Stack => {
                            return Err(Error::tool(
                                "setrlimit: the jail sets only as, core, cpu, fsize and nofile.",
                            ));
                        }
                    };
                    let unlimited = || {
                        Error::tool(
                            "setrlimit: the Windows jail cannot set an unlimited value; give a number.",
                        )
                    };
                    let hard = hard.ok_or_else(unlimited)?;
                    let soft = soft.unwrap_or(hard);
                    let hard = i64::try_from(hard).map_err(|_| unlimited())?;
                    let soft = i64::try_from(soft).map_err(|_| unlimited())?;
                    if soft > hard {
                        return Err(Error::tool("setrlimit: the soft limit is above the hard limit."));
                    }
                    (3, target, soft, hard)
                }
            })
        })
        .collect()
}

type Spawned = (
    Jailed,
    Option<Box<dyn Write + Send>>,
    Vec<std::sync::mpsc::Receiver<()>>,
);

impl crate::native::Launcher for JailedShell {
    fn launch(
        &self,
        caller: &Caller,
        request: &ShellRequest,
        output: super::Output,
    ) -> Result<ShellChild, Error> {
        let authority = FileAuthority {
            scope: &self.scope,
            live: self.authority.as_ref(),
        };
        let cwd = authority.path(caller, Access::Execute, &request.cwd.path)?;
        shell::check_cwd(&cwd.path, &request.cwd.path)?;
        if request.door == ShellDoor::TrustedExtension {
            return Err(Error::tool(
                "This session does not allow an unconfined shell.",
            ));
        }
        if !request.allow_read_write.is_empty() {
            return Err(Error::tool("The Windows shell does not take jail grants."));
        }
        let steps = windows_launch_ops(&request.launch_ops)?;
        // Keep the copied handles open until the spawn returns.
        let passed = if request.pass_fds.is_empty() {
            Vec::new()
        } else {
            self.descriptors
                .as_ref()
                .ok_or_else(|| Error::tool("pass_fds: this session has no handle source."))?
                .take(&request.pass_fds)?
        };
        let profile = profile(&self.scope, self.authority.as_ref(), self.egress.clone())
            .ok_or_else(|| Error::tool("The shell jail is not enabled."))?;
        let mut env = shell::resolve(
            self.environment.as_ref(),
            caller,
            Path::new(&cwd.path),
            request,
            self.scope.scratch.as_deref(),
        )?;
        if let Some(scratch) = &self.scope.scratch {
            (self.prepare_shell)(scratch, &mut env)
                .map_err(|error| Error::tool(format!("Shell environment: {error}")))?;
        }
        let program_files = std::env::var("ProgramFiles").ok();
        let argv = crate::powershell::request_argv(
            &crate::powershell::executable(program_files.as_deref()),
            request,
        );
        // powershell::argv always starts with the executable.
        let (program, args) = argv
            .split_first()
            .ok_or_else(|| Error::tool("The PowerShell command is empty."))?;
        let mut command = Command::new(program);
        command
            .args(args)
            .current_dir(plain(Path::new(&cwd.path)))
            .env_clear()
            .envs(env);
        // The cwd is already plain. Only inherited environments get host account names.
        if request.environment == crate::ShellEnvironment::Inherit {
            command = plain_command(&command);
        }
        let spawn = || -> io::Result<Spawned> {
            let mut jail = seal(
                open(&self.resources, &profile.read_write, &profile.read_only)?,
                &profile.egress,
            )?;
            let handles: Vec<_> = passed
                .iter()
                .zip(&request.pass_fds)
                .map(|(handle, &value)| (std::os::windows::io::AsHandle::as_handle(handle), value))
                .collect();
            let mut process = jail.spawn_with(&command, stdio(request.tty), &steps, &handles)?;
            let input = process.stdin.take();
            let input = if request.tty || request.stdin_open || request.stdin.is_some() {
                input.map(|stream| Box::new(stream) as Box<dyn Write + Send>)
            } else {
                drop(input);
                None
            };
            let copies = copy_output(&mut process, output, request.tty)?;
            Ok((
                Jailed {
                    process,
                    _jail: jail,
                },
                input,
                copies,
            ))
        };
        let (child, stdin, copies) = spawn().map_err(|error| Error::tool(error.to_string()))?;
        Ok(ShellChild {
            child: Box::new(child),
            stdin,
        }
        .with_copies(copies))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::fs;
    use std::io::BufRead;

    #[test]
    fn launch_ops_map_to_the_jail_abi() {
        let steps = windows_launch_ops(&[
            LaunchOp::Setpgid {},
            LaunchOp::Umask { value: 0o22 },
            LaunchOp::Nice { value: 3 },
            LaunchOp::ResetSignal { signal: 15 },
            LaunchOp::Setrlimit {
                resource: Rlimit::Nofile,
                soft: None,
                hard: Some(256),
            },
        ])
        .unwrap();
        assert_eq!(
            steps,
            [
                (1, 0, 0, 0),
                (2, 0, 0o22, 0),
                (5, 0, 3, 0),
                (4, 15, 0, 0),
                (3, 7, 256, 256)
            ]
        );
        let unlimited = LaunchOp::Setrlimit {
            resource: Rlimit::Cpu,
            soft: Some(1),
            hard: None,
        };
        assert!(windows_launch_ops(&[unlimited]).is_err());
        let stack = LaunchOp::Setrlimit {
            resource: Rlimit::Stack,
            soft: Some(1),
            hard: Some(1),
        };
        assert!(windows_launch_ops(&[stack]).is_err());
    }

    #[test]
    fn pass_fds_takes_each_handle_value_once() {
        assert!(check_handle_values(&[4, 8, 0x1fc]).is_ok());
        for bad in [&[0][..], &[-4], &[6], &[8, 8]] {
            assert!(check_handle_values(bad).is_err(), "{bad:?}");
        }
    }

    #[test]
    fn a_command_gets_the_account_names_that_it_does_not_set() {
        let mut command = Command::new("tool.exe");
        command.env("USERNAME", "given").env_remove("COMPUTERNAME");
        let out = plain_command(&command);
        let envs: Vec<_> = out.get_envs().collect();
        assert!(envs.contains(&(OsStr::new("USERNAME"), Some(OsStr::new("given")))));
        assert!(envs.contains(&(OsStr::new("COMPUTERNAME"), None)));
        let (_, domain) = account().unwrap();
        assert!(envs.contains(&(OsStr::new("USERDOMAIN"), Some(domain.as_os_str()))));
    }

    #[test]
    fn a_jailed_pipe_refuses_direct_network_access() {
        let jail = Jail {
            resources: PathBuf::new(),
        };
        let profile = Profile {
            egress: Egress::Open,
            ..Profile::default()
        };
        let result = spawn_pipe(&jail, Command::new("missing-program"), &profile);
        assert!(matches!(result, Err(error) if error.kind() == io::ErrorKind::Unsupported));
    }

    fn resources() -> PathBuf {
        std::env::var_os("VIS_WINDOWS_JAIL_TEST_RESOURCES")
            .map(PathBuf::from)
            .expect("Set VIS_WINDOWS_JAIL_TEST_RESOURCES to the staged release resources")
    }

    fn directory(name: &str) -> PathBuf {
        let path = std::env::temp_dir().join(format!("vis-tools-{name}-{}", std::process::id()));
        let _ = fs::remove_dir_all(&path);
        fs::create_dir_all(&path).unwrap();
        plain(&path.canonicalize().unwrap())
    }

    fn finish(mut pipe: JailedPipe, input: &[u8]) -> String {
        pipe.stdin.write_all(input).unwrap();
        drop(pipe.stdin);
        let mut out = String::new();
        pipe.stdout.read_to_string(&mut out).unwrap();
        assert!(pipe.child.wait().unwrap().success(), "{out}");
        out
    }

    const PROBE: &str = "native::windows::tests::pipe_child_probe";

    #[test]
    fn pipe_child_probe() {
        if std::env::var_os("VIS_TOOLS_PIPE_CHILD").is_some() {
            let mut line = String::new();
            io::stdin().lock().read_line(&mut line).unwrap();
            println!("echo: {}", line.trim());
        }
    }

    #[test]
    #[ignore = "Requires Windows 11 / Server 2022 or newer and pinned visjail.dll"]
    fn a_staged_stdio_server_answers_through_its_pipes() {
        let root = directory("pipe");
        let jail = Jail::load(&resources(), &root).unwrap();
        let mut command = Command::new(std::env::current_exe().unwrap());
        command
            .args(["--exact", PROBE, "--nocapture"])
            .env("VIS_TOOLS_PIPE_CHILD", "1")
            .current_dir(&root);
        let profile = Profile {
            read_write: vec![root],
            ..Profile::default()
        };
        let out = finish(spawn_pipe(&jail, command, &profile).unwrap(), b"ping\n");
        assert!(out.contains("echo: ping"), "{out}");
    }

    #[test]
    #[ignore = "Requires Windows 11 / Server 2022 or newer and pinned visjail.dll"]
    fn the_jailed_shell_names_its_account_with_whoami() {
        let root = directory("whoami");
        let jail = Jail::load(&resources(), &root).unwrap();
        let program_files = std::env::var("ProgramFiles").ok();
        let argv = crate::powershell::argv(
            &crate::powershell::executable(program_files.as_deref()),
            "whoami",
        );
        let mut command = Command::new(&argv[0]);
        command.args(&argv[1..]).current_dir(&root);
        let profile = Profile {
            read_write: vec![root],
            ..Profile::default()
        };
        let out = finish(spawn_pipe(&jail, command, &profile).unwrap(), b"");
        let system = PathBuf::from(std::env::var_os("SystemRoot").unwrap()).join("System32");
        let host = Command::new(system.join("whoami.exe")).output().unwrap();
        assert_eq!(out.trim(), String::from_utf8_lossy(&host.stdout).trim());
    }

    struct TestPolicy(bool);
    impl Authority for TestPolicy {
        fn policy(&self) -> vis_policy::Policy {
            vis_policy::Policy {
                enabled: self.0,
                ..Default::default()
            }
        }
        fn held(&self, _: &Path, _: Option<vis_guest::jail::files::Identity>) -> bool {
            false
        }
        fn gate(&self, _: vis_policy::Access, _: &Path) -> Result<(), String> {
            Ok(())
        }
    }

    const PROBE_MODE: &str = "VIS_TEST_WORKER_ACCESS";
    const PROBE_PORT: &str = "VIS_TEST_WORKER_PORT";
    const PROBE_CHILD: &str = "VIS_TEST_WORKER_CHILD";

    fn in_app_container() -> bool {
        use windows_sys::Win32::{
            Foundation::CloseHandle,
            Security::{GetTokenInformation, TOKEN_QUERY, TokenIsAppContainer},
            System::Threading::{GetCurrentProcess, OpenProcessToken},
        };

        let mut token = std::ptr::null_mut();
        let mut flag = 0u32;
        let mut used = 0;
        let size = std::mem::size_of_val(&flag) as u32;
        // SAFETY: The handle is queried only after a successful open. Both
        // output pointers remain valid until the synchronous query returns.
        let read = unsafe {
            assert_ne!(
                OpenProcessToken(GetCurrentProcess(), TOKEN_QUERY, &mut token),
                0
            );
            let result = GetTokenInformation(
                token,
                TokenIsAppContainer,
                std::ptr::addr_of_mut!(flag).cast(),
                size,
                &mut used,
            );
            CloseHandle(token);
            result
        };
        assert_ne!(read, 0);
        assert_eq!(used, size);
        flag != 0
    }

    /// Names of the private folder. The control must read and write through each.
    fn outside_names(outside: &Path) -> [PathBuf; 4] {
        let text = outside.to_string_lossy().into_owned();
        [
            outside.to_path_buf(),
            PathBuf::from(r"..\outside"),
            PathBuf::from(format!(r"\\?\{}", text.trim_start_matches(r"\\?\"))),
            PathBuf::from(text.to_uppercase()),
        ]
    }

    /// The probe of the two worker tests below. It runs production code in a real
    /// Windows jail, not a model. Keep it: it is evidence for VERIFY-08.
    #[test]
    fn worker_access_probe() {
        use std::net::{Ipv4Addr, SocketAddrV4, TcpStream};

        let jailed = match std::env::var(PROBE_MODE).as_deref() {
            Ok("control") => false,
            Ok("jailed") => true,
            _ => return,
        };
        // The parent reads only stdout. Without this a failed check has no reason.
        std::panic::set_hook(Box::new(|info| println!("worker probe failed: {info}")));
        assert_eq!(in_app_container(), jailed);
        let port = std::env::var(PROBE_PORT).unwrap().parse::<u16>().unwrap();
        let address = SocketAddrV4::new(Ipv4Addr::LOCALHOST, port);
        let connection = TcpStream::connect_timeout(&address.into(), Duration::from_secs(5));
        // A public address checks general egress. The control needs a network.
        let public = SocketAddrV4::new(Ipv4Addr::new(1, 1, 1, 1), 443);
        let egress = TcpStream::connect_timeout(&public.into(), Duration::from_secs(5));
        let outside = PathBuf::from(std::env::var_os("VIS_TEST_OUTSIDE").unwrap());
        if !jailed {
            drop(connection.unwrap());
            drop(egress.unwrap());
            for name in outside_names(&outside) {
                assert_eq!(fs::read(name.join("private.txt")).unwrap(), b"private");
                fs::write(name.join("unexpected.txt"), b"control").unwrap();
                fs::remove_file(outside.join("unexpected.txt")).unwrap();
            }
            println!("worker loopback connected");
            return;
        }
        assert!(
            egress.is_err(),
            "the jailed worker reached a public address"
        );
        let error = connection.unwrap_err();
        // The Windows ARM runner drops the connection attempt. The parent
        // verifies a live listener on both sides of this probe and no accept.
        println!("worker loopback failed: {error}");
        assert!(
            matches!(
                error.kind(),
                io::ErrorKind::PermissionDenied | io::ErrorKind::TimedOut
            ),
            "{error}"
        );
        fs::write("inside.txt", b"allowed").unwrap();
        assert!(std::env::var_os("VIS_WINDOWS_JAIL_TEST_RESOURCES").is_none());
        for name in outside_names(&outside) {
            assert!(fs::read(name.join("private.txt")).is_err(), "{name:?}");
            assert!(
                fs::write(name.join("unexpected.txt"), b"denied").is_err(),
                "{name:?}"
            );
        }
        // A child also reports the end of its checks in a file.
        match std::env::var(PROBE_CHILD) {
            Ok(report) => fs::write(report, b"checked").unwrap(),
            Err(_) => check_children(),
        }
        println!("worker access checked");
    }

    /// Every child of a jailed worker runs the same checks: a nested child, a
    /// background child, and a program copied to the work folder.
    /// Windows may refuse to start the copy. It must never start unconfined.
    fn check_children() {
        let program = std::env::current_exe().unwrap();
        let child = |program: &Path, report: &str| {
            let mut command = Command::new(program);
            command
                .args([
                    "--exact",
                    "native::windows::tests::worker_access_probe",
                    "--nocapture",
                ])
                .env(PROBE_CHILD, report)
                // Windows Server 2025 denies the NUL device in the jail, and
                // `output` opens it for a child without its own stdin.
                .stdin(std::process::Stdio::piped())
                .stdout(std::process::Stdio::piped())
                .stderr(std::process::Stdio::piped());
            command
        };
        let background = child(&program, "background.txt").spawn().unwrap();
        let checked = |output: std::process::Output| {
            let text = String::from_utf8_lossy(&output.stdout).into_owned();
            assert!(
                output.status.success() && text.contains("worker access checked"),
                "{}: {text}",
                output.status
            );
        };
        checked(child(&program, "nested.txt").output().unwrap());
        checked(background.wait_with_output().unwrap());
        for report in ["nested.txt", "background.txt"] {
            assert_eq!(fs::read(report).unwrap(), b"checked", "{report}");
        }
        let copy = std::env::current_dir().unwrap().join("copied-probe.exe");
        fs::copy(&program, &copy).unwrap();
        match child(&copy, "copied.txt").output() {
            Ok(output) => {
                checked(output);
                println!("work folder program: confined");
            }
            Err(error) => {
                assert_eq!(error.kind(), io::ErrorKind::PermissionDenied, "{error}");
                println!("work folder program: refused: {error}");
            }
        }
    }

    fn expect_worker(mut child: Box<dyn WorkerProcess>, marker: &str) {
        let pipes = child.take_control().unwrap();
        drop(pipes.write);
        let (send, receive) = std::sync::mpsc::channel();
        thread::spawn(move || {
            let mut output = String::new();
            let result = pipes.read.take(65536).read_to_string(&mut output);
            let _ = send.send(result.map(|_| output));
        });
        // Each refused connection may take five seconds, in up to four processes.
        let deadline = Instant::now() + Duration::from_secs(90);
        let status = loop {
            if let Some(status) = child.try_wait().unwrap() {
                break status;
            }
            if Instant::now() >= deadline {
                let _ = child.signal(StopScope::Tree, true);
                panic!("worker probe timed out");
            }
            thread::sleep(Duration::from_millis(10));
        };
        let output = receive
            .recv_timeout(deadline.saturating_duration_since(Instant::now()))
            .unwrap()
            .unwrap();
        assert!(
            status.success() && output.contains(marker),
            "{status}: {output}"
        );
        println!("{output}");
    }

    fn check_worker(name: &str, session: bool) {
        use vis_guest::native::Launcher as _;
        let root = directory(name);
        let run = root.join("run");
        let outside = root.join("outside");
        let package = root.join("package");
        for path in [&run, &outside, &package] {
            fs::create_dir(path).unwrap();
        }
        fs::write(outside.join("private.txt"), b"private").unwrap();
        let executable = package.join("probe.exe");
        fs::copy(std::env::current_exe().unwrap(), &executable).unwrap();
        let purpose = if session {
            LaunchPurpose::Session {
                run_dir: run.clone(),
            }
        } else {
            LaunchPurpose::Extension {
                run_dir: run.clone(),
            }
        };
        let listener = std::net::TcpListener::bind((std::net::Ipv4Addr::LOCALHOST, 0)).unwrap();
        listener.set_nonblocking(true).unwrap();
        let port = listener.local_addr().unwrap().port().to_string();
        let probe = |mode: &str| {
            let mut command = Command::new(&executable);
            command
                .current_dir(&run)
                .args([
                    "--exact",
                    "native::windows::tests::worker_access_probe",
                    "--nocapture",
                ])
                .env_clear()
                .env(PROBE_MODE, mode)
                .env(PROBE_PORT, &port)
                .env("VIS_TEST_OUTSIDE", &outside);
            command
        };
        // Prove the same binary reaches this live listener without confinement.
        let check_listener = || {
            let control = host_worker(probe("control"), &purpose, LaunchStdio::default()).unwrap();
            expect_worker(control, "worker loopback connected");
            let (_, peer) = listener.accept().unwrap();
            assert!(peer.ip().is_loopback());
            assert_eq!(
                listener.accept().unwrap_err().kind(),
                io::ErrorKind::WouldBlock
            );
        };
        check_listener();

        let launch = |resources| {
            let boot = vec![package.clone()];
            let launcher = if session {
                worker_launcher(resources, off_scope(&run), Arc::new(TestPolicy(true)), boot)
            } else {
                policy_launcher(
                    resources,
                    vis_policy::Policy {
                        enabled: true,
                        ..Default::default()
                    },
                    boot,
                )
            };
            launcher.spawn(probe("jailed"), purpose.clone(), LaunchStdio::default())
        };

        let error = launch(root.join("missing")).unwrap_err();
        assert!(
            error.to_string().starts_with("Windows jail unavailable:"),
            "{error}"
        );
        assert!(run.read_dir().unwrap().next().is_none());

        expect_worker(launch(resources()).unwrap(), "worker access checked");
        assert_eq!(
            listener.accept().unwrap_err().kind(),
            io::ErrorKind::WouldBlock
        );
        check_listener();
        assert_eq!(fs::read(run.join("inside.txt")).unwrap(), b"allowed");
        assert_eq!(fs::read(outside.join("private.txt")).unwrap(), b"private");
        assert!(!outside.join("unexpected.txt").try_exists().unwrap());
        fs::remove_dir_all(root).unwrap();
    }

    // Both tests run production code in a real Windows jail, not a model. Keep
    // them: they are evidence for the confinement matrix (VERIFY-08).
    #[test]
    #[ignore = "Requires native Windows and pinned visjail.dll"]
    fn session_worker_requires_the_provider_and_keeps_private_files_out() {
        check_worker("session-access", true);
    }

    #[test]
    #[ignore = "Requires native Windows and pinned visjail.dll"]
    fn extension_worker_requires_the_provider_and_keeps_private_files_out() {
        check_worker("extension-access", false);
    }

    struct UserEnv;
    impl shell::Environment for UserEnv {
        fn base(
            &self,
            _: &Caller,
            _: &Path,
        ) -> Result<std::collections::BTreeMap<String, String>, Error> {
            Ok(std::env::vars().collect())
        }
        fn source(
            &self,
            _: &Caller,
            _: &Path,
            _: &str,
            _: &str,
            _: &serde_json::Map<String, serde_json::Value>,
        ) -> Option<String> {
            None
        }
    }

    fn off_scope(root_dir: &Path) -> Scope {
        Scope {
            session: "s".into(),
            namespace: crate::Namespace("ns".into()),
            root: root_dir.to_owned(),
            scratch: None,
            home: root_dir.to_owned(),
        }
    }

    fn cmd() -> Command {
        let system = PathBuf::from(std::env::var_os("SystemRoot").unwrap()).join("System32");
        let mut command = Command::new(system.join("cmd.exe"));
        command.env_clear();
        command
    }

    #[test]
    fn a_worker_runs_as_the_user_when_the_jail_is_off() {
        let (root, outside) = (directory("off-worker"), directory("off-outside"));
        fs::write(outside.join("note.txt"), "outside").unwrap();
        // No jail resources: a jailed launch would fail.
        let launcher = worker_launcher(
            root.join("none"),
            off_scope(&root),
            Arc::new(TestPolicy(false)),
            vec![],
        );
        let log = root.join("out.log");
        let mut command = cmd();
        command.args([
            "/d",
            "/c",
            &format!(
                "type {} & echo. & echo %USERPROFILE%",
                outside.join("note.txt").display()
            ),
        ]);
        let stdio = LaunchStdio {
            stdout: Some(fs::File::create(&log).unwrap()),
            stderr: None,
        };
        let mut child =
            vis_guest::native::Launcher::spawn(&launcher, command, LaunchPurpose::Version, stdio)
                .unwrap();
        assert!(child.wait().unwrap().success());
        let out = fs::read_to_string(&log).unwrap();
        assert!(out.contains("outside"), "{out}");
        assert!(
            out.contains(&std::env::var("USERPROFILE").unwrap()),
            "{out}"
        );
    }

    #[test]
    fn a_tree_stop_ends_an_unconfined_worker_and_its_children() {
        let root = directory("off-tree");
        let launcher = worker_launcher(
            root.join("none"),
            off_scope(&root),
            Arc::new(TestPolicy(false)),
            vec![],
        );
        let mut command = cmd();
        command.args(["/d", "/c", "ping -n 120 127.0.0.1 >nul"]);
        let mut child = vis_guest::native::Launcher::spawn(
            &launcher,
            command,
            LaunchPurpose::Version,
            LaunchStdio::default(),
        )
        .unwrap();
        let started = Instant::now();
        child.signal(StopScope::Tree, true).unwrap();
        child.wait().unwrap();
        assert!(started.elapsed() < Duration::from_secs(30));
    }

    #[test]
    fn the_shell_reads_outside_the_session_root_when_the_jail_is_off() {
        let (root, outside) = (directory("off-shell"), directory("off-shell-outside"));
        fs::write(outside.join("note.txt"), "outside").unwrap();
        let shell = crate::native::HostShell {
            scope: off_scope(&root),
            authority: Arc::new(TestPolicy(false)),
            environment: Box::new(UserEnv),
        };
        let caller = Caller {
            session: "s".into(),
            namespace: crate::Namespace("ns".into()),
            call: None,
        };
        let request = ShellRequest {
            mode: crate::ShellMode::Script,
            door: ShellDoor::Sandbox,
            id: "1".into(),
            command: format!("Get-Content '{}'", outside.join("note.txt").display()),
            cwd: crate::PathGrant {
                path: root.to_string_lossy().into_owned(),
                display: String::new(),
            },
            environment: crate::ShellEnvironment::Inherit,
            session: crate::ShellSession::Default,
            env: serde_json::Map::new(),
            allow_read_write: Vec::new(),
            tty: false,
            stdin: None,
            stdin_open: false,
            args: Vec::new(),
            timeout_ms: None,
            launch_ops: Vec::new(),
            pass_fds: Vec::new(),
        };
        let log = root.join("shell.log");
        let mut child = crate::native::Launcher::launch(
            &shell,
            &caller,
            &request,
            crate::native::Output::create(&log).unwrap(),
        )
        .unwrap();
        assert!(child.child.wait().unwrap().success());
        let out = fs::read_to_string(&log).unwrap();
        assert!(out.contains("outside"), "{out}");
    }
}
