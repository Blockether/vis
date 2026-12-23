//! Bind the Windows copy-in provider without translating a live-path policy.

mod ffi;
mod stream;
#[cfg(test)]
mod tests;

pub use stream::{WindowsProcess, WindowsStream};

use self::ffi::Symbols;
use std::{
    collections::BTreeMap,
    ffi::{CString, OsStr},
    fs::{self, File, OpenOptions},
    io::{self, Read, Write},
    marker::PhantomData,
    os::windows::{
        fs::MetadataExt,
        io::{AsRawHandle, BorrowedHandle},
    },
    path::{Component, Path, PathBuf, Prefix},
    process::Command,
    sync::Arc,
};
use vis_codec::etag::sha256_hex;

#[cfg(not(target_arch = "aarch64"))]
const DLL: (&str, &str) = (
    "visjail.dll",
    "b2912dce38c7b90956516070c9ac736bfe1751fd939a5aacf65a85be262fa037",
);
#[cfg(not(target_arch = "aarch64"))]
const HELPER: (&str, &str) = (
    "visjail-ui.exe",
    "f4e5938f4303c283a20667e52eaac988146016cc7a9167fe61c7eaa6680c4a01",
);
#[cfg(target_arch = "aarch64")]
const DLL: (&str, &str) = (
    "visjail.dll",
    "8ce67675927342a397654b61c8ec911425de5b4b2a1eeb24478cd2a0544d8bae",
);
#[cfg(target_arch = "aarch64")]
const HELPER: (&str, &str) = (
    "visjail-ui.exe",
    "abf0305af7b5ada423168cc6bf3ca0228c3269afec312cadb3166a287bf5ca35",
);
/// The release folder of the jail for this architecture.
const PLATFORM: &str = if cfg!(target_arch = "aarch64") {
    "windows-arm64"
} else {
    "windows-x64"
};
const MAX_LIBRARY: u64 = 8 * 1024 * 1024;
const ERROR_CAP: usize = 4096;
const REPARSE_POINT: u32 = 0x400;

#[derive(Debug)]
struct Library {
    symbols: Symbols,
    // Drop the DLL reference before deleting its staged files.
    _dir: LibraryDir,
}

#[derive(Debug)]
struct LibraryDir(PathBuf);

impl Drop for LibraryDir {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

/// The private Windows work folder. It supports copy-in and explicit project
/// grants, with no network.
/// Close the context before collecting output or removing its retained tree.
///
/// The state is in the type. A `WindowsJail<Preparing>` takes grants and copies. `seal` gives a
/// `WindowsJail<Sealed>`, which only spawns. Thus a grant or a copy after the first spawn does not
/// compile.
///
/// ```no_run
/// use vis_guest::jail::{Sealed, WindowsJail};
/// fn ready(mut jail: WindowsJail, root: &std::path::Path) -> std::io::Result<WindowsJail<Sealed>> {
///     jail.grant_project_root(root)?;
///     jail.seal()
/// }
/// ```
///
/// ```compile_fail,E0599
/// use vis_guest::jail::{Sealed, WindowsJail};
/// fn late(mut jail: WindowsJail<Sealed>, root: &std::path::Path) -> std::io::Result<()> {
///     jail.grant_project_root(root)
/// }
/// ```
#[derive(Debug)]
pub struct WindowsJail<State = Preparing> {
    inner: Context,
    state: PhantomData<State>,
}

/// The jail takes project grants and application copies. No process runs yet.
#[derive(Debug)]
pub struct Preparing;

/// The grants and the application copy are fixed. The jail only spawns.
#[derive(Debug)]
pub struct Sealed;

/// The native context. Drop closes it in each state.
#[derive(Debug)]
struct Context {
    lib: Arc<Library>,
    directory: PathBuf,
    context: i32,
    /// The gateway proxy port that each spawn reaches through the relay; 0 for none.
    proxy_port: i32,
    failed: bool,
    closed: bool,
}

/// Windows streams are separate by default. ConPTY always combines output.
#[derive(Clone, Copy, Debug, Default)]
pub enum WindowsStdio {
    #[default]
    Pipes,
    Merged,
    Terminal {
        rows: u16,
        columns: u16,
    },
}

impl WindowsJail<Preparing> {
    /// Both members of the pinned Windows archive must match their digests.
    /// `parent` must be a local, host-owned directory inaccessible to guests.
    pub fn load(resources: &Path, parent: &Path) -> io::Result<Self> {
        let available = || -> io::Result<Library> {
            // A verbatim path does not convert `/`, so join each part.
            let resources = resources.join("vis-jail").join("prebuilds").join(PLATFORM);
            let dll = verified(&resources, DLL)?;
            let helper = verified(&resources, HELPER)?;
            // Wine can export LPAC calls as aborting stubs. It is not a Windows
            // kernel, even when it reports a Windows version with AppContainer.
            if ffi::is_wine() {
                return Err(io::Error::new(
                    io::ErrorKind::Unsupported,
                    "Wine does not enforce AppContainer isolation",
                ));
            }
            let dir = LibraryDir(private_directory(parent, "visjail-lib")?);
            for (name, bytes) in [(DLL.0, dll), (HELPER.0, helper)] {
                OpenOptions::new()
                    .create_new(true)
                    .write(true)
                    .open(dir.0.join(name))?
                    .write_all(&bytes)?;
            }
            let symbols = Symbols::load(&dir.0.join(DLL.0))?;
            Ok(Library { symbols, _dir: dir })
        };
        let lib = Arc::new(available().map_err(|error| {
            io::Error::new(error.kind(), format!("Windows jail unavailable: {error}"))
        })?);
        let directory = private_directory(parent, "visjail")?;
        let context = (|| {
            let path = c_string(directory.as_os_str())?;
            let mut error = [0; ERROR_CAP];
            // SAFETY: path is a UTF-8 C string. The buffer has the given capacity.
            let context = unsafe {
                (lib.symbols.create)(path.as_ptr(), error.as_mut_ptr().cast(), ERROR_CAP as i32)
            };
            if context <= 0 {
                return Err(native_failure("Windows jail create failed", &error));
            }
            Ok(context)
        })()
        .inspect_err(|_| {
            let _ = fs::remove_dir(&directory);
        })?;
        Ok(Self {
            inner: Context {
                lib,
                directory,
                context,
                proxy_port: 0,
                failed: false,
                closed: false,
            },
            state: PhantomData,
        })
    }

    /// Add one approved writable project root before the first spawn.
    /// Close this context to remove its native access grants.
    pub fn grant_project_root(&mut self, directory: &Path) -> io::Result<()> {
        self.grant(directory, true)
    }

    /// Add one approved read-only root before the first spawn.
    pub fn grant_read_root(&mut self, directory: &Path) -> io::Result<()> {
        self.grant(directory, false)
    }

    fn grant(&mut self, directory: &Path, write: bool) -> io::Result<()> {
        self.inner.require_open()?;
        let result = (|| {
            if !directory.is_absolute() {
                return Err(invalid("Project root must be an absolute Windows path"));
            }
            let directory = c_string(local_path(directory)?.as_os_str())?;
            let mut error = [0; ERROR_CAP];
            // SAFETY: the context is open. The path is a NUL-terminated UTF-8
            // string and the error buffer has the given capacity.
            let status = unsafe {
                (self.inner.lib.symbols.grant)(
                    self.inner.context,
                    directory.as_ptr(),
                    i32::from(write),
                    error.as_mut_ptr().cast(),
                    ERROR_CAP as i32,
                )
            };
            if status != 0 {
                return Err(native_failure("Windows jail grant failed", &error));
            }
            Ok(())
        })();
        if result.is_err() {
            self.inner.failed = true;
        }
        result
    }

    /// Copy one immutable local input. The provider performs handle-based checks.
    /// A native failure may leave partial files and poisons this context.
    pub fn stage(&mut self, source: &Path, destination: &str) -> io::Result<PathBuf> {
        self.inner.require_open()?;
        relative_path(destination)?;
        let path = self.application_directory().join(destination);
        let destination = CString::new(destination.replace('/', "\\")).map_err(io::Error::other)?;
        let source = c_string(local_path(source)?.as_os_str())?;
        let mut error = [0; ERROR_CAP];
        // SAFETY: the live context and both strings belong to this call. The
        // buffer has ERROR_CAP writable bytes.
        let status = unsafe {
            (self.inner.lib.symbols.stage)(
                self.inner.context,
                source.as_ptr(),
                destination.as_ptr(),
                error.as_mut_ptr().cast(),
                ERROR_CAP as i32,
            )
        };
        if status != 0 {
            self.inner.failed = true;
            return Err(native_failure("Windows jail stage failed", &error));
        }
        Ok(path)
    }

    /// Fix the grants and the application copy. Only a sealed jail spawns.
    /// A failure drops the jail, and the drop closes it.
    pub fn seal(mut self) -> io::Result<WindowsJail<Sealed>> {
        self.inner.require_open()?;
        let mut error = [0; ERROR_CAP];
        // SAFETY: the context is open. The buffer has the given capacity.
        let status = unsafe {
            (self.inner.lib.symbols.seal)(
                self.inner.context,
                error.as_mut_ptr().cast(),
                ERROR_CAP as i32,
            )
        };
        if status != 0 {
            self.inner.failed = true;
            return Err(native_failure("Windows jail seal failed", &error));
        }
        Ok(WindowsJail {
            inner: self.inner,
            state: PhantomData,
        })
    }
}

impl WindowsJail<Sealed> {
    /// Send each later spawn's network through the gateway proxy on `port`.
    /// The provider starts a relay in the container and rewrites the proxy
    /// address in the environment. Direct network stays closed.
    pub fn route_proxy(&mut self, port: u16) {
        self.inner.proxy_port = i32::from(port);
    }
}

impl<State> WindowsJail<State> {
    pub fn directory(&self) -> &Path {
        &self.inner.directory
    }
    pub fn application_directory(&self) -> PathBuf {
        self.inner.directory.join("app")
    }
    pub fn work_directory(&self) -> PathBuf {
        self.inner.directory.join("work")
    }

    /// Terminate and reap descendants, close streams and remove the private
    /// profile. Leave app, work and tmp on disk for the host to inspect.
    pub fn close(&mut self) -> io::Result<()> {
        self.inner.close()
    }
}

impl WindowsJail<Sealed> {
    /// Launch with only the command's explicit environment and the provider's
    /// required overrides. Use a relative cwd under work or an absolute path
    /// the provider permits under a project grant or the private work folder.
    /// The provider checks the executable against allowed locations. The `Command`
    /// only carries data; its stdio or inheritance settings do not take effect.
    pub fn spawn(&mut self, command: &Command, stdio: WindowsStdio) -> io::Result<WindowsProcess> {
        self.spawn_with(command, stdio, &[], &[])
    }

    /// Spawn with launch steps and handles through ABI 2. A step is
    /// `(kind, target, value, hard)` of `visjail_launch_op`. A handle pair is
    /// a gateway handle and the handle value the child must see; the provider
    /// refuses a value it cannot give. The handles stay open through the call.
    /// Without steps or handles this is [`Self::spawn`] and also works on ABI 1.
    pub fn spawn_with(
        &mut self,
        command: &Command,
        stdio: WindowsStdio,
        steps: &[(i32, i32, i64, i64)],
        handles: &[(BorrowedHandle<'_>, i32)],
    ) -> io::Result<WindowsProcess> {
        self.inner.require_open()?;
        let launch = if steps.is_empty() && handles.is_empty() {
            None
        } else if self.inner.lib.symbols.spawn_v2.is_none() {
            return Err(io::Error::new(
                io::ErrorKind::Unsupported,
                "The Windows jail provider is ABI 1; launch_ops and pass_fds need ABI 2.",
            ));
        } else {
            Some(launch_arrays(steps, handles)?)
        };
        let program = Path::new(command.get_program());
        if !program.is_absolute() {
            return Err(invalid("Windows jail executable must be an absolute path"));
        }
        let program = local_path(program)?;
        let cwd = working_directory(self.work_directory(), command.get_current_dir())?;
        let (mode, rows, columns) = stdio_mode(stdio)?;
        let request = SpawnRequest {
            args: blob(std::iter::once(program.as_os_str()).chain(command.get_args()))?,
            env: environment(command)?,
            cwd: c_string(cwd.as_os_str())?,
            profile: CString::new(format!("windows:{}", self.inner.context))
                .map_err(io::Error::other)?,
            mode,
            rows,
            columns,
        };
        let result = self.spawn_native(&request, launch.as_ref())?;
        WindowsProcess::new(Arc::clone(&self.inner.lib), result)
    }

    /// Call `visjail_spawn`, or `visjail_spawn_v2` when there are launch steps
    /// or handles, and return its four result integers.
    fn spawn_native(
        &self,
        request: &SpawnRequest,
        launch: Option<&(Vec<ffi::LaunchOp>, Vec<ffi::PassFd>)>,
    ) -> io::Result<[i32; 4]> {
        let args_len = i32::try_from(request.args.len()).map_err(io::Error::other)?;
        let env_len = i32::try_from(request.env.len()).map_err(io::Error::other)?;
        let error_cap = i32::try_from(ERROR_CAP).map_err(io::Error::other)?;
        let mut result = [-1; 4];
        let mut error = [0; ERROR_CAP];
        let v2 = launch.zip(self.inner.lib.symbols.spawn_v2);
        let status = if let Some(((ops, fds), spawn_v2)) = v2 {
            let op_count = i32::try_from(ops.len()).map_err(io::Error::other)?;
            let fd_count = i32::try_from(fds.len()).map_err(io::Error::other)?;
            // SAFETY: as below; the step and handle arrays live through the
            // call and match the pinned visjail.h layouts.
            unsafe {
                spawn_v2(
                    request.args.as_ptr().cast(),
                    args_len,
                    request.env.as_ptr().cast(),
                    env_len,
                    request.cwd.as_ptr(),
                    request.profile.as_ptr(),
                    4 | request.mode,
                    request.rows,
                    request.columns,
                    self.inner.proxy_port,
                    0,
                    ops.as_ptr(),
                    op_count,
                    fds.as_ptr(),
                    fd_count,
                    result.as_mut_ptr(),
                    error.as_mut_ptr().cast(),
                    error_cap,
                )
            }
        } else {
            // SAFETY: strings and NUL-delimited blobs live through the call. The
            // result contains four integers. Require CONFINED; only the proxy port, no inbound port.
            unsafe {
                (self.inner.lib.symbols.spawn)(
                    request.args.as_ptr().cast(),
                    args_len,
                    request.env.as_ptr().cast(),
                    env_len,
                    request.cwd.as_ptr(),
                    request.profile.as_ptr(),
                    4 | request.mode,
                    request.rows,
                    request.columns,
                    self.inner.proxy_port,
                    0,
                    result.as_mut_ptr(),
                    error.as_mut_ptr().cast(),
                    error_cap,
                )
            }
        };
        if status != 0 {
            return Err(native_failure("Could not spawn confined process", &error));
        }
        Ok(result)
    }

    /// Run PowerShell 7 in this jail with no profiles or interactive prompts.
    /// Windows PowerShell 5.1 from System32 does not start in the jail.
    /// Apply any approved project grants before calling this method.
    pub fn spawn_powershell(
        &mut self,
        script: &str,
        cwd: &Path,
        stdio: WindowsStdio,
    ) -> io::Result<WindowsProcess> {
        let programs = std::env::var_os("ProgramFiles")
            .map_or_else(|| PathBuf::from(r"C:\Program Files"), PathBuf::from);
        let program = programs.join(r"PowerShell\7\pwsh.exe");
        // The jail cannot list the ancestors of cwd, so PowerShell cannot
        // resolve it. A drive that has cwd as its root keeps relative paths.
        let script = format!(
            "$null = New-PSDrive -Name VIS -PSProvider FileSystem -Root ([Environment]::CurrentDirectory) -Scope Global\n\
             Set-Location VIS:\\\n{script}"
        );
        let mut command = Command::new(program);
        command
            .args(["-NoProfile", "-NonInteractive", "-Command", &script])
            .current_dir(cwd);
        self.spawn(&command, stdio)
    }
}

impl Context {
    fn require_open(&self) -> io::Result<()> {
        if self.closed {
            return Err(io::Error::other("Windows jail is closed"));
        }
        if self.failed {
            return Err(io::Error::other(
                "Windows jail preparation failed; close this context",
            ));
        }
        Ok(())
    }

    fn close(&mut self) -> io::Result<()> {
        if !self.closed {
            self.failed = true;
            // SAFETY: the context remains owned until native destroy succeeds.
            let status = unsafe { (self.lib.symbols.destroy)(self.context) };
            if status != 0 {
                return Err(io::Error::other(format!(
                    "Could not close Windows jail (status {status})"
                )));
            }
            self.closed = true;
        }
        Ok(())
    }
}

impl Drop for Context {
    fn drop(&mut self) {
        if self.close().is_err() {
            // A failed native destroy can still own jobs or a ConPTY thread.
            // Keep the module live until the host exits.
            #[expect(
                clippy::mem_forget,
                reason = "the native library can still run jail code after a failed close"
            )]
            std::mem::forget(Arc::clone(&self.lib));
        }
    }
}

fn private_directory(parent: &Path, prefix: &str) -> io::Result<PathBuf> {
    let parent = local_path(parent)?;
    if !matches!(parent.components().next(), Some(Component::Prefix(prefix))
        if matches!(prefix.kind(), Prefix::Disk(letter) | Prefix::VerbatimDisk(letter) if ffi::fixed_drive(letter)))
    {
        return Err(invalid(
            "Expected a local Windows jail parent on a fixed drive",
        ));
    }
    for component in parent
        .ancestors()
        .filter(|path| !path.as_os_str().is_empty())
    {
        let meta = fs::symlink_metadata(component)?;
        if !meta.is_dir() || meta.file_attributes() & REPARSE_POINT != 0 {
            return Err(invalid(
                "Expected a local Windows jail parent without reparse points",
            ));
        }
    }
    let path = parent.join(format!("{prefix}-{:016x}", ffi::random_name()?));
    fs::create_dir(&path)?;
    Ok(path)
}

fn working_directory(work: PathBuf, cwd: Option<&Path>) -> io::Result<PathBuf> {
    let Some(cwd) = cwd.filter(|path| !path.as_os_str().is_empty()) else {
        return Ok(work);
    };
    if cwd.is_absolute() {
        // The provider checks the absolute path and any grants before spawn.
        return local_path(cwd);
    }
    relative_path(utf8(cwd.as_os_str())?)?;
    Ok(work.join(cwd))
}

// std::fs::canonicalize emits a verbatim disk prefix. The ABI uses normal
// drive paths and refuses UNC, DOS devices, and paths on network drives.
fn local_path(path: &Path) -> io::Result<PathBuf> {
    let path = std::path::absolute(path)?;
    if let Some(Component::Prefix(prefix)) = path.components().next()
        && matches!(prefix.kind(), Prefix::VerbatimDisk(_))
    {
        let value = utf8(path.as_os_str())?;
        return Ok(PathBuf::from(value.strip_prefix(r"\\?\").unwrap_or(value)));
    }
    Ok(path)
}

fn verified(resources: &Path, (name, expected): (&str, &str)) -> io::Result<Vec<u8>> {
    let path = resources.join(name);
    let meta = fs::symlink_metadata(&path)?;
    if !meta.is_file() || meta.file_attributes() & REPARSE_POINT != 0 {
        return Err(invalid("Expected a regular Windows jail resource"));
    }
    let sidecar = resources.join(format!("{name}.sha256"));
    let mut digest = String::new();
    File::open(sidecar)?.take(128).read_to_string(&mut digest)?;
    if digest.trim() != expected {
        return Err(invalid(
            "Windows jail resource sidecar does not match the pin",
        ));
    }
    let mut bytes = Vec::new();
    File::open(path)?
        .take(MAX_LIBRARY + 1)
        .read_to_end(&mut bytes)?;
    if bytes.len() as u64 > MAX_LIBRARY || sha256_hex(&bytes) != expected {
        return Err(invalid(
            "Windows jail resource SHA-256 does not match the pin",
        ));
    }
    Ok(bytes)
}

fn relative_path(value: &str) -> io::Result<()> {
    for part in value.split(['/', '\\']) {
        let stem = part
            .split('.')
            .next()
            .unwrap_or_default()
            .to_ascii_uppercase();
        let device = matches!(stem.as_str(), "CON" | "PRN" | "AUX" | "NUL")
            || stem
                .strip_prefix("COM")
                .or_else(|| stem.strip_prefix("LPT"))
                .is_some_and(|suffix| {
                    matches!(
                        suffix,
                        "1" | "2" | "3" | "4" | "5" | "6" | "7" | "8" | "9" | "¹" | "²" | "³"
                    )
                });
        if part.is_empty()
            || part.ends_with(['.', ' '])
            || device
            || part.chars().any(|c| c < ' ' || ":*?\"<>|".contains(c))
        {
            return Err(invalid("Expected an unambiguous relative Windows path"));
        }
    }
    Ok(())
}

fn utf8(value: &OsStr) -> io::Result<&str> {
    value
        .to_str()
        .filter(|value| !value.contains('\0'))
        .ok_or_else(|| invalid("Windows jail argument must be UTF-8 and contain no NUL"))
}

/// One spawn in the shape of `visjail_spawn`: NUL-delimited args and env, cwd,
/// profile, stdio mode and terminal size.
struct SpawnRequest {
    args: Vec<u8>,
    env: Vec<u8>,
    cwd: CString,
    profile: CString,
    mode: i32,
    rows: i32,
    columns: i32,
}

/// Launch steps and handle maps in the `visjail.h` layouts.
fn launch_arrays(
    steps: &[(i32, i32, i64, i64)],
    handles: &[(BorrowedHandle<'_>, i32)],
) -> io::Result<(Vec<ffi::LaunchOp>, Vec<ffi::PassFd>)> {
    let ops = steps
        .iter()
        .map(|&(kind, target, value, hard)| ffi::LaunchOp {
            kind,
            target,
            value,
            hard,
        })
        .collect();
    let fds = handles
        .iter()
        .map(|(source, target)| {
            let source = i32::try_from(source.as_raw_handle() as isize)
                .map_err(|_| invalid("A passed handle value does not fit the jail ABI"))?;
            Ok(ffi::PassFd {
                source,
                target: *target,
            })
        })
        .collect::<io::Result<Vec<_>>>()?;
    Ok((ops, fds))
}

/// The provider's stdio mode, rows and columns for `stdio`.
fn stdio_mode(stdio: WindowsStdio) -> io::Result<(i32, i32, i32)> {
    match stdio {
        WindowsStdio::Pipes => Ok((0, 0, 0)),
        WindowsStdio::Merged => Ok((2, 0, 0)),
        WindowsStdio::Terminal { rows, columns }
            if (1..=32767).contains(&rows) && (1..=32767).contains(&columns) =>
        {
            Ok((1, i32::from(rows), i32::from(columns)))
        }
        WindowsStdio::Terminal { .. } => Err(invalid(
            "ConPTY rows and columns must be between 1 and 32767",
        )),
    }
}

fn c_string(value: &OsStr) -> io::Result<CString> {
    CString::new(utf8(value)?).map_err(io::Error::other)
}

fn blob<'a>(items: impl IntoIterator<Item = &'a OsStr>) -> io::Result<Vec<u8>> {
    let mut out = Vec::new();
    for item in items {
        out.extend_from_slice(utf8(item)?.as_bytes());
        out.push(0);
    }
    if out.is_empty() {
        out.push(0);
    }
    Ok(out)
}

fn environment(command: &Command) -> io::Result<Vec<u8>> {
    let mut pairs = BTreeMap::new();
    for (name, value) in command.get_envs() {
        let Some(value) = value else { continue };
        let name = utf8(name)?;
        let value = utf8(value)?;
        if name.is_empty()
            || name.contains('=')
            || pairs
                .insert(name.to_uppercase(), format!("{name}={value}"))
                .is_some()
        {
            return Err(invalid(
                "Environment names must be nonempty, unique ignoring case and contain no =",
            ));
        }
    }
    blob(pairs.values().map(OsStr::new))
}

fn native_failure(prefix: &str, error: &[u8]) -> io::Error {
    let end = error
        .iter()
        .position(|byte| *byte == 0)
        .unwrap_or(error.len());
    io::Error::other(format!(
        "{prefix}: {}",
        String::from_utf8_lossy(&error[..end])
    ))
}

fn invalid(message: &'static str) -> io::Error {
    io::Error::new(io::ErrorKind::InvalidInput, message)
}
