//! Load the pinned jail C ABI from a verified staged resource.

use crate::native::blocked_env;
use serde::Deserialize;
use std::{
    collections::HashSet,
    ffi::{CStr, CString, c_char, c_int, c_void},
    fmt,
    fs::{self, File},
    io::{self, Read, Write},
    os::{
        fd::FromRawFd,
        unix::{ffi::OsStrExt, fs::OpenOptionsExt},
    },
    path::{Path, PathBuf},
    process::Command,
    ptr::NonNull,
    sync::{Arc, Mutex, PoisonError},
};
use vis_codec::etag::sha256_hex;
use vis_policy::{LaunchOp, Profile};

pub const RELEASE_TAG: &str = "v0.5.1";
pub const RELEASE_COMMIT: &str = "ded1472d7313edd7ce14504c9811f4af4e3ee361";
#[cfg(target_os = "macos")]
const LIBRARY: &str = "libvisjail.dylib";
#[cfg(target_os = "linux")]
const LIBRARY: &str = "libvisjail.so";
const MAX_LIBRARY: u64 = 8 * 1024 * 1024;
const CONFINED: c_int = 4;
const PTY: c_int = 1;
const MAX_LAUNCH: usize = 64;

#[cfg(all(target_os = "macos", target_arch = "aarch64"))]
const PLATFORM: (&str, &str) = (
    "darwin-arm64",
    "8978b629c2287e8bf8ed15281dbfdbd11e42642504e293efbb0e2fea0cc9a550",
);
#[cfg(all(target_os = "macos", target_arch = "x86_64"))]
const PLATFORM: (&str, &str) = (
    "darwin-x64",
    "f9126c39d74d79f2067317eab50f0dd7122440836d1723e0ea8168a44bf9b738",
);

#[cfg(all(target_os = "linux", target_arch = "aarch64"))]
const PLATFORM: (&str, &str) = (
    "linux-arm64",
    "4824abae3a259af43befb4f4e453886dd03028d4b55f315e666dfed0ef6ad55d",
);
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
const PLATFORM: (&str, &str) = (
    "linux-x64",
    "1546fa4f5f0da096bffff8d8b7dd8e2f4c31b757cd0b60b00692132a7067bb90",
);

#[derive(Default)]
pub(super) struct LaunchPolicy {
    pub confined: bool,
    pub explicit_env: bool,
    pub profile: Option<CString>,
    pub prefix: Vec<std::ffi::OsString>,
    pub proxy_port: u16,
    pub inbound_port: u16,
    pub ops: Vec<RawOp>,
    pub fds: Vec<RawFd>,
    #[cfg(target_os = "linux")]
    pub(super) mode: LaunchMode,
}

#[cfg(target_os = "linux")]
#[derive(Default)]
pub(super) enum LaunchMode {
    #[default]
    Namespace,
    Principal,
    Leaf,
}

/// `visjail_launch_op` from ABI 2.
#[repr(C)]
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(super) struct RawOp {
    kind: c_int,
    target: c_int,
    value: i64,
    hard: i64,
}

/// `visjail_fd` from ABI 2.
#[repr(C)]
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(super) struct RawFd {
    source_fd: c_int,
    target_fd: c_int,
}

impl LaunchPolicy {
    /// Copy the profile's launch steps and inherited descriptors. The jail checks the values.
    pub(super) fn with_launch(mut self, profile: &Profile) -> io::Result<Self> {
        if profile.launch_ops.len() > MAX_LAUNCH || profile.pass_fds.len() > MAX_LAUNCH {
            return Err(invalid(
                "The jail takes at most 64 launch steps and 64 descriptors",
            ));
        }
        let limit = |v: u64| i64::try_from(v).map_err(|_| invalid("Resource limit is too large"));
        self.ops = profile
            .launch_ops
            .iter()
            .map(|op| {
                let (kind, target, value, hard) = match *op {
                    LaunchOp::SetPgid => (1, 0, 0, 0),
                    LaunchOp::Umask(mask) => (2, 0, i64::from(mask), 0),
                    LaunchOp::SetRlimit {
                        resource,
                        soft,
                        hard,
                    } => (3, resource, limit(soft)?, limit(hard)?),
                    LaunchOp::ResetSignal(signal) => (4, signal, 0, 0),
                    LaunchOp::Nice(step) => (5, 0, i64::from(step), 0),
                };
                Ok(RawOp {
                    kind,
                    target,
                    value,
                    hard,
                })
            })
            .collect::<io::Result<_>>()?;
        self.fds = profile
            .pass_fds
            .iter()
            .map(|fd| RawFd {
                source_fd: fd.source,
                target_fd: fd.target,
            })
            .collect();
        Ok(self)
    }

    #[cfg(target_os = "linux")]
    pub(super) fn report_to(&mut self, writer: c_int) -> io::Result<()> {
        if !self.confined
            || self.needs_v2()
            || self.profile.is_some()
            || self.proxy_port != 0
            || self.inbound_port != 0
        {
            return Err(invalid("Background programs require a dedicated namespace"));
        }
        self.fds.push(RawFd {
            source_fd: writer,
            target_fd: 3,
        });
        self.mode = LaunchMode::Principal;
        Ok(())
    }

    fn needs_v2(&self) -> bool {
        #[cfg(target_os = "linux")]
        if matches!(self.mode, LaunchMode::Leaf) {
            return true;
        }
        !self.ops.is_empty() || !self.fds.is_empty()
    }
}

type AbiVersion = unsafe extern "C" fn() -> c_int;
type Capabilities = unsafe extern "C" fn() -> *const c_char;
type Spawn = unsafe extern "C" fn(
    *const c_char,
    c_int,
    *const c_char,
    c_int,
    *const c_char,
    *const c_char,
    c_int,
    c_int,
    c_int,
    c_int,
    c_int,
    *mut c_int,
    *mut c_char,
    c_int,
) -> c_int;
type SpawnV2 = unsafe extern "C" fn(
    *const c_char,
    c_int,
    *const c_char,
    c_int,
    *const c_char,
    *const c_char,
    c_int,
    c_int,
    c_int,
    c_int,
    c_int,
    *const RawOp,
    c_int,
    *const RawFd,
    c_int,
    *mut c_int,
    *mut c_char,
    c_int,
) -> c_int;
#[cfg(target_os = "macos")]
type EndConfined = unsafe extern "C" fn(*const c_char) -> c_int;

#[derive(Clone, Debug)]
pub struct Jail(Arc<Symbols>);

impl Jail {
    /// `resources` contains `vis-jail/prebuilds/<platform>/` from the Vis build.
    /// A sidecar is not a trust root: it must match the pinned library hash.
    /// Stage the verified bytes in a private host directory before loading.
    /// A process loads the library once: the pinned hash allows one set of bytes, and
    /// macOS checks the signature of each new copy while the caller waits.
    pub fn load(resources: &Path, scratch: &Path) -> io::Result<Self> {
        static LOADED: Mutex<Option<Jail>> = Mutex::new(None);
        #[cfg(target_os = "linux")]
        if fs::read_to_string("/proc/sys/kernel/osrelease").is_ok_and(|r| {
            let r = r.to_ascii_lowercase();
            r.contains("microsoft") && !r.contains("wsl2")
        }) {
            return Err(io::Error::new(
                io::ErrorKind::Unsupported,
                "WSL1 has no real Linux kernel namespaces; the jail needs WSL2",
            ));
        }
        let source = resources.join("vis-jail/prebuilds").join(PLATFORM.0);
        let sidecar = fs::File::open(source.join(format!("{LIBRARY}.sha256")))?;
        let mut stamp = String::new();
        sidecar.take(128).read_to_string(&mut stamp)?;
        if stamp.trim() != PLATFORM.1 {
            return Err(invalid("Unexpected jail library digest sidecar"));
        }
        let mut loaded = LOADED.lock().unwrap_or_else(PoisonError::into_inner);
        if let Some(jail) = &*loaded {
            return Ok(jail.clone());
        }
        let jail = Self::open(&source, scratch)?;
        *loaded = Some(jail.clone());
        Ok(jail)
    }

    fn open(source: &Path, scratch: &Path) -> io::Result<Self> {
        let mut bytes = Vec::new();
        fs::File::open(source.join(LIBRARY))?
            .take(MAX_LIBRARY + 1)
            .read_to_end(&mut bytes)?;
        let fits = u64::try_from(bytes.len()).is_ok_and(|len| len <= MAX_LIBRARY);
        if !fits || sha256_hex(&bytes) != PLATFORM.1 {
            return Err(invalid(
                "The process jail library does not match the pinned release",
            ));
        }
        let stage = Stage::new(scratch)?;
        fs::OpenOptions::new()
            .mode(0o500)
            .create_new(true)
            .write(true)
            .open(stage.0.join(LIBRARY))?
            .write_all(&bytes)?;
        let path = c_path(&stage.0.join(LIBRARY))?;
        // SAFETY: path is a terminated string identifying the verified library.
        let library =
            NonNull::new(unsafe { libc::dlopen(path.as_ptr(), libc::RTLD_LOCAL | libc::RTLD_NOW) })
                .ok_or_else(dl_error)?;
        let library = Library(library);
        // The mapping stays valid without its file.
        drop(stage);
        // SAFETY: initialization uses the signatures from the pinned ABI header.
        let version: AbiVersion = unsafe { library.symbol(c"visjail_abi_version")? };
        // SAFETY: the capabilities symbol has the signature of the pinned ABI header.
        let caps: Capabilities = unsafe { library.symbol(c"visjail_capabilities")? };
        // SAFETY: the version function takes no arguments and only returns a number.
        let v2 = has_spawn_v2(unsafe { version() })?;
        #[cfg(target_os = "linux")]
        if !v2 {
            return Err(invalid("Linux requires managed jail ABI 3"));
        }
        // SAFETY: the capabilities function takes no arguments; the null check follows.
        let json = unsafe { caps() };
        if json.is_null() {
            return Err(invalid("The process jail did not report capabilities"));
        }
        // SAFETY: this ABI owns a live terminated JSON string for the library lifetime.
        capabilities(unsafe { CStr::from_ptr(json) }.to_bytes())?;
        // SAFETY: the spawn symbol has the signature of the pinned ABI header.
        let spawn: Spawn = unsafe { library.symbol(c"visjail_spawn")? };
        let spawn_v2: Option<SpawnV2> = if v2 {
            // SAFETY: an ABI version with spawn v2 exports it with the header's signature.
            Some(unsafe { library.symbol(c"visjail_spawn_v2")? })
        } else {
            None
        };
        // SAFETY: the macOS library exports this symbol with the header's signature.
        #[cfg(target_os = "macos")]
        let end: EndConfined = unsafe { library.symbol(c"visjail_end_confined")? };
        Ok(Self(Arc::new(Symbols {
            spawn,
            spawn_v2,
            #[cfg(target_os = "linux")]
            // SAFETY: both signatures match the pinned Linux ABI header.
            wait_status: unsafe { library.symbol(c"visjail_wait_status")? },
            #[cfg(target_os = "linux")]
            // SAFETY: the managed kill symbol has the pinned ABI signature.
            kill: unsafe { library.symbol(c"visjail_kill")? },
            #[cfg(target_os = "macos")]
            end,
            _library: library,
        })))
    }

    pub(super) fn spawn(
        &self,
        command: &Command,
        policy: &LaunchPolicy,
        pty: bool,
    ) -> io::Result<Started> {
        self.spawn_checked(command, policy, pty, || Ok(()))
    }

    // Finish all fallible preparation before the authorization point. The
    // returned guard covers the native call, not the lifetime of the child.
    pub(super) fn spawn_checked<G>(
        &self,
        command: &Command,
        policy: &LaunchPolicy,
        pty: bool,
        authorize: impl FnOnce() -> io::Result<G>,
    ) -> io::Result<Started> {
        let program = Path::new(command.get_program());
        if !program.is_absolute() {
            return Err(invalid("The confined executable path must be absolute"));
        }
        let cwd = command
            .get_current_dir()
            .ok_or_else(|| invalid("The confined working directory is required"))?;
        if !cwd.is_absolute() {
            return Err(invalid("The confined working directory must be absolute"));
        }
        let cwd = c_path(cwd)?;
        let argv = blob(
            policy
                .prefix
                .iter()
                .map(|arg| arg.as_os_str())
                .chain(std::iter::once(program.as_os_str()))
                .chain(command.get_args())
                .map(|v| v.as_bytes()),
        )?;
        let env = child_env(command, policy.explicit_env);
        let env = blob(env.iter().map(Vec::as_slice))?;
        let mut result = [-1; 4];
        let mut error = [0u8; 4096];
        let profile = policy
            .profile
            .as_deref()
            .map_or(std::ptr::null(), CStr::as_ptr);
        let flags = (if policy.confined { CONFINED } else { 0 }) | if pty { PTY } else { 0 };
        #[cfg(target_os = "linux")]
        let flags = flags
            | match policy.mode {
                LaunchMode::Namespace => 0,
                LaunchMode::Principal => 8,
                LaunchMode::Leaf => 16,
            };
        let (rows, cols) = if pty { (40, 120) } else { (0, 0) };
        let argv_len = abi_len(&argv)?;
        let env_len = abi_len(&env)?;
        #[cfg(target_os = "linux")]
        ensure_reaper()?;
        let code = if policy.needs_v2() {
            let spawn_v2 = self.0.spawn_v2.ok_or_else(|| {
                io::Error::new(
                    io::ErrorKind::Unsupported,
                    "The process jail has no launch steps or descriptor passing; it needs C ABI 2",
                )
            })?;
            let ops =
                c_int::try_from(policy.ops.len()).map_err(|_| invalid("Too many launch steps"))?;
            let fds =
                c_int::try_from(policy.fds.len()).map_err(|_| invalid("Too many descriptors"))?;
            let _guard = authorize()?;
            // SAFETY: shapes, lengths and flags match ABI 2; op and fd arrays are
            // repr(C) and live for the call; the calls do not retain pointers.
            unsafe {
                spawn_v2(
                    argv.as_ptr().cast(),
                    argv_len,
                    env.as_ptr().cast(),
                    env_len,
                    cwd.as_ptr(),
                    profile,
                    flags,
                    rows,
                    cols,
                    policy.proxy_port.into(),
                    policy.inbound_port.into(),
                    policy.ops.as_ptr(),
                    ops,
                    policy.fds.as_ptr(),
                    fds,
                    result.as_mut_ptr(),
                    error.as_mut_ptr().cast(),
                    4096,
                )
            }
        } else {
            let _guard = authorize()?;
            // SAFETY: shapes, lengths and flags match ABI 1; the calls do not retain pointers.
            unsafe {
                (self.0.spawn)(
                    argv.as_ptr().cast(),
                    argv_len,
                    env.as_ptr().cast(),
                    env_len,
                    cwd.as_ptr(),
                    profile,
                    flags,
                    rows,
                    cols,
                    policy.proxy_port.into(),
                    policy.inbound_port.into(),
                    result.as_mut_ptr(),
                    error.as_mut_ptr().cast(),
                    4096,
                )
            }
        };
        if code != 0 {
            let message = error.split(|v| *v == 0).next().unwrap_or_default();
            return Err(io::Error::other(format!(
                "The process jail could not start the child: {}",
                String::from_utf8_lossy(message)
            )));
        }
        let [pid, input, output, diagnostic] = result;
        #[cfg(target_os = "linux")]
        let managed = Managed {
            jail: self.clone(),
            pid,
            live: true,
        };
        // SAFETY: a nonnegative descriptor names an owned stream. A PTY
        // can report the same master for both input and output.
        let stdout = unsafe { File::from_raw_fd(output) };
        let stdin = if input < 0 || input == output {
            None
        } else {
            Some(unsafe { File::from_raw_fd(input) })
        };
        let stderr = if diagnostic < 0 || diagnostic == input || diagnostic == output {
            None
        } else {
            Some(unsafe { File::from_raw_fd(diagnostic) })
        };
        Ok(Started {
            pid,
            #[cfg(target_os = "linux")]
            managed,
            stdin,
            stdout,
            stderr,
        })
    }

    #[cfg(target_os = "macos")]
    pub(super) fn end(&self, owner_service: &CStr) -> io::Result<u32> {
        // SAFETY: the owner service is terminated and the library is live.
        let result = unsafe { (self.0.end)(owner_service.as_ptr()) };
        u32::try_from(result).map_err(|_| io::Error::from_raw_os_error(-result))
    }
}

#[cfg(target_os = "linux")]
#[derive(Debug)]
pub(super) struct Managed {
    jail: Jail,
    pid: c_int,
    live: bool,
}
#[cfg(target_os = "linux")]
impl Managed {
    pub(super) fn wait(&mut self, nohang: bool) -> io::Result<Option<c_int>> {
        if !self.live {
            return Err(io::Error::from_raw_os_error(libc::ECHILD));
        }
        let mut status = 0;
        // SAFETY: this unique owner retains the spawning library and wait slot.
        let rc = unsafe { (self.jail.0.wait_status)(self.pid, nohang.into(), &mut status) };
        match rc {
            1 => {
                self.live = false;
                Ok(Some(status))
            }
            0 if nohang => Ok(None),
            n if n < 0 => {
                if n == -libc::ECHILD {
                    self.live = false;
                }
                Err(io::Error::from_raw_os_error(
                    n.checked_neg()
                        .ok_or_else(|| invalid("Invalid jail wait error"))?,
                ))
            }
            _ => Err(invalid("Invalid jail wait result")),
        }
    }
    pub(super) fn signal(&mut self, signal: c_int) -> io::Result<()> {
        if !self.live {
            return Ok(());
        }
        // SAFETY: exclusive access serializes signals with the consuming wait.
        let rc = unsafe { (self.jail.0.kill)(self.pid, signal) };
        if rc == -libc::ECHILD {
            self.live = false;
        }
        if rc == 0 || rc == -libc::ESRCH {
            Ok(())
        } else {
            Err(io::Error::from_raw_os_error(
                rc.checked_neg()
                    .ok_or_else(|| invalid("Invalid jail signal error"))?,
            ))
        }
    }
}
// Only failed or late kills reach this queue. Never release a wait slot to a raw PID caller.
#[cfg(target_os = "linux")]
static DEFERRED: Mutex<Vec<Managed>> = Mutex::new(Vec::new());
// Aggregate failed retry rounds. Never block the reaper on an output sink.
#[cfg(target_os = "linux")]
static RETRY_ERRORS: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);
#[cfg(target_os = "linux")]
impl Jail {
    pub fn cleanup_retry_errors() -> usize {
        RETRY_ERRORS.load(std::sync::atomic::Ordering::Relaxed)
    }
}
#[cfg(target_os = "linux")]
static WAKE: std::sync::Condvar = std::sync::Condvar::new();
#[cfg(target_os = "linux")]
fn reap_pending() {
    let mut pending = Vec::new();
    loop {
        {
            let mut queue = DEFERRED.lock().unwrap_or_else(PoisonError::into_inner);
            while pending.is_empty() && queue.is_empty() {
                queue = WAKE.wait(queue).unwrap_or_else(PoisonError::into_inner);
            }
            let mut batch = std::mem::take(&mut *queue);
            drop(queue);
            pending.append(&mut batch);
        }
        let mut failed = false;
        pending.retain_mut(|owner| {
            let sent = owner.signal(libc::SIGKILL);
            let result = owner.wait(true);
            failed |= sent.is_err() || result.is_err();
            owner.live
        });
        if failed {
            RETRY_ERRORS.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        }
        std::thread::sleep(std::time::Duration::from_millis(100));
    }
}

#[cfg(target_os = "linux")]
fn ensure_reaper() -> io::Result<()> {
    static REAPER: Mutex<Option<std::thread::JoinHandle<()>>> = Mutex::new(None);
    let mut reaper = REAPER
        .lock()
        .map_err(|_| invalid("Unavailable jail reaper"))?;
    if reaper.is_none() {
        let handle = std::thread::Builder::new()
            .name("jail-reap".into())
            .spawn(reap_pending)?;
        *reaper = Some(handle);
    }
    Ok(())
}
#[cfg(target_os = "linux")]
impl Managed {
    pub(super) fn retire(&mut self) {
        if !self.live {
            return;
        }
        let sent = self.signal(libc::SIGKILL).is_ok();
        let start = std::time::Instant::now();
        while self.live {
            match self.wait(true) {
                Ok(None) if sent && start.elapsed() < std::time::Duration::from_millis(250) => {
                    std::thread::sleep(std::time::Duration::from_millis(2))
                }
                _ => break,
            }
        }
        if self.live {
            let owner = Managed {
                jail: self.jail.clone(),
                pid: self.pid,
                live: true,
            };
            self.live = false;
            DEFERRED
                .lock()
                .unwrap_or_else(PoisonError::into_inner)
                .push(owner);
            WAKE.notify_one();
        }
    }
}
#[cfg(target_os = "linux")]
impl Drop for Managed {
    fn drop(&mut self) {
        self.retire();
    }
}

pub(super) struct Started {
    pub pid: libc::pid_t,
    #[cfg(target_os = "linux")]
    pub managed: Managed,
    pub stdin: Option<File>,
    pub stdout: File,
    pub stderr: Option<File>,
}

#[derive(Debug)]
struct Symbols {
    spawn: Spawn,
    spawn_v2: Option<SpawnV2>,
    #[cfg(target_os = "linux")]
    wait_status: unsafe extern "C" fn(c_int, c_int, *mut c_int) -> c_int,
    #[cfg(target_os = "linux")]
    kill: unsafe extern "C" fn(c_int, c_int) -> c_int,
    #[cfg(target_os = "macos")]
    end: EndConfined,
    _library: Library,
}

#[derive(Debug)]
struct Library(NonNull<c_void>);

// SAFETY: a live library is immutable and the pinned functions do not use shared mutable handles.
unsafe impl Sync for Library {}
// SAFETY: library ownership is not bound to the thread that loaded it.
unsafe impl Send for Library {}

impl Library {
    unsafe fn symbol<T: Copy>(&self, name: &CStr) -> io::Result<T> {
        // SAFETY: the loader handle is live and name has a terminal zero.
        let address = unsafe { libc::dlsym(self.0.as_ptr(), name.as_ptr()) };
        if address.is_null() {
            return Err(dl_error());
        }
        // SAFETY: the caller uses this only for known ABI functions with a matching signature.
        Ok(unsafe { std::mem::transmute_copy(&address) })
    }
}
impl Drop for Library {
    fn drop(&mut self) {
        // SAFETY: the last library owner drops the one dlopen reference.
        unsafe {
            libc::dlclose(self.0.as_ptr());
        }
    }
}

#[derive(Debug)]
struct Stage(PathBuf);
impl Stage {
    fn new(parent: &Path) -> io::Result<Self> {
        let mut template =
            c_path(&parent.canonicalize()?.join("vis-jail-XXXXXX"))?.into_bytes_with_nul();
        // SAFETY: the template is writable, terminated and ends in six X characters.
        if unsafe { libc::mkdtemp(template.as_mut_ptr().cast()) }.is_null() {
            return Err(io::Error::last_os_error());
        }
        template.pop();
        Ok(Self(PathBuf::from(std::ffi::OsStr::from_bytes(&template))))
    }
}
impl Drop for Stage {
    fn drop(&mut self) {
        let _ = fs::remove_file(self.0.join(LIBRARY));
        let _ = fs::remove_dir(&self.0);
    }
}

/// ABI 2 keeps `visjail_spawn` and adds `visjail_spawn_v2`.
fn has_spawn_v2(version: c_int) -> io::Result<bool> {
    match version {
        #[cfg(not(target_os = "linux"))]
        1 => Ok(false),
        #[cfg(not(target_os = "linux"))]
        2 => Ok(true),
        #[cfg(target_os = "linux")]
        3 => Ok(true),
        _ => Err(invalid("Unsupported process jail ABI for this platform")),
    }
}

pub(super) fn invalid(reason: &'static str) -> io::Error {
    io::Error::new(io::ErrorKind::InvalidInput, reason)
}

fn c_path(path: &Path) -> io::Result<CString> {
    CString::new(path.as_os_str().as_bytes()).map_err(|_| invalid("Jail path contains a zero byte"))
}

fn dl_error() -> io::Error {
    // SAFETY: dlerror returns a thread-local terminated diagnostic or null.
    let error = unsafe { libc::dlerror() };
    if error.is_null() {
        return io::Error::other("Could not load the process jail library");
    }
    let message = unsafe { CStr::from_ptr(error) }.to_string_lossy();
    io::Error::other(format!(
        "Could not load the process jail library: {message}"
    ))
}

fn blob<'a>(items: impl IntoIterator<Item = &'a [u8]>) -> io::Result<Vec<u8>> {
    let mut blob = Vec::new();
    for item in items {
        if item.contains(&0) || std::str::from_utf8(item).is_err() {
            return Err(invalid(
                "Jail argument is not UTF-8 or contains a zero byte",
            ));
        }
        blob.extend_from_slice(item);
        blob.push(0);
    }
    if blob.is_empty() {
        blob.push(0);
    }
    Ok(blob)
}

fn abi_len(bytes: &[u8]) -> io::Result<c_int> {
    c_int::try_from(bytes.len()).map_err(|_| invalid("Jail argument list is too long"))
}

fn child_env(command: &Command, explicit_env: bool) -> Vec<Vec<u8>> {
    // Command only exposes explicit assignments. Do not copy ambient values.
    let mut env = Vec::new();
    let mut assigned = HashSet::new();
    for (name, value) in command.get_envs() {
        let key = name.as_bytes();
        if blocked_env(key) {
            continue;
        }
        if !explicit_env {
            assigned.insert(key.to_ascii_uppercase());
        }
        if let Some(value) = value {
            env.push([key, b"=", value.as_bytes()].concat());
        }
    }
    if explicit_env {
        return env;
    }
    for (key, value) in [
        ("npm_config_yes", "false"),
        ("GIT_TERMINAL_PROMPT", "0"),
        ("GH_PROMPT_DISABLED", "1"),
        ("PIP_NO_INPUT", "1"),
    ] {
        if !assigned.contains(&key.as_bytes().to_ascii_uppercase()) {
            env.push(format!("{key}={value}").into_bytes());
        }
    }
    env
}

fn capabilities(json: &[u8]) -> io::Result<()> {
    #[derive(Deserialize)]
    struct Caps {
        platform: String,
        profile: String,
        policy_fields: Vec<String>,
    }
    let caps: Caps = serde_json::from_slice(json).map_err(io::Error::other)?;
    let fields = caps
        .policy_fields
        .iter()
        .map(String::as_str)
        .collect::<HashSet<_>>();
    #[cfg(target_os = "macos")]
    let (platform, required): (&str, &[&str]) = ("darwin", &["seatbelt_profile", "owner_mark"]);
    #[cfg(target_os = "linux")]
    let (platform, required): (&str, &[&str]) = (
        "linux",
        &[
            "namespace_argv",
            "namespace_leaf_no_tasks",
            "namespace_private_ipc",
            "exec_setup",
            "managed_wait",
            "background_status",
            "launch_ops",
            "pass_fds",
            "proxy_port",
            "inbound_port",
            "unconfined",
        ],
    );
    if caps.platform != platform
        || caps.profile != "live-path"
        || fields.len() != caps.policy_fields.len()
        || fields.iter().any(|f| f.trim().is_empty())
        || !required.iter().all(|f| fields.contains(f))
    {
        return Err(invalid(
            "The process jail cannot enforce the requested policy",
        ));
    }
    Ok(())
}

impl fmt::Display for Jail {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(out, "visjail {RELEASE_TAG} ({})", PLATFORM.0)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[cfg(target_os = "linux")]
    #[test]
    fn leaf_requires_an_explicit_namespace_capability() {
        let fields = [
            "namespace_argv",
            "namespace_leaf_no_tasks",
            "namespace_private_ipc",
            "exec_setup",
            "managed_wait",
            "background_status",
            "launch_ops",
            "pass_fds",
            "proxy_port",
            "inbound_port",
            "unconfined",
        ];
        for missing in [
            None,
            Some("namespace_leaf_no_tasks"),
            Some("namespace_private_ipc"),
        ] {
            let present = fields
                .into_iter()
                .filter(|field| Some(*field) != missing)
                .collect::<Vec<_>>();
            let caps = serde_json::json!({"platform":"linux","profile":"live-path","policy_fields":present});
            assert_eq!(
                capabilities(caps.to_string().as_bytes()).is_ok(),
                missing.is_none(),
                "{missing:?}"
            );
        }
    }

    #[cfg(target_os = "linux")]
    #[test]
    fn leaf_uses_v2_without_a_status_pipe() {
        let mut policy = LaunchPolicy {
            confined: true,
            explicit_env: true,
            mode: LaunchMode::Leaf,
            ..LaunchPolicy::default()
        };
        assert!(policy.needs_v2());
        assert!(policy.report_to(4).is_err());
        assert!(policy.fds.is_empty());
    }

    #[test]
    fn copies_only_reviewed_explicit_environment_and_applies_defaults() {
        let mut command = Command::new("/bin/sh");
        command
            .env("DYLD_INSERT_LIBRARIES", "discarded")
            .env("LoCpAtH", "discarded")
            .env("PERL5OPT", "discarded")
            .env("PIP_no_input", "custom")
            .env_remove("GH_PROMPT_DISABLED")
            .env("NODE_OPTIONS", "explicit")
            .env("VIS_TEST_ENV", "explicit");
        assert_eq!(
            child_env(&command, true)
                .into_iter()
                .collect::<HashSet<_>>(),
            [
                b"PIP_no_input=custom".to_vec(),
                b"NODE_OPTIONS=explicit".to_vec(),
                b"VIS_TEST_ENV=explicit".to_vec()
            ]
            .into_iter()
            .collect()
        );
        let env = child_env(&command, false);
        assert_eq!(
            env.into_iter().collect::<HashSet<_>>(),
            [
                b"PIP_no_input=custom".to_vec(),
                b"NODE_OPTIONS=explicit".to_vec(),
                b"VIS_TEST_ENV=explicit".to_vec(),
                b"GIT_TERMINAL_PROMPT=0".to_vec(),
                b"npm_config_yes=false".to_vec(),
            ]
            .into_iter()
            .collect()
        );
    }

    #[test]
    fn launch_ops_and_descriptors_match_the_c_abi() {
        use vis_policy::{LaunchOp, PassFd, Profile};
        let plain = LaunchPolicy::default()
            .with_launch(&Profile::default())
            .unwrap();
        assert!(!plain.needs_v2());
        let profile = Profile {
            launch_ops: vec![
                LaunchOp::SetPgid,
                LaunchOp::Umask(0o077),
                LaunchOp::SetRlimit {
                    resource: 4,
                    soft: 0,
                    hard: 10,
                },
                LaunchOp::ResetSignal(13),
                LaunchOp::Nice(5),
            ],
            pass_fds: vec![PassFd {
                source: 9,
                target: 3,
            }],
            ..Profile::default()
        };
        let launch = LaunchPolicy::default().with_launch(&profile).unwrap();
        assert!(launch.needs_v2());
        assert_eq!(
            launch.ops,
            [
                RawOp {
                    kind: 1,
                    target: 0,
                    value: 0,
                    hard: 0
                },
                RawOp {
                    kind: 2,
                    target: 0,
                    value: 0o077,
                    hard: 0
                },
                RawOp {
                    kind: 3,
                    target: 4,
                    value: 0,
                    hard: 10
                },
                RawOp {
                    kind: 4,
                    target: 13,
                    value: 0,
                    hard: 0
                },
                RawOp {
                    kind: 5,
                    target: 0,
                    value: 5,
                    hard: 0
                },
            ]
        );
        assert_eq!(
            launch.fds,
            [RawFd {
                source_fd: 9,
                target_fd: 3
            }]
        );
        let many = Profile {
            pass_fds: (3..68).map(|target| PassFd { source: 0, target }).collect(),
            ..Profile::default()
        };
        assert!(LaunchPolicy::default().with_launch(&many).is_err());
        let huge = Profile {
            launch_ops: vec![LaunchOp::SetRlimit {
                resource: 4,
                soft: 0,
                hard: u64::MAX,
            }],
            ..Profile::default()
        };
        assert!(LaunchPolicy::default().with_launch(&huge).is_err());
    }

    #[test]
    fn accepts_abi_one_and_two_only() {
        if cfg!(target_os = "linux") {
            assert!(has_spawn_v2(1).is_err());
            assert!(has_spawn_v2(2).is_err());
            assert!(has_spawn_v2(3).unwrap());
        } else {
            assert!(!has_spawn_v2(1).unwrap());
            assert!(has_spawn_v2(2).unwrap());
            assert!(has_spawn_v2(3).is_err());
        }
        assert!(has_spawn_v2(4).is_err());
    }
}
