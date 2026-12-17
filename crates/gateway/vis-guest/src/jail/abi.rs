//! Load the pinned jail C ABI from a verified staged resource.

use serde::Deserialize;
use sha2::{Digest, Sha256};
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
    sync::Arc,
};
use crate::native::blocked_env;

pub const RELEASE_TAG: &str = "v0.2.7";
pub const RELEASE_COMMIT: &str = "61bad3edc5167b78307bdc51622aa7b230892cc0";
#[cfg(target_os = "macos")]
const LIBRARY: &str = "libvisjail.dylib";
#[cfg(target_os = "linux")]
const LIBRARY: &str = "libvisjail.so";
const MAX_LIBRARY: u64 = 8 * 1024 * 1024;
const CONFINED: c_int = 4;
const PTY: c_int = 1;

#[cfg(all(target_os = "macos", target_arch = "aarch64"))]
const PLATFORM: (&str, &str) = (
    "darwin-arm64",
    "a708064f69aeb3911fd8ec73899757129d6a3033677fee24101916ee4225fd05",
);
#[cfg(all(target_os = "macos", target_arch = "x86_64"))]
const PLATFORM: (&str, &str) = (
    "darwin-x64",
    "3d1c44f5ca07d16065b3625a04552491e9f041832ce8ba0f500d1a4fa4ed95c1",
);

#[cfg(all(target_os = "linux", target_arch = "aarch64"))]
const PLATFORM: (&str, &str) = (
    "linux-arm64",
    "cc023222e865fce471b5e8403e8b5ccd409d82af0e42427dd605c25e4308b79e",
);
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
const PLATFORM: (&str, &str) = (
    "linux-x64",
    "ec4438ef7fc1536986813121441793e12550ac1df6866e01ad4e817249e9db6f",
);

#[derive(Default)]
pub(super) struct LaunchPolicy {
    pub confined: bool,
    pub explicit_env: bool,
    pub profile: Option<CString>,
    pub prefix: Vec<std::ffi::OsString>,
    pub proxy_port: u16,
    pub inbound_port: u16,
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
#[cfg(target_os = "macos")]
type EndConfined = unsafe extern "C" fn(*const c_char) -> c_int;

#[derive(Clone, Debug)]
pub struct Jail(Arc<Symbols>);

impl Jail {
    /// `resources` contains `vis-jail/prebuilds/<platform>/` from the Vis build.
    /// A sidecar is not a trust root: it must match the pinned library hash.
    /// Stage the verified bytes in a private host directory before loading.
    pub fn load(resources: &Path, scratch: &Path) -> io::Result<Self> {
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
        let mut bytes = Vec::new();
        fs::File::open(source.join(LIBRARY))?
            .take(MAX_LIBRARY + 1)
            .read_to_end(&mut bytes)?;
        if bytes.len() as u64 > MAX_LIBRARY || format!("{:x}", Sha256::digest(&bytes)) != PLATFORM.1
        {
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
        let library = Library {
            library,
            _stage: stage,
        };
        // SAFETY: initialization uses the signatures from the pinned ABI header.
        let version: AbiVersion = unsafe { library.symbol(c"visjail_abi_version")? };
        let caps: Capabilities = unsafe { library.symbol(c"visjail_capabilities")? };
        if unsafe { version() } != 1 {
            return Err(invalid("The process jail does not use C ABI 1"));
        }
        let json = unsafe { caps() };
        if json.is_null() {
            return Err(invalid("The process jail did not report capabilities"));
        }
        // SAFETY: this ABI owns a live terminated JSON string for the library lifetime.
        capabilities(unsafe { CStr::from_ptr(json) }.to_bytes())?;
        let spawn: Spawn = unsafe { library.symbol(c"visjail_spawn")? };
        #[cfg(target_os = "macos")]
        let end: EndConfined = unsafe { library.symbol(c"visjail_end_confined")? };
        Ok(Self(Arc::new(Symbols {
            spawn,
            #[cfg(target_os = "macos")]
            end,
            _library: library,
        })))
    }

    pub(super) fn spawn(
        &self,
        command: &Command,
        policy: LaunchPolicy,
        pty: bool,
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
        // SAFETY: shapes, lengths and flags match ABI 1; the calls do not retain pointers.
        let code = unsafe {
            (self.0.spawn)(
                argv.as_ptr().cast(),
                abi_len(&argv)?,
                env.as_ptr().cast(),
                abi_len(&env)?,
                cwd.as_ptr(),
                policy
                    .profile
                    .as_deref()
                    .map_or(std::ptr::null(), CStr::as_ptr),
                (if policy.confined { CONFINED } else { 0 }) | if pty { PTY } else { 0 },
                if pty { 40 } else { 0 },
                if pty { 120 } else { 0 },
                policy.proxy_port.into(),
                policy.inbound_port.into(),
                result.as_mut_ptr(),
                error.as_mut_ptr().cast(),
                4096,
            )
        };
        if code != 0 {
            let end = error.iter().position(|v| *v == 0).unwrap_or(error.len());
            return Err(io::Error::other(format!(
                "The process jail could not start the child: {}",
                String::from_utf8_lossy(&error[..end])
            )));
        }
        let [pid, input, output, diagnostic] = result;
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

pub(super) struct Started {
    pub pid: libc::pid_t,
    pub stdin: Option<File>,
    pub stdout: File,
    pub stderr: Option<File>,
}

#[derive(Debug)]
struct Symbols {
    spawn: Spawn,
    #[cfg(target_os = "macos")]
    end: EndConfined,
    _library: Library,
}

#[derive(Debug)]
struct Library {
    library: NonNull<c_void>,
    _stage: Stage,
}

// SAFETY: a live library is immutable and the pinned functions do not use shared mutable handles.
unsafe impl Sync for Library {}
// SAFETY: library ownership is not bound to the thread that loaded it.
unsafe impl Send for Library {}

impl Library {
    unsafe fn symbol<T: Copy>(&self, name: &CStr) -> io::Result<T> {
        // SAFETY: the loader handle is live and name has a terminal zero.
        let address = unsafe { libc::dlsym(self.library.as_ptr(), name.as_ptr()) };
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
            libc::dlclose(self.library.as_ptr());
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
            "bubblewrap_argv",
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
}
