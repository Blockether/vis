//! Probe the user and mount namespaces required by the Linux jail.

/// Whether this process can make the namespaces that the jail needs.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Namespaces {
    /// The jail can start its worker.
    Available,
    /// The kernel refuses a namespace or mount operation.
    Unavailable(String),
}

/// What is wrong and what the person can do about it.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Diagnosis {
    pub problem: String,
    pub fix: &'static str,
}

/// The diagnosis for `state`, or `None` when the jail can start.
pub fn diagnose(state: &Namespaces, landlock: bool) -> Option<Diagnosis> {
    if landlock {
        return None;
    }
    match state {
        Namespaces::Available => None,
        Namespaces::Unavailable(reason) => Some(Diagnosis {
            problem: format!(
                "Linux does not let Vis use the namespaces the jail needs ({reason}). \
                 Confined session runtime tools cannot start."
            ),
            fix: "Run Vis on a Linux host or VM with Landlock ABI 3 or unprivileged user and mount namespaces.",
        }),
    }
}

/// Test whether this process can make the namespaces that the jail needs.
#[cfg(target_os = "linux")]
pub fn probe() -> Namespaces {
    // Never fork the unlocked gateway, even for an async-signal-safe diagnostic.
    if vis_gateway_core::host_helpers::require().is_err() {
        return NAMESPACES.get().cloned().unwrap_or_else(|| {
            Namespaces::Unavailable("namespace probe not prepared before unlock".into())
        });
    }
    linux::child().map_or_else(Namespaces::Unavailable, |()| Namespaces::Available)
}

#[cfg(unix)]
static NAMESPACES: std::sync::OnceLock<Namespaces> = std::sync::OnceLock::new();

/// Whether the selected jail can bridge network traffic through a proxy.
#[cfg(unix)]
pub fn proxy_available() -> bool {
    matches!(NAMESPACES.get_or_init(probe), Namespaces::Available)
}

/// The Windows provider reaches the gateway proxy through its in-container relay.
#[cfg(windows)]
pub fn proxy_available() -> bool {
    true
}

/// Whether the kernel can enforce the namespace-free Linux jail's path policy.
#[cfg(all(
    target_os = "linux",
    any(target_arch = "aarch64", target_arch = "x86_64")
))]
pub fn landlock_available() -> bool {
    // SAFETY: the version query takes a null attribute pointer and size zero.
    let abi = unsafe { libc::syscall(libc::SYS_landlock_create_ruleset, 0_usize, 0_usize, 1_u32) };
    abi >= 3
}

#[cfg(not(all(
    target_os = "linux",
    any(target_arch = "aarch64", target_arch = "x86_64")
)))]
pub fn landlock_available() -> bool {
    false
}

/// User namespaces are a Linux matter. Other systems have their own jail.
#[cfg(not(target_os = "linux"))]
pub fn probe() -> Namespaces {
    Namespaces::Available
}

#[cfg(target_os = "linux")]
mod linux {
    use std::ffi::CString;

    const STEPS: [&str; 4] = [
        "",
        "cannot make a user namespace",
        "cannot map the user ID in the namespace",
        "cannot change mounts in the namespace",
    ];

    /// Make a user and mount namespace in a child, as the jail does, and map
    /// the user. The kernel can allow the namespace but refuse the map or mount.
    pub(super) fn child() -> Result<(), String> {
        // SAFETY: getuid has no preconditions.
        let uid = unsafe { libc::getuid() };
        let map = format!("0 {uid} 1");
        let (Ok(setgroups), Ok(uid_map), Ok(root)) = (
            CString::new("/proc/self/setgroups"),
            CString::new("/proc/self/uid_map"),
            CString::new("/"),
        ) else {
            return Err("cannot prepare the namespace test".into());
        };
        // SAFETY: the child calls only async-signal-safe functions and _exit.
        let pid = unsafe { libc::fork() };
        if pid < 0 {
            return Err(std::io::Error::last_os_error().to_string());
        }
        if pid == 0 {
            // The child calls only async-signal-safe functions on buffers made before fork.
            exit_child(in_namespace(&setgroups, &uid_map, map.as_bytes(), &root));
        }
        let mut status = 0;
        // SAFETY: pid is the child made above.
        while unsafe { libc::waitpid(pid, &raw mut status, 0) } < 0 {
            let error = std::io::Error::last_os_error();
            if error.kind() != std::io::ErrorKind::Interrupted {
                return Err(error.to_string());
            }
        }
        if !libc::WIFEXITED(status) {
            return Err("the namespace test stopped".into());
        }
        match usize::try_from(libc::WEXITSTATUS(status)) {
            Ok(0) => Ok(()),
            Ok(step) => Err(STEPS
                .get(step)
                .map_or("the namespace test failed", |s| s)
                .into()),
            Err(_) => Err("the namespace test failed".into()),
        }
    }

    /// The step that failed in the child, or 0. Only async-signal-safe calls.
    fn in_namespace(setgroups: &CString, uid_map: &CString, map: &[u8], root: &CString) -> i32 {
        // SAFETY: unshare takes only flags.
        if unsafe { libc::unshare(libc::CLONE_NEWUSER | libc::CLONE_NEWNS) } != 0 {
            return 1;
        }
        // A kernel without the setgroups file still maps the user.
        let _ = write_file(setgroups, b"deny");
        if !write_file(uid_map, map) {
            return 2;
        }
        // SAFETY: the target is a terminated path. The other pointers may be null.
        let private = unsafe {
            libc::mount(
                std::ptr::null(),
                root.as_ptr(),
                std::ptr::null(),
                libc::MS_REC | libc::MS_PRIVATE,
                std::ptr::null(),
            )
        };
        if private == 0 { 0 } else { 3 }
    }

    fn write_file(path: &CString, data: &[u8]) -> bool {
        // SAFETY: path is a terminated string.
        let fd = unsafe { libc::open(path.as_ptr(), libc::O_WRONLY) };
        if fd < 0 {
            return false;
        }
        // SAFETY: data is a live buffer of data.len() bytes.
        let written = unsafe { libc::write(fd, data.as_ptr().cast(), data.len()) };
        // SAFETY: fd is the descriptor opened above.
        unsafe { libc::close(fd) };
        usize::try_from(written).is_ok_and(|count| count == data.len())
    }

    fn exit_child(code: i32) -> ! {
        // SAFETY: _exit ends the forked child without running parent destructors.
        unsafe { libc::_exit(code) }
    }
}
