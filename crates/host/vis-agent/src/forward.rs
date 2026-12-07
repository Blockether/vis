//! Start another program in place of this one: the selected engine or the terminal client.
use std::{
    ffi::OsStr,
    io,
    path::Path,
    process::{Command, ExitCode},
};

/// Raise the soft open-file limit for Vis and every child it starts.
///
/// The gateway, its sessions, SQLite, the HTTP server and sandbox programs share
/// one descriptor table; a small default limit can starve the control plane.
/// The limit only goes up, never above the hard limit. A failure is not fatal.
#[cfg(unix)]
pub(crate) fn raise_open_files() {
    const TARGET: libc::rlim_t = 65_536;
    let mut limit = libc::rlimit {
        rlim_cur: 0,
        rlim_max: 0,
    };
    // SAFETY: getrlimit writes one rlimit value to a valid pointer.
    if unsafe { libc::getrlimit(libc::RLIMIT_NOFILE, &raw mut limit) } != 0 {
        return;
    }
    let wanted = limit.rlim_cur.max(TARGET).min(limit.rlim_max);
    // macOS refuses a value above kern.maxfilesperproc; then try its usual default.
    for value in [wanted, wanted.min(10_240)] {
        if value <= limit.rlim_cur {
            return;
        }
        let next = libc::rlimit {
            rlim_cur: value,
            rlim_max: limit.rlim_max,
        };
        // SAFETY: setrlimit reads one rlimit value from a valid pointer.
        if unsafe { libc::setrlimit(libc::RLIMIT_NOFILE, &raw const next) } == 0 {
            return;
        }
    }
}

#[cfg(not(unix))]
pub(crate) fn raise_open_files() {}

/// The soft open-file limit, for tests.
#[cfg(all(unix, test))]
pub(crate) fn open_files() -> u64 {
    let mut limit = libc::rlimit {
        rlim_cur: 0,
        rlim_max: 0,
    };
    // SAFETY: getrlimit writes one rlimit value to a valid pointer.
    unsafe { libc::getrlimit(libc::RLIMIT_NOFILE, &raw mut limit) };
    limit.rlim_cur
}

/// Replace this process with `program` (Unix), or run it and return its exit
/// status (Windows, which has no exec).
pub(crate) fn run(program: &Path, args: &[String], env: &[(&str, &OsStr)]) -> io::Result<ExitCode> {
    let mut command = Command::new(program);
    command.args(args);
    for (key, value) in env {
        command.env(key, value);
    }
    exec(command, program)
}

#[cfg(unix)]
fn exec(mut command: Command, program: &Path) -> io::Result<ExitCode> {
    use std::os::unix::process::CommandExt;
    let error = command.exec();
    Err(io::Error::new(
        error.kind(),
        format!("cannot start {}: {error}", program.display()),
    ))
}

#[cfg(windows)]
fn exec(mut command: Command, program: &Path) -> io::Result<ExitCode> {
    // The child gets Ctrl+C from the console. This process ignores it while it
    // waits, so it can return the child's own exit status.
    console::ignore_interrupts();
    let status = command.status().map_err(|error| {
        io::Error::new(
            error.kind(),
            format!("cannot start {}: {error}", program.display()),
        )
    })?;
    let code = status.code().unwrap_or(1);
    if let Ok(small) = u8::try_from(code) {
        return Ok(ExitCode::from(small));
    }
    exit_wide(code)
}

#[cfg(windows)]
#[expect(
    clippy::exit,
    reason = "Windows exit statuses are wider than ExitCode."
)]
fn exit_wide(code: i32) -> ! {
    std::process::exit(code)
}

#[cfg(windows)]
mod console {
    use windows_sys::Win32::{Foundation::TRUE, System::Console::SetConsoleCtrlHandler};
    use windows_sys::core::BOOL;

    unsafe extern "system" fn handled(_kind: u32) -> BOOL {
        TRUE
    }

    pub(super) fn ignore_interrupts() {
        // SAFETY: the handler is a static function that lives for the whole process.
        // A handler routine, unlike the null handler, is not inherited by the child.
        unsafe { SetConsoleCtrlHandler(Some(handled), TRUE) };
    }
}

#[cfg(test)]
mod tests {
    #[cfg(unix)]
    #[test]
    fn open_file_limit_only_goes_up() {
        let before = super::open_files();
        super::raise_open_files();
        let after = super::open_files();
        assert!(after >= before);
    }
}
