//! Start the selected engine in place of this process.
use std::{
    ffi::OsStr,
    io,
    path::Path,
    process::{Command, ExitCode},
};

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
