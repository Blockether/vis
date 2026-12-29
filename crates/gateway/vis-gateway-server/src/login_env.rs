//! The environment of the user's login shell. launchd, systemd and a desktop
//! app start the gateway with a bare `PATH`, no `JAVA_HOME` and no locale.
//! Bash and the runtimes inherit the gateway environment, so the gateway reads
//! the login shell once at start, as a terminal would.

use std::{
    collections::BTreeMap,
    env, fmt,
    io::{self, Read},
    os::{fd::AsRawFd, unix::process::CommandExt},
    path::{Path, PathBuf},
    process::{Command, Stdio},
    time::{Duration, Instant},
};
use vis_contract::env::{Var, is_own};
use vis_tools::worker::host::exit;

/// A login shell that does not answer within this time is stopped.
const LIMIT: Duration = Duration::from_secs(10);

/// Adopt the login shell environment into this process.
///
/// # Safety
/// No other thread may run: this sets process environment variables.
pub(crate) unsafe fn adopt() {
    if Var::LoginEnv.os().is_some_and(|value| value == "0") {
        return;
    }
    let Some(shell) = user_shell() else {
        note(format_args!(
            "Cannot read the login environment: no usable login shell."
        ));
        return;
    };
    let mut found = None;
    for interactive in [true, false] {
        match read(&shell, interactive, None) {
            Ok(values) => {
                found = Some(values);
                break;
            }
            Err(error) => note(format_args!(
                "Cannot read the login environment of {} ({}): {error}",
                shell.display(),
                if interactive { "-l -i" } else { "-l" },
            )),
        }
    }
    let Some(login) = found else { return };
    let current: BTreeMap<String, String> = env::vars().collect();
    // A gateway started from a shell already has the user's environment.
    let from_shell = current.contains_key(Var::ShellLevel.name());
    let changes = merge(&current, login, from_shell);
    note(format_args!(
        "Took {} variables from the login shell {}.",
        changes.len(),
        shell.display()
    ));
    for (key, value) in changes {
        // SAFETY: the caller runs this before any other thread starts.
        unsafe { env::set_var(key, value) };
    }
}

/// One line in the gateway log. This runs before the gateway logger exists.
#[expect(clippy::print_stderr, reason = "the gateway log is its stderr")]
fn note(text: fmt::Arguments<'_>) {
    eprintln!("{text}");
}

/// `$SHELL`, else the shell of the account. The C shells take no `-c` after `-l`.
fn user_shell() -> Option<PathBuf> {
    let shell = Var::Shell
        .path()
        .filter(|path| path.is_absolute())
        .or_else(account_shell)?;
    let name = shell.file_name()?.to_str()?;
    (shell.is_file() && !name.ends_with("csh")).then_some(shell)
}

fn account_shell() -> Option<PathBuf> {
    // SAFETY: getuid has no preconditions.
    let uid = unsafe { libc::getuid() };
    // SAFETY: getpwuid reads the account database; the record is copied below.
    let entry = unsafe { libc::getpwuid(uid) };
    if entry.is_null() {
        return None;
    }
    // SAFETY: entry is a valid passwd record.
    let shell = unsafe { (*entry).pw_shell };
    if shell.is_null() {
        return None;
    }
    // SAFETY: pw_shell is a NUL-terminated string owned by the record.
    let text = unsafe { std::ffi::CStr::from_ptr(shell) }.to_str().ok()?;
    Some(PathBuf::from(text))
}

/// Run the login shell, print the environment between two marks and parse it.
fn read(
    shell: &Path,
    interactive: bool,
    home: Option<&Path>,
) -> io::Result<BTreeMap<String, String>> {
    let mut command = Command::new(shell);
    command.arg("-l");
    if interactive {
        command.arg("-i");
    }
    capture(command, home)
}

/// A login Bash reads .bash_profile, not necessarily .bashrc.
pub(crate) fn bash_profile(home: &Path) -> io::Result<BTreeMap<String, String>> {
    let mut command = Command::new("/bin/bash");
    command.arg("-i").current_dir(home).env_remove(Var::BashEnv);
    capture(command, Some(home))
}

fn capture(mut command: Command, home: Option<&Path>) -> io::Result<BTreeMap<String, String>> {
    let mark = format!("__VIS_LOGIN_ENV_{}__", std::process::id());
    command
        .arg("-c")
        .arg(format!(
            "printf '%s' '{mark}'; /usr/bin/env -0; printf '%s' '{mark}'"
        ))
        .env(Var::LoginEnv, "1")
        .stdin(Stdio::null())
        .stdout(Stdio::piped())
        .stderr(Stdio::null())
        .process_group(0);
    if !Var::Term.is_set() {
        command.env(Var::Term, "dumb");
    }
    if let Some(home) = home {
        command.env(Var::Home, home);
    }
    let mut child = command.spawn()?;
    let out = collect(&mut child);
    if out.is_err() {
        stop(&mut child);
    }
    parse(&out?, &mark).ok_or_else(|| io::Error::other("the shell printed no environment"))
}

/// Kill the shell and its process group, then reap it.
fn stop(child: &mut std::process::Child) {
    if let Ok(group) = libc::pid_t::try_from(child.id()) {
        // SAFETY: the child leads its own process group.
        unsafe { libc::killpg(group, libc::SIGKILL) };
    }
    let _reaped = child.wait();
}

/// Read stdout until it closes and the shell exits, or fail after `LIMIT`.
fn collect(child: &mut std::process::Child) -> io::Result<Vec<u8>> {
    let started = Instant::now();
    let late = || io::Error::new(io::ErrorKind::TimedOut, "no answer in 10 s");
    let mut stdout = child
        .stdout
        .take()
        .ok_or_else(|| io::Error::other("no stdout"))?;
    let left = || LIMIT.saturating_sub(started.elapsed());
    let mut out = Vec::new();
    let mut buffer = vec![0u8; 65536];
    loop {
        if !readable(&stdout, left())? {
            return Err(late());
        }
        match stdout.read(&mut buffer) {
            Ok(0) => break,
            Ok(count) => out.extend_from_slice(buffer.get(..count).unwrap_or_default()),
            Err(error) if error.kind() == io::ErrorKind::Interrupted => {}
            Err(error) => return Err(error),
        }
    }
    exit::reap(child, left())?.ok_or_else(late).map(|_| out)
}

/// Sleep until `pipe` has bytes or closes, for `time` at most.
fn readable(pipe: &impl AsRawFd, time: Duration) -> io::Result<bool> {
    let end = Instant::now() + time;
    loop {
        let left = end.saturating_duration_since(Instant::now());
        let mut file = libc::pollfd {
            fd: pipe.as_raw_fd(),
            events: libc::POLLIN,
            revents: 0,
        };
        let left = i32::try_from(left.as_millis()).unwrap_or(i32::MAX);
        // SAFETY: `file` is one live record, and its descriptor stays open during the call.
        match unsafe { libc::poll(&raw mut file, 1, left) } {
            0 => return Ok(false),
            1.. => return Ok(true),
            _ => {
                let error = io::Error::last_os_error();
                if error.kind() != io::ErrorKind::Interrupted {
                    return Err(error);
                }
            }
        }
    }
}

/// The `env -0` records between the first two marks. Startup files may print around them.
fn parse(out: &[u8], mark: &str) -> Option<BTreeMap<String, String>> {
    let text = String::from_utf8_lossy(out);
    let (_, rest) = text.split_once(mark)?;
    let (body, _) = rest.split_once(mark)?;
    let values: BTreeMap<String, String> = body
        .split('\0')
        .filter_map(|record| record.split_once('='))
        .filter(|(key, _)| !key.is_empty() && !key.contains('\n'))
        .map(|(key, value)| (key.to_owned(), value.to_owned()))
        .collect();
    values.contains_key(Var::Path.name()).then_some(values)
}

/// Shell state and the gateway's own folders stay as the process has them.
fn adoptable(key: &str) -> bool {
    !(is_own(key)
        || key.starts_with("XPC_")
        || key.starts_with("TERM")
        || vis_tools::worker::host::blocked_env(key.as_bytes())
        || matches!(
            Var::of(key),
            Some(
                Var::LastArgument
                    | Var::Pwd
                    | Var::OldPwd
                    | Var::ShellLevel
                    | Var::Home
                    | Var::User
                    | Var::LogName
                    | Var::Shell
                    | Var::TmpDir
                    | Var::Ps1
                    | Var::Ps2
                    | Var::Ps4
                    | Var::PromptCommand
                    | Var::Columns
                    | Var::Lines
                    | Var::ColorTerm
                    | Var::ItermSessionId
                    | Var::Tmux
                    | Var::TmuxPane
                    | Var::Sty
                    | Var::Window
                    | Var::OsLogRateLimit
            )
        ))
}

/// The variables to set. Values the process has stay. The login `PATH` goes
/// first, unless the gateway was started from a shell.
fn merge(
    current: &BTreeMap<String, String>,
    login: BTreeMap<String, String>,
    from_shell: bool,
) -> BTreeMap<String, String> {
    let mut changes = BTreeMap::new();
    for (key, value) in login {
        if !adoptable(&key) {
            continue;
        }
        let value = if key == Var::Path.name() {
            let own = current.get(Var::Path.name()).map_or("", String::as_str);
            if from_shell {
                join(own, &value)
            } else {
                join(&value, own)
            }
        } else if current.contains_key(&key) {
            continue;
        } else {
            value
        };
        if current.get(&key) != Some(&value) {
            changes.insert(key, value);
        }
    }
    changes
}

/// Both lists, first one first, each folder once.
fn join(first: &str, second: &str) -> String {
    let mut seen = Vec::new();
    for dir in first.split(':').chain(second.split(':')) {
        if !dir.is_empty() && !seen.contains(&dir) {
            seen.push(dir);
        }
    }
    seen.join(":")
}

#[cfg(test)]
mod tests {
    use super::*;

    fn map(pairs: &[(&str, &str)]) -> BTreeMap<String, String> {
        pairs
            .iter()
            .map(|(k, v)| ((*k).into(), (*v).into()))
            .collect()
    }

    #[test]
    fn a_bare_service_takes_the_login_path_and_tools() {
        let current = map(&[
            ("PATH", "/usr/bin:/bin"),
            ("HOME", "/Users/a"),
            ("LC_ALL", "C"),
        ]);
        let login = map(&[
            (
                "PATH",
                "/Users/a/.sdkman/java/bin:/usr/bin:/opt/homebrew/bin",
            ),
            ("JAVA_HOME", "/Users/a/.sdkman/java"),
            ("LANG", "en_US.UTF-8"),
            ("LC_ALL", "en_US.UTF-8"),
            ("HOME", "/elsewhere"),
            ("SHLVL", "2"),
            ("VIS_HOME", "/x"),
            ("DYLD_INSERT_LIBRARIES", "/x.dylib"),
            ("BASH_FUNC_f%%", "() { :; }"),
        ]);
        let changes = merge(&current, login, false);
        assert_eq!(
            changes,
            map(&[
                (
                    "PATH",
                    "/Users/a/.sdkman/java/bin:/usr/bin:/opt/homebrew/bin:/bin"
                ),
                ("JAVA_HOME", "/Users/a/.sdkman/java"),
                ("LANG", "en_US.UTF-8"),
            ])
        );
    }

    #[test]
    fn a_gateway_from_a_shell_keeps_its_own_values() {
        let current = map(&[
            ("PATH", "/venv/bin:/usr/bin"),
            ("JAVA_HOME", "/jdk21"),
            ("SHLVL", "1"),
        ]);
        let login = map(&[
            ("PATH", "/usr/bin:/opt/homebrew/bin"),
            ("JAVA_HOME", "/jdk25"),
            ("LANG", "C.UTF-8"),
        ]);
        let changes = merge(&current, login, true);
        assert_eq!(
            changes,
            map(&[
                ("PATH", "/venv/bin:/usr/bin:/opt/homebrew/bin"),
                ("LANG", "C.UTF-8")
            ])
        );
    }

    #[test]
    fn startup_noise_around_the_marks_is_ignored() {
        let out = b"Welcome!\nMARKPATH=/a:/b\0JAVA_HOME=/j\0X=1=2\0MARKbye";
        let values = parse(out, "MARK").unwrap();
        assert_eq!(
            values,
            map(&[("PATH", "/a:/b"), ("JAVA_HOME", "/j"), ("X", "1=2")])
        );
        assert!(parse(b"no marks", "MARK").is_none());
    }

    #[test]
    fn the_login_shell_answers_with_its_profile() {
        let home = env::temp_dir().join(format!("vis-login-env-{}", std::process::id()));
        std::fs::create_dir_all(&home).unwrap();
        std::fs::write(
            home.join(".bash_profile"),
            "echo hello\nexport JAVA_HOME=/jdk\n",
        )
        .unwrap();
        let values = read(Path::new("/bin/bash"), false, Some(&home));
        let _ = std::fs::remove_dir_all(&home);
        let values = values.unwrap();
        assert_eq!(values.get("JAVA_HOME").map(String::as_str), Some("/jdk"));
        assert_eq!(values.get("VIS_LOGIN_ENV").map(String::as_str), Some("1"));
    }
}
