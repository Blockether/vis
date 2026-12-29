//! The environment of the user's login shell. launchd, systemd and a desktop
//! app start the gateway with a bare `PATH`, no `JAVA_HOME` and no locale.
//! Bash and the runtimes inherit the gateway environment, so the gateway reads
//! the login shell once, as a terminal would.
//!
//! The startup files of a person can take seconds. The gateway serves meanwhile, and only a
//! reader that needs a value of the shell waits: see [`vis_contract::env::login`].

use std::{
    collections::{BTreeMap, BTreeSet},
    env,
    ffi::{CStr, CString, c_char},
    io::{self, Read},
    os::{fd::AsRawFd, unix::process::CommandExt},
    path::{Path, PathBuf},
    process::{Child, Command, Stdio},
    ptr,
    sync::{
        Once,
        atomic::{AtomicPtr, Ordering},
        mpsc,
    },
    thread,
    time::{Duration, Instant},
};
use vis_codec::lock::Lock;
use vis_contract::env::{Var, login};
use vis_tools::worker::host::exit;

type Values = BTreeMap<String, String>;

/// Nobody waits longer than this for the shells: the two limits below together.
const LIMIT: Duration = Duration::from_secs(10);
/// For the shell with all startup files.
const INTERACTIVE: Duration = Duration::from_secs(8);
/// For the same shell without `-i`, when the first gave no answer.
const PLAIN: Duration = Duration::from_secs(2);

/// The process groups of the shells that run. `None` when the gateway ends: it starts no more.
static RUNNING: Lock<Option<BTreeSet<libc::pid_t>>> = Lock::new(Some(BTreeSet::new()));

/// Which shell answered.
enum Shell {
    Login,
    Bash,
}

/// Start to read the shells of the user beside the gateway.
pub(crate) fn begin() {
    if Var::LoginEnv.os().is_some_and(|value| value == "0") {
        return;
    }
    let Some(pending) = login::begin() else {
        return;
    };
    // Without a thread, the closure is dropped here, and `pending` with it.
    let started = thread::Builder::new()
        .name("vis-login-env".into())
        .spawn(move || {
            adopt(LIMIT);
            drop(pending);
        });
    if let Err(error) = started {
        glog!("Cannot read the login environment: {error}");
    }
}

/// Wait no more, and kill the shells that did not answer yet: the gateway ends.
pub(crate) fn end() {
    login::give_up();
    let running = RUNNING.lock().take();
    for group in running.into_iter().flatten() {
        kill(group);
    }
}

/// Read the login shell, and Bash when that is another shell, at the same time. The first
/// gives the environment of this process, the second the tools of `shell_profile`.
fn adopt(limit: Duration) {
    let started = Instant::now();
    let (sender, answers) = mpsc::channel();
    let ask = |shell, read: Box<dyn FnOnce() -> Option<Values> + Send>| {
        let sender = sender.clone();
        // An answer after the limit has no receiver.
        thread::spawn(move || sender.send((shell, read())));
    };
    let shell = user_shell();
    let home = crate::shell_profile::home();
    let is_shared =
        matches!((&shell, &home), (Some(shell), Some(home)) if reads_bashrc(shell, home));
    if let Some(shell) = shell.clone() {
        ask(Shell::Login, Box::new(move || login_shell(&shell)));
    } else {
        glog!("Cannot read the login environment: no usable login shell.");
    }
    if !is_shared && let Some(home) = home {
        ask(Shell::Bash, Box::new(move || bash_profile(&home).ok()));
    }
    drop(sender);
    let mut is_read = shell.is_none();
    while let Ok((shell, values)) = answers.recv_timeout(limit.saturating_sub(started.elapsed())) {
        match shell {
            Shell::Login => {
                is_read = true;
                let Some(values) = values else { continue };
                if is_shared {
                    crate::shell_profile::set(&values);
                }
                take(values);
            }
            Shell::Bash => crate::shell_profile::set(&values.unwrap_or_default()),
        }
    }
    if !is_read {
        glog!(
            "The login shell gave no environment in {} s. Vis goes on without it.",
            limit.as_secs()
        );
    }
}

/// The environment of the login shell, else of the same shell without `-i`.
fn login_shell(shell: &Path) -> Option<Values> {
    for (interactive, limit) in [(true, INTERACTIVE), (false, PLAIN)] {
        match read(shell, interactive, None, limit) {
            Ok(values) => return Some(values),
            Err(_) if RUNNING.lock().is_none() => return None,
            Err(error) => glog!(
                "Cannot read the login environment of {} ({}): {error}",
                shell.display(),
                if interactive { "-l -i" } else { "-l" },
            ),
        }
    }
    None
}

/// Whether a login shell is Bash and its profile reads `.bashrc` too, as most profiles do.
/// Bash itself reads only the first of these files.
fn reads_bashrc(shell: &Path, home: &Path) -> bool {
    shell.file_name().is_some_and(|name| name == "bash")
        && [".bash_profile", ".bash_login", ".profile"]
            .iter()
            .find_map(|name| std::fs::read_to_string(home.join(name)).ok())
            .is_some_and(|profile| profile.contains("bashrc"))
}

/// Join `login` to the environment of this process.
fn take(login: Values) {
    let text = |value: std::ffi::OsString| value.to_string_lossy().into_owned();
    let current: Values = env::vars_os()
        .map(|(key, value)| (text(key), text(value)))
        .collect();
    // A gateway started from a shell already has the user's environment.
    let from_shell = current.contains_key(Var::ShellLevel.name());
    let changes = merge(&current, login, from_shell);
    glog!("Took {} variables from the login shell.", changes.len());
    publish(changes);
}

/// The place of the pointer to the environment.
fn environment() -> *mut *mut *mut c_char {
    #[cfg(target_vendor = "apple")]
    // SAFETY: the function has no preconditions. It gives the address of a static.
    return unsafe { libc::_NSGetEnviron() };
    #[cfg(not(target_vendor = "apple"))]
    {
        unsafe extern "C" {
            static mut environ: *mut *mut c_char;
        }
        &raw mut environ
    }
}

/// Give this process `changes` in one step, once. Values that stay keep their place.
///
/// `setenv` would free or move the list while another thread reads it. This makes a new,
/// complete list and stores one pointer. Rust, a child process and each C library read the
/// environment through this pointer, so they all see the new list.
fn publish(mut changes: Values) {
    static ONCE: Once = Once::new();
    // The process keeps these texts for ever: any reader can hold them.
    let entry =
        |key: &str, value: &str| CString::new(format!("{key}={value}")).map(CString::into_raw);
    ONCE.call_once(|| {
        // SAFETY: the pointer is a static of the C library, aligned and never unmapped. After
        // the start of `main` only this line writes it, and only once: no code of Vis calls
        // `set_var` or `remove_var` (Clippy refuses them). Of the libraries, CoreFoundation calls
        // `setenv`, but only before `main`.
        let place = unsafe { AtomicPtr::from_ptr(environment()) };
        let mut list = Vec::new();
        let mut at = place.load(Ordering::Acquire);
        // SAFETY: the environment is a list of pointers with a null at its end, or null itself.
        while !at.is_null() && !unsafe { *at }.is_null() {
            // SAFETY: the loop condition says that this place has a C string.
            let old = unsafe { *at };
            // SAFETY: as above.
            let text = unsafe { CStr::from_ptr(old) }.to_string_lossy();
            let key = text.split_once('=').map_or("", |(key, _)| key);
            let new = changes
                .remove(key)
                .and_then(|value| entry(key, &value).ok());
            list.push(new.unwrap_or(old));
            // SAFETY: the list goes on at least to its null.
            at = unsafe { at.add(1) };
        }
        list.extend(
            changes
                .iter()
                .filter_map(|(key, value)| entry(key, value).ok()),
        );
        list.push(ptr::null_mut());
        // A reader that loaded the old pointer goes on: nothing changes or frees the old list
        // and its texts. A reader after this store sees the complete new list.
        place.store(Vec::leak(list).as_mut_ptr(), Ordering::Release);
    });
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
    let mut texts = vec![0; 16 * 1024];
    let mut record = std::mem::MaybeUninit::<libc::passwd>::uninit();
    let mut found = ptr::null_mut();
    // SAFETY: the function has no preconditions.
    let user = unsafe { libc::getuid() };
    // SAFETY: each pointer names a live place of this function, and the length is that of
    // `texts`.
    let status = unsafe {
        libc::getpwuid_r(
            user,
            record.as_mut_ptr(),
            texts.as_mut_ptr(),
            texts.len(),
            &raw mut found,
        )
    };
    if status != 0 || found.is_null() {
        return None;
    }
    // SAFETY: a found record is `record`, which the call has filled.
    let shell = unsafe { (*found).pw_shell };
    if shell.is_null() {
        return None;
    }
    // SAFETY: the shell is a C string in `texts`.
    let text = unsafe { CStr::from_ptr(shell) }.to_str().ok()?;
    Some(PathBuf::from(text))
}

/// Run the login shell, print the environment between two marks and parse it.
fn read(
    shell: &Path,
    interactive: bool,
    home: Option<&Path>,
    limit: Duration,
) -> io::Result<Values> {
    let mut command = Command::new(shell);
    command.arg("-l");
    if interactive {
        command.arg("-i");
    }
    capture(command, home, limit)
}

/// A login Bash reads .bash_profile, not necessarily .bashrc.
pub(crate) fn bash_profile(home: &Path) -> io::Result<Values> {
    let mut command = Command::new("/bin/bash");
    command.arg("-i").current_dir(home).env_remove(Var::BashEnv);
    capture(command, Some(home), LIMIT)
}

fn capture(mut command: Command, home: Option<&Path>, limit: Duration) -> io::Result<Values> {
    let mark = format!("__VIS_LOGIN_ENV_{}__", std::process::id());
    command
        .arg("-c")
        .arg(format!(
            "printf '%s' '{mark}'; /usr/bin/env -0; printf '%s' '{mark}'"
        ))
        .env(Var::LoginEnv, "1")
        .stdin(Stdio::null())
        .stdout(Stdio::piped())
        .stderr(Stdio::null());
    if !Var::Term.is_set() {
        command.env(Var::Term, "dumb");
    }
    if let Some(home) = home {
        command.env(Var::Home, home);
    }
    let (mut child, group) = start(&mut command)?;
    let out = collect(&mut child, limit);
    if out.is_err() {
        kill(group);
        let _reaped = child.wait();
    }
    if let Some(running) = &mut *RUNNING.lock() {
        running.remove(&group);
    }
    parse(&out?, &mark).ok_or_else(|| io::Error::other("the shell printed no environment"))
}

/// Start a shell as the leader of a process group. `end` sees each one that starts here.
fn start(command: &mut Command) -> io::Result<(Child, libc::pid_t)> {
    let mut running = RUNNING.lock();
    let running = running
        .as_mut()
        .ok_or_else(|| io::Error::other("the gateway ends"))?;
    let child = command.process_group(0).spawn()?;
    let group = libc::pid_t::try_from(child.id()).map_err(io::Error::other)?;
    running.insert(group);
    Ok((child, group))
}

fn kill(group: libc::pid_t) {
    // SAFETY: the call takes no pointer. A shell of `start` leads this group.
    unsafe { libc::killpg(group, libc::SIGKILL) };
}

/// Read stdout until it closes and the shell exits, or fail after `limit`.
fn collect(child: &mut Child, limit: Duration) -> io::Result<Vec<u8>> {
    let started = Instant::now();
    let late = || {
        let text = format!("no answer in {} s", limit.as_secs());
        io::Error::new(io::ErrorKind::TimedOut, text)
    };
    let mut stdout = child
        .stdout
        .take()
        .ok_or_else(|| io::Error::other("no stdout"))?;
    let left = || limit.saturating_sub(started.elapsed());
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
    let start = Instant::now();
    loop {
        let left = time.saturating_sub(start.elapsed());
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
fn parse(out: &[u8], mark: &str) -> Option<Values> {
    let text = String::from_utf8_lossy(out);
    let (_, rest) = text.split_once(mark)?;
    let (body, _) = rest.split_once(mark)?;
    let values: Values = body
        .split('\0')
        .filter_map(|record| record.split_once('='))
        .filter(|(key, _)| !key.is_empty() && !key.contains('\n'))
        .map(|(key, value)| (key.to_owned(), value.to_owned()))
        .collect();
    values.contains_key(Var::Path.name()).then_some(values)
}

/// The variables to set. Values the process has stay. The login `PATH` goes
/// first, unless the gateway was started from a shell.
fn merge(current: &Values, shell: Values, from_shell: bool) -> Values {
    let mut changes = BTreeMap::new();
    for (key, value) in shell {
        if !login::gives(&key) || vis_tools::worker::host::blocked_env(key.as_bytes()) {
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
pub(crate) mod tests {
    use super::*;
    use std::sync::atomic::AtomicBool;

    /// Run `test` again in a process of its own, because a process reads its login shell only
    /// once. That shell answers after a moment. `true` in the new process.
    pub(crate) fn is_own_process(test: &str) -> bool {
        const CHILD: &str = "VIS_TEST_LOGIN_ENV_CHILD";
        if env::var_os(CHILD).is_some() {
            return true;
        }
        let name = test.rsplit("::").next().unwrap();
        let home = env::temp_dir().join(format!("vis-{name}-{}", std::process::id()));
        std::fs::create_dir_all(&home).unwrap();
        let shell = home.join("shell");
        let script = "#!/bin/sh\nsleep 0.3\nexport PATH=/of/the/shell:$PATH JAVA_HOME=/jdk\nfor last; do :; done\neval \"$last\"\n";
        vis_testkit::write_program(&shell, script).unwrap();
        let result = Command::new(env::current_exe().unwrap())
            .args([test, "--exact"])
            .env_clear()
            .env("PATH", "/usr/bin:/bin")
            .env("HOME", &home)
            .env("SHELL", &shell)
            .env(CHILD, "1")
            .output();
        let _ = std::fs::remove_dir_all(&home);
        let result = result.unwrap();
        let text = String::from_utf8_lossy(&result.stdout);
        assert!(
            result.status.success() && text.contains("1 passed"),
            "{text}"
        );
        false
    }

    #[test]
    fn a_reader_finds_a_whole_environment_while_the_shell_answers() {
        if !is_own_process(
            "login_env::tests::a_reader_finds_a_whole_environment_while_the_shell_answers",
        ) {
            return;
        }
        let before = env::vars_os().count();
        begin();
        let is_done = AtomicBool::new(false);
        let (rounds, java, path, program) = thread::scope(|scope| {
            let read = || {
                let mut rounds = 0_usize;
                while !is_done.load(Ordering::Acquire) {
                    // SAFETY: the name is a C string, and nothing changes or frees the value.
                    let home = unsafe { libc::getenv(c"HOME".as_ptr()) };
                    let is_whole = !home.is_null() && env::vars_os().count() >= before;
                    rounds = if is_whole { rounds + 1 } else { return 0 };
                }
                rounds
            };
            let readers: Vec<_> = (0..4).map(|_| scope.spawn(read)).collect();
            // Both hold their thread until the shell answered.
            let java = scope.spawn(|| Var::JavaHome.text()).join();
            let path = Var::Path.text();
            let program = Command::new("/bin/sh")
                .args(["-c", "echo $JAVA_HOME"])
                .output();
            is_done.store(true, Ordering::Release);
            let rounds: Vec<_> = readers.into_iter().map(|reader| reader.join()).collect();
            (rounds, java, path, program)
        });
        assert_eq!(java.unwrap().as_deref(), Some("/jdk"));
        assert_eq!(path.as_deref(), Some("/of/the/shell:/usr/bin:/bin"));
        assert_eq!(
            program.unwrap().stdout,
            b"/jdk\n",
            "a program inherits the list"
        );
        assert!(rounds.into_iter().all(|rounds| rounds.unwrap() > 0));
        // SAFETY: as above.
        assert!(
            !unsafe { libc::getenv(c"JAVA_HOME".as_ptr()) }.is_null(),
            "a C library too"
        );
    }

    fn map(pairs: &[(&str, &str)]) -> Values {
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
        let values = read(Path::new("/bin/bash"), false, Some(&home), LIMIT);
        let _ = std::fs::remove_dir_all(&home);
        let values = values.unwrap();
        assert_eq!(values.get("JAVA_HOME").map(String::as_str), Some("/jdk"));
        assert_eq!(values.get("VIS_LOGIN_ENV").map(String::as_str), Some("1"));
    }
}
