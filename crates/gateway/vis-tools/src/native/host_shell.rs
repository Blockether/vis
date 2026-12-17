use crate::native::{FileAuthority, Scope, shell};
use crate::{
    Access, Caller, Error, Policy as _, ShellDoor, ShellRequest,
    native::{Launcher, ShellChild},
};
use std::{path::Path, sync::Arc};
use vis_guest::jail::files::Authority;

/// A session shell without the OS jail. The host selects it only when the
/// configuration does not turn on `jail.enabled`, as the manual describes:
/// Bash (PowerShell on Windows) then runs with the permissions and the environment of the user. The
/// Vis file rules still check the working folder.
#[expect(
    missing_debug_implementations,
    reason = "trait object fields have no Debug"
)]
pub struct HostShell {
    pub scope: Scope,
    pub authority: Arc<dyn Authority + Send + Sync>,
    pub environment: Box<dyn shell::Environment>,
    /// The session descriptor socket. Without it a launch refuses `pass_fds`.
    #[cfg(any(target_os = "macos", target_os = "linux"))]
    pub descriptors: Option<Arc<crate::native::FdChannel>>,
}

/// Received descriptors and the child numbers they take, in `pass_fds` order.
#[cfg(any(target_os = "macos", target_os = "linux"))]
type Passed = Vec<(std::os::fd::OwnedFd, i32)>;
/// Windows host shells take no descriptors.
#[cfg(windows)]
struct NoDescriptors;
#[cfg(windows)]
type Passed = NoDescriptors;

impl HostShell {
    fn prepare(
        &self,
        caller: &Caller,
        request: &ShellRequest,
    ) -> Result<(String, std::collections::BTreeMap<String, String>, Passed), Error> {
        let authority = FileAuthority {
            scope: &self.scope,
            live: self.authority.as_ref(),
        };
        let cwd = authority.path(caller, Access::Execute, &request.cwd.path)?;
        shell::check_cwd(&cwd.path, &request.cwd.path)?;
        if !request.jail_requests.is_empty() && request.door != ShellDoor::JailedExtension {
            return Err(Error::tool("This shell door does not take jail grants."));
        }
        if request.pass_fds.iter().any(|&target| target < 3) {
            return Err(Error::tool(
                "pass_fds: a target cannot be descriptor 0, 1 or 2.",
            ));
        }
        let env = shell::resolve(
            self.environment.as_ref(),
            caller,
            Path::new(&cwd.path),
            request,
            self.scope.scratch.as_deref(),
        )?;
        let passed = self.receive(&request.pass_fds)?;
        Ok((cwd.path, env, passed))
    }

    /// Take the runtime's descriptors for `targets`. Each one moves above every
    /// target, so mapping one never closes another before its turn.
    #[cfg(any(target_os = "macos", target_os = "linux"))]
    fn receive(&self, targets: &[i32]) -> Result<Passed, Error> {
        let Some(highest) = targets.iter().max() else {
            return Ok(Vec::new());
        };
        let received = self
            .descriptors
            .as_ref()
            .ok_or_else(|| Error::tool("pass_fds: this session has no descriptor channel."))?
            .receive(targets.len())?;
        received
            .iter()
            .zip(targets)
            .map(|(fd, &target)| {
                let above = rustix::io::fcntl_dupfd_cloexec(fd, highest.saturating_add(1))
                    .map_err(|error| Error::tool(format!("pass_fds: {error}.")))?;
                Ok((above, target))
            })
            .collect()
    }

    #[cfg(windows)]
    fn receive(&self, targets: &[i32]) -> Result<Passed, Error> {
        if !targets.is_empty() {
            return Err(Error::tool(
                "pass_fds is not supported by the Windows host shell.",
            ));
        }
        Ok(NoDescriptors)
    }
}

impl Launcher for HostShell {
    #[cfg(unix)]
    fn detach(&self, caller: &Caller, request: &ShellRequest) -> Result<(), Error> {
        use std::process::Stdio;
        if self.authority.policy().enabled {
            return Err(Error::tool("Detached shells require the jail to be off."));
        }
        let (cwd, env, passed) = self.prepare(caller, request)?;
        let mut command = shell::command(request, Path::new(&cwd), env)?;
        command
            .stdin(Stdio::null())
            .stdout(Stdio::null())
            .stderr(Stdio::null());
        new_session(&mut command);
        launch_ops(&mut command, &request.launch_ops);
        pass_fds(&mut command, passed);
        // Reserve the reaper before spawning. It owns no session resources.
        let (send, receive) = std::sync::mpsc::sync_channel(1);
        std::thread::Builder::new()
            .name("shell-reaper".into())
            .spawn(move || match command.spawn() {
                Ok(mut child) => {
                    drop(command);
                    // Reap the child even when the caller has gone away.
                    drop(send.send(Ok(())));
                    drop(child.wait());
                }
                Err(error) => {
                    drop(send.send(Err(error)));
                }
            })
            .map_err(|error| shell::launch_error(&error))?;
        receive
            .recv()
            .map_err(|_| Error::tool("Shell launch interrupted."))?
            .map_err(|error| shell::launch_error(&error))
    }

    fn launch(
        &self,
        caller: &Caller,
        request: &ShellRequest,
        output: crate::native::Output,
    ) -> Result<ShellChild, Error> {
        let (cwd, env, passed) = self.prepare(caller, request)?;
        #[cfg(windows)]
        let NoDescriptors = passed;
        #[cfg(windows)]
        return crate::native::windows::host_shell(request, Path::new(&cwd), env, output);
        #[cfg(unix)]
        launch_unix(request, Path::new(&cwd), env, passed, output)
    }
}

#[cfg(unix)]
fn new_session(command: &mut std::process::Command) {
    use std::os::unix::process::CommandExt;
    // SAFETY: setsid is async-signal-safe and the hook captures nothing.
    unsafe {
        command.pre_exec(|| rustix::process::setsid().map(|_| ()).map_err(Into::into));
    }
}

/// Map each received descriptor to its target in the child, without CLOEXEC.
/// The command owns the descriptors until it is dropped after the spawn.
#[cfg(unix)]
fn pass_fds(command: &mut std::process::Command, passed: Passed) {
    use std::os::{fd::AsRawFd, unix::process::CommandExt};
    if passed.is_empty() {
        return;
    }
    let hook = move || {
        for (source, target) in &passed {
            // SAFETY: dup2 is async-signal-safe; each source is open above every target.
            if unsafe { libc::dup2(source.as_raw_fd(), *target) } == -1 {
                return Err(std::io::Error::last_os_error());
            }
        }
        Ok(())
    };
    // SAFETY: the hook only calls dup2 and reads errno, both async-signal-safe.
    unsafe { command.pre_exec(hook) };
}

/// Run the declared POSIX steps in the child before exec, in order.
#[cfg(unix)]
fn launch_ops(command: &mut std::process::Command, ops: &[crate::ShellLaunchOp]) {
    use std::os::unix::process::CommandExt;
    if ops.is_empty() {
        return;
    }
    let ops = ops.to_vec();
    // SAFETY: each step calls only async-signal-safe functions on owned values.
    unsafe {
        command.pre_exec(move || {
            for op in &ops {
                apply_launch_op(*op)?;
            }
            Ok(())
        });
    }
}

#[cfg(unix)]
fn apply_launch_op(op: crate::ShellLaunchOp) -> std::io::Result<()> {
    use crate::{RlimitResource, ShellLaunchOp};
    let check = |code: libc::c_int| {
        if code == -1 {
            Err(std::io::Error::last_os_error())
        } else {
            Ok(())
        }
    };
    match op {
        // SAFETY: async-signal-safe calls with plain integer arguments.
        ShellLaunchOp::Setpgid => check(unsafe { libc::setpgid(0, 0) }),
        ShellLaunchOp::Umask(mask) => {
            let mask =
                libc::mode_t::try_from(mask).map_err(|_| std::io::ErrorKind::InvalidInput)?;
            // SAFETY: umask cannot fail.
            unsafe { libc::umask(mask) };
            Ok(())
        }
        ShellLaunchOp::Nice(step) => {
            // SAFETY: getpriority and setpriority are async-signal-safe.
            let now = unsafe { libc::getpriority(libc::PRIO_PROCESS, 0) };
            let value = now.saturating_add(step).min(19);
            // SAFETY: setpriority is async-signal-safe and takes no pointers.
            let set = unsafe { libc::setpriority(libc::PRIO_PROCESS, 0, value) };
            check(set)
        }
        ShellLaunchOp::Setrlimit {
            resource,
            soft,
            hard,
        } => {
            let resource = match resource {
                RlimitResource::As => libc::RLIMIT_AS,
                RlimitResource::Core => libc::RLIMIT_CORE,
                RlimitResource::Cpu => libc::RLIMIT_CPU,
                RlimitResource::Data => libc::RLIMIT_DATA,
                RlimitResource::Fsize => libc::RLIMIT_FSIZE,
                RlimitResource::Memlock => libc::RLIMIT_MEMLOCK,
                RlimitResource::Nofile => libc::RLIMIT_NOFILE,
                RlimitResource::Nproc => libc::RLIMIT_NPROC,
                RlimitResource::Stack => libc::RLIMIT_STACK,
            };
            let limit = libc::rlimit {
                rlim_cur: soft.unwrap_or(libc::RLIM_INFINITY),
                rlim_max: hard.unwrap_or(libc::RLIM_INFINITY),
            };
            // SAFETY: limit is a valid rlimit for this call.
            check(unsafe { libc::setrlimit(resource, &limit) })
        }
        ShellLaunchOp::ResetSignal(signal) => {
            // SAFETY: restoring the default action is async-signal-safe.
            if unsafe { libc::signal(signal, libc::SIG_DFL) } == libc::SIG_ERR {
                return Err(std::io::Error::last_os_error());
            }
            Ok(())
        }
    }
}

/// Run the command in its own process group. With a terminal, the child
/// gets a new session whose controlling terminal is a PTY.
#[cfg(unix)]
fn launch_unix(
    request: &ShellRequest,
    cwd: &Path,
    env: std::collections::BTreeMap<String, String>,
    passed: Passed,
    output: crate::native::Output,
) -> Result<ShellChild, Error> {
    use std::{os::unix::process::CommandExt, process::Stdio};
    let failed = |error| shell::launch_error(&error);
    let mut command = shell::command(request, cwd, env)?;
    pass_fds(&mut command, passed);
    if request.tty {
        return pty::spawn(command, output.log).map_err(failed);
    }
    command.stdin(if request.stdin_open || request.stdin.is_some() {
        Stdio::piped()
    } else {
        Stdio::null()
    });
    if request.session == crate::ShellSession::New {
        // setsid creates the supervised group and fails if we already lead one.
        new_session(&mut command);
    } else {
        command.process_group(0);
    }
    launch_ops(&mut command, &request.launch_ops);
    crate::native::spawn_copied(&mut command, output, |command| {
        ShellChild::from_group(command.spawn().map_err(failed)?)
    })
}

#[cfg(unix)]
mod pty {
    use crate::native::{OwnedShell, ShellChild};
    use rustix::{
        event::{PollFd, PollFlags, Timespec, poll},
        fs::{OFlags, open},
        io::Errno,
        process::{Pid, Signal, ioctl_tiocsctty, kill_process_group, setsid},
        pty::{OpenptFlags, grantpt, openpt, ptsname, unlockpt},
        termios::{Winsize, tcsetwinsize},
    };
    use std::{
        fs::File,
        io::{self, Read, Write},
        os::{fd::OwnedFd, unix::process::CommandExt},
        process::{Child, Command, ExitStatus, Stdio},
        sync::{
            Arc,
            atomic::{AtomicBool, Ordering},
        },
        thread::{self, JoinHandle},
    };

    const ROWS: u16 = 40;
    const COLUMNS: u16 = 120;
    const TICK: Timespec = Timespec {
        tv_sec: 0,
        tv_nsec: 25_000_000,
    };

    /// A Bash child on a PTY. Its output thread copies the PTY into the log.
    struct Terminal {
        child: Child,
        group: Pid,
        stop: Arc<AtomicBool>,
        copy: Option<JoinHandle<()>>,
    }

    impl Terminal {
        fn finish(&mut self) {
            self.stop.store(true, Ordering::Release);
            if let Some(copy) = self.copy.take() {
                let _ = copy.join();
            }
        }
    }

    impl OwnedShell for Terminal {
        fn id(&self) -> u32 {
            self.child.id()
        }
        fn signal_tree(&mut self, force: bool) -> io::Result<()> {
            kill_process_group(self.group, if force { Signal::KILL } else { Signal::TERM })
                .map_err(Into::into)
        }
        fn wait(&mut self) -> io::Result<ExitStatus> {
            let status = self.child.wait()?;
            self.finish();
            Ok(status)
        }
        fn try_wait(&mut self) -> io::Result<Option<ExitStatus>> {
            let status = self.child.try_wait()?;
            if status.is_some() {
                self.finish();
            }
            Ok(status)
        }
    }

    /// Open a PTY of 40 rows by 120 columns and start the command on it.
    pub(super) fn spawn(mut command: Command, output: File) -> io::Result<ShellChild> {
        let master = openpt(OpenptFlags::RDWR | OpenptFlags::NOCTTY)?;
        rustix::io::fcntl_setfd(&master, rustix::io::FdFlags::CLOEXEC)?;
        grantpt(&master)?;
        unlockpt(&master)?;
        let name = ptsname(&master, Vec::new())?;
        let terminal: OwnedFd = open(
            name.as_c_str(),
            OFlags::RDWR | OFlags::NOCTTY | OFlags::CLOEXEC,
            rustix::fs::Mode::empty(),
        )?;
        tcsetwinsize(
            &terminal,
            Winsize {
                ws_row: ROWS,
                ws_col: COLUMNS,
                ws_xpixel: 0,
                ws_ypixel: 0,
            },
        )?;
        command
            .stdin(Stdio::from(terminal.try_clone()?))
            .stdout(Stdio::from(terminal.try_clone()?))
            .stderr(Stdio::from(terminal));
        let hook = || -> io::Result<()> {
            setsid()?;
            // SAFETY: descriptor 0 is the terminal set as stdin above, open in the child.
            let terminal = unsafe { std::os::fd::BorrowedFd::borrow_raw(0) };
            ioctl_tiocsctty(terminal)?;
            Ok(())
        };
        // SAFETY: the hook makes only async-signal-safe system calls.
        unsafe {
            command.pre_exec(hook);
        }
        let child = command.spawn()?;
        // Close the parent's copies of the terminal, so the PTY ends with the child.
        drop(command);
        let Some(group) = i32::try_from(child.id()).ok().and_then(Pid::from_raw) else {
            return Err(io::Error::other("The PTY child has no process id."));
        };
        let input = File::from(master.try_clone()?);
        let stop = Arc::new(AtomicBool::new(false));
        let copy = copy(File::from(master), output, Arc::clone(&stop))?;
        Ok(ShellChild {
            child: Box::new(Terminal {
                child,
                group,
                stop,
                copy: Some(copy),
            }),
            stdin: Some(Box::new(input)),
        })
    }

    /// Copy the PTY into the log until the terminal closes, or shortly after
    /// the child exits when a background process keeps it open.
    fn copy(mut source: File, mut sink: File, stop: Arc<AtomicBool>) -> io::Result<JoinHandle<()>> {
        thread::Builder::new()
            .name("vis-bash-pty".into())
            .spawn(move || pump(&mut source, &mut sink, &stop))
    }

    /// The loop of `copy`.
    fn pump(source: &mut File, sink: &mut File, stop: &AtomicBool) {
        let mut buffer = [0; 8192];
        let mut idle_after_stop: u8 = 0;
        loop {
            let ready = {
                let mut fds = [PollFd::new(&*source, PollFlags::IN)];
                poll(&mut fds, Some(&TICK)).unwrap_or(0)
            };
            if ready == 0 {
                if stop.load(Ordering::Acquire) {
                    idle_after_stop = idle_after_stop.saturating_add(1);
                }
                if idle_after_stop > 4 {
                    return;
                }
                continue;
            }
            let chunk = match source.read(&mut buffer) {
                Ok(0) => return,
                Ok(count) => buffer.get(..count).unwrap_or_default(),
                Err(error) if error.raw_os_error() == Some(Errno::INTR.raw_os_error()) => continue,
                // Linux reports EIO when the last terminal descriptor closes.
                Err(_) => return,
            };
            if sink.write_all(chunk).is_err() {
                return;
            }
        }
    }
}

/// A shell that follows the live policy at each launch: the jail when
/// `jail.enabled` is on, else the host shell.
#[expect(
    missing_debug_implementations,
    reason = "trait object fields have no Debug"
)]
pub struct PolicyShell {
    pub jailed: crate::native::JailedShell,
    pub host: HostShell,
}

impl Launcher for PolicyShell {
    fn detach(&self, caller: &Caller, request: &ShellRequest) -> Result<(), Error> {
        self.host.detach(caller, request)
    }

    fn launch(
        &self,
        caller: &Caller,
        request: &ShellRequest,
        output: crate::native::Output,
    ) -> Result<ShellChild, Error> {
        if self.host.authority.policy().enabled {
            self.jailed.launch(caller, request, output)
        } else {
            self.host.launch(caller, request, output)
        }
    }
}

#[cfg(all(test, unix))]
mod tests {
    use super::*;
    use crate::{Namespace, PathGrant};
    use serde_json::{Map, Value};
    use std::{collections::BTreeMap, fs, path::PathBuf};
    use vis_guest::jail::files::Identity;

    struct Live(vis_policy::Policy);
    impl Authority for Live {
        fn policy(&self) -> vis_policy::Policy {
            self.0.clone()
        }
        fn held(&self, _: &Path, _: Option<Identity>) -> bool {
            false
        }
        fn gate(&self, _: vis_policy::Access, _: &Path) -> Result<(), String> {
            Ok(())
        }
    }
    struct Env;
    impl shell::Environment for Env {
        fn base(&self, _: &Caller, _: &Path) -> Result<BTreeMap<String, String>, Error> {
            Ok([("PATH".to_owned(), "/usr/bin:/bin".to_owned())].into())
        }
        fn source(
            &self,
            _: &Caller,
            _: &Path,
            _: &str,
            _: &str,
            _: &Map<String, Value>,
        ) -> Option<String> {
            None
        }
    }

    fn host(temp: &Path) -> (HostShell, Caller, PathBuf) {
        let root_dir = temp.join("project");
        fs::create_dir_all(&root_dir).unwrap();
        let root_dir = fs::canonicalize(root_dir).unwrap();
        let shell = HostShell {
            scope: Scope {
                session: "s".into(),
                namespace: Namespace("ns".into()),
                root: root_dir.clone(),
                scratch: None,
                home: temp.to_path_buf(),
            },
            authority: Arc::new(Live(vis_policy::Policy::default())),
            environment: Box::new(Env),
            descriptors: None,
        };
        let caller = Caller {
            session: "s".into(),
            namespace: Namespace("ns".into()),
            call: None,
        };
        (shell, caller, root_dir)
    }

    fn run(shell: &HostShell, caller: &Caller, request: &ShellRequest, log: &Path) -> String {
        let mut child = shell
            .launch(caller, request, crate::native::Output::create(log).unwrap())
            .unwrap();
        if let (Some(data), false) = (&request.stdin, request.tty) {
            let mut input = child.stdin.take().expect("a stdin pipe for the bytes");
            std::io::Write::write_all(&mut input, data).unwrap();
        }
        assert!(child.child.wait().unwrap().success());
        fs::read_to_string(log).unwrap()
    }

    #[test]
    fn new_session_keeps_the_child_under_group_supervision() {
        use rustix::process::{Pid, getsid};
        let temp = std::env::temp_dir().join(format!("vis-host-session-{}", std::process::id()));
        let (shell, caller, root) = host(&temp);
        let request = ShellRequest {
            mode: crate::ShellMode::Program,
            door: ShellDoor::Sandbox,
            id: "1".into(),
            command: "/bin/cat".into(),
            cwd: PathGrant {
                path: root.to_string_lossy().into_owned(),
                display: String::new(),
            },
            environment: crate::ShellEnvironment::Inherit,
            env: Map::new(),
            jail_requests: Map::new(),
            tty: false,
            session: crate::ShellSession::New,
            stdin: None,
            stdin_open: true,
            args: Vec::new(),
            timeout_ms: None,
            launch_ops: Vec::new(),
            pass_fds: Vec::new(),
        };
        let output = crate::native::Output::create(&temp.join("out.log")).unwrap();
        let mut child = shell.launch(&caller, &request, output).unwrap();
        let pid = Pid::from_raw(child.child.id() as i32).unwrap();
        let session = getsid(Some(pid)).unwrap();
        child.child.signal_tree(true).unwrap();
        assert!(!child.child.wait().unwrap().success());
        fs::remove_dir_all(temp).unwrap();
        assert_eq!(session, pid);
    }

    #[test]
    fn detached_shell_survives_its_parent() {
        const ROOT: &str = "VIS_TEST_DETACHED_SHELL_ROOT";
        if let Some(path) = std::env::var_os(ROOT) {
            let (mut shell, caller, root) = host(Path::new(&path));
            let request = ShellRequest {
                mode: crate::ShellMode::Script,
                door: ShellDoor::Sandbox,
                id: String::new(),
                command: "for i in {1..100}; do if test -f go; then echo output; echo done > result; exit; fi; sleep .05; done".into(),
                cwd: PathGrant { path: root.to_string_lossy().into_owned(), display: String::new() },
                environment: crate::ShellEnvironment::Inherit,
                env: Map::new(), jail_requests: Map::new(), tty: false, session: crate::ShellSession::Default, stdin: None, stdin_open: false,
                args: Vec::new(), timeout_ms: None, launch_ops: Vec::new(), pass_fds: Vec::new(),
            };
            shell.authority = Arc::new(Live(vis_policy::Policy {
                enabled: true,
                ..Default::default()
            }));
            assert!(shell.detach(&caller, &request).is_err());
            shell.authority = Arc::new(Live(vis_policy::Policy::default()));
            shell.detach(&caller, &request).unwrap();
            return;
        }
        let temp = std::env::temp_dir().join(format!("vis-detach-{}", std::process::id()));
        let status = std::process::Command::new(std::env::current_exe().unwrap())
            .arg("detached_shell_survives_its_parent")
            .env(ROOT, &temp)
            .status()
            .unwrap();
        assert!(status.success());
        let root = temp.join("project");
        fs::write(root.join("go"), "").unwrap();
        for _ in 0..100 {
            if fs::read_to_string(root.join("result")).is_ok_and(|s| s == "done\n") {
                fs::remove_dir_all(temp).unwrap();
                return;
            }
            std::thread::sleep(std::time::Duration::from_millis(30));
        }
        panic!("Detached shell did not survive its parent");
    }

    #[test]
    fn bash_gets_a_real_terminal_stdin_bytes_and_literal_words() {
        let temp = std::env::temp_dir().join(format!("vis-host-tty-{}", std::process::id()));
        let (shell, caller, root_dir) = host(&temp);
        let log = temp.join("out.log");
        let request = |command: &str| ShellRequest {
            mode: crate::ShellMode::Script,
            door: ShellDoor::Sandbox,
            id: "1".into(),
            command: command.into(),
            cwd: PathGrant {
                path: root_dir.to_string_lossy().into_owned(),
                display: String::new(),
            },
            environment: crate::ShellEnvironment::Inherit,
            env: Map::new(),
            jail_requests: Map::new(),
            tty: false,
            session: crate::ShellSession::Default,
            stdin: None,
            stdin_open: false,
            args: Vec::new(),
            timeout_ms: None,
            launch_ops: Vec::new(),
            pass_fds: Vec::new(),
        };
        let mut clean = ShellRequest {
            mode: crate::ShellMode::Program,
            environment: crate::ShellEnvironment::Replace,
            ..request("env")
        };
        assert_eq!(run(&shell, &caller, &clean, &log), "");
        clean.env.insert("ONLY".into(), "a b".into());
        assert_eq!(run(&shell, &caller, &clean, &log), "ONLY=a b\n");
        clean.env.insert("LD_PRELOAD".into(), "blocked".into());
        assert!(shell.prepare(&caller, &clean).is_err());
        let terminal = ShellRequest {
            tty: true,
            ..request("[ -t 0 ] && [ -t 1 ] && [ -t 2 ] && stty size")
        };
        assert_eq!(run(&shell, &caller, &terminal, &log), "40 120\r\n");
        let pipes = request("[ -t 0 ] || [ -t 1 ] || echo none");
        assert_eq!(run(&shell, &caller, &pipes, &log), "none\n");
        let empty = request("cat; echo end");
        assert_eq!(run(&shell, &caller, &empty, &log), "end\n");
        let fed = ShellRequest {
            stdin: Some(b"one\ntwo".to_vec()),
            ..request("cat; echo; echo end")
        };
        assert_eq!(run(&shell, &caller, &fed, &log), "one\ntwo\nend\n");
        let words = ShellRequest {
            args: vec!["a b".into(), "$HOME".into(), "'q'".into(), String::new()],
            ..request("printf '<%s>'")
        };
        let direct = ShellRequest {
            mode: crate::ShellMode::Program,
            args: vec!["%s".into(), "$(echo expanded)".into()],
            ..request("/usr/bin/printf")
        };
        assert_eq!(run(&shell, &caller, &direct, &log), "$(echo expanded)");
        assert_eq!(run(&shell, &caller, &words, &log), "<a b><$HOME><'q'><>");
        let _ = fs::remove_dir_all(&temp);
    }

    #[test]
    fn bash_reads_outside_the_session_root_without_the_jail() {
        let temp = std::env::temp_dir().join(format!("vis-host-shell-{}", std::process::id()));
        let (root_dir, outside) = (temp.join("project"), temp.join("outside"));
        for dir in [&root_dir, &outside] {
            fs::create_dir_all(dir).unwrap();
        }
        let root_dir = fs::canonicalize(root_dir).unwrap();
        fs::write(outside.join("note.txt"), "outside\n").unwrap();
        let scope = Scope {
            session: "s".into(),
            namespace: Namespace("ns".into()),
            root: root_dir.clone(),
            scratch: None,
            home: temp.clone(),
        };
        let shell = HostShell {
            scope,
            authority: Arc::new(Live(vis_policy::Policy {
                enabled: true,
                ..vis_policy::Policy::default()
            })),
            environment: Box::new(Env),
            descriptors: None,
        };
        let caller = Caller {
            session: "s".into(),
            namespace: Namespace("ns".into()),
            call: None,
        };
        let log = temp.join("out.log");
        let request = |command: String, cwd: &Path| ShellRequest {
            mode: crate::ShellMode::Script,
            door: ShellDoor::Sandbox,
            id: "1".into(),
            command,
            cwd: PathGrant {
                path: cwd.to_string_lossy().into_owned(),
                display: String::new(),
            },
            environment: crate::ShellEnvironment::Inherit,
            env: Map::new(),
            jail_requests: Map::new(),
            tty: false,
            session: crate::ShellSession::Default,
            stdin: None,
            stdin_open: false,
            args: Vec::new(),
            timeout_ms: None,
            launch_ops: Vec::new(),
            pass_fds: Vec::new(),
        };
        let read = format!("cat {}", outside.join("note.txt").display());
        let mut child = shell
            .launch(
                &caller,
                &request(read.clone(), &root_dir),
                crate::native::Output::create(&log).unwrap(),
            )
            .unwrap();
        assert!(child.child.wait().unwrap().success());
        assert_eq!(fs::read_to_string(&log).unwrap(), "outside\n");
        let refused = shell.launch(
            &caller,
            &request(read, &PathBuf::from("/")),
            crate::native::Output::create(&log).unwrap(),
        );
        let _ = fs::remove_dir_all(&temp);
        assert!(refused.is_err());
    }

    #[test]
    fn the_policy_shell_follows_jail_enabled_at_each_launch() {
        let Some(resources) = std::env::var_os("VIS_JAIL_TEST_RESOURCES") else {
            eprintln!("Skip: set VIS_JAIL_TEST_RESOURCES.");
            return;
        };
        let temp = std::env::temp_dir().join(format!("vis-policy-shell-{}", std::process::id()));
        let (root_dir, outside) = (temp.join("project"), temp.join("outside"));
        for dir in [&root_dir, &outside] {
            fs::create_dir_all(dir).unwrap();
        }
        let (root_dir, outside) = (
            fs::canonicalize(root_dir).unwrap(),
            fs::canonicalize(outside).unwrap(),
        );
        let scope = Scope {
            session: "s".into(),
            namespace: Namespace("ns".into()),
            root: root_dir.clone(),
            scratch: Some(root_dir.clone()),
            home: temp.clone(),
        };
        let run = |enabled: bool| {
            let authority: Arc<dyn Authority + Send + Sync> = Arc::new(Live(vis_policy::Policy {
                enabled,
                ..vis_policy::Policy::default()
            }));
            let shell = PolicyShell {
                jailed: crate::native::JailedShell {
                    jail: vis_guest::jail::Jail::load(Path::new(&resources), &root_dir).unwrap(),
                    scope: scope.clone(),
                    authority: authority.clone(),
                    temp: root_dir.clone(),
                    environment: Box::new(Env),
                    unix_connect: vec![],
                    egress: vis_policy::Egress::Off,
                    descriptors: None,
                },
                host: HostShell {
                    scope: scope.clone(),
                    authority,
                    environment: Box::new(Env),
                    descriptors: None,
                },
            };
            let caller = Caller {
                session: "s".into(),
                namespace: Namespace("ns".into()),
                call: None,
            };
            let request = ShellRequest {
                mode: crate::ShellMode::Script,
                door: ShellDoor::Sandbox,
                id: "1".into(),
                command: format!("ls {}", outside.display()),
                cwd: PathGrant {
                    path: root_dir.to_string_lossy().into_owned(),
                    display: String::new(),
                },
                environment: crate::ShellEnvironment::Inherit,
                env: Map::new(),
                jail_requests: Map::new(),
                tty: false,
                session: crate::ShellSession::Default,
                stdin: None,
                stdin_open: false,
                args: Vec::new(),
                timeout_ms: None,
                launch_ops: Vec::new(),
                pass_fds: Vec::new(),
            };
            let log = root_dir.join(format!("log-{enabled}"));
            let mut child = shell
                .launch(
                    &caller,
                    &request,
                    crate::native::Output::create(&log).unwrap(),
                )
                .unwrap();
            child.child.wait().unwrap().success()
        };
        let modes = [run(false), run(true)];
        let _ = fs::remove_dir_all(&temp);
        assert_eq!(modes, [true, false]);
    }

    #[test]
    fn the_jailed_shell_maps_received_descriptors_to_pass_fds() {
        use rustix::net::{SendAncillaryBuffer, SendAncillaryMessage, SendFlags, sendmsg};
        use std::{io::Read, mem::MaybeUninit, os::fd::AsFd};
        let Some(resources) = std::env::var_os("VIS_JAIL_TEST_RESOURCES") else {
            eprintln!("Skip: set VIS_JAIL_TEST_RESOURCES.");
            return;
        };
        let temp = std::env::temp_dir().join(format!("vis-pass-fds-{}", std::process::id()));
        let root_dir = temp.join("project");
        fs::create_dir_all(&root_dir).unwrap();
        let root_dir = fs::canonicalize(root_dir).unwrap();
        let scope = Scope {
            session: "s".into(),
            namespace: Namespace("ns".into()),
            root: root_dir.clone(),
            scratch: Some(root_dir.clone()),
            home: temp.clone(),
        };
        let (channel, runtime) = crate::native::FdChannel::pair().unwrap();
        let shell = |descriptors| crate::native::JailedShell {
            jail: vis_guest::jail::Jail::load(Path::new(&resources), &root_dir).unwrap(),
            scope: scope.clone(),
            authority: Arc::new(Live(vis_policy::Policy {
                enabled: true,
                ..vis_policy::Policy::default()
            })),
            temp: root_dir.clone(),
            environment: Box::new(Env),
            unix_connect: vec![],
            egress: vis_policy::Egress::Off,
            descriptors,
        };
        let caller = Caller {
            session: "s".into(),
            namespace: Namespace("ns".into()),
            call: None,
        };
        let request = ShellRequest {
            mode: crate::ShellMode::Script,
            door: ShellDoor::Sandbox,
            id: "1".into(),
            command: "printf passed >&7".into(),
            cwd: PathGrant {
                path: root_dir.to_string_lossy().into_owned(),
                display: String::new(),
            },
            environment: crate::ShellEnvironment::Inherit,
            env: Map::new(),
            jail_requests: Map::new(),
            tty: false,
            session: crate::ShellSession::Default,
            stdin: None,
            stdin_open: false,
            args: Vec::new(),
            timeout_ms: None,
            launch_ops: Vec::new(),
            pass_fds: vec![7],
        };
        let output = || crate::native::Output::create(&root_dir.join("log")).unwrap();
        let refused = shell(None)
            .launch(&caller, &request, output())
            .err()
            .unwrap();
        assert!(
            format!("{refused:?}").contains("no descriptor channel"),
            "{refused:?}"
        );

        let (mut reader, writer) = std::io::pipe().unwrap();
        let mut space = [MaybeUninit::uninit(); rustix::cmsg_space!(ScmRights(1))];
        let mut control = SendAncillaryBuffer::new(&mut space);
        let fds = [writer.as_fd()];
        assert!(control.push(SendAncillaryMessage::ScmRights(&fds)));
        let sequence = 1_u64.to_le_bytes();
        let payload = [std::io::IoSlice::new(&sequence)];
        sendmsg(&runtime, &payload, &mut control, SendFlags::empty()).unwrap();
        drop(writer);
        let mut child = shell(Some(Arc::new(channel)))
            .launch(&caller, &request, output())
            .unwrap();
        assert!(child.child.wait().unwrap().success());
        let mut text = String::new();
        reader.read_to_string(&mut text).unwrap();
        let _ = fs::remove_dir_all(&temp);
        assert_eq!(text, "passed");
    }

    #[test]
    fn the_host_shell_maps_received_descriptors_to_pass_fds() {
        use rustix::net::{SendAncillaryBuffer, SendAncillaryMessage, SendFlags, sendmsg};
        use std::{io::Read, mem::MaybeUninit, os::fd::AsFd};
        let temp = std::env::temp_dir().join(format!("vis-host-pass-fds-{}", std::process::id()));
        let (mut shell, caller, root_dir) = host(&temp);
        let request = ShellRequest {
            mode: crate::ShellMode::Script,
            door: ShellDoor::Sandbox,
            id: "1".into(),
            command: "printf passed >&7; printf four >&4".into(),
            cwd: PathGrant {
                path: root_dir.to_string_lossy().into_owned(),
                display: String::new(),
            },
            environment: crate::ShellEnvironment::Inherit,
            env: Map::new(),
            jail_requests: Map::new(),
            tty: false,
            session: crate::ShellSession::Default,
            stdin: None,
            stdin_open: false,
            args: Vec::new(),
            timeout_ms: None,
            launch_ops: Vec::new(),
            pass_fds: vec![4, 7],
        };
        let output = || crate::native::Output::create(&temp.join("log")).unwrap();
        let refused = shell.launch(&caller, &request, output()).err().unwrap();
        assert!(
            format!("{refused:?}").contains("no descriptor channel"),
            "{refused:?}"
        );
        let low = ShellRequest {
            pass_fds: vec![2],
            ..request.clone()
        };
        let (channel, runtime) = crate::native::FdChannel::pair().unwrap();
        shell.descriptors = Some(Arc::new(channel));
        let refused = shell.launch(&caller, &low, output()).err().unwrap();
        assert!(format!("{refused:?}").contains("0, 1 or 2"), "{refused:?}");

        let (mut seven, seven_writer) = std::io::pipe().unwrap();
        let (mut four, four_writer) = std::io::pipe().unwrap();
        let mut space = [MaybeUninit::uninit(); rustix::cmsg_space!(ScmRights(2))];
        let mut control = SendAncillaryBuffer::new(&mut space);
        let fds = [four_writer.as_fd(), seven_writer.as_fd()];
        assert!(control.push(SendAncillaryMessage::ScmRights(&fds)));
        let sequence = 1_u64.to_le_bytes();
        let payload = [std::io::IoSlice::new(&sequence)];
        sendmsg(&runtime, &payload, &mut control, SendFlags::empty()).unwrap();
        drop((four_writer, seven_writer));
        let mut child = shell.launch(&caller, &request, output()).unwrap();
        assert!(child.child.wait().unwrap().success());
        let (mut a, mut b) = (String::new(), String::new());
        seven.read_to_string(&mut a).unwrap();
        four.read_to_string(&mut b).unwrap();
        let _ = fs::remove_dir_all(&temp);
        assert_eq!((a.as_str(), b.as_str()), ("passed", "four"));
    }
}
