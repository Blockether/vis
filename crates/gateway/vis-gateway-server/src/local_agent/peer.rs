//! Authenticate both ends of a local-agent connection before sending or reading data.
//!
//! This checks the connecting process, not its command line or each message.
//! It does not defend against an unconfined same-user process that can execute
//! Vis as a proxy, inject code into Vis, or acquire a verified descriptor.
//! Worker confinement must deny access to the agent independently of this check.
//! macOS requires visible Seatbelt state and a valid code signature (including ad hoc).
//! Linux requires `SO_PEERPIDFD`, trusted procfs, matching checked namespaces, and
//! `NoNewPrivs: 0`. These signals are not a complete assessment of process confinement.

use std::io;
use tokio::net::UnixStream;

#[cfg(any(target_os = "linux", target_os = "macos"))]
use std::os::fd::{AsRawFd, RawFd};

#[cfg(any(target_os = "linux", target_os = "macos"))]
pub(super) fn verify(stream: &UnixStream) -> io::Result<()> {
    close_on_exec(stream.as_raw_fd())?;
    platform::verify(stream)
}

#[cfg(not(any(target_os = "linux", target_os = "macos")))]
pub(super) fn verify(_stream: &UnixStream) -> io::Result<()> {
    Err(io::Error::new(
        io::ErrorKind::Unsupported,
        "local agent peer verification is unavailable",
    ))
}

#[cfg(any(target_os = "linux", target_os = "macos"))]
fn denied(reason: &'static str) -> io::Error {
    io::Error::new(io::ErrorKind::PermissionDenied, reason)
}

#[cfg(any(target_os = "linux", target_os = "macos"))]
fn close_on_exec(fd: RawFd) -> io::Result<()> {
    // SAFETY: F_GETFD takes no third argument and does not change the descriptor.
    let flags = unsafe { libc::fcntl(fd, libc::F_GETFD) };
    if flags < 0 {
        return Err(io::Error::last_os_error());
    }
    if flags & libc::FD_CLOEXEC != libc::FD_CLOEXEC {
        return Err(denied("local agent descriptor is inheritable"));
    }
    Ok(())
}

#[cfg(any(target_os = "linux", target_os = "macos"))]
fn socket_option<const N: usize>(fd: RawFd, level: i32, option: i32) -> io::Result<[u32; N]> {
    let mut words = [0; N];
    let expected =
        libc::socklen_t::try_from(std::mem::size_of_val(&words)).map_err(io::Error::other)?;
    let mut len = expected;
    // SAFETY: the initialized buffer has capacity for `len` bytes; all u32 bit patterns are valid.
    if unsafe { libc::getsockopt(fd, level, option, words.as_mut_ptr().cast(), &raw mut len) } != 0
    {
        return Err(io::Error::last_os_error());
    }
    if len != expected {
        return Err(denied("invalid local agent peer credential length"));
    }
    Ok(words)
}

#[cfg(target_os = "linux")]
mod platform {
    use super::{UnixStream, close_on_exec, denied, socket_option};
    use std::{
        fs, io,
        os::{
            fd::{AsRawFd, FromRawFd, OwnedFd},
            unix::fs::MetadataExt,
        },
        path::Path,
    };

    pub(super) fn verify(stream: &UnixStream) -> io::Result<()> {
        let peer = stream.peer_cred()?;
        // SAFETY: geteuid has no arguments or preconditions.
        if peer.uid() != unsafe { libc::geteuid() } {
            return Err(denied("local agent peer UID differs"));
        }
        let pid = peer
            .pid()
            .filter(|pid| *pid > 0)
            .ok_or_else(|| denied("local agent peer has no PID"))?;
        // Linux 6.5+. A pidfd from the socket identifies the original peer even
        // if its numeric PID is recycled. Never open a pidfd by numeric PID here.
        let [peer_fd] = socket_option(stream.as_raw_fd(), libc::SOL_SOCKET, libc::SO_PEERPIDFD)?;
        let peer_fd = i32::try_from(peer_fd).map_err(io::Error::other)?;
        // SAFETY: SO_PEERPIDFD returned a new owned close-on-exec descriptor.
        let peer_fd = unsafe { OwnedFd::from_raw_fd(peer_fd) };
        close_on_exec(peer_fd.as_raw_fd())?;
        require_live(&peer_fd)?;
        // A trusted procfs mounted for our PID namespace supplies the live executable
        // inode (not a path that could have been replaced) and worker attributes.
        if fs::read_link("/proc/self")? != Path::new(&pid_of_self().to_string()) {
            return Err(denied(
                "procfs does not match the local agent PID namespace",
            ));
        }
        let root = format!("/proc/{pid}");
        if !same_inode(
            &fs::metadata(format!("{root}/exe"))?,
            &fs::metadata("/proc/self/exe")?,
        ) {
            return Err(denied("local agent peer executable differs"));
        }
        for ns in ["mnt", "user", "pid", "net", "ipc", "uts"] {
            if !same_inode(
                &fs::metadata(format!("{root}/ns/{ns}"))?,
                &fs::metadata(format!("/proc/self/ns/{ns}"))?,
            ) {
                return Err(denied("local agent peer namespace differs"));
            }
        }
        let status = fs::read_to_string(format!("{root}/status"))?;
        if status
            .lines()
            .find_map(|line| line.strip_prefix("NoNewPrivs:"))
            .map(str::trim)
            != Some("0")
        {
            return Err(denied(
                "local agent peer has no_new_privs set or unavailable",
            ));
        }
        require_live(&peer_fd)
    }

    fn pid_of_self() -> libc::pid_t {
        // SAFETY: getpid has no arguments or preconditions.
        unsafe { libc::getpid() }
    }

    fn same_inode(a: &fs::Metadata, b: &fs::Metadata) -> bool {
        a.dev() == b.dev() && a.ino() == b.ino()
    }

    fn require_live(pidfd: &OwnedFd) -> io::Result<()> {
        let mut poll_fd = libc::pollfd {
            fd: pidfd.as_raw_fd(),
            events: libc::POLLIN,
            revents: 0,
        };
        // SAFETY: poll_fd is one initialized poll entry and the call does not block.
        match unsafe { libc::poll(&raw mut poll_fd, 1, 0) } {
            0 => Ok(()),
            -1 => Err(io::Error::last_os_error()),
            _ => Err(denied("local agent peer is no longer live")),
        }
    }
}

#[cfg(target_os = "macos")]
mod platform {
    use super::{UnixStream, denied, socket_option};
    use std::{ffi::CStr, io, os::fd::AsRawFd, ptr};

    const CS_OPS_STATUS: u32 = 0;
    const CS_OPS_CDHASH: u32 = 5;
    const CS_VALID: u32 = 1;
    const CDHASH_LEN: usize = 20;

    #[repr(C)]
    struct AuditToken([u32; 8]);

    unsafe extern "C" {
        fn csops(pid: libc::pid_t, ops: u32, output: *mut libc::c_void, size: usize)
        -> libc::c_int;
        fn csops_audittoken(
            pid: libc::pid_t,
            ops: u32,
            output: *mut libc::c_void,
            size: usize,
            token: *const AuditToken,
        ) -> libc::c_int;
        fn sandbox_check(
            pid: libc::pid_t,
            operation: *const libc::c_char,
            filter: libc::c_int,
            ...
        ) -> libc::c_int;
    }

    pub(super) fn verify(stream: &UnixStream) -> io::Result<()> {
        // The socket's audit token carries the effective UID, PID and PID version.
        // csops_audittoken binds both code-signing queries to that PID version.
        let token = AuditToken(socket_option(
            stream.as_raw_fd(),
            libc::SOL_LOCAL,
            libc::LOCAL_PEERTOKEN,
        )?);
        let peer_uid = token.0[1];
        // SAFETY: geteuid and getpid have no arguments or preconditions.
        let (uid, pid) = unsafe { (libc::geteuid(), libc::getpid()) };
        if peer_uid != uid {
            return Err(denied("local agent peer UID differs"));
        }
        let peer_pid = i32::try_from(token.0[5])
            .ok()
            .filter(|pid| *pid > 0)
            .ok_or_else(|| denied("local agent peer has no PID"))?;
        if executable_path(peer_pid)? != executable_path(pid)? {
            return Err(denied("local agent peer executable differs"));
        }
        // SAFETY: a null operation asks for sandbox attachment, with no filter arguments.
        if unsafe { sandbox_check(peer_pid, ptr::null(), 0) } != 0 {
            return Err(denied(
                "local agent peer is sandboxed or its state is unavailable",
            ));
        }
        // Require a valid kernel code signature (ad hoc is sufficient). A path alone
        // would accept a different program run from the old pathname after replacement.
        if code_hash(peer_pid, Some(&token))? != code_hash(pid, None)? {
            return Err(denied("local agent peer code signature differs"));
        }
        Ok(())
    }

    fn executable_path(pid: libc::pid_t) -> io::Result<Vec<u8>> {
        const CAPACITY: u32 = libc::PROC_PIDPATHINFO_MAXSIZE.unsigned_abs();
        let mut path = [0u8; CAPACITY as usize];
        // SAFETY: path has CAPACITY writable bytes.
        if unsafe { libc::proc_pidpath(pid, path.as_mut_ptr().cast(), CAPACITY) } <= 0 {
            return Err(io::Error::last_os_error());
        }
        let path = CStr::from_bytes_until_nul(&path).map_err(io::Error::other)?;
        if !path.to_bytes().starts_with(b"/") {
            return Err(denied("invalid local agent process path"));
        }
        Ok(path.to_bytes().to_vec())
    }

    fn code_hash(pid: libc::pid_t, token: Option<&AuditToken>) -> io::Result<[u8; CDHASH_LEN]> {
        let mut flags = 0u32;
        let mut hash = [0u8; CDHASH_LEN];
        // SAFETY: each output buffer has exactly the size required by its code-signing op.
        unsafe {
            query(
                pid,
                token,
                CS_OPS_STATUS,
                (&raw mut flags).cast(),
                size_of::<u32>(),
            )?;
            if flags & CS_VALID != CS_VALID {
                return Err(denied(
                    "local agent peer executable has no valid code signature",
                ));
            }
            query(
                pid,
                token,
                CS_OPS_CDHASH,
                hash.as_mut_ptr().cast(),
                hash.len(),
            )?;
        }
        Ok(hash)
    }

    unsafe fn query(
        pid: libc::pid_t,
        token: Option<&AuditToken>,
        operation: u32,
        output: *mut libc::c_void,
        size: usize,
    ) -> io::Result<()> {
        // SAFETY: caller provides a writable buffer of the size required by the operation.
        let result = unsafe {
            match token {
                Some(token) => csops_audittoken(pid, operation, output, size, ptr::from_ref(token)),
                None => csops(pid, operation, output, size),
            }
        };
        if result == 0 {
            Ok(())
        } else {
            Err(io::Error::last_os_error())
        }
    }
}

#[cfg(all(test, any(target_os = "linux", target_os = "macos")))]
mod tests {
    use super::{UnixStream, verify};
    use std::{env, fs, os::unix::fs::DirBuilderExt, path::PathBuf, time::Duration};
    use tokio::{
        io::{AsyncReadExt, AsyncWriteExt},
        net::UnixListener,
        process::Command,
        time::timeout,
    };

    const DEADLINE: Duration = Duration::from_secs(10);
    const CHILD_SOCKET: &str = "VIS_TEST_LOCAL_AGENT_PEER_SOCKET";

    struct Fixture(PathBuf);

    impl Fixture {
        fn new() -> Self {
            let nonce = getrandom::u64().unwrap();
            // Some platform temp paths are too long for sockaddr_un.
            let dir = PathBuf::from(format!("/tmp/vis-peer-{nonce:x}"));
            fs::DirBuilder::new().mode(0o700).create(&dir).unwrap();
            Self(dir)
        }

        fn socket(&self) -> PathBuf {
            self.0.join("agent")
        }
    }

    impl Drop for Fixture {
        fn drop(&mut self) {
            let _ = fs::remove_dir_all(&self.0);
        }
    }

    #[tokio::test]
    async fn accepts_the_same_executable_in_both_directions() {
        let fixture = Fixture::new();
        let socket = fixture.socket();
        let listener = UnixListener::bind(&socket).unwrap();
        let (_, module) = module_path!().split_once("::").unwrap();
        let test = format!("{module}::local_agent_peer_test_child");
        let mut child = Command::new(env::current_exe().unwrap())
            .args(["--exact", &test])
            .env(CHILD_SOCKET, socket)
            .kill_on_drop(true)
            .spawn()
            .unwrap();
        timeout(DEADLINE, async {
            let (mut stream, _) = listener.accept().await.unwrap();
            verify(&stream).unwrap();
            stream.write_u8(1).await.unwrap();
            assert_eq!(stream.read_u8().await.unwrap(), 2);
            assert!(child.wait().await.unwrap().success());
        })
        .await
        .unwrap();
    }

    #[tokio::test]
    async fn local_agent_peer_test_child() {
        let Some(socket) = env::var_os(CHILD_SOCKET) else {
            return;
        };
        let mut stream = UnixStream::connect(socket).await.unwrap();
        verify(&stream).unwrap();
        assert_eq!(stream.read_u8().await.unwrap(), 1);
        stream.write_u8(2).await.unwrap();
    }

    #[cfg(target_os = "macos")]
    #[tokio::test]
    async fn rejects_a_different_executable_with_the_same_uid() {
        let fixture = Fixture::new();
        let socket = fixture.socket();
        let listener = UnixListener::bind(&socket).unwrap();
        let mut child = Command::new("/usr/bin/nc")
            .arg("-U")
            .arg(&socket)
            .stdin(std::process::Stdio::piped())
            .kill_on_drop(true)
            .spawn()
            .unwrap();
        let (stream, _) = timeout(DEADLINE, listener.accept()).await.unwrap().unwrap();
        assert_eq!(
            verify(&stream).unwrap_err().to_string(),
            "local agent peer executable differs"
        );
        child.kill().await.unwrap();
    }
}
