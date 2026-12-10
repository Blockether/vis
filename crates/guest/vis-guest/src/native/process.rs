use crate::native::{
    Error, Result,
    net::{UnixListener, UnixStream},
};
#[cfg(unix)]
use std::{
    ffi::CString,
    os::{
        fd::AsRawFd,
        unix::{
            ffi::OsStrExt,
            fs::{MetadataExt, PermissionsExt},
        },
    },
};
use std::{
    fmt,
    fs::{self, File},
    io,
    path::{Path, PathBuf},
    process::{Command, ExitStatus, Stdio},
    sync::{Arc, mpsc},
    thread,
    time::{Duration, Instant},
};

const STOP_LIMIT: Duration = Duration::from_secs(10);
const TERM_GRACE: Duration = Duration::from_millis(200);
const POLL: Duration = Duration::from_millis(10);

include!("launch.rs");

#[derive(Debug)]
pub(crate) struct Process {
    child: Option<Box<dyn WorkerProcess>>,
    spawn_thread: Option<mpsc::Sender<()>>,
}

impl Process {
    pub(crate) fn spawn_package(
        launcher: Arc<dyn Launcher>,
        command: Command,
        purpose: LaunchPurpose,
        stdio: LaunchStdio,
        deadline: Instant,
    ) -> Result<Self> {
        let (send, receive) = mpsc::sync_channel(1);
        thread::Builder::new()
            .name("vis-runtime-spawn".into())
            .spawn(move || {
                let (keep_alive, park_thread) = mpsc::channel();
                let result = launcher.spawn(command, purpose, stdio).map(|child| Self {
                    child: Some(child),
                    spawn_thread: Some(keep_alive),
                });
                // Linux's parent-death signal follows the spawning thread.
                // Keep it alive until the process is reaped. A late spawn is
                // dropped (and reaped here) when the receiver is already gone.
                if send.send(result).is_ok() {
                    let _ = park_thread.recv();
                }
            })?;
        receive.receive_by(deadline, "spawn")?.map_err(Error::Io)
    }

    pub(crate) fn pid(&self) -> Option<u32> {
        self.child.as_ref().map(|child| child.id())
    }

    pub(crate) fn authenticate_peer(&self, stream: &UnixStream) -> io::Result<()> {
        super::net::require_peer(stream, |pid| {
            self.child
                .as_ref()
                .is_some_and(|child| child.is_peer_pid(pid))
        })
    }

    #[cfg(test)]
    pub(crate) fn id(&self) -> Option<u32> {
        self.child.as_ref().map(|child| child.id())
    }

    #[cfg(all(test, target_os = "linux"))]
    pub(crate) fn wait_until(
        &mut self,
        deadline: Instant,
        phase: &'static str,
    ) -> Result<ExitStatus> {
        let child = self.child.as_mut().expect("owned process");
        loop {
            if let Some(status) = child.try_wait()? {
                self.child = None;
                self.spawn_thread.take();
                return Ok(status);
            }
            if Instant::now() >= deadline {
                return Err(Error::Deadline(phase));
            }
            thread::sleep(POLL.min(deadline.saturating_duration_since(Instant::now())));
        }
    }

    pub(crate) fn stop(&mut self, scope: StopScope, close_peer: impl FnOnce()) -> Result<()> {
        let Some(mut child) = self.child.take() else {
            close_peer();
            return Ok(());
        };
        let deadline = Instant::now() + STOP_LIMIT;
        let spawn_thread = self.spawn_thread.take();
        let captured = child.capture_descendants(scope);
        close_peer();
        if scope == StopScope::Worker && wait_reaped(&mut *child, Instant::now() + TERM_GRACE) {
            return captured.map_err(Error::Io);
        }
        let term = child.signal(scope, false);
        let reaped = wait_reaped(&mut *child, Instant::now() + TERM_GRACE);
        // Force remaining descendants even when the worker already exited.
        let kill = if !reaped || scope == StopScope::Tree {
            child.signal(scope, true)
        } else {
            Ok(())
        };
        if !reaped && !wait_reaped(&mut *child, deadline) {
            // Keep the spawning thread alive while the process is reaped.
            thread::spawn(move || {
                let _spawn_thread = spawn_thread;
                let _ = child.wait();
            });
            return Err(Error::Deadline("shutdown"));
        }
        captured.and(term).and(kill).map_err(Error::Io)
    }

    pub(crate) fn accept(
        &mut self,
        listener: &UnixListener,
        deadline: Instant,
    ) -> Result<UnixStream> {
        listener.set_nonblocking(true)?;
        loop {
            if let Some(child) = self.child.as_mut()
                && child.try_wait()?.is_some()
            {
                return Err(Error::Exited);
            }
            if Instant::now() >= deadline {
                return Err(Error::Deadline("connection"));
            }
            match listener.accept() {
                Ok((stream, _)) => {
                    stream.set_nonblocking(false)?;
                    return Ok(stream);
                }
                Err(e) if e.kind() == io::ErrorKind::WouldBlock => {}
                Err(e) if e.kind() == io::ErrorKind::Interrupted => continue,
                Err(e) => return Err(e.into()),
            }
            #[cfg(windows)]
            thread::sleep(POLL.min(deadline.saturating_duration_since(Instant::now())));
            #[cfg(unix)]
            let mut fd = libc::pollfd {
                fd: listener.as_raw_fd(),
                events: libc::POLLIN,
                revents: 0,
            };
            #[cfg(unix)]
            let timeout = deadline
                .saturating_duration_since(Instant::now())
                .as_millis()
                .min(100) as i32;
            // SAFETY: fd lives for this call and listener owns the descriptor.
            #[cfg(unix)]
            if unsafe { libc::poll(&mut fd, 1, timeout) } < 0 {
                let error = io::Error::last_os_error();
                if error.kind() != io::ErrorKind::Interrupted {
                    return Err(error.into());
                }
            }
        }
    }
}

fn wait_reaped(child: &mut dyn WorkerProcess, deadline: Instant) -> bool {
    loop {
        if matches!(child.try_wait(), Ok(Some(_))) {
            return true;
        }
        if Instant::now() >= deadline {
            return false;
        }
        thread::sleep(POLL.min(deadline.saturating_duration_since(Instant::now())));
    }
}

impl Drop for Process {
    fn drop(&mut self) {
        let _ = self.stop(StopScope::Tree, || {});
    }
}

pub(crate) trait ReceiveDeadline<T> {
    fn receive_by(&self, deadline: Instant, phase: &'static str) -> Result<T>;
}

impl<T> ReceiveDeadline<T> for mpsc::Receiver<T> {
    fn receive_by(&self, deadline: Instant, phase: &'static str) -> Result<T> {
        self.recv_timeout(deadline.saturating_duration_since(Instant::now()))
            .map_err(|error| match error {
                mpsc::RecvTimeoutError::Timeout => Error::Deadline(phase),
                mpsc::RecvTimeoutError::Disconnected => Error::PeerLost,
            })
    }
}

/// A mode-0700 directory under a host-selected parent. Keep log evidence;
/// remove known transient files and remove only an empty directory on exit.
#[derive(Debug)]
pub(crate) struct PrivateDir(PathBuf);

impl PrivateDir {
    /// Windows: an exclusive new directory. It inherits the ACL of the user's
    /// temporary directory. The launcher grants the jailed worker access.
    #[cfg(windows)]
    pub(crate) fn make(root: &Path) -> Result<Self> {
        use std::sync::atomic::{AtomicU32, Ordering};
        static NEXT: AtomicU32 = AtomicU32::new(0);
        let nanos = std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .map_or(0, |time| time.subsec_nanos());
        for _ in 0..64 {
            let name = format!(
                "vis-rt-{:x}{:x}{:x}",
                std::process::id(),
                nanos,
                NEXT.fetch_add(1, Ordering::Relaxed)
            );
            let path = root.join(name);
            match fs::create_dir(&path) {
                Ok(()) => return Ok(Self(path)),
                Err(e) if e.kind() == io::ErrorKind::AlreadyExists => {}
                Err(e) => return Err(e.into()),
            }
        }
        Err(io::Error::from(io::ErrorKind::AlreadyExists).into())
    }

    #[cfg(windows)]
    pub(crate) fn control_root(configured: Option<&Path>) -> Result<PathBuf> {
        let root = configured.map_or_else(std::env::temp_dir, Path::to_path_buf);
        if !root.is_absolute() {
            return Err(Error::InvalidConfig("VIS_RUNTIME_DIR must be absolute"));
        }
        Ok(root)
    }

    #[cfg(unix)]
    pub(crate) fn make(root: &Path) -> Result<Self> {
        let bytes = root.join("vis-rt-XXXXXX");
        let mut template = CString::new(bytes.as_os_str().as_bytes())
            .map_err(|_| Error::InvalidConfig("directory path has a NUL"))?
            .into_bytes_with_nul();
        // SAFETY: mkdtemp edits this owned, mutable, terminated template in place.
        if unsafe { libc::mkdtemp(template.as_mut_ptr().cast()) }.is_null() {
            return Err(io::Error::last_os_error().into());
        }
        use std::{ffi::OsString, os::unix::ffi::OsStringExt};
        template.pop();
        Ok(Self(PathBuf::from(OsString::from_vec(template))))
    }

    pub(crate) fn path(&self) -> &Path {
        &self.0
    }

    #[cfg(unix)]
    pub(crate) fn control_root(configured: Option<&Path>) -> Result<PathBuf> {
        let Some(path) = configured else {
            return Ok("/tmp".into());
        };
        if !path.is_absolute() {
            return Err(Error::InvalidConfig("VIS_RUNTIME_DIR must be absolute"));
        }
        let canonical = path.canonicalize()?;
        let mut normalized = PathBuf::new();
        for part in path.components() {
            if part == std::path::Component::ParentDir {
                normalized.pop();
            } else {
                normalized.push(part.as_os_str());
            }
        }
        if canonical != normalized {
            return Err(Error::InvalidConfig(
                "VIS_RUNTIME_DIR must not contain a symbolic link",
            ));
        }
        let metadata = fs::metadata(&canonical)?;
        // SAFETY: geteuid takes no inputs and returns the effective user ID.
        if !metadata.is_dir()
            || metadata.uid() != unsafe { libc::geteuid() }
            || metadata.permissions().mode() & 0o022 != 0
        {
            return Err(Error::InvalidConfig(
                "VIS_RUNTIME_DIR must be a directory writable only by its owner",
            ));
        }
        if cfg!(target_os = "macos")
            && let Ok(short) = canonical.strip_prefix("/private/tmp")
        {
            return Ok(Path::new("/tmp").join(short));
        }
        Ok(canonical)
    }
}

impl Drop for PrivateDir {
    fn drop(&mut self) {
        let _ = fs::remove_dir(&self.0);
    }
}

#[cfg(test)]
mod tests;
