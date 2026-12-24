use crate::native::{Error, Result};
use std::{
    fmt,
    fs::File,
    io,
    path::{Path, PathBuf},
    process::{Command, ExitStatus, Stdio},
    sync::{Arc, mpsc},
    thread,
    time::{Duration, Instant},
};

const STOP_LIMIT: Duration = Duration::from_secs(10);
const TERM_GRACE: Duration = Duration::from_millis(200);

fn after(limit: Duration) -> Instant {
    let now = Instant::now();
    now.checked_add(limit).unwrap_or(now)
}
const POLL: Duration = Duration::from_millis(10);

include!("launch.rs");

#[derive(Debug)]
pub(crate) struct Process {
    child: Option<Box<dyn WorkerProcess>>,
    #[cfg(target_os = "linux")]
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
        // Keep arguments and environment out of diagnostics. Both can hold secrets.
        let paths = match &purpose {
            LaunchPurpose::Session { run_dir } => Some((
                command.get_program().to_owned(),
                command.get_current_dir().map(Path::to_owned),
                run_dir.clone(),
            )),
            LaunchPurpose::Version | LaunchPurpose::Extension { .. } => None,
        };
        let (send, receive) = mpsc::sync_channel(1);
        thread::Builder::new()
            .name("vis-runtime-spawn".into())
            .spawn(move || {
                #[cfg(target_os = "linux")]
                let (keep_alive, park_thread) = mpsc::channel();
                let result = launcher.spawn(command, purpose, stdio).map(|child| Self {
                    child: Some(child),
                    #[cfg(target_os = "linux")]
                    spawn_thread: Some(keep_alive),
                });
                // If the caller timed out, dropping the result stops the late child.
                drop(send.send(result));
                // Linux's parent-death signal follows the spawning thread.
                #[cfg(target_os = "linux")]
                let _ = park_thread.recv();
            })
            .map_err(|e| io::Error::new(e.kind(), format!("create runtime spawn thread: {e}")))?;
        receive.receive_by(deadline, "spawn")?.map_err(|error| {
            let Some((program, cwd, run_dir)) = paths else {
                return Error::Io(error);
            };
            Error::Io(io::Error::new(
                error.kind(),
                format!(
                    "spawn session program={} cwd={cwd:?} run_dir={}: {error}",
                    program.to_string_lossy().escape_debug(),
                    run_dir.to_string_lossy().escape_debug()
                ),
            ))
        })
    }

    pub(crate) fn take_control(&mut self) -> io::Result<ControlPipes> {
        self.child
            .as_mut()
            .and_then(|child| child.take_control())
            .ok_or_else(|| io::Error::other("Missing worker protocol pipes"))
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

    /// Stop the worker and return its status. The status is its own if it ended
    /// before this call.
    pub(crate) fn stop(
        &mut self,
        scope: StopScope,
        close_peer: impl FnOnce(),
    ) -> Result<Option<ExitStatus>> {
        let Some(mut child) = self.child.take() else {
            close_peer();
            return Ok(None);
        };
        let deadline = after(STOP_LIMIT);
        #[cfg(target_os = "linux")]
        let spawn_thread = self.spawn_thread.take();
        let captured = child.capture_descendants(scope);
        close_peer();
        if scope == StopScope::Worker
            && let Some(status) = wait_reaped(&mut *child, after(TERM_GRACE))
        {
            return captured.map(|()| Some(status)).map_err(Error::Io);
        }
        let term = child.signal(scope, false);
        let mut status = wait_reaped(&mut *child, after(TERM_GRACE));
        // Force remaining descendants even when the worker already exited.
        let kill = if status.is_none() || scope == StopScope::Tree {
            child.signal(scope, true)
        } else {
            Ok(())
        };
        if status.is_none() {
            status = wait_reaped(&mut *child, deadline);
        }
        if status.is_none() {
            // Keep the spawning thread alive while the process is reaped. When the system
            // refuses a thread, the killed process stays unreaped until the gateway ends.
            drop(thread::Builder::new().spawn(move || {
                #[cfg(target_os = "linux")]
                let _spawn_thread = spawn_thread;
                drop(child.wait());
            }));
            return Err(Error::Deadline("shutdown"));
        }
        captured
            .and(term)
            .and(kill)
            .map(|()| status)
            .map_err(Error::Io)
    }
}

fn wait_reaped(child: &mut dyn WorkerProcess, deadline: Instant) -> Option<ExitStatus> {
    loop {
        if let Ok(Some(status)) = child.try_wait() {
            return Some(status);
        }
        if Instant::now() >= deadline {
            return None;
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

#[cfg(test)]
mod tests;
