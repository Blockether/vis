//! Learn the end of a process from the system. No loop asks for it.

use super::WorkerProcess;
use std::{
    io,
    process::{Child, ExitStatus},
    thread,
    time::{Duration, Instant},
};
use vis_codec::signal::Signal;

/// Block until the process `pid` ended, for `time` at most. True when it ended. The process
/// can be any process of this user. A child is not reaped, and its status can be read next.
pub fn wait(pid: u32, time: Duration) -> io::Result<bool> {
    system::wait(pid, Instant::now().checked_add(time))
}

/// A signal that is set when the process `pid` ended, for a wait on more than one thing.
/// Where the system cannot tell the end, it is set at once: read the status again then.
pub fn watch(pid: u32) -> io::Result<Signal> {
    let ended = Signal::default();
    let signal = ended.clone();
    thread::Builder::new()
        .name("vis-exit".into())
        .stack_size(64 * 1024)
        .spawn(move || {
            drop(system::wait(pid, None));
            signal.set();
        })?;
    Ok(ended)
}

/// Wait for the end of a child, for `time` at most. `None` when it still runs.
pub fn reap(child: &mut Child, time: Duration) -> io::Result<Option<ExitStatus>> {
    match child.try_wait()? {
        None if wait(child.id(), time)? => child.wait().map(Some),
        status => Ok(status),
    }
}

/// Wait for the end of a worker and of its output, for `time` at most. `None` when it still runs.
pub fn settle(child: &mut dyn WorkerProcess, time: Duration) -> io::Result<Option<ExitStatus>> {
    let end = Instant::now().checked_add(time);
    let mut has_ended = child.reaped();
    let mut drain = Duration::from_millis(1);
    loop {
        if let Some(status) = child.try_wait()? {
            return Ok(Some(status));
        }
        let rest = end.map_or(Duration::MAX, left);
        if rest.is_zero() {
            return Ok(None);
        }
        if has_ended {
            // Its output pumps give no signal. They end soon after the process.
            thread::sleep(drain.min(rest));
            drain = drain.saturating_mul(2).min(Duration::from_millis(50));
        } else {
            has_ended = wait(child.id(), rest)?;
        }
    }
}

/// The time until `end`.
fn left(end: Instant) -> Duration {
    end.saturating_duration_since(Instant::now())
}

#[cfg(unix)]
mod system {
    use super::{Instant, io, left};
    use rustix::{
        io::Errno,
        process::{Pid, WaitId, WaitIdOptions, waitid},
    };

    pub(super) fn wait(pid: u32, end: Option<Instant>) -> io::Result<bool> {
        let Some(pid) = i32::try_from(pid).ok().and_then(Pid::from_raw) else {
            return Err(io::ErrorKind::InvalidInput.into());
        };
        if !gone(pid, end)? {
            return Ok(false);
        }
        // macOS tells the end just before the status can be read. This is no child: ECHILD.
        let options = WaitIdOptions::EXITED | WaitIdOptions::NOWAIT;
        rustix::io::retry_on_intr(|| waitid(WaitId::Pid(pid), options)).ok();
        Ok(true)
    }

    #[cfg(target_os = "macos")]
    fn gone(pid: Pid, end: Option<Instant>) -> io::Result<bool> {
        use rustix::event::kqueue::{
            Event, EventFilter, EventFlags, ProcessEvents, kevent, kqueue,
        };
        let queue = kqueue()?;
        let filter = EventFilter::Proc {
            pid,
            flags: ProcessEvents::EXIT,
        };
        let flags = EventFlags::ADD | EventFlags::ONESHOT;
        let mut changes = &[Event::new(filter, flags, std::ptr::null_mut())][..];
        let mut events = Vec::with_capacity(1);
        loop {
            let time = end.map(left);
            let spare = rustix::buffer::spare_capacity(&mut events);
            // SAFETY: the one event names a process, not a file descriptor.
            match unsafe { kevent(&queue, changes, spare, time) } {
                Ok(0) => return Ok(false),
                Ok(_) => return refusal(&events),
                Err(Errno::SRCH) => return Ok(true),
                // The system added the event before it was interrupted.
                Err(Errno::INTR) => changes = &[],
                Err(error) => return Err(error.into()),
            }
        }
    }

    /// The one event tells the end, or why the system refused the filter.
    #[cfg(target_os = "macos")]
    fn refusal(events: &[rustix::event::kqueue::Event]) -> io::Result<bool> {
        use rustix::event::kqueue::EventFlags;
        let refused = events
            .iter()
            .find(|event| event.flags().contains(EventFlags::ERROR));
        match refused.map(|event| i32::try_from(event.data()).unwrap_or_default()) {
            None => Ok(true),
            Some(code) if code == Errno::SRCH.raw_os_error() => Ok(true),
            Some(code) => Err(io::Error::from_raw_os_error(code)),
        }
    }

    #[cfg(target_os = "linux")]
    fn gone(pid: Pid, end: Option<Instant>) -> io::Result<bool> {
        use rustix::{
            event::{PollFd, PollFlags, Timespec, poll},
            process::{PidfdFlags, pidfd_open},
        };
        let process = match pidfd_open(pid, PidfdFlags::empty()) {
            Err(Errno::SRCH) => return Ok(true),
            process => process?,
        };
        loop {
            let time = end.and_then(|end| Timespec::try_from(left(end)).ok());
            let mut files = [PollFd::new(&process, PollFlags::IN)];
            match poll(&mut files, time.as_ref()) {
                Ok(count) => return Ok(count > 0),
                Err(Errno::INTR) => {}
                Err(error) => return Err(error.into()),
            }
        }
    }
}

#[cfg(windows)]
mod system {
    use super::{Instant, io, left};
    use std::os::windows::io::{AsRawHandle, FromRawHandle, OwnedHandle};
    use windows_sys::Win32::{
        Foundation::{ERROR_INVALID_PARAMETER, WAIT_FAILED, WAIT_OBJECT_0},
        System::Threading::{INFINITE, OpenProcess, PROCESS_SYNCHRONIZE, WaitForSingleObject},
    };

    pub(super) fn wait(pid: u32, end: Option<Instant>) -> io::Result<bool> {
        // SAFETY: OpenProcess uses scalar arguments and returns a fresh handle or null.
        let process = unsafe { OpenProcess(PROCESS_SYNCHRONIZE, 0, pid) };
        if process.is_null() {
            let error = io::Error::last_os_error();
            let gone = error.raw_os_error() == i32::try_from(ERROR_INVALID_PARAMETER).ok();
            return if gone { Ok(true) } else { Err(error) };
        }
        // SAFETY: OpenProcess gave this handle to us alone.
        let process = unsafe { OwnedHandle::from_raw_handle(process) };
        loop {
            // Round up, so that a short rest does not become a wait of zero.
            let time = end.map_or(INFINITE, |end| {
                u32::try_from(left(end).as_nanos().div_ceil(1_000_000))
                    .unwrap_or(INFINITE)
                    .min(INFINITE - 1)
            });
            // SAFETY: the handle is open until the function ends.
            match unsafe { WaitForSingleObject(process.as_raw_handle(), time) } {
                WAIT_OBJECT_0 => return Ok(true),
                WAIT_FAILED => return Err(io::Error::last_os_error()),
                _ if end.is_some_and(|end| left(end).is_zero()) => return Ok(false),
                _ => {}
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::process::{Command, Stdio};
    use vis_codec::future::wait_at_most;

    const LONG: Duration = Duration::from_secs(60);

    /// A child that runs until its input closes.
    fn child() -> Child {
        let mut command = if cfg!(windows) {
            Command::new("findstr")
        } else {
            Command::new("cat")
        };
        if cfg!(windows) {
            command.arg("x");
        }
        command
            .stdin(Stdio::piped())
            .stdout(Stdio::null())
            .spawn()
            .unwrap()
    }

    #[test]
    fn a_running_child_uses_up_the_time_and_its_end_wakes() {
        let mut child = child();
        assert!(!wait(child.id(), Duration::from_millis(1)).unwrap());
        assert!(reap(&mut child, Duration::ZERO).unwrap().is_none());
        let input = child.stdin.take();
        let closer = thread::spawn(move || drop(input));
        assert!(reap(&mut child, LONG).unwrap().is_some());
        closer.join().unwrap();
        // The status stays, and a process that is gone counts as ended.
        assert!(reap(&mut child, LONG).unwrap().is_some());
    }

    #[test]
    fn a_watch_leaves_the_status_to_the_owner() {
        let mut child = child();
        let ended = watch(child.id()).unwrap();
        assert!(!ended.is_set());
        child.kill().unwrap();
        assert_eq!(wait_at_most(ended.wait(), LONG), Some(()));
        assert!(!child.try_wait().unwrap().unwrap().success());
    }

    #[cfg(unix)]
    #[test]
    fn a_process_that_is_no_child_can_be_awaited() {
        use std::io::{BufRead, BufReader};
        // The shell tells the PID of its own child, which ends with the shared input. Some
        // shells give a background child /dev/null as input 0, so it reads a copy of the pipe.
        let mut shell = Command::new("/bin/sh")
            .args(["-c", "exec 3<&0; cat <&3 >/dev/null & echo $!; wait"])
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .spawn()
            .unwrap();
        let mut line = String::new();
        BufReader::new(shell.stdout.take().unwrap())
            .read_line(&mut line)
            .unwrap();
        let pid = line.trim().parse().unwrap();
        assert!(!wait(pid, Duration::from_millis(1)).unwrap());
        drop(shell.stdin.take());
        assert!(wait(pid, LONG).unwrap());
        assert!(reap(&mut shell, LONG).unwrap().is_some());
    }

    #[test]
    fn a_child_that_ended_before_the_wait_is_seen() {
        for _ in 0..50 {
            let mut child = child();
            drop(child.stdin.take());
            assert!(wait(child.id(), LONG).unwrap());
            assert!(child.try_wait().unwrap().is_some());
        }
    }
}
