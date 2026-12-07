//! Time the terminal client in a pseudo-terminal: launch to first frame, and
//! keypress to paint. A frame ends with the synchronized-output end mark. The
//! harness answers the color and mode queries that the client sends at start.

use std::fs::File;
use std::io::{self, Read, Write};
use std::os::fd::{AsRawFd, FromRawFd, OwnedFd};
use std::os::unix::process::CommandExt;
use std::path::Path;
use std::process::{Child, Command, Stdio};
use std::time::{Duration, Instant};

const COLS: u16 = 120;
const ROWS: u16 = 40;
const FRAME_END: &[u8] = b"\x1b[?2026l";
const KEEP: usize = 32;

/// The samples of one run, in milliseconds.
#[derive(Debug, Default)]
pub(crate) struct Times {
    pub(crate) first_frame: Vec<f64>,
    pub(crate) key_to_paint: Vec<f64>,
}

/// What the client gets to reach the gateway.
#[derive(Debug)]
pub(crate) struct Target<'a> {
    pub(crate) client: &'a Path,
    pub(crate) gateway: &'a str,
    pub(crate) token: &'a str,
    pub(crate) session: &'a str,
    pub(crate) home: &'a Path,
}

pub(crate) fn measure(target: &Target<'_>, reps: usize) -> io::Result<Times> {
    std::fs::create_dir_all(target.home)?;
    let mut times = Times::default();
    for _ in 0..reps {
        let mut terminal = Terminal::open(target)?;
        let result = (|| {
            let first = terminal.frame_after(terminal.started, Duration::from_secs(30))?;
            times
                .first_frame
                .push(first.duration_since(terminal.started).as_secs_f64() * 1e3);
            terminal.quiet(Duration::from_millis(500))?;
            for key in *b"hello" {
                let sent = Instant::now();
                terminal.master.write_all(&[key])?;
                let painted = terminal.frame_after(sent, Duration::from_secs(10))?;
                times
                    .key_to_paint
                    .push(painted.duration_since(sent).as_secs_f64() * 1e3);
                terminal.quiet(Duration::from_millis(150))?;
            }
            Ok::<_, io::Error>(())
        })();
        terminal.close();
        result?;
    }
    Ok(times)
}

#[derive(Debug)]
struct Terminal {
    child: Child,
    master: File,
    started: Instant,
    frames: Vec<Instant>,
    tail: Vec<u8>,
}

impl Terminal {
    fn open(target: &Target<'_>) -> io::Result<Self> {
        let (master, slave) = openpty()?;
        let started = Instant::now();
        let mut command = Command::new(target.client);
        command
            .args(["--gateway", target.gateway, "--gateway-token", target.token])
            .args(["--session-id", target.session])
            .env_clear()
            .env("HOME", target.home)
            .env("VIS_HOME", target.home)
            .env("PATH", "/usr/bin:/bin")
            .env("TERM", "xterm-256color")
            .env("COLORTERM", "truecolor")
            .env("TZ", "UTC")
            .env("VIS_TUI_LOCAL_GATEWAY", "")
            .stdin(Stdio::from(slave.try_clone()?))
            .stdout(Stdio::from(slave.try_clone()?))
            .stderr(Stdio::from(slave));
        // SAFETY: the hook runs in the child before exec and calls only
        // async-signal-safe functions.
        unsafe {
            command.pre_exec(controlling_terminal);
        }
        let child = command.spawn()?;
        Ok(Self {
            child,
            master: File::from(master),
            started,
            frames: Vec::new(),
            tail: Vec::new(),
        })
    }

    /// Read what is ready within `timeout`. Return false when nothing came.
    fn pump(&mut self, timeout: Duration) -> io::Result<bool> {
        let mut poll = libc::pollfd {
            fd: self.master.as_raw_fd(),
            events: libc::POLLIN,
            revents: 0,
        };
        let millis = i32::try_from(timeout.as_millis()).unwrap_or(i32::MAX);
        // SAFETY: one valid pollfd for the call.
        if unsafe { libc::poll(&raw mut poll, 1, millis) } <= 0 {
            return Ok(false);
        }
        let mut buffer = vec![0_u8; 65536];
        let count = self.master.read(&mut buffer)?;
        if count == 0 {
            return Err(io::Error::other("the client closed its terminal"));
        }
        let now = Instant::now();
        let mut window = std::mem::take(&mut self.tail);
        let old = window.len();
        window.extend_from_slice(buffer.get(..count).unwrap_or_default());
        for (query, answer) in queries() {
            for _ in ends_after(&window, query, old) {
                self.master.write_all(answer)?;
            }
        }
        for _ in ends_after(&window, FRAME_END, old) {
            self.frames.push(now);
        }
        let keep = window.len().saturating_sub(KEEP);
        self.tail = window.split_off(keep);
        Ok(true)
    }

    fn frame_after(&mut self, after: Instant, timeout: Duration) -> io::Result<Instant> {
        let deadline = Instant::now()
            .checked_add(timeout)
            .unwrap_or_else(Instant::now);
        loop {
            if let Some(at) = self.frames.iter().find(|at| **at > after) {
                return Ok(*at);
            }
            let left = deadline.saturating_duration_since(Instant::now());
            if left.is_zero() {
                return Err(io::Error::other("no frame before the deadline"));
            }
            self.pump(left.min(Duration::from_millis(50)))?;
        }
    }

    /// Wait until no output comes for `quiet`, for at most ten seconds.
    fn quiet(&mut self, quiet: Duration) -> io::Result<()> {
        let deadline = Instant::now()
            .checked_add(Duration::from_secs(10))
            .unwrap_or_else(Instant::now);
        let mut last = Instant::now();
        while Instant::now() < deadline {
            if self.pump(Duration::from_millis(20))? {
                last = Instant::now();
            } else if last.elapsed() >= quiet {
                break;
            }
        }
        Ok(())
    }

    fn close(mut self) {
        let _ = self.child.kill();
        let _ = self.child.wait();
    }
}

/// The startup queries of the client and the answers of a plain dark terminal.
/// A real terminal answers them at once. The client waits up to 150 ms for them.
fn queries() -> [(&'static [u8], &'static [u8]); 9] {
    [
        (b"\x1b[6n", b"\x1b[1;1R"),
        (b"\x1b[?2027$p", b"\x1b[?2027;0$y"),
        (b"\x1b]10;?\x07", b"\x1b]10;rgb:ffff/ffff/ffff\x1b\\"),
        (b"\x1b]10;?\x1b\\", b"\x1b]10;rgb:ffff/ffff/ffff\x1b\\"),
        (b"\x1b]11;?\x07", b"\x1b]11;rgb:0000/0000/0000\x1b\\"),
        (b"\x1b]11;?\x1b\\", b"\x1b]11;rgb:0000/0000/0000\x1b\\"),
        (b"\x1b]111;?\x07", b"\x1b]111;rgb:0000/0000/0000\x1b\\"),
        (b"\x1b]111;?\x1b\\", b"\x1b]111;rgb:0000/0000/0000\x1b\\"),
        (b"\x1b[?996n", b"\x1b[?997;1n"),
    ]
}

/// The end offsets of each `needle` in `window` that end after `old`.
fn ends_after<'a>(
    window: &'a [u8],
    needle: &'a [u8],
    old: usize,
) -> impl Iterator<Item = usize> + 'a {
    window
        .windows(needle.len())
        .enumerate()
        .filter(move |(_, part)| *part == needle)
        .map(move |(start, _)| start.saturating_add(needle.len()))
        .filter(move |end| *end > old)
}

/// Make the child a session leader with the pseudo-terminal on stdin as its
/// controlling terminal.
fn controlling_terminal() -> io::Result<()> {
    // SAFETY: setsid takes no arguments.
    if unsafe { libc::setsid() } < 0 {
        return Err(io::Error::last_os_error());
    }
    // The request type of ioctl is the type of TIOCSCTTY on Linux only.
    #[cfg(target_os = "linux")]
    let request = libc::TIOCSCTTY;
    #[cfg(not(target_os = "linux"))]
    let request = libc::TIOCSCTTY.into();
    // SAFETY: descriptor 0 is the pseudo-terminal and TIOCSCTTY takes an int.
    if unsafe { libc::ioctl(0, request, 0) } < 0 {
        return Err(io::Error::last_os_error());
    }
    Ok(())
}

fn openpty() -> io::Result<(OwnedFd, OwnedFd)> {
    let mut master = -1;
    let mut slave = -1;
    let size = libc::winsize {
        ws_row: ROWS,
        ws_col: COLS,
        ws_xpixel: 0,
        ws_ypixel: 0,
    };
    // SAFETY: the out pointers are valid, and the name buffer and termios are null.
    let status = unsafe {
        libc::openpty(
            &raw mut master,
            &raw mut slave,
            std::ptr::null_mut(),
            std::ptr::null_mut(),
            std::ptr::from_ref(&size).cast_mut(),
        )
    };
    if status != 0 {
        return Err(io::Error::last_os_error());
    }
    // SAFETY: openpty returned two new descriptors that nothing else owns.
    let master = unsafe { OwnedFd::from_raw_fd(master) };
    // SAFETY: as above.
    let slave = unsafe { OwnedFd::from_raw_fd(slave) };
    Ok((master, slave))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn counts_only_new_frame_ends() {
        let window = b"ab\x1b[?2026lcd\x1b[?2026l";
        assert_eq!(ends_after(window, FRAME_END, 0).count(), 2);
        assert_eq!(ends_after(window, FRAME_END, 12).count(), 1);
        assert_eq!(ends_after(b"\x1b[6n\x1b[6n", b"\x1b[6n", 0).count(), 2);
    }
}
