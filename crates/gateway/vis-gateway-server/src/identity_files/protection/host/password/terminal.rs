//! Interactive input and display for a local installation. Never reads a pipe.
use super::{Conflict, StoreError};
use crate::client_proof::enrollment::{ClientPurpose, Surface, Target};
use std::fs::{File, OpenOptions};
use std::io::{self, Read, Write};
use std::os::fd::{AsFd, AsRawFd, BorrowedFd};
use std::os::unix::fs::OpenOptionsExt;
use std::sync::Mutex;
use std::sync::atomic::{AtomicU32, Ordering};
use zeroize::{Zeroize, Zeroizing};

const MAX_BYTES: usize = 1024;
static READER: Mutex<()> = Mutex::new(());
const SIGNALS: [libc::c_int; 5] = [
    libc::SIGHUP,
    libc::SIGINT,
    libc::SIGQUIT,
    libc::SIGTERM,
    libc::SIGTSTP,
];
static INTERRUPTED: AtomicU32 = AtomicU32::new(CLOSED);

#[derive(Clone, Copy, Debug)]
pub(crate) enum Input {
    Setup,
    Unlock,
    Recovery,
}

impl crate::identity_files::bootstrap::DeviceReview {
    /// Terminal callback for LocalDevices::finish and LocalDevices::revoke.
    pub(in crate::identity_files) fn confirm(&self) -> Result<String, StoreError> {
        use crate::client_proof::portal::hex;
        use crate::identity_files::bootstrap::DeviceAction;
        let action = match self.action {
            DeviceAction::Enroll => "Enroll owner device. Compare the digest on the new device.",
            DeviceAction::Revoke => "Revoke owner device. Check the client ID before confirming.",
        };
        let message = format!(
            "{action}\r\nGateway: {}\r\nOwner: {}\r\nClient: {}\r\nSurface: {:?} / {:?}\r\nDigest: {}\r\nEnter the digest to confirm: ",
            hex(self.target.gateway.as_bytes()),
            hex(self.target.human.as_bytes()),
            hex(self.target.client.as_bytes()),
            self.target.surface,
            self.target.client_purpose,
            self.confirmation
        );
        let response = hidden_input(message.as_bytes(), false)?;
        String::from_utf8(response.to_vec()).map_err(|_| Conflict)
    }
}

/// Setup asks for confirmation. Unlock reads one hidden line from the foreground terminal.
pub(crate) fn input(mode: Input) -> Result<Zeroizing<Vec<u8>>, StoreError> {
    let message: &[u8] = match mode {
        Input::Setup => b"Choose Vis passphrase: ",
        Input::Unlock => b"Unlock Vis identity: ",
        Input::Recovery => b"Vis Recovery Key: ",
    };
    hidden_input(message, matches!(mode, Input::Setup))
}

pub(crate) fn consent(
    plan: &crate::identity_files::bootstrap::StoragePlan<'_>,
    database: &std::path::Path,
) -> Result<(), StoreError> {
    let escaped = |path: &std::path::Path| {
        path.to_str()
            .map(|text| text.escape_default().to_string())
            .ok_or(Conflict)
    };
    let notice = format!(
        "{}\r\nHome: \"{}\"\r\nNew database: \"{}\"\r\nEnroll a new local CLI device as owner.\r\nType ACTIVATE to initialize LOCAL: ",
        plan.notice(),
        escaped(plan.home)?,
        escaped(database)?
    );
    if hidden_input(notice.as_bytes(), false)?.as_slice() != b"ACTIVATE" {
        return Err(Conflict);
    }
    Ok(())
}

/// Display the private invitation as a link and QR code only on the controlling TTY.
pub(crate) fn show_pair_link(link: &str) -> Result<(), StoreError> {
    use qrcode::{EcLevel, QrCode, render::unicode::Dense1x2};

    // Only print an ASCII URI, never terminal controls or extra lines.
    if link.is_empty() || !link.bytes().all(|byte| matches!(byte, b'!'..=b'~')) {
        return Err(Conflict);
    }
    let qr = QrCode::with_error_correction_level(link.as_bytes(), EcLevel::L)
        .map_err(|_| Conflict)?
        .render::<Dense1x2>()
        .build();
    use std::fmt::Write as _;
    let mut display =
        format!("Open this link in Companion Web, or scan the QR code:\r\n{link}\r\n");
    // Black modules on white, independent of the terminal theme. Reset before each newline.
    for row in qr.lines() {
        write!(display, "\x1b[30;107m{row}\x1b[0m\r\n").map_err(|_| Conflict)?;
    }
    with_terminal_output(|tty| write_pair_display(tty, display.as_bytes()))
}

fn write_pair_display(tty: &mut File, mut bytes: &[u8]) -> Result<(), StoreError> {
    use std::time::{Duration, Instant};

    // A dense QR may fill the nonblocking TTY's buffer. Bound the wait and recheck foreground.
    let deadline = Instant::now() + Duration::from_secs(2);
    while !bytes.is_empty() {
        foreground(tty.as_fd())?;
        if Instant::now() >= deadline {
            return Err(Conflict);
        }
        match tty.write(bytes) {
            Ok(count) if count > 0 => bytes = &bytes[count..],
            Err(err) if err.kind() == io::ErrorKind::Interrupted => (),
            Err(err) if err.kind() == io::ErrorKind::WouldBlock => {
                std::thread::sleep(Duration::from_millis(5));
            }
            _ => return Err(Conflict),
        }
    }
    Ok(())
}

/// Require the operator to confirm LOCAL owner access using the code shown in the browser.
pub(crate) fn approve_browser(
    target: Target,
    number: &str,
    deadline: std::time::Instant,
) -> Result<(), StoreError> {
    use crate::client_proof::portal::hex;

    if target.surface != Surface::Browser
        || target.client_purpose != ClientPurpose::Interactive
        || number.len() != 6
        || !number.bytes().all(|byte| byte.is_ascii_digit())
    {
        return Err(Conflict);
    }
    let message = format!(
        "Pair Companion Web as LOCAL owner. This browser can sign in as the owner.\r\n\
         Gateway: {}\r\nOwner: {}\r\nClient: {}\r\nSurface: {:?} / {:?}\r\n\
         Type the 6-digit code shown in Companion Web (input hidden): ",
        hex(target.gateway.as_bytes()),
        hex(target.human.as_bytes()),
        hex(target.client.as_bytes()),
        target.surface,
        target.client_purpose,
    );
    if timed_input(message.as_bytes(), false, Some(deadline))?.as_slice() != number.as_bytes() {
        return Err(Conflict);
    }
    Ok(())
}

pub(crate) fn hidden_input(
    message: &[u8],
    confirm: bool,
) -> Result<Zeroizing<Vec<u8>>, StoreError> {
    timed_input(message, confirm, None)
}

fn timed_input(
    message: &[u8],
    confirm: bool,
    deadline: Option<std::time::Instant>,
) -> Result<Zeroizing<Vec<u8>>, StoreError> {
    let _reader = READER.try_lock().map_err(|_| Conflict)?;
    let source = File::from(
        std::io::stdin()
            .as_fd()
            .try_clone_to_owned()
            .map_err(|_| Conflict)?,
    );
    foreground(source.as_fd())?;
    let _mask = JobControl::block()?;
    let mut terminal = terminal_output()?;
    let signals = Signals::install()?;
    let mut hidden = Hidden::enter(source.as_fd())?;
    let result = read_passphrase(
        message,
        confirm,
        deadline,
        &source,
        &mut terminal,
        &hidden.original,
    );
    hidden.restore()?;
    signals.finish()?;
    result
}

pub(super) fn display_recovery(key: &[u8]) -> Result<(), StoreError> {
    with_terminal_output(|tty| {
        tty.write_all(b"Save this Recovery Key offline. It will not be shown again.\r\n")
            .and_then(|()| tty.write_all(key))
            .and_then(|()| tty.write_all(b"\r\n"))
            .map_err(|_| Conflict)
    })
}

fn with_terminal_output(
    write: impl FnOnce(&mut File) -> Result<(), StoreError>,
) -> Result<(), StoreError> {
    let _reader = READER.try_lock().map_err(|_| Conflict)?;
    let _mask = JobControl::block()?;
    write(&mut terminal_output()?)
}

fn terminal_output() -> Result<File, StoreError> {
    let tty = OpenOptions::new()
        .write(true)
        .custom_flags(libc::O_NOCTTY | libc::O_NONBLOCK)
        .open("/dev/tty")
        .map_err(|_| Conflict)?;
    foreground(tty.as_fd())?;
    Ok(tty)
}

pub(crate) fn available() -> bool {
    foreground(std::io::stdin().as_fd()).is_ok()
}

fn foreground(fd: BorrowedFd<'_>) -> Result<(), StoreError> {
    // SAFETY: fd is live. tcgetpgrp also rejects a tty outside this session's control.
    let foreground = unsafe { libc::tcgetpgrp(fd.as_raw_fd()) };
    // SAFETY: getpgrp has no arguments or preconditions.
    if foreground <= 0 || foreground != unsafe { libc::getpgrp() } {
        return Err(Conflict);
    }
    Ok(())
}

fn attributes(fd: BorrowedFd<'_>) -> Result<libc::termios, StoreError> {
    let mut value = std::mem::MaybeUninit::uninit();
    // SAFETY: fd is live and tcgetattr initializes value on success.
    if unsafe { libc::tcgetattr(fd.as_raw_fd(), value.as_mut_ptr()) } != 0 {
        return Err(Conflict);
    }
    // SAFETY: tcgetattr succeeded.
    Ok(unsafe { value.assume_init() })
}

fn apply(fd: BorrowedFd<'_>, value: &libc::termios) -> Result<(), StoreError> {
    loop {
        // SAFETY: fd and value are live. Flush pending input before changing echo.
        if unsafe { libc::tcsetattr(fd.as_raw_fd(), libc::TCSAFLUSH, value) } == 0 {
            return Ok(());
        }
        if io::Error::last_os_error().kind() != io::ErrorKind::Interrupted {
            return Err(Conflict);
        }
    }
}

struct Hidden<'a> {
    fd: BorrowedFd<'a>,
    original: libc::termios,
    active: bool,
}

impl<'a> Hidden<'a> {
    fn enter(fd: BorrowedFd<'a>) -> Result<Self, StoreError> {
        foreground(fd)?;
        let original = attributes(fd)?;
        let mut hidden = original;
        // SAFETY: hidden is initialized and exclusively borrowed.
        unsafe { libc::cfmakeraw(&raw mut hidden) };
        hidden.c_oflag = original.c_oflag;
        hidden.c_cflag = original.c_cflag;
        // Poll waits for the input; the read itself never waits if readiness changes.
        hidden.c_cc[libc::VMIN] = 0;
        hidden.c_cc[libc::VTIME] = 0;
        let guard = Self {
            fd,
            original,
            active: true,
        };
        apply(fd, &hidden)?;
        // POSIX allows a successful tcsetattr to apply only part of the request.
        let applied = attributes(fd)?;
        if applied.c_lflag & (libc::ECHO | libc::ECHONL | libc::ISIG | libc::ICANON) != 0
            || applied.c_cc[libc::VMIN] != 0
            || applied.c_cc[libc::VTIME] != 0
        {
            return Err(Conflict);
        }
        Ok(guard)
    }

    fn restore(&mut self) -> Result<(), StoreError> {
        apply(self.fd, &self.original)?;
        self.active = false;
        Ok(())
    }
}

impl Drop for Hidden<'_> {
    fn drop(&mut self) {
        if self.active {
            let _ = self.restore();
        }
    }
}

/// Avoid stopping with echo off if the foreground group changes during input.
/// The mask is thread-local and is restored after the terminal settings.
struct JobControl(libc::sigset_t);

impl JobControl {
    fn block() -> Result<Self, StoreError> {
        let mut mask = std::mem::MaybeUninit::uninit();
        let mut original = std::mem::MaybeUninit::uninit();
        // SAFETY: sigemptyset initializes mask. On success pthread_sigmask initializes original.
        unsafe {
            if libc::sigemptyset(mask.as_mut_ptr()) != 0
                || libc::sigaddset(mask.as_mut_ptr(), libc::SIGTTIN) != 0
                || libc::sigaddset(mask.as_mut_ptr(), libc::SIGTTOU) != 0
                || libc::pthread_sigmask(libc::SIG_BLOCK, mask.as_ptr(), original.as_mut_ptr()) != 0
            {
                return Err(Conflict);
            }
            Ok(Self(original.assume_init()))
        }
    }
}

impl Drop for JobControl {
    fn drop(&mut self) {
        // SAFETY: restores the mask captured by this thread.
        unsafe {
            libc::pthread_sigmask(libc::SIG_SETMASK, &raw const self.0, std::ptr::null_mut())
        };
    }
}

// Dispositions are process-wide; READER serializes this scope. Close the queue
// only after restoring the tty and dispositions. An in-flight handler on another
// thread either joins the final drain or forwards to the restored disposition.
const CLOSED: u32 = 1 << 31;
struct Signals([Option<libc::sigaction>; SIGNALS.len()]);

fn defer(queue: &AtomicU32, signal: libc::c_int) -> bool {
    let mut bits = queue.load(Ordering::Acquire);
    while bits != CLOSED {
        match queue.compare_exchange_weak(
            bits,
            bits | (1 << signal),
            Ordering::AcqRel,
            Ordering::Acquire,
        ) {
            Ok(_) => return true,
            Err(current) => bits = current,
        }
    }
    false
}

extern "C" fn interrupt(signal: libc::c_int) {
    if !defer(&INTERRUPTED, signal) {
        // SAFETY: both calls are async-signal-safe. The previous action is restored.
        unsafe { libc::kill(libc::getpid(), signal) };
    }
}

impl Signals {
    fn install() -> Result<Self, StoreError> {
        INTERRUPTED.store(0, Ordering::Release);
        let mut guard = Self([None; SIGNALS.len()]);
        // SAFETY: zero is a valid initial sigaction; this sets its handler and mask.
        let mut action: libc::sigaction = unsafe { std::mem::zeroed() };
        action.sa_sigaction = interrupt as *const () as libc::sighandler_t;
        // SAFETY: action owns a live mask.
        if unsafe { libc::sigemptyset(&raw mut action.sa_mask) } != 0 {
            return Err(Conflict);
        }
        for (signal, saved) in SIGNALS.into_iter().zip(&mut guard.0) {
            let mut previous = std::mem::MaybeUninit::<libc::sigaction>::uninit();
            // SAFETY: sigaction initializes previous on success without changing the disposition.
            if unsafe { libc::sigaction(signal, std::ptr::null(), previous.as_mut_ptr()) } != 0 {
                return Err(Conflict);
            }
            // SAFETY: sigaction succeeded.
            if unsafe { previous.assume_init_ref() }.sa_sigaction == libc::SIG_IGN {
                continue;
            }
            // SAFETY: action is initialized and previous is valid writable memory.
            if unsafe { libc::sigaction(signal, &raw const action, previous.as_mut_ptr()) } != 0 {
                return Err(Conflict);
            }
            // SAFETY: sigaction succeeded.
            *saved = Some(unsafe { previous.assume_init() });
        }
        Ok(guard)
    }

    fn finish(mut self) -> Result<(), StoreError> {
        if self.restore_and_deliver() {
            Ok(())
        } else {
            Err(Conflict)
        }
    }

    fn restore_and_deliver(&mut self) -> bool {
        for (signal, saved) in SIGNALS.into_iter().zip(&mut self.0) {
            if let Some(previous) = saved.take() {
                // SAFETY: restores an initialized action read from this signal.
                unsafe { libc::sigaction(signal, &raw const previous, std::ptr::null_mut()) };
            }
        }
        let pending = INTERRUPTED.swap(CLOSED, Ordering::AcqRel);
        if pending == CLOSED {
            return true;
        }
        for signal in SIGNALS {
            if pending & (1 << signal) != 0 {
                // SAFETY: send a captured signal back to this process, after restoring the tty
                // and all previous handlers. Its usual action may terminate the process.
                unsafe { libc::kill(libc::getpid(), signal) };
            }
        }
        pending == 0
    }
}

impl Drop for Signals {
    fn drop(&mut self) {
        self.restore_and_deliver();
    }
}

struct Keys<'a> {
    deadline: Option<std::time::Instant>,
    settings: &'a libc::termios,
    disabled: libc::cc_t,
}

impl Keys<'_> {
    fn matches(&self, index: usize, byte: u8) -> bool {
        let key = self.settings.c_cc[index];
        key != self.disabled && key == byte
    }

    fn cancels(&self, byte: u8) -> bool {
        matches!(byte, 3 | 4 | 26 | 28)
            || [libc::VINTR, libc::VEOF, libc::VSUSP, libc::VQUIT]
                .into_iter()
                .any(|index| self.matches(index, byte))
    }
}

fn read_passphrase(
    message: &[u8],
    confirm: bool,
    deadline: Option<std::time::Instant>,
    source: &File,
    terminal: &mut File,
    original: &libc::termios,
) -> Result<Zeroizing<Vec<u8>>, StoreError> {
    // SAFETY: source is live and _PC_VDISABLE asks for its disabled control-character value.
    let disabled = unsafe { libc::fpathconf(source.as_raw_fd(), libc::_PC_VDISABLE) };
    let keys = Keys {
        deadline,
        settings: original,
        disabled: u8::try_from(disabled).map_err(|_| Conflict)?,
    };
    let first = prompt(source, terminal, &keys, message)?;
    if confirm {
        let confirmation = prompt(source, terminal, &keys, b"Confirm Vis passphrase: ")?;
        if *first != *confirmation {
            return Err(Conflict);
        }
    }
    Ok(first)
}

fn prompt(
    source: &File,
    terminal: &mut File,
    keys: &Keys<'_>,
    message: &[u8],
) -> Result<Zeroizing<Vec<u8>>, StoreError> {
    foreground(source.as_fd())?;
    if INTERRUPTED.load(Ordering::Relaxed) != 0 {
        return Err(Conflict);
    }
    terminal.write_all(message).map_err(|_| Conflict)?;
    let result = line(source, keys);
    terminal.write_all(b"\r\n").map_err(|_| Conflict)?;
    result
}

fn line(mut source: &File, keys: &Keys<'_>) -> Result<Zeroizing<Vec<u8>>, StoreError> {
    let mut secret = Zeroizing::new(Vec::with_capacity(MAX_BYTES));
    let mut byte = Zeroizing::new([0_u8]);
    let mut invalid = false;
    loop {
        wait_for_input(source, keys.deadline)?;
        let count = match source.read(byte.as_mut()) {
            Err(err) if err.kind() == io::ErrorKind::WouldBlock => continue,
            result => result.map_err(|_| Conflict)?,
        };
        if count != 1 || keys.cancels(byte[0]) {
            return Err(Conflict);
        }
        match byte[0] {
            b'\r' | b'\n' if !invalid && !secret.is_empty() => return Ok(secret),
            b'\r' | b'\n' => return Err(Conflict),
            _ if invalid => (), // Drain a rejected line without re-enabling echo.
            b'\x08' | b'\x7f' => erase(&mut secret),
            value if keys.matches(libc::VERASE, value) => erase(&mut secret),
            value if keys.matches(libc::VKILL, value) => {
                secret.as_mut_slice().zeroize();
                secret.clear();
            }
            b' '..=b'~' | 128..=255 if secret.len() < MAX_BYTES => secret.push(byte[0]),
            _ => invalid = true,
        }
    }
}

fn wait_for_input(source: &File, deadline: Option<std::time::Instant>) -> Result<(), StoreError> {
    let mut fd = libc::pollfd {
        fd: source.as_raw_fd(),
        events: libc::POLLIN,
        revents: 0,
    };
    loop {
        if deadline.is_some_and(|end| std::time::Instant::now() >= end)
            || INTERRUPTED.load(Ordering::Relaxed) != 0
        {
            return Err(Conflict);
        }
        foreground(source.as_fd())?;
        // SAFETY: poll accesses one initialized record. Bound the wait because a process signal
        // can be delivered to another thread, or arrive between the flag check and poll.
        match unsafe { libc::poll(&raw mut fd, 1, 100) } {
            0 => (),
            1 if fd.revents & libc::POLLIN != 0 => return Ok(()),
            _ => return Err(Conflict),
        }
    }
}

fn erase(secret: &mut Vec<u8>) {
    if let Some(last) = secret.last_mut() {
        last.zeroize();
        secret.truncate(secret.len() - 1);
    }
}

#[cfg(test)]
mod tests;
