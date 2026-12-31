use super::*;
use std::os::fd::{FromRawFd, OwnedFd};
use std::os::unix::process::{CommandExt, ExitStatusExt};
use std::process::{Child, Command, Stdio};
use std::time::{Duration, Instant};

const CHILD_CASE: &str = "VIS_TEST_TERMINAL_CASE";
const UNLOCK: &[u8] = b"Unlock Vis identity: ";
const CHOOSE: &[u8] = b"Choose Vis passphrase: ";
const CONFIRM: &[u8] = b"Confirm Vis passphrase: ";
const WEB_LINK: &str = "http://127.0.0.1:51390/pair#example-invitation";
const BROWSER_CODE: &str = "012345";

fn browser_target() -> Target {
    use vis_crypto::IdentityId;
    Target {
        gateway: IdentityId::from_genesis(br#"{"test":"gateway"}"#).unwrap(),
        human: IdentityId::from_genesis(br#"{"test":"owner"}"#).unwrap(),
        client: IdentityId::from_genesis(br#"{"test":"client"}"#).unwrap(),
        surface: Surface::Browser,
        client_purpose: ClientPurpose::Interactive,
    }
}
const TIMEOUT: Duration = Duration::from_secs(5);
static DELIVERED: std::sync::atomic::AtomicI32 = std::sync::atomic::AtomicI32::new(0);

extern "C" fn record_signal(signal: libc::c_int) {
    let mut settings = std::mem::MaybeUninit::<libc::termios>::uninit();
    // SAFETY: tcgetattr is async-signal-safe, and stderr is the child PTY.
    let restored = unsafe {
        libc::tcgetattr(libc::STDERR_FILENO, settings.as_mut_ptr()) == 0
            && settings.assume_init().c_lflag & (libc::ECHO | libc::ICANON)
                == libc::ECHO | libc::ICANON
    };
    DELIVERED.store(
        if restored { signal } else { -signal },
        std::sync::atomic::Ordering::Relaxed,
    );
}

fn external_signal(case: &str) -> Option<libc::c_int> {
    match case {
        "sigint" => Some(libc::SIGINT),
        "sighup" => Some(libc::SIGHUP),
        "sigterm" => Some(libc::SIGTERM),
        _ => None,
    }
}

fn child(case: &str) -> Command {
    let (_, module) = module_path!().split_once("::").unwrap();
    let mut command = Command::new(std::env::current_exe().unwrap());
    command
        .env_remove(vis_contract::env::Var::VisHome.name())
        .env_remove(vis_contract::env::Var::GatewayManaged.name())
        .env_remove(vis_contract::env::Var::GatewayOwnerPid.name())
        .env_remove(vis_contract::env::Var::SessionTmpDir.name())
        .env(CHILD_CASE, case)
        .args([
            "--ignored",
            "--exact",
            &format!("{module}::terminal_child"),
            "--nocapture",
        ])
        .stdout(Stdio::null());
    command
}

#[test]
#[ignore = "Only run as a subprocess with an isolated PTY"]
fn terminal_child() {
    let Ok(case) = std::env::var(CHILD_CASE) else {
        return;
    };
    if case.starts_with("operator-") {
        super::super::super::tests::operator::run(&case, |name| {
            let mut command = child(name);
            command.env_clear().env(CHILD_CASE, name);
            command
        });
        return;
    }
    if case == "redirected-activation" {
        super::super::super::tests::redirected_activation();
        return;
    }
    if case == "terminal-devices" {
        super::super::local::device::terminal_devices();
        return;
    }
    if case == "local-operator" {
        super::super::super::tests::terminal_operator();
        return;
    }
    if case == "local-recovery" {
        super::super::super::tests::terminal_recovery();
        return;
    }
    if case == "local-activation" {
        super::super::super::tests::terminal_activation();
        return;
    }
    if case == "launch-background" {
        let mut process = child("background")
            .stdin(Stdio::inherit())
            .stderr(Stdio::inherit())
            .process_group(0)
            .spawn()
            .unwrap();
        let deadline = Instant::now() + TIMEOUT / 2;
        loop {
            if let Some(status) = process.try_wait().unwrap() {
                assert!(status.success());
                break;
            }
            if Instant::now() >= deadline {
                stop_child(&mut process);
                panic!("background child timed out");
            }
            std::thread::sleep(Duration::from_millis(5));
        }
        return;
    }
    if matches!(case.as_str(), "unattached" | "background") {
        assert!(matches!(show_pair_link(WEB_LINK), Err(Conflict)));
    }
    if matches!(case.as_str(), "redirected" | "unattached" | "background") {
        assert!(matches!(
            approve_browser(
                browser_target(),
                BROWSER_CODE,
                std::time::Instant::now() + Duration::from_secs(30)
            ),
            Err(Conflict)
        ));
    }
    if matches!(case.as_str(), "browser-approved" | "browser-denied") {
        let stdin = std::io::stdin();
        let before = attributes(stdin.as_fd()).unwrap();
        assert!(matches!(
            show_pair_link("http://localhost/\x1b[2J"),
            Err(Conflict)
        ));
        for malformed in ["12345", "1234567", "１２３４５６", "1234 6"] {
            assert!(matches!(
                approve_browser(browser_target(), malformed, std::time::Instant::now()),
                Err(Conflict)
            ));
        }
        let mut wrong_target = browser_target();
        wrong_target.surface = Surface::Native;
        assert!(matches!(
            approve_browser(
                wrong_target,
                BROWSER_CODE,
                std::time::Instant::now() + Duration::from_secs(30)
            ),
            Err(Conflict)
        ));
        if case == "browser-approved" {
            show_pair_link(WEB_LINK).unwrap();
        }
        let result = approve_browser(
            browser_target(),
            BROWSER_CODE,
            std::time::Instant::now() + Duration::from_secs(30),
        );
        assert_eq!(result.is_ok(), case == "browser-approved");
        assert_attributes(&before, &attributes(stdin.as_fd()).unwrap());
        return;
    }
    let signal = external_signal(&case);
    if let Some(signal) = signal {
        // SAFETY: the handler uses only async-signal-safe operations.
        assert_ne!(
            unsafe { libc::signal(signal, record_signal as *const () as _) },
            libc::SIG_ERR
        );
    }
    let stderr = std::io::stderr();
    let before = attributes(stderr.as_fd()).unwrap();
    let mode = if matches!(case.as_str(), "setup" | "mismatch") {
        Input::Setup
    } else {
        Input::Unlock
    };
    let result = input(mode);
    assert_attributes(&before, &attributes(stderr.as_fd()).unwrap());
    if let Some(signal) = signal {
        let deadline = Instant::now() + TIMEOUT / 2;
        loop {
            let delivered = DELIVERED.load(std::sync::atomic::Ordering::Relaxed);
            if delivered != 0 {
                assert_eq!(
                    delivered, signal,
                    "signal arrived before the terminal was restored"
                );
                break;
            }
            assert!(Instant::now() < deadline, "previous handler did not run");
            std::thread::sleep(Duration::from_millis(5));
        }
    }
    match case.as_str() {
        "setup" => assert!(result.is_ok_and(|value| value.as_slice() == b"example two")),
        "unlock" => assert!(result.is_ok_and(|value| value.as_slice() == b"example")),
        "max" => assert!(
            result.is_ok_and(|value| value.len() == MAX_BYTES && value.iter().all(|&b| b == b'x'))
        ),
        _ => assert!(matches!(result, Err(Conflict))),
    }
}

fn assert_attributes(before: &libc::termios, after: &libc::termios) {
    assert_eq!(before.c_lflag, after.c_lflag);
    assert_eq!(before.c_iflag, after.c_iflag);
    assert_eq!(before.c_oflag, after.c_oflag);
    assert_eq!(before.c_cflag, after.c_cflag);
    assert_eq!(before.c_cc, after.c_cc);
    // SAFETY: both settings are initialized.
    unsafe {
        assert_eq!(libc::cfgetispeed(before), libc::cfgetispeed(after));
        assert_eq!(libc::cfgetospeed(before), libc::cfgetospeed(after));
    }
}

struct Pty {
    master: File,
    slave: File,
    // Drop the PTY descriptors before stopping an unfinished child.
    process: PtyChild,
}

impl Pty {
    fn start(case: &str) -> Self {
        let mut master = -1;
        let mut slave = -1;
        // SAFETY: openpty writes two descriptors and accepts null optional arguments.
        assert_eq!(
            unsafe {
                libc::openpty(
                    &raw mut master,
                    &raw mut slave,
                    std::ptr::null_mut(),
                    std::ptr::null_mut(),
                    std::ptr::null_mut(),
                )
            },
            0
        );
        // SAFETY: openpty returned two new, distinct, owned descriptors.
        let (master, slave) =
            unsafe { (OwnedFd::from_raw_fd(master), OwnedFd::from_raw_fd(slave)) };
        for fd in [&master, &slave] {
            // SAFETY: fd is live. Do not retain the master's handle in the test child.
            assert_ne!(
                unsafe { libc::fcntl(fd.as_raw_fd(), libc::F_SETFD, libc::FD_CLOEXEC) },
                -1
            );
        }
        // SAFETY: master is live and newly opened. Poll readiness never justifies a blocking I/O.
        assert_ne!(
            unsafe { libc::fcntl(master.as_raw_fd(), libc::F_SETFL, libc::O_NONBLOCK) },
            -1
        );
        let master = File::from(master);
        let slave = File::from(slave);
        let mut initial = attributes(slave.as_fd()).unwrap();
        initial.c_lflag |= libc::ECHO | libc::ICANON | libc::ISIG;
        apply(slave.as_fd(), &initial).unwrap();
        let redirected = matches!(case, "redirected" | "redirected-activation");
        let controlling = case != "unattached";
        let mut command = child(case);
        if case == "operator-boundary" {
            // Keep the private fixture socket below Darwin's sun_path limit.
            command.env(vis_contract::env::Var::TmpDir.name(), "/tmp");
        }
        command
            .stdin(if redirected {
                Stdio::piped()
            } else {
                slave.try_clone().unwrap().into()
            })
            .stderr(slave.try_clone().unwrap());
        let controlling_fd = if case.starts_with("browser-") {
            command.stdout(Stdio::piped()).stderr(Stdio::piped());
            libc::STDIN_FILENO
        } else {
            libc::STDERR_FILENO
        };
        // SAFETY: the post-fork closure uses only async-signal-safe syscalls and no allocation.
        unsafe {
            command.pre_exec(move || {
                if libc::setsid() == -1 {
                    return Err(io::Error::last_os_error());
                }
                if controlling && libc::ioctl(controlling_fd, libc::TIOCSCTTY as _, 0) == -1 {
                    return Err(io::Error::last_os_error());
                }
                Ok(())
            });
        }
        let process = PtyChild(command.spawn().unwrap());
        Self {
            master,
            slave,
            process,
        }
    }

    fn write(&mut self, mut data: &[u8]) {
        let deadline = Instant::now() + TIMEOUT;
        while !data.is_empty() {
            assert!(Instant::now() < deadline, "terminal write timed out");
            match self.master.write(data) {
                Ok(count) if count > 0 => data = &data[count..],
                Err(err) if err.kind() == io::ErrorKind::Interrupted => (),
                Err(err) if err.kind() == io::ErrorKind::WouldBlock => {
                    poll_event(&self.master, libc::POLLOUT, deadline);
                }
                result => panic!("terminal write failed: {result:?}"),
            }
        }
    }

    #[track_caller]
    fn output(&mut self, length: usize) -> Zeroizing<Vec<u8>> {
        let deadline = Instant::now() + TIMEOUT;
        let mut buffer = Zeroizing::new(Vec::with_capacity(length));
        while buffer.len() < length {
            assert!(Instant::now() < deadline, "terminal prompt timed out");
            let mut byte = [0];
            match self.master.read(&mut byte) {
                Ok(1) => (),
                Err(err) if err.kind() == io::ErrorKind::Interrupted => continue,
                Err(err) if err.kind() == io::ErrorKind::WouldBlock => {
                    poll_event(&self.master, libc::POLLIN, deadline);
                    continue;
                }
                result => panic!("terminal closed before the prompt: {result:?}"),
            }
            if !matches!(byte[0], b'\r' | b'\n') {
                buffer.push(byte[0]);
            }
        }
        buffer
    }

    fn expect_prompt(&mut self, expected: &[u8]) {
        assert!(
            self.output(expected.len()).as_slice() == expected,
            "unexpected terminal output"
        );
        let current = attributes(self.slave.as_fd()).unwrap();
        assert_eq!(
            current.c_lflag & (libc::ECHO | libc::ICANON | libc::ISIG),
            0
        );
    }

    fn signal(&self, signal: libc::c_int) {
        // SAFETY: the child is still owned and has not been reaped.
        assert_eq!(
            unsafe { libc::kill(i32::try_from(self.process.0.id()).unwrap(), signal) },
            0
        );
    }

    fn finish(self) {
        self.finish_with_signal(None);
    }

    fn finish_with_signal(self, signal: Option<libc::c_int>) {
        self.finish_expecting(signal, b"");
    }

    fn finish_expecting(mut self, signal: Option<libc::c_int>, expected: &[u8]) {
        let deadline = Instant::now() + TIMEOUT;
        let mut unexpected = Vec::new();
        let status = loop {
            let status = self.process.0.try_wait().unwrap();
            loop {
                assert!(
                    Instant::now() < deadline,
                    "terminal child timed out: {unexpected:?}"
                );
                let mut data = [0_u8; 128];
                match self.master.read(&mut data) {
                    Ok(0) => break,
                    Ok(count) => unexpected.extend(
                        data[..count]
                            .iter()
                            .copied()
                            .filter(|b| !matches!(b, b'\r' | b'\n')),
                    ),
                    Err(err) if err.kind() == io::ErrorKind::Interrupted => (),
                    Err(err)
                        if err.kind() == io::ErrorKind::WouldBlock
                            || err.raw_os_error() == Some(libc::EIO) =>
                    {
                        break;
                    }
                    Err(err) => panic!("terminal read failed: {err}"),
                }
            }
            if let Some(status) = status {
                break status;
            }
            std::thread::sleep(Duration::from_millis(5));
        };
        // The child's controlling PTY may no longer support tcgetattr after it exits on macOS.
        // terminal_child checks the saved settings while the controlling session still exists.
        assert!(
            status.success() || signal.is_some() && status.signal() == signal,
            "terminal child failed: {status}: {}",
            String::from_utf8_lossy(&unexpected)
        );
        assert_eq!(status.signal(), signal);
        if let Some(stdout) = self.process.0.stdout.take() {
            let mut output = String::new();
            // The test harness itself writes status lines to stdout.
            let mut stdout = stdout;
            stdout.read_to_string(&mut output).unwrap();
            assert!(!output.contains(WEB_LINK));
            assert!(!output.contains("Pair Companion Web"));
            assert!(!output.contains(BROWSER_CODE));
        }
        if let Some(mut stderr) = self.process.0.stderr.take() {
            let mut output = Vec::new();
            stderr.read_to_end(&mut output).unwrap();
            assert!(output.is_empty(), "unexpected stderr");
        }
        assert!(
            unexpected == expected,
            "unexpected terminal output: {}",
            String::from_utf8_lossy(&unexpected)
        );
    }
}

struct PtyChild(Child);

impl Drop for PtyChild {
    fn drop(&mut self) {
        stop_child(&mut self.0);
    }
}

fn stop_child(process: &mut Child) {
    if matches!(process.try_wait(), Ok(None)) {
        let _ = process.kill();
        let deadline = Instant::now() + Duration::from_millis(100);
        while Instant::now() < deadline && matches!(process.try_wait(), Ok(None)) {
            std::thread::sleep(Duration::from_millis(5));
        }
    }
}

fn poll_event(file: &File, events: libc::c_short, deadline: Instant) {
    let mut fd = libc::pollfd {
        fd: file.as_raw_fd(),
        events,
        revents: 0,
    };
    let timeout = i32::try_from(
        deadline
            .saturating_duration_since(Instant::now())
            .as_millis(),
    )
    .unwrap();
    // SAFETY: poll gets one initialized record with a live descriptor.
    let ready = unsafe { libc::poll(&raw mut fd, 1, timeout) };
    assert!(ready >= 0 || io::Error::last_os_error().kind() == io::ErrorKind::Interrupted);
}

#[test]
fn operator_boundary_refuses_before_worker_access() {
    Pty::start("operator-boundary").finish_expecting(None, b"worker");
}

#[test]
fn unlock_reads_one_hidden_line_and_restores_terminal() {
    let mut pty = Pty::start("unlock");
    pty.expect_prompt(UNLOCK);
    pty.write(b"example~\x7f\r");
    pty.finish();
}

#[test]
fn local_activation_reports_redirected_input() {
    Pty::start("redirected-activation").finish();
}

#[test]
fn local_activation_prompts_once_on_interactive_gateway_start() {
    let mut pty = Pty::start("local-activation");
    for prompt in [CHOOSE, CONFIRM, UNLOCK] {
        pty.expect_prompt(prompt);
        pty.write(b"example local fixture\r");
    }
    pty.finish();
}

#[test]
fn local_device_changes_require_terminal_confirmation() {
    let mut pty = Pty::start("terminal-devices");
    for action in [b"Enroll owner device.".as_slice(), b"Revoke owner device."] {
        assert!(pty.output(action.len()).as_slice() == action);
        let mut text = Vec::new();
        while !text.ends_with(b"Digest: ") {
            assert!(text.len() < 600);
            text.push(pty.output(1)[0]);
        }
        for field in [b"Gateway: ".as_slice(), b"Owner: ", b"Client: "] {
            assert!(text.windows(field.len()).any(|part| part == field));
        }
        let digest = pty.output(64);
        assert!(digest.iter().all(u8::is_ascii_hexdigit));
        pty.expect_prompt(b"Enter the digest to confirm: ");
        pty.write(&digest);
        pty.write(b"\r");
    }
    pty.finish();
}

fn expect_browser_prompt(pty: &mut Pty) {
    use crate::client_proof::portal::hex;
    let target = browser_target();
    let expected = format!(
        "Pair Companion Web as LOCAL owner. This browser can sign in as the owner.\
         Gateway: {}Owner: {}Client: {}Surface: Browser / Interactive\
         Type the 6-digit code shown in Companion Web (input hidden): ",
        hex(target.gateway.as_bytes()),
        hex(target.human.as_bytes()),
        hex(target.client.as_bytes()),
    );
    pty.expect_prompt(expected.as_bytes());
}

#[test]
fn browser_pairing_displays_link_and_qr_then_accepts_exact_hidden_code() {
    use qrcode::{EcLevel, QrCode, render::unicode::Dense1x2};
    let mut pty = Pty::start("browser-approved");
    let heading = format!("Open this link in Companion Web, or scan the QR code:{WEB_LINK}");
    assert_eq!(pty.output(heading.len()).as_slice(), heading.as_bytes());
    let qr = QrCode::with_error_correction_level(WEB_LINK, EcLevel::L)
        .unwrap()
        .render::<Dense1x2>()
        .build();
    for row in qr.lines() {
        let expected = format!("\x1b[30;107m{row}\x1b[0m");
        assert_eq!(pty.output(expected.len()).as_slice(), expected.as_bytes());
    }
    expect_browser_prompt(&mut pty);
    pty.write(BROWSER_CODE.as_bytes());
    pty.write(b"\r");
    pty.finish();
}

#[test]
fn browser_pairing_rejects_mismatch_and_cancel_without_echoing_code() {
    for input in [b"123456\r".as_slice(), b"012345 \r", b"012345\x03"] {
        let mut pty = Pty::start("browser-denied");
        expect_browser_prompt(&mut pty);
        pty.write(input);
        pty.finish();
    }
}

#[test]
fn operator_cli_requires_consent_and_never_starts_legacy_routes() {
    let mut pty = Pty::start("local-operator");
    for reply in [b"no\r".as_slice(), b"ACTIVATE\r"] {
        let mut notice = Vec::new();
        while !notice.ends_with(b"Type ACTIVATE to initialize LOCAL: ") {
            assert!(notice.len() < 2048);
            notice.push(pty.output(1)[0]);
        }
        assert!(
            notice
                .windows(b"owner.mdb".len())
                .any(|part| part == b"owner.mdb")
        );
        pty.write(reply);
    }
    replace_password(pty, true);
}

#[test]
fn local_recovery_displays_once_then_replaces_only_the_passphrase() {
    replace_password(Pty::start("local-recovery"), false);
}

fn replace_password(mut pty: Pty, missing_ledger: bool) {
    for prompt in [CHOOSE, CONFIRM] {
        pty.expect_prompt(prompt);
        pty.write(b"previous fixture\r");
    }
    let notice = b"Save this Recovery Key offline. It will not be shown again.";
    assert!(pty.output(notice.len()).as_slice() == notice);
    let key = pty.output(64);
    assert!(key.iter().all(u8::is_ascii_hexdigit));
    pty.expect_prompt(b"Vis Recovery Key: ");
    pty.write(&key);
    pty.write(b"\r");
    for prompt in [CHOOSE, CONFIRM] {
        pty.expect_prompt(prompt);
        pty.write(b"replacement fixture\r");
    }
    pty.expect_prompt(UNLOCK);
    pty.write(b"previous fixture\r");
    pty.expect_prompt(UNLOCK);
    pty.write(b"replacement fixture\r");
    if missing_ledger {
        pty.expect_prompt(UNLOCK);
        pty.write(b"replacement fixture\r");
    }
    pty.finish();
}

#[test]
fn setup_requires_two_matching_hidden_lines() {
    for (case, confirmation) in [("setup", b"example two\r"), ("mismatch", b"not example\r")] {
        let mut pty = Pty::start(case);
        pty.expect_prompt(CHOOSE);
        pty.write(b"example two\r");
        pty.expect_prompt(CONFIRM);
        pty.write(confirmation);
        pty.finish();
    }
}

#[test]
fn cancellation_and_empty_input_restore_terminal() {
    for input in [
        b"partial\x03".as_slice(),
        b"partial\x04",
        b"partial\x1a",
        b"\r",
    ] {
        let mut pty = Pty::start("rejected");
        pty.expect_prompt(UNLOCK);
        pty.write(input);
        pty.finish();
    }
}

#[test]
fn external_signals_restore_the_terminal_and_reach_the_previous_handler() {
    for case in ["sigint", "sighup", "sigterm"] {
        let mut pty = Pty::start(case);
        pty.expect_prompt(UNLOCK);
        pty.write(b"partial");
        pty.signal(external_signal(case).unwrap());
        pty.finish();
    }
}

#[test]
fn signal_at_shutdown_is_either_queued_or_forwarded() {
    let queue = AtomicU32::new(0);
    assert!(defer(&queue, libc::SIGINT));
    assert_eq!(queue.swap(CLOSED, Ordering::AcqRel), 1 << libc::SIGINT);
    // Simulate a handler first scheduled after the final drain.
    assert!(!defer(&queue, libc::SIGTERM));
    assert_eq!(queue.load(Ordering::Acquire), CLOSED);
}

#[test]
fn external_sigterm_keeps_default_termination() {
    let mut pty = Pty::start("default-term");
    pty.expect_prompt(UNLOCK);
    pty.signal(libc::SIGTERM);
    pty.finish_with_signal(Some(libc::SIGTERM));
}

#[test]
fn hidden_line_rejects_overflow_without_echoing_tail() {
    for (case, size) in [("max", MAX_BYTES), ("too-long", MAX_BYTES + 512)] {
        let mut pty = Pty::start(case);
        pty.expect_prompt(UNLOCK);
        pty.write(&vec![b'x'; size]);
        pty.write(b"\r");
        pty.finish();
    }
}

#[test]
fn rejects_redirected_unattached_and_background_input() {
    for case in ["redirected", "unattached", "launch-background"] {
        Pty::start(case).finish();
    }
}
