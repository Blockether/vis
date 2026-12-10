#![cfg(unix)]

#[path = "../../../../../tools/testenv/workspace.rs"]
mod workspace;

use portable_pty::{Child, CommandBuilder, PtySize, native_pty_system};
use std::{
    io::{Read, Write},
    process::Command,
    sync::mpsc,
    thread,
    time::{Duration, Instant},
};

struct ChildGuard(Box<dyn Child + Send + Sync>);

impl ChildGuard {
    fn wait_until(
        &mut self,
        deadline: Instant,
    ) -> std::io::Result<Option<portable_pty::ExitStatus>> {
        loop {
            let status = self.0.try_wait()?;
            if status.is_some() || Instant::now() >= deadline {
                return Ok(status);
            }
            thread::sleep(Duration::from_millis(5));
        }
    }
}

impl Drop for ChildGuard {
    fn drop(&mut self) {
        if matches!(self.0.try_wait(), Ok(None)) {
            let _ = self.0.kill();
            let _ = self.wait_until(Instant::now() + Duration::from_secs(1));
        }
    }
}

fn contains(output: &[u8], sequence: &[u8]) -> bool {
    output
        .windows(sequence.len())
        .any(|window| window == sequence)
}

#[test]
fn resize_during_render_does_not_send_a_stale_frame() {
    use vis_tui::terminal::{Surface, paint};

    const TEST: &str = "resize_during_render_does_not_send_a_stale_frame";
    fn size(cols: u16) -> PtySize {
        PtySize {
            rows: 15,
            cols,
            pixel_width: 0,
            pixel_height: 0,
        }
    }

    if let Some(path) = std::env::var_os("VIS_TEST_RESIZE_DURING_RENDER") {
        let sync = std::path::PathBuf::from(path);
        let (_surface, mut tty) = Surface::enter().unwrap();
        paint(&mut tty, false, |frame| {
            let (width, word) = if frame.area().width == 80 {
                std::fs::write(sync.join("painting"), []).unwrap();
                let deadline = Instant::now() + Duration::from_secs(5);
                while !sync.join("resized").exists() {
                    assert!(Instant::now() < deadline, "resize did not arrive");
                    thread::sleep(Duration::from_millis(1));
                }
                (80, "stale-frame")
            } else {
                (50, "correct-frame")
            };
            assert_eq!(frame.area().width, width);
            let row = frame.area().bottom() - 1;
            frame
                .buffer_mut()
                .set_string(0, row, word, ratatui::style::Style::default());
        })
        .unwrap();
        return;
    }
    let sync = tempfile::tempdir().unwrap();
    let pair = native_pty_system().openpty(size(80)).unwrap();
    let mut command = CommandBuilder::new(std::env::current_exe().unwrap());
    command.args(["--exact", TEST, "--nocapture"]);
    command.env("VIS_TEST_RESIZE_DURING_RENDER", sync.path());
    let mut child = ChildGuard(pair.slave.spawn_command(command).unwrap());
    drop(pair.slave);
    let mut reader = pair.master.try_clone_reader().unwrap();
    let read = thread::spawn(move || {
        let mut bytes = Vec::new();
        let _ = reader.read_to_end(&mut bytes);
        bytes
    });
    let deadline = Instant::now() + Duration::from_secs(8);
    while !sync.path().join("painting").exists() {
        assert!(Instant::now() < deadline, "the child did not reach paint");
        thread::sleep(Duration::from_millis(1));
    }
    pair.master.resize(size(50)).unwrap();
    std::fs::write(sync.path().join("resized"), []).unwrap();
    assert!(child.wait_until(deadline).unwrap().unwrap().success());
    drop(pair.master);
    let bytes = read.join().unwrap();
    assert!(
        !contains(&bytes, b"stale-frame"),
        "sent a frame drawn at the old width"
    );
    assert!(
        contains(&bytes, b"correct-frame"),
        "no replacement frame arrived"
    );
}

fn boot_and_exit(signal: Option<&str>, exit_code: u32, win32: bool, full_frame: bool) {
    const GRAPHICS_QUERY: &[u8] = b"\x1b[16t\x1b[14t\x1b[18t";
    let pair = native_pty_system()
        .openpty(PtySize {
            rows: 15,
            cols: 80,
            pixel_width: 0,
            pixel_height: 0,
        })
        .unwrap();
    let mut command = CommandBuilder::new(env!("CARGO_BIN_EXE_vis-tui"));
    command.args(["--gateway", "127.0.0.1:1"]);
    command.env_remove("VIS_RUNTIME");
    command.env_remove("VIS_TUI_LOCAL_GATEWAY");
    command.env_remove("VIS_TUI_FORWARD_TOKEN");
    command.env_remove("VIS_GATEWAY_TOKEN");
    command.env_remove("WT_SESSION");
    command.env_remove("VIS_FORCE_FULL_FRAME");
    command.env_remove("NO_COLOR");
    if full_frame {
        command.env("VIS_FORCE_FULL_FRAME", "1");
    }
    let vis_home = tempfile::tempdir().unwrap();
    command.env("VIS_HOME", vis_home.path());
    command.env("TERM", "xterm-256color");
    command.env_remove("TMUX");
    command.env("TERM_PROGRAM", "kitty");
    if win32 {
        command.env("WT_SESSION", "fixture");
    }
    let mut child = ChildGuard(pair.slave.spawn_command(command).unwrap());
    drop(pair.slave);
    let mut reader = pair.master.try_clone_reader().unwrap();
    let mut input = pair.master.take_writer().unwrap();
    let (sender, receiver) = mpsc::channel();
    let read = thread::spawn(move || {
        let mut buf = [0; 4096];
        while let Ok(count) = reader.read(&mut buf) {
            if count == 0 || sender.send(buf[..count].to_vec()).is_err() {
                break;
            }
        }
    });
    let mut output = Vec::new();
    let mut answered = false;
    let mut stopped = false;
    let mut light_reply_at = None;
    let mut resize_at = None;
    use ratatui::style::Color;
    use vis_tui_theme::{AUTO_ID, Theme, system::Scheme};
    let Color::Rgb(r, g, b) = Theme::resolve(Some(AUTO_ID), Scheme::Light).color("terminal-bg")
    else {
        unreachable!("built-in themes have concrete background colors");
    };
    let light_sgr = format!(";48;2;{r};{g};{b}m");
    let deadline = Instant::now() + Duration::from_secs(8);
    loop {
        let wait = deadline.saturating_duration_since(Instant::now());
        let data = match receiver.recv_timeout(wait) {
            Ok(data) => data,
            Err(mpsc::RecvTimeoutError::Disconnected) => break,
            Err(mpsc::RecvTimeoutError::Timeout) => {
                panic!(
                    "terminal did not stop; sent exit: {stopped}; full frame: {full_frame}; OSC reply: {answered}; light reply: {light_reply_at:?}; resize: {resize_at:?}; expected SGR: {light_sgr:?}; tail: {:?}",
                    String::from_utf8_lossy(&output[output.len().saturating_sub(900)..])
                )
            }
        };
        output.extend(data);
        if !answered && contains(&output, b"\x1b]11;?\x1b\\") {
            input
                .write_all(b"\x1b]11;rgb:0000/1000/0000\x07\x1b[6;18;9t")
                .unwrap();
            input.flush().unwrap();
            answered = true;
        }
        let painted = contains(&output, b"\x1b[?2026h") && contains(&output, b"\x1b[?2026l");
        if signal.is_none() && painted {
            if light_reply_at.is_none() {
                if !full_frame {
                    let offset =
                        |mark: &[u8]| output.windows(mark.len()).position(|s| s == mark).unwrap();
                    let hide = offset(b"\x1b[?25l");
                    let cell = offset("Starting session…".as_bytes());
                    let show = offset(b"\x1b[?25h");
                    assert!(
                        hide < cell && cell < show,
                        "the caret was visible while cells changed"
                    );
                }
                input.write_all(b"\x1b]11;rgb:ffff/ffff/ffff\x07").unwrap();
                input.flush().unwrap();
                light_reply_at = Some(output.len());
                continue;
            }
            let start = light_reply_at.unwrap();
            if resize_at.is_none() {
                if !contains(&output[start..], light_sgr.as_bytes()) {
                    continue;
                }
                if full_frame {
                    assert!(contains(&output[start..], b"\x1b[?2026h\x1b[?25l\x1b[2J"));
                }
                pair.master
                    .resize(PtySize {
                        rows: 24,
                        cols: 120,
                        pixel_width: 0,
                        pixel_height: 0,
                    })
                    .unwrap();
                resize_at = Some(output.len());
                continue;
            }
            if !contains(&output[resize_at.unwrap()..], b"\x1b[2J") {
                continue;
            }
        }
        if !stopped && painted {
            if let Some(signal) = signal {
                let pid = child.0.process_id().unwrap().to_string();
                assert!(
                    Command::new("/bin/kill")
                        .args([signal, &pid])
                        .status()
                        .unwrap()
                        .success()
                );
            } else {
                input.write_all(b"q").unwrap();
                input.flush().unwrap();
            }
            stopped = true;
        }
    }
    read.join().unwrap();
    drop(input);
    drop(pair.master);
    let actual_exit = child
        .wait_until(deadline)
        .unwrap()
        .expect("Terminal client did not exit after closing its PTY")
        .exit_code();
    assert!(
        stopped && answered,
        "terminal did not draw or query its color scheme: {actual_exit}; full frame: {full_frame}; resize: {resize_at:?}; output: {:?}",
        String::from_utf8_lossy(&output[output.len().saturating_sub(1400)..])
    );
    assert_eq!(actual_exit, exit_code);
    // The reference probes once before the input and paint loops start.
    assert_eq!(
        output
            .windows(GRAPHICS_QUERY.len())
            .filter(|window| *window == GRAPHICS_QUERY)
            .count(),
        1
    );
    for sequence in [
        "\x1b[?1049h",
        "\x1b[?1049l",
        "\x1b[?2004h",
        "\x1b[?2004l",
        "\x1b[?1000h",
        "\x1b[?1000l",
        "\x1b[>4;1m",
        "\x1b[?2026h",
        "\x1b[?2026l",
        "\x1b]111\x07",
    ] {
        assert!(
            contains(&output, sequence.as_bytes()),
            "missing {sequence:?}"
        );
    }
    let (enable, disable, other): (&[u8], &[u8], &[u8]) = if win32 {
        (b"\x1b[?9001h", b"\x1b[?9001l", b"\x1b[>5u")
    } else {
        (b"\x1b[>5u", b"\x1b[<1u", b"\x1b[?9001h")
    };
    assert!(contains(&output, enable));
    assert!(contains(&output, disable));
    for unexpected in [b"\x1b[?1004h".as_slice(), b"\x1b[?1004l", other] {
        assert!(
            !contains(&output, unexpected),
            "unexpected {:?}",
            String::from_utf8_lossy(unexpected)
        );
    }
}

#[test]
fn terminal_restores_modes_after_quit_and_signals() {
    for (signal, exit_code) in [
        (None, 0),
        (Some("-INT"), 130),
        (Some("-TERM"), 143),
        (Some("-HUP"), 129),
    ] {
        boot_and_exit(signal, exit_code, signal == Some("-HUP"), false);
    }
    boot_and_exit(None, 0, false, true);
}

/// Forward one connection to `backend`. Give each chunk from the client to `seen`
/// before it goes on.
fn forward(client: std::net::TcpStream, backend: &str, seen: impl Fn(&[u8]) + Send + 'static) {
    let Ok(server) = std::net::TcpStream::connect(backend) else {
        return;
    };
    let (mut from_server, mut to_client) =
        (server.try_clone().unwrap(), client.try_clone().unwrap());
    thread::spawn(move || {
        let _ = std::io::copy(&mut from_server, &mut to_client);
        let _ = to_client.shutdown(std::net::Shutdown::Both);
    });
    let (mut client, mut server) = (client, server);
    let mut buf = [0; 65536];
    while let Ok(count) = client.read(&mut buf) {
        if count == 0 {
            break;
        }
        let chunk = &buf[..count];
        seen(chunk);
        if server.write_all(chunk).is_err() {
            break;
        }
    }
    let _ = server.shutdown(std::net::Shutdown::Both);
}

/// A replayed gateway with saved sessions, behind a proxy that shows each request to `seen`.
struct Gateway {
    _scratch: tempfile::TempDir,
    replay: std::process::Child,
    root: std::path::PathBuf,
    home: std::path::PathBuf,
    address: String,
}

impl Drop for Gateway {
    fn drop(&mut self) {
        let _ = self.replay.kill();
        let _ = self.replay.wait();
    }
}

/// Start the `turn-stream` replay world. `None` when tuidiff is not built.
fn gateway<F>(seen: F) -> Option<Gateway>
where
    F: Fn(&[u8]) + Clone + Send + 'static,
{
    let tui = std::path::PathBuf::from(env!("CARGO_BIN_EXE_vis-tui"));
    let tuidiff = tui.with_file_name("tuidiff");
    if !tuidiff.is_file() {
        // `cargo test --workspace` builds tuidiff for its own tests.
        assert!(
            std::env::var_os("CI").is_none(),
            "build tuidiff first: {}",
            tuidiff.display()
        );
        eprintln!("skip: build tuidiff to replay a gateway");
        return None;
    }
    let scratch = tempfile::tempdir().unwrap();
    let root = scratch.path().join("project");
    let gates = scratch.path().join("gates");
    std::fs::create_dir_all(&root).unwrap();
    std::fs::create_dir_all(&gates).unwrap();
    let root = root.canonicalize().unwrap();
    let world = workspace::current_workspace()
        .unwrap()
        .join("apps/vis-tui/e2e/worlds/turn-stream.json");
    let mut replay = Command::new(&tuidiff)
        .args(["gateway", "replay"])
        .arg(&world)
        .args(["--port", "0", "--root"])
        .arg(&root)
        .env("TUIDIFF_GATE_DIR", &gates)
        .stderr(std::process::Stdio::piped())
        .spawn()
        .unwrap();
    let mut lines = std::io::BufReader::new(replay.stderr.take().unwrap());
    let mut line = String::new();
    std::io::BufRead::read_line(&mut lines, &mut line).unwrap();
    let Some(backend) = line.trim().strip_prefix("Gateway: http://") else {
        let _ = replay.kill();
        panic!("replay did not start: {line:?}");
    };
    let backend = backend.to_owned();
    thread::spawn(move || std::io::copy(&mut lines, &mut std::io::sink()));
    let proxy = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
    let address = proxy.local_addr().unwrap().to_string();
    thread::spawn(move || {
        for client in proxy.incoming().flatten() {
            let (backend, seen) = (backend.clone(), seen.clone());
            thread::spawn(move || forward(client, &backend, seen));
        }
    });
    let home = scratch.path().join("home");
    Some(Gateway {
        _scratch: scratch,
        replay,
        root,
        home,
        address,
    })
}

/// Start the terminal client against `gateway` with `args`. Its output is dropped.
fn client(gateway: &Gateway, args: &[&str]) -> (ChildGuard, Box<dyn Write + Send>) {
    let pair = native_pty_system()
        .openpty(PtySize {
            rows: 40,
            cols: 120,
            pixel_width: 0,
            pixel_height: 0,
        })
        .unwrap();
    let mut command = CommandBuilder::new(env!("CARGO_BIN_EXE_vis-tui"));
    command.args(["--gateway", &gateway.address, "--gateway-token", "fixture"]);
    command.args(args);
    command.cwd(&gateway.root);
    for key in [
        "VIS_RUNTIME",
        "VIS_GATEWAY_URL",
        "VIS_GATEWAY_TOKEN",
        "TMUX",
        "WT_SESSION",
    ] {
        command.env_remove(key);
    }
    command.env("VIS_TUI_LOCAL_GATEWAY", "");
    command.env("VIS_HOME", &gateway.home);
    command.env("TERM", "xterm-256color");
    let child = ChildGuard(pair.slave.spawn_command(command).unwrap());
    drop(pair.slave);
    let mut reader = pair.master.try_clone_reader().unwrap();
    thread::spawn(move || std::io::copy(&mut reader, &mut std::io::sink()));
    (child, pair.master.take_writer().unwrap())
}

fn wait(flag: &std::sync::atomic::AtomicBool, limit: Duration) -> bool {
    use std::sync::atomic::Ordering;
    let deadline = Instant::now() + limit;
    while !flag.load(Ordering::SeqCst) && Instant::now() < deadline {
        thread::sleep(Duration::from_millis(10));
    }
    flag.load(Ordering::SeqCst)
}

#[test]
fn text_typed_before_the_session_opens_goes_to_that_session() {
    use std::sync::{
        Arc,
        atomic::{AtomicBool, Ordering},
    };
    const OPEN: &[u8] =
        b"GET /v1/sessions/c55b6250-1526-4b99-88a5-45eb99d89f51?include=resume%2Cqueued";
    const TURN: &[u8] = b"POST /v1/sessions/c55b6250-1526-4b99-88a5-45eb99d89f51/turns";
    let (opened, turned) = (
        Arc::new(AtomicBool::new(false)),
        Arc::new(AtomicBool::new(false)),
    );
    let (open_seen, turn_seen) = (Arc::clone(&opened), Arc::clone(&turned));
    let Some(gateway) = gateway(move |chunk: &[u8]| {
        if contains(chunk, TURN) {
            turn_seen.store(true, Ordering::SeqCst);
        }
        if contains(chunk, OPEN) && !open_seen.swap(true, Ordering::SeqCst) {
            // The session opens late, as on a slow gateway.
            thread::sleep(Duration::from_millis(1500));
        }
    }) else {
        return;
    };
    let (_child, mut input) = client(
        &gateway,
        &["--session-id", "c55b6250-1526-4b99-88a5-45eb99d89f51"],
    );
    assert!(
        wait(&opened, Duration::from_secs(30)),
        "the client did not open the session"
    );
    // The gateway holds the session, so this text comes before the composer exists.
    input.write_all(b"Show the sample result\r").unwrap();
    input.flush().unwrap();
    assert!(
        wait(&turned, Duration::from_secs(30)),
        "text typed before the session opened did not become a turn of that session"
    );
}

#[test]
fn a_plain_launch_starts_a_session_without_a_key_when_sessions_exist() {
    use std::sync::{
        Arc,
        atomic::{AtomicBool, Ordering},
    };
    const CREATE: &[u8] = b"POST /v1/sessions?include=resume%2Cqueued";
    let created = Arc::new(AtomicBool::new(false));
    let seen = Arc::clone(&created);
    let Some(gateway) = gateway(move |chunk: &[u8]| {
        if contains(chunk, CREATE) {
            seen.store(true, Ordering::SeqCst);
        }
    }) else {
        return;
    };
    // The replay world has a saved session. No key is sent.
    let (_child, _input) = client(&gateway, &[]);
    assert!(
        wait(&created, Duration::from_secs(30)),
        "the client waited for a key before it started a session"
    );
}
