#![cfg(unix)]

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
