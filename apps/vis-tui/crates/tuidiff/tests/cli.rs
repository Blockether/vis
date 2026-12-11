use reqwest::blocking::Client;
use std::{
    fs,
    io::{BufRead, BufReader, Read, Write},
    path::PathBuf,
    process::{Child, Command, Stdio},
    sync::{
        atomic::{AtomicUsize, Ordering},
        mpsc,
    },
    thread,
    time::{Duration, SystemTime, UNIX_EPOCH},
};
use tiny_http::{Response, Server};

fn cli() -> Command {
    Command::new(env!("CARGO_BIN_EXE_tuidiff"))
}

struct Scratch(PathBuf);
impl Scratch {
    fn new() -> Self {
        let nonce = SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .unwrap()
            .as_nanos();
        static NEXT: AtomicUsize = AtomicUsize::new(0);
        let count = NEXT.fetch_add(1, Ordering::Relaxed);
        let path = std::env::temp_dir().join(format!(
            "tuidiff-test-{}-{nonce}-{count}",
            std::process::id()
        ));
        fs::create_dir(&path).unwrap();
        Self(path)
    }
}
impl Drop for Scratch {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

struct Gateway {
    child: Child,
    host: String,
}
impl Gateway {
    fn start(args: &[&str]) -> Self {
        let mut child = cli()
            .args(args)
            .args(["--port", "0"])
            .stderr(Stdio::piped())
            .spawn()
            .unwrap();
        let mut host = String::new();
        // Drain diagnostics after the first line says the port is live.
        let mut stderr = BufReader::new(child.stderr.take().unwrap());
        stderr.read_line(&mut host).unwrap();
        let host = host
            .trim()
            .strip_prefix("Gateway: ")
            .unwrap_or_else(|| panic!("start gateway: {host:?}"))
            .to_owned();
        thread::spawn(move || {
            let _ = std::io::copy(&mut stderr, &mut std::io::sink());
        });
        Self { child, host }
    }
}
impl Drop for Gateway {
    fn drop(&mut self) {
        let _ = self.child.kill();
        let _ = self.child.wait();
    }
}

#[test]
fn a_world_replays_real_http_and_streams_sse_before_origin_closes() {
    let scratch = Scratch::new();
    let path = scratch.0.join("world.json");
    let world = path.to_str().unwrap();
    let origin = Server::http("127.0.0.1:0").unwrap();
    let host = format!("http://{}", origin.server_addr());
    let (release, await_read) = mpsc::channel();
    let worker = thread::spawn(move || {
        let req = origin.recv().unwrap();
        assert_eq!(req.url(), "/items?b=1&a=2");
        assert!(
            req.headers()
                .iter()
                .any(|h| h.field.equiv("authorization") && h.value == "Bearer fixture")
        );
        req.respond(Response::from_string("items")).unwrap();
        let req = origin.recv().unwrap();
        assert_eq!(req.url(), "/events");
        let mut writer = req.into_writer();
        writer.write_all(b"HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\nTransfer-Encoding: chunked\r\n\r\na\r\ndata: 1\n\n\n\r\n").unwrap();
        writer.flush().unwrap();
        await_read.recv_timeout(Duration::from_secs(8)).unwrap();
        writer.write_all(b"9\r\ndata: 2\n\n\r\n0\r\n\r\n").unwrap();
        writer.flush().unwrap();
    });
    let client = Client::builder()
        .timeout(Duration::from_secs(10))
        .build()
        .unwrap();
    let record = Gateway::start(&[
        "gateway", "record", "--origin", &host, "--token", "fixture", "--out", world,
    ]);
    let reply = client
        .get(format!("{}/items?b=1&a=2", record.host))
        .send()
        .unwrap();
    assert_eq!(reply.headers()["connection"], "close");
    assert_eq!(reply.text().unwrap(), "items");
    let mut res = client
        .get(format!("{}/events", record.host))
        .send()
        .unwrap();
    assert_eq!(res.headers()["connection"], "close");
    let mut first = [0; 10];
    res.read_exact(&mut first).unwrap();
    assert_eq!(&first, b"data: 1\n\n\n");
    release.send(()).unwrap();
    let mut rest = String::new();
    res.read_to_string(&mut rest).unwrap();
    assert_eq!(rest, "data: 2\n\n");
    worker.join().unwrap();
    drop(record);
    let text = fs::read_to_string(&path).unwrap();
    assert!(!text.contains("Bearer") && !text.contains("fixture"));
    let replay = Gateway::start(&["gateway", "replay", world]);
    assert_eq!(
        client
            .get(format!("{}/items?a=2&b=1", replay.host))
            .send()
            .unwrap()
            .text()
            .unwrap(),
        "items"
    );
    assert_eq!(
        client
            .get(format!("{}/events", replay.host))
            .send()
            .unwrap()
            .text()
            .unwrap(),
        "data: 1\n\n\ndata: 2\n\n"
    );
    assert_eq!(
        client
            .get(format!("{}/absent", replay.host))
            .send()
            .unwrap()
            .status(),
        502
    );
}

#[cfg(unix)]
fn capture(script: &std::path::Path, out: &std::path::Path, word: &str) {
    fs::create_dir(out).unwrap();
    let result = cli()
        .args([
            "run", "--cols", "30", "--rows", "5", "--theme", "light", "--script",
        ])
        .arg(script)
        .arg("--out")
        .arg(out)
        .arg("--raw")
        .arg(out.join("terminal.raw"))
        .args([
            "--env",
            &format!("WORD={word}"),
            "--",
            "sh",
            "-c",
            r#"
            stty -echo -icanon min 1 time 0
            printf '\033[?1049h\033[2J\033[1;1H\033[38;2;12;34;56mReady'
            IFS= read -r line
            printf '\033[2;1H%s %s %s' "$line" "$WORD" "$(stty size)"
            printf '\033_Ga=t,f=100;fixture\033\\'
            IFS= read -r ignored
        "#,
        ])
        .output()
        .unwrap();
    assert!(
        result.status.success(),
        "{}",
        String::from_utf8_lossy(&result.stderr)
    );
}

#[cfg(unix)]
#[test]
fn captures_keys_resize_text_and_image_output_in_a_pty() {
    let scratch = Scratch::new();
    let script = scratch.0.join("test.tuid");
    fs::write(&script, "wait-text Ready 5000\nresize 40 6\nkeys \"hello\" Enter\nwait-text \"hello world 6 40\" 5000\nwait-idle 25\nsnap ready\nkeys Enter\nwait-exit 0 5000\n").unwrap();
    let out = scratch.0.join("capture");
    capture(&script, &out, "world");
    let text = fs::read_to_string(out.join("ready.txt")).unwrap();
    assert_eq!(text.lines().count(), 6);
    assert!(text.contains("hello world 6 40"));
    let grid: serde_json::Value =
        serde_json::from_slice(&fs::read(out.join("ready.json")).unwrap()).unwrap();
    assert_eq!(grid["cols"], 40);
    assert_eq!(grid["rows"], 6);
    let output = fs::read(out.join("terminal.raw")).unwrap();
    let image = b"\x1b_Ga=t,f=100;fixture\x1b\\";
    assert!(output.windows(image.len()).any(|bytes| bytes == image));
}

#[cfg(unix)]
#[test]
fn waits_for_a_new_cell_position_and_for_a_prefix_to_close() {
    let scratch = Scratch::new();
    let script = scratch.0.join("state.tuid");
    fs::write(&script, "wait-text View\nresize 40 6\nkeys Enter\nwait-at -2 5 Ready\nkeys Enter\nwait-gone View\nsnap settled -2 5 Ready 3 1 Closed\nmouse click-marker X\nkeys Enter\nwait-text Clicked\nsnap clicked\n").unwrap();
    let output = cli()
        .args(["run", "--cols", "30", "--rows", "5", "--script"])
        .arg(&script)
        .arg("--out")
        .arg(&scratch.0)
        .args([
            "--",
            "sh",
            "-c",
            r#"
            stty -echo -icanon min 1 time 0
            printf '\033[2;1HReady\033[3;1HView'
            IFS= read -r line
            printf '\033[5;5HReady'
            IFS= read -r line
            printf '\033[3;1H\033[2KClosed\033[4;6HX\033[?1000h\033[?1006h'
            IFS= read -r line
            if [ "$line" = "$(printf '\033[<0;6;4M\033[<0;6;4m')" ]; then
                printf '\033[4;1HClicked'
            fi
            IFS= read -r line
        "#,
        ])
        .output()
        .unwrap();
    let text = fs::read_to_string(scratch.0.join("settled.txt"));
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    let text = text.unwrap();
    assert!(text.lines().nth(4).unwrap().starts_with("    Ready"));
    assert!(!text.contains("View"));
}

#[cfg(unix)]
#[test]
fn checks_child_status_and_drains_output_after_exit() {
    let scratch = Scratch::new();
    let script = scratch.0.join("exit.tuid");
    let raw = scratch.0.join("exit.raw");
    fs::write(&script, "wait-exit 2 5000\n").unwrap();
    let output = cli()
        .args(["run", "--cols", "30", "--rows", "5", "--script"])
        .arg(&script)
        .arg("--out")
        .arg(&scratch.0)
        .arg("--raw")
        .arg(&raw)
        .args(["--", "sh", "-c", "printf 'last output'; exit 2"])
        .output()
        .unwrap();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    assert_eq!(fs::read(raw).unwrap(), b"last output");
}

#[cfg(unix)]
#[test]
fn frame_guard_rejects_a_transient_blank_or_moved_row() {
    let scratch = Scratch::new();
    let script = scratch.0.join("guard.tuid");
    fs::write(&script, "wait-text READY 5000\nguard-frames History\nguard-reading 'History reply '\nkeys Enter\nwait-text DONE 5000\nend-guard\nsnap done\n").unwrap();
    for (mode, expected) in [
        ("blank", "lost transcript text"),
        ("moved", "moved reading row"),
        ("steady", "Guarded 2 terminal frames"),
    ] {
        let output = cli()
            .args(["run", "--cols", "40", "--rows", "10", "--script"])
            .arg(&script)
            .arg("--out")
            .arg(scratch.0.join(mode))
            .args([
                "--",
                "sh",
                "-c",
                r#"
                stty -echo -icanon min 1 time 0
                rows() { printf '\033[3;1HHistory reply 003\033[4;1HHistory reply 004'; }
                printf '\033[?2026hREADY'; rows; printf '\033[?2026l'
                IFS= read -r line
                printf '\033[?2026h\033[2J'
                case "$0" in
                  moved) printf '\033[4;1HHistory reply 003\033[5;1HHistory reply 004' ;;
                  steady) rows ;;
                esac
                printf '\033[?2026l\033[?2026h\033[2J\033[1;1HDONE'; rows; printf '\033[?2026l'
                IFS= read -r line
            "#,
                mode,
            ])
            .output()
            .unwrap();
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert_eq!(
            output.status.success(),
            mode == "steady",
            "{mode}: {stderr}"
        );
        assert!(stderr.contains(expected), "{mode}: {stderr}");
    }
}

#[cfg(unix)]
#[test]
fn frame_suite_find_wait_rejects_a_partial_result_count() {
    let scratch = Scratch::new();
    let scenario = include_str!("../../../e2e/scenarios/frame-suite.tuid");
    let (_, find_steps) = scenario.split_once("keys \"History reply 001\"\n").unwrap();
    let wait = find_steps
        .lines()
        .find(|line| line.starts_with("wait-text "))
        .unwrap()
        .rsplit_once(' ')
        .unwrap()
        .0;
    let script = scratch.0.join("find.tuid");
    fs::write(
        &script,
        format!("wait-text Ready 5000\n{wait} 200\nsnap find\n"),
    )
    .unwrap();
    for (count, ready) in [("1/160", false), ("1/1", true)] {
        let output = cli()
            .args(["run", "--cols", "40", "--rows", "5", "--script"])
            .arg(&script)
            .arg("--out")
            .arg(scratch.0.join(count.replace('/', "-")))
            .args([
                "--",
                "sh",
                "-c",
                "printf 'Ready %s  abc' \"$0\"; IFS= read -r line",
                count,
            ])
            .output()
            .unwrap();
        let error = String::from_utf8_lossy(&output.stderr);
        assert_eq!(output.status.success(), ready, "{count}: {error}");
        if !ready {
            assert!(error.contains("screen did not match"), "{error}");
        }
    }
}
