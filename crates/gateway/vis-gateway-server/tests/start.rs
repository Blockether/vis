#![cfg(unix)]

use std::{
    fs,
    io::{BufRead, BufReader, Read, Write},
    net::TcpStream,
    os::unix::fs::PermissionsExt,
    path::PathBuf,
    process::{Child, Command, Stdio},
    sync::mpsc,
    thread,
    time::{Duration, SystemTime, UNIX_EPOCH},
};

struct TestHome {
    root: PathBuf,
    daemon: Option<Child>,
}

impl Drop for TestHome {
    fn drop(&mut self) {
        if let Some(daemon) = self.daemon.as_mut() {
            let _ = daemon.kill();
            let _ = daemon.wait();
        }
        let _ = fs::remove_dir_all(&self.root);
    }
}

fn cli(home: &std::path::Path) -> Command {
    isolated_cli(home, std::path::Path::new(env!("CARGO_BIN_EXE_vis")))
}

fn isolated_cli(home: &std::path::Path, executable: &std::path::Path) -> Command {
    let mut cmd = Command::new(executable);
    cmd.env_clear()
        .env("VIS_LOGIN_ENV", "0")
        .env("HOME", home)
        .env("VIS_HOME", home.join("vis-home"));
    cmd
}

fn send_json(
    port: u16,
    method: &str,
    path: &str,
    data: serde_json::Value,
    status: u16,
) -> serde_json::Value {
    let body = data.to_string();
    let req = format!(
        "{method} {path} HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\nX-Vis-Protocol: 26\r\nContent-Type: application/json\r\nContent-Length: {}\r\n\r\n{body}",
        body.len()
    );
    let wire = exchange(port, req.as_bytes());
    assert!(wire.starts_with(&format!("HTTP/1.1 {status} ")), "{wire}");
    serde_json::from_str(wire.split_once("\r\n\r\n").unwrap().1).unwrap()
}

fn exchange(port: u16, request: &[u8]) -> String {
    let mut stream = TcpStream::connect(("127.0.0.1", port)).unwrap();
    stream
        .set_read_timeout(Some(Duration::from_secs(5)))
        .unwrap();
    stream.write_all(request).unwrap();
    let mut wire = String::new();
    stream.read_to_string(&mut wire).unwrap();
    wire
}

fn exercise_automation_cli(home: &std::path::Path, port: u16) {
    let run = |args: &[&str]| {
        let output = cli(home)
            .env("VIS_GATEWAY_URL", format!("http://127.0.0.1:{port}"))
            .arg("automations")
            .args(args)
            .output()
            .unwrap();
        assert!(
            output.status.success(),
            "{}",
            String::from_utf8_lossy(&output.stderr)
        );
        String::from_utf8(output.stdout).unwrap().trim().to_owned()
    };
    assert_eq!(run(&["list"]), "No automations.");
    let file = home.join("automation.json");
    let definition = |prompt| {
        serde_json::json!({
            "name":"CLI example", "prompt":prompt, "deliver_only":true,
            "triggers":[{"kind":"webhook","signature":"standard"}],
            "target":{"mode":"temporary","root":home}, "delivery":{"push":false},
        })
    };
    fs::write(&file, definition("first").to_string()).unwrap();
    let created = run(&["create", file.to_str().unwrap()]);
    let id = created.strip_prefix("Created ").unwrap();
    let prefix = &id[..12];
    let show =
        || serde_json::from_str::<serde_json::Value>(&run(&["show", prefix, "--json"])).unwrap();
    assert_eq!(show()["id"], id);
    assert!(run(&["pause", prefix]).starts_with("Paused "));
    assert_eq!(show()["enabled"], false);
    assert!(run(&["resume", prefix]).starts_with("Resumed "));
    assert_eq!(show()["enabled"], true);
    assert!(run(&["run", prefix]).starts_with("Started run "));
    fs::write(&file, definition("second").to_string()).unwrap();
    assert_eq!(
        run(&["create", file.to_str().unwrap()]),
        format!("Updated {id}")
    );
    assert_eq!(show()["prompt"], "second");
    assert!(run(&["delete", prefix]).starts_with("Deleted "));
    let list: serde_json::Value = serde_json::from_str(&run(&["list", "--json"])).unwrap();
    assert_eq!(list, serde_json::json!({"automations":[]}));
}

/// Without local inference, speech commands show the gateway's typed absence.
fn exercise_speech_cli(home: &std::path::Path, port: u16) {
    let run = |args: &[&str]| {
        cli(home)
            .env("VIS_GATEWAY_URL", format!("http://127.0.0.1:{port}"))
            .args(args)
            .output()
            .unwrap()
    };
    let status = run(&["speech", "models", "status"]);
    assert!(status.status.success(), "{status:?}");
    assert_eq!(
        String::from_utf8(status.stdout).unwrap(),
        "GigaAM ASR model: absent\nSpeech (zonos): absent\n"
    );
    let voices = run(&["speech", "voices"]);
    assert!(voices.status.success(), "{voices:?}");
    assert!(
        String::from_utf8(voices.stdout)
            .unwrap()
            .starts_with("zonos\n")
    );
    let decisions = run(&["decisions", "models", "status"]);
    assert!(decisions.status.success(), "{decisions:?}");
    assert_eq!(
        String::from_utf8(decisions.stdout).unwrap(),
        concat!(
            "d3-edge@e59a4bd76e00c243e08f01182f55fd1893142d95: not installed\n",
            "d1-omni-600M@8eb2d2a1c5404bba8a34a88bd8e159c242197d51: not installed\n",
            "d1-3B@bb1e436ea78eb96a3f1acb6da865f70c2fbeb563: not installed\n",
        ),
    );
}

#[test]
fn infer_cli_posts_the_systemone_contract() {
    let home = TestHome {
        root: std::env::temp_dir().join(format!("vis-infer-cli-{}", std::process::id())),
        daemon: None,
    };
    fs::create_dir_all(&home.root).unwrap();
    let png = home.root.join("first photo.png");
    let jpeg = home.root.join("second.jpg");
    let wav = home.root.join("clip.wav");
    fs::write(&png, b"\x89PNG\r\n\x1a\n").unwrap();
    fs::write(&jpeg, b"\xff\xd8\xff").unwrap();
    fs::write(&wav, b"RIFF\0\0\0\0WAVE").unwrap();
    let gateway = fake_gateway(0);
    let addr = format!("127.0.0.1:{}", gateway.port);
    let request = |flags: &[&str]| {
        cli(&home.root)
            .args(["--gateway", &addr, "infer"])
            .args(flags)
            .output()
            .unwrap()
    };
    let check = |flags: &[&str], expected: serde_json::Value| {
        let output = request(flags);
        assert!(output.status.success(), "{:?}", output.stderr);
        let body: serde_json::Value = serde_json::from_slice(&output.stdout).unwrap();
        vis_testkit::assert_schema("gateway", "decision_request", &body);
        assert_eq!(body, expected);
    };
    check(
        &[
            "--task",
            "routing",
            "--state",
            "{}",
            "--criteria",
            r#"["billing","support"]"#,
        ],
        serde_json::json!({"model": "d3-edge", "task": "routing", "state": "{}", "criteria": ["billing", "support"]}),
    );
    check(
        &[
            "--model",
            "d1-3B",
            "--task",
            "intent",
            "--image",
            png.to_str().unwrap(),
            "--image",
            jpeg.to_str().unwrap(),
        ],
        serde_json::json!({"model": "d1-3B", "task": "intent", "state": null, "images": ["data:image/png;base64,iVBORw0KGgo=", "data:image/jpeg;base64,/9j/"]}),
    );
    check(
        &[
            "--audio",
            wav.to_str().unwrap(),
            "--state-json",
            r#"{"speaker":"caller"}"#,
            "--questions",
            r#"{"refund":{"type":"noul","instructions":"Is this about a refund?"}}"#,
        ],
        serde_json::json!({"model": "d1-omni-600M", "state": {"speaker": "caller"}, "files": ["data:audio/wav;base64,UklGRgAAAABXQVZF"], "questions": {"refund": {"type": "noul", "instructions": "Is this about a refund?"}}}),
    );
    check(
        &[
            "--model",
            "d3-edge",
            "--image",
            png.to_str().unwrap(),
            "--task",
            "intent",
        ],
        serde_json::json!({"model": "d3-edge", "task": "intent", "state": null, "images": ["data:image/png;base64,iVBORw0KGgo="]}),
    );
    for (flags, error) in [
        (vec!["--task", "intent"], "Pass --state or --state-json"),
        (
            vec![
                "--task",
                "intent",
                "--model",
                "d3-edge",
                "--audio",
                wav.to_str().unwrap(),
            ],
            "d3-edge does not accept audio",
        ),
        (
            vec!["--task", "intent", "--state", "text", "--questions", "{}"],
            "or --questions alone",
        ),
        (
            vec!["--task", "intent", "--state-json", "{"],
            "--state-json:",
        ),
        (
            vec!["--task", "intent", "--audio", png.to_str().unwrap()],
            "expected a WAV file",
        ),
        (
            vec![
                "--task",
                "intent",
                "--audio",
                wav.to_str().unwrap(),
                "--image",
                png.to_str().unwrap(),
            ],
            "not both",
        ),
    ] {
        let output = request(&flags);
        assert_eq!(output.status.code(), Some(2));
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(stderr.contains(error), "{stderr}");
    }
    assert_eq!(*gateway.log.lock().unwrap(), ["POST /v1/systemone"; 4]);
}

#[test]
fn decision_download_requires_consent_for_liquid_models() {
    let home = TestHome {
        root: std::env::temp_dir().join(format!("vis-decision-license-{}", std::process::id())),
        daemon: None,
    };
    fs::create_dir(&home.root).unwrap();
    // A file as the model root prevents a download even if the license check regresses.
    let models = home.root.join("models");
    fs::write(&models, []).unwrap();
    let run = |args: &[&str]| {
        let out = cli(&home.root)
            .env("VIS_DECISION_MODELS_DIR", &models)
            .args(["decisions", "models", "download"])
            .args(args)
            .output()
            .unwrap();
        assert_eq!(out.status.code(), Some(2), "{out:?}");
        String::from_utf8(out.stderr).unwrap()
    };
    for model in ["d1-omni-600M", "d1-3B"] {
        let stderr = run(&["--model", model, "--projector"]);
        assert!(
            stderr.contains("--projector can only be used with d3-edge"),
            "{stderr}"
        );
        let stderr = run(&["--model", model]);
        assert!(stderr.contains("LFM Open License"), "{model}: {stderr}");
        assert!(
            stderr.contains(&format!(
                "https://huggingface.co/LiquidAI/{model}-GGUF/blob/"
            )),
            "{model}: {stderr}"
        );
        assert!(stderr.contains("/LICENSE"), "{model}: {stderr}");
        let stderr = run(&["--model", model, "--accept-license"]);
        assert!(
            stderr.contains(&format!("Could not download or verify {model}")),
            "{stderr}"
        );
    }
    let stderr = run(&[]);
    assert!(
        stderr.contains("Could not download or verify d3-edge"),
        "{stderr}"
    );
}

fn exercise_mcp_cli(home: &std::path::Path, port: u16) {
    let run = |args: &[&str]| {
        cli(home)
            .env("VIS_GATEWAY_URL", format!("http://127.0.0.1:{port}"))
            .arg("mcp")
            .args(args)
            .output()
            .unwrap()
    };
    let added = run(&[
        "add-json",
        "fixture",
        r#"{"type":"http","url":"http://127.0.0.1:1/mcp","enabled":false}"#,
        "--scope",
        "user",
    ]);
    assert!(added.status.success(), "{:?}", added);
    assert_eq!(
        added.stdout,
        b"Added http MCP server fixture to user config\n"
    );
    assert!(added.stderr.is_empty());

    let disabled = run(&["disable", "fixture"]);
    assert!(disabled.status.success(), "{:?}", disabled);
    assert_eq!(disabled.stdout, b"Disabled MCP server \"fixture\".\n");
    assert!(disabled.stderr.is_empty());

    let info = run(&["get", "fixture"]);
    assert!(info.status.success(), "{:?}", info);
    assert!(String::from_utf8_lossy(&info.stdout).contains("Status: ✗ Disabled"));
    assert!(info.stderr.is_empty());

    let removed = run(&["remove", "fixture", "--scope", "user"]);
    assert!(removed.status.success(), "{:?}", removed);
    assert_eq!(
        removed.stdout,
        b"Removed MCP server fixture from user config\n"
    );
    assert!(removed.stderr.is_empty());

    let missing = run(&["get", "fixture"]);
    assert!(!missing.status.success());
    assert!(missing.stdout.is_empty());
    assert!(
        String::from_utf8_lossy(&missing.stderr).contains("No MCP server found with name: fixture")
    );
}

#[cfg(any(
    all(
        any(target_os = "macos", target_os = "linux"),
        any(target_arch = "aarch64", target_arch = "x86_64")
    ),
    all(windows, any(target_arch = "aarch64", target_arch = "x86_64"))
))]
fn session_peer_manifest() -> serde_json::Value {
    let mut descriptor =
        vis_testkit::load_fixture("runtime-package")["valid"]["Session role only"]["value"].clone();
    descriptor["descriptor_version"] = serde_json::json!(3);
    descriptor
        .as_object_mut()
        .unwrap()
        .remove("protocol_version");
    descriptor["protocols"] = serde_json::json!({"session": 2});
    descriptor["session"]["state"] =
        serde_json::json!({"format_id": "fixture", "format_version": 1});
    descriptor
}

#[cfg(all(
    any(target_os = "macos", target_os = "linux"),
    any(target_arch = "aarch64", target_arch = "x86_64")
))]
fn install_toy(home: &std::path::Path) {
    let package = home.join("runtimes/toy/1.0.0");
    fs::create_dir_all(package.join("bin")).unwrap();
    fs::write(package.join("bin/toy"), "not started in this test").unwrap();
    let descriptor = session_peer_manifest();
    fs::write(package.join("vis-runtime.json"), descriptor.to_string()).unwrap();
    fs::write(
        home.join("config.yml"),
        r#"{"providers":[{"id":"owned-test","base_url":"http://127.0.0.1:1/v1","api_style":"openai","models":["test-model"]}]}"#,
    )
    .unwrap();
}

#[cfg(all(
    feature = "identity-bootstrap",
    any(target_os = "macos", target_os = "linux"),
    any(target_arch = "aarch64", target_arch = "x86_64")
))]
#[path = "start/upgrade.rs"]
mod upgrade;

#[test]
#[cfg(all(
    any(target_os = "macos", target_os = "linux"),
    any(target_arch = "aarch64", target_arch = "x86_64")
))]
fn native_gateway_reports_legacy_proxy_settings_as_disabled() {
    use serde_json::{Value, json};
    let root = std::env::temp_dir().join(format!("vis-legacy-proxy-{}", std::process::id()));
    fs::create_dir(&root).unwrap();
    let mut test = TestHome { root, daemon: None };
    let home = test.root.join("vis-home");
    fs::create_dir(&home).unwrap();
    let config = home.join("config.yml");
    let yaml = "toggles: {provider_fallback: false}
gateway:
  proxy:
    allowed_domains: [example.invalid]
    denied_domains: [private.example.invalid]
    ports: [443]
    port: 7891
";
    fs::write(&config, yaml).unwrap();
    let (daemon, port) = start_ready(&test.root, &test.root);
    test.daemon = Some(daemon);
    // A disabled response alone would also pass if the gateway missed config.yml.
    let page = send_json(
        port,
        "GET",
        "/v1/settings?ids=provider_fallback&scope=global",
        Value::Null,
        200,
    );
    let setting = &page["items"]["provider_fallback"]["setting"];
    assert_eq!(setting["inherited_value"], false);
    assert_eq!(setting["enabled"], false);
    assert_eq!(
        send_json(port, "GET", "/v1/proxy", Value::Null, 200),
        json!({"is_enabled": false, "port": null, "allowed_domains": [], "denied_domains": [], "ports": []})
    );
    assert_eq!(fs::read(config).unwrap(), yaml.as_bytes());
}

#[test]
#[cfg(all(
    any(target_os = "macos", target_os = "linux"),
    any(target_arch = "aarch64", target_arch = "x86_64")
))]
fn gateway_discovers_declared_runtime_before_ready() {
    use serde_json::{Value, json};
    let mut test = TestHome {
        root: std::env::temp_dir().join(format!("vis-owned-catalog-{}", std::process::id())),
        daemon: None,
    };
    fs::create_dir(&test.root).unwrap();
    let home = test.root.join("vis-home");
    install_toy(&home);
    let (daemon, port) = start_ready(&test.root, &test.root);
    test.daemon = Some(daemon);
    let mut session = String::new();
    for (runtime, status) in [("toy", 201), ("not-installed", 400)] {
        let create = json!({"title": "Owned runtime", "runtime_id": runtime, "root": test.root});
        let body = send_json(port, "POST", "/v1/sessions", create, status);
        if status == 201 {
            vis_testkit::assert_schema("gateway", "session_created", &body);
            assert_eq!(body["runtime_id"], runtime);
            session = body["id"].as_str().unwrap().to_owned();
        } else {
            assert_eq!(body["error"]["type"], "unknown-runtime");
        }
    }
    let list = send_json(port, "GET", "/v1/runtimes", Value::Null, 200);
    vis_testkit::assert_schema("gateway", "runtime_list", &list);
    assert!(
        list["runtimes"]
            .as_array()
            .unwrap()
            .iter()
            .any(|row| row["id"] == "toy"),
        "{list}"
    );
    let route = format!("/v1/sessions/{session}/prompt");
    // Report: Windows bundles had no vocabulary, so this view answered 503.
    // The session has no provider here, so every count is a byte estimate.
    let prompt = send_json(port, "GET", &route, Value::Null, 200);
    vis_testkit::assert_schema("gateway", "session_prompt", &prompt);
    assert_eq!(prompt["token_source"], "estimate");
    assert!(prompt["tokens"].as_u64().unwrap() > 0, "{prompt}");
}

#[test]
fn gateway_keeps_serving_after_the_launcher_closes_its_output() {
    let mut test = TestHome {
        root: std::env::temp_dir().join(format!(
            "vis-gateway-pipe-{}-{}",
            std::process::id(),
            SystemTime::now()
                .duration_since(UNIX_EPOCH)
                .unwrap()
                .as_nanos()
        )),
        daemon: None,
    };
    fs::create_dir(&test.root).unwrap();
    let port = std::net::TcpListener::bind(("127.0.0.1", 0))
        .unwrap()
        .local_addr()
        .unwrap()
        .port();
    let mut process = cli(&test.root)
        .args(["gateway", "start", "--host", "127.0.0.1", "--port"])
        .arg(port.to_string())
        .stdout(Stdio::piped())
        .spawn()
        .unwrap();
    drop(process.stdout.take());
    test.daemon = Some(process);
    let request = b"GET /healthz HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n";
    let mut answer = String::new();
    for _ in 0..400 {
        if let Ok(mut stream) = TcpStream::connect(("127.0.0.1", port)) {
            answer.clear();
            if stream.write_all(request).is_ok()
                && stream.read_to_string(&mut answer).is_ok()
                && answer.starts_with("HTTP/1.1 200 ")
            {
                break;
            }
        }
        if let Some(status) = test.daemon.as_mut().unwrap().try_wait().unwrap() {
            panic!("the gateway stopped after its output closed: {status}");
        }
        thread::sleep(Duration::from_millis(20));
    }
    assert!(answer.starts_with("HTTP/1.1 200 "), "{answer}");
}

#[test]
fn vis_starts_on_its_assigned_port_and_cleans_up_on_term() {
    let mut test = TestHome {
        root: std::env::temp_dir().join(format!(
            "vis-gateway-{}-{}",
            std::process::id(),
            SystemTime::now()
                .duration_since(UNIX_EPOCH)
                .unwrap()
                .as_nanos()
        )),
        daemon: None,
    };
    fs::create_dir(&test.root).unwrap();
    let mut process = Command::new(env!("CARGO_BIN_EXE_vis"))
        .arg(format!("-Duser.home={}", test.root.display()))
        .args(["gateway", "start", "--port", "0"])
        .env_clear()
        .env("VIS_LOGIN_ENV", "0")
        .env("HOME", &test.root)
        .env("VIS_MACHINE_NAME", "  Fixture Machine  ")
        .stdout(Stdio::piped())
        .spawn()
        .unwrap();
    let stdout = process.stdout.take().unwrap();
    test.daemon = Some(process);
    let (send, receive) = mpsc::channel();
    let banner = thread::spawn(move || {
        for line in BufReader::new(stdout).lines().take(2) {
            if send.send(line).is_err() {
                break;
            }
        }
    });
    let line = receive
        .recv_timeout(Duration::from_secs(8))
        .expect("gateway banner")
        .unwrap();
    let port: u16 = line
        .strip_prefix("vis-agent gateway listening on http://127.0.0.1:")
        .unwrap()
        .parse()
        .unwrap();
    assert_ne!(port, 0);
    assert_eq!(
        receive
            .recv_timeout(Duration::from_secs(1))
            .unwrap()
            .unwrap(),
        "auth: disabled (loopback default; pass --require-token to enable)"
    );
    banner.join().unwrap();

    let wire = exchange(
        port,
        b"GET /healthz HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n",
    );
    assert!(wire.starts_with("HTTP/1.1 200 OK\r\n"));
    let data: serde_json::Value =
        serde_json::from_str(wire.split_once("\r\n\r\n").unwrap().1).unwrap();
    assert_eq!(data["status"], "ok");
    assert_eq!(data["port"], port);
    assert_eq!(data["machine_name"], "Fixture Machine");
    assert_eq!(data["secret_match"], false);
    assert_eq!(
        data["protocol"]["version"],
        option_env!("VIS_VERSION")
            .map(str::trim)
            .filter(|s| !s.is_empty())
            .unwrap_or(env!("CARGO_PKG_VERSION"))
    );
    let revision = option_env!("VIS_BUILD_ID").map(str::to_owned).or_else(|| {
        let output = Command::new("git")
            .args(["rev-parse", "--verify", "HEAD"])
            .output()
            .ok()?;
        output
            .status
            .success()
            .then(|| String::from_utf8_lossy(&output.stdout).into_owned())
    });
    if let Some(revision) = revision {
        let revision = revision.trim();
        let (hex, suffix) = revision
            .strip_suffix("-dirty")
            .map_or((revision, ""), |hex| (hex, "-dirty"));
        if revision.is_empty() {
            assert!(data["protocol"]["build"].is_null());
        } else if !hex.is_empty() && hex.bytes().all(|b| b.is_ascii_hexdigit()) {
            assert_eq!(
                data["protocol"]["build"],
                format!("{}{suffix}", &hex[..hex.len().min(12)])
            );
        }
    }
    let dir = test.root.join(".vis/gateway/registry");
    let db = test.root.canonicalize().unwrap().join(".vis/vis.mdb");
    let file = dir.join(format!(
        "{}.json",
        vis_codec::etag::sha256_hex(db.to_str().unwrap().as_bytes())
    ));
    let registry: serde_json::Value = serde_json::from_slice(&fs::read(&file).unwrap()).unwrap();
    assert_eq!(registry["pid"], test.daemon.as_ref().unwrap().id());
    assert_eq!(registry["host"], "127.0.0.1");
    assert_eq!(registry["port"], port);
    assert_eq!(registry["db"], db.to_str().unwrap());
    let token_path = test.root.join(".vis/gateway.token");
    assert_eq!(
        fs::metadata(&token_path).unwrap().permissions().mode() & 0o777,
        0o600
    );
    assert!(
        registry["secret"].as_str().is_some_and(|s| !s.is_empty()
            && fs::read_to_string(&token_path).is_ok_and(|token| s == token.trim()))
    );
    let refused = exchange(port, b"POST /v1/clients HTTP/1.1\r\nHost: localhost\r\nExpect: 100-continue\r\nContent-Length: 100\r\nConnection: close\r\n\r\n");
    assert!(refused.starts_with("HTTP/1.1 426 Upgrade Required\r\n"));
    let lease = exchange(port, b"POST /v1/clients HTTP/1.1\r\nHost: localhost\r\nX-Vis-Protocol: 26\r\nTransfer-Encoding: chunked\r\nConnection: close\r\n\r\n2\r\n{}\r\n0\r\n\r\n");
    assert!(lease.starts_with("HTTP/1.1 200 OK\r\n"));
    assert!(
        serde_json::from_str::<serde_json::Value>(lease.split_once("\r\n\r\n").unwrap().1).unwrap()
            ["client_id"]
            .is_string()
    );

    let ready = b"GET /readyz HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n";
    let deadline = std::time::Instant::now() + Duration::from_secs(5);
    while !exchange(port, ready).starts_with("HTTP/1.1 200 ") {
        assert!(
            std::time::Instant::now() < deadline,
            "store startup took too long"
        );
        thread::sleep(Duration::from_millis(25));
    }
    check_settings(port, &test.root);
    exercise_automation_cli(&test.root, port);
    exercise_mcp_cli(&test.root, port);
    exercise_speech_cli(&test.root, port);
    for (body, expected) in [("{}", 200), (r#"{"timeout_ms":-1}"#, 400)] {
        let wire = exchange(port, format!("POST /v1/admin/drain HTTP/1.1\r\nHost: localhost\r\nX-Vis-Protocol: 26\r\nContent-Type: application/json\r\nContent-Length: {}\r\nConnection: close\r\n\r\n{body}", body.len()).as_bytes());
        assert!(wire.starts_with(&format!("HTTP/1.1 {expected} ")), "{wire}");
        let data = serde_json::from_str(wire.split_once("\r\n\r\n").unwrap().1).unwrap();
        if expected == 200 {
            vis_testkit::assert_schema("gateway", "gateway_drain", &data);
        } else {
            vis_testkit::assert_schema("gateway", "error_response", &data);
            assert_eq!(data["error"]["type"], "bad-request");
        }
    }

    let duplicate = Command::new(env!("CARGO_BIN_EXE_vis"))
        .args(["gateway", "start", "--port", "0"])
        .env_clear()
        .env("VIS_LOGIN_ENV", "0")
        .env("HOME", &test.root)
        .output()
        .unwrap();
    assert!(!duplicate.status.success());
    assert!(
        String::from_utf8_lossy(&duplicate.stderr).contains("A gateway already serves this DB")
    );
    assert_eq!(
        registry["pid"],
        serde_json::from_slice::<serde_json::Value>(&fs::read(&file).unwrap()).unwrap()["pid"]
    );

    let pid = test.daemon.as_ref().unwrap().id();
    // SAFETY: this is the child that the test started above.
    let sent = unsafe { libc::kill(pid as libc::pid_t, libc::SIGTERM) };
    assert_eq!(sent, 0);
    assert!(test.daemon.as_mut().unwrap().wait().unwrap().success());
    assert!(!file.exists());
    assert!(token_path.exists());
}

#[test]
fn engine_help_and_version_have_the_pinned_shape() {
    let result = Command::new(env!("CARGO_BIN_EXE_vis"))
        .env_clear()
        .env("VIS_LOGIN_ENV", "0")
        .arg("--help")
        .output()
        .unwrap();
    assert!(result.status.success());
    assert!(result.stderr.is_empty());
    assert_eq!(
        result.stdout,
        include_bytes!("../../vis-cli/tests/fixtures/root-help.txt")
    );
    let result = Command::new(env!("CARGO_BIN_EXE_vis"))
        .env_clear()
        .env("VIS_LOGIN_ENV", "0")
        .arg("--version")
        .output()
        .unwrap();
    assert!(result.status.success());
    assert!(result.stderr.is_empty());
    assert_eq!(
        result.stdout,
        format!(
            "vis-agent {}\n",
            option_env!("VIS_VERSION")
                .map(str::trim)
                .filter(|s| !s.is_empty())
                .unwrap_or("dev")
        )
        .as_bytes()
    );
}

/// The doctor reads the running gateway from inside its own runtime. Before the
/// fix, the nested request runtime stopped the process with an abort.
#[test]
fn doctor_reads_a_running_gateway() {
    let root = std::env::temp_dir().join(format!(
        "vis-doctor-{}-{}",
        std::process::id(),
        SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .unwrap()
            .as_nanos()
    ));
    let root_dir = root.join("project");
    fs::create_dir_all(&root_dir).unwrap();
    let (daemon, port) = start_ready(&root, &root_dir);
    let test = TestHome {
        root: root.clone(),
        daemon: Some(daemon),
    };
    let result = cli(&root)
        .current_dir(&root_dir)
        .env("VIS_GATEWAY_URL", format!("http://127.0.0.1:{port}"))
        .arg("doctor")
        .output()
        .unwrap();
    let stdout = String::from_utf8_lossy(&result.stdout);
    assert!(
        matches!(result.status.code(), Some(0..=2)),
        "{:?}\n{stdout}\n{}",
        result.status,
        String::from_utf8_lossy(&result.stderr)
    );
    assert!(stdout.starts_with("vis-agent doctor"), "{stdout}");
    drop(test);
}

#[test]
fn runtime_dir_refusal_precedes_version() {
    let result = Command::new(env!("CARGO_BIN_EXE_vis"))
        .env_clear()
        .env("VIS_LOGIN_ENV", "0")
        .env("VIS_RUNTIME_DIR", "relative-dir")
        .arg("--version")
        .output()
        .unwrap();
    assert_eq!(result.status.code(), Some(1));
    assert!(result.stdout.is_empty());
    assert_eq!(result.stderr, b"VIS_RUNTIME_DIR \"relative-dir\" is not an absolute path. Vis does not start until it names a private directory.\n");
}

#[test]
fn launcher_spawns_attaches_leases_and_stops_an_isolated_gateway() {
    let root = std::env::temp_dir().join(format!(
        "vis-cli-{}-{}",
        std::process::id(),
        SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .unwrap()
            .as_nanos()
    ));
    fs::create_dir(&root).unwrap();
    struct Cleanup(PathBuf);
    impl Drop for Cleanup {
        fn drop(&mut self) {
            let _ = cli(&self.0).args(["gateway", "stop"]).output();
            // Stop is asynchronous. Let the server close its store before deleting it.
            let dir = self.0.join("vis-home/gateway/registry");
            let start = std::time::Instant::now();
            while start.elapsed() < Duration::from_secs(3)
                && dir.read_dir().is_ok_and(|d| {
                    d.filter_map(Result::ok)
                        .any(|p| p.path().extension().is_some_and(|ext| ext == "json"))
                })
            {
                thread::sleep(Duration::from_millis(40));
            }
            let _ = fs::remove_dir_all(&self.0);
        }
    }
    let _cleanup = Cleanup(root.clone());
    let stopped = cli(&root).args(["gateway", "status"]).output().unwrap();
    assert!(stopped.status.success());
    assert!(stopped.stdout.starts_with(b"gateway stopped db="));
    let before = cli(&root)
        .args(["gateway", "stop", "--if-idle"])
        .output()
        .unwrap();
    assert!(before.status.success() && before.stdout.is_empty());
    let mut helper = cli(&root).env("VIS_GATEWAY_START_PORT", "0")
        .args(["--runtime", "python", "__launch", "desktop", "--", "/bin/sh", "-c",
               r#"test -n "$VIS_GATEWAY_TOKEN" && test -n "$VIS_GATEWAY_URL" && test "$VIS_RUNTIME" = python || exit 3; read -r line; exit 7"#])
        .stdin(Stdio::piped()).stdout(Stdio::piped()).stderr(Stdio::piped()).spawn().unwrap();
    // Keep the child alive until the status and idle check have observed its lease.
    let mut input = helper.stdin.take().unwrap();
    let mut status = String::new();
    for _ in 0..100 {
        let output = cli(&root).args(["gateway", "status"]).output().unwrap();
        if output.status.success() {
            status = String::from_utf8(output.stdout).unwrap();
            if status.contains(" clients=1 ") {
                break;
            }
        }
        if helper.try_wait().unwrap().is_some() {
            break;
        }
        thread::sleep(Duration::from_millis(30));
    }
    let idle = cli(&root)
        .args(["gateway", "stop", "--if-idle"])
        .output()
        .unwrap();
    let after = cli(&root).args(["gateway", "stop"]).output().unwrap();
    assert!(
        after.status.success(),
        "{}",
        String::from_utf8_lossy(&after.stderr)
    );
    assert!(after.stdout.starts_with(b"gateway stop"));
    let write = input.write_all(b"done\n");
    drop(input);
    let helper = helper.wait_with_output().unwrap();
    assert_eq!(
        helper.status.code(),
        Some(7),
        "{}",
        String::from_utf8_lossy(&helper.stderr)
    );
    write.unwrap();
    assert!(status.starts_with("gateway running pid="), "{status}");
    assert!(status.contains(" clients=1 running-turns=0 "), "{status}");
    assert!(!status.contains(":7890 "), "{status}");
    assert!(
        String::from_utf8(idle.stdout)
            .unwrap()
            .starts_with("gateway still running (1 client, 0 running turns)")
    );
    let stopped = cli(&root).args(["gateway", "status"]).output().unwrap();
    assert!(stopped.status.success());
    assert!(stopped.stdout.starts_with(b"gateway stopped db="));
}

#[test]
fn mcp_clients_hold_separate_leases_until_eof() {
    let test = TestHome {
        root: std::env::temp_dir().join(format!("vis-mcp-leases-{}", std::process::id())),
        daemon: None,
    };
    let package = test.root.join("vis-home/runtimes/toy/1.0.0");
    fs::create_dir_all(package.join("bin")).unwrap();
    fs::write(package.join("bin/toy"), "not started in this test").unwrap();
    fs::write(
        package.join("vis-runtime.json"),
        session_peer_manifest().to_string(),
    )
    .unwrap();
    let attach = || {
        let mut client = cli(&test.root)
            .current_dir(&test.root)
            .env("VIS_GATEWAY_START_PORT", "0")
            .env("VIS_GATEWAY_RESOURCES", &test.root)
            .args(["--runtime", "toy", "mcp", "serve"])
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .spawn()
            .unwrap();
        client
            .stdin
            .as_mut()
            .unwrap()
            .write_all(b"{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"tools/list\"}\n")
            .unwrap();
        let mut line = String::new();
        BufReader::new(client.stdout.take().unwrap())
            .read_line(&mut line)
            .unwrap();
        assert!(line.contains("\"tools\":"), "{line}");
        client
    };
    let status = || {
        let output = cli(&test.root)
            .args(["gateway", "status"])
            .output()
            .unwrap();
        String::from_utf8(output.stdout).unwrap()
    };
    let mut first = attach();
    let mut second = attach();
    let both = status();
    assert!(first.wait().unwrap().success());
    let one = status();
    assert!(second.wait().unwrap().success());
    let _ = cli(&test.root).args(["gateway", "stop"]).output();
    assert!(both.contains(" clients=2 "), "{both}");
    assert!(one.contains(" clients=1 "), "{one}");
}

#[test]
fn launcher_retries_a_missed_probe_without_spawning() {
    let test = TestHome {
        root: std::env::temp_dir().join(format!(
            "vis-cli-probe-{}-{}",
            std::process::id(),
            SystemTime::now()
                .duration_since(UNIX_EPOCH)
                .unwrap()
                .as_nanos()
        )),
        daemon: None,
    };
    let home = test.root.join("vis-home");
    let registry = home.join("gateway/registry");
    fs::create_dir_all(&registry).unwrap();
    let db = home.canonicalize().unwrap().join("vis.mdb");
    let key = vis_codec::etag::sha256_hex(db.to_str().unwrap().as_bytes());
    let listener = std::net::TcpListener::bind(("127.0.0.1", 0)).unwrap();
    let pid = std::process::id();
    fs::write(
        registry.join(format!("{key}.json")),
        serde_json::json!({"db": db, "created_at": 0, "pid": pid,
            "host": "127.0.0.1", "port": listener.local_addr().unwrap().port(), "secret": "fixture"})
            .to_string(),
    )
    .unwrap();
    listener.set_nonblocking(true).unwrap();
    let (observed, requests) = mpsc::channel();
    let server = thread::spawn(move || {
        let deadline = std::time::Instant::now() + Duration::from_secs(8);
        let mut missed = false;
        while std::time::Instant::now() < deadline {
            let (mut client, _) = match listener.accept() {
                Ok(pair) => pair,
                Err(err) if err.kind() == std::io::ErrorKind::WouldBlock => {
                    thread::sleep(Duration::from_millis(10));
                    continue;
                }
                Err(err) => panic!("Fixture listener failed: {err}"),
            };
            client.set_nonblocking(false).unwrap();
            client
                .set_read_timeout(Some(Duration::from_secs(1)))
                .unwrap();
            let mut reader = BufReader::new(&client);
            let mut request = String::new();
            reader.read_line(&mut request).unwrap();
            observed.send(request.clone()).unwrap();
            let mut length = 0;
            loop {
                let mut header = String::new();
                if reader.read_line(&mut header).unwrap() == 0 || header == "\r\n" {
                    break;
                }
                if let Some(value) = header.strip_prefix("content-length:") {
                    length = value.trim().parse().unwrap();
                }
            }
            reader.read_exact(&mut vec![0; length]).unwrap();
            let (status, data) = if request.starts_with("GET /healthz ") && !missed {
                missed = true;
                (
                    503,
                    serde_json::json!({"error":{"message":"Fixture missed its first probe"}}),
                )
            } else if request.starts_with("GET /healthz ") {
                (
                    200,
                    serde_json::json!({"status":"ok", "pid":pid, "db":db, "secret_match":true,
                    "protocol":{"protocol":26,"min_client":26,"min_gateway":26}}),
                )
            } else {
                (
                    200,
                    serde_json::json!({"client_id":"00000000-0000-0000-0000-000000000001"}),
                )
            };
            let data = data.to_string();
            write!(client, "HTTP/1.1 {status} Fixture\r\nContent-Length: {}\r\nConnection: close\r\n\r\n{data}", data.len()).unwrap();
            if request.starts_with("DELETE /v1/clients/") {
                return;
            }
        }
    });
    let output = cli(&test.root)
        .env("VIS_GATEWAY_START_PORT", "0")
        .args(["__launch", "desktop", "--", "/usr/bin/true"])
        .output()
        .unwrap();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    server.join().unwrap();
    let requests: Vec<_> = requests.into_iter().collect();
    assert_eq!(requests.len(), 4, "{requests:?}");
    assert_eq!(requests[0], requests[1]);
    assert!(requests[2].starts_with("POST /v1/clients "));
    assert!(requests[3].starts_with("DELETE /v1/clients/"));
    assert!(!registry.join(format!("{key}.boot.json")).exists());
}

fn check_settings(port: u16, home: &std::path::Path) {
    use serde_json::json;
    let root = home.join("project");
    let outside = home.join("outside");
    fs::create_dir(&root).unwrap();
    fs::create_dir(&outside).unwrap();
    std::os::unix::fs::symlink(&outside, root.join("alias")).unwrap();
    let config = home.join(".vis/config.yml");
    fs::write(
        &config,
        "jail: {enabled: true, filesystem: {deny_read: ['private/**']}}\n",
    )
    .unwrap();
    let project = send_json(
        port,
        "POST",
        "/v1/projects/actions/ensure",
        json!({"root":root,"name":"Project"}),
        200,
    );
    let pid = project["id"].as_str().unwrap();
    let target = |id, value| json!({"scope":"project","target_id":pid,"id":id,"action":"value","value":value});
    let setter =
        |id, value, status| send_json(port, "POST", "/v1/settings", target(id, value), status);
    let err = setter("jail_enabled", json!(false), 400);
    assert_eq!(err["error"]["type"], "settings/host-policy");
    // Merely declaring a path is not a grant. Canonicalize it before admission.
    setter(
        "filesystem_roots",
        json!([{"id":"alias","path":root.join("alias")}]),
        200,
    );
    let err = setter(
        "jail_filesystem",
        json!({"allow":["alias"],"deny_read":["private/**"]}),
        400,
    );
    assert_eq!(err["error"]["type"], "settings/host-policy");
    let kept = setter(
        "jail_filesystem",
        json!({"deny_read":["private/**","another/**"]}),
        200,
    );
    vis_testkit::assert_schema("gateway", "setting", &kept);
    let preview = "/v1/settings/sound_presets/preview";
    let muted = send_json(
        port,
        "POST",
        preview,
        json!({"slot":"finish","value":"  "}),
        200,
    );
    assert_eq!(muted, json!({"is_played":false}));
    vis_testkit::assert_schema("gateway", "setting_preview_result", &muted);
    let missing = send_json(
        port,
        "POST",
        preview,
        json!({"slot":"input","value":home.join("absent.wav")}),
        400,
    );
    assert_eq!(missing["error"]["type"], "invalid-preview");
    let unknown = send_json(
        port,
        "POST",
        preview,
        json!({"slot":"other","value":""}),
        400,
    );
    assert_eq!(unknown["error"]["message"], "Unknown sound: other");
}

#[test]
fn version_control_never_blocks_a_session_route() {
    use serde_json::{Value, json};
    let mut test = TestHome {
        root: std::env::temp_dir().join(format!(
            "vis-gateway-vc-{}-{}",
            std::process::id(),
            SystemTime::now()
                .duration_since(UNIX_EPOCH)
                .unwrap()
                .as_nanos()
        )),
        daemon: None,
    };
    let repos: Vec<PathBuf> = ["one", "two", "three"]
        .iter()
        .map(|name| test.root.join(name))
        .collect();
    for repo in &repos {
        fs::create_dir_all(repo.join(".git")).unwrap();
    }
    // A slow `git` on PATH. It records each call and reports each file of the
    // work tree as untracked.
    let shims = test.root.join("shims");
    let calls = test.root.join("git-calls");
    // Each git call waits for this file, so that the cache stays cold.
    let gate = test.root.join("git-gate");
    fs::create_dir_all(&shims).unwrap();
    let git = shims.join("git");
    fs::write(
        &git,
        format!(
            "#!/bin/sh\necho \"$*\" >> '{}'\nn=0\nwhile [ ! -e '{}' ] && [ $n -lt 200 ]; do /bin/sleep 0.05; n=$((n+1)); done\nprintf '# branch.oid abc\\0# branch.head main\\0'\nfor f in \"$3\"/*; do [ -e \"$f\" ] && printf '? %s\\0' \"${{f##*/}}\"; done\nexit 0\n",
            calls.display(),
            gate.display()
        ),
    )
    .unwrap();
    fs::set_permissions(&git, fs::Permissions::from_mode(0o700)).unwrap();
    let calls_for = |repo: &std::path::Path| -> usize {
        fs::read_to_string(&calls)
            .unwrap_or_default()
            .lines()
            .filter(|line| {
                line.contains(&format!(
                    "/{} status ",
                    repo.file_name().unwrap().to_string_lossy()
                ))
            })
            .count()
    };
    let state = test.root.join("vis-home");
    let manifest = session_peer_manifest();
    let id = manifest["id"].as_str().unwrap();
    let package = state
        .join("runtimes")
        .join(id)
        .join(manifest["version"].as_str().unwrap());
    let program = package.join(manifest["commands"]["session"][0].as_str().unwrap());
    fs::create_dir_all(program.parent().unwrap()).unwrap();
    fs::write(&program, "#!/bin/sh\nexit 1\n").unwrap();
    fs::set_permissions(&program, fs::Permissions::from_mode(0o700)).unwrap();
    fs::write(package.join("vis-runtime.json"), manifest.to_string()).unwrap();
    fs::write(state.join("config.yml"), "providers:\n  - id: local\n    base_url: http://127.0.0.1:9/v1\n    api_style: openai-compatible-chat\n    models:\n      - name: test\n").unwrap();
    let mut daemon = cli(&test.root)
        .env("PATH", &shims)
        .env("VIS_GATEWAY_RESOURCES", &test.root)
        .args(["gateway", "start", "--host", "127.0.0.1", "--port", "0"])
        .stdout(Stdio::piped())
        .spawn()
        .unwrap();
    let stdout = daemon.stdout.take().unwrap();
    test.daemon = Some(daemon);
    let mut line = String::new();
    BufReader::new(stdout).read_line(&mut line).unwrap();
    let port = line
        .strip_prefix("vis-agent gateway listening on http://127.0.0.1:")
        .unwrap()
        .trim()
        .parse()
        .unwrap();
    for _ in 0..100 {
        let wire = exchange(
            port,
            b"GET /readyz HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n",
        );
        if wire.starts_with("HTTP/1.1 200 ") {
            break;
        }
        thread::sleep(Duration::from_millis(20));
    }
    let create = |root: &PathBuf| -> String {
        let created = send_json(
            port,
            "POST",
            "/v1/sessions?include=resume",
            json!({"root":root,"runtime_id":id}),
            201,
        );
        vis_testkit::assert_schema("gateway", "session_created", &created);
        assert!(created["resume"]["root"].is_string());
        assert!(created["resume"].get("git").is_none());
        created["id"].as_str().unwrap().to_owned()
    };
    let sids: Vec<String> = repos.iter().map(create).collect();
    for sid in &sids {
        for path in [
            format!("/v1/sessions/{sid}?include=resume"),
            format!("/v1/sessions/{sid}/context"),
        ] {
            let answer = send_json(port, "GET", &path, Value::Null, 200);
            assert!(answer["resume"].get("git").is_none());
            assert!(answer.get("git").is_none());
        }
    }
    // Building the prompt exercises skill discovery.
    for sid in &sids {
        let prompt = send_json(
            port,
            "GET",
            &format!("/v1/sessions/{sid}/prompt"),
            Value::Null,
            200,
        );
        assert_eq!(prompt["token_source"], "estimate", "{prompt}");
        let turn = send_json(
            port,
            "POST",
            &format!("/v1/sessions/{sid}/turns"),
            json!({"request":"hello"}),
            202,
        );
        assert!(turn["turn_id"].is_string(), "{turn}");
    }
    thread::sleep(Duration::from_millis(500));
    // Create, open, the context, the prompt and a turn start no git process.
    assert!(!calls.exists(), "{:?}", fs::read_to_string(&calls));

    // A cold cache answers at once, while git still runs. Each read here is a
    // read of a cold cache, because git waits for the gate.
    let mut fastest = Duration::MAX;
    for round in 0..20 {
        let sid = &sids[round % sids.len()];
        let started = std::time::Instant::now();
        let cold = send_json(
            port,
            "GET",
            &format!("/v1/sessions/{sid}/vc"),
            Value::Null,
            200,
        );
        fastest = fastest.min(started.elapsed());
        vis_testkit::assert_schema("gateway", "session_vc", &cold);
        assert_eq!(
            cold,
            json!({"kind":"git","computed_at":null,"stale":false,"computing":true})
        );
    }
    assert!(fastest < Duration::from_millis(5), "{fastest:?}");

    // A second session on the same root shares the one git process.
    let twin = create(&repos[0]);
    let read = |sid: &str| {
        send_json(
            port,
            "GET",
            &format!("/v1/sessions/{sid}/vc"),
            Value::Null,
            200,
        )
    };
    // The twin reads while the first git process still waits at the gate.
    assert_eq!(read(&twin)["computing"], true);
    fs::write(&gate, "").unwrap();
    let mut ready = Value::Null;
    for _ in 0..200 {
        ready = read(&twin);
        if ready["computed_at"].is_u64() {
            break;
        }
        thread::sleep(Duration::from_millis(20));
    }
    vis_testkit::assert_schema("gateway", "session_vc", &ready);
    assert_eq!(ready["kind"], "git");
    assert_eq!(ready["branch"], "main");
    assert_eq!(ready["created"], 0);
    assert_eq!(read(&sids[0]), ready);
    // The old branch list does not dispatch.
    let wire = exchange(
        port,
        format!("GET /v1/sessions/{twin}/vc/branches HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\nX-Vis-Protocol: 26\r\n\r\n").as_bytes(),
    );
    assert!(wire.starts_with("HTTP/1.1 404 "), "{wire}");
    assert_eq!(calls_for(&repos[0]), 1);

    // A file change sends session.vc to each session on the root.
    let mut stream = TcpStream::connect(("127.0.0.1", port)).unwrap();
    write!(
        stream,
        "GET /v1/events?sids={twin} HTTP/1.1\r\nHost: localhost\r\nX-Vis-Protocol: 26\r\nAccept: text/event-stream\r\n\r\n"
    )
    .unwrap();
    let (send, receive) = mpsc::channel();
    thread::spawn(move || {
        for line in BufReader::new(stream).lines() {
            let Ok(line) = line else { return };
            if send.send(line).is_err() {
                return;
            }
        }
    });
    thread::sleep(Duration::from_millis(300));
    fs::write(repos[0].join("changed.txt"), "new").unwrap();
    let deadline = std::time::Instant::now() + Duration::from_secs(15);
    let mut event = Value::Null;
    while std::time::Instant::now() < deadline {
        let Ok(line) = receive.recv_timeout(Duration::from_millis(100)) else {
            continue;
        };
        if let Some(data) = line.strip_prefix("data: ")
            && let Ok(value) = serde_json::from_str::<Value>(data)
            && value["type"] == "session.vc"
        {
            event = value;
            break;
        }
    }
    assert_eq!(event["session_id"], twin.as_str(), "no session.vc event");
    vis_testkit::assert_schema("gateway", "session_event", &event);
    assert_eq!(event["kind"], "git");
    assert_eq!(event["created"], 1);
    assert_eq!(calls_for(&repos[0]), 2);
}

#[test]
fn a_session_refusal_names_the_missing_jail_resources() {
    use serde_json::{Value, json};
    let mut test = TestHome {
        root: std::env::temp_dir().join(format!(
            "vis-gateway-resources-{}-{}",
            std::process::id(),
            SystemTime::now()
                .duration_since(UNIX_EPOCH)
                .unwrap()
                .as_nanos()
        )),
        daemon: None,
    };
    let state = test.root.join("vis-home");
    let manifest = session_peer_manifest();
    let id = manifest["id"].as_str().unwrap();
    let package = state
        .join("runtimes")
        .join(id)
        .join(manifest["version"].as_str().unwrap());
    let program = package.join(manifest["commands"]["session"][0].as_str().unwrap());
    fs::create_dir_all(program.parent().unwrap()).unwrap();
    fs::write(&program, "#!/bin/sh\nexit 1\n").unwrap();
    fs::set_permissions(&program, fs::Permissions::from_mode(0o700)).unwrap();
    fs::write(package.join("vis-runtime.json"), manifest.to_string()).unwrap();
    fs::write(state.join("config.yml"), "providers:\n  - id: local\n    base_url: http://127.0.0.1:9/v1\n    api_style: openai-compatible-chat\n    models:\n      - name: test\n").unwrap();
    // A relative path resolves against the gateway folder, so it can name nothing.
    let missing = test.root.join("no-jail-resources");
    let mut daemon = cli(&test.root)
        .env("VIS_GATEWAY_RESOURCES", &missing)
        .args(["gateway", "start", "--host", "127.0.0.1", "--port", "0"])
        .stdout(Stdio::piped())
        .spawn()
        .unwrap();
    let stdout = daemon.stdout.take().unwrap();
    test.daemon = Some(daemon);
    let mut line = String::new();
    BufReader::new(stdout).read_line(&mut line).unwrap();
    let port = line
        .strip_prefix("vis-agent gateway listening on http://127.0.0.1:")
        .unwrap()
        .trim()
        .parse()
        .unwrap();
    for _ in 0..100 {
        let wire = exchange(
            port,
            b"GET /readyz HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n",
        );
        if wire.starts_with("HTTP/1.1 200 ") {
            break;
        }
        thread::sleep(Duration::from_millis(20));
    }
    let project_config = test.root.join("vis.yml");
    let runtime = vis_config::distribution_runtime();
    fs::write(
        &project_config,
        format!("{runtime}: {{environment: shared}}"),
    )
    .unwrap();
    let refused = send_json(port, "POST", "/v1/sessions", json!({"root":test.root}), 400);
    assert_eq!(refused["error"]["type"], "invalid-config");
    let message = refused["error"]["message"].as_str().unwrap();
    assert!(
        message.contains("environment: shared was removed"),
        "{message}"
    );
    assert!(message.contains("the project .venv"), "{message}");
    fs::remove_file(project_config).unwrap();
    let refused = send_json(
        port,
        "POST",
        "/v1/sessions",
        json!({"root":test.root,"runtime_id":id}),
        400,
    );
    let error = &refused["error"];
    assert_eq!(error["type"], "runtime-unavailable", "{refused}");
    assert_eq!(error["runtime_id"], Value::from(id), "{refused}");
    let message = error["message"].as_str().unwrap();
    assert!(
        message.contains(&missing.display().to_string())
            && message.contains("VIS_GATEWAY_RESOURCES"),
        "{message}"
    );
}

#[test]
fn cd_slash_is_local_and_does_not_follow_links_outside_the_root() {
    use serde_json::{Value, json};
    let mut test = TestHome {
        root: std::env::temp_dir().join(format!(
            "vis-gateway-cd-{}-{}",
            std::process::id(),
            SystemTime::now()
                .duration_since(UNIX_EPOCH)
                .unwrap()
                .as_nanos()
        )),
        daemon: None,
    };
    let root_dir = test.root.join("project");
    let child = root_dir.join("child folder");
    let outside = test.root.join("outside");
    fs::create_dir_all(&child).unwrap();
    fs::create_dir_all(&outside).unwrap();
    std::os::unix::fs::symlink(&outside, child.join("link")).unwrap();
    let provider = std::net::TcpListener::bind(("127.0.0.1", 0)).unwrap();
    let state = test.root.join("vis-home");
    let manifest = session_peer_manifest();
    let id = manifest["id"].as_str().unwrap();
    let version = manifest["version"].as_str().unwrap();
    let package = state.join("runtimes").join(id).join(version);
    let program = package.join(manifest["commands"]["session"][0].as_str().unwrap());
    fs::create_dir_all(program.parent().unwrap()).unwrap();
    fs::write(&program, "#!/bin/sh\nexit 1\n").unwrap();
    fs::set_permissions(&program, fs::Permissions::from_mode(0o700)).unwrap();
    fs::write(package.join("vis-runtime.json"), manifest.to_string()).unwrap();
    fs::write(state.join("config.yml"), format!("providers:\n  - id: local\n    base_url: http://127.0.0.1:{}/v1\n    api_style: openai-compatible-chat\n    models:\n      - name: test\n", provider.local_addr().unwrap().port())).unwrap();
    let mut daemon = cli(&test.root)
        .current_dir(&root_dir)
        .env("VIS_GATEWAY_RESOURCES", &test.root)
        .args(["gateway", "start", "--host", "127.0.0.1", "--port", "0"])
        .stdout(Stdio::piped())
        .spawn()
        .unwrap();
    let stdout = daemon.stdout.take().unwrap();
    test.daemon = Some(daemon);
    let (send, receive) = mpsc::channel();
    let banner = thread::spawn(move || {
        let mut line = String::new();
        let _ = BufReader::new(stdout).read_line(&mut line);
        let _ = send.send(line);
    });
    let line = receive
        .recv_timeout(Duration::from_secs(8))
        .expect("gateway banner");
    banner.join().unwrap();
    let port = line
        .strip_prefix("vis-agent gateway listening on http://127.0.0.1:")
        .unwrap()
        .trim()
        .parse()
        .unwrap();
    let mut ready = false;
    for _ in 0..100 {
        let wire = exchange(
            port,
            b"GET /readyz HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n",
        );
        if wire.starts_with("HTTP/1.1 200 ") {
            ready = true;
            break;
        }
        thread::sleep(Duration::from_millis(20));
    }
    assert!(ready, "gateway store did not get ready");
    let session = send_json(
        port,
        "POST",
        "/v1/sessions",
        json!({"root":root_dir,"title":"Local /cd","runtime_id":id}),
        201,
    );
    let sid = session["id"].as_str().unwrap();
    let base = format!("/v1/sessions/{sid}");
    let session = send_json(
        port,
        "GET",
        &format!("{base}?include=slashes"),
        Value::Null,
        200,
    );
    assert!(
        session["slashes"]["commands"]
            .as_array()
            .unwrap()
            .iter()
            .any(|c| c["name"] == "/cd")
    );
    let call = |request| {
        let turn = send_json(
            port,
            "POST",
            &format!("{base}/turns"),
            json!({"request":request}),
            202,
        );
        let id = turn["turn_id"].as_str().unwrap();
        let path = format!("{base}/turns/{id}");
        for _ in 0..50 {
            let row = send_json(port, "GET", &path, Value::Null, 200);
            if row["status"] == "completed" {
                assert_eq!(row["iteration_count"], 1);
                assert_eq!(row["tokens"]["input"], 0);
                return row["content"][0]["markdown"].as_str().unwrap().to_owned();
            }
            thread::sleep(Duration::from_millis(20));
        }
        panic!("host command did not finish: {request}");
    };
    assert!(call("/cd").starts_with("**Root:"));
    assert!(call("/cd child folder").contains("Root changed"));
    assert!(call("/cd link").contains("outside the session root"));
    let session = send_json(port, "GET", &base, Value::Null, 200);
    assert_eq!(
        session["root"],
        child.canonicalize().unwrap().to_str().unwrap()
    );
    provider.set_nonblocking(true).unwrap();
    assert_eq!(
        provider.accept().unwrap_err().kind(),
        std::io::ErrorKind::WouldBlock
    );
}

/// `mcp add-from-claude-desktop` reads the Claude Desktop file under HOME and
/// writes the servers it can use, as in Vis. No gateway is needed for `local`
/// and `project`.
#[test]
fn mcp_add_from_claude_desktop_imports_into_file_scopes() {
    let test = TestHome {
        root: std::env::temp_dir().join(format!(
            "vis-gateway-desktop-{}-{}",
            std::process::id(),
            SystemTime::now()
                .duration_since(UNIX_EPOCH)
                .unwrap()
                .as_nanos()
        )),
        daemon: None,
    };
    let root_dir = test.root.join("project");
    fs::create_dir_all(&root_dir).unwrap();
    let run = |args: &[&str]| {
        let output = cli(&test.root)
            .current_dir(&root_dir)
            .arg("mcp")
            .arg("add-from-claude-desktop")
            .args(args)
            .output()
            .unwrap();
        (
            output.status.code(),
            String::from_utf8(output.stdout).unwrap(),
            String::from_utf8(output.stderr).unwrap(),
        )
    };
    assert_eq!(
        run(&[]),
        (
            Some(0),
            "No MCP servers found in Claude Desktop configuration or configuration file does not exist.\n".into(),
            String::new()
        )
    );
    let desktop = if cfg!(target_os = "macos") {
        test.root.join("Library/Application Support/Claude")
    } else {
        test.root.join(".config/Claude")
    };
    fs::create_dir_all(&desktop).unwrap();
    fs::write(
        desktop.join("claude_desktop_config.json"),
        serde_json::json!({"mcpServers": {
            "fs": {"command": "npx", "args": ["-y", "@fs/server", "/tmp"], "env": {"LEVEL": "${VIS_TEST_UNSET_LEVEL:-debug}"}},
            "web": {"type": "http", "url": "https://example.test/mcp"},
            "socket": {"type": "ws", "url": "wss://example.test"}
        }})
        .to_string(),
    )
    .unwrap();
    let local = root_dir.canonicalize().unwrap().join(".vis/config.yml");
    fs::create_dir_all(local.parent().unwrap()).unwrap();
    fs::write(
        &local,
        "mcp:\n  servers:\n    fs:\n      transport: stdio\n      command: old\n",
    )
    .unwrap();
    assert_eq!(
        run(&[]),
        (
            Some(0),
            "Successfully imported 2 MCP server(s) to local config.\n".into(),
            "Skipped socket: Vis cannot use its configuration.\n".into()
        )
    );
    let yaml = fs::read_to_string(&local).unwrap();
    assert!(yaml.contains("command: old"), "{yaml}");
    assert!(
        yaml.contains("fs_1:") && yaml.contains("LEVEL: debug"),
        "{yaml}"
    );
    assert!(
        yaml.contains("web:") && yaml.contains("streamable_http"),
        "{yaml}"
    );

    let (code, stdout, _) = run(&["-s", "project"]);
    assert_eq!(
        (code, stdout.as_str()),
        (
            Some(0),
            "Successfully imported 2 MCP server(s) to project config.\n"
        )
    );
    let project: serde_json::Value =
        serde_json::from_str(&fs::read_to_string(root_dir.join(".mcp.json")).unwrap()).unwrap();
    assert_eq!(
        project["mcpServers"]["web"],
        serde_json::json!({"type": "http", "url": "https://example.test/mcp"})
    );
    assert_eq!(project["mcpServers"]["fs"]["command"], "npx");

    assert_eq!(
        run(&["extra"]),
        (
            Some(2),
            String::new(),
            "vis-agent: Unexpected arguments: extra\n".into()
        )
    );
}

/// `set runtime`, bare list commands, MCP file scopes and the `-p` checks that run
/// before any turn, against an isolated gateway.
#[test]
fn cli_settings_mcp_files_and_print_checks_follow_vis() {
    let mut test = TestHome {
        root: std::env::temp_dir().join(format!(
            "vis-gateway-cli-{}-{}",
            std::process::id(),
            SystemTime::now()
                .duration_since(UNIX_EPOCH)
                .unwrap()
                .as_nanos()
        )),
        daemon: None,
    };
    let root_dir = test.root.join("project");
    fs::create_dir_all(&root_dir).unwrap();
    let state = test.root.join("vis-home");
    let manifest = session_peer_manifest();
    let id = manifest["id"].as_str().unwrap().to_owned();
    let package = state
        .join("runtimes")
        .join(&id)
        .join(manifest["version"].as_str().unwrap());
    let program = package.join(manifest["commands"]["session"][0].as_str().unwrap());
    fs::create_dir_all(program.parent().unwrap()).unwrap();
    fs::write(&program, "#!/bin/sh\nexit 1\n").unwrap();
    fs::set_permissions(&program, fs::Permissions::from_mode(0o700)).unwrap();
    fs::write(package.join("vis-runtime.json"), manifest.to_string()).unwrap();
    let run = |args: &[&str]| {
        let output = cli(&test.root)
            .current_dir(&root_dir)
            .env("VIS_GATEWAY_RESOURCES", &test.root)
            .args(args)
            .output()
            .unwrap();
        (
            output.status.code(),
            String::from_utf8(output.stdout).unwrap(),
            String::from_utf8(output.stderr).unwrap(),
        )
    };
    let ok = |args: &[&str]| {
        let (code, stdout, stderr) = run(args);
        assert_eq!(code, Some(0), "{args:?}: {stderr}");
        stdout
    };

    // set runtime
    assert!(ok(&["set", "runtime"]).ends_with(" (default)\n"));
    assert_eq!(
        run(&["set", "runtime", "Bad"]),
        (
            Some(2),
            String::new(),
            "vis-agent: Invalid runtime ID: \"Bad\". Use 1 to 40 lowercase letters, digits or hyphens. Start with a letter.\n".into()
        )
    );
    assert_eq!(ok(&["set", "runtime", &id]), format!("{id}\n"));
    assert_eq!(ok(&["set", "runtime"]), format!("{id} (config)\n"));
    assert!(
        fs::read_to_string(state.join("state.yml"))
            .unwrap()
            .contains(&format!("runtime: {id}"))
    );

    // MCP local and project scopes, as `claude mcp` writes them.
    let local = root_dir.canonicalize().unwrap().join(".vis/config.yml");
    let project = root_dir.canonicalize().unwrap().join(".mcp.json");
    assert_eq!(
        ok(&["mcp", "add", "demo", "--", "npx", "-y", "pkg"]),
        format!(
            "Added stdio MCP server demo with command: npx -y pkg to local config\nFile modified: {}\n",
            local.display()
        )
    );
    assert!(fs::read_to_string(&local).unwrap().contains("demo:"));
    let (code, _, stderr) = run(&["mcp", "add", "demo", "--", "npx"]);
    assert_eq!(code, Some(2));
    assert_eq!(
        stderr,
        "vis-agent: MCP server demo already exists in local config\n"
    );
    ok(&[
        "mcp",
        "add-json",
        "web",
        r#"{"type":"http","url":"https://example.test/mcp"}"#,
        "-s",
        "project",
    ]);
    let written: serde_json::Value =
        serde_json::from_str(&fs::read_to_string(&project).unwrap()).unwrap();
    assert_eq!(
        written,
        serde_json::json!({"mcpServers":{"web":{"type":"http","url":"https://example.test/mcp"}}})
    );
    assert!(
        ok(&["mcp", "remove", "web"]).starts_with("Removed MCP server web from project config\n")
    );
    // An unscoped remove looks in the local, project and user files, as in Vis.
    fs::write(
        state.join("config.yml"),
        "mcp:\n  servers:\n    demo:\n      transport: stdio\n      command: npx\n",
    )
    .unwrap();
    let (code, _, stderr) = run(&["mcp", "remove", "demo"]);
    assert_eq!(code, Some(2));
    assert_eq!(
        stderr,
        "vis-agent: MCP server \"demo\" exists in multiple scopes:\n  - Local config (private to you in this project)\n  - User config (available in all your projects)\n\nTo remove from a specific scope, use:\n  vis-agent mcp remove \"demo\" -s local\n  vis-agent mcp remove \"demo\" -s user\n"
    );
    fs::remove_file(state.join("config.yml")).unwrap();
    let (code, _, stderr) = run(&["mcp", "remove", "absent"]);
    assert_eq!(
        (code, stderr.as_str()),
        (
            Some(2),
            "vis-agent: No MCP server found with name: \"absent\"\n"
        )
    );
    assert!(
        ok(&["mcp", "remove", "demo", "-s", "local"])
            .starts_with("Removed MCP server demo from local config\n")
    );

    // -p checks that run before any provider spend.
    let (code, stdout, stderr) = run(&["-p", "--json-schema", "false", "hi"]);
    assert_eq!((code, stdout.as_str()), (Some(2), ""));
    assert_eq!(
        stderr,
        "vis-agent: --json-schema is not a usable JSON Schema\n  /: the schema false accepts no answer\n"
    );
    let (code, stdout, _) = run(&["-p", "--json", "--json-schema", "@missing.json", "hi"]);
    assert_eq!(code, Some(2));
    assert_eq!(
        serde_json::from_str::<serde_json::Value>(&stdout).unwrap(),
        serde_json::json!({"status":"error","error":"--json-schema file missing.json does not exist"})
    );
    let (code, _, stderr) = run(&["-p", "--toggles", "nope", "hi"]);
    assert_eq!(
        (code, stderr.as_str()),
        (Some(2), "vis-agent: Toggle needs NAME=VALUE, got: nope\n")
    );

    // Toggles are checked against the gateway catalog before the turn.
    // No retry delays: the failed turn below ends at once and does not wait for the backoff.
    let provider = std::net::TcpListener::bind(("127.0.0.1", 0)).unwrap();
    fs::write(
        state.join("config.yml"),
        format!(
            "providers:\n  - id: local\n    base_url: http://127.0.0.1:{}/v1\n    api_style: openai-compatible-chat\n    models:\n      - name: test\nrouter:\n  rate_limit:\n    same_provider_delays_ms: []\n",
            provider.local_addr().unwrap().port()
        ),
    )
    .unwrap();
    let mut daemon = cli(&test.root)
        .current_dir(&root_dir)
        .env("VIS_GATEWAY_RESOURCES", &test.root)
        .args(["gateway", "start", "--host", "127.0.0.1", "--port", "0"])
        .stdout(Stdio::piped())
        .spawn()
        .unwrap();
    let stdout = daemon.stdout.take().unwrap();
    test.daemon = Some(daemon);
    let mut line = String::new();
    BufReader::new(stdout).read_line(&mut line).unwrap();
    let port: u16 = line
        .strip_prefix("vis-agent gateway listening on http://127.0.0.1:")
        .unwrap()
        .trim()
        .parse()
        .unwrap();
    let ready = b"GET /readyz HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n";
    let deadline = std::time::Instant::now() + Duration::from_secs(5);
    while !exchange(port, ready).starts_with("HTTP/1.1 200 ") {
        assert!(
            std::time::Instant::now() < deadline,
            "gateway did not get ready"
        );
        thread::sleep(Duration::from_millis(20));
    }
    let gateway = format!("http://127.0.0.1:{port}");
    for (pair, error) in [
        ("unknown_toggle_x=1", "Unknown toggle: unknown_toggle_x"),
        (
            "reasoning_level=wrong",
            "Invalid value for reasoning_level: wrong",
        ),
    ] {
        let (code, _, stderr) = run(&["--gateway", &gateway, "-p", "--toggles", pair, "hi"]);
        assert_eq!(code, Some(2), "{pair}: {stderr}");
        assert_eq!(stderr, format!("vis-agent: {error}\n"));
    }
    // The trajectory file is written even when the turn fails. A closed provider port fails fast.
    drop(provider);
    let trajectory = test.root.join("out/run.json");
    let (code, _, _) = run(&[
        "--gateway",
        &gateway,
        "-p",
        "--trajectory",
        trajectory.to_str().unwrap(),
        "hi",
    ]);
    assert_eq!(code, Some(1));
    let document: serde_json::Value =
        serde_json::from_str(&fs::read_to_string(&trajectory).unwrap()).unwrap();
    assert_eq!(document["schema_version"], "ATIF-v1.8");
    assert_eq!(document["steps"][0]["message"], "hi");
    assert_eq!(
        fs::metadata(&trajectory).unwrap().permissions().mode() & 0o777,
        0o600
    );
    // A temporary run leaves no session.
    assert_eq!(
        ok(&["--gateway", &gateway, "sessions"]),
        "No sessions found.\n"
    );

    // `mcp serve` lists the tool of the selected runtime and answers on stdout only.
    let mut serve = cli(&test.root)
        .current_dir(&root_dir)
        .env("VIS_GATEWAY_RESOURCES", &test.root)
        .args(["--gateway", &gateway, "mcp", "serve"])
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::null())
        .spawn()
        .unwrap();
    let input = [
        r#"{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-06-18"}}"#,
        r#"{"jsonrpc":"2.0","method":"notifications/initialized"}"#,
        r#"{"jsonrpc":"2.0","id":2,"method":"tools/list"}"#,
        r#"{"jsonrpc":"2.0","id":3,"method":"tools/call","params":{"name":"other","arguments":{"code":"1"}}}"#,
    ];
    serve
        .stdin
        .take()
        .unwrap()
        .write_all(format!("{}\n", input.join("\n")).as_bytes())
        .unwrap();
    let output = serve.wait_with_output().unwrap();
    assert_eq!(output.status.code(), Some(0));
    let lines: Vec<serde_json::Value> = String::from_utf8(output.stdout)
        .unwrap()
        .lines()
        .map(|line| serde_json::from_str(line).unwrap())
        .collect();
    assert_eq!(lines.len(), 3, "{lines:?}");
    assert_eq!(lines[0]["result"]["protocolVersion"], "2025-06-18");
    assert_eq!(
        lines[1]["result"]["tools"][0]["name"],
        manifest["session"]["tool"]["name"]
    );
    assert_eq!(
        lines[1]["result"]["tools"][0]["inputSchema"]["required"],
        serde_json::json!(["code"])
    );
    assert_eq!(lines[2]["error"]["code"], -32602);
}

#[test]
#[ignore = "Set VIS_TEST_SLASH_RUNTIME, VIS_TEST_SLASH_INTERPRETER and VIS_TEST_EXTENSION_RESOURCES"]
fn installed_slash_runs_without_a_model_and_binds_view_actions() {
    use serde_json::{Value, json};
    let input = |key| PathBuf::from(std::env::var_os(key).unwrap());
    let runtime = input("VIS_TEST_SLASH_RUNTIME");
    let interpreter = input("VIS_TEST_SLASH_INTERPRETER");
    let descriptor: Value =
        serde_json::from_slice(&fs::read(runtime.join("vis-runtime.json")).unwrap()).unwrap();
    let id = descriptor["id"].as_str().unwrap();
    let resources = input("VIS_TEST_EXTENSION_RESOURCES");
    let mut test = TestHome {
        root: std::env::temp_dir().join(format!("vis-installed-slash-{}", std::process::id())),
        daemon: None,
    };
    let home = test.root.join("vis-home");
    let package = home.join("runtimes").join(id);
    fs::create_dir_all(&package).unwrap();
    for (from, to) in [
        (&runtime, &package),
        (&resources.join("vis-jail"), &test.root),
    ] {
        assert!(
            Command::new("/bin/cp")
                .arg("-R")
                .arg(from)
                .arg(to)
                .status()
                .unwrap()
                .success()
        );
    }
    fs::write(home.join("config.yml"), json!({
        "runtime_settings":{(id):{"interpreter":interpreter}},
        "providers":[{"id":"offline","base_url":"http://127.0.0.1:1/v1","api_style":"openai","models":["test-model"]}]
    }).to_string()).unwrap();
    let source = test.root.join("fixture");
    let project = test.root.join("project");
    fs::create_dir(&source).unwrap();
    fs::create_dir(&project).unwrap();
    fs::write(
        source.join("extension.py"),
        include_str!("fixtures/slash_extension.py"),
    )
    .unwrap();
    fs::write(source.join("vis-extension.json"), json!({
        "contract_version":2,"name":"slash-fixture","version":"1.0.0",
        "description":"A slash callback regression fixture.","category":"tools","tools":[],
        "implementations":{(id):"extension.py"},
        "slash_commands":[{"name":"slash-test","handler":"run","doc":"Open the test view.","usage":"[check]"}],
        "apps":[{"placement":"session","key":"slash-test","title":"Slash test","roles":["leader"],"handler":"open_app"}],
        "app_actions":[{"id":"clicked","handler":"clicked"}]
    }).to_string()).unwrap();
    let installed = cli(&test.root)
        .current_dir(&project)
        .env("VIS_GATEWAY_RESOURCES", &test.root)
        .env("PATH", std::env::var_os("PATH").unwrap())
        .args([
            "--runtime",
            id,
            "extension",
            "install",
            "--project",
            "--trust",
        ])
        .arg(&source)
        .output()
        .unwrap();
    assert!(
        installed.status.success(),
        "{}",
        String::from_utf8_lossy(&installed.stderr)
    );
    let (daemon, port) = start_ready(&test.root, &project);
    test.daemon = Some(daemon);
    let session = send_json(
        port,
        "POST",
        "/v1/sessions",
        json!({"root":project,"runtime_id":id}),
        201,
    );
    let sid = session["id"].as_str().unwrap();
    let base = format!("/v1/sessions/{sid}");
    let catalog = || {
        send_json(
            port,
            "GET",
            &format!("{base}?include=slashes"),
            Value::Null,
            200,
        )
    };
    let views = || {
        send_json(
            port,
            "GET",
            &format!("{base}?include=live_views"),
            Value::Null,
            200,
        )["live_views"]["views"]
            .as_array()
            .unwrap()
            .clone()
    };
    let call = |request, status| {
        let turn = send_json(
            port,
            "POST",
            &format!("{base}/turns"),
            json!({"request":request}),
            202,
        );
        let id = turn["turn_id"].as_str().unwrap();
        for _ in 0..250 {
            let row = send_json(port, "GET", &format!("{base}/turns/{id}"), Value::Null, 200);
            if matches!(row["status"].as_str(), Some("completed" | "failed")) {
                assert_eq!(row["status"], status, "{row}");
                assert_eq!(row["tokens"]["input"], 0, "{row}");
                return row;
            }
            thread::sleep(Duration::from_millis(20));
        }
        panic!("slash turn did not finish: {request}");
    };
    assert!(
        catalog()["slashes"]["commands"]
            .as_array()
            .unwrap()
            .contains(&json!({"name":"/slash-test","doc":"Open the test view.","usage":"[check]"}))
    );
    assert_eq!(
        call("/slash-test check", "completed")["content"][0]["markdown"],
        "Static check\n\nDone"
    );
    assert!(views().is_empty());
    assert!(
        call("/slash-test fail", "failed")
            .to_string()
            .contains("Fixture callback failed")
    );
    assert_eq!(
        call("/slash-test", "completed")["content"][0]["markdown"],
        "Opened 1"
    );
    let opened = views();
    assert_eq!(opened.len(), 1, "{opened:?}");
    let view = opened[0]["id"].as_str().unwrap();
    assert_eq!(
        call("/slash-test", "completed")["content"][0]["markdown"],
        "Opened 2"
    );
    assert_eq!(
        views()
            .iter()
            .map(|row| row["id"].as_str().unwrap())
            .collect::<Vec<_>>(),
        [view]
    );
    let action = |view, expected| {
        let answer = send_json(
            port,
            "POST",
            &format!("{base}/views/{view}/actions"),
            json!({"action":"activate","node_id":"go"}),
            200,
        );
        assert_eq!(answer["is_accepted"], true, "{answer}");
        for _ in 0..100 {
            let row = send_json(
                port,
                "GET",
                &format!("{base}/views/live/{view}"),
                Value::Null,
                200,
            );
            if row["view"]["nodes"]
                .as_array()
                .unwrap()
                .iter()
                .any(|node| node["text"] == expected)
            {
                return;
            }
            thread::sleep(Duration::from_millis(20));
        }
        panic!("action did not reach the owning worker: {expected}");
    };
    action(view, "Delivered 2");
    call("/reload", "completed");
    assert_eq!(
        call("/slash-test", "completed")["content"][0]["markdown"],
        "Opened 1"
    );
    action(views()[0]["id"].as_str().unwrap(), "Delivered 1");
}

/// Start `vis` for `root` and return it with its port once it is ready.
fn start_ready(root: &std::path::Path, root_dir: &std::path::Path) -> (Child, u16) {
    start_command(cli(root), root, root_dir)
}

fn start_command(
    command: Command,
    root: &std::path::Path,
    root_dir: &std::path::Path,
) -> (Child, u16) {
    start_with_auth(command, root, root_dir, false)
}

fn start_with_auth(
    mut command: Command,
    root: &std::path::Path,
    root_dir: &std::path::Path,
    require_token: bool,
) -> (Child, u16) {
    let mut daemon = command
        .current_dir(root_dir)
        .env("VIS_GATEWAY_RESOURCES", root)
        .args(["gateway", "start", "--host", "127.0.0.1", "--port", "0"])
        .args(require_token.then_some("--require-token"))
        .stdout(Stdio::piped())
        .spawn()
        .unwrap();
    let port = wait_ready(&mut daemon, root, require_token);
    (daemon, port)
}

fn wait_ready(daemon: &mut Child, root: &std::path::Path, require_token: bool) -> u16 {
    let stdout = daemon.stdout.take().unwrap();
    let (send, receive) = mpsc::channel();
    thread::spawn(move || {
        let mut line = String::new();
        let _ = BufReader::new(stdout).read_line(&mut line);
        let _ = send.send(line);
    });
    let line = receive
        .recv_timeout(Duration::from_secs(8))
        .expect("gateway banner");
    let port = line
        .strip_prefix("vis-agent gateway listening on http://127.0.0.1:")
        .unwrap()
        .trim()
        .parse()
        .unwrap();
    let auth = if require_token {
        let Ok(token) = fs::read_to_string(root.join("vis-home/gateway.token")) else {
            let _ = daemon.kill();
            let _ = daemon.wait();
            panic!("missing test token");
        };
        format!("Authorization: Bearer {}\r\n", token.trim())
    } else {
        String::new()
    };
    let probe =
        format!("GET /readyz HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n{auth}\r\n");
    for _ in 0..200 {
        let wire = exchange(port, probe.as_bytes());
        if wire.starts_with("HTTP/1.1 200 ") {
            return port;
        }
        thread::sleep(Duration::from_millis(20));
    }
    let _ = daemon.kill();
    let _ = daemon.wait();
    panic!("gateway store did not get ready");
}

#[test]
fn gateway_exits_after_persistent_store_loss() {
    let root = std::env::temp_dir().join(format!("vis-lost-db-{}", std::process::id()));
    fs::create_dir(&root).unwrap();
    let (child, port) = start_ready(&root, &root);
    let mut home = TestHome {
        root,
        daemon: Some(child),
    };
    let db = home.root.join("vis-home/vis.mdb/store.db");
    let saved = db.with_extension("saved");
    fs::rename(&db, &saved).unwrap();
    thread::sleep(Duration::from_millis(1300));
    fs::rename(&saved, &db).unwrap();
    thread::sleep(Duration::from_millis(1300));
    assert!(
        exchange(
            port,
            b"GET /healthz HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n"
        )
        .starts_with("HTTP/1.1 200")
    );
    fs::remove_file(db).unwrap();
    for _ in 0..80 {
        if let Some(status) = home.daemon.as_mut().unwrap().try_wait().unwrap() {
            assert!(status.success());
            return;
        }
        thread::sleep(Duration::from_millis(100));
    }
    panic!("gateway still listening after its store was removed");
}

#[cfg(unix)]
#[test]
fn gateway_follows_test_owner_lifetime() {
    let root = std::env::temp_dir().join(format!("vis-test-owner-{}", std::process::id()));
    fs::create_dir(&root).unwrap();
    let mut owner = Command::new("sleep").arg("15").spawn().unwrap();
    let mut command = cli(&root);
    command.env("VIS_GATEWAY_OWNER_PID", owner.id().to_string());
    let (child, _) = start_command(command, &root, &root);
    let mut home = TestHome {
        root,
        daemon: Some(child),
    };
    owner.kill().unwrap();
    owner.wait().unwrap();
    for _ in 0..50 {
        if let Some(status) = home.daemon.as_mut().unwrap().try_wait().unwrap() {
            assert!(status.success());
            return;
        }
        thread::sleep(Duration::from_millis(100));
    }
    panic!("gateway outlived its test owner");
}

#[test]
fn gateway_started_in_task_scratch_is_managed() {
    let root = std::env::temp_dir().join(format!("vis-task-test-{}", std::process::id()));
    fs::create_dir(&root).unwrap();
    let mut command = cli(&root);
    command.env("VIS_SESSION_TMPDIR", &root);
    let (child, port) = start_command(command, &root, &root);
    let home = TestHome {
        root,
        daemon: Some(child),
    };
    assert_eq!(
        send_json(port, "GET", "/healthz", serde_json::Value::Null, 200)["managed"],
        true
    );
    #[cfg(unix)]
    {
        let mut home = home;
        let child = home.daemon.as_mut().unwrap();
        assert!(
            Command::new("kill")
                .args(["-INT", &child.id().to_string()])
                .status()
                .unwrap()
                .success()
        );
        for _ in 0..50 {
            if let Some(status) = child.try_wait().unwrap() {
                assert!(status.success());
                return;
            }
            thread::sleep(Duration::from_millis(100));
        }
        panic!("task gateway ignored SIGINT");
    }
    #[cfg(not(unix))]
    drop(home);
}

/// A gateway that dies during a turn leaves its queued turn. The next gateway
/// shows that turn with the times that Vis stored.
#[test]
fn a_new_gateway_keeps_the_queued_turn_of_a_dead_one() {
    use serde_json::{Value, json};
    let mut test = TestHome {
        root: std::env::temp_dir().join(format!(
            "vis-gateway-restart-{}-{}",
            std::process::id(),
            SystemTime::now()
                .duration_since(UNIX_EPOCH)
                .unwrap()
                .as_nanos()
        )),
        daemon: None,
    };
    let root_dir = test.root.join("project");
    fs::create_dir_all(&root_dir).unwrap();
    // The provider takes the call and never answers, so the turn stays open.
    let provider = std::net::TcpListener::bind(("127.0.0.1", 0)).unwrap();
    let state = test.root.join("vis-home");
    fs::create_dir_all(&state).unwrap();
    let manifest = session_peer_manifest();
    let id = manifest["id"].as_str().unwrap().to_owned();
    let package = state
        .join("runtimes")
        .join(&id)
        .join(manifest["version"].as_str().unwrap());
    let program = package.join(manifest["commands"]["session"][0].as_str().unwrap());
    fs::create_dir_all(program.parent().unwrap()).unwrap();
    fs::write(&program, "#!/bin/sh\nexit 1\n").unwrap();
    fs::set_permissions(&program, fs::Permissions::from_mode(0o700)).unwrap();
    fs::write(package.join("vis-runtime.json"), manifest.to_string()).unwrap();
    fs::write(state.join("config.yml"), format!("providers:\n  - id: local\n    base_url: http://127.0.0.1:{}/v1\n    api_style: openai-compatible-chat\n    models:\n      - name: test\ntitling:\n  mode: disabled\n", provider.local_addr().unwrap().port())).unwrap();
    let (daemon, port) = start_ready(&test.root, &root_dir);
    test.daemon = Some(daemon);
    let session = send_json(
        port,
        "POST",
        "/v1/sessions",
        json!({"root":root_dir,"title":"Restart","runtime_id":id}),
        201,
    );
    let base = format!("/v1/sessions/{}", session["id"].as_str().unwrap());
    send_json(
        port,
        "POST",
        &format!("{base}/turns"),
        json!({"request":"work"}),
        202,
    );
    let (accepted, held) = mpsc::channel();
    let listener = provider.try_clone().unwrap();
    thread::spawn(move || {
        if let Ok((stream, _)) = listener.accept() {
            let _ = accepted.send(stream);
        }
    });
    let held = held
        .recv_timeout(Duration::from_secs(20))
        .expect("the turn reached the provider");
    let queued = send_json(
        port,
        "POST",
        &format!("{base}/turns"),
        json!({"request":"later"}),
        202,
    );
    assert_eq!(queued["status"], "queued", "{queued}");
    let path = format!("{base}/turns?status=queued");
    let before = send_json(port, "GET", &path, Value::Null, 200);
    let dead = test.daemon.as_mut().unwrap();
    Command::new("kill")
        .args(["-TERM", &dead.id().to_string()])
        .status()
        .unwrap();
    drop(held);
    let deadline = std::time::Instant::now() + Duration::from_secs(20);
    loop {
        if let Some(status) = dead.try_wait().unwrap() {
            assert!(status.success(), "gateway shutdown failed: {status}");
            break;
        }
        assert!(
            std::time::Instant::now() < deadline,
            "gateway did not stop after SIGTERM"
        );
        thread::sleep(Duration::from_millis(50));
    }
    thread::sleep(Duration::from_millis(1100));
    let (daemon, port) = start_ready(&test.root, &root_dir);
    test.daemon = Some(daemon);
    let after = send_json(port, "GET", &path, Value::Null, 200);
    assert_eq!(after["turns"], before["turns"], "{after}");
    let all = send_json(port, "GET", &format!("{base}/turns"), Value::Null, 200);
    let row = all["turns"]
        .as_array()
        .unwrap()
        .iter()
        .find(|row| row["turn_id"] == queued["turn_id"])
        .unwrap_or_else(|| panic!("{all}"));
    assert_eq!(row["created_at"], queued["created_at"], "{all}");
}

/// A fake gateway for the one-shot client. Its event stream closes at once,
/// and the turn record stays `streaming` for `streaming_reads` reads.
struct FakeGateway {
    port: u16,
    log: std::sync::Arc<std::sync::Mutex<Vec<String>>>,
}

const FAKE_SID: &str = "11111111-1111-4111-8111-111111111111";
const FAKE_TID: &str = "22222222-2222-4222-8222-222222222222";
const FAKE_CID: &str = "33333333-3333-4333-8333-333333333333";

fn fake_gateway(streaming_reads: usize) -> FakeGateway {
    use std::net::TcpListener;
    use std::sync::{Arc, Mutex};
    let listener = TcpListener::bind("127.0.0.1:0").unwrap();
    let port = listener.local_addr().unwrap().port();
    let log = Arc::new(Mutex::new(Vec::new()));
    let seen = Arc::clone(&log);
    thread::spawn(move || {
        let mut reads = 0;
        for stream in listener.incoming() {
            let Ok(mut stream) = stream else { continue };
            let mut reader = BufReader::new(stream.try_clone().unwrap());
            let mut line = String::new();
            if reader.read_line(&mut line).is_err() {
                continue;
            }
            let mut length = 0;
            loop {
                let mut header = String::new();
                reader.read_line(&mut header).unwrap();
                if header.trim().is_empty() {
                    break;
                }
                if let Some(v) = header.to_ascii_lowercase().strip_prefix("content-length:") {
                    length = v.trim().parse().unwrap();
                }
            }
            let mut body = vec![0; length];
            reader.read_exact(&mut body).unwrap();
            let mut parts = line.split_whitespace();
            let method = parts.next().unwrap_or_default().to_owned();
            let path = parts.next().unwrap_or_default().to_owned();
            seen.lock().unwrap().push(format!("{method} {path}"));
            let turn = format!("/v1/sessions/{FAKE_SID}/turns/{FAKE_TID}");
            let (kind, data) = match (method.as_str(), path.as_str()) {
                ("GET", "/healthz") => ("application/json", r#"{"status":"ok"}"#.to_owned()),
                ("POST", "/v1/systemone") => ("application/json", String::from_utf8(body).unwrap()),
                ("POST", "/v1/clients") => (
                    "application/json",
                    format!(r#"{{"client_id":"{FAKE_CID}"}}"#),
                ),
                ("POST", "/v1/sessions") => {
                    ("application/json", format!(r#"{{"id":"{FAKE_SID}"}}"#))
                }
                ("POST", p) if p.ends_with("/turns") => (
                    "application/json",
                    format!(r#"{{"turn_id":"{FAKE_TID}","status":"queued","seq":7}}"#),
                ),
                ("GET", p) if p.starts_with("/v1/events") => ("text/event-stream", String::new()),
                ("GET", p) if p == turn => {
                    reads += 1;
                    let status = if reads <= streaming_reads {
                        "streaming"
                    } else {
                        "completed"
                    };
                    (
                        "application/json",
                        format!(
                            r#"{{"turn_id":"{FAKE_TID}","status":"{status}","content":[{{"type":"prose","id":"b1","markdown":"done"}}]}}"#
                        ),
                    )
                }
                _ => ("application/json", "{}".to_owned()),
            };
            let _ = write!(
                stream,
                "HTTP/1.1 200 OK\r\nContent-Type: {kind}\r\nContent-Length: {}\r\nConnection: close\r\n\r\n{data}",
                data.len()
            );
        }
    });
    FakeGateway { port, log }
}

fn one_shot(port: u16, home: &std::path::Path) -> Command {
    let mut cmd = cli(home);
    cmd.args([
        "-p",
        "--json",
        "--gateway",
        &format!("http://127.0.0.1:{port}"),
        "say done",
    ]);
    cmd
}

/// `-p --json` waits for the final turn record, also when the event stream
/// ends first, and prints one JSON object.
#[test]
fn one_shot_json_waits_for_the_final_record() {
    let home = std::env::temp_dir().join(format!("vis-oneshot-{}", std::process::id()));
    fs::create_dir_all(&home).unwrap();
    let gateway = fake_gateway(3);
    let output = one_shot(gateway.port, &home).output().unwrap();
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(
        output.status.success(),
        "{stdout}\n{}",
        String::from_utf8_lossy(&output.stderr)
    );
    let value: serde_json::Value = serde_json::from_str(stdout.trim()).unwrap();
    assert_eq!(value["status"], "completed");
    assert_eq!(value["session_id"], FAKE_SID);
    let log = gateway.log.lock().unwrap();
    assert!(
        log.iter()
            .any(|entry| entry.starts_with(&format!("GET /v1/events?sids={FAKE_SID}:7&")))
    );
    assert!(!log.iter().any(|entry| entry.ends_with("/seq")));
    let _ = fs::remove_dir_all(&home);
}

/// Ctrl-C during `-p` cancels the turn of this client.
#[test]
fn one_shot_interrupt_cancels_its_turn() {
    let home = std::env::temp_dir().join(format!("vis-oneshot-int-{}", std::process::id()));
    fs::create_dir_all(&home).unwrap();
    let gateway = fake_gateway(usize::MAX);
    let mut child = one_shot(gateway.port, &home)
        .stdout(Stdio::null())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap();
    let turn = format!("GET /v1/sessions/{FAKE_SID}/turns/{FAKE_TID}");
    for _ in 0..200 {
        if gateway.log.lock().unwrap().contains(&turn) {
            break;
        }
        thread::sleep(Duration::from_millis(25));
    }
    Command::new("kill")
        .args(["-INT", &child.id().to_string()])
        .status()
        .unwrap();
    let status = child.wait().unwrap();
    assert!(!status.success());
    let cancel = format!("POST /v1/sessions/{FAKE_SID}/turns/{FAKE_TID}/cancel");
    assert!(
        gateway.log.lock().unwrap().contains(&cancel),
        "{:?}",
        gateway.log.lock().unwrap()
    );
    let _ = fs::remove_dir_all(&home);
}

/// A gateway that does not answer is an error with the words of Vis, also for
/// `speech models status`, which once printed "unavailable" and exit 0.
#[test]
fn unanswered_gateway_is_an_error() {
    let home = std::env::temp_dir().join(format!("vis-unanswered-{}", std::process::id()));
    fs::create_dir_all(&home).unwrap();
    for args in [
        &["speech", "models", "status"][..],
        &["gateway", "status"][..],
    ] {
        let output = cli(&home)
            .env("VIS_GATEWAY_URL", "http://127.0.0.1:9")
            .args(args)
            .output()
            .unwrap();
        assert_eq!(output.status.code(), Some(2), "{args:?}");
        assert_eq!(
            String::from_utf8_lossy(&output.stderr),
            "vis-agent: no gateway answered at http://127.0.0.1:9. Check that it is running and reachable; a token-gated gateway also needs --gateway-token.\n",
            "{args:?}"
        );
    }
    let _ = fs::remove_dir_all(&home);
}

#[test]
fn invalid_configuration_stops_print_and_desktop_with_status_2_and_doctor_names_it() {
    let root = std::env::temp_dir().join(format!(
        "vis-config-refusal-{}-{}",
        std::process::id(),
        SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .unwrap()
            .as_nanos()
    ));
    let home = TestHome {
        root: root.clone(),
        daemon: None,
    };
    fs::create_dir_all(home.root.join("project/.vis")).unwrap();
    let project = home.root.join("project").canonicalize().unwrap();
    fs::create_dir_all(home.root.join("vis-home")).unwrap();
    fs::write(
        project.join("vis.yml"),
        "jail:\n  filesytem:\n    allow: [npm]\n",
    )
    .unwrap();
    let project_file = project.join("vis.yml");
    let expected = format!(
        "Invalid Vis configuration in {}:\n\n  - jail.filesytem: Unknown field. Did you mean filesystem?\n\n",
        project_file.display()
    );
    for args in [
        &["-p", "hello"][..],
        &["__launch", "desktop", "--", "/usr/bin/true"],
    ] {
        let result = cli(&home.root)
            .current_dir(&project)
            .args(args)
            .output()
            .unwrap();
        assert_eq!(result.status.code(), Some(2), "{args:?}");
        assert_eq!(
            String::from_utf8_lossy(&result.stderr),
            expected,
            "{args:?}"
        );
    }
    assert!(
        !home.root.join("vis-home/gateway.json").exists(),
        "A refused command must not start a gateway."
    );
    let result = cli(&home.root)
        .current_dir(&project)
        .arg("doctor")
        .output()
        .unwrap();
    let stdout = String::from_utf8_lossy(&result.stdout);
    assert!(
        stdout.contains(&format!(
            "config: {}: jail.filesytem: Unknown field. Did you mean filesystem?",
            project_file.display()
        )),
        "{stdout}"
    );
    assert_ne!(result.status.code(), Some(0));
}
