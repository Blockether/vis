use serde_json::Value;
use std::fs;
#[cfg(unix)]
use std::io::{BufRead, BufReader};
#[cfg(unix)]
use std::os::unix::fs::DirBuilderExt;
use std::path::{Path, PathBuf};
#[cfg(unix)]
use std::process::{Child, Command, Stdio};
#[cfg(unix)]
use std::sync::mpsc;
#[cfg(unix)]
use std::time::Duration;

fn root() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("../../..")
}

#[cfg(unix)]
struct Shadow(PathBuf);

#[cfg(unix)]
impl Shadow {
    fn new(index: usize) -> Self {
        let home =
            Path::new("/tmp").join(format!("vis-golden-test-{}-{index}", std::process::id()));
        fs::DirBuilder::new().mode(0o700).create(&home).unwrap();
        let shadow = Self(fs::canonicalize(home).unwrap());
        fs::create_dir(shadow.0.join("workspace")).unwrap();
        shadow
    }
}

#[cfg(unix)]
impl Drop for Shadow {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

#[cfg(unix)]
struct Gateway(Child);

#[cfg(unix)]
impl Drop for Gateway {
    fn drop(&mut self) {
        let _ = self.0.kill();
        self.0.wait().expect("reap shadow vis-micro");
    }
}

#[cfg(unix)]
fn start_provider(root: &Path, shadow: &Shadow) -> Gateway {
    let mut provider = Gateway(
        Command::new("python3")
            .env_clear()
            .env(
                "PATH",
                std::env::var_os("PATH").unwrap_or_else(|| "/usr/bin:/bin".into()),
            )
            .env(
                "HOME",
                std::env::var_os("HOME").unwrap_or_else(|| "/".into()),
            )
            .arg(root.join("tools/golden/provider.py"))
            .arg(&shadow.0)
            .stdin(Stdio::null())
            .stdout(Stdio::piped())
            .spawn()
            .expect("start fixture provider"),
    );
    let stdout = provider.0.stdout.take().unwrap();
    let (send, receive) = mpsc::channel();
    let reader = std::thread::spawn(move || {
        let _ = send.send(BufReader::new(stdout).lines().next());
    });
    let ready = receive.recv_timeout(Duration::from_secs(10));
    if ready.is_err() {
        drop(provider);
        reader.join().unwrap();
        panic!("the fixture provider did not report its port");
    }
    reader.join().unwrap();
    let address = ready
        .unwrap()
        .expect("fixture provider stopped before it was ready")
        .unwrap();
    assert!(
        address
            .strip_prefix("http://127.0.0.1:")
            .and_then(|s| s.strip_suffix("/v1"))
            .and_then(|s| s.parse::<u16>().ok())
            .is_some_and(|p| p > 0)
    );
    provider
}

#[cfg(unix)]
#[test]
fn scripted_provider_writes_the_shadow_config() {
    let shadow = Shadow::new(0);
    let provider = start_provider(&root(), &shadow);
    let config = fs::read_to_string(shadow.0.join("config.yml")).unwrap();
    assert!(config.contains("base_url: http://127.0.0.1:"));
    assert_eq!(
        fs::read_to_string(shadow.0.join("workspace/golden.txt")).unwrap(),
        "Golden file.\n"
    );
    drop(provider);
}

fn json(path: &Path) -> Value {
    serde_json::from_slice(&fs::read(path).unwrap()).unwrap()
}

#[test]
fn captured_answers_cover_contract_cases() {
    let root = root();
    let fixtures = root.join("tests/golden");
    if !fixtures.exists() {
        return;
    }
    let schema = json(&root.join("contract/schema/gateway.json"));
    let answers = json(&root.join("contract/fixtures/gateway-answers.json"));
    let health = json(&fixtures.join("health.json"));
    let auth = json(&fixtures.join("auth.json"));
    let clients = json(&fixtures.join("clients.json"));
    let statuses = |capture: &Value| {
        capture["exchanges"]
            .as_array()
            .unwrap()
            .iter()
            .map(|v| v["response"]["status"].as_u64().unwrap())
            .collect::<Vec<_>>()
    };
    assert_eq!(statuses(&health), [200, 200, 200, 200, 200, 200, 304]);
    assert_eq!(
        statuses(&auth),
        [401, 401, 200, 200, 204, 404, 405, 301, 426]
    );
    assert_eq!(statuses(&clients), [200, 200, 403, 200, 200, 200]);
    assert_eq!(
        health["exchanges"][0]["response"]["body"]["json"]["secret_match"],
        false
    );
    assert_eq!(
        health["exchanges"][1]["response"]["body"]["json"]["secret_match"],
        true
    );
    let response = |i: usize| &health["exchanges"][i]["response"];
    assert_eq!(response(5)["body"]["json"]["openapi"], "3.1.1");
    assert!(response(5)["body"]["json"]["paths"]["/openapi.json"].is_object());
    assert_eq!(
        response(5)["headers"]["etag"],
        response(6)["headers"]["etag"]
    );
    for (i, def) in [(0, "health"), (4, "capabilities")] {
        let required = schema["$defs"][def]["required"]
            .as_array()
            .expect("schema required keys");
        for name in required {
            let key = name.as_str().unwrap();
            assert!(
                response(i)["body"]["json"].get(key).is_some(),
                "{def}: {key}"
            );
        }
    }
    let actual = &response(4)["body"]["json"]["protocol"];
    let expected = &answers["answers"]["GET /v1/capabilities"]["protocol"];
    for key in ["protocol", "min_client", "min_gateway"] {
        assert!(expected[key].is_u64());
        assert_eq!(actual[key], expected[key]);
    }
    assert_eq!(
        auth["exchanges"][8]["response"]["body"]["json"]["error"]["type"],
        "incompatible_protocol"
    );
    let lease = &clients["exchanges"][0]["response"]["body"]["json"]["client_id"];
    assert_eq!(
        &clients["exchanges"][1]["sent"]["headers"]["x-vis-client-id"],
        lease
    );
    assert_eq!(
        clients["exchanges"][3]["response"]["headers"]["x-vis-client-lease-unknown"][0],
        "gone"
    );
}
