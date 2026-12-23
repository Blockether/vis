use super::{TestHome, send_json};
use serde_json::{Value, json};
use std::{
    fs,
    path::Path,
    process::{Command, Stdio},
    time::{Duration, Instant},
};

const SHARED: &str = "# Shared by both versions. Keep this comment and the alias.
toggles: {provider_fallback: true}
providers:
  - id: owned-test
    base_url: http://127.0.0.1:1/v1
    api_style: openai
    models:
      - name: test-model
        tool_call: false
";

pub(super) fn invalid(project: &Path, cli: impl Fn() -> Command) {
    let path = project.join("vis.yml");
    for (yaml, reason) in [
        ("future_option: true\n", "Unknown field"),
        ("toggles: [\n", "not valid YAML"),
    ] {
        fs::write(&path, yaml).unwrap();
        let output = cli().current_dir(project).arg("doctor").output().unwrap();
        assert_eq!(output.status.code(), Some(2));
        let message = String::from_utf8_lossy(&output.stdout);
        assert!(
            message.contains("vis.yml") && message.contains(reason),
            "{message}"
        );
        assert_eq!(fs::read(&path).unwrap(), yaml.as_bytes());
    }
}

pub(super) fn install(project: &Path) {
    fs::write(project.join("vis.yml"), SHARED).unwrap();
}

pub(super) fn alias(project: &Path, mut cli: Command) {
    let output = cli.current_dir(project).arg("doctor").output().unwrap();
    let message = String::from_utf8_lossy(&output.stdout);
    assert!(
        message.contains("tool_call: Older key") && message.contains("is_tools_supported"),
        "{message}"
    );
    unchanged(project);
}

pub(super) fn unchanged(project: &Path) {
    assert_eq!(
        fs::read(project.join("vis.yml")).unwrap(),
        SHARED.as_bytes()
    );
}

// Added after v1.9.0. A missing preference must not act like an explicit off.
pub(super) fn awake(port: u16, saved: bool) {
    let page = send_json(port, "GET", "/v1/settings?ids=keep_awake", Value::Null, 200);
    let setting = &page["items"]["keep_awake"]["setting"];
    assert_eq!(
        setting["value"],
        if saved { "off" } else { "agent" },
        "{page}"
    );
    assert_eq!(setting["is_override"], saved, "{setting}");
}

pub(super) fn save_awake(port: u16) {
    awake(port, false);
    send_json(
        port,
        "POST",
        "/v1/settings",
        json!({"scope":"global","id":"keep_awake","action":"value","value":"off"}),
        200,
    );
    awake(port, true);
}

pub(super) fn check(port: u16, scope: &str, id: &str, overridden: bool) {
    let page = send_json(
        port,
        "GET",
        &format!("/v1/settings?ids=provider_fallback&scope={scope}&target_id={id}"),
        Value::Null,
        200,
    );
    let setting = &page["items"]["provider_fallback"]["setting"];
    assert_eq!(setting["enabled"], !overridden, "{setting}");
    assert_eq!(setting["inherited_value"], true, "{setting}");
    assert_eq!(
        setting.get("own_value"),
        Some(&json!(overridden.then_some(false))),
        "{setting}"
    );
}

pub(super) fn set_override(port: u16, scope: &str, id: &str) {
    check(port, scope, id, false);
    send_json(
        port,
        "POST",
        "/v1/settings",
        json!({"scope":scope,"target_id":id,"id":"provider_fallback","action":"value","value":false}),
        200,
    );
    check(port, scope, id, true);
}

// v1.9.0 can read the shared YAML but cannot open the upgraded database.
// A listening banner alone does not mean the store opened successfully.
pub(super) fn refuses_newer_store(test: &mut TestHome, project: &Path, mut cli: Command) {
    let errors = test.root.join("rollback.stderr");
    test.daemon = Some(
        cli.current_dir(project)
            .env("VIS_GATEWAY_RESOURCES", &test.root)
            .args(["gateway", "start", "--host", "127.0.0.1", "--port", "0"])
            .stdout(Stdio::null())
            .stderr(fs::File::create(&errors).unwrap())
            .spawn()
            .unwrap(),
    );
    let deadline = Instant::now() + Duration::from_secs(8);
    let child = test.daemon.as_mut().unwrap();
    loop {
        if let Some(status) = child.try_wait().unwrap() {
            assert_eq!(status.code(), Some(1));
            break;
        }
        assert!(
            Instant::now() < deadline,
            "older gateway did not refuse the new store"
        );
        std::thread::sleep(Duration::from_millis(20));
    }
    test.daemon = None;
    let message = fs::read_to_string(errors).unwrap();
    assert!(
        message.contains("This Vis database is from a newer version. Use a newer Vis."),
        "{message}"
    );
    unchanged(project);
}
