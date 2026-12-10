use std::{env, fs, process::Command};

#[test]
fn reads_contract_from_the_running_checkout() {
    const PROBE: &str = "VIS_TESTKIT_WORKSPACE_PROBE";
    if env::var_os(PROBE).is_some() {
        assert_eq!(vis_testkit::load_fixture("workspace-probe"), true);
        return;
    }

    let checkout = tempfile::tempdir().unwrap();
    let root = checkout.path();
    fs::write(root.join("Cargo.toml"), "[workspace]\n").unwrap();
    let nested = root.join("crates/example");
    fs::create_dir_all(&nested).unwrap();
    fs::write(nested.join("Cargo.toml"), "[package]\n").unwrap();
    let fixtures = root.join("contract/fixtures");
    fs::create_dir_all(&fixtures).unwrap();
    fs::write(fixtures.join("workspace-probe.json"), "true").unwrap();

    let output = Command::new(env::current_exe().unwrap())
        .args(["--exact", "reads_contract_from_the_running_checkout"])
        .env(PROBE, "1")
        .current_dir(nested)
        .output()
        .unwrap();
    assert!(
        output.status.success(),
        "{}{}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
}
