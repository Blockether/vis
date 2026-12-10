#[path = "../../../../../tools/testenv/workspace.rs"]
mod workspace;

use std::path::Path;
use std::process::Command;

#[test]
fn terminal_depends_only_on_its_workspace_and_registry_crates() {
    let root = workspace::current_workspace()
        .unwrap()
        .join("apps/vis-tui")
        .canonicalize()
        .unwrap();
    let result = Command::new(env!("CARGO"))
        .current_dir(&root)
        .args(["metadata", "--locked", "--no-deps", "--format-version", "1"])
        .output()
        .unwrap();
    assert!(
        result.status.success(),
        "{}",
        String::from_utf8_lossy(&result.stderr)
    );
    let metadata: serde_json::Value = serde_json::from_slice(&result.stdout).unwrap();
    // The Cargo workspace also holds the gateway crates. Check only the client crates.
    let mut clients = 0;
    for package in metadata["packages"].as_array().unwrap() {
        let manifest = Path::new(package["manifest_path"].as_str().unwrap());
        if !manifest.canonicalize().unwrap().starts_with(&root) {
            continue;
        }
        clients += 1;
        for dep in package["dependencies"].as_array().unwrap() {
            // Client crates can read the shared wire contract as data. They cannot
            // link a sibling project or Git checkout, including the engine.
            if let Some(path) = dep["path"].as_str() {
                assert!(
                    Path::new(path).canonicalize().unwrap().starts_with(&root),
                    "{dep}"
                );
            } else {
                assert!(
                    dep["source"]
                        .as_str()
                        .unwrap_or_default()
                        .starts_with("registry+"),
                    "{dep}"
                );
            }
        }
    }
    assert!(clients >= 9, "{clients} client crates");
}
