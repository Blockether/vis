#![cfg(all(
    any(target_os = "macos", target_os = "linux"),
    any(target_arch = "aarch64", target_arch = "x86_64")
))]

use std::{
    env, fs,
    path::PathBuf,
    process::{self, Command},
    time::{SystemTime, UNIX_EPOCH},
};

struct Home(PathBuf);

impl Drop for Home {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

#[test]
fn a_missing_runtime_takes_precedence_over_the_trust_check() {
    let now = SystemTime::now().duration_since(UNIX_EPOCH).unwrap();
    let home = Home(env::temp_dir().join(format!(
        "vis-extension-cli-{}-{}",
        process::id(),
        now.as_nanos()
    )));
    fs::create_dir(&home.0).unwrap();
    // Keep runtimes staged beside the build out of this missing-runtime test.
    let vis = home.0.join("vis");
    fs::copy(env!("CARGO_BIN_EXE_vis"), &vis).unwrap();
    for args in [
        ["install", "./not-present"].as_slice(),
        &["sync"],
        &["update", "invalid"],
    ] {
        let output = Command::new(&vis)
            .env_clear()
            .env("HOME", &home.0)
            .env("VIS_HOME", home.0.join(".vis"))
            .current_dir(&home.0)
            .args(["extension"])
            .args(args)
            .output()
            .unwrap();
        assert_eq!(output.status.code(), Some(2), "{args:?}");
        assert!(output.stdout.is_empty(), "{args:?}");
        assert_eq!(
            output.stderr, b"vis-agent: Runtime \"python\" is not available for extensions.\n",
            "{args:?}"
        );
    }
}
