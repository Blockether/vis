#![cfg(unix)]
//! Run the queue scenarios in a pseudo terminal against their replay worlds.
//! `e2e/check-queue.sh` does the work. Each scenario waits for the text that it expects.

#[path = "../../../../../tools/testenv/workspace.rs"]
mod workspace;

use std::{
    path::{Path, PathBuf},
    process::Command,
    time::{SystemTime, UNIX_EPOCH},
};

struct Scratch(PathBuf);

impl Drop for Scratch {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.0);
    }
}

#[test]
fn queue_scenarios_reach_each_expected_screen() {
    let app = workspace::current_workspace().unwrap().join("apps/vis-tui");
    let tui = PathBuf::from(env!("CARGO_BIN_EXE_vis-tui"));
    let tuidiff = tui.with_file_name("tuidiff");
    // The worlds record roots in /private/tmp. On Linux, CI makes that folder.
    let missing = if tuidiff.is_file() {
        (!Path::new("/private/tmp").is_dir()).then_some("make /private/tmp")
    } else {
        // `cargo test --workspace` builds tuidiff for its own tests.
        Some("build tuidiff")
    };
    if let Some(step) = missing {
        assert!(std::env::var_os("CI").is_none(), "{step} first");
        eprintln!("skip: {step} to run the queue scenarios");
        return;
    }
    let nonce = SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .unwrap()
        .as_nanos();
    let out =
        Scratch(std::env::temp_dir().join(format!("vis-tui-queue-{}-{nonce}", std::process::id())));
    let result = Command::new("bash")
        .arg(app.join("e2e/check-queue.sh"))
        .arg(&out.0)
        .arg("dark")
        .current_dir(&app)
        .env("TUIDIFF_BIN", &tuidiff)
        .env("VIS_TUI_BIN", &tui)
        .env_remove("TUIDIFF_ROOT")
        .env_remove("TUIDIFF_RAW_OUTPUT")
        .output()
        .expect("run e2e/check-queue.sh");
    assert!(
        result.status.success(),
        "{}{}",
        String::from_utf8_lossy(&result.stdout),
        String::from_utf8_lossy(&result.stderr)
    );
}
