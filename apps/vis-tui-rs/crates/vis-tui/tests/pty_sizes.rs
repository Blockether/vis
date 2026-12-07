#![cfg(unix)]
//! Run the Rust client in a pseudo terminal at several sizes against recorded gateway
//! worlds. Compare each screen with the grid that the old Lanterna client wrote
//! (`golden/e2e/sizes`), and check that each frame is one synchronized update that
//! changes the screen. `e2e/check-sizes.sh` does the work; see `docs/TUIDIFF.md`.

use std::{
    path::{Path, PathBuf},
    process::Command,
    time::{SystemTime, UNIX_EPOCH},
};

/// Case, sizes and themes. Set `VIS_TUI_SIZES_FULL=1` for every recorded combination.
const RUNS: &[(&str, &str, &str)] = &[
    ("session", "80x24 100x30 120x40 160x50 220x60", "dark"),
    ("session", "120x40", "light"),
    ("resize", "120x40", "dark light"),
    ("resize", "80x24", "dark"),
    ("empty", "80x24 220x60", "dark"),
    ("ask", "80x24 120x40", "dark"),
    ("activity", "80x24 120x40", "dark"),
    ("model", "80x24", "light"),
    ("slash", "100x30", "dark"),
    ("form", "80x24 160x50", "dark"),
];

const ALL: &str = "80x24 100x30 120x40 160x50 220x60";

struct Scratch(PathBuf);

impl Drop for Scratch {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.0);
    }
}

#[test]
fn screens_match_the_reference_grids_at_each_size_without_extra_frames() {
    let app = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let tui = PathBuf::from(env!("CARGO_BIN_EXE_vis-tui"));
    let tuidiff = tui.with_file_name("tuidiff");
    if !tuidiff.is_file() {
        // `cargo test --workspace` builds tuidiff for its own tests.
        assert!(
            std::env::var_os("CI").is_none(),
            "build tuidiff first: {}",
            tuidiff.display()
        );
        eprintln!("skip: build tuidiff to run the size matrix");
        return;
    }
    let nonce = SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .unwrap()
        .as_nanos();
    let out =
        Scratch(std::env::temp_dir().join(format!("vis-tui-sizes-{}-{nonce}", std::process::id())));
    let full = std::env::var_os("VIS_TUI_SIZES_FULL").is_some();
    let runs: Vec<(&str, &str, &str)> = if full {
        let cases = [
            "session", "resize", "empty", "ask", "activity", "model", "slash", "form",
        ];
        cases
            .iter()
            .map(|case| (*case, ALL, "dark light"))
            .collect()
    } else {
        RUNS.to_vec()
    };
    let mut failed = Vec::new();
    for (case, sizes, themes) in runs {
        let result = Command::new("bash")
            .arg(app.join("e2e/check-sizes.sh"))
            .arg(&out.0)
            .arg(case)
            .current_dir(&app)
            .env("CLIENTS", "candidate")
            .env("GOLDEN", app.join("golden/e2e/sizes"))
            .env("SIZES", sizes)
            .env("THEMES", themes)
            .env("TUIDIFF_BIN", &tuidiff)
            .env("VIS_TUI_RS_BIN", &tui)
            .env_remove("TUIDIFF_WORKSPACE")
            .env_remove("TUIDIFF_RAW_OUTPUT")
            .output()
            .expect("run e2e/check-sizes.sh");
        let report = String::from_utf8_lossy(&result.stdout);
        eprint!("{report}");
        if !result.status.success() {
            failed.push(format!(
                "{case} {sizes} {themes}\n{report}{}",
                String::from_utf8_lossy(&result.stderr)
            ));
        }
    }
    assert!(failed.is_empty(), "{}", failed.join("\n"));
}
