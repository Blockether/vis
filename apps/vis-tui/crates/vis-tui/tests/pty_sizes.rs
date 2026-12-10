#![cfg(unix)]
//! Run terminal replay scenarios at several sizes.
//! Check the expected text and verify that each update changes the screen.

#[path = "../../../../../tools/testenv/workspace.rs"]
mod workspace;

use std::{
    path::PathBuf,
    process::Command,
    sync::atomic::{AtomicUsize, Ordering},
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
fn size_scenarios_show_expected_text_without_extra_frames() {
    let app = workspace::current_workspace().unwrap().join("apps/vis-tui");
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
    // One run for each case, size and theme. The runs do not share state, so they run in
    // parallel. Set `VIS_TUI_SIZES_JOBS` to change the number of parallel runs.
    let jobs: Vec<(&str, &str, &str)> = runs
        .iter()
        .flat_map(|(case, sizes, themes)| {
            sizes.split_whitespace().flat_map(move |size| {
                themes
                    .split_whitespace()
                    .map(move |theme| (*case, size, theme))
            })
        })
        .collect();
    let workers = std::env::var("VIS_TUI_SIZES_JOBS")
        .ok()
        .and_then(|value| value.parse::<usize>().ok())
        .unwrap_or_else(|| {
            std::thread::available_parallelism()
                .map_or(1, |count| count.get())
                .min(6)
        })
        .clamp(1, jobs.len().max(1));
    let next = AtomicUsize::new(0);
    // Each worker returns (job index, report, failure) for the jobs that it ran.
    let mut results: Vec<(usize, String, Option<String>)> = std::thread::scope(|scope| {
        let workers: Vec<_> = (0..workers)
            .map(|_| {
                scope.spawn(|| {
                    let mut done = Vec::new();
                    loop {
                        let index = next.fetch_add(1, Ordering::Relaxed);
                        let Some(&(case, size, theme)) = jobs.get(index) else {
                            return done;
                        };
                        let result = Command::new("bash")
                            .arg(app.join("e2e/check-sizes.sh"))
                            .arg(&out.0)
                            .arg(case)
                            .current_dir(&app)
                            .env("SIZES", size)
                            .env("THEMES", theme)
                            .env("TUIDIFF_BIN", &tuidiff)
                            .env("VIS_TUI_BIN", &tui)
                            .env_remove("TUIDIFF_ROOT")
                            .env_remove("TUIDIFF_RAW_OUTPUT")
                            .output()
                            .expect("run e2e/check-sizes.sh");
                        let report = String::from_utf8_lossy(&result.stdout).into_owned();
                        let failure = (!result.status.success()).then(|| {
                            format!(
                                "{case} {size} {theme}\n{report}{}",
                                String::from_utf8_lossy(&result.stderr)
                            )
                        });
                        done.push((index, report, failure));
                    }
                })
            })
            .collect();
        workers
            .into_iter()
            .flat_map(|worker| worker.join().unwrap())
            .collect()
    });
    results.sort_by_key(|(index, _, _)| *index);
    assert_eq!(results.len(), jobs.len(), "each run reports");
    let mut failed = Vec::new();
    for (_, report, failure) in results {
        eprint!("{report}");
        failed.extend(failure);
    }
    assert!(failed.is_empty(), "{}", failed.join("\n"));
}
