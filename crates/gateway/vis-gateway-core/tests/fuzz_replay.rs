//! Replays the FUZZ-03A seed corpus for the capability argument binder and
//! the artifact snapshots through the same budgets as the `fuzz/` targets.
//! Runs in normal CI without nightly or libFuzzer.

// Only the budget and these targets are shared with the `fuzz/` pilot. The
// codec and crypto targets need crates this crate does not depend on.
#[path = "../../../../fuzz/src/budget.rs"]
mod budget;
#[path = "../../../../fuzz/src/gateway_targets.rs"]
mod gateway_targets;

use std::io::Read as _;
use std::path::{Path, PathBuf};

/// The nearest ancestor with a workspace manifest, found from the current directory.
fn workspace_root() -> PathBuf {
    std::env::current_dir()
        .expect("current directory")
        .ancestors()
        .find(|dir| {
            std::fs::read_to_string(dir.join("Cargo.toml"))
                .is_ok_and(|text| text.lines().any(|line| line.trim() == "[workspace]"))
                && dir.join("fuzz/src/lib.rs").is_file()
        })
        .expect("workspace root")
        .to_path_buf()
}

/// Read at most one byte past the length budget. A larger seed is refused, not loaded.
fn read_seed(path: &Path) -> Vec<u8> {
    let mut data = Vec::new();
    let file = std::fs::File::open(path)
        .unwrap_or_else(|error| panic!("open {}: {error}", path.display()));
    file.take(budget::MAX_INPUT_BYTES as u64 + 1)
        .read_to_end(&mut data)
        .unwrap_or_else(|error| panic!("read {}: {error}", path.display()));
    data
}

/// Run every seed of one target. A seed that breaks a budget fails the test.
#[expect(
    clippy::filetype_is_file,
    reason = "Only regular files are seeds; a symbolic link is not followed"
)]
fn replay(name: &str, target: fn(&[u8])) {
    let dir = workspace_root()
        .join("crates/gateway/vis-gateway-core/tests/fuzz_seeds")
        .join(name);
    let mut seeds: Vec<PathBuf> = std::fs::read_dir(&dir)
        .unwrap_or_else(|error| panic!("read {}: {error}", dir.display()))
        .map(|entry| entry.expect("seed entry").path())
        // A symbolic link is not a seed: the replay reads the corpus only.
        .filter(|path| std::fs::symlink_metadata(path).is_ok_and(|meta| meta.file_type().is_file()))
        .collect();
    seeds.sort();
    assert!(!seeds.is_empty(), "no seeds in {}", dir.display());
    for seed in seeds {
        let data = read_seed(&seed);
        assert!(
            budget::admits(&data),
            "{} is over the length budget",
            seed.display()
        );
        budget::run(&data, target);
    }
}

#[test]
fn cap_arguments() {
    replay("cap_arguments", gateway_targets::cap_arguments);
}

#[test]
fn artifact_manifest() {
    replay("artifact_manifest", gateway_targets::artifact_manifest);
}

/// The limits the targets rely on refuse an input just past them.
#[test]
fn the_limits_reject_over_the_line() {
    let over = vec![0u8; budget::MAX_INPUT_BYTES + 1];
    assert!(
        !budget::admits(&over),
        "an input past the length budget was admitted"
    );
    budget::run(&over, gateway_targets::artifact_manifest);

    let fixture = gateway_targets::Fixture::under_test();
    let d = fixture.descriptor(512);
    assert!(
        d.bind_arguments(b"{}").is_some(),
        "the fixture no longer binds"
    );
    assert!(
        d.bind_arguments(&[b' '; 513]).is_none(),
        "raw input over the limit was bound"
    );
    let tiny = fixture.descriptor(2);
    assert!(
        tiny.bind_arguments(b"{}").is_none(),
        "bound input over the limit was bound"
    );

    let mut rest: &[u8] = &[0, 3, b'a', b'b', b'c'];
    assert_eq!(gateway_targets::take(&mut rest), Some(&b"abc"[..]));
    assert!(rest.is_empty());
    assert!(gateway_targets::take(&mut rest).is_none());
}
