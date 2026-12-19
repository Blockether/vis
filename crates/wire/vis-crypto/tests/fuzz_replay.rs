//! Replays the FUZZ-02 seed corpus for the signed identity and pairing
//! parsers through the same budgets as the `fuzz/` targets. Runs in normal
//! CI without nightly or libFuzzer.

// Only the budget and the crypto targets are shared with the `fuzz/` pilot.
// The codec targets need `vis-codec`, which this crate does not depend on.
#[path = "../../../../fuzz/src/budget.rs"]
mod budget;
#[path = "../../../../fuzz/src/crypto_targets.rs"]
mod crypto_targets;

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
        .join("crates/wire/vis-crypto/tests/fuzz_seeds")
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
fn crypto_jws() {
    replay("crypto_jws", crypto_targets::crypto_jws);
}

#[test]
fn crypto_genesis() {
    replay("crypto_genesis", crypto_targets::crypto_genesis);
}

#[test]
fn crypto_delegation() {
    replay("crypto_delegation", crypto_targets::crypto_delegation);
}

#[test]
fn crypto_base64url() {
    replay("crypto_base64url", crypto_targets::crypto_base64url);
}

#[test]
fn crypto_profile() {
    replay("crypto_profile", crypto_targets::crypto_profile);
}
