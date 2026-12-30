//! Replay the checked-in corpus without libFuzzer.

use std::io::Read as _;
use std::path::{Path, PathBuf};
use vis_fuzz::{budget, crypto_targets, gateway_targets, targets};

/// The nearest ancestor with a workspace manifest, found from the current directory.
fn workspace_root() -> PathBuf {
    std::env::current_dir()
        .expect("current directory")
        .ancestors()
        .find(|dir| {
            std::fs::read_to_string(dir.join("Cargo.toml"))
                .is_ok_and(|text| text.lines().any(|line| line.trim() == "[workspace]"))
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
        .join("crates/tools/vis-fuzz/tests/fuzz_seeds")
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

/// One test on one thread: the allocation budget counts the whole process.
#[test]
fn replays_the_seed_corpus_under_the_budgets() {
    replay("wire_json", targets::wire_json);
    replay("sse_decoder", targets::sse_decoder);
    replay("zstd_frame", targets::zstd_frame);
    replay("attachment_unpack", targets::attachment_unpack);
    replay("base64_text", targets::base64_text);
    replay("space_id", targets::space_id);
    replay("cap_arguments", gateway_targets::cap_arguments);
    replay("artifact_manifest", gateway_targets::artifact_manifest);
    replay("crypto_jws", crypto_targets::crypto_jws);
    replay("crypto_genesis", crypto_targets::crypto_genesis);
    replay("crypto_delegation", crypto_targets::crypto_delegation);
    replay("crypto_base64url", crypto_targets::crypto_base64url);
    replay("crypto_profile", crypto_targets::crypto_profile);

    let nested = |levels: usize| format!("{}{}", "[".repeat(levels), "]".repeat(levels));
    let last_accepted = nested(budget::MAX_DEPTH - 1);
    let first_rejected = nested(budget::MAX_DEPTH);
    assert!(
        vis_codec::wire::parse_json(&last_accepted).is_some(),
        "the parser refused the last depth inside the budget"
    );
    assert!(
        vis_codec::wire::parse_json(&first_rejected).is_none(),
        "the parser took the first depth past the budget"
    );
    budget::run(last_accepted.as_bytes(), targets::wire_json);
    budget::run(first_rejected.as_bytes(), targets::wire_json);

    let over = vec![0u8; budget::MAX_INPUT_BYTES + 1];
    assert!(
        !budget::admits(&over),
        "an input past the length budget was admitted"
    );
    budget::run(&over, targets::wire_json);
}
