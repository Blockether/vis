//! Common paths and arguments for standalone development binaries.
#![cfg_attr(
    not(test),
    deny(
        clippy::unwrap_used,
        clippy::expect_used,
        clippy::panic,
        clippy::unreachable,
        clippy::string_slice
    )
)]

pub mod lint_ratchet;
pub mod openapi;
#[path = "../../../wire/vis-contract/src/routes/words.rs"]
pub mod route_words;

use std::io;
use std::path::{Path, PathBuf};

#[path = "../../../../tools/testenv/workspace.rs"]
mod workspace;

/// Run a command from any directory in the checkout.
pub fn run(command: fn(&Path, &[&str]) -> io::Result<()>) -> io::Result<()> {
    let root = workspace::current_workspace()?;
    let args: Vec<String> = std::env::args().skip(1).collect();
    let args: Vec<&str> = args.iter().map(String::as_str).collect();
    command(&root, &args)
}

/// The variable that moves the output of Cargo.
const TARGET_DIR: &str = "CARGO_TARGET_DIR";

/// Cargo output: [`TARGET_DIR`] when set, else `target` in the checkout.
pub fn build_dir(root: &Path) -> PathBuf {
    root.join(std::env::var_os(TARGET_DIR).unwrap_or_else(|| "target".into()))
}

#[cfg(test)]
#[test]
fn workspace_root_is_found_from_a_nested_directory() {
    let root = workspace::current_workspace().unwrap();
    let nested = root.join("crates/tools/vis-dev/src");
    assert_eq!(workspace::find_workspace(&nested), Some(root.as_path()));
}
