//! Find the checkout running a repository tool or test, not the one that built it.

use std::{
    env, fs, io,
    path::{Path, PathBuf},
};

pub(super) fn current_workspace() -> io::Result<PathBuf> {
    let cwd = env::current_dir()?;
    find_workspace(&cwd)
        .map(Path::to_path_buf)
        .ok_or_else(|| io::Error::other(format!("No Cargo workspace above {}", cwd.display())))
}

pub(super) fn find_workspace(dir: &Path) -> Option<&Path> {
    dir.ancestors().find(|dir| {
        fs::read_to_string(dir.join("Cargo.toml"))
            .is_ok_and(|text| text.lines().any(|line| line.trim() == "[workspace]"))
    })
}
