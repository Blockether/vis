//! Whether a session root is in a Git work tree. Vis does not watch Git and runs no git status.

use std::path::Path;

/// `git` when the root is in a Git work tree, else `none`. It reads the file
/// system only and starts no process.
pub(crate) fn vcs_kind(root: &str) -> &'static str {
    let is_git = Path::new(root)
        .ancestors()
        .any(|dir| dir.join(".git").exists());
    if is_git { "git" } else { "none" }
}
