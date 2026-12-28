//! Whether a session root is in a Git work tree. Vis does not watch Git and runs no git status.

use std::path::Path;
use vis_contract::context::VersionControlKind;

/// Whether the root is in a Git work tree. It reads the file
/// system only and starts no process.
pub(crate) fn vcs_kind(root: &str) -> VersionControlKind {
    let is_git = Path::new(root)
        .ancestors()
        .any(|dir| dir.join(".git").exists());
    if is_git {
        VersionControlKind::Git
    } else {
        VersionControlKind::None
    }
}
