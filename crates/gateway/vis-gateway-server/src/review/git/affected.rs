//! Read-only projection of Review's audited Git status for language tools.
use super::{Repository, checked, safe_path};
use serde_json::{Value, json};
use std::{collections::BTreeSet, fs, path::Path};
use vis_codec::etag::sha256_hex;

/// Never pass the worker a Git diagnostic, an absolute path or a partial list.
pub(crate) fn language_changes(root: &Path) -> Value {
    snapshot(root).unwrap_or_else(|| json!({"complete":false,"revision":"","paths":[]}))
}

fn snapshot(root: &Path) -> Option<Value> {
    let mut repo = Repository::find(root).ok()??;
    let runtime = tokio::runtime::Builder::new_current_thread()
        .enable_all()
        .build()
        .ok()?;
    repo.prepare(root, &runtime).ok()?;
    let git = repo.git(root, &runtime);
    // Review does not enter nested repositories. Never narrow across that gap.
    if git.top().join(".gitmodules").try_exists().ok()? {
        return None;
    }
    let status = git
        .run(&[
            "--no-optional-locks",
            "status",
            "--porcelain=v2",
            "--branch",
            "--no-renames",
            "--untracked-files=all",
            "--ignore-submodules=all",
            "-z",
            "--",
            ".",
        ])
        .ok()?;
    let bytes = checked(status, "Git status").ok()?;
    let mut paths = BTreeSet::new();
    let mut total = 0_usize;
    for row in std::str::from_utf8(&bytes).ok()?.split('\0') {
        if row.starts_with("# ") || row.is_empty() {
            continue;
        }
        let name = if let Some(name) = row.strip_prefix("? ") {
            name
        } else if row.starts_with("1 ") {
            row.splitn(9, ' ').nth(8)?
        } else {
            // Conflicts and unfamiliar records must not narrow a test run.
            return None;
        };
        if !safe_path(name) {
            return None;
        }
        let full = git.top().join(name);
        let path = full.strip_prefix(root).ok()?.to_str()?;
        let relative = if cfg!(windows) {
            path.replace('\\', "/")
        } else {
            path.to_owned()
        };
        total = total.checked_add(relative.len())?;
        if total > 256 * 1024 || paths.len() >= 4096 {
            return None;
        }
        paths.insert(relative);
    }
    let revision = revision(root, &paths, bytes)?;
    Some(json!({"complete":true,"revision":revision,"paths":paths}))
}

// Status alone does not distinguish two edits of an already dirty file.
fn revision(root: &Path, paths: &BTreeSet<String>, mut bytes: Vec<u8>) -> Option<String> {
    for path in paths {
        let file = root.join(path);
        if file
            .ancestors()
            .skip(1)
            .take_while(|dir| *dir != root)
            .any(|dir| dir.is_symlink())
        {
            return None;
        }
        match fs::symlink_metadata(&file) {
            Ok(meta) if meta.is_file() || meta.is_symlink() => {
                let stamp = meta
                    .modified()
                    .ok()?
                    .duration_since(std::time::UNIX_EPOCH)
                    .ok()?;
                bytes.extend_from_slice(&stamp.as_nanos().to_le_bytes());
                bytes.extend_from_slice(&meta.len().to_le_bytes());
            }
            Err(e) if e.kind() == std::io::ErrorKind::NotFound => bytes.push(0),
            _ => return None,
        }
    }
    Some(sha256_hex(&bytes))
}
