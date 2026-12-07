//! Read-only facts from Git's stable porcelain format.

use serde_json::{Value, json};
use std::{path::Path, time::Duration};

async fn git(root: &str, args: &[&str]) -> Option<String> {
    let output = tokio::time::timeout(
        Duration::from_secs(3),
        tokio::process::Command::new("git")
            .env_remove("GIT_DIR")
            .env_remove("GIT_WORK_TREE")
            .env_remove("GIT_INDEX_FILE")
            .env("GIT_OPTIONAL_LOCKS", "0")
            .kill_on_drop(true)
            .arg("-C")
            .arg(root)
            .args(["-c", "core.fsmonitor=false"])
            .args(args)
            .output(),
    )
    .await
    .ok()?
    .ok()?;
    output
        .status
        .success()
        .then(|| String::from_utf8_lossy(&output.stdout).into_owned())
}

async fn work_tree(root: &str) -> Option<String> {
    git(root, &["rev-parse", "--show-toplevel"]).await
}

pub(crate) async fn vcs_kind(root: &str) -> &'static str {
    if Path::new(root)
        .ancestors()
        .any(|dir| dir.join(".git").exists())
        && work_tree(root).await.is_some()
    {
        "git"
    } else {
        "none"
    }
}

pub(crate) async fn read(root: &str) -> Value {
    let Some(top) = work_tree(root).await else {
        return json!({"is_workspace":false});
    };
    let top = top.trim_end_matches(['\r', '\n']);
    let Some(repo) = Path::new(top).file_name().and_then(|name| name.to_str()) else {
        return json!({"is_workspace":false});
    };
    let Some(status) = git(top, &["status", "--porcelain=v2", "--branch", "-z"]).await else {
        return json!({"is_workspace":false});
    };
    facts(repo, &status)
}

fn facts(repo: &str, status: &str) -> Value {
    let (mut branch, mut oid) = ("unknown", "unknown");
    let (mut upstream, mut ahead, mut behind) = (false, 0, 0);
    let (mut modified, mut created, mut deleted) = (0, 0, 0);
    let mut records = status.split('\0');
    while let Some(record) = records.next() {
        if let Some(head) = record.strip_prefix("# branch.head ") {
            branch = head;
        } else if let Some(head) = record.strip_prefix("# branch.oid ") {
            oid = head;
        } else if record.starts_with("# branch.upstream ") {
            upstream = true;
        } else if let Some(counts) = record.strip_prefix("# branch.ab ") {
            let mut fields = counts.split_ascii_whitespace();
            if let Some(value) = fields
                .next()
                .and_then(|s| s.strip_prefix('+'))
                .and_then(|s| s.parse().ok())
            {
                ahead = value;
            }
            if let Some(value) = fields
                .next()
                .and_then(|s| s.strip_prefix('-'))
                .and_then(|s| s.parse().ok())
            {
                behind = value;
            }
        } else {
            match record.as_bytes() {
                [b'?', b' ', ..] => created += 1,
                [kind @ (b'1' | b'2'), b' ', x, y, ..] => {
                    match x {
                        b'A' => created += 1,
                        b'D' => deleted += 1,
                        b'.' => (),
                        _ => modified += 1,
                    }
                    match y {
                        b'D' => deleted += 1,
                        b'.' => (),
                        _ => modified += 1,
                    }
                    if *kind == b'2' {
                        records.next(); // The original path follows a rename record.
                    }
                }
                _ => (),
            }
        }
    }
    let label = if branch == "(detached)" {
        format!("detached:{}", oid.get(..8).unwrap_or(oid))
    } else {
        branch.to_owned()
    };
    json!({"is_workspace":true,"repo":repo,"branch":label,
        "modified":modified,"created":created,"deleted":deleted,
        "is_upstream":upstream,"ahead":ahead,"behind":behind})
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn counts_staged_and_worktree_changes_without_parsing_paths() {
        let text = concat!(
            "# branch.oid fedcba9876543210\0# branch.head (detached)\0",
            "# branch.upstream origin/main\0# branch.ab +4 -3\0",
            "2 RM rename info\0? source\0",
            "1 AD staged and missing\0? untracked\0"
        );
        assert_eq!(
            facts("workspace", text),
            json!({"is_workspace":true,"repo":"workspace",
            "branch":"detached:fedcba98","modified":2,"created":2,"deleted":1,
            "is_upstream":true,"ahead":4,"behind":3})
        );
    }
}
