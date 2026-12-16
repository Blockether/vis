use std::{collections::BTreeSet, path::Path};

use serde_json::Value;
use vis_codec::etag::sha256_hex;

use super::{
    Git, checked,
    process::{remote_name, remote_url},
    safe_path,
};

#[derive(Default)]
pub(super) struct Status {
    pub(super) branch: Option<String>,
    pub(super) ahead: u64,
    pub(super) behind: u64,
    pub(super) fingerprint: String,
    oid: Option<String>,
    changed: BTreeSet<String>,
    untracked: BTreeSet<String>,
    dirty: bool,
    conflicted: bool,
}

pub(super) fn status(git: Git<'_>) -> Result<Status, String> {
    let output = git.run(&[
        "--no-optional-locks",
        "status",
        "--porcelain=v2",
        "--branch",
        "--no-renames",
        "--untracked-files=all",
        "--ignore-submodules=all",
        "-z",
    ])?;
    let bytes = checked(output, "Could not read Git status")?;
    let mut state = Status {
        fingerprint: sha256_hex(&bytes),
        ..Status::default()
    };
    for row in bytes.split(|byte| *byte == 0).filter(|row| !row.is_empty()) {
        state.dirty |= !row.starts_with(b"# ");
        let Ok(line) = std::str::from_utf8(row) else {
            continue;
        };
        if let Some(head) = line.strip_prefix("# branch.head ") {
            if head != "(detached)" {
                state.branch = Some(head.to_owned());
            }
        } else if let Some(oid) = line.strip_prefix("# branch.oid ") {
            if matches!(oid.len(), 40 | 64) && oid.bytes().all(|c| c.is_ascii_hexdigit()) {
                state.oid = Some(oid.to_owned());
            }
        } else if let Some(counts) = line.strip_prefix("# branch.ab ") {
            if let Some((ahead, behind)) = counts.split_once(' ') {
                state.ahead = count(ahead, '+');
                state.behind = count(behind, '-');
            }
        } else if let Some(path) = line.strip_prefix("? ") {
            state.untracked.insert(path.to_owned());
            state.changed.insert(path.to_owned());
        } else if line.starts_with("u ") {
            state.conflicted = true;
        } else if line.starts_with("1 ")
            && let Some(path) = line.splitn(9, ' ').nth(8)
        {
            state.changed.insert(path.to_owned());
        }
    }
    Ok(state)
}

fn count(text: &str, sign: char) -> u64 {
    text.strip_prefix(sign)
        .and_then(|n| n.parse().ok())
        .unwrap_or_default()
}

pub(super) fn apply(
    git: Git<'_>,
    request: &Value,
    view: &mut Value,
    status: &Status,
) -> Result<(), String> {
    ensure_ready(git, status)?;
    let action = request["action"].as_str().unwrap_or_default();
    if action != "commit" && !prefix(git)?.is_empty() {
        return Err("Network Git actions require the session to be at the Git root".into());
    }
    let message = match action {
        "commit" => {
            commit(git, request, view, status)?;
            "Commit created".into()
        }
        "commit_push" => {
            let target = upstream(git, status)?;
            commit(git, request, view, status)?;
            match committed_push(git, &target, status) {
                Ok(message) => format!("Commit created. {message}"),
                Err(error) => format!("Commit created. {error}"),
            }
        }
        "push" => push(git, &upstream(git, status)?, status, false)?,
        "push_branch" => {
            let branch = request["branch"].as_str().unwrap_or_default().trim();
            let target = target(git, "origin", &format!("refs/heads/{branch}"))?;
            push(git, &target, status, true)?
        }
        "pull" => {
            if status.dirty {
                return Err("Pull requires a clean work tree at the Git root".into());
            }
            let target = upstream(git, status)?;
            validate_urls(git, &target, false)?;
            ensure_unchanged(git, status)?;
            checked(
                git.run(&[
                    "pull",
                    "--rebase",
                    "--no-autostash",
                    "--no-tags",
                    "--no-recurse-submodules",
                    "--",
                    &target.remote,
                    &target.reference,
                ])?,
                "Pull failed",
            )?;
            "Pull complete".into()
        }
        _ => return Err("Unsupported Git action".into()),
    };
    view["message"] = Value::String(message);
    Ok(())
}

fn prefix(git: Git<'_>) -> Result<String, String> {
    git.read(&["rev-parse", "--show-prefix"])
        .ok_or_else(|| "Could not locate Git root".into())
}

fn ensure_ready(git: Git<'_>, status: &Status) -> Result<(), String> {
    let directory = git.directory();
    let markers = [
        "rebase-merge",
        "rebase-apply",
        "MERGE_HEAD",
        "CHERRY_PICK_HEAD",
        "REVERT_HEAD",
        "sequencer",
        "BISECT_LOG",
    ];
    if status.conflicted
        || markers
            .iter()
            .any(|marker| directory.join(marker).symlink_metadata().is_ok())
    {
        return Err("Finish the current Git operation first".into());
    }
    if status.branch.is_none() {
        return Err("Check out a branch before running a Git action".into());
    }
    Ok(())
}

fn commit(git: Git<'_>, request: &Value, view: &Value, status: &Status) -> Result<(), String> {
    if request["scope"]
        .as_str()
        .is_some_and(|scope| scope != "session")
    {
        return Err("Switch to This session before committing".into());
    }
    let message = request["message"].as_str().unwrap_or_default().trim();
    if message.is_empty() || message.contains('\0') || message.len() > 4096 {
        return Err("Enter a commit message of at most 4096 bytes".into());
    }
    let prefix = prefix(git)?;
    let mut selected = BTreeSet::new();
    let mut untracked = Vec::new();
    if let Some(files) = view["files"].as_array() {
        for path in files.iter().filter_map(|file| file["path"].as_str()) {
            if !safe_path(path) || !is_file_path(git.0, path) {
                continue;
            }
            let relative = format!("{prefix}{path}");
            if status.changed.contains(&relative)
                && selected.insert(path)
                && status.untracked.contains(&relative)
            {
                untracked.push(path);
            }
        }
    }
    if selected.is_empty() {
        return Err("No files of this session to commit".into());
    }
    ensure_unchanged(git, status)?;
    if !untracked.is_empty() {
        checked(
            git.with_paths(&["add", "--intent-to-add"], &untracked)?,
            "Could not stage new files",
        )?;
    }
    let paths = selected.into_iter().collect::<Vec<_>>();
    checked(
        git.with_paths(
            &["commit", "--only", "--no-gpg-sign", "-m", message],
            &paths,
        )?,
        "Commit failed",
    )?;
    Ok(())
}

// A literal directory pathspec still matches its descendants. Do not select one.
pub(super) fn is_file_path(root: &Path, path: &str) -> bool {
    let mut current = root.to_path_buf();
    let mut parts = path.split('/').peekable();
    while let Some(part) = parts.next() {
        current.push(part);
        match current.symlink_metadata() {
            Ok(metadata) if parts.peek().is_none() => {
                return metadata.is_file() || metadata.is_symlink();
            }
            Ok(metadata) if metadata.is_dir() => {}
            Ok(_) => return false,
            Err(error) => return error.kind() == std::io::ErrorKind::NotFound,
        }
    }
    false
}

struct Target {
    remote: String,
    reference: String,
}

fn target(git: Git<'_>, remote: &str, reference: &str) -> Result<Target, String> {
    if !reference
        .strip_prefix("refs/heads/")
        .is_some_and(|name| !name.starts_with('-'))
        || !git.run(&["check-ref-format", reference])?.status.success()
    {
        return Err("Enter a valid branch name".into());
    }
    if !remote_name(remote)
        || !git
            .run(&["remote", "get-url", "--", remote])?
            .status
            .success()
    {
        return Err("No configured Git remote".into());
    }
    Ok(Target {
        remote: remote.into(),
        reference: reference.into(),
    })
}

fn upstream(git: Git<'_>, status: &Status) -> Result<Target, String> {
    let branch = status.branch.as_deref().ok_or("Check out a branch first")?;
    let get = |key| git.read(&["config", "--get", &format!("branch.{branch}.{key}")]);
    let missing = "No remote upstream. Use Push to branch.";
    let remote = get("remote").ok_or(missing)?;
    let reference = get("merge").ok_or(missing)?;
    if remote == "." {
        return Err(missing.into());
    }
    target(git, &remote, &reference)
}

fn ensure_unchanged(git: Git<'_>, expected: &Status) -> Result<(), String> {
    if status(git)?.fingerprint != expected.fingerprint {
        return Err("Review changed. Refresh before running a Git action.".into());
    }
    Ok(())
}

fn validate_urls(git: Git<'_>, target: &Target, push: bool) -> Result<(), String> {
    let mut args = vec!["remote", "get-url", "--all"];
    if push {
        args.push("--push");
    }
    args.extend(["--", &target.remote]);
    if !git
        .read(&args)
        .is_some_and(|urls| urls.lines().all(remote_url) && !urls.is_empty())
    {
        return Err("Review requires an HTTPS or SSH Git remote".into());
    }
    Ok(())
}

fn committed_push(git: Git<'_>, target: &Target, before: &Status) -> Result<String, String> {
    let after = status(git)?;
    let first_parent = git.read(&["rev-parse", "--verify", "HEAD^1"]);
    if after.branch != before.branch || first_parent != before.oid {
        return Err("Git branch changed before push. Refresh Review.".into());
    }
    push(git, target, &after, false)
}

fn push(
    git: Git<'_>,
    target: &Target,
    expected: &Status,
    set_upstream: bool,
) -> Result<String, String> {
    validate_urls(git, target, true)?;
    let oid = expected.oid.as_deref().ok_or("No local commit to push")?;
    let branch = expected
        .branch
        .as_deref()
        .ok_or("Check out a branch before pushing")?;
    // Use the reviewed object instead of a moving HEAD when transferring commits.
    let reference = format!("{oid}:{}", target.reference);
    ensure_unchanged(git, expected)?;
    checked(
        git.run(&[
            "push",
            "--no-follow-tags",
            "--no-verify",
            "--recurse-submodules=no",
            "--",
            &target.remote,
            &reference,
        ])?,
        "Push failed",
    )?;
    let name = target.reference.trim_start_matches("refs/heads/");
    let message = format!("Pushed to {}/{name}", target.remote);
    if set_upstream {
        let upstream = format!("refs/remotes/{}/{name}", target.remote);
        if let Err(error) = git
            .run(&["branch", "--set-upstream-to", &upstream, "--", branch])
            .and_then(|output| checked(output, "Could not set upstream"))
        {
            return Ok(format!("{message}. {error}"));
        }
    }
    Ok(message)
}
