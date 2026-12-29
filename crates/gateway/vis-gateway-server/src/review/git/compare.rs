use std::{
    io::Read,
    path::{Component, Path},
};

use super::{Repository, checked, process::Git};
use vis_codec::etag::Sha256Hex;
use vis_contract::sessions::{ReviewFile, ReviewGit, ReviewScope, ReviewSnapshot};

#[cfg(all(
    any(target_os = "macos", target_os = "linux", windows),
    any(target_arch = "aarch64", target_arch = "x86_64")
))]
use vis_tools::native::open_regular;

// Targets without native file tools can list new paths but cannot follow them safely.
#[cfg(not(all(
    any(target_os = "macos", target_os = "linux", windows),
    any(target_arch = "aarch64", target_arch = "x86_64")
)))]
fn open_regular(_: &Path) -> std::io::Result<std::fs::File> {
    Err(std::io::ErrorKind::Unsupported.into())
}

const MAX_FILES: usize = 1000;
const MAX_BYTES: usize = 8 * 1024 * 1024;
pub(in crate::review) const TOO_LARGE: &str =
    "Review exceeds 1,000 files or 8 MiB. Turn off full files or narrow the scope.";
pub(in crate::review) const CONFLICT: &str = "Resolve Git conflicts before reviewing changes.";
const INVALID: &str = "Unexpected Git comparison output.";

pub(in crate::review) fn snapshot(
    root: &Path,
    scope: ReviewScope,
    full: bool,
) -> Result<ReviewSnapshot, String> {
    let Some(mut repo) = Repository::find(root)? else {
        let mut view = ReviewSnapshot::new("empty".into(), Vec::new(), Vec::new());
        view.message = Some("This folder is outside a Git repository.".into());
        return Ok(view);
    };
    let runtime = tokio::runtime::Builder::new_current_thread()
        .enable_all()
        .build()
        .map_err(|error| error.to_string())?;
    repo.prepare(root, &runtime)?;
    let git = repo.git(root, &runtime);
    let status = checked(
        git.run(&[
            "status",
            "--porcelain=v2",
            "--branch",
            "-z",
            "--no-renames",
            "--ignore-submodules=all",
            if scope == ReviewScope::Staged {
                "--untracked-files=no"
            } else {
                "--untracked-files=all"
            },
            "--",
            ".",
        ])?,
        "Git status",
    )?;
    let status = parse_status(&status, scope)?;
    let files = comparison(root, git, scope, full, &status)?;
    let mut view = ReviewSnapshot::new(revision(scope, &files), files, Vec::new());
    view.git = Some(status.branch);
    Ok(view)
}

struct Status<'a> {
    branch: ReviewGit,
    head: Option<&'a str>,
    new_paths: Vec<&'a str>,
    changed: bool,
}

fn parse_status(status: &[u8], scope: ReviewScope) -> Result<Status<'_>, String> {
    let mut branch = ReviewGit {
        branch: String::new(),
        ahead: 0,
        behind: 0,
    };
    let mut head = None;
    let mut new_paths = Vec::new();
    let mut changed = false;
    for row in status.split(|b| *b == 0).filter(|row| !row.is_empty()) {
        let row = std::str::from_utf8(row).map_err(|_| INVALID)?;
        if let Some(oid) = row.strip_prefix("# branch.oid ") {
            head = (oid != "(initial)").then_some(oid);
        } else if let Some(name) = row.strip_prefix("# branch.head ") {
            branch.branch = name.to_owned();
        } else if let Some(counts) = row.strip_prefix("# branch.ab +") {
            let (ahead, behind) = counts.split_once(" -").ok_or(INVALID)?;
            branch.ahead = ahead.parse().map_err(|_| INVALID)?;
            branch.behind = behind.parse().map_err(|_| INVALID)?;
        } else if row.starts_with("u ") {
            return Err(CONFLICT.into());
        } else if let Some(name) = row.strip_prefix("? ") {
            new_paths.push(name);
        } else if row.starts_with("1 ") && scope == ReviewScope::Head && head.is_none() {
            // Before the first commit the whole working file is new unless deleted.
            if row.as_bytes().get(3) != Some(&b'D') {
                new_paths.push(row.splitn(9, ' ').nth(8).ok_or(INVALID)?);
            }
        } else if row.starts_with("1 ") {
            changed = true;
        }
        if new_paths.len() > MAX_FILES {
            return Err(TOO_LARGE.into());
        }
    }
    Ok(Status {
        branch,
        head,
        new_paths,
        changed,
    })
}

fn comparison(
    root: &Path,
    git: Git<'_>,
    scope: ReviewScope,
    full: bool,
    status: &Status<'_>,
) -> Result<Vec<ReviewFile>, String> {
    let mut files = if status.changed {
        tracked(git, scope, status.head, full)?
    } else {
        Vec::new()
    };
    if files.len().saturating_add(status.new_paths.len()) > MAX_FILES {
        return Err(TOO_LARGE.into());
    }
    let mut budget = MAX_BYTES.saturating_sub(files.iter().map(|file| file.diff.len()).sum());
    for name in &status.new_paths {
        // Porcelain names are repository-relative even in a subdirectory.
        let absolute = git.top().join(name);
        let relative = absolute.strip_prefix(root).map_err(|_| INVALID)?;
        let path = relative.to_str().ok_or(INVALID)?;
        files.push(untracked(root, path, &mut budget)?);
    }
    files.sort_unstable_by(|a, b| a.path.cmp(&b.path));
    Ok(files)
}

// Avoid serializing the entire response twice just to identify a snapshot.
fn revision(scope: ReviewScope, files: &[ReviewFile]) -> String {
    let mut revision = Sha256Hex::default();
    revision.update(scope.wire().as_bytes());
    for file in files {
        for field in [
            file.path.as_str(),
            &file.diff,
            file.preview_note.as_deref().unwrap_or_default(),
        ] {
            revision.update(&field.len().to_le_bytes());
            revision.update(field.as_bytes());
        }
    }
    revision.finish()
}

fn tracked(
    git: Git<'_>,
    scope: ReviewScope,
    head: Option<&str>,
    full: bool,
) -> Result<Vec<ReviewFile>, String> {
    // One Git process emits stats and patches in the same order, including binary files.
    let mut args = vec![
        "-c",
        "core.quotePath=false",
        "diff",
        "--no-ext-diff",
        "--no-textconv",
        "--no-renames",
        "--ignore-submodules=all",
        "--relative",
        "--no-color",
        "--src-prefix=a/",
        "--dst-prefix=b/",
        "--numstat",
        "-z",
        "--patch",
        if full {
            "--unified=1000000"
        } else {
            "--unified=3"
        },
    ];
    match scope {
        ReviewScope::Head => args.push(head.ok_or(INVALID)?),
        ReviewScope::Staged => args.push("--cached"),
        ReviewScope::Unstaged => {}
    }
    args.extend(["--", "."]);
    let bytes = checked(git.run(&args)?, "Git diff")?;
    parse_diff(&bytes)
}

fn parse_diff(bytes: &[u8]) -> Result<Vec<ReviewFile>, String> {
    if bytes.is_empty() {
        return Ok(Vec::new());
    }
    let output = String::from_utf8_lossy(bytes);
    let (stats, mut patch) = output.split_once("\0\0").ok_or(INVALID)?;
    let mut files = Vec::new();
    for row in stats.split('\0') {
        if files.len() >= MAX_FILES {
            return Err(TOO_LARGE.into());
        }
        let mut fields = row.splitn(3, '\t');
        let added = fields.next().ok_or(INVALID)?;
        let removed = fields.next().ok_or(INVALID)?;
        let path = fields.next().ok_or(INVALID)?;
        if !patch.starts_with("diff --git ") || !valid(path) {
            return Err(INVALID.into());
        }
        // Lines inside hunks always have a prefix, including context lines.
        let end = patch
            .find("\ndiff --git ")
            .map_or(patch.len(), |pos| pos.saturating_add(1));
        let (diff, rest) = patch.split_at(end);
        patch = rest;
        let mut file = ReviewFile::new(path.to_owned(), 0, 0, diff.to_owned());
        if (added, removed) == ("-", "-") {
            file.preview_note = Some("Binary file".into());
        } else {
            file.added = added.parse().map_err(|_| INVALID)?;
            file.removed = removed.parse().map_err(|_| INVALID)?;
        }
        files.push(file);
    }
    if !patch.is_empty() {
        return Err(INVALID.into());
    }
    Ok(files)
}

fn valid(name: &str) -> bool {
    !name.is_empty()
        && !name.chars().any(char::is_control)
        && Path::new(name)
            .components()
            .all(|part| matches!(part, Component::Normal(_)))
}

fn untracked(root: &Path, path: &str, remaining: &mut usize) -> Result<ReviewFile, String> {
    if !valid(path) {
        return Err(INVALID.into());
    }
    let budget = *remaining;
    let mut entry = ReviewFile::new(path.into(), 0, 0, String::new());
    // Reuse the native file reader. A tool can replace any parent with a link after status.
    let Ok(file) = open_regular(&root.join(path)) else {
        entry.preview_note = Some("No regular file to preview".into());
        return Ok(entry);
    };
    let limit = u64::try_from(budget).map_err(|_| TOO_LARGE)?;
    if file.metadata().map_err(|error| error.to_string())?.len() > limit {
        entry.preview_note = Some("File exceeds the remaining preview size".into());
        return Ok(entry);
    }
    let mut bytes = Vec::new();
    file.take(limit.saturating_add(1))
        .read_to_end(&mut bytes)
        .map_err(|error| error.to_string())?;
    *remaining = budget.checked_sub(bytes.len()).ok_or(TOO_LARGE)?;
    let Some(text) = std::str::from_utf8(&bytes)
        .ok()
        .filter(|s| !s.contains('\0'))
    else {
        entry.preview_note = Some("Binary file".into());
        return Ok(entry);
    };
    if text.is_empty() {
        entry.preview_note = Some("Empty file".into());
        return Ok(entry);
    }
    let count = text.split_inclusive('\n').count();
    if text.len().saturating_add(count) > budget {
        return Err(TOO_LARGE.into());
    }
    entry.added = i64::try_from(count).map_err(|_| TOO_LARGE)?;
    entry.diff = format!(
        "diff --git a/{path} b/{path}\n--- /dev/null\n+++ b/{path}\n@@ -0,0 +1,{count} @@\n"
    );
    for line in text.split_inclusive('\n') {
        entry.diff.push('+');
        entry.diff.push_str(line);
    }
    if !text.ends_with('\n') {
        entry.diff.push_str("\n\\ No newline at end of file\n");
    }
    *remaining = budget.checked_sub(entry.diff.len()).ok_or(TOO_LARGE)?;
    Ok(entry)
}
