use std::collections::{BTreeMap, BTreeSet};

use serde_json::{Value, json};

use super::{Git, NULL, checked, safe_path};

pub(super) fn files(git: Git<'_>, request: &Value, scope: &str) -> Result<Value, String> {
    let head = git.read(&["rev-parse", "--verify", "HEAD"]);
    let base = if scope == "base" {
        let base = git.base().ok_or("No default Git branch found")?;
        let merge_base = git
            .read(&["merge-base", "HEAD", &base])
            .ok_or("No common Git base found")?;
        Some(merge_base)
    } else {
        head
    };
    let paths = collect_paths(git, base.as_deref())?;

    let chosen = request["path"].as_str().filter(|path| !path.is_empty());
    if chosen.is_some_and(|path| !safe_path(path)) {
        return Err("Invalid review path".into());
    }
    let context = if request["full"].as_bool() == Some(true) {
        "--unified=1000000"
    } else {
        "--unified=3"
    };
    let mut files = Vec::new();
    let mut bytes = 0usize;
    for (path, counts) in paths {
        if !safe_path(&path) || chosen.is_some_and(|wanted| wanted != path) {
            continue;
        }
        let (added, removed, diff) = file_diff(git, &path, context, counts.zip(base.as_deref()))?;
        bytes = bytes.saturating_add(diff.len());
        if bytes > 8 * 1024 * 1024 || files.len() == 1000 {
            return Err(
                "Git comparison is too large. Select a single file or turn off full files.".into(),
            );
        }
        files.push(json!({"path":path,"added":added,"removed":removed,"diff":String::from_utf8_lossy(&diff)}));
    }
    Ok(Value::Array(files))
}

type Counts = (u64, u64);

fn collect_paths(
    git: Git<'_>,
    base: Option<&str>,
) -> Result<BTreeMap<String, Option<Counts>>, String> {
    let mut paths = BTreeMap::new();
    if let Some(base) = base {
        let output = git.run(&[
            "--no-optional-locks",
            "diff",
            "--no-ext-diff",
            "--no-textconv",
            "--no-renames",
            "--ignore-submodules=all",
            "--relative",
            "--numstat",
            "-z",
            base,
            "--",
            ".",
        ])?;
        for row in rows(&checked(output, "Could not compare Git changes")?) {
            if let Some((path, counts)) = numstat(row) {
                paths.insert(path.to_owned(), Some(counts));
            }
        }
    }
    for path in untracked(git, base.is_some())? {
        paths.entry(path).or_insert(None);
    }

    Ok(paths)
}

fn file_diff(
    git: Git<'_>,
    path: &str,
    context: &str,
    tracked: Option<(Counts, &str)>,
) -> Result<(u64, u64, Vec<u8>), String> {
    let Some(((added, removed), base)) = tracked else {
        return new_file(git, path, context);
    };
    let output = git.run(&[
        "--no-optional-locks",
        "diff",
        "--no-ext-diff",
        "--no-textconv",
        "--no-renames",
        "--ignore-submodules=all",
        "--relative",
        "--no-color",
        "--src-prefix=a/",
        "--dst-prefix=b/",
        context,
        base,
        "--",
        path,
    ])?;
    Ok((added, removed, checked(output, "Could not read Git diff")?))
}

fn rows(bytes: &[u8]) -> impl Iterator<Item = &str> {
    bytes
        .split(|byte| *byte == 0)
        .filter(|row| !row.is_empty())
        .filter_map(|row| std::str::from_utf8(row).ok())
}

fn numstat(row: &str) -> Option<(&str, (u64, u64))> {
    let (added, rest) = row.split_once('\t')?;
    let (removed, path) = rest.split_once('\t')?;
    Some((
        path,
        (
            added.parse().unwrap_or_default(),
            removed.parse().unwrap_or_default(),
        ),
    ))
}

fn untracked(git: Git<'_>, has_head: bool) -> Result<BTreeSet<String>, String> {
    let mut args = vec!["ls-files", "--others", "--exclude-standard", "-z"];
    if !has_head {
        args.push("--cached");
    }
    let paths = checked(git.run(&args)?, "Could not list new files")?;
    Ok(rows(&paths).map(str::to_owned).collect())
}

fn new_file(git: Git<'_>, path: &str, context: &str) -> Result<(u64, u64, Vec<u8>), String> {
    // With --no-index, Git diffs the filesystem directly; never pass directories.
    if !super::actions::is_file_path(git.0, path) {
        return Ok((0, 0, Vec::new()));
    }
    let Ok(meta) = git.0.join(path).symlink_metadata() else {
        return Ok((0, 0, Vec::new()));
    };
    if !meta.is_file() && !meta.is_symlink() {
        return Ok((0, 0, Vec::new()));
    }
    let with = |format| {
        git.run(&[
            "--no-optional-locks",
            "diff",
            "--no-index",
            "--no-ext-diff",
            "--no-textconv",
            "--no-color",
            "--src-prefix=a/",
            "--dst-prefix=b/",
            context,
            format,
            "--",
            NULL,
            path,
        ])
    };
    let stats = no_index(with("--numstat")?)?;
    let (added, removed) = rows(&stats)
        .find_map(numstat)
        .map_or((0, 0), |(_, counts)| counts);
    Ok((added, removed, no_index(with("--patch")?)?))
}

fn no_index(output: std::process::Output) -> Result<Vec<u8>, String> {
    // A successful no-index diff exits 1 if it found a difference.
    if output.status.code() == Some(1) && output.stderr.is_empty() {
        Ok(output.stdout)
    } else {
        checked(output, "Could not compare new file")
    }
}

pub(super) fn hide_merged(git: Git<'_>, view: &mut Value) {
    let Some(files) = view["files"].as_array_mut() else {
        return;
    };
    if files.is_empty() {
        return;
    }
    let Some(base) = git.base() else { return };
    let names = git
        .run(&[
            "--no-optional-locks",
            "diff",
            "--no-ext-diff",
            "--no-textconv",
            "--no-renames",
            "--relative",
            "--ignore-submodules=all",
            "--name-only",
            "-z",
            &base,
            "--",
            ".",
        ])
        .and_then(|output| checked(output, "Could not compare with default branch"));
    if let (Ok(names), Ok(new)) = (names, untracked(git, true)) {
        let changed = rows(&names).collect::<BTreeSet<_>>();
        files.retain(|file| {
            file["path"]
                .as_str()
                .is_none_or(|path| changed.contains(path) || new.contains(path))
        });
    }
}
