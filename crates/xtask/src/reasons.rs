//! Refuse lint exceptions whose reason says nothing, such as `reason = "fix"`.
//!
//! Clippy makes each `#[allow]` and `#[expect]` carry a reason, but takes any text.
//! A reason names the invariant that makes the lint wrong at this site.

use std::{fs, io, path::Path, process::Command};

/// Shorter reasons cannot name an invariant.
const MIN_CHARS: usize = 12;
/// Words that say a lint is off, not why.
const EMPTY: &[&str] = &[
    "fine", "fix", "hack", "ignore", "later", "n/a", "needed", "none", "ok", "safe", "skip",
    "temp", "tmp", "todo", "trust me", "wip", "works",
];

/// `reasons`: list each weak reason with its file and line.
pub(crate) fn check(root: &Path) -> io::Result<()> {
    let out = Command::new("git")
        .args([
            "ls-files",
            "-z",
            "--cached",
            "--others",
            "--exclude-standard",
            "--",
            "*.rs",
        ])
        .current_dir(root)
        .output()?;
    if !out.status.success() {
        return Err(io::Error::other("Cannot list the repository files."));
    }
    let paths = std::str::from_utf8(&out.stdout).map_err(io::Error::other)?;
    let mut weak = Vec::new();
    for path in paths.split('\0').filter(|path| !path.is_empty()) {
        let text = match fs::read_to_string(root.join(path)) {
            Err(error) if error.kind() == io::ErrorKind::NotFound => continue,
            result => result?,
        };
        for (line, reason) in reasons(&text) {
            if is_weak(reason) {
                weak.push(format!("{path}:{line}: reason = \"{reason}\""));
            }
        }
    }
    if weak.is_empty() {
        return Ok(());
    }
    Err(io::Error::other(format!(
        "A reason names why the lint is wrong here, in {MIN_CHARS} or more characters:\n{}",
        weak.join("\n")
    )))
}

/// The reason of each `#[allow(..)]` or `#[expect(..)]`, with the line where the attribute starts.
fn reasons(text: &str) -> Vec<(usize, &str)> {
    let mut found = Vec::new();
    let mut lines = text.lines().enumerate();
    while let Some((n, line)) = lines.next() {
        let line = line.trim_start();
        let Some(rest) = line.strip_prefix("#!").or_else(|| line.strip_prefix('#')) else {
            continue;
        };
        if !(rest.starts_with("[allow(") || rest.starts_with("[expect(")) {
            continue;
        }
        let mut attribute = vec![line];
        while !attribute.last().is_some_and(|line| line.contains(")]")) {
            match lines.next() {
                Some((_, next)) => attribute.push(next),
                None => break,
            }
        }
        found.extend(attribute.into_iter().find_map(reason).map(|r| (n + 1, r)));
    }
    found
}

/// The text of `reason = "..."` in one line.
fn reason(line: &str) -> Option<&str> {
    let (_, after) = line.split_once("reason")?;
    let quoted = after
        .trim_start()
        .strip_prefix('=')?
        .trim_start()
        .strip_prefix('"')?;
    Some(quoted.split_once('"').map_or(quoted, |(text, _)| text))
}

fn is_weak(reason: &str) -> bool {
    let text = reason.trim().trim_end_matches(['.', '!']).to_lowercase();
    text.chars().count() < MIN_CHARS
        || EMPTY.contains(&text.as_str())
        || text.starts_with("todo")
        || text.starts_with("fixme")
        || text.contains("placeholder")
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn reasons_on_one_line_and_across_lines() {
        let text = "#[expect(dead_code, reason = \"fix\")]\nfn a() {}\n#![allow(\n    clippy::panic,\n    reason = \"the table is built at compile time\"\n)]\n";
        assert_eq!(
            reasons(text),
            [(1, "fix"), (3, "the table is built at compile time")]
        );
    }

    #[test]
    fn other_attributes_are_skipped() {
        assert!(reasons("#[derive(Debug)]\nlet reason = \"x\";\n").is_empty());
    }

    #[test]
    fn a_weak_reason_says_nothing() {
        for reason in [
            "fix",
            "dyn fields",
            "TODO: explain later",
            "a placeholder text",
        ] {
            assert!(is_weak(reason), "{reason}");
        }
        assert!(!is_weak("fields are trait objects without Debug"));
    }
}
