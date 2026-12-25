//! What the managed REPLs of the languages share.
use std::path::Path;

/// `path` with the home directory written as `~`.
#[must_use]
pub fn abbreviate_home(path: &Path) -> String {
    let text = path.to_string_lossy().into_owned();
    match crate::fs::var_os("HOME") {
        Some(home) => {
            let home = home.to_string_lossy().into_owned();
            text.strip_prefix(&home)
                .map_or(text.clone(), |rest| format!("~{rest}"))
        }
        None => text,
    }
}

/// The last `count` non-empty lines of `text`.
#[must_use]
pub fn tail_lines(text: &str, count: usize) -> Vec<String> {
    let mut lines: Vec<String> = text
        .lines()
        .filter(|line| !line.trim().is_empty())
        .map(str::to_owned)
        .collect();
    let start = lines.len().saturating_sub(count);
    lines.split_off(start)
}
