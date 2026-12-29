use std::process::Output;

mod compare;
pub(super) use compare::{CONFLICT, TOO_LARGE, snapshot};
mod files;
pub(crate) use files::file_badges;
mod process;
use process::Repository;

#[cfg(test)]
mod tests;

const NULL: &str = if cfg!(windows) { "NUL" } else { "/dev/null" };

fn checked(output: Output, action: &str) -> Result<Vec<u8>, String> {
    if output.status.success() {
        return Ok(output.stdout);
    }
    let text = String::from_utf8_lossy(&output.stderr);
    let detail = text.trim();
    if detail.is_empty() {
        Err(format!("{action}: {}", output.status))
    } else {
        Err(format!(
            "{action}: {}",
            detail.chars().take(2048).collect::<String>()
        ))
    }
}
