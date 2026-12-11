use super::*;
use std::io::Write;

pub(super) fn confirm(review: &Review, insecure: bool) -> io::Result<()> {
    summary(io::stderr(), review, insecure)?;
    package_fetch::confirm(
        "Trust and install these native extension bytes?",
        "Extension store unchanged.",
    )
}

pub(super) fn summary(mut out: impl Write, review: &Review, insecure: bool) -> io::Result<()> {
    let archive = &review.archive;
    let transport = if insecure { " (insecure HTTP)" } else { "" };
    let digest_kind = if archive.size == 0 {
        "Local package"
    } else {
        "Archive"
    };
    writeln!(
        out,
        "Source: {:?}{transport}\nRelease: {:?}\nExtension: {}@{}\nTarget: {}\n{digest_kind} bytes: {}\n{digest_kind} SHA-256: {}\nTree SHA-256: {}\nFilesystem grants: {}\nHost executables: {}\nUnjailed host executables: {}\nEnvironment names: {}",
        archive.source,
        archive.release.as_deref().unwrap_or("not tagged"),
        review.name,
        review.version,
        archive.target,
        archive.size,
        archive.archive_sha256,
        review.tree_sha256,
        serde_json::to_string(&review.grants)?,
        serde_json::to_string(&review.executables)?,
        serde_json::to_string(&review.unjailed)?,
        serde_json::to_string(&review.env)?
    )?;
    for row in &review.unjailed {
        if row["home"] == "user" {
            writeln!(
                out,
                "Unjailed program {} sees your real home directory (HOME).",
                row["name"]
            )?;
        }
        if row["env"].as_array().is_some_and(|names| !names.is_empty()) {
            writeln!(
                out,
                "Unjailed program {} inherits these environment names: {}",
                row["name"], row["env"]
            )?;
        }
    }
    Ok(())
}
