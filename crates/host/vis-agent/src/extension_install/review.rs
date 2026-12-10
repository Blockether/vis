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
    writeln!(
        out,
        "Source: {:?}{transport}\nRelease: {:?}\nExtension: {}@{}\nTarget: {}\nArchive bytes: {}\nArchive SHA-256: {}\nTree SHA-256: {}\nFilesystem grants: {}\nHost executables: {}\nEnvironment names: {}",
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
        serde_json::to_string(&review.env)?
    )
}
