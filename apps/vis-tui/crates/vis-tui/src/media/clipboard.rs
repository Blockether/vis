//! Read a PNG from the system clipboard using the reference helper order.

use std::{process::Stdio, time::Duration};
use tokio::{io::AsyncReadExt, process::Command, time::timeout};

const PNG: &[u8] = b"\x89PNG\r\n\x1a\n";
const MAX_BYTES: u64 = 128 * 1024 * 1024;
const LIMIT: Duration = Duration::from_secs(2);
const HELPERS: &[&[&str]] = &[
    &["pngpaste", "-"],
    &["wl-paste", "--type", "image/png"],
    &["xclip", "-selection", "clipboard", "-t", "image/png", "-o"],
];

async fn read(mut source: impl tokio::io::AsyncRead + Unpin) -> Option<Vec<u8>> {
    let mut bytes = Vec::new();
    (&mut source)
        .take(MAX_BYTES + 1)
        .read_to_end(&mut bytes)
        .await
        .ok()?;
    (bytes.len() as u64 <= MAX_BYTES && bytes.starts_with(PNG)).then_some(bytes)
}

/// The terminal sends an empty bracketed paste when the clipboard has no text.
pub async fn clipboard_png() -> Option<Vec<u8>> {
    for argv in HELPERS {
        let Ok(mut child) = Command::new(argv[0])
            .args(&argv[1..])
            .stdin(Stdio::null())
            .stdout(Stdio::piped())
            .stderr(Stdio::null())
            .kill_on_drop(true)
            .spawn()
        else {
            continue;
        };
        let result = timeout(LIMIT, async {
            let bytes = read(child.stdout.take()?).await?;
            child.wait().await.ok()?.success().then_some(bytes)
        })
        .await;
        if let Ok(Some(bytes)) = result {
            return Some(bytes);
        }
        let _ = child.kill().await;
    }
    #[cfg(target_os = "macos")]
    return applescript().await;
    #[cfg(not(target_os = "macos"))]
    None
}

#[cfg(target_os = "macos")]
async fn applescript() -> Option<Vec<u8>> {
    const SCRIPT: &str = "on run argv
set outFile to POSIX file (item 1 of argv)
set pngData to (the clipboard as «class PNGf»)
set fh to open for access outFile with write permission
set eof of fh to 0
write pngData to fh
close access fh
end run";
    let file = tempfile::NamedTempFile::new().ok()?;
    let mut child = Command::new("osascript")
        .args(["-e", SCRIPT])
        .arg(file.path())
        .stdin(Stdio::null())
        .stdout(Stdio::null())
        .stderr(Stdio::null())
        .kill_on_drop(true)
        .spawn()
        .ok()?;
    match timeout(LIMIT, child.wait()).await {
        Ok(Ok(status)) if status.success() => {
            read(tokio::fs::File::open(file.path()).await.ok()?).await
        }
        _ => {
            let _ = child.kill().await;
            None
        }
    }
}
