//! The optional PTY test clock uses the same epoch for events and paint.

use std::{
    fs, io,
    path::{Path, PathBuf},
    sync::OnceLock,
    time::{SystemTime, UNIX_EPOCH},
};

fn test_directory() -> Option<&'static Path> {
    static DIRECTORY: OnceLock<Option<PathBuf>> = OnceLock::new();
    DIRECTORY
        .get_or_init(|| std::env::var_os("VIS_TUI_CLOCK").map(PathBuf::from))
        .as_deref()
}

pub fn test_enabled() -> bool {
    test_directory().is_some()
}

pub fn wall_ms() -> u64 {
    SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .unwrap_or_default()
        .as_millis() as u64
}

pub fn now_ms() -> u64 {
    test_directory()
        .and_then(|dir| fs::read_to_string(dir.join("now-ms")).ok())
        .and_then(|value| value.trim().parse().ok())
        .unwrap_or_else(wall_ms)
}

pub fn painted(now: u64) -> io::Result<()> {
    if let Some(dir) = test_directory() {
        fs::write(dir.join("painted-ms"), now.to_string())?;
    }
    Ok(())
}
