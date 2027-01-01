//! Names and paths supplied by the system interpreter distribution.

use std::path::Path;

#[cfg(any(target_os = "linux", target_os = "macos"))]
pub mod identity;

pub const TOKEN: &str = "python";
pub const IMPLEMENTATION: &str = "cpython";
pub const PORTABLE: &str = "micropython";
pub const SESSION_DESCRIPTOR: &[u8] = include_bytes!("../package/session/vis-runtime.json");

#[cfg(unix)]
pub const NAMES: &[&str] = &["python3", "python3.14", "python3.13", "python3.12"];
#[cfg(unix)]
pub const FRAMEWORKS: &str = "/Library/Frameworks/Python.framework/Versions";

/// The app executable a macOS framework launcher may re-exec.
pub fn framework_app(prefix: &Path) -> Option<std::path::PathBuf> {
    let app = prefix.join("Resources/Python.app/Contents/MacOS/Python");
    (app.is_file() && app.canonicalize().is_ok_and(|path| path == app)).then_some(app)
}
