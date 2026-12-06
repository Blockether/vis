//! Workspace paths for local file affordances. The gateway owns workspace changes.

use std::{
    fs, io,
    path::{Path, PathBuf},
};

use serde_json::Value;

/// Resolve the contract's workspace object or a path into the local context.
/// The caller supplies its working directory, so no task changes process cwd.
pub fn root(workspace: &Value, cwd: &Path) -> PathBuf {
    match workspace {
        Value::Object(object) => object
            .get("root")
            .and_then(Value::as_str)
            .map(PathBuf::from),
        Value::String(path) => Some(PathBuf::from(path)),
        _ => None,
    }
    .unwrap_or_else(|| cwd.to_owned())
}

pub fn ancestor_roots(path: &Path) -> io::Result<Vec<PathBuf>> {
    let mut existing = path.to_path_buf();
    let mut suffix = Vec::new();
    let resolved = loop {
        match fs::canonicalize(&existing) {
            Ok(mut root) => {
                for name in suffix.into_iter().rev() {
                    root.push(name);
                }
                break root;
            }
            Err(err) if err.kind() == io::ErrorKind::NotFound => {
                let Some(name) = existing.file_name() else {
                    return Err(err);
                };
                suffix.push(name.to_owned());
                existing.pop();
                if existing.as_os_str().is_empty() {
                    existing.push(".");
                }
            }
            Err(err) => return Err(err),
        }
    };
    Ok(resolved.ancestors().map(Path::to_path_buf).collect())
}
