//! Refuse an unsafe runtime directory before CLI dispatch.

use std::{
    env, io,
    path::{Path, PathBuf},
};

pub(crate) fn prepare() -> io::Result<Option<PathBuf>> {
    let Some(setting) = env::var_os("VIS_RUNTIME_DIR").filter(|p| !p.is_empty()) else {
        return Ok(None);
    };
    check(Path::new(&setting)).map(Some)
}

fn refusal(path: &Path, reason: impl std::fmt::Display) -> io::Error {
    let name = serde_json::Value::String(path.to_string_lossy().into_owned());
    io::Error::other(format!(
        "VIS_RUNTIME_DIR {name} {reason}. Vis does not start until it names a private directory."
    ))
}

#[cfg(unix)]
fn check(path: &Path) -> io::Result<PathBuf> {
    use std::{
        fs,
        os::unix::fs::{DirBuilderExt, MetadataExt},
        path::Component,
    };
    if !path.is_absolute() {
        return Err(refusal(path, "is not an absolute path"));
    }
    let real = path
        .canonicalize()
        .map_err(|_| refusal(path, "does not exist"))?;
    let mut normalized = PathBuf::new();
    for component in path.components() {
        if component == Component::ParentDir {
            normalized.pop();
        } else {
            normalized.push(component);
        }
    }
    if normalized != real {
        return Err(refusal(
            path,
            format!("contains a symbolic link; use {}", real.display()),
        ));
    }
    let root = fs::symlink_metadata(&real).map_err(|_| refusal(path, "does not exist"))?;
    if !root.is_dir() {
        return Err(refusal(path, "is not a directory"));
    }
    if root.mode() & 0o022 != 0 {
        return Err(refusal(path, "is writable by other users"));
    }
    let tmp = real.join("tmp");
    let invalid_tmp = || {
        refusal(
            &real,
            format!(
                "has a {} that is not a private directory of its owner",
                tmp.display()
            ),
        )
    };
    match fs::DirBuilder::new().mode(0o700).create(&tmp) {
        Ok(()) => (),
        Err(err) if err.kind() == io::ErrorKind::AlreadyExists => (),
        Err(_) => return Err(invalid_tmp()),
    }
    let file = fs::symlink_metadata(&tmp).map_err(|_| invalid_tmp())?;
    if !file.is_dir() || file.uid() != root.uid() || file.mode() & 0o077 != 0 {
        return Err(invalid_tmp());
    }
    Ok(tmp)
}

#[cfg(not(unix))]
fn check(path: &Path) -> io::Result<PathBuf> {
    Err(refusal(path, "cannot be checked on this platform"))
}
