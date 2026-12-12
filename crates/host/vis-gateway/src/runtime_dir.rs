//! Refuse an unsafe runtime directory before CLI dispatch.

use std::{
    env, io,
    path::{Path, PathBuf},
};

/// A local SDK service supplies a private runtime directory beside its database.
/// A managed CLI gateway normally shares the user's logs and devices.
fn service_home() -> Option<&'static Path> {
    static SERVICE: std::sync::LazyLock<Option<PathBuf>> = std::sync::LazyLock::new(|| {
        if env::var("VIS_GATEWAY_MANAGED").as_deref() != Ok("1") {
            return None;
        }
        let db = PathBuf::from(env::var_os("VIS_DB_PATH")?);
        let runtime = PathBuf::from(env::var_os("VIS_RUNTIME_DIR")?);
        let cwd = env::current_dir().ok()?;
        service_directory(&cwd, &db, &runtime).then_some(cwd)
    });
    SERVICE.as_deref()
}

fn service_directory(cwd: &Path, db: &Path, runtime: &Path) -> bool {
    cwd.is_absolute() && db.parent() == Some(cwd) && runtime == cwd.join("runtime")
}

pub(crate) fn logs(home: &Path) -> PathBuf {
    service_home().unwrap_or(home).join("logs")
}

pub(crate) fn prepare_push(home: &Path) -> io::Result<PathBuf> {
    let Some(folder) = service_home() else {
        return Ok(home.to_owned());
    };
    let push = folder.join("push");
    std::fs::create_dir_all(push.join("web-push"))?;
    Ok(push)
}

pub(crate) fn log_service_start(port: u16) -> io::Result<()> {
    let Some(folder) = service_home() else {
        return Ok(());
    };
    let now = crate::server::wall_ms();
    let dir = folder.join("logs").join(crate::client::utc_date(now));
    std::fs::create_dir_all(&dir)?;
    let path = dir.join(format!("gateway-{}-{now}.log", std::process::id()));
    let line = vis_guest::log::format(
        i64::try_from(now).unwrap_or(i64::MAX),
        None,
        format_args!("Managed gateway listening on port {port}"),
    );
    io::Write::write_all(&mut std::fs::File::create_new(path)?, line.as_bytes())?;
    Ok(())
}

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

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn only_a_service_with_its_own_database_and_runtime_gets_private_logs_and_push() {
        let cwd = env::current_dir().unwrap();
        let db = cwd.join("sessions.sqlite");
        let runtime = cwd.join("runtime");
        assert!(service_directory(&cwd, &db, &runtime));
        assert!(!service_directory(&cwd, &cwd.join("other/db"), &runtime));
        assert!(!service_directory(&cwd, &db, &cwd.join("other/runtime")));
    }
}
