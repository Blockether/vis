//! Open a new log under the host's data directory, without following links.

#[cfg(unix)]
use rustix::{
    fs::{Mode, OFlags, fstat, mkdirat, open, openat},
    io::Errno,
    process::geteuid,
};
use std::{
    fs::{File, TryLockError},
    io,
    path::{Component, Path, PathBuf},
};

fn segment(name: &str) -> bool {
    let mut parts = Path::new(name).components();
    matches!(parts.next(), Some(Component::Normal(os)) if os == name) && parts.next().is_none()
}

/// Does a process still write this log of `open_process_log`? A quiet process can write to it
/// after days. Windows has no answer here, but it does not delete a log in use.
pub fn is_log_in_use(path: &Path) -> bool {
    cfg!(unix)
        && File::open(path)
            .is_ok_and(|file| matches!(file.try_lock(), Err(TryLockError::WouldBlock)))
}

/// Start a private file, and never replace the log of an earlier process.
/// The trusted host supplies the root and each safe component.
pub fn open_process_log(root: &Path, dirs: &[&str], name: &str) -> io::Result<(PathBuf, File)> {
    #[cfg(unix)]
    if !segment(name) || dirs.iter().any(|dir| !segment(dir)) {
        return Err(Errno::INVAL.into());
    }
    #[cfg(unix)]
    {
        let directory = OFlags::RDONLY | OFlags::DIRECTORY | OFlags::NOFOLLOW | OFlags::CLOEXEC;
        let owner = geteuid().as_raw();
        let mut here = open(root, directory, Mode::empty())?;
        let mut path = root.to_path_buf();
        for &dir in dirs {
            match mkdirat(&here, dir, Mode::from_bits_truncate(0o700)) {
                Ok(()) | Err(Errno::EXIST) => (),
                Err(error) => return Err(error.into()),
            }
            here = openat(&here, dir, directory, Mode::empty())?;
            let meta = fstat(&here)?;
            if meta.st_uid != owner || meta.st_mode & 0o022 != 0 {
                return Err(Errno::ACCESS.into());
            }
            path.push(dir);
        }
        let flags =
            OFlags::WRONLY | OFlags::CREATE | OFlags::EXCL | OFlags::NOFOLLOW | OFlags::CLOEXEC;
        let file = File::from(openat(&here, name, flags, Mode::from_bits_truncate(0o600))?);
        // The lock lasts until the last writer closes the file: see `is_log_in_use`.
        // A file system without locks still keeps the log.
        file.try_lock_shared().ok();
        Ok((path.join(name), file))
    }
    #[cfg(windows)]
    {
        use super::file_windows::{open_dir, options, valid_name};
        use std::{ffi::OsStr, fs, os::windows::fs::OpenOptionsExt};
        use windows_sys::Win32::Storage::FileSystem::{FILE_SHARE_READ, FILE_SHARE_WRITE};

        let safe = |name| segment(name) && valid_name(OsStr::new(name));
        if !safe(name) || dirs.iter().any(|dir| !safe(dir)) {
            return Err(io::ErrorKind::InvalidInput.into());
        }
        let mut path = root.to_path_buf();
        let mut here = open_dir(&path)?;
        for dir in dirs {
            path.push(dir);
            match fs::create_dir(&path) {
                Ok(()) => (),
                Err(error) if error.kind() == io::ErrorKind::AlreadyExists => (),
                Err(error) => return Err(error),
            }
            here = open_dir(&path)?;
        }
        path.push(name);
        // Without FILE_SHARE_DELETE, nobody can delete the log while a writer has it open.
        let file = options()
            .share_mode(FILE_SHARE_READ | FILE_SHARE_WRITE)
            .write(true)
            .create_new(true)
            .open(&path)?;
        drop(here);
        Ok((path, file))
    }
}

#[cfg(all(test, unix))]
mod tests {
    use super::*;
    use std::{
        fs,
        os::unix::fs::{PermissionsExt, symlink},
        time::{SystemTime, UNIX_EPOCH},
    };

    #[test]
    fn refuse_parent_links_and_a_used_file_name() {
        let root = std::env::temp_dir().join(format!(
            "vis-bash-log-{}-{}",
            std::process::id(),
            SystemTime::now()
                .duration_since(UNIX_EPOCH)
                .unwrap()
                .as_nanos()
        ));
        fs::create_dir(&root).unwrap();
        struct Clean(PathBuf);
        impl Drop for Clean {
            fn drop(&mut self) {
                let _ = fs::remove_dir_all(&self.0);
            }
        }
        let _clean = Clean(root.clone());
        symlink(&root, root.join("link")).unwrap();
        assert!(open_process_log(&root, &["link"], "lost.log").is_err());
        assert!(open_process_log(&root, &["../a"], "lost.log").is_err());
        let (log, file) = open_process_log(&root, &["logs", "shell"], "bash.log").unwrap();
        assert_eq!(file.metadata().unwrap().permissions().mode() & 0o777, 0o600);
        assert_eq!(log, root.join("logs/shell/bash.log"));
        assert_eq!(
            open_process_log(&root, &["logs", "shell"], "bash.log")
                .unwrap_err()
                .kind(),
            io::ErrorKind::AlreadyExists
        );
    }
}
