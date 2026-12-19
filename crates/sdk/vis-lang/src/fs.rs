//! Files and environment for a language worker.
//!
//! A worker inside the gateway runs on its own thread with a [`Door`] for its
//! session. Each call here checks the path against that session's policy, the
//! policy an OS jail would apply. A worker in its own process has no door and
//! uses the OS directly, under its jail. Inside the gateway a thread without a
//! door is refused, so a missed door never means unchecked access.
//!
//! Language crates use these functions instead of `std::fs`, `std::env::var`
//! and the `Path` queries that touch the disk. A gateway test refuses the others.

use std::{
    cell::RefCell,
    ffi::OsString,
    fs, io,
    path::{Path, PathBuf},
    rc::Rc,
    sync::atomic::{AtomicBool, Ordering},
};

/// What a call does with a path.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Access {
    Read,
    Write,
}

/// The file and environment view of one session.
pub trait Door {
    /// The real path that `path` names, when the session may use it so.
    /// A relative path is relative to the worker's scratch directory.
    ///
    /// # Errors
    /// The policy refuses the path, or it cannot be resolved.
    fn resolve(&self, path: &Path, access: Access) -> io::Result<PathBuf>;

    /// The bytes of a file the session may read. Open the checked file
    /// itself, not its name a second time, when the platform allows it.
    ///
    /// # Errors
    /// The policy refuses the path, or the file cannot be read.
    fn read(&self, path: &Path) -> io::Result<Vec<u8>> {
        fs::read(self.resolve(path, Access::Read)?)
    }

    /// The worker's environment variable `name`.
    fn var(&self, name: &str) -> Option<OsString>;
}

thread_local! {
    static DOOR: RefCell<Option<Rc<dyn Door>>> = const { RefCell::new(None) };
}

/// Set once a worker runs inside the host: from then on a thread needs a door.
static HOSTED: AtomicBool = AtomicBool::new(false);

/// Give this thread the door of its session. Call it on the worker thread
/// before the worker serves its first request.
pub fn enter(door: Rc<dyn Door>) {
    HOSTED.store(true, Ordering::Release);
    DOOR.with_borrow_mut(|slot| *slot = Some(door));
}

fn door() -> io::Result<Option<Rc<dyn Door>>> {
    match DOOR.with_borrow(Clone::clone) {
        Some(door) => Ok(Some(door)),
        None if HOSTED.load(Ordering::Acquire) => Err(io::Error::new(
            io::ErrorKind::PermissionDenied,
            "This worker thread has no file door for its session.",
        )),
        None => Ok(None),
    }
}

/// `path` as the session may use it: checked and real inside the host, as given outside it.
///
/// # Errors
/// The policy refuses the path.
pub fn checked(path: &Path, access: Access) -> io::Result<PathBuf> {
    door()?.map_or_else(|| Ok(path.to_owned()), |door| door.resolve(path, access))
}

/// The path of the entry `path` itself, not what a symbolic link there names.
/// The session must have `access` to its parent directory.
fn entry(path: &Path, access: Access) -> io::Result<PathBuf> {
    let Some(door) = door()? else {
        return Ok(path.to_owned());
    };
    let (Some(parent), Some(name)) = (path.parent(), path.file_name()) else {
        return door.resolve(path, access);
    };
    let parent = if parent.as_os_str().is_empty() {
        Path::new(".")
    } else {
        parent
    };
    let named = door.resolve(parent, access)?.join(name);
    // A link itself is the entry; any other entry must pass the check by its own name.
    if !fs::symlink_metadata(&named).is_ok_and(|meta| meta.file_type().is_symlink()) {
        door.resolve(&named, access)?;
    }
    Ok(named)
}

/// # Errors
/// As [`std::fs::read`], or the policy refuses the path.
pub fn read(path: impl AsRef<Path>) -> io::Result<Vec<u8>> {
    let path = path.as_ref();
    match door()? {
        Some(door) => door.read(path),
        None => fs::read(path),
    }
}

/// # Errors
/// As [`std::fs::read_to_string`], or the policy refuses the path.
pub fn read_to_string(path: impl AsRef<Path>) -> io::Result<String> {
    String::from_utf8(read(path)?)
        .map_err(|error| io::Error::new(io::ErrorKind::InvalidData, error))
}

/// # Errors
/// As [`std::fs::write`], or the policy refuses the path.
pub fn write(path: impl AsRef<Path>, contents: impl AsRef<[u8]>) -> io::Result<()> {
    fs::write(checked(path.as_ref(), Access::Write)?, contents)
}

/// # Errors
/// As [`std::fs::File::create`], or the policy refuses the path.
pub fn create(path: impl AsRef<Path>) -> io::Result<fs::File> {
    fs::File::create(checked(path.as_ref(), Access::Write)?)
}

/// # Errors
/// As [`std::fs::File::create_new`], or the policy refuses the path.
pub fn create_new(path: impl AsRef<Path>) -> io::Result<fs::File> {
    fs::File::create_new(checked(path.as_ref(), Access::Write)?)
}

/// # Errors
/// As [`std::fs::create_dir`], or the policy refuses the path.
pub fn create_dir(path: impl AsRef<Path>) -> io::Result<()> {
    fs::create_dir(checked(path.as_ref(), Access::Write)?)
}

/// # Errors
/// As [`std::fs::create_dir_all`], or the policy refuses the path.
pub fn create_dir_all(path: impl AsRef<Path>) -> io::Result<()> {
    fs::create_dir_all(checked(path.as_ref(), Access::Write)?)
}

/// # Errors
/// As [`std::fs::remove_file`], or the policy refuses the path.
pub fn remove_file(path: impl AsRef<Path>) -> io::Result<()> {
    fs::remove_file(entry(path.as_ref(), Access::Write)?)
}

/// # Errors
/// As [`std::fs::remove_dir_all`], or the policy refuses the path.
pub fn remove_dir_all(path: impl AsRef<Path>) -> io::Result<()> {
    fs::remove_dir_all(entry(path.as_ref(), Access::Write)?)
}

/// # Errors
/// As [`std::fs::rename`], or the policy refuses either path.
pub fn rename(from: impl AsRef<Path>, to: impl AsRef<Path>) -> io::Result<()> {
    fs::rename(
        entry(from.as_ref(), Access::Write)?,
        entry(to.as_ref(), Access::Write)?,
    )
}

/// # Errors
/// As [`std::fs::copy`], or the policy refuses either path.
pub fn copy(from: impl AsRef<Path>, to: impl AsRef<Path>) -> io::Result<u64> {
    fs::copy(
        checked(from.as_ref(), Access::Read)?,
        checked(to.as_ref(), Access::Write)?,
    )
}

/// # Errors
/// As [`std::fs::read_dir`], or the policy refuses the path.
pub fn read_dir(path: impl AsRef<Path>) -> io::Result<fs::ReadDir> {
    fs::read_dir(checked(path.as_ref(), Access::Read)?)
}

/// # Errors
/// As [`std::fs::metadata`], or the policy refuses the path.
pub fn metadata(path: impl AsRef<Path>) -> io::Result<fs::Metadata> {
    fs::metadata(checked(path.as_ref(), Access::Read)?)
}

/// # Errors
/// As [`std::fs::symlink_metadata`], or the policy refuses the parent.
pub fn symlink_metadata(path: impl AsRef<Path>) -> io::Result<fs::Metadata> {
    fs::symlink_metadata(entry(path.as_ref(), Access::Read)?)
}

/// # Errors
/// As [`std::fs::canonicalize`], or the policy refuses the path.
pub fn canonicalize(path: impl AsRef<Path>) -> io::Result<PathBuf> {
    fs::canonicalize(checked(path.as_ref(), Access::Read)?)
}

/// # Errors
/// As [`std::fs::set_permissions`], or the policy refuses the path.
pub fn set_permissions(path: impl AsRef<Path>, permissions: fs::Permissions) -> io::Result<()> {
    fs::set_permissions(checked(path.as_ref(), Access::Write)?, permissions)
}

/// Make `link` name `original`. Both must be paths the session may use.
///
/// # Errors
/// As [`std::os::unix::fs::symlink`], or the policy refuses a path.
#[cfg(unix)]
pub fn symlink(original: impl AsRef<Path>, link: impl AsRef<Path>) -> io::Result<()> {
    let original = original.as_ref();
    if original.is_absolute() {
        checked(original, Access::Read)?;
    }
    std::os::unix::fs::symlink(original, entry(link.as_ref(), Access::Write)?)
}

/// Whether `path` names something the session may read.
#[must_use]
pub fn exists(path: impl AsRef<Path>) -> bool {
    metadata(path).is_ok()
}

/// Whether `path` names a file the session may read.
#[must_use]
pub fn is_file(path: impl AsRef<Path>) -> bool {
    metadata(path).is_ok_and(|meta| meta.is_file())
}

/// Whether `path` names a directory the session may read.
#[must_use]
pub fn is_dir(path: impl AsRef<Path>) -> bool {
    metadata(path).is_ok_and(|meta| meta.is_dir())
}

/// The checked forms of the `Path` queries that touch the disk.
pub trait PathExt {
    /// [`is_file`] for this path.
    fn file_exists(&self) -> bool;
    /// [`is_dir`] for this path.
    fn dir_exists(&self) -> bool;
    /// [`exists`] for this path.
    fn entry_exists(&self) -> bool;
    /// [`canonicalize`] for this path.
    ///
    /// # Errors
    /// As [`canonicalize`].
    fn real(&self) -> io::Result<PathBuf>;
    /// [`metadata`] for this path.
    ///
    /// # Errors
    /// As [`metadata`].
    fn meta(&self) -> io::Result<fs::Metadata>;
    /// [`symlink_metadata`] for this path.
    ///
    /// # Errors
    /// As [`symlink_metadata`].
    fn link_meta(&self) -> io::Result<fs::Metadata>;
}

impl<P: AsRef<Path> + ?Sized> PathExt for P {
    fn file_exists(&self) -> bool {
        is_file(self.as_ref())
    }
    fn dir_exists(&self) -> bool {
        is_dir(self.as_ref())
    }
    fn entry_exists(&self) -> bool {
        exists(self.as_ref())
    }
    fn real(&self) -> io::Result<PathBuf> {
        canonicalize(self.as_ref())
    }
    fn meta(&self) -> io::Result<fs::Metadata> {
        metadata(self.as_ref())
    }
    fn link_meta(&self) -> io::Result<fs::Metadata> {
        symlink_metadata(self.as_ref())
    }
}

/// The worker's environment variable: from its door inside the host, from the process outside it.
#[must_use]
pub fn var_os(name: &str) -> Option<OsString> {
    match door() {
        Ok(Some(door)) => door.var(name),
        Ok(None) => std::env::var_os(name),
        Err(_) => None,
    }
}

/// [`var_os`] as text.
///
/// # Errors
/// The variable is missing or is not Unicode.
pub fn var(name: &str) -> Result<String, std::env::VarError> {
    var_os(name)
        .ok_or(std::env::VarError::NotPresent)?
        .into_string()
        .map_err(std::env::VarError::NotUnicode)
}
