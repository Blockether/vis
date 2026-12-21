//! Open existing files, then recheck the name and live policy.

#[cfg(unix)]
use std::{
    ffi::{CString, OsStr},
    fs::{self, Metadata},
    os::{
        fd::{AsRawFd, FromRawFd, RawFd},
        unix::{
            ffi::OsStrExt,
            fs::{MetadataExt, OpenOptionsExt},
        },
    },
};
use std::{
    fmt,
    fs::File,
    io::{self, Read, Seek, Write},
    path::{Component, Path, PathBuf},
};
use vis_policy::{Access, Policy, Rule, Scope, split_glob};

#[cfg(windows)]
mod windows;

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct Identity {
    pub device: u64,
    pub inode: u64,
}

#[cfg(unix)]
impl From<&Metadata> for Identity {
    fn from(meta: &Metadata) -> Self {
        Self {
            device: meta.dev(),
            inode: meta.ino(),
        }
    }
}

/// The host supplies the current snapshot, held file registry, and extension gate.
/// Keep a held-file lease in the authority for the full operation when the lock
/// registry and file doors can run at the same time.
pub trait Authority {
    fn policy(&self) -> Policy;
    fn held(&self, path: &Path, identity: Option<Identity>) -> bool;
    fn gate(&self, access: Access, path: &Path) -> Result<(), String>;
}

#[derive(Debug)]
pub enum Error {
    Io(io::Error),
    Permission { path: PathBuf, reason: String },
    Changed(PathBuf),
}

impl From<io::Error> for Error {
    fn from(value: io::Error) -> Self {
        Self::Io(value)
    }
}
impl fmt::Display for Error {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Io(error) => error.fmt(out),
            Self::Permission { path, reason } => write!(out, "{}: {reason}", path.display()),
            Self::Changed(path) => write!(
                out,
                "{}: file changed during the call; no edit was written.",
                path.display()
            ),
        }
    }
}
impl std::error::Error for Error {}

#[derive(Clone, Copy, Debug)]
pub struct FileDoor<'a> {
    pub scope: Scope<'a>,
    pub home: &'a Path,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Resolved {
    pub requested: PathBuf,
    pub target: PathBuf,
}

impl FileDoor<'_> {
    /// A preview does not authorize a later open. The target can be missing.
    pub fn resolve(
        &self,
        authority: &impl Authority,
        requested: &Path,
        access: Access,
    ) -> Result<Resolved, Error> {
        let requested = self.scope.root.join(expand_home(requested, self.home));
        let target = real_or_missing(&requested)?;
        #[cfg(unix)]
        let named = target.symlink_metadata().map(|m| Identity::from(&m));
        #[cfg(windows)]
        let named = windows::named_identity(&target);
        let identity = match named {
            Ok(identity) => Some(identity),
            Err(e) if e.kind() == io::ErrorKind::NotFound => None,
            Err(e) => return Err(e.into()),
        };
        self.authorize(authority, &target, access, identity)?;
        Ok(Resolved { requested, target })
    }

    fn authorize(
        &self,
        authority: &impl Authority,
        target: &Path,
        access: Access,
        identity: Option<Identity>,
    ) -> Result<(), Error> {
        let policy = authority.policy();
        let held = authority.held(target, identity);
        let refusal = policy.file_refusal(self.scope, target, access, held);
        if let Some(reason) = refusal {
            return Err(Error::Permission {
                path: target.to_owned(),
                reason: reason.to_string(),
            });
        }
        authority
            .gate(access, target)
            .map_err(|reason| Error::Permission {
                path: target.to_owned(),
                reason,
            })
    }

    #[cfg(unix)]
    pub fn open<'a, A: Authority>(
        &self,
        authority: &'a A,
        requested: &Path,
        access: Access,
    ) -> Result<CheckedFile<'a, A>, Error>
    where
        Self: 'a,
    {
        let resolved = self.resolve(authority, requested, access)?;
        let target = &resolved.target;
        let named = target.symlink_metadata()?;
        if named.is_dir() {
            return Err(io::Error::from_raw_os_error(libc::EISDIR).into());
        }
        if !named.is_file() {
            return Err(io::Error::new(io::ErrorKind::InvalidInput, "Not a regular file").into());
        }
        let identity = Identity::from(&named);
        // Use the final identity for the held-file check, including hard links.
        self.authorize(authority, target, access, Some(identity))?;
        if access == Access::Write {
            self.authorize(authority, target, Access::Read, Some(identity))?;
        }
        let parent = target
            .parent()
            .ok_or_else(|| Error::Changed(resolved.requested.clone()))?;
        let directory = directory(parent)?;
        let parent_identity = Identity::from(&directory.metadata()?);
        let name = target
            .file_name()
            .ok_or_else(|| Error::Changed(resolved.requested.clone()))?;
        if stat_at(directory.as_raw_fd(), name)? != identity {
            return Err(Error::Changed(resolved.requested));
        }
        let flags = if access == Access::Read {
            libc::O_RDONLY
        } else {
            libc::O_RDWR
        };
        let file = open_at(&directory, name, flags | libc::O_NONBLOCK)?;
        let opened = file.metadata()?;
        if !opened.is_file() || Identity::from(&opened) != identity {
            return Err(Error::Changed(resolved.requested));
        }
        let checked = CheckedFile {
            door: *self,
            authority,
            resolved,
            directory,
            file,
            identity,
            parent_identity,
            access,
        };
        checked.verify()?;
        Ok(checked)
    }
}

pub struct CheckedFile<'a, A> {
    door: FileDoor<'a>,
    authority: &'a A,
    resolved: Resolved,
    #[cfg(unix)]
    directory: File,
    #[cfg(windows)]
    _directories: Vec<File>,
    file: File,
    identity: Identity,
    #[cfg(unix)]
    parent_identity: Identity,
    access: Access,
}
impl<A> fmt::Debug for CheckedFile<'_, A> {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.debug_struct("CheckedFile")
            .field("resolved", &self.resolved)
            .field("access", &self.access)
            .finish_non_exhaustive()
    }
}

impl<A: Authority> CheckedFile<'_, A> {
    pub fn target(&self) -> &Path {
        &self.resolved.target
    }
    pub fn identity(&self) -> Identity {
        self.identity
    }

    #[cfg(unix)]
    fn name_is_current(&self) -> bool {
        let target = &self.resolved.target;
        self.resolved
            .requested
            .canonicalize()
            .is_ok_and(|p| p == *target)
            && self
                .directory
                .metadata()
                .is_ok_and(|m| Identity::from(&m) == self.parent_identity)
            && target
                .parent()
                .and_then(|p| p.symlink_metadata().ok())
                .is_some_and(|m| m.is_dir() && Identity::from(&m) == self.parent_identity)
            && target
                .symlink_metadata()
                .is_ok_and(|m| m.is_file() && Identity::from(&m) == self.identity)
            && target
                .file_name()
                .and_then(|n| stat_at(self.directory.as_raw_fd(), n).ok())
                == Some(self.identity)
    }

    /// Check the currently named file before each operation, also after a slow gate.
    pub fn verify(&self) -> Result<(), Error> {
        let target = &self.resolved.target;
        let changed = || Error::Changed(self.resolved.requested.clone());
        if !self.name_is_current() {
            return Err(changed());
        }
        self.door
            .authorize(self.authority, target, self.access, Some(self.identity))?;
        if self.access == Access::Write {
            self.door
                .authorize(self.authority, target, Access::Read, Some(self.identity))?;
        }
        if !self.name_is_current() {
            return Err(changed());
        }
        Ok(())
    }

    pub fn read_at_most(&mut self, max: u64) -> Result<Vec<u8>, Error> {
        self.verify()?;
        self.file.rewind()?;
        let mut bytes = Vec::new();
        (&mut self.file).take(max).read_to_end(&mut bytes)?;
        Ok(bytes)
    }

    /// Replace contents on the verified inode, never a pathname opened for a second time.
    pub fn rewrite(&mut self, contents: &[u8]) -> Result<(), Error> {
        if self.access != Access::Write {
            return Err(io::Error::from(io::ErrorKind::PermissionDenied).into());
        }
        self.verify()?;
        self.file.rewind()?;
        self.file.write_all(contents)?;
        self.file.set_len(contents.len() as u64)?;
        Ok(())
    }
}

#[cfg(unix)]
fn c_name(name: &OsStr) -> io::Result<CString> {
    CString::new(name.as_bytes())
        .map_err(|_| io::Error::new(io::ErrorKind::InvalidInput, "Path contains NUL"))
}

#[cfg(unix)]
fn open_at(dir: &File, name: &OsStr, flags: i32) -> io::Result<File> {
    let name = c_name(name)?;
    // SAFETY: name is terminated, dir is live, and this call does not create files.
    let raw = unsafe {
        libc::openat(
            dir.as_raw_fd(),
            name.as_ptr(),
            libc::O_CLOEXEC | libc::O_NOFOLLOW | flags,
        )
    };
    if raw < 0 {
        return Err(io::Error::last_os_error());
    }
    // SAFETY: openat returned a new descriptor with ownership for this call.
    Ok(unsafe { File::from_raw_fd(raw) })
}

// `st_dev` is `i32` on macOS and `u64` on Linux: the conversion is needed on one of them.
#[allow(
    clippy::useless_conversion,
    reason = "st_dev is i32 on macOS and u64 on Linux"
)]
#[cfg(unix)]
fn stat_at(dir: RawFd, name: &OsStr) -> io::Result<Identity> {
    let name = c_name(name)?;
    let mut stat = std::mem::MaybeUninit::<libc::stat>::uninit();
    // SAFETY: dir is held by the caller, name is terminated, and stat is writable.
    if unsafe {
        libc::fstatat(
            dir,
            name.as_ptr(),
            stat.as_mut_ptr(),
            libc::AT_SYMLINK_NOFOLLOW,
        )
    } != 0
    {
        return Err(io::Error::last_os_error());
    }
    // SAFETY: fstatat succeeded and initialized stat.
    let stat = unsafe { stat.assume_init() };
    Ok(Identity {
        #[cfg(target_os = "linux")]
        device: stat.st_dev,
        #[cfg(not(target_os = "linux"))]
        device: u64::try_from(stat.st_dev).map_err(io::Error::other)?,
        inode: stat.st_ino,
    })
}

#[cfg(unix)]
fn directory(path: &Path) -> io::Result<File> {
    let mut parts = path.components();
    if parts.next() != Some(Component::RootDir) {
        return Err(io::ErrorKind::InvalidInput.into());
    }
    let mut dir = fs::OpenOptions::new()
        .read(true)
        .custom_flags(libc::O_DIRECTORY | libc::O_NOFOLLOW)
        .open("/")?;
    for component in parts {
        let Component::Normal(name) = component else {
            return Err(io::ErrorKind::InvalidInput.into());
        };
        dir = open_at(&dir, name, libc::O_RDONLY | libc::O_DIRECTORY)?;
    }
    Ok(dir)
}

fn expand_home(path: &Path, home: &Path) -> PathBuf {
    path.strip_prefix("~")
        .map_or_else(|_| path.to_owned(), |tail| home.join(tail))
}

fn normalize(path: &Path) -> PathBuf {
    let mut normalized = PathBuf::new();
    for part in path.components() {
        if part == Component::ParentDir {
            normalized.pop();
        } else if part != Component::CurDir {
            normalized.push(part.as_os_str());
        }
    }
    normalized
}

pub fn real_or_missing(path: &Path) -> io::Result<PathBuf> {
    if !path.is_absolute() {
        return Err(io::ErrorKind::InvalidInput.into());
    }
    #[cfg(windows)]
    let path = windows::checked_path(path)?;
    #[cfg(windows)]
    let path = path.as_path();
    let mut current = path;
    let mut missing = Vec::new();
    loop {
        let canonical = current.canonicalize();
        #[cfg(windows)]
        let canonical = canonical.map(windows::plain_disk_path);
        match canonical {
            Ok(mut parent) => {
                // On Unix a canonical path has no dot components. Each
                // missing suffix came from file_name(), a normal component.
                for name in missing.into_iter().rev() {
                    parent.push(name);
                }
                #[cfg(windows)]
                let parent = normalize(&parent);
                return Ok(parent);
            }
            Err(error) if error.kind() == io::ErrorKind::NotFound => {
                let (Some(parent), Some(name)) = (current.parent(), current.file_name()) else {
                    return Err(error);
                };
                missing.push(name);
                current = parent;
            }
            Err(error) => return Err(error),
        }
    }
}

/// Resolve the literal portion of a configured path rule with the Vis path rules.
pub fn resolve_rule(configured: &str, base: &Path, home: &Path) -> io::Result<Rule> {
    if configured.trim().is_empty() {
        return Err(io::ErrorKind::InvalidInput.into());
    }
    #[cfg(windows)]
    let plain = windows::plain_disk_path(configured.into());
    #[cfg(windows)]
    let configured = plain.to_str().ok_or(io::ErrorKind::InvalidInput)?;
    #[cfg(windows)]
    let glob_path = configured.replace('\\', "/");
    #[cfg(windows)]
    let pattern = glob_path.as_str();
    #[cfg(unix)]
    let pattern = configured;
    let resolve = |path| {
        let path = base.join(expand_home(Path::new(path), home));
        #[cfg(unix)]
        let path = normalize(&path);
        real_or_missing(&path)
    };
    match split_glob(pattern) {
        Some((ancestor, remainder)) => {
            #[cfg(windows)]
            let ancestor = windows::rooted_glob_ancestor(&glob_path, ancestor);
            Rule::glob(resolve(ancestor)?, remainder)
        }
        None => Rule::literal(resolve(configured)?),
    }
    .map_err(io::Error::other)
}
