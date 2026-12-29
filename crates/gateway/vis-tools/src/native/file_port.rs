use crate::{Access, Caller, EditFile, Error, Files, PathGrant, Policy, Random};
#[cfg(unix)]
use rustix::{
    fd::OwnedFd,
    fs::{self, AtFlags, FileType, Mode, OFlags, Stat},
    io::Errno,
};
use std::{
    fmt,
    fs::File,
    io::{Read, Seek, Write},
    path::Path,
    sync::Mutex,
};
use vis_contract::runtime::FileErrorKind;

#[cfg(unix)]
use std::{ffi::OsStr, path::Component};

#[cfg(windows)]
use super::file_windows as win;

static EDIT_LOCKS: [Mutex<()>; 64] = [const { Mutex::new(()) }; 64];

pub struct NativeFiles<'a> {
    policy: &'a dyn Policy,
    random: &'a dyn Random,
}
impl fmt::Debug for NativeFiles<'_> {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.debug_struct("NativeFiles").finish_non_exhaustive()
    }
}

impl<'a> NativeFiles<'a> {
    pub fn new(policy: &'a dyn Policy, random: &'a dyn Random) -> Self {
        Self { policy, random }
    }
}

#[cfg(unix)]
pub(super) fn path_error(error: Errno, shown: &str) -> Error {
    match error {
        Errno::NOENT => Error::file(
            FileErrorKind::FileNotFoundError,
            format!("[Errno 2] No such file or directory: '{shown}'"),
        ),
        Errno::ISDIR => Error::file(
            FileErrorKind::IsADirectoryError,
            format!("[Errno 21] Is a directory: '{shown}'"),
        ),
        Errno::NOTDIR => Error::file(
            FileErrorKind::NotADirectoryError,
            format!("[Errno 20] Not a directory: '{shown}'"),
        ),
        Errno::ACCESS | Errno::PERM => Error::file(
            FileErrorKind::PermissionError,
            format!("[Errno 13] Permission denied: '{shown}'"),
        ),
        Errno::INVAL | Errno::NAMETOOLONG => Error::file(
            FileErrorKind::ValueError,
            format!("Invalid path: '{shown}'"),
        ),
        _ => Error::file(FileErrorKind::OSError, format!("{shown}: {error}")),
    }
}

#[cfg(unix)]
pub(super) fn identity(stat: &Stat) -> (u64, u64) {
    (stat.st_dev as _, stat.st_ino as _)
}

#[cfg(unix)]
const DIR: OFlags = OFlags::RDONLY
    .union(OFlags::DIRECTORY)
    .union(OFlags::NOFOLLOW)
    .union(OFlags::CLOEXEC);

#[cfg(unix)]
pub(super) fn open_dir(path: &Path) -> rustix::io::Result<OwnedFd> {
    let mut parts = path.components();
    if parts.next() != Some(Component::RootDir) {
        return Err(Errno::INVAL);
    }
    // Refuse links in every component with a single lookup when the kernel
    // supports it. Keep the descriptor walk for other systems and long paths.
    #[cfg(any(all(target_os = "macos", target_arch = "aarch64"), target_os = "linux"))]
    if parts
        .clone()
        .all(|part| matches!(part, Component::Normal(_)))
    {
        #[cfg(all(target_os = "macos", target_arch = "aarch64"))]
        let direct = fs::open(
            path,
            DIR.difference(OFlags::NOFOLLOW) | OFlags::NOFOLLOW_ANY,
            Mode::empty(),
        );
        #[cfg(target_os = "linux")]
        let direct = fs::openat2(
            fs::CWD,
            path,
            DIR,
            Mode::empty(),
            fs::ResolveFlags::NO_SYMLINKS,
        );
        if let Ok(fd) = direct {
            return Ok(fd);
        }
    }
    let mut fd = fs::open("/", DIR, Mode::empty())?;
    for component in parts {
        let Component::Normal(name) = component else {
            return Err(Errno::INVAL);
        };
        fd = fs::openat(&fd, name, DIR, Mode::empty())?;
    }
    Ok(fd)
}

#[cfg(unix)]
struct Opened {
    parent: OwnedFd,
    parent_id: (u64, u64),
    file: File,
    stat: Stat,
}

#[cfg(unix)]
fn file_name(path: &Path) -> rustix::io::Result<(&Path, &OsStr)> {
    path.parent().zip(path.file_name()).ok_or(Errno::ISDIR)
}

#[cfg(unix)]
fn open_file(path: &Path, write: bool) -> rustix::io::Result<Opened> {
    let (parent, name) = file_name(path)?;
    let parent = open_dir(parent)?;
    let parent_id = identity(&fs::fstat(&parent)?);
    let named = fs::statat(&parent, name, AtFlags::SYMLINK_NOFOLLOW)?;
    match FileType::from_raw_mode(named.st_mode) {
        FileType::RegularFile => {}
        FileType::Directory => return Err(Errno::ISDIR),
        _ => return Err(Errno::OPNOTSUPP),
    }
    let access = if write { OFlags::RDWR } else { OFlags::RDONLY };
    let fd = fs::openat(
        &parent,
        name,
        access | OFlags::NOFOLLOW | OFlags::NONBLOCK | OFlags::CLOEXEC,
        Mode::empty(),
    )?;
    let stat = fs::fstat(&fd)?;
    if identity(&stat) != identity(&named) {
        return Err(Errno::STALE);
    }
    Ok(Opened {
        parent,
        parent_id,
        file: fd.into(),
        stat,
    })
}

#[cfg(unix)]
impl Opened {
    fn verify(&self, path: &PathGrant) -> Result<(), Error> {
        let named = || {
            let (parent, name) = file_name(Path::new(&path.path))?;
            let current = open_dir(parent)?;
            let named = fs::statat(&current, name, AtFlags::SYMLINK_NOFOLLOW)?;
            Ok::<_, Errno>(
                identity(&fs::fstat(&current)?) == self.parent_id
                    && identity(&named) == identity(&self.stat),
            )
        };
        if named() == Ok(true) {
            Ok(())
        } else {
            Err(Error::changed(&path.display))
        }
    }
}

/// Open a regular file for reading. Reject links in every path component.
pub fn open_regular(path: &Path) -> std::io::Result<File> {
    Ok(open_file(path, false)?.file)
}

fn live(
    policy: &dyn Policy,
    caller: &Caller,
    grant: &PathGrant,
    access: Access,
) -> Result<(), Error> {
    let active = policy.path(caller, access, &grant.path)?;
    if active.path == grant.path {
        Ok(())
    } else {
        Err(Error::changed(&grant.display))
    }
}

#[cfg(unix)]
fn open(grant: &PathGrant, write: bool) -> Result<Opened, Error> {
    open_file(Path::new(&grant.path), write).map_err(|error| match error {
        Errno::OPNOTSUPP => Error::file(FileErrorKind::ValueError, "Give a regular file path."),
        Errno::STALE => Error::changed(&grant.display),
        _ => path_error(error, &grant.path),
    })
}

#[cfg(windows)]
struct Opened {
    parent: win::Directory,
    file: File,
    id: win::Identity,
    size: u64,
}

#[cfg(windows)]
impl Opened {
    fn verify(&self, path: &PathGrant) -> Result<(), Error> {
        let named = open_file(Path::new(&path.path), false);
        if named.is_ok_and(|open| open.parent.id == self.parent.id && open.id == self.id) {
            Ok(())
        } else {
            Err(Error::changed(&path.display))
        }
    }
}

#[cfg(windows)]
fn file_name(path: &Path) -> std::io::Result<(&Path, &std::ffi::OsStr)> {
    path.parent()
        .zip(path.file_name())
        .ok_or_else(|| std::io::ErrorKind::IsADirectory.into())
}

#[cfg(windows)]
fn open_file(path: &Path, write: bool) -> std::io::Result<Opened> {
    let (parent, _) = file_name(path)?;
    let parent = win::open_dir(parent)?;
    let (file, id, size) = win::open_regular(path, write)?;
    Ok(Opened {
        parent,
        file,
        id,
        size,
    })
}

#[cfg(windows)]
fn open(grant: &PathGrant, write: bool) -> Result<Opened, Error> {
    open_file(Path::new(&grant.path), write).map_err(|error| win::path_error(error, &grant.path))
}

fn io_error(error: std::io::Error, path: &str) -> Error {
    Error::file(FileErrorKind::OSError, format!("{path}: {error}"))
}

impl Opened {
    fn initial_size(&self) -> u64 {
        #[cfg(unix)]
        let size = self.stat.st_size.max(0) as u64;
        #[cfg(windows)]
        let size = self.size;
        size
    }

    fn read_limited(&mut self, max: usize, path: &str) -> Result<Vec<u8>, Error> {
        // Leave space to probe EOF. The size from open is only a hint.
        let hint = usize::try_from(self.initial_size()).unwrap_or(usize::MAX);
        let mut bytes = Vec::with_capacity(max.min(hint.saturating_add(1)));
        (&mut self.file)
            .take(max as u64)
            .read_to_end(&mut bytes)
            .map_err(|e| io_error(e, path))?;
        Ok(bytes)
    }
}

impl Files for NativeFiles<'_> {
    fn read(&self, caller: &Caller, grant: &PathGrant, max: usize) -> Result<Vec<u8>, Error> {
        live(self.policy, caller, grant, Access::Read)?;
        let mut open = open(grant, false)?;
        let data = open.read_limited(max.saturating_add(1), &grant.display)?;
        open.verify(grant)?;
        live(self.policy, caller, grant, Access::Read)?;
        Ok(data)
    }

    fn attachment(
        &self,
        caller: &Caller,
        grant: &PathGrant,
        max: usize,
    ) -> Result<(Vec<u8>, u64), Error> {
        live(self.policy, caller, grant, Access::Read)?;
        let mut open = open(grant, false)?;
        let initial_size = open.initial_size();
        let read = if initial_size > max as u64 {
            16388
        } else {
            max.saturating_add(1)
        };
        let mut body = open.read_limited(read, &grant.display)?;
        let is_prefix = initial_size > max as u64 || body.len() > max;
        let actual_size = if is_prefix {
            body.truncate(16388);
            #[cfg(windows)]
            let size = open
                .file
                .metadata()
                .map_err(|e| win::path_error(e, &grant.path))?
                .len();
            #[cfg(unix)]
            let size = fs::fstat(&open.file)
                .map_err(|e| path_error(e, &grant.path))?
                .st_size
                .max(0) as u64;
            size
        } else {
            body.len() as u64
        };
        open.verify(grant)?;
        live(self.policy, caller, grant, Access::Read)?;
        if is_prefix && actual_size <= max as u64 {
            return Err(Error::changed(&grant.display));
        }
        Ok((body, actual_size))
    }

    fn open_edit(
        &self,
        caller: &Caller,
        grant: &PathGrant,
        max: usize,
    ) -> Result<Box<dyn EditFile + '_>, Error> {
        live(self.policy, caller, grant, Access::Read)?;
        live(self.policy, caller, grant, Access::Write)?;
        let mut opened = open(grant, true)?;
        let before = opened.read_limited(max.saturating_add(1), &grant.display)?;
        opened.verify(grant)?;
        live(self.policy, caller, grant, Access::Read)?;
        live(self.policy, caller, grant, Access::Write)?;
        Ok(Box::new(Edit {
            opened,
            before,
            random: self.random,
        }))
    }
}

struct Edit<'a> {
    opened: Opened,
    before: Vec<u8>,
    random: &'a dyn Random,
}

impl Edit<'_> {
    fn verify(
        &self,
        policy: &dyn Policy,
        caller: &Caller,
        grant: &PathGrant,
        scratch: &mut Vec<u8>,
    ) -> Result<(), Error> {
        self.opened.verify(grant)?;
        live(policy, caller, grant, Access::Read)?;
        live(policy, caller, grant, Access::Write)?;
        let mut file = &self.opened.file;
        file.rewind().map_err(|e| io_error(e, &grant.display))?;
        scratch.clear();
        file.take((self.before.len() + 1) as u64)
            .read_to_end(scratch)
            .map_err(|e| io_error(e, &grant.display))?;
        if *scratch != self.before {
            return Err(Error::changed(&grant.display));
        }
        self.opened.verify(grant)
    }
}

#[cfg(unix)]
struct Temp<'a> {
    parent: &'a OwnedFd,
    name: &'a str,
    id: (u64, u64),
    renamed: bool,
}
#[cfg(unix)]
impl Temp<'_> {
    fn owned(&self) -> bool {
        fs::statat(self.parent, self.name, AtFlags::SYMLINK_NOFOLLOW)
            .is_ok_and(|s| identity(&s) == self.id)
    }
}
#[cfg(unix)]
impl Drop for Temp<'_> {
    fn drop(&mut self) {
        if !self.renamed && self.owned() {
            let _ = fs::unlinkat(self.parent, self.name, AtFlags::empty());
        }
    }
}

impl EditFile for Edit<'_> {
    fn bytes(&self) -> &[u8] {
        &self.before
    }

    fn commit(
        self: Box<Self>,
        policy: &dyn Policy,
        caller: &Caller,
        grant: &PathGrant,
        replacement: &[u8],
    ) -> Result<(), Error> {
        #[cfg(unix)]
        let (device, inode) = identity(&self.opened.stat);
        #[cfg(windows)]
        let (device, inode) = self.opened.id;
        // Both comparisons must reach EOF. One extra byte detects growth.
        let mut scratch = Vec::with_capacity(self.before.len() + 1);
        let _lock = EDIT_LOCKS[((device ^ inode) as usize) % EDIT_LOCKS.len()]
            .lock()
            .map_err(|_| Error::tool("File edit lock is not available."))?;
        self.verify(policy, caller, grant, &mut scratch)?;
        #[cfg(windows)]
        use win::path_error;
        let (parent, _name) =
            file_name(Path::new(&grant.path)).map_err(|e| path_error(e, &grant.path))?;
        let uuid = self
            .random
            .uuid()
            .ok_or_else(|| Error::tool("The host could not make a temporary file name."))?;
        let leaf = format!(".vis-edit-{uuid}.tmp");
        let temp_path = parent.join(&leaf);
        let parent_name = parent
            .to_str()
            .ok_or_else(|| Error::changed(&grant.display))?;
        let temp_name = temp_path
            .to_str()
            .ok_or_else(|| Error::changed(&grant.display))?;
        let allowed = |path| {
            policy
                .path(caller, Access::Write, path)
                .is_ok_and(|permit| permit.path == path)
        };
        if !allowed(parent_name) || !allowed(temp_name) {
            return Err(Error::file(
                FileErrorKind::PermissionError,
                "edit: atomic replacement requires directory write access",
            ));
        }
        #[cfg(windows)]
        {
            let (mut out, guard) =
                win::Temp::create(&temp_path).map_err(|e| path_error(e, &grant.path))?;
            out.write_all(replacement)
                .map_err(|e| io_error(e, &grant.display))?;
            drop(out);
            self.verify(policy, caller, grant, &mut scratch)?;
            if !guard.owned() || !allowed(parent_name) || !allowed(temp_name) {
                return Err(Error::changed(&grant.display));
            }
            drop(self.opened.file);
            std::fs::rename(&temp_path, &grant.path).map_err(|e| path_error(e, &grant.path))?;
        }
        #[cfg(unix)]
        {
            let safe_parent = &self.opened.parent;
            let flags =
                OFlags::WRONLY | OFlags::CREATE | OFlags::EXCL | OFlags::NOFOLLOW | OFlags::CLOEXEC;
            let fd = fs::openat(safe_parent, leaf.as_str(), flags, Mode::RUSR | Mode::WUSR)
                .map_err(|e| path_error(e, &grant.path))?;
            let id = identity(&fs::fstat(&fd).map_err(|e| path_error(e, &grant.path))?);
            let mut guard = Temp {
                parent: safe_parent,
                name: &leaf,
                id,
                renamed: false,
            };
            let mut out: File = fd.into();
            out.write_all(replacement)
                .map_err(|e| io_error(e, &grant.display))?;
            fs::fchmod(&out, Mode::from_raw_mode(self.opened.stat.st_mode & 0o7777))
                .map_err(|e| path_error(e, &grant.path))?;
            self.verify(policy, caller, grant, &mut scratch)?;
            if !guard.owned() || !allowed(parent_name) || !allowed(temp_name) {
                return Err(Error::changed(&grant.display));
            }
            fs::renameat(safe_parent, leaf.as_str(), safe_parent, _name)
                .map_err(|e| path_error(e, &grant.path))?;
            guard.renamed = true;
        }
        Ok(())
    }
}

#[cfg(unix)]
#[test]
fn directory_walk_rejects_parent_steps_and_links_at_any_depth() {
    use std::os::unix::fs::symlink;
    let temp = std::env::temp_dir().canonicalize().unwrap().join(format!(
        "vis-dir-{}-{}",
        std::process::id(),
        std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .unwrap()
            .as_nanos()
    ));
    std::fs::create_dir_all(temp.join("real/nested")).unwrap();
    symlink("real", temp.join("link")).unwrap();
    assert!(open_dir(&temp.join("real/nested")).is_ok());
    assert!(open_dir(&temp.join("link/nested")).is_err());
    assert!(open_dir(&temp.join("link")).is_err());
    assert!(open_dir(&temp.join("real/../real")).is_err());
    assert!(open_dir(Path::new(".")).is_err());
    std::fs::remove_dir_all(temp).unwrap();
}

#[cfg(unix)]
#[test]
fn edit_rechecks_bytes_after_preparing_the_replacement() {
    use crate::tests::{Ids, caller};
    use std::fs;

    struct Local;
    impl Policy for Local {
        fn admit(&self, _: &Caller) -> Result<(), Error> {
            Ok(())
        }
        fn path(&self, _: &Caller, _: Access, requested: &str) -> Result<PathGrant, Error> {
            Ok(PathGrant {
                path: requested.into(),
                display: requested.into(),
            })
        }
    }

    // The host asks for a temporary name between the two comparisons.
    struct Race<'a>(&'a Path, &'a [u8]);
    impl Random for Race<'_> {
        fn fill(&self, bytes: &mut [u8]) -> bool {
            fs::write(self.0, self.1).unwrap();
            Ids::default().fill(bytes)
        }
    }

    let dir = std::env::temp_dir().canonicalize().unwrap().join(format!(
        "vis-verify-{}-{}",
        std::process::id(),
        std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .unwrap()
            .as_nanos()
    ));
    fs::create_dir(&dir).unwrap();
    let file = dir.join("a");
    let caller = caller("native");
    let grant = Local
        .path(&caller, Access::Write, file.to_str().unwrap())
        .unwrap();
    for changed in [b"abc!".as_slice(), b"abd", b"ab", b""] {
        fs::write(&file, b"abc").unwrap();
        let race = Race(&file, changed);
        let files = NativeFiles::new(&Local, &race);
        let edit = files.open_edit(&caller, &grant, 16).unwrap();
        assert_eq!(
            edit.commit(&Local, &caller, &grant, b"replacement")
                .unwrap_err(),
            Error::changed(&grant.display)
        );
        assert_eq!(fs::read(&file).unwrap(), changed);
        assert_eq!(fs::read_dir(&dir).unwrap().count(), 1);
    }
    fs::remove_dir_all(dir).unwrap();
}
