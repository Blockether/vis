//! The folder of a shared project. The click of the owner on Share approves the folder
//! that the project row names then. A changed row or a replaced folder needs a restart.
use super::{Invalid, projects::Projects};
use crate::store::project_admin::{ProjectAdmin, separate};
use std::{
    collections::HashMap,
    fs::File,
    os::unix::fs::MetadataExt,
    path::{Path, PathBuf},
};
use vis_codec::lock::Lock;

#[derive(Default)]
pub(super) struct Folders {
    /// The Personal base, then the places of Vis that no shared folder may touch.
    places: Option<(PathBuf, Vec<PathBuf>)>,
    is_protected: bool,
    bound: HashMap<String, Bound>,
}

#[derive(Clone, PartialEq)]
struct Bound {
    root: String,
    object: (u64, u64),
}

/// The row must still name the folder that was bound, and the path must still lead to it.
pub(super) fn check(
    folders: &Lock<Folders>,
    project: &str,
    root: Option<&str>,
) -> vis_store::Result<()> {
    // The disk can be slow, so the lock ends before the folder opens.
    let bound = folders.lock().bound.get(project).cloned();
    let bound = bound.filter(|bound| Some(bound.root.as_str()) == root);
    let bound = bound.ok_or(vis_store::Error::Closed)?;
    let now = open(Path::new(&bound.root)).and_then(|folder| object(&folder));
    if now != Ok(bound.object) {
        return Err(vis_store::Error::Closed);
    }
    Ok(())
}

fn object(folder: &File) -> Result<(u64, u64), Invalid> {
    let data = folder.metadata().map_err(|_| Invalid)?;
    Ok((data.dev(), data.ino()))
}

/// Open a directory. One kernel lookup refuses a link anywhere in the path.
#[cfg(target_os = "macos")]
fn open(path: &Path) -> Result<File, Invalid> {
    use std::os::unix::fs::OpenOptionsExt;
    File::options()
        .read(true)
        .custom_flags(libc::O_DIRECTORY | libc::O_NOFOLLOW_ANY)
        .open(path)
        .map_err(|_| Invalid)
}

/// Open a directory. One kernel lookup refuses a link anywhere in the path.
#[cfg(target_os = "linux")]
fn open(path: &Path) -> Result<File, Invalid> {
    use std::os::{fd::FromRawFd, unix::ffi::OsStrExt};
    let name = std::ffi::CString::new(path.as_os_str().as_bytes()).map_err(|_| Invalid)?;
    // SAFETY: zero is valid for open_how. All pointers live through the call.
    let fd = unsafe {
        let mut how: libc::open_how = std::mem::zeroed();
        how.flags = (libc::O_RDONLY | libc::O_DIRECTORY | libc::O_CLOEXEC) as u64;
        how.resolve = libc::RESOLVE_NO_SYMLINKS;
        libc::syscall(
            libc::SYS_openat2,
            libc::AT_FDCWD,
            name.as_ptr(),
            &how,
            size_of::<libc::open_how>(),
        ) as i32
    };
    if fd < 0 {
        return Err(Invalid);
    }
    // SAFETY: a successful open returns a new owned descriptor.
    Ok(unsafe { File::from_raw_fd(fd) })
}

impl Projects {
    pub(super) fn place(&self, base: &Path, closed: Vec<PathBuf>) {
        self.folders.lock().places = Some((base.to_owned(), closed));
    }

    /// The store takes the base once. The caller holds the lock of `admin`.
    pub(super) async fn protect(
        &self,
        admin: &mut ProjectAdmin,
        base: &Path,
    ) -> Result<(), Invalid> {
        if self.folders.lock().is_protected {
            return Ok(());
        }
        let base = File::open(base).map_err(|_| Invalid)?;
        admin.protect_personal(base).await.map_err(|_| Invalid)?;
        self.folders.lock().is_protected = true;
        Ok(())
    }

    /// Call it before a grant. A project without a folder shares only its sessions.
    pub(super) async fn bind_folder(
        &self,
        admin: &mut ProjectAdmin,
        project: &str,
    ) -> Result<(), Invalid> {
        let id = project.to_owned();
        let root = self.store.call(move |requests| requests.shareable(&id));
        let Some(root) = root.await.map_err(|_| Invalid)? else {
            return Ok(());
        };
        let path = Path::new(&root);
        // The row must name the real place, not a link to it.
        if std::fs::canonicalize(path).map_err(|_| Invalid)? != path {
            return Err(Invalid);
        }
        let folder = open(path)?;
        let bound = Bound {
            object: object(&folder)?,
            root,
        };
        let (base, closed) = {
            let folders = self.folders.lock();
            if let Some(known) = folders.bound.get(project) {
                return (*known == bound).then_some(()).ok_or(Invalid);
            }
            folders.places.clone().ok_or(Invalid)?
        };
        for place in &closed {
            let place = std::fs::canonicalize(place).map_err(|_| Invalid)?;
            separate(&open(&place)?, &folder).map_err(|_| Invalid)?;
        }
        self.protect(admin, &base).await?;
        admin
            .bind_root(project, folder)
            .await
            .map_err(|_| Invalid)?;
        self.folders.lock().bound.insert(project.to_owned(), bound);
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    #[test]
    fn a_link_inside_the_path_never_opens() {
        let disk = std::env::temp_dir().join(format!("vis-share-open-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&disk);
        std::fs::create_dir_all(disk.join("real/inner")).unwrap();
        let disk = disk.canonicalize().unwrap();
        std::os::unix::fs::symlink(disk.join("real"), disk.join("link")).unwrap();
        let opened = ["real/inner", "link/inner", "link"].map(|at| super::open(&disk.join(at)));
        std::fs::remove_dir_all(&disk).unwrap();
        assert_eq!(opened.map(|folder| folder.is_ok()), [true, false, false]);
    }
}
