//! Read metadata relative to a host-pinned project directory. No host paths in errors.
use super::project_admin::{Action, Pin, Requests};
use crate::client_proof::{authority::Client, credentials::Approved, enrollment::Target};
use std::{fs::File, io, os::unix::fs::MetadataExt};
use vis_store::{Error, Result};

#[derive(PartialEq)]
struct Snapshot {
    device: u64,
    inode: u64,
    bytes: u64,
}

// Resolve the entire relative path in one kernel lookup. Never fall back to following links.
#[cfg(any(target_os = "macos", target_os = "linux"))]
fn open_metadata(root: &File, name: &str) -> Result<File> {
    use std::{
        ffi::CString,
        os::fd::{AsRawFd, FromRawFd},
    };
    let name = CString::new(name).map_err(|_| Error::Closed)?;
    #[cfg(target_os = "macos")]
    // SAFETY: root is borrowed, name is terminated and no creation mode is needed.
    let fd = unsafe {
        libc::openat(
            root.as_raw_fd(),
            name.as_ptr(),
            libc::O_EVTONLY
                | libc::O_NOFOLLOW_ANY
                | libc::O_CLOEXEC
                | libc::O_NONBLOCK
                | libc::O_NOCTTY,
        )
    };
    #[cfg(target_os = "linux")]
    // SAFETY: open_how is a zero-initializable integer record. Both pointers
    // remain valid for the syscall; the size is that of the supplied record.
    let fd = unsafe {
        let mut how: libc::open_how = std::mem::zeroed();
        how.flags = (libc::O_CLOEXEC | libc::O_PATH) as u64;
        how.resolve = libc::RESOLVE_BENEATH | libc::RESOLVE_NO_XDEV | libc::RESOLVE_NO_SYMLINKS;
        libc::syscall(
            libc::SYS_openat2,
            root.as_raw_fd(),
            name.as_ptr(),
            &how,
            size_of::<libc::open_how>(),
        ) as i32
    };
    if fd < 0 {
        return Err(Error::Closed);
    }
    // SAFETY: a successful open returned an owned descriptor.
    Ok(unsafe { File::from_raw_fd(fd) })
}

#[cfg(not(any(target_os = "macos", target_os = "linux")))]
fn open_metadata(_: &File, _: &str) -> Result<File> {
    Err(Error::Closed)
}

fn snapshot(root: &File, relative: &str) -> Result<(File, Snapshot)> {
    let file = open_metadata(root, relative)?;
    let metadata = file.metadata().map_err(|_| Error::Closed)?;
    if !metadata.is_file()
        || metadata.nlink() != 1
        || metadata.dev() != root.metadata().map_err(|_| Error::Closed)?.dev()
    {
        return Err(Error::Closed);
    }
    Ok((
        file,
        Snapshot {
            device: metadata.dev(),
            inode: metadata.ino(),
            bytes: metadata.len(),
        },
    ))
}

pub(crate) struct FileSize {
    target: Target,
    project: String,
    pin: Pin,
    root: File,
    relative: String,
    // Keep the original inode alive until publication to prevent ID reuse.
    _file: File,
    observed: Snapshot,
}

impl Requests<'_> {
    /// Resolve the host-owned root by project ID only, never by a request path.
    pub(crate) fn file_size(
        &mut self,
        client: Client<'_, impl Approved>,
        project: &str,
        pin: &Pin,
        relative: &str,
        resolve: impl FnOnce(&str) -> io::Result<File>,
    ) -> Result<FileSize> {
        if relative.contains(['\\', ':', '\0'])
            || relative
                .split('/')
                .any(|part| matches!(part, "" | "." | ".."))
        {
            return Err(Error::Closed);
        }
        let target = client.target;
        self.perform(&client, project, pin, Action::Read, || Ok(()))
            .map_err(|_| Error::Closed)?;
        let root = resolve(project).map_err(|_| Error::Closed)?;
        let (file, observed) = snapshot(&root, relative)?;
        Ok(FileSize {
            target,
            project: project.to_owned(),
            pin: pin.clone(),
            root,
            relative: relative.to_owned(),
            _file: file,
            observed,
        })
    }
}

impl FileSize {
    /// Recheck before local publication. Never hold the credential lock during I/O.
    pub(crate) fn publish(
        self,
        requests: &mut Requests<'_>,
        client: Client<'_, impl Approved>,
        send: impl FnOnce(u64),
    ) -> Result<()> {
        if self.target != client.target {
            return Err(Error::Closed);
        }
        requests
            .perform(&client, &self.project, &self.pin, Action::Read, || Ok(()))
            .map_err(|_| Error::Closed)?;
        if snapshot(&self.root, &self.relative)?.1 != self.observed {
            return Err(Error::Closed);
        }
        requests
            .perform(&client, &self.project, &self.pin, Action::Read, || {
                send(self.observed.bytes);
                Ok(())
            })
            .map_err(|_| Error::Closed)
    }
}
