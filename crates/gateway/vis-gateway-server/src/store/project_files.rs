//! Read metadata relative to a host-pinned project directory. No host paths in errors.
use super::{Action, Pin, ProjectAdmin, Requests, StoreError, StoreResult};
use crate::client_proof::{authority::Client, credentials::Approved, enrollment::Target};
use std::{collections::hash_map::Entry, fs::File, os::unix::fs::MetadataExt};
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
    relative: String,
    // Keep the original inode alive until publication to prevent ID reuse.
    _file: File,
    observed: Snapshot,
}

impl ProjectAdmin {
    /// Only the operator supplies a pre-approved directory handle, before any
    /// grants. Never attach a different directory to existing rights.
    pub(crate) async fn bind_root(&mut self, project: &str, directory: File) -> StoreResult<()> {
        if !vis_codec::id::is_uuid(project)
            || project.bytes().any(|b| b.is_ascii_uppercase())
            || !directory.metadata().is_ok_and(|m| m.is_dir())
        {
            return Err(StoreError::Failed);
        }
        let project = project.to_owned();
        self.store
            .call(move |worker| {
                let hosted = worker.hosted.as_mut().ok_or(Error::Closed)?;
                let Entry::Vacant(slot) = hosted.roots.entry(project) else {
                    return Err(Error::Closed);
                };
                slot.insert(Some(directory));
                Ok(())
            })
            .await
    }

    /// Detach metadata access without changing independent session grants.
    pub(crate) async fn detach_root(&mut self, project: &str) -> StoreResult<()> {
        let project = project.to_ascii_lowercase();
        self.store
            .call(move |worker| {
                let hosted = worker.hosted.as_mut().ok_or(Error::Closed)?;
                *hosted.roots.get_mut(&project).ok_or(Error::Closed)? = None;
                Ok(())
            })
            .await
    }
}

impl Requests<'_> {
    fn root(&self, project: &str) -> Result<&File> {
        self.0
            .hosted
            .as_ref()
            .and_then(|host| host.roots.get(project))
            .and_then(Option::as_ref)
            .ok_or(Error::Closed)
    }

    pub(crate) fn file_size(
        &mut self,
        client: Client<'_, impl Approved>,
        project: &str,
        pin: &Pin,
        relative: &str,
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
        let (file, observed) = snapshot(self.root(project)?, relative)?;
        Ok(FileSize {
            target,
            project: project.to_owned(),
            pin: pin.clone(),
            relative: relative.to_owned(),
            _file: file,
            observed,
        })
    }
}

// Bound the scan and the number of descriptors held by an unpublished response.
// This private root-only operation has no cursor: never present a partial page.
const SCAN_LIMIT: usize = 1024;
const MATCH_LIMIT: usize = 32;

struct Candidate {
    name: String,
    _file: File,
    observed: Snapshot,
}

pub(crate) struct FileNames {
    target: Target,
    project: String,
    pin: Pin,
    matches: Vec<Candidate>,
}

impl Requests<'_> {
    pub(crate) fn file_names(
        &mut self,
        client: Client<'_, impl Approved>,
        project: &str,
        pin: &Pin,
        query: &str,
    ) -> Result<FileNames> {
        self.perform(&client, project, pin, Action::Read, || Ok(()))
            .map_err(|_| Error::Closed)?;
        let root = self.root(project)?;
        let mut matches = Vec::new();
        let names = vis_tools::native::regular_file_candidates(root, SCAN_LIMIT)
            .map_err(|_| Error::Closed)?;
        for name in names {
            if !name.contains(query)
                || name.contains(['/', '\\', ':'])
                || name.chars().any(char::is_control)
            {
                continue;
            }
            if matches.len() == MATCH_LIMIT {
                return Err(Error::Closed);
            }
            let (file, observed) = snapshot(root, &name)?;
            matches.push(Candidate {
                name,
                _file: file,
                observed,
            });
        }
        matches.sort_unstable_by(|a, b| a.name.cmp(&b.name));
        Ok(FileNames {
            target: client.target,
            project: project.to_owned(),
            pin: pin.clone(),
            matches,
        })
    }
}

impl FileNames {
    /// No reusable names or counts leave the worker before the final live check.
    pub(crate) fn publish(
        self,
        requests: &mut Requests<'_>,
        client: Client<'_, impl Approved>,
        send: impl FnOnce(Vec<String>),
    ) -> Result<()> {
        if self.target != client.target {
            return Err(Error::Closed);
        }
        requests
            .perform(&client, &self.project, &self.pin, Action::Read, || Ok(()))
            .map_err(|_| Error::Closed)?;
        let root = requests.root(&self.project)?;
        for row in &self.matches {
            if snapshot(root, &row.name)?.1 != row.observed {
                return Err(Error::Closed);
            }
        }
        requests
            .perform(&client, &self.project, &self.pin, Action::Read, || {
                send(self.matches.into_iter().map(|row| row.name).collect());
                Ok(())
            })
            .map_err(|_| Error::Closed)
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
        if snapshot(requests.root(&self.project)?, &self.relative)?.1 != self.observed {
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
