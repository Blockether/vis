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
// This private operation has no cursor: never present a partial page.
const SCAN_LIMIT: usize = 1024;
const MATCH_LIMIT: usize = 32;
const DEPTH_LIMIT: usize = 8;

#[derive(PartialEq)]
struct DirectoryStamp {
    inode: u64,
    device: u64,
    changed: (i64, i64),
}

impl DirectoryStamp {
    fn read(dir: &File) -> Result<Self> {
        let meta = dir.metadata().map_err(|_| Error::Closed)?;
        if !meta.is_dir() {
            return Err(Error::Closed);
        }
        Ok(Self {
            inode: meta.ino(),
            device: meta.dev(),
            changed: (meta.ctime(), meta.ctime_nsec()),
        })
    }

    fn verify(&self, root: &File, prefix: &str) -> Result<()> {
        if Self::read(&open_metadata(root, prefix)?)? != *self {
            return Err(Error::Closed);
        }
        Ok(())
    }
}

struct Scan {
    directories: Vec<(String, DirectoryStamp)>,
    matches: Vec<Candidate>,
}

fn scan_names(root: &File, query: &str) -> Result<Scan> {
    use vis_tools::native::{DirectoryCandidate, directory_candidates};
    let mut directories = Vec::new();
    let mut remaining = SCAN_LIMIT;
    let mut matches = Vec::new();
    let mut pending = vec![(String::new(), 0)];
    let device = root.metadata().map_err(|_| Error::Closed)?.dev();
    while let Some((prefix, depth)) = pending.pop() {
        // Reopen from the pinned root, never from a previous scan's child handle.
        let entries = if prefix.is_empty() {
            directory_candidates(root, &mut remaining).map_err(|_| Error::Closed)?
        } else {
            let child = open_metadata(root, &prefix)?;
            let stamp = DirectoryStamp::read(&child)?;
            if stamp.device != device {
                return Err(Error::Closed);
            }
            let entries =
                directory_candidates(&child, &mut remaining).map_err(|_| Error::Closed)?;
            // Discard the whole batch before using any names if the folder moved.
            stamp.verify(root, &prefix)?;
            directories.push((prefix.clone(), stamp));
            entries
        };
        for entry in entries {
            let (name, directory) = match entry {
                DirectoryCandidate::Directory(_) if query.is_empty() => continue,
                DirectoryCandidate::Directory(name) => (name, true),
                DirectoryCandidate::Regular(name) => (name, false),
            };
            if name.contains(['/', '\\', ':']) || name.chars().any(char::is_control) {
                continue;
            }
            let name = if prefix.is_empty() {
                name
            } else {
                format!("{prefix}/{name}")
            };
            if directory {
                if depth == DEPTH_LIMIT {
                    return Err(Error::Closed);
                }
                pending.push((name, depth + 1));
            } else if name.contains(query) {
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
        }
    }
    Ok(Scan {
        directories,
        matches,
    })
}

struct Candidate {
    name: String,
    _file: File,
    observed: Snapshot,
}

pub(crate) struct FileNames {
    target: Target,
    project: String,
    pin: Pin,
    scan: Scan,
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
        let mut scan = scan_names(self.root(project)?, query)?;
        scan.matches.sort_unstable_by(|a, b| a.name.cmp(&b.name));
        Ok(FileNames {
            target: client.target,
            project: project.to_owned(),
            pin: pin.clone(),
            scan,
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
        for (prefix, stamp) in &self.scan.directories {
            stamp.verify(root, prefix)?;
        }
        for row in &self.scan.matches {
            if snapshot(root, &row.name)?.1 != row.observed {
                return Err(Error::Closed);
            }
        }
        requests
            .perform(&client, &self.project, &self.pin, Action::Read, || {
                send(self.scan.matches.into_iter().map(|row| row.name).collect());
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
