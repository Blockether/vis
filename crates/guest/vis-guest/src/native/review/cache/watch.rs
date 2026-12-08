//! Watch a verified package tree for changes after its stamp.
//!
//! A quiet watch lets a warm admission skip the metadata walk. macOS can
//! report an attribute event for an unchanged executable. Check its stamp.
//! Other events, queue overflow and read errors require a full metadata check.
//! A macOS file event stream is not used: it does not report a write through
//! an open descriptor before the descriptor closes, and the kernel merges
//! repeated events for one file. A vnode event on each entry reports each
//! write, attribute change, link, rename and removal at once.

use super::Entry;
use std::{
    path::PathBuf,
    sync::atomic::{AtomicUsize, Ordering},
};

/// Watched entries of all packages in this process.
static WATCHED: AtomicUsize = AtomicUsize::new(0);
/// Descriptors kept free for sockets, the store and workers.
const RESERVE: usize = 1024;

#[derive(Debug)]
struct Budget(usize);

impl Budget {
    fn take(count: usize, limit: usize) -> Option<Self> {
        let allowed = limit.checked_sub(RESERVE)? / 2;
        WATCHED
            .try_update(Ordering::AcqRel, Ordering::Acquire, |used| {
                used.checked_add(count).filter(|total| *total <= allowed)
            })
            .ok()?;
        Some(Self(count))
    }
}

impl Drop for Budget {
    fn drop(&mut self) {
        WATCHED.fetch_sub(self.0, Ordering::AcqRel);
    }
}

pub(super) use platform::Watch;

#[cfg(target_os = "macos")]
mod platform {
    use super::{Budget, Entry, PathBuf};
    use std::{
        fs::{File, OpenOptions},
        os::{
            fd::{AsRawFd, FromRawFd, OwnedFd},
            unix::fs::OpenOptionsExt,
        },
        path::Path,
    };

    const EVENTS: u32 = libc::NOTE_WRITE
        | libc::NOTE_EXTEND
        | libc::NOTE_ATTRIB
        | libc::NOTE_DELETE
        | libc::NOTE_RENAME
        | libc::NOTE_LINK
        | libc::NOTE_REVOKE;
    /// macOS refuses a soft descriptor limit above `OPEN_MAX` for some callers.
    const OPEN_MAX: u64 = 10_240;

    #[derive(Debug)]
    pub(in super::super) struct Watch {
        queue: OwnedFd,
        entries: Vec<File>,
        _budget: Budget,
    }

    fn descriptor_limit(need: usize) -> usize {
        let mut limit = libc::rlimit {
            rlim_cur: 0,
            rlim_max: 0,
        };
        // SAFETY: The pointer refers to a writable rlimit value.
        if unsafe { libc::getrlimit(libc::RLIMIT_NOFILE, &raw mut limit) } != 0 {
            return 0;
        }
        let want = u64::try_from(need.saturating_mul(2).saturating_add(super::RESERVE * 2))
            .unwrap_or(u64::MAX)
            .min(limit.rlim_max)
            .min(OPEN_MAX);
        if limit.rlim_cur < want {
            let raised = libc::rlimit {
                rlim_cur: want,
                rlim_max: limit.rlim_max,
            };
            // SAFETY: The pointer refers to a valid rlimit value. A refusal keeps the old limit.
            if unsafe { libc::setrlimit(libc::RLIMIT_NOFILE, &raw const raised) } == 0 {
                limit.rlim_cur = want;
            }
        }
        usize::try_from(limit.rlim_cur).unwrap_or(usize::MAX)
    }

    /// Open one entry for events only and add its watch. A change before the
    /// watch started is in the stamp, not in the queue.
    fn watch_entry(queue: &OwnedFd, index: usize, path: &Path, stamp: &Entry) -> Option<File> {
        let file = OpenOptions::new()
            .read(true)
            .custom_flags(libc::O_EVTONLY | libc::O_NOFOLLOW)
            .open(path)
            .ok()?;
        let change = libc::kevent {
            ident: usize::try_from(file.as_raw_fd()).ok()?,
            filter: libc::EVFILT_VNODE,
            flags: libc::EV_ADD | libc::EV_CLEAR,
            fflags: EVENTS,
            data: 0,
            udata: std::ptr::without_provenance_mut(index),
        };
        // SAFETY: The change list has one valid entry. The event list is empty.
        let added = unsafe {
            libc::kevent(
                queue.as_raw_fd(),
                &raw const change,
                1,
                std::ptr::null_mut(),
                0,
                std::ptr::null(),
            )
        };
        (added == 0 && Entry::from(&file.metadata().ok()?) == *stamp).then_some(file)
    }

    impl Watch {
        /// Watch each recorded entry. Return `None` if an entry no longer has
        /// its recorded stamp after its watch starts.
        pub(in super::super) fn arm(entries: &[(PathBuf, Entry)]) -> Option<Self> {
            let budget = Budget::take(entries.len(), descriptor_limit(entries.len()))?;
            // SAFETY: kqueue has no pointer arguments. A negative result is an error.
            let queue = unsafe { libc::kqueue() };
            if queue < 0 {
                return None;
            }
            // SAFETY: kqueue returned a new descriptor that nothing else owns.
            let queue = unsafe { OwnedFd::from_raw_fd(queue) };
            let files = entries
                .iter()
                .enumerate()
                .map(|(index, (path, stamp))| watch_entry(&queue, index, path, stamp))
                .collect::<Option<Vec<_>>>()?;
            let watch = Self {
                queue,
                entries: files,
                _budget: budget,
            };
            watch.quiet(entries).then_some(watch)
        }

        /// True if no entry changed since the watch started.
        pub(in super::super) fn quiet(&self, stamps: &[(PathBuf, Entry)]) -> bool {
            let mut event = libc::kevent {
                ident: 0,
                filter: 0,
                flags: 0,
                fflags: 0,
                data: 0,
                udata: std::ptr::null_mut(),
            };
            let now = libc::timespec {
                tv_sec: 0,
                tv_nsec: 0,
            };
            // On macOS, executing a file can send NOTE_ATTRIB with its complete
            // stamp unchanged. Drain those events before declaring the tree quiet.
            for _ in 0..=self.entries.len() {
                // SAFETY: The event list holds one entry. The zero timeout never blocks.
                let count = unsafe {
                    libc::kevent(
                        self.queue.as_raw_fd(),
                        std::ptr::null(),
                        0,
                        &raw mut event,
                        1,
                        &raw const now,
                    )
                };
                match count {
                    0 => return true,
                    1 if self.unchanged_attributes(event, stamps) => (),
                    _ => return false,
                }
            }
            false
        }

        fn unchanged_attributes(&self, event: libc::kevent, stamps: &[(PathBuf, Entry)]) -> bool {
            if event.filter != libc::EVFILT_VNODE
                || event.fflags != libc::NOTE_ATTRIB
                || event.flags & !(libc::EV_ADD | libc::EV_CLEAR) != 0
            {
                return false;
            }
            let index = event.udata.addr();
            let Some((file, (_, expected))) = self.entries.get(index).zip(stamps.get(index)) else {
                return false;
            };
            usize::try_from(file.as_raw_fd()) == Ok(event.ident)
                && file
                    .metadata()
                    .is_ok_and(|meta| Entry::from(&meta) == *expected)
        }
    }
}

#[cfg(all(test, target_os = "macos"))]
mod tests {
    use super::*;
    use crate::native::process::PrivateDir;
    use std::{fs, os::unix::fs::PermissionsExt, process::Command};

    #[test]
    fn executing_a_watched_file_does_not_discard_its_review() {
        let home = PrivateDir::make(&std::env::temp_dir()).unwrap();
        let path = home.path().canonicalize().unwrap().join("entry");
        fs::write(&path, "#!/bin/sh\nexit 0\n").unwrap();
        fs::set_permissions(&path, fs::Permissions::from_mode(0o700)).unwrap();
        let stamp = Entry::from(&fs::metadata(&path).unwrap());
        let entries = [(path.clone(), stamp)];
        let watch = Watch::arm(&entries).unwrap();
        assert!(Command::new(&path).status().unwrap().success());
        assert!(
            watch.quiet(&entries),
            "executing unchanged bytes discarded a valid review"
        );
        fs::set_permissions(&path, fs::Permissions::from_mode(0o600)).unwrap();
        assert!(
            !watch.quiet(&entries),
            "a mode change must be checked again"
        );
    }
}

#[cfg(target_os = "linux")]
mod platform {
    use super::{Budget, Entry, PathBuf};
    use rustix::{
        fd::OwnedFd,
        fs::inotify::{self, CreateFlags, WatchFlags},
        io::Errno,
    };
    use std::path::Path;

    /// Inotify watches are a per-user resource. Keep most of them for other programs.
    const WATCH_LIMIT: usize = 16_384;

    #[derive(Debug)]
    pub(in super::super) struct Watch {
        queue: OwnedFd,
        _budget: Budget,
    }

    /// Add the watch of one inode, then check that it still has its stamp.
    fn watch_entry(queue: &OwnedFd, path: &Path, stamp: &Entry, events: WatchFlags) -> bool {
        inotify::add_watch(queue, path, events).is_ok()
            && std::fs::symlink_metadata(path).is_ok_and(|meta| Entry::from(&meta) == *stamp)
    }

    impl Watch {
        /// Watch each recorded inode. A directory watch also reports names that
        /// change in it. Return `None` if an entry no longer has its recorded
        /// stamp after its watch starts.
        pub(in super::super) fn arm(entries: &[(PathBuf, Entry)]) -> Option<Self> {
            let budget = Budget::take(entries.len(), WATCH_LIMIT)?;
            let queue = inotify::init(CreateFlags::CLOEXEC | CreateFlags::NONBLOCK).ok()?;
            let events = WatchFlags::MODIFY
                | WatchFlags::ATTRIB
                | WatchFlags::CLOSE_WRITE
                | WatchFlags::CREATE
                | WatchFlags::DELETE
                | WatchFlags::DELETE_SELF
                | WatchFlags::MOVE_SELF
                | WatchFlags::MOVED_FROM
                | WatchFlags::MOVED_TO
                | WatchFlags::DONT_FOLLOW;
            // The parent watch starts before each child is checked.
            entries
                .iter()
                .all(|(path, stamp)| watch_entry(&queue, path, stamp, events))
                .then_some(())?;
            let watch = Self {
                queue,
                _budget: budget,
            };
            watch.quiet(entries).then_some(watch)
        }

        /// True if no entry changed and the event queue did not overflow.
        pub(in super::super) fn quiet(&self, _stamps: &[(PathBuf, Entry)]) -> bool {
            let mut buffer = [0_u8; 256];
            matches!(
                rustix::io::read(&self.queue, &mut buffer),
                Err(Errno::AGAIN)
            )
        }
    }
}
