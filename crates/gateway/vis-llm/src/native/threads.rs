//! Short-lived Messages cursors. This is separate from credentials and replay rows.
use crate::native::credentials::{random_tag, write_at};
use crate::{ThreadCursor, ThreadCursors};
use std::{
    fs::{self, File},
    io::Read,
    path::{Path, PathBuf},
    time::{Duration, Instant},
};
use vis_codec::{json, lock::Lock};

const MAX_BYTES: u64 = 4096;
const PRUNE: Duration = Duration::from_secs(300);

pub(crate) struct ThreadFiles {
    directory: PathBuf,
    last_prune: Lock<Option<Instant>>,
}

impl ThreadFiles {
    pub(crate) fn new(home: &Path) -> Self {
        Self {
            directory: home.join("provider-threads"),
            last_prune: Lock::new(None),
        }
    }

    fn path(&self, session: &str) -> Option<PathBuf> {
        self.accepts(session).then(|| self.directory.join(session))
    }

    fn prune(&self) {
        {
            let mut last = self.last_prune.lock();
            if last.is_some_and(|time| time.elapsed() < PRUNE) {
                return;
            }
            *last = Some(Instant::now());
        }
        if let Ok(files) = fs::read_dir(&self.directory) {
            for file in files.flatten() {
                let stale = file.metadata().is_ok_and(|meta| {
                    meta.is_file()
                        && meta
                            .modified()
                            .is_ok_and(|t| t.elapsed().is_ok_and(|age| age >= PRUNE))
                });
                if stale {
                    let _ = fs::remove_file(file.path());
                }
            }
        }
    }
}

impl ThreadCursors for ThreadFiles {
    fn accepts(&self, session: &str) -> bool {
        // A cursor key is a session UUID, or `session@account` with two UUIDs.
        // Never a path or a route name.
        match session.split_once('@') {
            Some((session, account)) => {
                vis_codec::id::is_uuid(session) && vis_codec::id::is_uuid(account)
            }
            None => vis_codec::id::is_uuid(session),
        }
    }

    fn take(&self, session: &str) -> Option<ThreadCursor> {
        let file = self.path(session)?;
        if !file.symlink_metadata().ok()?.is_file() {
            return None;
        }
        // An atomic rename lets at most one gateway use a cursor for a request.
        let consumed = self
            .directory
            .join(format!(".taken-{}", random_tag().ok()?));
        fs::rename(file, &consumed).ok()?;
        let mut bytes = Vec::new();
        let read =
            File::open(&consumed).and_then(|file| file.take(MAX_BYTES + 1).read_to_end(&mut bytes));
        let _ = fs::remove_file(consumed);
        (read.ok()? as u64 <= MAX_BYTES)
            .then(|| serde_json::from_slice(&bytes).ok())
            .flatten()
    }

    fn put(&self, session: &str, cursor: &ThreadCursor) {
        if let Some(path) = self.path(session) {
            let bytes = json::to_vec(cursor).unwrap_or_default();
            if !bytes.is_empty() && bytes.len() as u64 <= MAX_BYTES {
                self.prune();
                let _ = write_at(&path, &bytes);
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A fallback account keeps its own cursor, saved under `session@account`.
    #[test]
    fn a_cursor_of_one_account_is_saved_apart() {
        let home = tempfile::tempdir().unwrap();
        fs::create_dir_all(home.path().join("provider-threads")).unwrap();
        let files = ThreadFiles::new(home.path());
        let session = "5f1c0a3e-1b2c-4d5e-8f90-0123456789ab";
        let account = "0d9e8f7a-6b5c-4d3e-9f21-0a1b2c3d4e5f";
        let key = format!("{session}@{account}");
        let cursor = |id: &str| ThreadCursor {
            id: id.into(),
            ..ThreadCursor::default()
        };
        files.put(session, &cursor("primary"));
        files.put(&key, &cursor("fallback"));
        assert_eq!(files.take(&key), Some(cursor("fallback")));
        assert_eq!(files.take(session), Some(cursor("primary")));
        for bad in [
            format!("{session}@../x"),
            format!("{session}@"),
            format!("x@{account}"),
            format!("{session}@{account}@{account}"),
        ] {
            assert!(!files.accepts(&bad), "{bad}");
        }
    }
}
