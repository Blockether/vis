//! The output of one stream. A log can be larger than the memory, so a reader takes parts of it.

use std::{
    fmt,
    fs::File,
    io::{self, Read, Seek, SeekFrom},
    path::{Path, PathBuf},
    sync::Arc,
};
use vis_codec::lock::Lock;

#[derive(Clone)]
enum Source {
    Memory(Vec<u8>),
    /// A read moves the cursor of the file, so one reader has it at a time.
    File(Arc<Lock<File>>, PathBuf),
}

impl fmt::Debug for StreamLog {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(out, "StreamLog({} bytes)", self.len)
    }
}

/// One output stream of a process, with its length at the time of the snapshot.
#[derive(Clone)]
pub struct StreamLog {
    source: Source,
    len: usize,
}

impl StreamLog {
    pub const fn empty() -> Self {
        Self {
            source: Source::Memory(Vec::new()),
            len: 0,
        }
    }

    pub fn file(file: File, path: PathBuf) -> io::Result<Self> {
        let len = usize::try_from(file.metadata()?.len()).unwrap_or(usize::MAX);
        let source = Source::File(Arc::new(Lock::new(file)), path);
        Ok(Self { source, len })
    }

    /// The file that has the whole log.
    pub(crate) fn path(&self) -> Option<&Path> {
        match &self.source {
            Source::Memory(_) => None,
            Source::File(_, path) => Some(path),
        }
    }

    pub const fn len(&self) -> usize {
        self.len
    }

    pub const fn is_empty(&self) -> bool {
        self.len == 0
    }

    /// The bytes from `start`, `limit` at most. Nobody shortens a log, but a missing part is empty.
    pub(crate) fn read(&self, start: usize, limit: usize) -> io::Result<Vec<u8>> {
        let mut bytes = Vec::new();
        self.read_into(&mut bytes, start, limit)?;
        Ok(bytes)
    }

    /// [`Self::read`] into the block of the last part.
    pub(crate) fn read_into(
        &self,
        bytes: &mut Vec<u8>,
        start: usize,
        limit: usize,
    ) -> io::Result<()> {
        bytes.clear();
        let size = limit.min(self.len.saturating_sub(start));
        match &self.source {
            Source::Memory(all) => {
                let end = start.saturating_add(size);
                bytes.extend_from_slice(all.get(start..end).unwrap_or_default());
            }
            Source::File(file, _) => {
                let mut file = file.lock();
                let wide = |n: usize| u64::try_from(n).unwrap_or(u64::MAX);
                file.seek(SeekFrom::Start(wide(start)))?;
                bytes.reserve_exact(size);
                (&mut *file).take(wide(size)).read_to_end(bytes)?;
            }
        }
        Ok(())
    }
}

impl From<Vec<u8>> for StreamLog {
    fn from(bytes: Vec<u8>) -> Self {
        Self {
            len: bytes.len(),
            source: Source::Memory(bytes),
        }
    }
}
