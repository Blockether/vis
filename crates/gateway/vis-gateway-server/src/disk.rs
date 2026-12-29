//! How Vis writes its own files to the disk.

use std::{fs::File, io};

/// Flush a file as the SQLite store flushes its files: `fsync`, not the full
/// device cache flush (`F_FULLFSYNC`) of `sync_all` on Apple systems. That one
/// takes 5 to 10 ms and helps only in a power cut.
pub(crate) fn flush(file: &File) -> io::Result<()> {
    #[cfg(target_vendor = "apple")]
    {
        use std::os::fd::AsRawFd;
        loop {
            // SAFETY: The descriptor stays open for the life of `file`.
            if unsafe { libc::fsync(file.as_raw_fd()) } == 0 {
                return Ok(());
            }
            let error = io::Error::last_os_error();
            if error.kind() != io::ErrorKind::Interrupted {
                return Err(error);
            }
        }
    }
    #[cfg(not(target_vendor = "apple"))]
    file.sync_all()
}
