//! Windows stand-ins for the Unix file calls of the host. The profile ACL
//! protects the Vis home, so mode bits have no effect. `O_NOFOLLOW` opens a
//! reparse point itself, not its target.

pub(crate) mod libc {
    pub(crate) const O_NOFOLLOW: i32 = 1;
    pub(crate) const O_NONBLOCK: i32 = 0;
}

pub(crate) mod fs {
    use std::{
        fs::{DirBuilder, Metadata, OpenOptions, Permissions},
        io,
        os::windows::fs::MetadataExt as _,
        path::Path,
    };

    const FILE_FLAG_OPEN_REPARSE_POINT: u32 = 0x0020_0000;
    const FILE_ATTRIBUTE_DIRECTORY: u32 = 0x10;
    const FILE_ATTRIBUTE_READONLY: u32 = 0x1;
    // Windows file times count 100 ns intervals from 1601.
    const TICKS: u64 = 10_000_000;
    const EPOCH: u64 = 11_644_473_600;

    /// A canonical path without the verbatim `\\?\` prefix of a disk path. The
    /// runtime confinement and the jail provider accept only plain drive paths.
    pub(crate) fn canonicalize(path: impl AsRef<Path>) -> io::Result<std::path::PathBuf> {
        let path = std::fs::canonicalize(path)?;
        let text = path.to_string_lossy();
        Ok(match text.strip_prefix(r"\\?\") {
            Some(rest) if rest.as_bytes().get(1) == Some(&b':') => rest.into(),
            _ => path,
        })
    }

    pub(crate) trait DirBuilderExt {
        fn mode(&mut self, mode: u32) -> &mut Self;
    }
    impl DirBuilderExt for DirBuilder {
        fn mode(&mut self, _: u32) -> &mut Self {
            self
        }
    }

    pub(crate) trait OpenOptionsExt {
        fn mode(&mut self, mode: u32) -> &mut Self;
        fn custom_flags(&mut self, flags: i32) -> &mut Self;
    }
    impl OpenOptionsExt for OpenOptions {
        fn mode(&mut self, _: u32) -> &mut Self {
            self
        }
        fn custom_flags(&mut self, flags: i32) -> &mut Self {
            if flags & super::libc::O_NOFOLLOW != 0 {
                std::os::windows::fs::OpenOptionsExt::custom_flags(
                    self,
                    FILE_FLAG_OPEN_REPARSE_POINT,
                );
            }
            self
        }
    }

    pub(crate) trait PermissionsExt {
        fn mode(&self) -> u32;
    }
    impl PermissionsExt for Permissions {
        fn mode(&self) -> u32 {
            if self.readonly() { 0o400 } else { 0o600 }
        }
    }

    /// Identity and time fields from the attributes Windows exposes for a
    /// path. The creation time stands in for the inode.
    pub(crate) trait MetadataExt {
        fn dev(&self) -> u64;
        fn ino(&self) -> u64;
        fn mode(&self) -> u32;
        fn mtime(&self) -> i64;
        fn mtime_nsec(&self) -> i64;
        fn ctime(&self) -> i64;
        fn ctime_nsec(&self) -> i64;
    }
    fn seconds(ticks: u64) -> i64 {
        (ticks / TICKS).saturating_sub(EPOCH) as i64
    }
    fn nanos(ticks: u64) -> i64 {
        (ticks % TICKS).saturating_mul(100) as i64
    }
    impl MetadataExt for Metadata {
        fn dev(&self) -> u64 {
            0
        }
        fn ino(&self) -> u64 {
            self.creation_time()
        }
        fn mode(&self) -> u32 {
            let attributes = self.file_attributes();
            let kind = if attributes & FILE_ATTRIBUTE_DIRECTORY != 0 {
                0o040_000
            } else {
                0o100_000
            };
            let write = if attributes & FILE_ATTRIBUTE_READONLY != 0 {
                0o500
            } else {
                0o700
            };
            kind | write
        }
        fn mtime(&self) -> i64 {
            seconds(self.last_write_time())
        }
        fn mtime_nsec(&self) -> i64 {
            nanos(self.last_write_time())
        }
        fn ctime(&self) -> i64 {
            seconds(self.creation_time())
        }
        fn ctime_nsec(&self) -> i64 {
            nanos(self.creation_time())
        }
    }

    pub(crate) fn symlink(original: impl AsRef<Path>, link: impl AsRef<Path>) -> io::Result<()> {
        let (original, link) = (original.as_ref(), link.as_ref());
        if original.is_dir() {
            std::os::windows::fs::symlink_dir(original, link)
        } else {
            std::os::windows::fs::symlink_file(original, link)
        }
    }
}

#[cfg(test)]
mod tests {
    #[test]
    fn canonical_disk_paths_have_no_verbatim_prefix() {
        let path = super::fs::canonicalize(std::env::temp_dir()).unwrap();
        let text = path.to_string_lossy();
        assert!(!text.starts_with(r"\\?\"), "{text}");
        assert_eq!(text.as_bytes().get(1), Some(&b':'), "{text}");
    }
}
