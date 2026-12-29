//! Startup output from an extension worker.
//!
//! Each worker gets its own directory. The host creates it at the first write.

use crate::worker::host::LaunchStdio;
use std::{
    fs::{self, File, OpenOptions},
    io::{self, Write},
    path::{Path, PathBuf},
    process::Stdio,
    thread,
};

/// The first bytes of each worker stream that the host keeps.
const LOG_BYTES: usize = 64 * 1024;

fn private_dir(dir: &Path) -> io::Result<()> {
    let mut builder = fs::DirBuilder::new();
    builder.recursive(true);
    #[cfg(unix)]
    std::os::unix::fs::DirBuilderExt::mode(&mut builder, 0o700);
    builder.create(dir)
}

fn private_file(path: &Path) -> io::Result<File> {
    let mut options = OpenOptions::new();
    options.write(true).create(true).truncate(true);
    #[cfg(unix)]
    std::os::unix::fs::OpenOptionsExt::mode(&mut options, 0o600);
    options.open(path)
}

/// Explicit stderr files propagate errors. Worker evidence is best effort:
/// keep draining even if opening or writing the log fails.
#[derive(Debug)]
pub struct LaunchStderr(Output);

#[derive(Debug)]
enum Output {
    File(File),
    Worker {
        path: PathBuf,
        file: Option<File>,
        left: usize,
    },
}

impl From<File> for LaunchStderr {
    fn from(file: File) -> Self {
        Self(Output::File(file))
    }
}

impl Write for LaunchStderr {
    fn write(&mut self, bytes: &[u8]) -> io::Result<usize> {
        match &mut self.0 {
            Output::File(file) => file.write(bytes),
            Output::Worker { path, file, left } => {
                let keep = bytes.len().min(*left);
                if keep == 0 {
                    return Ok(bytes.len());
                }
                if file.is_none() {
                    *file = path
                        .parent()
                        .map_or(Ok(()), private_dir)
                        .and_then(|()| private_file(path))
                        .ok();
                }
                let (prefix, _) = bytes.split_at(keep);
                *left = if file
                    .as_mut()
                    .is_some_and(|out| out.write_all(prefix).is_ok())
                {
                    left.saturating_sub(keep)
                } else {
                    0
                };
                if *left == 0 {
                    *file = None;
                }
                Ok(bytes.len())
            }
        }
    }

    fn flush(&mut self) -> io::Result<()> {
        match &mut self.0 {
            Output::File(file) => file.flush(),
            Output::Worker { .. } => Ok(()),
        }
    }
}

impl LaunchStderr {
    /// A plain Command has no jail drain to write into this sink.
    pub(crate) fn into_stdio(mut self) -> io::Result<Stdio> {
        if let Output::File(file) = self.0 {
            return Ok(file.into());
        }
        let (mut reader, writer) = io::pipe()?;
        thread::Builder::new()
            .name("vis-runtime-log".into())
            .spawn(move || {
                let _ = io::copy(&mut reader, &mut self);
            })?;
        Ok(writer.into())
    }
}

impl LaunchStdio {
    pub(crate) fn worker_logs(dir: &Path) -> Self {
        Self {
            stdout: None,
            stderr: Some(LaunchStderr(Output::Worker {
                path: dir.join("worker.log"),
                file: None,
                left: LOG_BYTES,
            })),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn worker_logs_keep_the_first_bytes_and_drain_the_rest() {
        let temp = tempfile::tempdir().unwrap();
        let dir = temp.path().join("runtime-1");
        let LaunchStdio { stdout, stderr } = LaunchStdio::worker_logs(&dir);
        assert!(stdout.is_none(), "stdout carries protocol, not logs");
        let mut err = stderr.unwrap();
        err.write_all(b"").unwrap();
        assert!(!dir.exists());
        err.write_all(b"a").unwrap();
        err.write_all(&vec![b'a'; LOG_BYTES]).unwrap();
        err.write_all(&vec![b'b'; LOG_BYTES]).unwrap();
        assert_eq!(
            fs::read(dir.join("worker.log")).unwrap(),
            vec![b'a'; LOG_BYTES]
        );
    }

    #[test]
    fn failed_log_open_discards_all_later_bytes() {
        let temp = tempfile::tempdir().unwrap();
        let dir = temp.path().join("blocked");
        fs::write(&dir, b"not a directory").unwrap();
        let mut err = LaunchStdio::worker_logs(&dir).stderr.unwrap();
        err.write_all(b"first").unwrap();
        fs::remove_file(&dir).unwrap();
        err.write_all(&vec![0; LOG_BYTES * 2]).unwrap();
        assert!(!dir.exists());
    }
}
