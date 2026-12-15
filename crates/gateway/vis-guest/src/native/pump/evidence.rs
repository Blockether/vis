//! Startup output from an extension worker.
//!
//! Each worker gets its own directory. The host creates it at the first write.

use crate::native::LaunchStdio;
use std::{
    fs::{self, File, OpenOptions},
    io::{self, Read, Write},
    path::Path,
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

/// Pipe the worker streams to `worker-stdout.log` and `worker.log` in `dir`.
/// Keep the first 64 KiB of each and read the rest so the worker can still write.
pub(super) fn worker_logs(dir: &Path) -> io::Result<LaunchStdio> {
    let stream = |name: &str| -> io::Result<File> {
        let (reader, writer) = io::pipe()?;
        let path = dir.join(name);
        thread::Builder::new()
            .name("vis-runtime-log".into())
            .spawn(move || copy_log(reader, &path))?;
        #[cfg(unix)]
        let file = File::from(std::os::fd::OwnedFd::from(writer));
        #[cfg(windows)]
        let file = File::from(std::os::windows::io::OwnedHandle::from(writer));
        Ok(file)
    };
    Ok(LaunchStdio {
        stdout: Some(stream("worker-stdout.log")?),
        stderr: Some(stream("worker.log")?),
    })
}

fn copy_log(mut reader: impl Read, path: &Path) {
    let mut buffer = [0; 4096];
    let mut left = LOG_BYTES;
    let mut file = None;
    while let Ok(count) = reader.read(&mut buffer) {
        if count == 0 {
            return;
        }
        let keep = count.min(left);
        if keep > 0 {
            if file.is_none() {
                file = path
                    .parent()
                    .map_or(Ok(()), private_dir)
                    .and_then(|()| private_file(path))
                    .ok();
                // A failed log write must not stop the drain.
                if file.is_none() {
                    left = 0;
                }
            }
            if let Some(out) = file.as_mut()
                && out
                    .write_all(buffer.get(..keep).unwrap_or_default())
                    .is_err()
            {
                file = None;
                left = 0;
                continue;
            }
            left -= keep.min(left);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::path::PathBuf;

    fn temp(name: &str) -> PathBuf {
        std::env::temp_dir().join(format!("vis-evidence-{name}-{}", std::process::id()))
    }

    #[test]
    fn worker_logs_keep_the_first_bytes_and_drain_the_rest() {
        let dir = temp("logs").join("runtime-1");
        let LaunchStdio { stdout, stderr } = worker_logs(&dir).unwrap();
        drop(stdout);
        let mut err = stderr.unwrap();
        err.write_all(&vec![b'a'; LOG_BYTES]).unwrap();
        err.write_all(&vec![b'b'; LOG_BYTES]).unwrap();
        drop(err);
        let log = dir.join("worker.log");
        let deadline = std::time::Instant::now() + std::time::Duration::from_secs(5);
        while fs::metadata(&log).map_or(true, |m| m.len() < LOG_BYTES as u64) {
            assert!(std::time::Instant::now() < deadline, "no worker log");
            thread::sleep(std::time::Duration::from_millis(10));
        }
        thread::sleep(std::time::Duration::from_millis(50));
        let bytes = fs::read(&log).unwrap();
        assert_eq!(bytes, vec![b'a'; LOG_BYTES]);
        // An empty stream writes no file.
        assert!(!dir.join("worker-stdout.log").exists());
        fs::remove_dir_all(dir.parent().unwrap()).unwrap();
    }
}
