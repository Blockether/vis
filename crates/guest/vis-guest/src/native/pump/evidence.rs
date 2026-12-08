//! Worker output logs and hang evidence for one session worker.
//!
//! Each worker gets its own directory. The host creates it at the first write.

use crate::native::LaunchStdio;
use serde_json::json;
use std::{
    ffi::OsStr,
    fs::{self, File, OpenOptions},
    io::{self, Read, Write},
    path::Path,
    thread,
    time::{SystemTime, UNIX_EPOCH},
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

/// The pid of the worker itself. On Linux the jail launcher and Bubblewrap stay
/// the parents of the worker: find the descendant that runs `program`.
pub(super) fn worker_pid(root: u32, program: &OsStr) -> u32 {
    #[cfg(target_os = "linux")]
    {
        let name = Path::new(program).file_name().unwrap_or(program);
        linux::find(root, name).unwrap_or(root)
    }
    #[cfg(not(target_os = "linux"))]
    {
        let _ = program;
        root
    }
}

#[cfg(target_os = "linux")]
mod linux {
    use super::*;
    use std::{
        collections::{BTreeMap, VecDeque},
        path::PathBuf,
    };

    fn named(pid: u32, name: &OsStr) -> bool {
        let proc = PathBuf::from(format!("/proc/{pid}"));
        let exe = fs::read_link(proc.join("exe")).ok();
        // A jailed child can hide its executable; its command line stays readable.
        let line = fs::read(proc.join("cmdline")).ok().and_then(|bytes| {
            let first = bytes.split(|b| *b == 0).next()?.to_vec();
            let first = String::from_utf8(first).ok()?;
            Some(PathBuf::from(first.split(' ').next()?.to_owned()))
        });
        [exe, line]
            .iter()
            .flatten()
            .any(|path| path.file_name() == Some(name))
    }

    fn parent(pid: u32) -> Option<u32> {
        let stat = fs::read_to_string(format!("/proc/{pid}/stat")).ok()?;
        // The command name can hold spaces and parentheses; the state follows the last one.
        let rest = stat.get(stat.rfind(')')? + 2..)?;
        rest.split(' ').nth(1)?.parse().ok()
    }

    pub(super) fn find(root: u32, name: &OsStr) -> Option<u32> {
        if named(root, name) {
            return Some(root);
        }
        let mut children: BTreeMap<u32, Vec<u32>> = BTreeMap::new();
        for entry in fs::read_dir("/proc").ok()?.flatten() {
            if let Some(pid) = entry.file_name().to_str().and_then(|s| s.parse().ok())
                && let Some(ppid) = parent(pid)
            {
                children.entry(ppid).or_default().push(pid);
            }
        }
        let mut queue = VecDeque::from([root]);
        while let Some(pid) = queue.pop_front() {
            for &child in children.get(&pid).into_iter().flatten() {
                if named(child, name) {
                    return Some(child);
                }
                queue.push_back(child);
            }
        }
        None
    }
}

/// Write `hang.json` and, when the worker sent one, `runtime-stacks.txt`.
pub(super) fn write_hang(
    dir: &Path,
    pid: u32,
    runtime: &str,
    request: u64,
    sample: Option<&str>,
) -> io::Result<()> {
    private_dir(dir)?;
    let stacks = dir.join("runtime-stacks.txt");
    let runtime_stacks = match sample {
        Some(sample) => {
            private_file(&stacks)?.write_all(sample.as_bytes())?;
            json!({"status":"written","path":stacks})
        }
        None => json!({"status":"unavailable"}),
    };
    let recorded_ms = SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .map_or(0, |time| time.as_millis() as u64);
    let report = json!({
        "schema_version": 1,
        "recorded_ms": recorded_ms,
        "pid": pid,
        "runtime": runtime,
        "reason": "eval-timeout",
        "rpc": {"outbound": {"active": [{"id": request, "op": "eval"}]}},
        "runtime_stacks": runtime_stacks,
    });
    private_file(&dir.join("hang.json"))?.write_all(report.to_string().as_bytes())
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

    #[test]
    fn hang_report_names_the_worker_and_the_stack_file() {
        let dir = temp("hang");
        write_hang(&dir, 42, "fixture", 7, Some("frame package_hang_fixture")).unwrap();
        let report: serde_json::Value =
            serde_json::from_slice(&fs::read(dir.join("hang.json")).unwrap()).unwrap();
        assert_eq!(report["pid"], 42);
        assert_eq!(report["runtime"], "fixture");
        assert_eq!(
            report["rpc"]["outbound"]["active"],
            json!([{"id":7,"op":"eval"}])
        );
        assert_eq!(report["runtime_stacks"]["status"], "written");
        let path = report["runtime_stacks"]["path"].as_str().unwrap();
        assert_eq!(
            fs::read_to_string(path).unwrap(),
            "frame package_hang_fixture"
        );
        write_hang(&dir, 42, "fixture", 7, None).unwrap();
        let report: serde_json::Value =
            serde_json::from_slice(&fs::read(dir.join("hang.json")).unwrap()).unwrap();
        assert_eq!(report["runtime_stacks"], json!({"status":"unavailable"}));
        fs::remove_dir_all(&dir).unwrap();
    }

    #[cfg(target_os = "linux")]
    #[test]
    fn worker_pid_finds_the_named_descendant() {
        let mut child = std::process::Command::new("sh")
            .args(["-c", "sleep 5 & wait"])
            .spawn()
            .unwrap();
        let root = child.id();
        let deadline = std::time::Instant::now() + std::time::Duration::from_secs(5);
        let found = loop {
            let pid = worker_pid(root, OsStr::new("/usr/bin/sleep"));
            if pid != root || std::time::Instant::now() > deadline {
                break pid;
            }
            thread::sleep(std::time::Duration::from_millis(10));
        };
        let _ = child.kill();
        let _ = child.wait();
        assert_ne!(found, root);
        assert_eq!(worker_pid(root, OsStr::new("sh")), root);
    }
}
