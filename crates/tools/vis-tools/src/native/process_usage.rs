//! Best-effort measurements for one owned live process tree.

#[cfg(unix)]
use std::{
    io::Read,
    process::{Command, Stdio},
};

#[derive(Clone, Copy, Debug, Default, PartialEq)]
pub(super) struct Usage {
    pub cpu_ms: u64,
    pub cpu_percent: f64,
    pub rss_bytes: u64,
}

pub(super) struct Sample {
    pub usage: Usage,
    #[cfg(target_os = "linux")]
    readers: Vec<rustix::fd::OwnedFd>,
}

impl Sample {
    #[cfg(target_os = "linux")]
    pub fn waiting_for_input(&self) -> bool {
        let read = match std::env::consts::ARCH {
            "x86_64" => "0",
            "aarch64" => "63",
            _ => return false,
        };
        self.readers
            .iter()
            .any(|process| terminal_reader(process, read))
    }

    #[cfg(not(target_os = "linux"))]
    pub fn waiting_for_input(&self) -> bool {
        false
    }
}

#[cfg(any(target_os = "linux", all(test, unix)))]
fn terminal_fd(line: &str, read: &str) -> Option<u32> {
    let mut fields = line.split_ascii_whitespace();
    if fields.next()? != read {
        return None;
    }
    u32::from_str_radix(fields.next()?.strip_prefix("0x")?, 16).ok()
}

#[cfg(any(target_os = "linux", all(test, unix)))]
fn is_terminal(target: &[u8]) -> bool {
    target == b"/dev/tty" || target.starts_with(b"/dev/pts/")
}

#[cfg(any(target_os = "linux", all(test, unix)))]
fn terminal_reader(process: &rustix::fd::OwnedFd, read: &str) -> bool {
    use rustix::fs::{Mode, OFlags, openat, readlinkat};
    use std::fs::File;

    let Ok(file) = openat(
        process,
        "syscall",
        OFlags::RDONLY | OFlags::CLOEXEC,
        Mode::empty(),
    ) else {
        return false;
    };
    let mut line = String::new();
    if File::from(file)
        .take(512)
        .read_to_string(&mut line)
        .is_err()
    {
        return false;
    }
    terminal_fd(&line, read).is_some_and(|fd| {
        readlinkat(process, format!("fd/{fd}"), Vec::new())
            .is_ok_and(|target| is_terminal(target.as_bytes()))
    })
}

#[cfg(unix)]
fn milliseconds(cell: &str) -> Option<u64> {
    let (days, time) = cell.split_once('-').unwrap_or(("0", cell));
    let mut seconds = 0.0;
    for unit in time.split(':') {
        seconds = seconds * 60.0 + unit.parse::<f64>().ok()?;
    }
    let ms = (days.parse::<f64>().ok()? * 86_400.0 + seconds) * 1000.0;
    (ms.is_finite() && ms >= 0.0).then_some(ms as u64)
}

#[cfg(unix)]
fn measures(table: &str, leader: u32, _tty: bool) -> Option<Sample> {
    let mut root = None;
    let mut children = Vec::new();
    let parse = |line: &str| {
        let mut parts = line.split_ascii_whitespace();
        let pid = parts.next()?.parse::<u32>().ok()?;
        let ppid = parts.next()?.parse::<u32>().ok()?;
        let rss_bytes = parts.next()?.parse::<u64>().ok()?.saturating_mul(1024);
        let cpu_percent = parts.next()?.parse::<f64>().ok()?;
        let cpu_ms = milliseconds(parts.next()?)?;
        if !cpu_percent.is_finite() || cpu_percent < 0.0 || parts.next().is_some() {
            return None;
        }
        Some((
            pid,
            ppid,
            Usage {
                cpu_ms,
                cpu_percent,
                rss_bytes,
            },
        ))
    };
    for (pid, ppid, row) in table.lines().filter_map(parse) {
        if pid == leader {
            root = Some(row);
        } else {
            children.push((ppid, pid, Some(row)));
        }
    }
    let mut result = root?;
    children.sort_unstable_by_key(|row| row.0);
    let mut stack = vec![leader];
    #[cfg(target_os = "linux")]
    let mut readers = Vec::new();
    while let Some(pid) = stack.pop() {
        // A directory descriptor stays bound to its generation if Linux
        // assigns this PID to another process before the next snapshot.
        #[cfg(target_os = "linux")]
        if _tty && readers.len() < 64 {
            use rustix::fs::{Mode, OFlags, open};
            if let Ok(fd) = open(
                format!("/proc/{pid}"),
                OFlags::PATH | OFlags::DIRECTORY | OFlags::NOFOLLOW | OFlags::CLOEXEC,
                Mode::empty(),
            ) {
                readers.push(fd);
            }
        }
        let start = children.partition_point(|row| row.0 < pid);
        for (parent, child, row) in &mut children[start..] {
            if *parent != pid {
                break;
            }
            // Count each listed process only once.
            if let Some(row) = row.take() {
                result.cpu_ms = result.cpu_ms.saturating_add(row.cpu_ms);
                result.cpu_percent += row.cpu_percent;
                result.rss_bytes = result.rss_bytes.saturating_add(row.rss_bytes);
                stack.push(*child);
            }
        }
    }
    result.cpu_percent = (result.cpu_percent * 10.0).round() / 10.0;
    Some(Sample {
        usage: result,
        #[cfg(target_os = "linux")]
        readers,
    })
}

#[cfg(unix)]
pub(super) fn sample(leader: u32, tty: bool) -> Option<Sample> {
    const MAX_TABLE: u64 = 4 * 1024 * 1024;
    let mut child = Command::new("/bin/ps")
        .args(["-axo", "pid=,ppid=,rss=,pcpu=,time="])
        .env_clear()
        .env("LC_ALL", "C")
        .stdin(Stdio::null())
        .stderr(Stdio::null())
        .stdout(Stdio::piped())
        .spawn()
        .ok()?;
    let mut bytes = Vec::new();
    let read = child
        .stdout
        .take()
        .is_some_and(|p| p.take(MAX_TABLE + 1).read_to_end(&mut bytes).is_ok());
    if !read || bytes.len() as u64 > MAX_TABLE {
        let _ = child.kill();
        let _ = child.wait();
        return None;
    }
    if !child.wait().ok()?.success() {
        return None;
    }
    measures(std::str::from_utf8(&bytes).ok()?, leader, tty)
}

#[cfg(windows)]
pub(super) fn sample(_leader: u32, _tty: bool) -> Option<Sample> {
    None
}

#[cfg(all(test, unix))]
mod tests {
    use super::*;

    #[test]
    fn add_only_the_live_tree() {
        let table = "50 20 8 0.03 0:00.01
20 1 4 0.06 0:00.10
60 50 16 0.04 1:02
80 1 256 90.0 0:05
";
        assert_eq!(
            measures(table, 20, false).map(|s| s.usage),
            Some(Usage {
                cpu_ms: 62_110,
                cpu_percent: 0.1,
                rss_bytes: 28 * 1024,
            })
        );
        assert!(measures(table, 10, false).is_none());
        assert_eq!(milliseconds("1-01:02:03.02"), Some(90_123_020));
    }

    #[cfg(any(target_os = "macos", target_os = "linux"))]
    #[test]
    fn ps_can_measure_a_live_owned_process() {
        let sample = sample(std::process::id(), false).expect("live process usage");
        assert!(sample.usage.rss_bytes > 0);
        assert!(!sample.waiting_for_input());
    }

    #[test]
    fn accepts_only_read_syscalls_and_terminal_links() {
        for (line, number, expected) in [
            (" 63 0xa 0x1234", "63", Some(10)),
            ("0 0x0 0x1234", "0", Some(0)),
            ("running", "0", None),
            ("-1", "0", None),
            ("1 0x0", "0", None),
            ("0", "0", None),
            ("0 0xnot-a-fd", "0", None),
        ] {
            assert_eq!(terminal_fd(line, number), expected, "{line}");
        }
        for (path, expected) in [
            (b"/dev/pts/2".as_slice(), true),
            (b"/dev/tty", true),
            (b"/dev/tty0", false),
            (b"pipe:[439]", false),
        ] {
            assert_eq!(is_terminal(path), expected, "{path:?}");
        }
    }

    #[test]
    fn opens_only_the_sampled_process_directory() {
        use rustix::fs::{Mode, OFlags, open};
        use std::{fs, os::unix::fs::symlink, path::PathBuf, time::SystemTime};

        struct Clean(PathBuf);
        impl Drop for Clean {
            fn drop(&mut self) {
                let _ = fs::remove_dir_all(&self.0);
            }
        }
        let root = std::env::temp_dir().join(format!(
            "vis-test-proc-{}-{}",
            std::process::id(),
            SystemTime::UNIX_EPOCH.elapsed().unwrap().as_nanos()
        ));
        fs::create_dir(&root).unwrap();
        let _clean = Clean(root.clone());
        let process = root.join("sampled");
        let file = process.join("syscall");
        fs::create_dir_all(process.join("fd")).unwrap();
        fs::write(&file, "0 0xa").unwrap();
        symlink("/dev/pts/2", process.join("fd/10")).unwrap();
        let held = open(&process, OFlags::RDONLY | OFlags::DIRECTORY, Mode::empty()).unwrap();
        assert!(terminal_reader(&held, "0"));
        fs::write(&file, "0 0xb").unwrap();
        assert!(!terminal_reader(&held, "0"));
        fs::rename(&process, root.join("retired")).unwrap();
        fs::create_dir_all(process.join("fd")).unwrap();
        fs::write(file, "0 0xa").unwrap();
        symlink("/dev/pts/3", process.join("fd/10")).unwrap();
        assert!(!terminal_reader(&held, "0"));
    }
}
