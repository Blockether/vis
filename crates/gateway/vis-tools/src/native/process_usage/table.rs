use super::ResourceTable;
#[cfg(unix)]
use super::{Command, Read, Stdio, Usage, parse};
#[cfg(unix)]
use std::time::{Duration, Instant};

pub(crate) fn resource_table(roots: &[u32]) -> ResourceTable {
    #[cfg(unix)]
    let mut result = snapshot()
        .map(|(ps, rows)| partition(&rows, roots, std::process::id(), ps))
        .unwrap_or_else(|| ResourceTable {
            partial: true,
            ..ResourceTable::default()
        });
    #[cfg(not(unix))]
    let mut result = {
        let _ = roots;
        ResourceTable {
            partial: true,
            ..ResourceTable::default()
        }
    };
    result.host_memory_bytes = host_memory();
    result.partial |= result.host_memory_bytes.is_none();
    result
}

#[cfg(unix)]
fn partition(rows: &str, roots: &[u32], gateway: u32, ps: u32) -> ResourceTable {
    use std::collections::{HashMap, HashSet};
    let roots: HashSet<_> = roots.iter().copied().collect();
    let mut seen = HashSet::new();
    let mut children = HashMap::<u32, Vec<(u32, Usage)>>::new();
    let mut result = ResourceTable::default();
    // Cut each incoming edge at a root. Each subtree now has exactly one owner.
    for line in rows.lines() {
        let Some((pid, parent, usage)) = parse(line) else {
            result.partial = true;
            continue;
        };
        if pid == ps || pid == 0 {
            continue;
        }
        if !seen.insert(pid) {
            result.partial = true;
            continue;
        }
        if pid == gateway {
            result.gateway = Some(usage);
            result.other = Some(Usage::default());
        } else if roots.contains(&pid) {
            result.roots.insert(pid, usage);
        } else {
            children.entry(parent).or_default().push((pid, usage));
        }
    }
    result.partial |= result.gateway.is_none() || result.roots.len() != roots.len();
    let mut stack = Vec::new();
    for (pid, total) in result
        .roots
        .iter_mut()
        .chain(result.other.iter_mut().map(|usage| (&gateway, usage)))
    {
        stack.push(*pid);
        while let Some(parent) = stack.pop() {
            if let Some(branch) = children.remove(&parent) {
                for (child, row) in branch {
                    total.cpu_ms = total.cpu_ms.saturating_add(row.cpu_ms);
                    total.cpu_percent += row.cpu_percent;
                    total.rss_bytes = total.rss_bytes.saturating_add(row.rss_bytes);
                    stack.push(child);
                }
            }
        }
        total.cpu_percent = (total.cpu_percent * 10.0).round() / 10.0;
    }
    result
}

#[cfg(unix)]
pub(super) fn snapshot() -> Option<(u32, String)> {
    let deadline = Instant::now() + Duration::from_millis(750);
    let mut child = Command::new("/bin/ps")
        .args(["-axo", "pid=,ppid=,rss=,pcpu=,time="])
        .env_clear()
        .env("LC_ALL", "C")
        .stdin(Stdio::null())
        .stderr(Stdio::null())
        .stdout(Stdio::piped())
        .spawn()
        .ok()?;
    Some((child.id(), collect(&mut child, deadline)?))
}

#[cfg(unix)]
fn collect(child: &mut std::process::Child, deadline: Instant) -> Option<String> {
    let output = read_output(child, deadline);
    if output.is_none() {
        let _ = child.kill();
        let _ = child.wait();
    }
    output
}

#[cfg(unix)]
fn read_output(child: &mut std::process::Child, deadline: Instant) -> Option<String> {
    use rustix::event::{PollFd, PollFlags, Timespec, poll};
    const MAX_TABLE: usize = 4 * 1024 * 1024;
    let mut stdout = child.stdout.take()?;
    let mut bytes = Vec::new();
    let mut buf = [0; 16384];
    loop {
        let remaining = deadline.checked_duration_since(Instant::now())?;
        let timeout = Timespec::try_from(remaining).ok()?;
        let mut fds = [PollFd::new(&stdout, PollFlags::IN)];
        match poll(&mut fds, Some(&timeout)) {
            Err(rustix::io::Errno::INTR) => continue,
            Err(_) | Ok(0) => return None,
            Ok(_) => {}
        }
        let n = stdout.read(&mut buf).ok()?;
        if n == 0 {
            break;
        }
        if bytes.len() + n > MAX_TABLE {
            return None;
        }
        bytes.extend_from_slice(&buf[..n]);
    }
    // Closing stdout need not mean the child has exited.
    while let Some(remaining) = deadline.checked_duration_since(Instant::now()) {
        if let Some(status) = child.try_wait().ok()? {
            return status.success().then(|| String::from_utf8(bytes).ok())?;
        }
        std::thread::sleep(remaining.min(Duration::from_millis(1)));
    }
    None
}

#[cfg(target_os = "macos")]
fn host_memory() -> Option<u64> {
    use std::ffi::{c_char, c_int, c_void};
    unsafe extern "C" {
        fn sysctlbyname(
            name: *const c_char,
            old: *mut c_void,
            len: *mut usize,
            new: *mut c_void,
            new_len: usize,
        ) -> c_int;
    }
    let mut bytes = 0u64;
    let mut len = size_of::<u64>();
    // SAFETY: hw.memsize writes a u64 into a live buffer of the supplied size.
    let status = unsafe {
        sysctlbyname(
            c"hw.memsize".as_ptr(),
            std::ptr::from_mut(&mut bytes).cast(),
            &mut len,
            std::ptr::null_mut(),
            0,
        )
    };
    (status == 0 && len == size_of::<u64>() && bytes > 0).then_some(bytes)
}

#[cfg(target_os = "linux")]
fn host_memory() -> Option<u64> {
    let info = std::fs::read_to_string("/proc/meminfo").ok()?;
    mem_total(&info)
}

#[cfg(any(target_os = "linux", all(test, unix)))]
fn mem_total(info: &str) -> Option<u64> {
    let total = info
        .lines()
        .find_map(|line| line.strip_prefix("MemTotal:"))?;
    total
        .trim()
        .strip_suffix("kB")?
        .trim()
        .parse::<u64>()
        .ok()?
        .checked_mul(1024)
        .filter(|bytes| *bytes > 0)
}

#[cfg(not(any(target_os = "macos", target_os = "linux")))]
fn host_memory() -> Option<u64> {
    None
}

#[cfg(all(test, unix))]
mod tests;
