use super::ResourceTable;
#[cfg(unix)]
use super::{Command, Read, Stdio, Usage, parse};
#[cfg(unix)]
use crate::worker::host::exit;
#[cfg(unix)]
use std::{
    io,
    time::{Duration, Instant},
};
#[cfg(unix)]
use vis_contract::env::Var;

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
    result.host_used_bytes =
        host_used().filter(|used| result.host_memory_bytes.is_some_and(|total| *used <= total));
    result.partial |= result.host_memory_bytes.is_none() || result.host_used_bytes.is_none();
    result.host_cpu_count = std::thread::available_parallelism()
        .ok()
        .and_then(|cores| u64::try_from(cores.get()).ok());
    if let Some((total, used)) = host_swap().filter(|(total, used)| used <= total) {
        result.host_swap_bytes = Some(total);
        result.host_swap_used_bytes = Some(used);
    }
    result
}

#[cfg(unix)]
fn partition(rows: &str, roots: &[u32], gateway: u32, ps: u32) -> ResourceTable {
    use std::collections::{HashMap, HashSet};
    let roots: HashSet<_> = roots.iter().copied().collect();
    let mut seen = HashSet::new();
    let mut children = HashMap::<u32, Vec<(u32, Usage)>>::new();
    let mut result = ResourceTable::default();
    let mut host_cpu = 0.0;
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
        host_cpu += usage.cpu_percent;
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
    // The same ps table, so the system total and every row add up.
    result.host_cpu_percent = Some((host_cpu * 10.0_f64).round() / 10.0);
    let mut stack = Vec::new();
    for (pid, total) in result
        .roots
        .iter_mut()
        .chain(result.other.iter_mut().map(|usage| (&gateway, usage)))
    {
        stack.push(*pid);
        while let Some(parent) = stack.pop() {
            for (child, row) in children.remove(&parent).into_iter().flatten() {
                total.cpu_ms = total.cpu_ms.saturating_add(row.cpu_ms);
                total.cpu_percent += row.cpu_percent;
                total.rss_bytes = total.rss_bytes.saturating_add(row.rss_bytes);
                stack.push(child);
            }
        }
        total.cpu_percent = (total.cpu_percent * 10.0).round() / 10.0;
    }
    result
}

#[cfg(unix)]
pub(super) fn snapshot() -> Option<(u32, String)> {
    ps("pid=,ppid=,rss=,pcpu=,time=")
}

/// A process of the group of `leader` that still runs. One that waits for its reap does not.
#[cfg(unix)]
pub(crate) fn group_member(leader: u32) -> io::Result<Option<u32>> {
    let (_, rows) = ps("pid=,pgid=,stat=").ok_or(io::ErrorKind::TimedOut)?;
    Ok(rows.lines().find_map(|line| {
        let mut cells = line.split_ascii_whitespace();
        let mut id = || cells.next().and_then(|id| id.parse().ok());
        let (pid, group) = (id()?, id()?);
        let runs = [pid, group].contains(&leader) && !cells.next()?.starts_with('Z');
        runs.then_some(pid)
    }))
}

#[cfg(unix)]
fn ps(columns: &str) -> Option<(u32, String)> {
    vis_gateway_core::host_helpers::require().ok()?;
    let deadline = Instant::now().checked_add(Duration::from_millis(750))?;
    let mut child = Command::new("/bin/ps")
        .args(["-axo", columns])
        .env_clear()
        .env(Var::LcAll, "C")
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
        if bytes.len().checked_add(n)? > MAX_TABLE {
            return None;
        }
        bytes.extend_from_slice(buf.get(..n)?);
    }
    // Closing stdout need not mean the child has exited.
    let left = deadline.saturating_duration_since(Instant::now());
    let status = exit::reap(child, left).ok()??;
    status.success().then(|| String::from_utf8(bytes).ok())?
}

#[cfg(target_os = "macos")]
unsafe extern "C" {
    fn sysctlbyname(
        name: *const std::ffi::c_char,
        old: *mut std::ffi::c_void,
        len: *mut usize,
        new: *mut std::ffi::c_void,
        new_len: usize,
    ) -> std::ffi::c_int;
}

#[cfg(target_os = "macos")]
fn sysctl_u64(name: &std::ffi::CStr) -> Option<u64> {
    let mut bytes = 0u64;
    let mut len = size_of::<u64>();
    // SAFETY: the kernel writes at most `len` bytes into a live u64 buffer.
    let status = unsafe {
        sysctlbyname(
            name.as_ptr(),
            std::ptr::from_mut(&mut bytes).cast(),
            &mut len,
            std::ptr::null_mut(),
            0,
        )
    };
    // Some names are 32-bit ints; the low bytes come first on every Apple target.
    (status == 0 && (len == 4 || len == 8) && bytes > 0).then_some(bytes)
}

#[cfg(target_os = "macos")]
fn host_memory() -> Option<u64> {
    sysctl_u64(c"hw.memsize")
}

/// Memory Activity Monitor calls used: app (internal minus purgeable), wired and compressed.
#[cfg(target_os = "macos")]
fn host_used() -> Option<u64> {
    #[repr(C)]
    #[derive(Default)]
    struct VmStatistics64 {
        free: u32,
        active: u32,
        inactive: u32,
        wire: u32,
        counters: [u64; 9],
        purgeable: u32,
        speculative: u32,
        swaps: [u64; 4],
        compressor: u32,
        throttled: u32,
        external: u32,
        internal: u32,
        uncompressed: u64,
    }
    const HOST_VM_INFO64: i32 = 4;
    unsafe extern "C" {
        static mach_task_self_: u32;
        fn mach_host_self() -> u32;
        fn host_statistics64(host: u32, flavor: i32, info: *mut i32, count: *mut u32) -> i32;
        fn mach_port_deallocate(task: u32, name: u32) -> i32;
    }
    let mut stats = VmStatistics64::default();
    let mut count =
        u32::try_from(size_of::<VmStatistics64>().checked_div(size_of::<i32>())?).ok()?;
    // SAFETY: mach_host_self has no preconditions and returns a send right we release below.
    let host = unsafe { mach_host_self() };
    // SAFETY: `count` gives the size of `stats` in 32-bit words, as HOST_VM_INFO64 requires.
    let status = unsafe {
        host_statistics64(
            host,
            HOST_VM_INFO64,
            std::ptr::from_mut(&mut stats).cast(),
            &mut count,
        )
    };
    // SAFETY: mach_task_self_ is set before main; `host` is the send right taken above.
    unsafe { mach_port_deallocate(mach_task_self_, host) };
    if status != 0 {
        return None;
    }
    let page = sysctl_u64(c"vm.pagesize")?;
    let app = u64::from(stats.internal.saturating_sub(stats.purgeable));
    let pages = app
        .checked_add(u64::from(stats.wire))?
        .checked_add(u64::from(stats.compressor))?;
    pages.checked_mul(page)
}

/// Swap size and use in bytes, from the kernel's `xsw_usage`.
#[cfg(target_os = "macos")]
fn host_swap() -> Option<(u64, u64)> {
    #[repr(C)]
    #[derive(Default)]
    struct SwapUsage {
        total: u64,
        avail: u64,
        used: u64,
        pagesize: u32,
        encrypted: u32,
    }
    let mut usage = SwapUsage::default();
    let mut len = size_of::<SwapUsage>();
    // SAFETY: vm.swapusage writes one xsw_usage, at most `len` bytes, into a live buffer.
    let status = unsafe {
        sysctlbyname(
            c"vm.swapusage".as_ptr(),
            std::ptr::from_mut(&mut usage).cast(),
            &mut len,
            std::ptr::null_mut(),
            0,
        )
    };
    (status == 0 && len >= size_of::<[u64; 3]>()).then_some((usage.total, usage.used))
}

#[cfg(target_os = "linux")]
fn host_swap() -> Option<(u64, u64)> {
    let info = std::fs::read_to_string("/proc/meminfo").ok()?;
    swap(&info)
}

#[cfg(any(target_os = "linux", all(test, unix)))]
fn swap(info: &str) -> Option<(u64, u64)> {
    let total = meminfo_bytes(info, "SwapTotal")?;
    Some((total, total.checked_sub(meminfo_bytes(info, "SwapFree")?)?))
}

#[cfg(not(any(target_os = "macos", target_os = "linux")))]
fn host_swap() -> Option<(u64, u64)> {
    None
}

#[cfg(target_os = "linux")]
fn host_memory() -> Option<u64> {
    let info = std::fs::read_to_string("/proc/meminfo").ok()?;
    mem_total(&info)
}

#[cfg(target_os = "linux")]
fn host_used() -> Option<u64> {
    let info = std::fs::read_to_string("/proc/meminfo").ok()?;
    mem_used(&info)
}

#[cfg(any(target_os = "linux", all(test, unix)))]
fn meminfo_bytes(info: &str, key: &str) -> Option<u64> {
    let value = info
        .lines()
        .find_map(|line| line.strip_prefix(key)?.strip_prefix(':'))?;
    value
        .trim()
        .strip_suffix("kB")?
        .trim()
        .parse::<u64>()
        .ok()?
        .checked_mul(1024)
}

#[cfg(any(target_os = "linux", all(test, unix)))]
fn mem_total(info: &str) -> Option<u64> {
    meminfo_bytes(info, "MemTotal").filter(|bytes| *bytes > 0)
}

#[cfg(any(target_os = "linux", all(test, unix)))]
fn mem_used(info: &str) -> Option<u64> {
    mem_total(info)?.checked_sub(meminfo_bytes(info, "MemAvailable")?)
}

#[cfg(not(any(target_os = "macos", target_os = "linux")))]
fn host_memory() -> Option<u64> {
    None
}

#[cfg(not(any(target_os = "macos", target_os = "linux")))]
fn host_used() -> Option<u64> {
    None
}

#[cfg(all(test, unix))]
mod tests;
