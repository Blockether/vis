//! The CPU time of the gateway threads, of its processes and of the whole computer.

use std::collections::{BTreeMap, BTreeSet};
use std::time::{Duration, Instant};

/// One reading. The difference of two readings gives the use between them.
#[derive(Debug)]
pub(super) struct Reading {
    at: Instant,
    /// The group and the CPU seconds of each gateway thread.
    threads: BTreeMap<u64, (&'static str, f64)>,
    /// The CPU seconds of the gateway, of its children, and of everything that the bench started.
    gateway: f64,
    children: f64,
    ours: f64,
    /// Busy CPU seconds of the computer.
    busy: f64,
}

/// CPU use between two readings, in cores. 1.0 is one core that is always busy.
#[derive(Debug)]
pub(super) struct Use {
    pub(super) groups: BTreeMap<&'static str, f64>,
    pub(super) gateway: f64,
    pub(super) children: f64,
    /// Work on this computer that the bench did not start.
    pub(super) foreign: f64,
}

/// The parent and the CPU seconds of a process.
type Processes = BTreeMap<u32, (u32, f64)>;

impl Reading {
    pub(super) fn take(gateway: u32) -> Self {
        let table = system::processes();
        let sum = |pids: &BTreeSet<u32>| {
            let rows = pids.iter().filter_map(|pid| table.get(pid));
            rows.map(|(_, cpu)| cpu).sum::<f64>()
        };
        let own = table.get(&gateway).map_or(0.0, |(_, cpu)| *cpu);
        Self {
            at: Instant::now(),
            threads: system::threads(gateway),
            gateway: own,
            children: sum(&tree(&table, gateway)) - own,
            ours: sum(&tree(&table, std::process::id())),
            busy: system::busy(),
        }
    }

    pub(super) fn since(&self, start: &Self) -> Use {
        let wall = self.at.duration_since(start.at).as_secs_f64().max(1e-6);
        let mut groups = BTreeMap::from([("main", 0.0), ("store", 0.0), ("pool", 0.0)]);
        for (id, (group, cpu)) in &self.threads {
            let before = start.threads.get(id).map_or(0.0, |(_, cpu)| *cpu);
            *groups.entry(group).or_default() += (cpu - before) / wall;
        }
        let ours = self.ours - start.ours;
        Use {
            groups,
            gateway: (self.gateway - start.gateway) / wall,
            children: ((self.children - start.children) / wall).max(0.0),
            foreign: ((self.busy - start.busy - ours) / wall).max(0.0),
        }
    }
}

/// Wait until programs use fewer than `cores`, or until `limit` ends. The bench is idle then.
pub(super) fn wait_for_quiet(cores: f64, limit: Duration) {
    let begin = Instant::now();
    while begin.elapsed() < limit {
        let (start, busy) = (Instant::now(), system::busy());
        std::thread::sleep(Duration::from_millis(150));
        if (system::busy() - busy) / start.elapsed().as_secs_f64() < cores {
            return;
        }
    }
}

/// `root` and all its descendants.
fn tree(table: &Processes, root: u32) -> BTreeSet<u32> {
    let mut found = BTreeSet::from([root]);
    loop {
        let before = found.len();
        for (pid, (parent, _)) in table {
            if found.contains(parent) {
                found.insert(*pid);
            }
        }
        if found.len() == before {
            return found;
        }
    }
}

/// Read the output of `ps -o pid=,ppid=,time=`.
#[cfg(any(test, target_os = "macos"))]
fn parse_processes(text: &str) -> Processes {
    let row = |line: &str| {
        let mut words = line.split_whitespace();
        let (pid, parent) = (words.next()?.parse().ok()?, words.next()?.parse().ok()?);
        let (days, time) = words
            .next()
            .map(|t| t.split_once('-').unwrap_or(("0", t)))?;
        let seconds = time.split(':').try_fold(0.0, |sum, part| {
            Some(sum * 60.0 + part.parse::<f64>().ok()?)
        })?;
        Some((
            pid,
            (parent, days.parse::<f64>().ok()? * 86_400.0 + seconds),
        ))
    };
    text.lines().filter_map(row).collect()
}

/// Read `/proc/<pid>/stat`. The name of the program can hold spaces and brackets.
#[cfg(any(test, not(target_os = "macos")))]
fn parse_stat(text: &str) -> Option<(u32, f64)> {
    const TICKS_PER_SECOND: f64 = 100.0;
    let (_, rest) = text.rsplit_once(')')?;
    let mut words = rest.split_whitespace().skip(1);
    let parent = words.next()?.parse().ok()?;
    // User and system time are the fields 14 and 15.
    let user: f64 = words.nth(9)?.parse().ok()?;
    let kernel: f64 = words.next()?.parse().ok()?;
    Some((parent, (user + kernel) / TICKS_PER_SECOND))
}

/// The group of a thread, from its name.
fn group(is_main: bool, name: &str) -> &'static str {
    if is_main {
        "main"
    } else if name.starts_with("vis-store") {
        "store"
    } else if name.starts_with("vis-gateway") || name.starts_with("tokio") {
        "pool"
    } else {
        "other"
    }
}

/// The 1-minute load average.
pub(super) fn load() -> f64 {
    let mut loads = [0.0; 3];
    // SAFETY: the array has room for the three values.
    unsafe { libc::getloadavg(loads.as_mut_ptr(), 3) };
    round(loads[0])
}

fn round(value: f64) -> f64 {
    (value * 100.0).round() / 100.0
}

#[cfg(target_os = "macos")]
mod system {
    use std::collections::BTreeMap;
    use std::ffi::{CStr, c_int, c_void};

    pub(super) fn processes() -> super::Processes {
        let output = std::process::Command::new("ps")
            .args(["-A", "-o", "pid=,ppid=,time="])
            .output()
            .map(|output| output.stdout)
            .unwrap_or_default();
        super::parse_processes(&String::from_utf8_lossy(&output))
    }

    /// `PROC_PIDLISTTHREADS` of `sys/proc_info.h`.
    const LIST_THREADS: c_int = 6;

    fn info<T>(pid: u32, flavor: c_int, argument: u64, out: &mut [T]) -> usize {
        let (Ok(pid), Ok(size)) = (pid.try_into(), size_of_val(out).try_into()) else {
            return 0;
        };
        // SAFETY: the kernel writes at most `size` bytes into the slice.
        let bytes = unsafe {
            libc::proc_pidinfo(
                pid,
                flavor,
                argument,
                out.as_mut_ptr().cast::<c_void>(),
                size,
            )
        };
        usize::try_from(bytes)
            .unwrap_or(0)
            .checked_div(size_of::<T>())
            .unwrap_or(0)
    }

    pub(super) fn threads(pid: u32) -> BTreeMap<u64, (&'static str, f64)> {
        let mut ids = [0_u64; 1024];
        let count = info(pid, LIST_THREADS, 0, &mut ids);
        let mut found = BTreeMap::new();
        for (index, id) in ids.into_iter().take(count).enumerate() {
            // SAFETY: zero is a valid value for each field of this plain C struct.
            let mut row: [libc::proc_threadinfo; 1] = unsafe { std::mem::zeroed() };
            if info(pid, libc::PROC_PIDTHREADINFO, id, &mut row) == 0 {
                continue;
            }
            let [row] = row;
            // SAFETY: the kernel ends the name with a zero byte.
            let name = unsafe { CStr::from_ptr(row.pth_name.as_ptr()) }.to_string_lossy();
            let time =
                super::Duration::from_nanos(row.pth_user_time.saturating_add(row.pth_system_time));
            let group = super::group(index == 0, &name);
            found.insert(id, (group, time.as_secs_f64()));
        }
        found
    }

    #[expect(deprecated, reason = "libc has no other name for the host port")]
    pub(super) fn busy() -> f64 {
        const TICKS_PER_SECOND: f64 = 100.0;
        // User, system, idle and nice ticks.
        let mut ticks = [0_u32; 4];
        let mut count = 4;
        // SAFETY: the call takes no argument and returns a port name.
        let host = unsafe { libc::mach_host_self() };
        // SAFETY: the kernel writes at most `count` integers into the array.
        unsafe {
            libc::host_statistics(
                host,
                libc::HOST_CPU_LOAD_INFO,
                ticks.as_mut_ptr().cast(),
                &raw mut count,
            );
        }
        let [user, system, _, nice] = ticks.map(f64::from);
        (user + system + nice) / TICKS_PER_SECOND
    }
}

#[cfg(not(target_os = "macos"))]
mod system {
    use std::collections::BTreeMap;
    use std::fs;

    /// `ps` of Linux gives whole seconds only.
    pub(super) fn processes() -> super::Processes {
        let folder = fs::read_dir("/proc").into_iter().flatten();
        let row = |entry: fs::DirEntry| {
            let pid = entry.file_name().to_str()?.parse().ok()?;
            let text = fs::read_to_string(entry.path().join("stat")).ok()?;
            Some((pid, super::parse_stat(&text)?))
        };
        folder.flatten().filter_map(row).collect()
    }

    pub(super) fn threads(pid: u32) -> BTreeMap<u64, (&'static str, f64)> {
        let folder = fs::read_dir(format!("/proc/{pid}/task"))
            .into_iter()
            .flatten();
        let row = |entry: fs::DirEntry| {
            let id: u64 = entry.file_name().to_str()?.parse().ok()?;
            let name = fs::read_to_string(entry.path().join("comm")).ok()?;
            let times = fs::read_to_string(entry.path().join("schedstat")).ok()?;
            let nanos: f64 = times.split_whitespace().next()?.parse().ok()?;
            let group = super::group(id == u64::from(pid), name.trim());
            Some((id, (group, nanos / 1e9)))
        };
        folder.flatten().filter_map(row).collect()
    }

    pub(super) fn busy() -> f64 {
        const TICKS_PER_SECOND: f64 = 100.0;
        let text = fs::read_to_string("/proc/stat").unwrap_or_default();
        // User, nice, system, idle, wait, interrupt and soft interrupt ticks.
        let ticks: Vec<f64> = text
            .lines()
            .next()
            .unwrap_or_default()
            .split_whitespace()
            .skip(1)
            .filter_map(|word| word.parse().ok())
            .collect();
        let idle: f64 = ticks.iter().skip(3).take(2).sum();
        (ticks.iter().take(8).sum::<f64>() - idle) / TICKS_PER_SECOND
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_process_table_gives_trees_and_seconds() {
        let table = parse_processes("  1 0 1-00:00:01\n 20 1 1:02.50\n 21 20 0:01.25\nbad\n");
        assert_eq!(table[&1], (0, 86_401.0));
        assert_eq!(table[&20], (1, 62.5));
        assert_eq!(tree(&table, 20), BTreeSet::from([20, 21]));
    }

    #[test]
    fn the_stat_of_a_process_gives_its_parent_and_seconds() {
        let text = "42 (my (odd) name) S 7 42 42 0 -1 4194560 1 2 3 4 150 25 9 9 20 0 1 0 5";
        assert_eq!(parse_stat(text), Some((7, 1.75)));
        assert_eq!(parse_stat("42 (short) S 7"), None);
    }

    #[test]
    fn a_reading_counts_the_work_of_this_process() {
        let pid = std::process::id();
        let start = Reading::take(pid);
        // A busy machine gives this process less than its share, so work until it counts.
        let begin = Instant::now();
        let used = loop {
            let round = Instant::now();
            while round.elapsed().as_millis() < 300 {
                std::hint::black_box(round);
            }
            let used = Reading::take(pid).since(&start);
            if used.gateway > 0.2 || begin.elapsed().as_secs() >= 20 {
                break used;
            }
        };
        assert!(used.gateway > 0.2, "{used:?}");
        assert!(used.groups.values().sum::<f64>() > 0.2, "{used:?}");
    }
}
