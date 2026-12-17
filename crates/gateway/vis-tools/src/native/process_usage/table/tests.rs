use super::*;

#[test]
fn partitions_nested_roots_and_excludes_sampler_and_unrelated_processes() {
    let rows = "40 30 1 1 0:01
30 20 2 2 0:02
10 1 4 4 0:04
50 10 8 8 0:08
20 50 16 16 0:16
60 20 32 32 0:32
70 1 64 64 1:04
80 10 128 128 2:08";
    let result = partition(rows, &[30, 20, 20], 10, 80);
    assert!(!result.partial);
    assert_eq!(result.gateway.unwrap().rss_bytes, 4096);
    assert_eq!(result.other.unwrap().rss_bytes, 8192);
    assert_eq!(result.roots[&20].cpu_ms, 48_000);
    assert_eq!(result.roots[&30].cpu_percent, 3.0);
    assert_eq!(result.host_cpu_percent, Some(127.0));
}

#[test]
fn missing_malformed_or_repeated_rows_do_not_inflate_totals() {
    let rows = "10 1 4 4 0:04
20 30 1 1 0:01
30 20 1 1 0:01
30 20 1 1 0:01
40 10 2 NaN 0:02";
    let result = partition(rows, &[20, 40, 50], 10, 80);
    assert!(result.partial);
    assert_eq!(result.roots.len(), 1);
    assert_eq!(result.roots[&20].cpu_ms, 2000);
    assert_eq!(result.other, Some(Usage::default()));
}

#[test]
fn many_nested_roots_and_one_deep_branch() {
    use std::fmt::Write;
    let mut rows = String::new();
    for pid in 1..=50_000 {
        writeln!(rows, "{pid} {} 1 1 0:01", pid - 1).unwrap();
    }
    let roots = (2..=10_001).collect::<Vec<_>>();
    let result = partition(&rows, &roots, 1, 60_000);
    assert!(!result.partial);
    assert_eq!(result.roots.len(), roots.len());
    assert_eq!(result.roots[&10_001].rss_bytes, 40_000 * 1024);
    assert_eq!(
        result.roots.values().map(|u| u.cpu_ms).sum::<u64>(),
        49_999_000
    );
}

#[cfg(any(target_os = "macos", target_os = "linux"))]
#[test]
fn live_host() {
    let result = resource_table(&[]);
    assert!(result.host_memory_bytes.unwrap() > 0);
    assert!(result.host_used_bytes.unwrap() > 0);
    assert!(result.host_used_bytes <= result.host_memory_bytes);
    assert!(result.host_cpu_count.unwrap() > 0);
    assert!(result.host_swap_used_bytes <= result.host_swap_bytes);
    assert!(result.gateway.unwrap().rss_bytes > 0);
}

#[test]
fn linux_memory_in_kib_never_wraps() {
    assert_eq!(
        mem_total("MemTotal:    1024 kB\nMemFree: 1 kB"),
        Some(1_048_576)
    );
    for input in [
        "MemTotal: 0 kB",
        "MemTotal: 18446744073709551615 kB",
        "MemTotal: 1 MB",
        "MemFree: 23 kB",
    ] {
        assert_eq!(mem_total(input), None);
    }
}

#[test]
fn linux_swap_is_total_and_total_minus_free() {
    let info = "SwapTotal: 1024 kB\nSwapFree: 256 kB";
    assert_eq!(swap(info), Some((1024 * 1024, 768 * 1024)));
    assert_eq!(swap("SwapTotal: 0 kB\nSwapFree: 0 kB"), Some((0, 0)));
    assert_eq!(swap("SwapTotal: 1 kB\nSwapFree: 2 kB"), None);
    assert_eq!(swap("SwapTotal: 1 kB"), None);
}

#[test]
fn linux_used_memory_is_total_minus_available() {
    let info = "MemTotal: 1024 kB\nMemFree: 1 kB\nMemAvailable: 256 kB";
    assert_eq!(mem_used(info), Some(768 * 1024));
    assert_eq!(mem_used("MemTotal: 1024 kB\nMemAvailable: 2048 kB"), None);
    assert_eq!(mem_used("MemTotal: 1024 kB"), None);
    assert_eq!(mem_used("MemTotal: 1024 kB\nMemAvailableX: 1 kB"), None);
}

#[test]
fn stalled_child_is_killed_and_reaped() {
    for script in ["exec /bin/sleep 10", "exec 1>&-; exec /bin/sleep 10"] {
        timeout(script);
    }
}

fn timeout(script: &str) {
    let mut child = Command::new("/bin/sh")
        .args(["-c", script])
        .stdout(Stdio::piped())
        .spawn()
        .unwrap();
    let start = Instant::now();
    assert!(collect(&mut child, start + Duration::from_millis(20)).is_none());
    assert!(child.try_wait().unwrap().is_some());
    assert!(start.elapsed() < Duration::from_secs(2));
}
