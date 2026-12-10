//! Tell when the machine is short of memory, so that idle models unload
//! before the system swaps.
//!
//! - macOS: the kernel memory pressure level (`kern.memorystatus_vm_pressure_level`),
//!   the same level that the dispatch memory pressure source reports. Critical only:
//!   a Mac that uses swap reports warn for long periods.
//! - Linux: `/proc/pressure/memory` (PSI) "some avg10" at 10 % or more, or less
//!   than `FLOOR` bytes in `MemAvailable`.
//! - Other systems: no signal.

/// Treat less available memory than this as pressure on Linux.
#[cfg(any(target_os = "linux", test))]
const FLOOR: u64 = 1 << 30;

/// True when the machine reports memory pressure now.
pub(crate) fn now() -> bool {
    #[cfg(target_os = "macos")]
    return darwin(darwin_level());
    #[cfg(target_os = "linux")]
    return linux(
        &std::fs::read_to_string("/proc/pressure/memory").unwrap_or_default(),
        &std::fs::read_to_string("/proc/meminfo").unwrap_or_default(),
    );
    #[cfg(not(any(target_os = "macos", target_os = "linux")))]
    false
}

/// True when `bytes` more would leave the machine short of memory.
pub(crate) fn would_press(bytes: u64) -> bool {
    #[cfg(target_os = "linux")]
    {
        let meminfo = std::fs::read_to_string("/proc/meminfo").unwrap_or_default();
        if available(&meminfo).is_some_and(|free| free < bytes.saturating_add(FLOOR)) {
            return true;
        }
    }
    let _ = bytes;
    now()
}

/// True for the critical level (4). Normal is 1 and warn is 2.
#[cfg(any(target_os = "macos", test))]
fn darwin(level: i32) -> bool {
    level >= 4
}

#[cfg(target_os = "macos")]
fn darwin_level() -> i32 {
    let mut level: i32 = 0;
    let mut size = size_of::<i32>();
    // SAFETY: the name is NUL-terminated and the output buffer is one i32.
    let status = unsafe {
        libc::sysctlbyname(
            c"kern.memorystatus_vm_pressure_level".as_ptr(),
            std::ptr::from_mut(&mut level).cast(),
            &raw mut size,
            std::ptr::null_mut(),
            0,
        )
    };
    if status == 0 { level } else { 0 }
}

#[cfg(any(target_os = "linux", test))]
fn linux(psi: &str, meminfo: &str) -> bool {
    let some = psi
        .lines()
        .find_map(|line| line.strip_prefix("some "))
        .and_then(|fields| {
            fields
                .split_whitespace()
                .find_map(|field| field.strip_prefix("avg10="))
        })
        .and_then(|value| value.parse::<f64>().ok());
    some.is_some_and(|avg| avg >= 10.0) || available(meminfo).is_some_and(|free| free < FLOOR)
}

#[cfg(any(target_os = "linux", test))]
fn available(meminfo: &str) -> Option<u64> {
    meminfo
        .lines()
        .find_map(|line| line.strip_prefix("MemAvailable:"))
        .and_then(|rest| rest.split_whitespace().next())
        .and_then(|kib| kib.parse::<u64>().ok())
        .map(|kib| kib.saturating_mul(1024))
}

#[cfg(test)]
mod tests {
    use super::*;

    const ROOMY: &str = "MemTotal: 32000000 kB\nMemAvailable:   16000000 kB\n";

    #[test]
    fn linux_reads_psi_and_the_available_floor() {
        let calm = "some avg10=0.50 avg60=0.10 avg300=0.00 total=1\nfull avg10=0.00 avg60=0.00 avg300=0.00 total=0\n";
        let busy = "some avg10=23.10 avg60=4.00 avg300=1.00 total=99\n";
        for (psi, meminfo, expected) in [
            (calm, ROOMY, false),
            (busy, ROOMY, true),
            (calm, "MemAvailable:     400000 kB\n", true),
            ("", "", false),
        ] {
            assert_eq!(linux(psi, meminfo), expected, "{psi:?}, {meminfo:?}");
        }
        assert_eq!(available(ROOMY), Some(16_000_000 * 1024));
    }

    #[test]
    fn darwin_warn_is_not_pressure() {
        assert!(!darwin(1));
        assert!(!darwin(2), "warn is routine on a Mac that uses swap");
        assert!(darwin(4));
    }

    #[cfg(target_os = "macos")]
    #[test]
    fn darwin_reports_a_known_level() {
        assert!(
            matches!(darwin_level(), 1 | 2 | 4),
            "level {}",
            darwin_level()
        );
    }
}
