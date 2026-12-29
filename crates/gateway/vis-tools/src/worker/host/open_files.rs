//! The soft limit of open files of this process. Each child gets the same limit.

use rustix::process::{Resource, Rlimit, getrlimit, setrlimit};

/// Enough for the sockets, the store, the workers and the mounts of one jail.
pub const PLENTY: u64 = 65_536;
/// macOS refuses a value above `kern.maxfilesperproc`. This one always passes.
const MACOS_DEFAULT: u64 = 10_240;

/// Raise the soft limit to `wanted`, but never above the hard limit. It never goes
/// down. Return the limit that is now in force.
pub fn raise(wanted: u64) -> u64 {
    let limit = getrlimit(Resource::Nofile);
    let current = limit.current.unwrap_or(u64::MAX);
    let wanted = wanted.min(limit.maximum.unwrap_or(u64::MAX));
    for value in [wanted, wanted.min(MACOS_DEFAULT)] {
        if value <= current {
            break;
        }
        let next = Rlimit {
            current: Some(value),
            maximum: limit.maximum,
        };
        if setrlimit(Resource::Nofile, next).is_ok() {
            return value;
        }
    }
    current
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_limit_goes_up_to_the_hard_limit_and_never_down() {
        let before = raise(0);
        let hard = getrlimit(Resource::Nofile).maximum.unwrap_or(u64::MAX);
        let wanted = before
            .saturating_add(1)
            .min(hard)
            .min(MACOS_DEFAULT.max(before));
        assert_eq!(raise(wanted), wanted);
        assert_eq!(raise(1), wanted);
        assert_eq!(getrlimit(Resource::Nofile).current, Some(wanted));
        assert!(raise(u64::MAX) <= hard);
    }
}
