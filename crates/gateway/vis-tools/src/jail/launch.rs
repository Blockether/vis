//! The structs of `visjail_spawn_v2`, as the pinned visjail.h (ABI 2) lays them out.

use std::ffi::c_int;

/// `visjail_launch_op`: one step of the child before the program starts.
#[repr(C)]
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct LaunchStep {
    kind: c_int,
    target: c_int,
    value: i64,
    hard: i64,
}

impl LaunchStep {
    /// Start a new process group.
    #[must_use]
    pub const fn set_pgid() -> Self {
        Self::new(1, 0, 0, 0)
    }

    /// Set the file mode creation mask.
    #[must_use]
    pub fn umask(mask: u32) -> Self {
        Self::new(2, 0, i64::from(mask), 0)
    }

    /// Set the limits of a native resource number.
    #[must_use]
    pub const fn rlimit(resource: c_int, soft: i64, hard: i64) -> Self {
        Self::new(3, resource, soft, hard)
    }

    /// Restore the default action of a native signal number.
    #[must_use]
    pub const fn reset_signal(signal: c_int) -> Self {
        Self::new(4, signal, 0, 0)
    }

    /// Raise the niceness.
    #[must_use]
    pub fn nice(step: i32) -> Self {
        Self::new(5, 0, i64::from(step), 0)
    }

    const fn new(kind: c_int, target: c_int, value: i64, hard: i64) -> Self {
        Self {
            kind,
            target,
            value,
            hard,
        }
    }
}

/// `visjail_fd`: a descriptor of the host and its number in the child. On Windows
/// both are handle values.
#[repr(C)]
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(super) struct PassedFd {
    pub source: c_int,
    pub target: c_int,
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_launch_step_has_the_codes_of_the_c_abi() {
        for (step, kind, target, value, hard) in [
            (LaunchStep::set_pgid(), 1, 0, 0, 0),
            (LaunchStep::umask(0o077), 2, 0, 0o077, 0),
            (LaunchStep::rlimit(7, 128, 256), 3, 7, 128, 256),
            (LaunchStep::reset_signal(13), 4, 13, 0, 0),
            (LaunchStep::nice(5), 5, 0, 5, 0),
        ] {
            let expected = LaunchStep {
                kind,
                target,
                value,
                hard,
            };
            assert_eq!(step, expected);
        }
    }
}
