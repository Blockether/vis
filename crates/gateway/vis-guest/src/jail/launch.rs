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
    #[must_use]
    pub const fn new(kind: c_int, target: c_int, value: i64, hard: i64) -> Self {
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
