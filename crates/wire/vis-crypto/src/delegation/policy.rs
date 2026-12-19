//! Scalar decisions shared by grant validation and chain admission.

pub(super) fn active(issued: u64, expires: u64, now: u64) -> bool {
    issued <= now && now < expires && expires <= 9_007_199_254_740_991
}

pub(super) fn narrows(
    depth: u8,
    issued: u64,
    expires: u64,
    parent_depth: u8,
    parent_issued: u64,
    parent_expires: u64,
) -> bool {
    depth < parent_depth && issued >= parent_issued && expires <= parent_expires
}

pub(super) fn permits(same_key: bool, delegable: bool, delegate: bool) -> bool {
    same_key && (!delegate || delegable)
}

// The first grant consumes no hop. The caller has already split it off.
pub(super) fn fits(depth: usize, limit: usize, hops: usize) -> bool {
    depth <= limit && hops <= depth
}

pub(super) fn sufficient(depth: usize, remaining: usize, delegate: bool) -> bool {
    depth >= remaining && (!delegate || depth > remaining)
}
