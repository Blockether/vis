//! Test-only heap census for the browser gateway. Release packages do not contain it.
//!
//! The allocator counts live blocks by exact size. Two samples after identical
//! work show which block sizes the gateway keeps, and how many of each.

use std::alloc::{GlobalAlloc, Layout, System};
use std::sync::atomic::{AtomicIsize, Ordering};

const EXACT: usize = 4096;
const CLASSES: usize = EXACT + 32;

struct Census;

#[global_allocator]
static ALLOCATOR: Census = Census;

static LIVE_BYTES: AtomicIsize = AtomicIsize::new(0);
static LIVE_BLOCKS: AtomicIsize = AtomicIsize::new(0);
static BY_SIZE: [AtomicIsize; CLASSES] = [const { AtomicIsize::new(0) }; CLASSES];

/// Exact classes up to 4 KiB, then one class for each power of two.
fn class(size: usize) -> usize {
    if size < EXACT {
        size
    } else {
        EXACT
            .saturating_add(usize::BITS.saturating_sub(size.leading_zeros()) as usize)
            .min(CLASSES.saturating_sub(1))
    }
}

fn note(size: usize, sign: isize) {
    let bytes = isize::try_from(size).unwrap_or(isize::MAX);
    LIVE_BYTES.fetch_add(bytes.saturating_mul(sign), Ordering::Relaxed);
    LIVE_BLOCKS.fetch_add(sign, Ordering::Relaxed);
    if let Some(slot) = BY_SIZE.get(class(size)) {
        slot.fetch_add(sign, Ordering::Relaxed);
    }
}

// SAFETY: every call goes to the system allocator with the same layout.
unsafe impl GlobalAlloc for Census {
    unsafe fn alloc(&self, layout: Layout) -> *mut u8 {
        // SAFETY: the caller supplies a valid layout.
        let block = unsafe { System.alloc(layout) };
        if !block.is_null() {
            note(layout.size(), 1);
        }
        block
    }

    unsafe fn alloc_zeroed(&self, layout: Layout) -> *mut u8 {
        // SAFETY: the caller supplies a valid layout.
        let block = unsafe { System.alloc_zeroed(layout) };
        if !block.is_null() {
            note(layout.size(), 1);
        }
        block
    }

    unsafe fn dealloc(&self, block: *mut u8, layout: Layout) {
        note(layout.size(), -1);
        // SAFETY: the block came from this allocator with this layout.
        unsafe { System.dealloc(block, layout) }
    }

    unsafe fn realloc(&self, block: *mut u8, layout: Layout, size: usize) -> *mut u8 {
        // SAFETY: the caller supplies the old layout and a valid new size.
        let next = unsafe { System.realloc(block, layout, size) };
        if !next.is_null() {
            note(layout.size(), -1);
            note(size, 1);
        }
        next
    }
}

/// Live bytes, live blocks and the nonzero size classes as `[size, blocks]`.
pub(crate) fn sample() -> serde_json::Value {
    let classes: Vec<_> = BY_SIZE
        .iter()
        .enumerate()
        .filter_map(|(at, slot)| {
            let blocks = slot.load(Ordering::Relaxed);
            let size = if at < EXACT {
                at
            } else {
                1usize << at.saturating_sub(EXACT).saturating_sub(1).min(63)
            };
            (blocks != 0).then_some(serde_json::json!([size, blocks]))
        })
        .collect();
    serde_json::json!({
        "live_bytes": LIVE_BYTES.load(Ordering::Relaxed),
        "live_blocks": LIVE_BLOCKS.load(Ordering::Relaxed),
        "memory_bytes": core::arch::wasm32::memory_size(0).saturating_mul(65_536),
        "classes": classes,
    })
}
