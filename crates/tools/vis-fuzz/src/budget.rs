//! The fixed resource budgets every decoder runs under.

use std::alloc::{GlobalAlloc, Layout, System};
use std::io::Write;
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};

/// Length budget: the largest input a target reads.
pub const MAX_INPUT_BYTES: usize = 96 * 1024;
/// Allocation budget: live heap bytes a target may hold above its starting point.
pub const MAX_ALLOC_BYTES: usize = 8 * 1024 * 1024;
/// Recursion budget: the deepest JSON nesting a target accepts. Deeper text is rejected.
pub const MAX_DEPTH: usize = 128;
/// Expansion budget handed to the decoders that write into memory.
pub const MAX_DECODED_BYTES: usize = 1024 * 1024;

static LIVE: AtomicUsize = AtomicUsize::new(0);
static BASE: AtomicUsize = AtomicUsize::new(0);
static ARMED: AtomicBool = AtomicBool::new(false);
/// Set while the allocator reports, so a report that allocates cannot recurse.
static REPORTING: AtomicBool = AtomicBool::new(false);

/// Counts live heap bytes and aborts once an armed run passes the budget.
#[derive(Debug)]
pub struct Counting;

#[global_allocator]
static ALLOCATOR: Counting = Counting;

impl Counting {
    fn grown(size: usize) {
        let live = LIVE.fetch_add(size, Ordering::Relaxed).saturating_add(size);
        if ARMED.load(Ordering::Relaxed)
            && live > BASE.load(Ordering::Relaxed).saturating_add(MAX_ALLOC_BYTES)
        {
            // No formatting here: the allocator must not allocate to report.
            // A nested call on the report path skips the message and aborts.
            if !REPORTING.swap(true, Ordering::Relaxed) {
                // The process aborts even if stderr is unavailable.
                drop(std::io::stderr().write_all(b"vis-fuzz: allocation budget exceeded\n"));
            }
            std::process::abort();
        }
    }
}

// SAFETY: All allocations use System. Accounting never changes the returned pointers.
unsafe impl GlobalAlloc for Counting {
    unsafe fn alloc(&self, layout: Layout) -> *mut u8 {
        // SAFETY: The caller supplies a valid allocation layout.
        let pointer = unsafe { System.alloc(layout) };
        if !pointer.is_null() {
            Self::grown(layout.size());
        }
        pointer
    }

    unsafe fn alloc_zeroed(&self, layout: Layout) -> *mut u8 {
        // SAFETY: The caller supplies a valid allocation layout.
        let pointer = unsafe { System.alloc_zeroed(layout) };
        if !pointer.is_null() {
            Self::grown(layout.size());
        }
        pointer
    }

    unsafe fn dealloc(&self, pointer: *mut u8, layout: Layout) {
        LIVE.fetch_sub(layout.size(), Ordering::Relaxed);
        // SAFETY: The pointer and original layout come from System.
        unsafe { System.dealloc(pointer, layout) };
    }

    unsafe fn realloc(&self, pointer: *mut u8, layout: Layout, size: usize) -> *mut u8 {
        // SAFETY: The caller supplies the original allocation and a valid new size.
        let moved = unsafe { System.realloc(pointer, layout, size) };
        if !moved.is_null() {
            if size >= layout.size() {
                Self::grown(size.saturating_sub(layout.size()));
            } else {
                LIVE.fetch_sub(layout.size().saturating_sub(size), Ordering::Relaxed);
            }
        }
        moved
    }
}

/// True when `data` is within the length budget.
pub fn admits(data: &[u8]) -> bool {
    data.len() <= MAX_INPUT_BYTES
}

/// Run one target on one input under the budgets.
pub fn run(data: &[u8], target: fn(&[u8])) {
    if !admits(data) {
        return;
    }
    BASE.store(LIVE.load(Ordering::Relaxed), Ordering::Relaxed);
    ARMED.store(true, Ordering::Relaxed);
    target(data);
    ARMED.store(false, Ordering::Relaxed);
}
