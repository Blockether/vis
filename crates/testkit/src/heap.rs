//! Count the heap requests of a piece of code. The count is exact, so a test can hold a limit.
//!
//! ```ignore
//! #[cfg(test)]
//! #[global_allocator]
//! static HEAP: vis_testkit::heap::Counting = vis_testkit::heap::Counting;
//!
//! let (rows, used) = vis_testkit::heap::used(|| read_rows(&db));
//! assert!(used.requests <= 40, "{used:?}");
//! ```

use std::alloc::{GlobalAlloc, Layout, System};
use std::cell::Cell;

/// The heap requests of one thread. A larger block for a growing vector is one more request.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct Used {
    pub requests: usize,
    pub bytes: usize,
}

thread_local! {
    static USED: Cell<Used> = const { Cell::new(Used { requests: 0, bytes: 0 }) };
}

/// The system allocator with a count for each thread.
#[derive(Debug)]
pub struct Counting;

fn note(bytes: usize) {
    // The cell has no destructor, so it is also there while a thread ends.
    let now = USED.get();
    USED.set(Used {
        requests: now.requests.wrapping_add(1),
        bytes: now.bytes.wrapping_add(bytes),
    });
}

// SAFETY: each call goes to the system allocator with the same arguments. The count is a plain
// cell of the thread without a destructor, so it asks for no memory itself.
unsafe impl GlobalAlloc for Counting {
    unsafe fn alloc(&self, layout: Layout) -> *mut u8 {
        note(layout.size());
        // SAFETY: the caller keeps the contract of `GlobalAlloc::alloc`.
        unsafe { System.alloc(layout) }
    }

    unsafe fn alloc_zeroed(&self, layout: Layout) -> *mut u8 {
        note(layout.size());
        // SAFETY: the caller keeps the contract of `GlobalAlloc::alloc_zeroed`.
        unsafe { System.alloc_zeroed(layout) }
    }

    unsafe fn realloc(&self, block: *mut u8, layout: Layout, size: usize) -> *mut u8 {
        note(size);
        // SAFETY: the caller keeps the contract of `GlobalAlloc::realloc`.
        unsafe { System.realloc(block, layout, size) }
    }

    unsafe fn dealloc(&self, block: *mut u8, layout: Layout) {
        // SAFETY: the caller keeps the contract of `GlobalAlloc::dealloc`.
        unsafe { System.dealloc(block, layout) }
    }
}

/// Run `work` and count what this thread asked the heap for. Work on other threads is not in it.
///
/// The first call of some code also fills its caches. Run it once before when that is not the subject.
///
/// # Panics
///
/// When the test binary does not use [`Counting`]. Each limit would hold there.
pub fn used<T>(work: impl FnOnce() -> T) -> (T, Used) {
    let idle = USED.get();
    drop(std::hint::black_box(Box::new(0_u8)));
    let before = USED.get();
    assert_ne!(idle, before, "`Counting` is not the allocator of this test");
    let out = work();
    let after = USED.get();
    let used = Used {
        requests: after.requests.wrapping_sub(before.requests),
        bytes: after.bytes.wrapping_sub(before.bytes),
    };
    (out, used)
}

/// Run `work` without a count: a check inside the code that a test measures.
pub(crate) fn uncounted<T>(work: impl FnOnce() -> T) -> T {
    let before = USED.get();
    let out = work();
    USED.set(before);
    out
}
