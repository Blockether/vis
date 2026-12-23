//! The one lock for state that several tasks share.
//!
//! Take it, read or change the value, and drop the guard before any `await`.
//! A debug build panics when a thread takes a lock that it already holds. The
//! message names the line of the first holder. A release build would wait forever.

use std::{
    fmt,
    ops::{Deref, DerefMut},
};

#[cfg(debug_assertions)]
use std::{
    panic::Location,
    thread::{self, ThreadId},
};

#[derive(Default)]
pub struct Lock<T: ?Sized> {
    #[cfg(debug_assertions)]
    holder: parking_lot::Mutex<Option<(ThreadId, &'static Location<'static>)>>,
    value: parking_lot::Mutex<T>,
}

/// Access to the value of a [`Lock`]. It cannot move to another thread, so a
/// future that keeps it over an `await` cannot move either.
#[must_use = "the lock opens again when the guard drops"]
pub struct Guard<'a, T: ?Sized> {
    // The holder clears first. Else the next holder could lose its mark.
    #[cfg(debug_assertions)]
    _mark: Mark<'a>,
    value: parking_lot::MutexGuard<'a, T>,
}

#[cfg(debug_assertions)]
struct Mark<'a>(&'a parking_lot::Mutex<Option<(ThreadId, &'static Location<'static>)>>);

#[cfg(debug_assertions)]
impl Drop for Mark<'_> {
    fn drop(&mut self) {
        *self.0.lock() = None;
    }
}

impl<T> Lock<T> {
    pub const fn new(value: T) -> Self {
        Self {
            #[cfg(debug_assertions)]
            holder: parking_lot::Mutex::new(None),
            value: parking_lot::Mutex::new(value),
        }
    }

    pub fn into_inner(self) -> T {
        self.value.into_inner()
    }

    /// Put a new value in and return the old one.
    #[track_caller]
    pub fn replace(&self, value: T) -> T {
        std::mem::replace(&mut *self.lock(), value)
    }

    /// Put a new value in. The old value drops after the lock is open again.
    #[track_caller]
    pub fn set(&self, value: T) {
        drop(self.replace(value));
    }

    #[track_caller]
    pub fn get(&self) -> T
    where
        T: Copy,
    {
        *self.lock()
    }

    #[track_caller]
    pub fn take(&self) -> T
    where
        T: Default,
    {
        self.replace(T::default())
    }
}

impl<T: ?Sized> Lock<T> {
    /// Wait for the lock.
    ///
    /// # Panics
    ///
    /// In a debug build, when this thread already holds this lock.
    #[track_caller]
    pub fn lock(&self) -> Guard<'_, T> {
        #[cfg(debug_assertions)]
        self.refuse_second_lock();
        let value = self.value.lock();
        #[cfg(debug_assertions)]
        {
            *self.holder.lock() = Some((thread::current().id(), Location::caller()));
        }
        Guard {
            #[cfg(debug_assertions)]
            _mark: Mark(&self.holder),
            value,
        }
    }

    pub fn get_mut(&mut self) -> &mut T {
        self.value.get_mut()
    }

    #[cfg(debug_assertions)]
    #[track_caller]
    fn refuse_second_lock(&self) {
        let holder = *self.holder.lock();
        if let Some((thread, place)) = holder {
            assert!(
                thread != thread::current().id(),
                "this thread already holds the lock, taken at {place}"
            );
        }
    }
}

impl<T: ?Sized> Deref for Guard<'_, T> {
    type Target = T;

    fn deref(&self) -> &T {
        &self.value
    }
}

impl<T: ?Sized> DerefMut for Guard<'_, T> {
    fn deref_mut(&mut self) -> &mut T {
        &mut self.value
    }
}

impl<T> From<T> for Lock<T> {
    fn from(value: T) -> Self {
        Self::new(value)
    }
}

impl<T: ?Sized + fmt::Debug> fmt::Debug for Lock<T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let mut shown = f.debug_struct("Lock");
        match self.value.try_lock() {
            Some(value) => shown.field("value", &&*value),
            None => shown.field("value", &format_args!("<locked>")),
        };
        shown.finish()
    }
}

impl<T: ?Sized + fmt::Debug> fmt::Debug for Guard<'_, T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Debug::fmt(&**self, f)
    }
}

#[cfg(test)]
mod tests {
    use super::Lock;
    use std::{
        panic::{AssertUnwindSafe, catch_unwind},
        sync::Arc,
        thread,
    };

    #[test]
    fn changes_reach_other_threads() {
        let count = Arc::new(Lock::new(0));
        let workers: Vec<_> = (0..4)
            .map(|_| {
                let count = Arc::clone(&count);
                thread::spawn(move || {
                    for _ in 0..1_000 {
                        *count.lock() += 1;
                    }
                })
            })
            .collect();
        for worker in workers {
            worker.join().unwrap();
        }
        assert_eq!(count.get(), 4_000);
    }

    #[test]
    fn short_forms_leave_the_lock_open() {
        let names = Lock::new(vec!["a"]);
        names.set(vec!["b"]);
        assert_eq!(names.replace(vec!["c"]), ["b"]);
        assert_eq!(names.take(), ["c"]);
        assert!(names.lock().is_empty());
        assert_eq!(names.into_inner(), [""; 0]);
    }

    #[test]
    fn a_dropped_value_may_use_its_own_lock() {
        struct Entry(Arc<Lock<Option<Entry>>>);
        impl Drop for Entry {
            fn drop(&mut self) {
                assert!(self.0.lock().is_none());
            }
        }
        let slot = Arc::new(Lock::new(None));
        slot.set(Some(Entry(Arc::clone(&slot))));
        slot.set(None);
    }

    #[cfg(debug_assertions)]
    #[test]
    fn a_second_lock_on_one_thread_names_the_first_place() {
        let value = Lock::new(1);
        let first = value.lock();
        let line = line!() - 1;
        let failure = catch_unwind(AssertUnwindSafe(|| *value.lock())).unwrap_err();
        let message = failure.downcast_ref::<String>().unwrap();
        assert!(
            message.contains(&format!("{}:{line}:", file!())),
            "{message}"
        );
        assert_eq!(*first, 1);
        drop(first);
        assert_eq!(*value.lock(), 1);
    }

    #[test]
    fn a_panic_with_the_lock_leaves_it_usable() {
        let value = Lock::new(1);
        let failed = catch_unwind(AssertUnwindSafe(|| {
            *value.lock() = 2;
            let _held = value.lock();
            panic!("while locked");
        }));
        assert!(failed.is_err());
        assert_eq!(value.get(), 2);
    }
}
