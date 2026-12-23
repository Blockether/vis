//! A read belongs to one generation. A slot belongs to the worker until it exits.

use crate::{ATTACH_MATERIALIZE_MS, ATTACH_MATERIALIZE_READS, Event, Sleep, StreamClock};
use std::{
    future::Future,
    pin::Pin,
    sync::{
        Arc,
        atomic::{AtomicBool, AtomicUsize, Ordering::Relaxed},
    },
    task::{Context, Poll},
};

#[derive(Debug)]
pub enum AttachRead {
    Range { sid: String, after: u64, head: u64 },
    Reference { sid: String, seq: u64 },
}

/// Move this into the host worker, not into the response future that waits for it.
#[derive(Debug)]
pub struct AttachReadPermit {
    workers: Arc<AtomicUsize>,
    cancelled: Arc<AtomicBool>,
}

impl AttachReadPermit {
    pub fn cancelled(&self) -> bool {
        self.cancelled.load(Relaxed)
    }
}

impl Drop for AttachReadPermit {
    fn drop(&mut self) {
        self.workers.fetch_sub(1, Relaxed);
    }
}

pub type AttachReadFuture = Pin<Box<dyn Future<Output = Option<Vec<Event>>>>>;
/// Return `None` when the captured events do not need journal I/O.
pub type AttachReader =
    Arc<dyn Fn(AttachRead, AttachReadPermit) -> Option<AttachReadFuture> + Send + Sync>;

#[derive(Default)]
pub(crate) struct ReadSlots {
    reader: Option<AttachReader>,
    workers: Option<Arc<AtomicUsize>>,
}

pub(crate) enum ReadStart {
    Memory,
    AtLimit,
    Started(ReadWait),
}

impl ReadSlots {
    pub(crate) fn set_reader(&mut self, reader: AttachReader) {
        self.reader = Some(reader);
    }

    pub(crate) fn start(&mut self, clock: &dyn StreamClock, request: AttachRead) -> ReadStart {
        let Some(reader) = self.reader.as_ref() else {
            return ReadStart::Memory;
        };
        let workers = self.workers.get_or_insert_with(Default::default);
        // Only the stream writer acquires slots. Worker exits can occur anywhere.
        if workers.load(Relaxed) >= ATTACH_MATERIALIZE_READS {
            return ReadStart::AtLimit;
        }
        workers.fetch_add(1, Relaxed);
        let deadline = clock.monotonic_ms().saturating_add(ATTACH_MATERIALIZE_MS);
        let cancelled = Arc::new(AtomicBool::new(false));
        let permit = AttachReadPermit {
            workers: workers.clone(),
            cancelled: cancelled.clone(),
        };
        let Some(read) = reader(request, permit) else {
            return ReadStart::Memory;
        };
        ReadStart::Started(ReadWait {
            read,
            cancelled,
            deadline,
            timer: clock.sleep(deadline.saturating_sub(clock.monotonic_ms())),
        })
    }
}

pub(crate) struct ReadWait {
    read: AttachReadFuture,
    cancelled: Arc<AtomicBool>,
    pub(crate) deadline: u64,
    timer: Sleep,
}

impl ReadWait {
    pub(crate) fn poll(
        &mut self,
        clock: &dyn StreamClock,
        cx: &mut Context<'_>,
    ) -> Poll<Option<Vec<Event>>> {
        if clock.monotonic_ms() >= self.deadline || self.timer.as_mut().poll(cx).is_ready() {
            return Poll::Ready(None);
        }
        let rows = self.read.as_mut().poll(cx);
        if clock.monotonic_ms() >= self.deadline {
            Poll::Ready(None)
        } else {
            rows
        }
    }
}

impl Drop for ReadWait {
    fn drop(&mut self) {
        self.cancelled.store(true, Relaxed);
    }
}
