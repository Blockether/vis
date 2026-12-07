use futures_core::Stream;
use std::{
    pin::Pin,
    task::{Context, Poll, Waker},
};

const CHUNK_LIMIT: usize = 64 * 1024;
pub(crate) type Source = Pin<Box<dyn Stream<Item = Vec<u8>>>>;

#[derive(Default)]
pub(crate) struct Pump {
    source: Option<Source>,
    chunk: Vec<u8>,
    offset: usize,
    waiter: Option<Waker>,
    busy: bool,
}

impl Pump {
    pub(crate) fn new(source: Source) -> Self {
        Self {
            source: Some(source),
            ..Self::default()
        }
    }

    pub(crate) fn begin(&mut self) -> bool {
        !std::mem::replace(&mut self.busy, true)
    }

    pub(crate) fn poll<T>(
        &mut self,
        cx: &mut Context<'_>,
        copy: impl FnOnce(&[u8]) -> T,
    ) -> Poll<Option<T>> {
        if self.offset == self.chunk.len() {
            match self
                .source
                .as_mut()
                .map(|source| source.as_mut().poll_next(cx))
            {
                Some(Poll::Ready(Some(chunk))) => self.chunk = chunk,
                Some(Poll::Pending) => {
                    self.waiter = Some(cx.waker().clone());
                    return Poll::Pending;
                }
                None | Some(Poll::Ready(None)) => {
                    *self = Self::default();
                    return Poll::Ready(None);
                }
            }
        }
        let end = (self.offset + CHUNK_LIMIT).min(self.chunk.len());
        let bytes = copy(&self.chunk[self.offset..end]);
        self.offset = end;
        if end == self.chunk.len() {
            self.chunk = Vec::new();
            self.offset = 0;
        }
        self.waiter = None;
        self.busy = false;
        Poll::Ready(Some(bytes))
    }

    pub(crate) fn wake_waiter(&self) {
        if let Some(waiter) = &self.waiter {
            waiter.wake_by_ref();
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::{
        cell::Cell,
        collections::VecDeque,
        rc::Rc,
        sync::{
            Arc,
            atomic::{AtomicUsize, Ordering},
        },
        task::Wake,
    };

    struct Script {
        parts: VecDeque<Vec<u8>>,
        polls: Rc<Cell<usize>>,
        dropped: Rc<Cell<bool>>,
    }

    impl Stream for Script {
        type Item = Vec<u8>;

        fn poll_next(mut self: Pin<&mut Self>, _: &mut Context<'_>) -> Poll<Option<Self::Item>> {
            self.polls.set(self.polls.get() + 1);
            self.parts
                .pop_front()
                .map_or(Poll::Pending, |part| Poll::Ready(Some(part)))
        }
    }

    impl Drop for Script {
        fn drop(&mut self) {
            self.dropped.set(true);
        }
    }

    #[derive(Default)]
    struct Count(AtomicUsize);

    impl Wake for Count {
        fn wake(self: Arc<Self>) {
            self.0.fetch_add(1, Ordering::Relaxed);
        }
    }

    #[test]
    fn bounds_copies_without_prefetch_and_wakes_a_canceled_pull() {
        let count = Arc::new(Count::default());
        let wake = Waker::from(Arc::clone(&count));
        let mut cx = Context::from_waker(&wake);
        let polls = Rc::new(Cell::new(0));
        let dropped = Rc::new(Cell::new(false));
        let mut pump = Pump::new(Box::pin(Script {
            parts: [vec![7; CHUNK_LIMIT + 1], b": keepalive\n\n".to_vec()].into(),
            polls: Rc::clone(&polls),
            dropped: Rc::clone(&dropped),
        }));
        let copy = <[u8]>::to_vec;
        assert_eq!(polls.get(), 0);
        assert!(pump.begin());
        assert!(!pump.begin());
        assert_eq!(
            pump.poll(&mut cx, copy),
            Poll::Ready(Some(vec![7; CHUNK_LIMIT]))
        );
        assert!(pump.begin());
        assert_eq!(pump.poll(&mut cx, copy), Poll::Ready(Some(vec![7])));
        assert_eq!(polls.get(), 1);
        assert!(pump.begin());
        assert_eq!(
            pump.poll(&mut cx, copy),
            Poll::Ready(Some(b": keepalive\n\n".to_vec()))
        );
        assert!(pump.begin());
        assert_eq!(pump.poll(&mut cx, copy), Poll::Pending);
        let canceled = std::mem::take(&mut pump);
        canceled.wake_waiter();
        drop(canceled);
        assert!(dropped.get());
        assert_eq!(count.0.load(Ordering::Relaxed), 1);
        assert_eq!(pump.poll(&mut cx, copy), Poll::Ready(None));
    }
}
