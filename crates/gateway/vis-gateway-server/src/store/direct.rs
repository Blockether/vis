//! Small reads on the thread that asks for them.
//!
//! A job for the store thread costs two thread switches. On a quiet machine each of them takes
//! longer than a small read, and the start of a turn makes about 40 such reads in a row.
use super::{
    StoreResult, db, job_error, metrics,
    readers::{Reading, snapshot},
};
use std::{
    panic::Location,
    path::Path,
    sync::{
        Arc,
        atomic::{AtomicUsize, Ordering},
    },
};
use vis_codec::lock::Lock;

/// With more small reads at one time than this, the next ones use the queue.
const READERS: usize = 4;

/// The jobs of the store thread that wait or run.
#[derive(Clone, Default)]
pub(super) struct Jobs(Arc<AtomicUsize>);

/// Counts one job until it ends. Drop it before the reply: the client then sees its own write.
pub(super) struct Ticket(Arc<AtomicUsize>);

impl Jobs {
    pub(super) fn ticket(&self) -> Ticket {
        self.0.fetch_add(1, Ordering::SeqCst);
        Ticket(self.0.clone())
    }
}

impl Drop for Ticket {
    fn drop(&mut self) {
        self.0.fetch_sub(1, Ordering::SeqCst);
    }
}

/// Connections for reads outside the store thread. The last handle of the store closes them.
#[derive(Clone, Default)]
pub(super) struct Direct {
    free: Arc<Lock<Vec<Box<dyn db::Reader>>>>,
    pub(super) jobs: Jobs,
}

impl Direct {
    /// A store without a second connection, as in memory, gets none and keeps the queue.
    pub(super) fn open(&self, store: &dyn db::Store) -> db::Result<()> {
        for _ in 0..READERS {
            let Some(reader) = store.reader()? else {
                return Ok(());
            };
            self.free.lock().push(reader);
        }
        Ok(())
    }

    /// Run `read` now, or give it back. A read must see each write that was queued before it,
    /// so it runs here only while the store thread has no job.
    pub(super) fn read<T, F>(
        &self,
        home: &Path,
        place: &'static Location<'static>,
        read: F,
    ) -> Result<StoreResult<T>, F>
    where
        F: FnOnce(&Reading<'_>) -> db::Result<T>,
    {
        if self.jobs.0.load(Ordering::SeqCst) != 0 {
            return Err(read);
        }
        let Some(reader) = self.free.lock().pop() else {
            return Err(read);
        };
        let run = metrics::queued().start(true, place);
        let answer = snapshot(reader.as_ref(), home, |store| {
            read(store).map_err(|error| job_error(error, place))
        });
        drop(run);
        self.free.lock().push(reader);
        Ok(answer)
    }
}

#[cfg(test)]
mod tests {
    use crate::store::{NativeStore, tests::Shadow};
    use std::{sync::mpsc::channel, thread, time::Duration};
    use vis_store as db;

    fn session() -> db::NewSession {
        db::NewSession {
            root: "/work".into(),
            ..Default::default()
        }
    }

    #[tokio::test]
    async fn a_small_read_runs_here_and_still_sees_each_queued_write() {
        let home = Shadow::new();
        let path = home.0.join("vis.mdb").to_string_lossy().into_owned();
        let (store, opened, worker) = NativeStore::start(path, home.0.clone()).unwrap();
        opened.await.unwrap().unwrap();
        let name = || thread::current().name().map(str::to_owned);
        let here = name();
        let first = store
            .call(|w| w.db.session_create(&session()))
            .await
            .unwrap();
        let id = first.clone();
        let (found, at) = store
            .read_now(move |r| Ok((r.db.session_get(&id)?.is_some(), name())))
            .await
            .unwrap();
        assert!(found);
        assert_eq!(at, here, "The store thread had no job");

        // A write that waits: the read must wait behind it.
        let (go_on, wait) = channel::<()>();
        let write = store.call(move |w| {
            wait.recv_timeout(Duration::from_secs(20)).unwrap();
            w.db.session_create(&session())
        });
        let read = store.read_now(move |r| Ok((r.db.session_list(None)?.len(), name())));
        let release = async {
            tokio::task::yield_now().await;
            go_on.send(()).unwrap();
        };
        let (_, read, ()) = tokio::join!(write, read, release);
        let (sessions, at) = read.unwrap();
        assert_eq!(sessions, 2);
        assert_ne!(at, here);
        let refused = store.read_now(|r| r.db.session_create(&session())).await;
        assert!(refused.is_err());
        drop(store);
        worker.join().unwrap();
    }
}
