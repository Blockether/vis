//! Reads beside the store thread.
//!
//! The store thread runs each job in turn, so a long read made every write wait. It now
//! hands a read to one of these threads. The hand-over happens in the queue: a read sees
//! each write that was queued before it, and the writes after it do not wait for it.
use super::{Reply, StoreResult, db, job_error};
use std::{
    panic::Location,
    path::Path,
    sync::{
        Arc, Mutex, PoisonError,
        mpsc::{Receiver, SyncSender, sync_channel},
    },
    thread::{self, JoinHandle},
};
use tokio::sync::oneshot;

const THREADS: usize = 3;
/// With more waiting reads than this, the store thread runs the next one itself.
const WAITING: usize = 32;

/// What a read can use: the store, and nothing that the store thread keeps in memory.
pub(super) struct Reading<'a> {
    pub(super) db: &'a dyn db::Store,
    pub(super) home: &'a Path,
}

pub(super) type Read = Box<dyn FnOnce(&Reading<'_>) -> Reply + Send>;
pub(super) type ReadJob = (Read, oneshot::Sender<Reply>);

pub(super) struct Readers {
    jobs: Option<SyncSender<ReadJob>>,
    threads: Vec<JoinHandle<()>>,
}

impl Readers {
    /// `None` when the store has no second connection, as in memory.
    pub(super) fn start(store: &dyn db::Store, home: &Path) -> db::Result<Option<Self>> {
        let (jobs, inbox) = sync_channel(WAITING);
        let inbox = Arc::new(Mutex::new(inbox));
        let mut threads = Vec::with_capacity(THREADS);
        for _ in 0..THREADS {
            let Some(reader) = store.reader()? else {
                return Ok(None);
            };
            let (inbox, home) = (inbox.clone(), home.to_owned());
            threads.push(
                thread::Builder::new()
                    .name("vis-store-read".into())
                    .spawn(move || serve(&inbox, reader.as_ref(), &home))?,
            );
        }
        Ok(Some(Self {
            jobs: Some(jobs),
            threads,
        }))
    }

    /// Hand over a read. A full queue gives it back.
    pub(super) fn send(&self, job: ReadJob) -> Result<(), ReadJob> {
        match &self.jobs {
            Some(jobs) => jobs.try_send(job).map_err(|error| match error {
                std::sync::mpsc::TrySendError::Full(job)
                | std::sync::mpsc::TrySendError::Disconnected(job) => job,
            }),
            None => Err(job),
        }
    }
}

impl Drop for Readers {
    /// Finish the reads that wait and close their connections.
    fn drop(&mut self) {
        self.jobs = None;
        for thread in self.threads.drain(..) {
            let _ = thread.join();
        }
    }
}

fn serve(inbox: &Mutex<Receiver<ReadJob>>, reader: &dyn db::Reader, home: &Path) {
    loop {
        // The lock ends with this statement, so another thread can take the next read.
        let job = inbox.lock().unwrap_or_else(PoisonError::into_inner).recv();
        let Ok((read, reply)) = job else { return };
        // The client left: nobody needs the answer.
        if reply.is_closed() {
            continue;
        }
        let _ = reply.send(snapshot(reader, home, read));
    }
}

/// Run `read` on one snapshot of the store.
pub(super) fn snapshot<T>(
    reader: &dyn db::Reader,
    home: &Path,
    read: impl FnOnce(&Reading<'_>) -> StoreResult<T>,
) -> StoreResult<T> {
    let mut read = Some(read);
    let mut answer = None;
    let result = reader.snapshot(&mut |db| {
        answer = read.take().map(|read| read(&Reading { db, home }));
    });
    match (result, answer) {
        (Ok(()), Some(answer)) => answer,
        (Err(error), _) => Err(job_error(error, Location::caller())),
        (Ok(()), None) => Err(super::StoreError::Failed),
    }
}

#[cfg(test)]
mod tests {
    use crate::store::{NativeStore, tests::Shadow};
    use std::{sync::mpsc::channel, time::Duration};
    use vis_store as db;

    fn session() -> db::NewSession {
        db::NewSession {
            root: "/work".into(),
            ..Default::default()
        }
    }

    #[tokio::test]
    async fn a_long_read_does_not_hold_up_a_write_and_keeps_its_snapshot() {
        let home = Shadow::new();
        let path = home.0.join("vis.mdb").to_string_lossy().into_owned();
        let (store, opened, worker) = NativeStore::start(path, home.0.clone()).unwrap();
        opened.await.unwrap().unwrap();
        let first = store
            .call(|w| w.db.session_create(&session()))
            .await
            .unwrap();
        let (started, wait_start) = channel();
        let (go_on, wait_write) = channel::<()>();
        let id = first.clone();
        let long = store.read(move |r| {
            let before = r.db.session_list(None)?.len();
            started.send(()).unwrap();
            wait_write
                .recv_timeout(Duration::from_secs(20))
                .expect("The write waited for the read");
            assert!(r.db.session_get(&id)?.is_some());
            Ok((before, r.db.session_list(None)?.len()))
        });
        let write = async {
            // The queue is in order: this job runs after the read left the store thread.
            let second = store
                .call(move |w| {
                    wait_start.recv().unwrap();
                    w.db.session_create(&session())
                })
                .await
                .unwrap();
            // A read sees the writes that were queued before it.
            let found = store.read(move |r| r.db.session_get(&second)).await;
            assert!(found.unwrap().is_some());
            go_on.send(()).unwrap();
        };
        let (long, ()) = tokio::join!(long, write);
        assert_eq!(long.unwrap(), (1, 1));
        let refused = store.read(|r| r.db.session_create(&session())).await;
        assert!(refused.is_err());
        drop(store);
        worker.join().unwrap();
    }
}
