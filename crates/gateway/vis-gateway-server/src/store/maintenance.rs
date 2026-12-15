use super::{Job, Worker};
use std::{
    collections::VecDeque,
    time::{Duration, Instant},
};
use tokio::{runtime::Runtime, sync::mpsc, time::timeout};
use vis_store as db;

const ACTIVE: Duration = Duration::from_millis(100);
const IDLE: Duration = Duration::from_secs(1);
const CHECKPOINT: Duration = Duration::from_secs(30);

type RunBatch = fn(&dyn db::Store, &mut Maintenance) -> db::Result<bool>;

struct Batch {
    run: RunBatch,
    active: bool,
    retry_at: Instant,
}

impl Batch {
    fn step(&mut self, store: &dyn db::Store, maintenance: &mut Maintenance) {
        let now = Instant::now();
        if now < self.retry_at {
            return;
        }
        self.active = match (self.run)(store, maintenance) {
            Ok(more) => more,
            Err(error) => {
                glog!("Cannot maintain the store: {error}");
                self.retry_at = now.checked_add(CHECKPOINT).unwrap_or(now);
                false
            }
        };
    }
}

struct Maintenance {
    batches: VecDeque<Batch>,
    last_checkpoint: Instant,
    agent_checkpoint_cursor: Option<i64>,
}

impl Maintenance {
    fn new() -> Self {
        let now = Instant::now();
        let runs: [RunBatch; 4] = [
            |store, maintenance| store.maintain_storage(maintenance.checkpoint_due()),
            |store, _| store.maintain_request_data(),
            |store, _| store.maintain_json_payloads(),
            |store, maintenance| maintenance.maintain_agent_checkpoints(store),
        ];
        Self {
            batches: runs
                .into_iter()
                .map(|run| Batch {
                    run,
                    active: true,
                    retry_at: now,
                })
                .collect(),
            last_checkpoint: now,
            agent_checkpoint_cursor: Some(0),
        }
    }

    fn maintain_agent_checkpoints(&mut self, store: &dyn db::Store) -> db::Result<bool> {
        let Some(cursor) = &mut self.agent_checkpoint_cursor else {
            return Ok(false);
        };
        let more =
            store.maintain_agent_checkpoints(cursor, crate::turns::project_agent_checkpoint)?;
        if !more {
            self.agent_checkpoint_cursor = None;
        }
        Ok(more)
    }

    fn checkpoint_due(&mut self) -> bool {
        let now = Instant::now();
        let due = now.duration_since(self.last_checkpoint) >= CHECKPOINT;
        if due {
            self.last_checkpoint = now;
        }
        due
    }

    fn tick(&mut self, store: &dyn db::Store) -> Duration {
        // Round-robin batches so one backfill cannot hold up another or the queue.
        if let Some(mut batch) = self.batches.pop_front() {
            batch.step(store, self);
            self.batches.push_back(batch);
        }
        if self.batches.iter().any(|batch| batch.active) {
            ACTIVE
        } else {
            IDLE
        }
    }
}

pub(super) fn run(
    clock: &Runtime,
    inbox: &mut mpsc::Receiver<Job>,
    worker: &mut Worker,
    persistent: bool,
) {
    let mut maintenance = Maintenance::new();
    let mut delay = ACTIVE;
    let mut last_expiry = Instant::now();
    loop {
        // Busy queues may never reach the database maintenance timeout.
        if last_expiry.elapsed() >= IDLE {
            worker.expire_contexts();
            last_expiry = Instant::now();
            worker.fold_views.expire(last_expiry);
        }
        match next_job(clock, inbox, if persistent { delay } else { IDLE }) {
            Ok(Some((work, reply))) => {
                let _ = reply.send(work(worker));
                delay = ACTIVE;
            }
            Ok(None) => return,
            Err(_) if !persistent || !inbox.is_empty() => {}
            Err(_) => delay = maintenance.tick(worker.db.as_ref()),
        }
    }
}

fn next_job(
    clock: &Runtime,
    inbox: &mut mpsc::Receiver<Job>,
    delay: Duration,
) -> Result<Option<Job>, tokio::time::error::Elapsed> {
    match inbox.try_recv() {
        Ok(job) => Ok(Some(job)),
        Err(mpsc::error::TryRecvError::Disconnected) => Ok(None),
        Err(mpsc::error::TryRecvError::Empty) => {
            clock.block_on(async { timeout(delay, inbox.recv()).await })
        }
    }
}
