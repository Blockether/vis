//! Keep the learned token factors in `token-calibration.json` across restarts.
//!
//! Almost each model step changes a factor. The change waits in memory and the file follows
//! from time to time, so no step waits for the disk. A crash loses the changes of one interval
//! at most, and the next replies teach them again.
use crate::{CalibrationStore, native::credentials::write_at};
use std::{
    fs::File,
    io::Read,
    path::{Path, PathBuf},
    sync::Arc,
};
use tokio::task::{AbortHandle, spawn_blocking};
use vis_codec::lock::Lock;
use vis_engine::request_health::Calibration;
use vis_llm_providers::ports::TimerPort;

const FILE: &str = "token-calibration.json";
const MAX_BYTES: u64 = 64 * 1024;
/// How long a change can stay only in memory. A session makes about six steps in a minute, so
/// a crash loses few samples, and one sample is enough for a new route.
const INTERVAL_MS: u64 = 60_000;

/// The saved factors, or none when the file is missing, too large or invalid.
pub(crate) fn load(home: &Path) -> Calibration {
    let mut bytes = Vec::new();
    let read = File::open(home.join(FILE))
        .and_then(|file| file.take(MAX_BYTES + 1).read_to_end(&mut bytes));
    match read {
        Ok(n) if u64::try_from(n).is_ok_and(|n| n <= MAX_BYTES) => serde_json::from_slice(&bytes)
            .map(|value| Calibration::from_json(&value))
            .unwrap_or_default(),
        _ => Calibration::default(),
    }
}

/// Writes the newest factors at most once in each interval, and when the gateway stops.
pub(crate) struct CalibrationFile(Arc<State>);

struct State {
    path: PathBuf,
    timer: Arc<dyn TimerPort>,
    waiting: Lock<Waiting>,
    /// The text that this process wrote last. A write holds it, so two writes keep their order.
    /// No model step takes it.
    written: Lock<Option<String>>,
}

#[derive(Default)]
struct Waiting {
    table: Option<Calibration>,
    /// The task that writes after the interval. It ends when nothing waits.
    writer: Option<AbortHandle>,
}

impl CalibrationFile {
    pub(crate) fn new(home: &Path, timer: Arc<dyn TimerPort>) -> Self {
        Self(Arc::new(State {
            path: home.join(FILE),
            timer,
            waiting: Lock::default(),
            written: Lock::default(),
        }))
    }

    #[cfg(test)]
    fn is_writer_active(&self) -> bool {
        self.0.waiting.lock().writer.is_some()
    }
}

impl CalibrationStore for CalibrationFile {
    fn changed(&self, table: &Calibration) {
        let mut waiting = self.0.waiting.lock();
        waiting.table = Some(table.clone());
        if waiting.writer.as_ref().is_none_or(AbortHandle::is_finished) {
            let task = tokio::spawn(self.0.clone().write_later());
            waiting.writer = Some(task.abort_handle());
        }
    }

    fn save(&self) {
        self.0.save();
    }
}

impl State {
    async fn write_later(self: Arc<Self>) {
        loop {
            self.timer.sleep_ms(INTERVAL_MS).await;
            let state = self.clone();
            spawn_blocking(move || state.save()).await.ok();
            let mut waiting = self.waiting.lock();
            if waiting.table.is_none() {
                waiting.writer = None;
                return;
            }
        }
    }

    /// Replace the file atomically, if it does not have the newest factors yet.
    fn save(&self) {
        let mut written = self.written.lock();
        let Some(table) = self.waiting.lock().table.take() else {
            return;
        };
        let text = table.to_json().to_string();
        let fits = u64::try_from(text.len()).is_ok_and(|n| n <= MAX_BYTES);
        if !fits || written.as_ref() == Some(&text) {
            return;
        }
        if write_at(&self.path, text.as_bytes()).is_ok() {
            *written = Some(text);
        } else {
            // The old file stays. Try again later, but with newer factors if there are any.
            self.waiting.lock().table.get_or_insert(table);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::{
        Arc,
        atomic::{AtomicUsize, Ordering},
    };
    use tokio::sync::Semaphore;
    use vis_llm_providers::{canonical::CanonicalRequest, ports::BoxFuture};

    /// Each permit ends one interval.
    struct Intervals {
        ends: Semaphore,
        started: AtomicUsize,
    }
    impl TimerPort for Intervals {
        fn sleep_ms(&self, duration: u64) -> BoxFuture<'_, ()> {
            assert_eq!(duration, INTERVAL_MS);
            self.started.fetch_add(1, Ordering::SeqCst);
            Box::pin(async { self.ends.acquire().await.unwrap().forget() })
        }
    }

    struct Fixture {
        home: tempfile::TempDir,
        timer: Arc<Intervals>,
        file: CalibrationFile,
        table: Calibration,
    }
    impl Fixture {
        fn new() -> Self {
            let home = tempfile::tempdir().unwrap();
            let timer = Arc::new(Intervals {
                ends: Semaphore::new(0),
                started: AtomicUsize::new(0),
            });
            Self {
                file: CalibrationFile::new(&home.path().join("vis"), timer.clone()),
                home,
                timer,
                table: Calibration::default(),
            }
        }
        /// One reply on `route` with this many input tokens for 1,000 units.
        fn learn(&mut self, route: &str, input: u64) {
            let request = CanonicalRequest::default();
            assert!(self.table.observe(route, &request, 1000, input));
            self.file.changed(&self.table);
        }
        fn saved(&self, route: &str) -> u64 {
            load(&self.home.path().join("vis")).tokens(route, 1000)
        }
        /// End one interval and wait until its write is over.
        async fn end_interval(&self) {
            tokio::task::yield_now().await;
            let intervals = self.timer.started.load(Ordering::SeqCst);
            self.timer.ends.add_permits(1);
            while self.file.is_writer_active()
                && self.timer.started.load(Ordering::SeqCst) == intervals
            {
                tokio::task::yield_now().await;
            }
        }
    }

    #[test]
    fn a_file_that_is_missing_or_invalid_gives_no_factors() {
        let home = tempfile::tempdir().unwrap();
        assert_eq!(load(home.path()).tokens("a/b", 1000), 1600);
        std::fs::write(home.path().join(FILE), "not json").unwrap();
        assert_eq!(load(home.path()).tokens("a/b", 1000), 1600);
    }

    #[tokio::test]
    async fn many_changes_make_one_write_in_each_interval() {
        let mut fixture = Fixture::new();
        for input in 1001..=1100 {
            fixture.learn(&format!("a/{input}"), input);
        }
        assert_eq!(fixture.saved("a/1100"), 1600, "a step does not write");
        fixture.end_interval().await;
        assert_eq!(fixture.saved("a/1001"), 1001);
        assert_eq!(fixture.saved("a/1100"), 1100);
        fixture.learn("a/late", 1200);
        assert_eq!(fixture.saved("a/late"), 1600, "the next write waits again");
        fixture.end_interval().await;
        assert_eq!(fixture.saved("a/late"), 1200);
        assert_eq!(fixture.timer.started.load(Ordering::SeqCst), 2);
    }

    #[tokio::test]
    async fn a_save_at_shutdown_does_not_wait_for_the_interval() {
        let mut fixture = Fixture::new();
        fixture.learn("a/b", 1000);
        assert_eq!(fixture.saved("a/b"), 1600);
        fixture.file.save();
        assert_eq!(fixture.saved("a/b"), 1000);
    }

    #[tokio::test]
    async fn a_failed_write_is_tried_again() {
        let mut fixture = Fixture::new();
        // A file in the place of the directory: no write can succeed.
        let block = fixture.home.path().join("vis");
        std::fs::write(&block, "").unwrap();
        fixture.learn("a/b", 1000);
        fixture.end_interval().await;
        std::fs::remove_file(&block).unwrap();
        fixture.end_interval().await;
        assert_eq!(fixture.saved("a/b"), 1000);
    }

    #[tokio::test]
    async fn the_same_factors_are_not_written_again() {
        let mut fixture = Fixture::new();
        fixture.learn("a/b", 1000);
        fixture.file.save();
        std::fs::remove_file(fixture.home.path().join("vis").join(FILE)).unwrap();
        fixture.file.changed(&fixture.table);
        fixture.file.save();
        assert_eq!(fixture.saved("a/b"), 1600);
    }
}
