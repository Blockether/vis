//! `VIS_STORE_METRICS=1` logs how long store jobs wait in the queue and how long they run.
//! `vis-bench load` reads these lines. Off by default: a job then reads no clock.
use serde::Serialize;
use std::{
    collections::BTreeMap,
    panic::Location,
    sync::{LazyLock, Mutex, PoisonError},
    time::{Duration, Instant},
};

const EVERY: Duration = Duration::from_millis(250);
static ON: LazyLock<bool> =
    LazyLock::new(|| std::env::var("VIS_STORE_METRICS").is_ok_and(|value| value == "1"));
static METER: Mutex<Option<Meter>> = Mutex::new(None);

/// The jobs since the last line: those of the store thread, then the reads beside it.
struct Meter {
    since: Instant,
    kinds: [Kind; 2],
    /// The same jobs by the line of code that asked for them.
    places: BTreeMap<String, Kind>,
}

#[derive(Clone, Copy, Default)]
struct Kind {
    jobs: u64,
    wait: Duration,
    wait_max: Duration,
    run: Duration,
    run_max: Duration,
}

impl Kind {
    fn add(&mut self, wait: Duration, run: Duration) {
        self.jobs = self.jobs.saturating_add(1);
        self.wait = self.wait.saturating_add(wait);
        self.wait_max = self.wait_max.max(wait);
        self.run = self.run.saturating_add(run);
        self.run_max = self.run_max.max(run);
    }

    fn line(&self) -> KindLine {
        let ms = |time: Duration| time.as_secs_f64() * 1e3;
        KindLine {
            jobs: self.jobs,
            wait_ms: ms(self.wait),
            wait_max_ms: ms(self.wait_max),
            run_ms: ms(self.run),
            run_max_ms: ms(self.run_max),
        }
    }
}

/// The jobs of one kind, as the log shows them.
#[derive(Debug, PartialEq, Serialize)]
struct KindLine {
    jobs: u64,
    wait_ms: f64,
    wait_max_ms: f64,
    run_ms: f64,
    run_max_ms: f64,
}

/// One line of the log.
#[derive(Serialize)]
struct Line {
    work: KindLine,
    reads: KindLine,
    places: BTreeMap<String, KindLine>,
}

/// A job that waits. `start` ends the wait, and the drop of its result ends the run.
#[derive(Clone, Copy)]
pub(super) struct Queued(Option<Instant>);

pub(super) struct Run(Option<(Instant, Instant)>, bool, &'static Location<'static>);

pub(super) fn queued() -> Queued {
    Queued(ON.then(Instant::now))
}

impl Queued {
    pub(super) fn start(self, is_read: bool, place: &'static Location<'static>) -> Run {
        Run(
            self.0.map(|queued| (queued, Instant::now())),
            is_read,
            place,
        )
    }
}

impl Drop for Run {
    fn drop(&mut self) {
        let Some((queued, start)) = self.0 else {
            return;
        };
        let now = Instant::now();
        let mut meter = METER.lock().unwrap_or_else(PoisonError::into_inner);
        let state = meter.get_or_insert_with(|| Meter {
            since: now,
            kinds: Default::default(),
            places: BTreeMap::new(),
        });
        let (wait, run) = (start.duration_since(queued), now.duration_since(start));
        let [work, reads] = &mut state.kinds;
        let kind = if self.1 { reads } else { work };
        kind.add(wait, run);
        let file = self.2.file().rsplit("src/").next().unwrap_or_default();
        let place = format!("{file}:{}", self.2.line());
        state.places.entry(place).or_default().add(wait, run);
        if now.duration_since(state.since) >= EVERY {
            let [work, reads] = state.kinds.map(|kind| kind.line());
            let places = std::mem::take(&mut state.places)
                .into_iter()
                .map(|(place, kind)| (place, kind.line()))
                .collect();
            *meter = None;
            drop(meter);
            let line = Line {
                work,
                reads,
                places,
            };
            glog!(
                "Store jobs {}",
                vis_codec::json::to_string(&line).unwrap_or_default()
            );
        }
    }
}

#[cfg(test)]
#[test]
fn a_line_has_the_sum_and_the_longest_wait() {
    let ms = Duration::from_millis;
    let mut kind = Kind::default();
    kind.add(ms(4), ms(1));
    kind.add(ms(2), ms(3));
    assert_eq!(
        vis_codec::json::to_string(&kind.line()).unwrap(),
        r#"{"jobs":2,"wait_ms":6.0,"wait_max_ms":4.0,"run_ms":4.0,"run_max_ms":3.0}"#
    );
}
