//! The shell tasks of all sessions as a person sees them, and the changes that clients must hear.
//! A reader takes the list from here, so it never waits for the actor that runs the shells.

use crate::shell::{ProcessState, work};
use std::{
    collections::{BTreeMap, VecDeque},
    time::Instant,
};
use vis_contract::{
    event::Payload,
    task::{Task, TaskCancelReason, TaskState},
};
use vis_gateway_core::tasks::TaskEvent;

/// One change of a task, for the clients of its session.
#[derive(Clone, Debug)]
pub struct TaskChange {
    pub event: TaskEvent,
    pub task: Task,
}

struct Row {
    task: Task,
    /// Some client has the row, from an event or from a list. It must hear the end too.
    is_known: bool,
    /// The agent saw the end before the supervisor told it.
    is_read: bool,
}

/// The rows by process. A row leaves when its agent has read the end.
#[derive(Default)]
pub(super) struct Board {
    rows: BTreeMap<String, Row>,
    /// The shells that no event has named yet, oldest first, with the time to do it.
    young: VecDeque<(Instant, String)>,
    /// The time of the next look, when the host has a timer.
    look: Option<Instant>,
    /// The changes that the host has not taken yet, oldest first.
    changes: Vec<TaskChange>,
}

impl Board {
    /// Add the row of a new shell. True when the host must set its timer.
    pub(super) fn add(&mut self, process: &str, task: Task, at: Instant) -> bool {
        let is_running = task.state == TaskState::Running;
        let row = Row {
            task,
            is_known: false,
            is_read: false,
        };
        self.rows.insert(process.into(), row);
        if !is_running {
            return false;
        }
        self.young.push_back((at, process.into()));
        // Each shell waits the same time, so an earlier timer is early enough.
        let is_first = self.look.is_none();
        self.look.get_or_insert(at);
        is_first
    }

    /// Somebody asked to stop the shell. True when a client must hear it.
    pub(super) fn stopping(&mut self, process: &str, reason: TaskCancelReason) -> bool {
        let Some(row) = self.rows.get_mut(process) else {
            return false;
        };
        row.task.cancel_reason = Some(reason);
        tell(&mut self.changes, row, Payload::TaskUpdated)
    }

    /// The process has ended. True when a client must hear it.
    pub(super) fn end(&mut self, process: &str, state: &ProcessState) -> bool {
        let Some(row) = self.rows.get_mut(process) else {
            return false;
        };
        work::settle(&mut row.task, state);
        let is_news = tell(&mut self.changes, row, Payload::TaskEnded);
        if row.is_read {
            self.rows.remove(process);
        }
        is_news
    }

    /// The agent has read the end of the shell, so nothing waits for it.
    pub(super) fn read(&mut self, process: &str) {
        if let Some(row) = self.rows.get_mut(process) {
            row.is_read = true;
            if row.task.state != TaskState::Running {
                self.rows.remove(process);
            }
        }
    }

    pub(super) fn forget(&mut self, process: &str) {
        self.rows.remove(process);
    }

    /// The tasks of a session, oldest first.
    pub(super) fn list(&mut self, session: &str) -> Vec<Task> {
        let mut tasks: Vec<_> = self
            .rows
            .values_mut()
            .filter(|row| row.task.session_id.as_str() == session)
            .map(|row| {
                row.is_known = true;
                row.task.clone()
            })
            .collect();
        tasks.sort_by_key(|task| task.started_at);
        tasks
    }

    /// The changes since the last call, and the time of the next one.
    pub(super) fn changes(&mut self, now: Instant) -> (Vec<TaskChange>, Option<Instant>) {
        while let Some((at, process)) = self.young.front() {
            let row = self.rows.get_mut(process);
            let row = row.filter(|row| row.task.state == TaskState::Running);
            if let Some(row) = row {
                if *at > now {
                    break;
                }
                row.is_known = true;
                tell(&mut self.changes, row, Payload::TaskStarted);
            }
            self.young.pop_front();
        }
        self.look = self.young.front().map(|(at, _)| *at);
        (std::mem::take(&mut self.changes), self.look)
    }
}

/// Keep a change for the clients that know the row.
fn tell(changes: &mut Vec<TaskChange>, row: &Row, event: TaskEvent) -> bool {
    if row.is_known {
        let task = row.task.clone();
        changes.push(TaskChange { event, task });
    }
    row.is_known
}

#[cfg(test)]
mod tests {
    use super::{super::wait_tests::task, *};
    use std::time::Duration;
    use vis_contract::event::{Kind, TaskChanged};

    const SETTLE: Duration = Duration::from_secs(3);
    const DONE: ProcessState = ProcessState::Exited {
        exit: 0,
        finished_at: 9,
    };

    /// The changes at `now` as clients get them, and whether the host sets a timer.
    fn told(board: &mut Board, now: Instant) -> (Vec<(Kind, String, TaskState)>, bool) {
        let (changes, next) = board.changes(now);
        let events = changes.into_iter().map(|TaskChange { event, task }| {
            let (id, state) = (task.id.clone(), task.state);
            (event(TaskChanged { task }).kind(), id, state)
        });
        (events.collect(), next.is_some())
    }

    #[test]
    fn a_quick_shell_sends_nothing_and_a_slow_one_starts_once() {
        let start = Instant::now();
        let mut board = Board::default();
        assert!(board.add("a", task("s", "p1"), start + SETTLE));
        for quick in 0..100 {
            // The timer of the first shell is enough.
            assert!(!board.add("b", task("s", &format!("q{quick}")), start + SETTLE));
            assert!(!board.end("b", &DONE));
            board.read("b");
        }
        assert_eq!(told(&mut board, start), (vec![], true));
        let started = (Kind::TaskStarted, "p1".into(), TaskState::Running);
        assert_eq!(told(&mut board, start + SETTLE), (vec![started], false));
        assert_eq!(told(&mut board, start + SETTLE), (vec![], false));
        assert!(board.end("a", &DONE));
        let ended = (Kind::TaskEnded, "p1".into(), TaskState::Done);
        assert_eq!(told(&mut board, start), (vec![ended], false));
        // It stays until its agent has read the end.
        assert_eq!(board.list("s").len(), 1);
        board.read("a");
        assert!(board.list("s").is_empty() && board.rows.is_empty());
    }

    #[test]
    fn a_client_that_has_the_row_hears_its_end_at_once() {
        let start = Instant::now();
        let mut board = Board::default();
        for (process, session) in [("a", "s"), ("b", "other")] {
            board.add(process, task(session, "p1"), start + SETTLE);
        }
        assert_eq!(board.list("s").len(), 1);
        assert!(board.stopping("a", TaskCancelReason::Person));
        assert!(!board.stopping("b", TaskCancelReason::OwnerEnded));
        // The agent sees the end before the registry does.
        board.read("a");
        let stopped = ProcessState::Stopped {
            exit: None,
            finished_at: 9,
            timed_out: false,
        };
        assert!(board.end("a", &stopped));
        assert!(!board.end("b", &stopped));
        let changes = board.changes(start).0;
        assert!(changes.iter().all(|change| {
            change.task.session_id.as_str() == "s"
                && change.task.cancel_reason == Some(TaskCancelReason::Person)
        }));
        let states: Vec<_> = changes.iter().map(|change| change.task.state).collect();
        assert_eq!(states, [TaskState::Running, TaskState::Cancelled]);
        assert!(board.list("s").is_empty());
        assert_eq!(board.list("other")[0].ended_at, Some(9));
    }
}
