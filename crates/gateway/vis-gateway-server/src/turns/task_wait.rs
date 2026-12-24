//! Wait for an admitted set of Council tasks without consuming their handles.
use super::*;
use std::time::{Duration, Instant};

/// A task change wakes the waiter; this read only covers a missed wake.
const RECHECK: Duration = Duration::from_secs(1);

/// `session-services.json` `/$defs/task_wait_reply`: what ended, by index in the asked tasks.
#[derive(Debug, PartialEq, serde::Serialize)]
pub(crate) struct Waited {
    pub(crate) done: Vec<usize>,
    pub(crate) pending: Vec<usize>,
    /// One outcome for each index of `done`.
    pub(crate) outcomes: Vec<agents::GuestOutcome>,
}

pub(crate) async fn wait(
    gw: &Gateway,
    sid: &str,
    activation: &str,
    ids: &[&str],
    end: Instant,
    waiting: &(dyn Fn(bool) + Sync),
    cancelled: impl Future<Output = ()>,
) -> Result<Option<Waited>, ApiError> {
    tokio::pin!(cancelled);
    let team = gw.team();
    let mut input = gw.services().turns.wait_for_input(sid, activation);
    loop {
        let seen = team.generation();
        let mut waited = Waited {
            done: Vec::new(),
            pending: Vec::new(),
            outcomes: Vec::new(),
        };
        for (index, id) in ids.iter().enumerate() {
            let outcome =
                agents::guest_task(gw, sid, activation, id, agents::GuestTask::Await).await?;
            if outcome.state == agents::GuestState::Running {
                waited.pending.push(index);
            } else {
                waited.done.push(index);
                waited.outcomes.push(outcome);
            }
        }
        if !waited.done.is_empty() || Instant::now() >= end {
            return Ok(Some(waited));
        }
        waiting(true);
        let pause = RECHECK.min(end.saturating_duration_since(Instant::now()));
        let wake = tokio::select! {
            biased;
            () = &mut cancelled => None,
            () = &mut input => Some(true),
            () = team.woken(seen) => Some(false),
            () = tokio::time::sleep(pause) => Some(false),
        };
        waiting(false);
        match wake {
            None => return Ok(None),
            Some(true) => return Ok(Some(waited)),
            Some(false) => {}
        }
    }
}
