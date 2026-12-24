//! Wait for an admitted set of Council tasks without consuming their handles.
use super::*;
use std::time::{Duration, Instant};

/// A task change wakes the waiter; this read only covers a missed wake.
const RECHECK: Duration = Duration::from_secs(1);

pub(crate) async fn wait(
    gw: &Gateway,
    sid: &str,
    activation: &str,
    ids: &[&str],
    end: Instant,
    waiting: &(dyn Fn(bool) + Sync),
    cancelled: impl Future<Output = ()>,
) -> Result<Option<Value>, ApiError> {
    tokio::pin!(cancelled);
    let team = gw.team();
    let mut input = gw.services().turns.wait_for_input(sid, activation);
    loop {
        let seen = team.generation();
        let mut done = Vec::new();
        let mut pending = Vec::new();
        let mut outcomes = Vec::new();
        for (index, id) in ids.iter().enumerate() {
            let result =
                agents::guest_task(gw, sid, activation, id, agents::GuestTask::Await).await?;
            if result.get("state").and_then(Value::as_str) == Some("running") {
                pending.push(index);
            } else {
                done.push(index);
                outcomes.push(result);
            }
        }
        if !done.is_empty() || Instant::now() >= end {
            return Ok(Some(
                json!({"done":done,"pending":pending,"outcomes":outcomes}),
            ));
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
            Some(true) => {
                return Ok(Some(
                    json!({"done":done,"pending":pending,"outcomes":outcomes}),
                ));
            }
            Some(false) => {}
        }
    }
}
