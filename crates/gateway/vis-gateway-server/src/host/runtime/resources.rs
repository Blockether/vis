//! One in-flight sample per gateway. Dropping a reader never releases the slot.
use std::time::Duration;
use tokio::{
    sync::watch,
    time::{Instant, timeout_at},
};
use vis_codec::lock::Lock;
use vis_gateway_core::services::ResourceReport;

const TTL: Duration = Duration::from_secs(2);
const DEADLINE: Duration = Duration::from_secs(1);

type Reading = Option<(Instant, ResourceReport)>;

#[derive(Clone)]
struct Flight {
    deadline: Instant,
    result: watch::Receiver<Reading>,
}

#[derive(Default)]
pub(super) struct Cache(Lock<Option<Flight>>);

impl Cache {
    // Select the flight synchronously on the gateway's local executor. Never
    // hold the slot or a watch read guard while waiting for the worker.
    fn select(
        &self,
        now: Instant,
        sample: impl FnOnce() -> ResourceReport + Send + 'static,
    ) -> Flight {
        let mut slot = self.0.lock();
        if let Some(flight) = slot.as_ref() {
            let current = flight.result.borrow();
            let reuse = match current.as_ref() {
                Some((published, _)) => now.duration_since(*published) < TTL,
                None => flight.result.has_changed().is_ok(),
            };
            if reuse {
                return flight.clone();
            }
        }
        let (send, result) = watch::channel(None);
        let flight = Flight {
            deadline: now.checked_add(DEADLINE).unwrap_or(now),
            result,
        };
        *slot = Some(flight.clone());
        drop(crate::host::spawn_blocking(move || {
            let report = sample();
            send.send_replace(Some((Instant::now(), report)));
        }));
        flight
    }

    pub(super) async fn read(
        &self,
        sample: impl FnOnce() -> ResourceReport + Send + 'static,
    ) -> ResourceReport {
        let Flight {
            deadline,
            mut result,
        } = self.select(Instant::now(), sample);
        if let Ok(Ok(value)) = timeout_at(deadline, result.wait_for(Option::is_some)).await
            && let Some((_, report)) = value.as_ref()
        {
            return report.clone();
        }
        ResourceReport::unavailable()
    }
}

#[cfg(test)]
mod tests;
