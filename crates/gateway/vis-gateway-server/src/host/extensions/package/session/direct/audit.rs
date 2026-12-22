//! Host-only bounded audit. Never log the input, worker call ID, result, errors,
//! credentials, manifest, fixed fields or artifact tokens. A failed or cancelled
//! call may have had effects. This journal is not a replay or recovery mechanism.
use super::{denied, dispatch::Target};
use crate::server::NativeRandom;
use std::{
    collections::VecDeque,
    io,
    sync::{Arc, Mutex, OnceLock},
    time::Instant,
};
use vis_codec::etag::sha256_hex;
use vis_gateway_core::{membership::Actor, ports::Random};

const CAPACITY: usize = 1024;
static JOURNAL: Mutex<VecDeque<Arc<Entry>>> = Mutex::new(VecDeque::new());

#[derive(Clone, Copy, PartialEq, Eq, Debug, serde::Serialize)]
pub(in super::super) enum Decision {
    Denied,
    Admitted,
}

#[derive(Clone, Copy, PartialEq, Eq, Debug, serde::Serialize)]
pub(in super::super) enum Outcome {
    Rejected,
    Cancelled,
    Failed,
    TimedOut,
    Withheld,
    Delivered,
}

struct Entry {
    caller: String,
    export: String,
    invocation_id: String,
    decision: OnceLock<Decision>,
    deadline: OnceLock<Instant>,
    outcome: OnceLock<Outcome>,
}

/// None means still pending. Never attribute a denied attempt to a cached owner.
#[derive(serde::Serialize)]
pub(in super::super) struct Record {
    caller: String,
    export: String,
    invocation_id: String,
    decision: Option<Decision>,
    outcome: Option<Outcome>,
}

pub(in super::super) fn records() -> io::Result<Vec<Record>> {
    let rows = JOURNAL.lock().map_err(|_| denied())?.clone();
    Ok(rows
        .iter()
        .map(|row| {
            let outcome = row.current();
            Record {
                caller: row.caller.clone(),
                export: row.export.clone(),
                invocation_id: row.invocation_id.clone(),
                decision: row.decision.get().copied(),
                outcome,
            }
        })
        .collect())
}

// Hash a framed tuple, not joined text. Bound work before parsing any request.
fn identity(parts: &[&str]) -> String {
    if parts.iter().any(|id| id.is_empty() || id.len() > 1024) {
        return "invalid".into();
    }
    let mut bytes = Vec::new();
    for id in parts {
        bytes.extend_from_slice(&(id.len() as u64).to_be_bytes());
        bytes.extend_from_slice(id.as_bytes());
    }
    sha256_hex(&bytes)
}

impl Entry {
    fn expired(&self) -> bool {
        self.deadline
            .get()
            .is_some_and(|end| Instant::now() >= *end)
    }

    // Expired pending calls and unclaimed completions cannot pin the journal.
    fn current(&self) -> Option<Outcome> {
        if self.expired() {
            self.outcome.get_or_init(|| Outcome::TimedOut);
        }
        self.outcome.get().copied()
    }
}

fn make_room(rows: &mut VecDeque<Arc<Entry>>) -> io::Result<()> {
    if rows.len() == CAPACITY {
        let oldest = rows
            .iter()
            .position(|row| row.current().is_some())
            .ok_or_else(denied)?;
        rows.remove(oldest);
    }
    Ok(())
}

pub(super) struct Attempt(Arc<Entry>);

impl Attempt {
    pub(super) fn begin(target: &Target<'_>) -> io::Result<Self> {
        let caller = match target.caller {
            Actor::User { audience, subject } => identity(&["user", audience, subject]),
            Actor::MachineOperator => "operator".into(),
            Actor::Unidentified => "unidentified".into(),
        };
        let entry = Arc::new(Entry {
            caller,
            export: identity(&["export", target.gateway, target.owner, target.export]),
            invocation_id: NativeRandom.uuid().ok_or_else(denied)?,
            decision: OnceLock::new(),
            deadline: OnceLock::new(),
            outcome: OnceLock::new(),
        });
        let mut rows = JOURNAL.lock().map_err(|_| denied())?;
        make_room(&mut rows)?;
        rows.push_back(entry.clone());
        Ok(Self(entry))
    }

    pub(super) fn admit(&self, deadline: Instant) {
        self.0.decision.get_or_init(|| Decision::Admitted);
        self.0.deadline.get_or_init(|| deadline);
    }
    pub(super) fn end(&self, outcome: Outcome) -> Outcome {
        *self.0.outcome.get_or_init(|| {
            if self.0.expired() {
                Outcome::TimedOut
            } else {
                outcome
            }
        })
    }
    #[cfg(test)]
    pub(super) fn id(&self) -> &str {
        &self.0.invocation_id
    }
}

impl Drop for Attempt {
    fn drop(&mut self) {
        let decision = self.0.decision.get_or_init(|| Decision::Denied);
        self.end(match decision {
            Decision::Denied => Outcome::Rejected,
            Decision::Admitted => Outcome::Cancelled,
        });
    }
}

#[cfg(all(
    test,
    any(target_os = "macos", target_os = "linux"),
    any(target_arch = "aarch64", target_arch = "x86_64")
))]
pub(super) fn check(id: &str, expected: Outcome) {
    let row = records()
        .unwrap()
        .into_iter()
        .find(|r| r.invocation_id == id)
        .unwrap();
    assert_eq!(row.decision, Some(Decision::Admitted));
    assert_eq!(row.outcome, Some(expected));
    assert_eq!(row.caller, identity(&["user", "gateway", "caller"]));
    assert_eq!(
        row.export,
        identity(&["export", "gateway", "provider", "sample"])
    );
}

#[cfg(test)]
mod tests;
