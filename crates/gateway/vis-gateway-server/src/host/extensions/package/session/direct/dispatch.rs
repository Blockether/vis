//! One-shot local host port. Only the host chooses a frozen package and an
//! approval slot. No caller-supplied call ID, tool name or fallback handler.
use super::{
    Snapshot,
    approval::{Cache, Queued, Review},
    audit::{Attempt, Outcome},
    denied, execute,
    quota::Reservation,
};
use serde_json::{Map, Value};
use std::{io, path::Path, sync::Arc};
use vis_contract::worker::CallId;
use vis_gateway_core::extensions::{
    capabilities::{Boundary, typed},
    packages::Scope,
};

pub(in super::super) struct Target<'a> {
    /// Verified host principal, never a request field.
    pub caller: vis_gateway_core::membership::Actor<'a>,
    pub gateway: &'a str,
    pub owner: &'a str,
    pub export: &'a str,
}

pub(in super::super) struct Pending<'a> {
    queued: Arc<Queued>,
    attempt: Attempt,
    reservation: Arc<Reservation>,
    snapshot: &'a Snapshot,
    resources: &'a Path,
    arguments: Map<String, Value>,
}

/// The value cannot leave this module until the final authority check.
pub(in super::super) struct Completion {
    queued: Arc<Queued>,
    attempt: Attempt,
    value: Value,
}

/// Authorized and budgeted before the host prepares a fresh snapshot.
pub(super) struct Ready {
    attempt: Attempt,
    queued: Queued,
    reservation: Reservation,
    arguments: Map<String, Value>,
}

pub(super) fn admit(
    target: Target<'_>,
    cache: &Cache,
    review: Review,
    raw: &[u8],
) -> io::Result<Ready> {
    let attempt = Attempt::begin(&target)?;
    let queued = cache.queue(review).map_err(|_| denied())?;
    let permit = queued.permit();
    if !matches!(target.caller,vis_gateway_core::membership::Actor::User{audience,subject} if audience.len()<=1024 && subject.len()<=1024)
        || [target.gateway, target.owner, target.export]
            .iter()
            .any(|id| id.is_empty() || id.len() > 1024)
        || queued.caller() != target.caller
        || permit.boundary == Boundary::Federated
        || permit.provider.0 != target.gateway
        || permit.provider.1 != target.owner
        || permit.export != target.export
    {
        return Err(denied());
    }
    Ready::new(attempt, queued, raw)
}

#[cfg(test)]
pub(super) fn queue<'a>(
    target: Target<'_>,
    cache: &Cache,
    review: Review,
    snapshot: &'a Snapshot,
    resources: &'a Path,
    raw: &[u8],
) -> io::Result<Pending<'a>> {
    admit(target, cache, review, raw)?.attach(snapshot, resources)
}

impl Ready {
    fn new(attempt: Attempt, queued: Queued, raw: &[u8]) -> io::Result<Self> {
        let permit = queued.permit();
        // A local unjailed worker can detach descendants outside this budget.
        if permit.isolation != super::Isolation::Jailed {
            return Err(denied());
        }
        let arguments = typed::input(
            &permit.arguments,
            &permit.input,
            &permit.output,
            permit.limits,
            raw,
            queued.token(),
        )
        .ok_or_else(denied)?;
        let reservation = queued.reserve()?;
        Ok(Self {
            attempt,
            queued,
            reservation,
            arguments,
        })
    }

    pub(super) fn attach<'a>(
        self,
        snapshot: &'a Snapshot,
        resources: &'a Path,
    ) -> io::Result<Pending<'a>> {
        let permit = self.queued.permit();
        // The SDK binds its entire registry. Only a single standalone tool
        // can bind without also exposing a private method or callback.
        let manifest = &snapshot.declaration;
        if !matches!(manifest.tools.as_deref(), Some([tool]) if tool.id == permit.operation)
            || !manifest.has_only_tools()
            || snapshot.name() != permit.package.name
            || snapshot.native_entry.is_none()
            || match &permit.package.scope {
                Scope::Global => snapshot.project,
                Scope::Project(root) => {
                    !snapshot.project || snapshot.session_root.as_deref() != Some(Path::new(root))
                }
            }
        {
            return Err(denied());
        }
        self.attempt.admit(self.queued.deadline);
        Ok(Pending {
            attempt: self.attempt,
            reservation: Arc::new(self.reservation),
            queued: Arc::new(self.queued),
            snapshot,
            resources,
            arguments: self.arguments,
        })
    }
}

impl<'a> Pending<'a> {
    #[cfg(test)]
    pub(super) fn prepare(
        attempt: Attempt,
        queued: Queued,
        snapshot: &'a Snapshot,
        resources: &'a Path,
        raw: &[u8],
    ) -> io::Result<Self> {
        Ready::new(attempt, queued, raw)?.attach(snapshot, resources)
    }

    #[cfg(test)]
    pub(super) fn invocation_id(&self) -> &str {
        self.attempt.id()
    }

    pub(in super::super) async fn dispatch(self) -> io::Result<Completion> {
        self.run(CallId("direct".into())).await
    }

    pub(super) async fn run(self, call: CallId) -> io::Result<Completion> {
        // Also fence off-thread startup and writes if this future is dropped.
        struct Running(Arc<Queued>);
        impl Drop for Running {
            fn drop(&mut self) {
                self.0.stop();
            }
        }
        let _running = Running(self.queued.clone());
        let value = tokio::time::timeout_at(
            self.queued.deadline.into(),
            execute(
                self.snapshot,
                self.resources,
                self.queued.clone(),
                self.reservation,
                call,
                self.arguments,
            ),
        )
        .await
        .map_err(|_| {
            self.attempt.end(Outcome::TimedOut);
            denied()
        })?
        .inspect_err(|_| {
            self.attempt.end(Outcome::Failed);
        })?;
        Ok(Completion {
            attempt: self.attempt,
            queued: self.queued,
            value,
        })
    }
}

impl Completion {
    /// Transfer to the host by a single move. Never run a caller callback
    /// between the deadline check and handoff.
    pub(in super::super) fn finish(self) -> io::Result<Value> {
        let _guard = self.queued.delivery().map_err(|_| {
            self.attempt.end(Outcome::Withheld);
            denied()
        })?;
        if self.attempt.end(Outcome::Delivered) != Outcome::Delivered {
            return Err(denied());
        }
        Ok(self.value)
    }
}

#[cfg(test)]
#[test]
fn a_held_completion_cannot_deliver_after_audit_expiry() {
    let review = super::tests::approval::valid(10);
    let mut cache = Cache::isolated();
    cache.approve(review().unwrap(), 50, &review).unwrap();
    let mut queued = cache.queue(review).unwrap();
    let permit = queued.permit();
    let attempt = Attempt::begin(&Target {
        caller: queued.caller(),
        gateway: &permit.provider.0,
        owner: &permit.provider.1,
        export: &permit.export,
    })
    .unwrap();
    queued.deadline = std::time::Instant::now();
    attempt.admit(queued.deadline);
    let done = Completion {
        queued: Arc::new(queued),
        attempt,
        value: Value::Null,
    };
    // Inspecting the journal finalizes expired entries before handoff.
    let _rows = super::audit::records().unwrap();
    assert!(done.finish().is_err());
}
