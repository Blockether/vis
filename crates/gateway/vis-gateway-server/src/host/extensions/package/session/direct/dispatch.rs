//! One-shot local host port. Only the host chooses a frozen package and an
//! approval slot. No caller-supplied call ID, tool name or fallback handler.
use super::{
    Snapshot,
    approval::{Cache, Queued, Review},
    denied, execute,
    quota::Reservation,
};
use serde_json::{Map, Value};
use std::{io, path::Path, sync::Arc};
use vis_gateway_core::extensions::{
    capabilities::{Boundary, typed},
    packages::Scope,
};
use vis_guest::CallId;

pub(in super::super) struct Target<'a> {
    pub gateway: &'a str,
    pub owner: &'a str,
    pub export: &'a str,
}

pub(in super::super) struct Pending<'a> {
    queued: Arc<Queued>,
    reservation: Arc<Reservation>,
    snapshot: &'a Snapshot,
    resources: &'a Path,
    arguments: Map<String, Value>,
}

/// The value cannot leave this module until the final authority check.
pub(in super::super) struct Completion {
    queued: Arc<Queued>,
    value: Value,
}

pub(in super::super) fn queue<'a>(
    target: Target<'_>,
    cache: &Cache,
    review: Review,
    snapshot: &'a Snapshot,
    resources: &'a Path,
    raw: &[u8],
) -> io::Result<Pending<'a>> {
    let queued = cache.queue(review).map_err(|_| denied())?;
    let permit = queued.permit();
    if permit.boundary == Boundary::Federated
        || permit.provider.0 != target.gateway
        || permit.provider.1 != target.owner
        || permit.export != target.export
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
    Pending::prepare(queued, snapshot, resources, raw)
}

impl<'a> Pending<'a> {
    pub(super) fn prepare(
        queued: Queued,
        snapshot: &'a Snapshot,
        resources: &'a Path,
        raw: &[u8],
    ) -> io::Result<Self> {
        let permit = queued.permit();
        // The SDK binds its entire registry. Only a single standalone tool
        // can bind without also exposing a private method or callback.
        let manifest = &snapshot.declaration;
        if !matches!(manifest["tools"].as_array().map(Vec::as_slice), Some([tool]) if tool["id"] == permit.operation)
            || super::CALLBACKS
                .iter()
                .map(|(key, _)| *key)
                .chain(["groups"])
                .any(|key| {
                    manifest
                        .get(key)
                        .is_some_and(|rows| rows.as_array().is_none_or(|rows| !rows.is_empty()))
                })
            || ["activation", "context", "prompt"]
                .iter()
                .any(|key| manifest[*key].is_object())
        {
            return Err(denied());
        }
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
        Ok(Self {
            reservation: Arc::new(queued.reserve()?),
            queued: Arc::new(queued),
            snapshot,
            resources,
            arguments,
        })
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
        .map_err(|_| denied())??;
        Ok(Completion {
            queued: self.queued,
            value,
        })
    }
}

impl Completion {
    /// Transfer to the host by a single move. Never run a caller callback
    /// between the deadline check and handoff.
    pub(in super::super) fn finish(self) -> io::Result<Value> {
        let _guard = self.queued.delivery().map_err(|_| denied())?;
        Ok(self.value)
    }
}
