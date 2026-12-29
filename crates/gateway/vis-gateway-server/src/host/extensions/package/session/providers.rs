//! Keep provider exports from the same reviewed snapshot as their worker.

use super::*;
use vis_gateway_core::{ApiError, extensions::AuthPrint};

const SLOTS: [&str; 10] = [
    "get_token_fn",
    "detect_fn",
    "status_fn",
    "logout_fn",
    "limits_fn",
    "refresh_token_fn",
    "auth_fn",
    "auth_prompt_fn",
    "enrich_models_fn",
    "on_selected_fn",
];

pub(super) struct Provider {
    worker: usize,
    /// The declared row, with only the callbacks that the worker bound.
    declaration: Value,
    slots: BTreeMap<String, String>,
}

/// A declared row, whose callbacks replace the ones that its author wrote.
#[derive(Serialize)]
struct Narrowed<'a> {
    #[serde(flatten)]
    declared: &'a Value,
    #[serde(skip_serializing_if = "Option::is_none")]
    callbacks: Option<&'a BTreeMap<String, String>>,
}

/// Each provider with an ID and a label, and its known callbacks: the slot and its handler.
pub(super) fn declared(
    decl: &Manifest,
) -> impl Iterator<
    Item = (
        &Whole<manifest::Provider>,
        impl Iterator<Item = (&String, &String)>,
    ),
> {
    let named = |row: &&Whole<manifest::Provider>| {
        !row.id.trim().is_empty() && !row.label.trim().is_empty()
    };
    decl.providers.iter().filter(named).map(|row| {
        let slots = row.callbacks.iter().flatten();
        (
            row,
            slots.filter(|(slot, _)| SLOTS.contains(&slot.as_str())),
        )
    })
}

pub(super) fn target(id: &str, slot: &str) -> String {
    format!("providers/{id}/{slot}")
}

impl Extensions {
    pub(super) fn add_providers(&mut self, worker: usize, bound: &Bound, decl: &Manifest) {
        for (row, slots) in declared(decl) {
            self.providers.entry(row.id.clone()).or_insert_with(|| {
                let slots: BTreeMap<_, _> = slots
                    .filter(|(slot, _)| bound.bound.contains(&target(&row.id, slot)))
                    .map(|(slot, handler)| (slot.clone(), handler.clone()))
                    .collect();
                let declaration = json!(Narrowed {
                    declared: &row.json,
                    callbacks: row.callbacks.is_some().then_some(&slots),
                });
                Provider {
                    worker,
                    declaration,
                    slots,
                }
            });
        }
    }

    pub(in crate::host) fn provider_ids(&self) -> impl Iterator<Item = &str> {
        self.providers.keys().map(String::as_str)
    }

    /// True when a worker ended for good. A crashed worker is not revoked.
    /// While a [`Hold`] exists and this is false, a reload does not stop the workers.
    pub(in crate::host) fn is_revoked(&self) -> bool {
        self.workers.iter().any(|worker| worker.peer.is_revoked())
    }

    /// Keep the workers for one block or command. A hold does not save a scope that
    /// already ended: check [`Self::is_revoked`] after the hold.
    pub(in crate::host) fn hold(self: &Arc<Self>) -> Hold {
        self.change_usage(|usage| usage.holds = usage.holds.saturating_add(1));
        Hold(self.clone())
    }

    /// True when the scope ended. Work that holds it can still finish.
    pub(in crate::host) fn is_retired(&self) -> bool {
        self.usage.get().is_retired
    }

    /// End the scope. The workers stop now, or when the last hold ends.
    pub(in crate::host) fn retire(&self) {
        self.change_usage(|usage| usage.is_retired = true);
    }

    pub(in crate::host) fn is_held(&self) -> bool {
        self.usage.get().holds != 0
    }

    /// Change the usage. Stop the workers when that ends the scope for good.
    pub(super) fn change_usage(&self, change: impl FnOnce(&mut Usage)) {
        let is_over = {
            let mut usage = self.usage.lock();
            change(&mut usage);
            usage.is_over |= usage.is_retired && usage.holds == 0;
            usage.is_over
        };
        if is_over {
            self.stop();
        }
    }

    /// Stop the installed packages that are not in `approved`, also in the middle of a
    /// call. A loose file has no approval, so its work can finish.
    pub(in crate::host) fn stop_unapproved(&self, approved: &BTreeSet<String>) {
        for worker in &self.workers {
            if !worker.discovered && !approved.contains(&worker.owner) {
                worker.peer.abort();
            }
        }
    }

    pub(in crate::host) fn stop(&self) {
        for worker in &self.workers {
            worker.peer.abort();
        }
    }

    pub(in crate::host) fn provider(&self, id: &str) -> Option<&Value> {
        self.providers.get(id).map(|p| &p.declaration)
    }

    pub(in crate::host) async fn provider_call(
        &self,
        id: &str,
        slot: &str,
        arguments: Object,
        context: CallContext,
        print: Option<AuthPrint>,
    ) -> Result<Value, ApiError> {
        let unavailable = || {
            ApiError::new(
                404,
                "extension-provider-unavailable",
                "This provider callback is not available.",
            )
        };
        let provider = self.providers.get(id).ok_or_else(unavailable)?;
        if !provider.slots.contains_key(slot) {
            return Err(unavailable());
        }
        let call = CallId(crate::server::NativeRandom.uuid().ok_or_else(unavailable)?);
        let worker = self.workers.get(provider.worker).ok_or_else(unavailable)?;
        let _scope = print
            .filter(|_| slot == "auth_fn")
            .map(|print| worker.provider.begin_call(&call, id.into(), Some(print)));
        worker
            .peer
            .request(Frame::Call(Call {
                package: None,
                call: call.clone(),
                target: target(id, slot),
                kind: CallKind::Callback,
                arguments,
                context,
            }))
            .await
            .map_err(|_| {
                ApiError::new(
                    502,
                    "extension-provider-failed",
                    "The provider callback did not complete.",
                )
            })
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use vis_tools::worker::runtime::RuntimeFuture;

    struct Fake(&'static str);
    impl vis_tools::worker::runtime::RuntimeWorker for Fake {
        fn abort(&self) {}
        fn request(&self, op: Frame) -> RuntimeFuture<'_, Value> {
            Box::pin(async move {
                let Frame::Call(call) = op else {
                    panic!("expected a call")
                };
                assert_eq!(call.kind, CallKind::Callback);
                Ok(
                    json!({"worker":self.0,"target":call.target,"arguments":call.arguments,"context":call.context}),
                )
            })
        }
    }

    fn scope(wire: Box<dyn vis_tools::worker::runtime::RuntimeWorker>) -> Arc<Extensions> {
        let mut installed = Extensions::default();
        installed.add(
            &mut std::collections::BTreeMap::new(),
            worker(wire, "test"),
            Bound {
                bound: Vec::new(),
                grants: None,
            },
            &Manifest::default(),
        );
        Arc::new(installed)
    }

    fn worker(wire: Box<dyn vis_tools::worker::runtime::RuntimeWorker>, owner: &str) -> Worker {
        Worker {
            peer: services::WorkerPeer::new(wire, String::new()),
            discovered: false,
            owner: owner.into(),
            views: None,
            provider: Default::default(),
            activity: services::activity::Activity::new(
                Default::default(),
                Default::default(),
                String::new(),
            ),
            shells: None,
        }
    }

    #[test]
    fn a_held_scope_that_is_not_revoked_keeps_its_workers() {
        vis_gateway_core::testing::race(
            || {
                (
                    scope(Box::new(Fake("one"))),
                    vis_codec::lock::Lock::new(None),
                )
            },
            |(scope, held)| {
                let hold = scope.hold();
                // As a block does: hold, then check that the scope is not over.
                held.replace((!scope.is_revoked()).then_some(hold));
            },
            |(scope, _)| scope.retire(),
            |(scope, held)| {
                let admitted = held.take();
                assert_eq!(admitted.is_some(), scope.is_active());
                drop(admitted);
                assert!(!scope.is_active(), "a retired scope keeps its workers");
            },
        );
    }

    /// A lane of a shared process: lanes with the same process give one key.
    struct Lane(usize);
    impl vis_tools::worker::runtime::RuntimeWorker for Lane {
        fn abort(&self) {}
        fn request(&self, _: Frame) -> RuntimeFuture<'_, Value> {
            Box::pin(async { Ok(Value::Null) })
        }
        fn process_key(&self) -> usize {
            self.0
        }
    }

    #[test]
    fn a_shared_process_counts_once_and_each_lane_counts_as_a_worker() {
        let mut installed = Extensions::default();
        let mut tools = std::collections::BTreeMap::new();
        let wires: [Box<dyn vis_tools::worker::runtime::RuntimeWorker>; 4] = [
            Box::new(Lane(7)),
            Box::new(Lane(7)),
            Box::new(Fake("own")),
            Box::new(Fake("own")),
        ];
        for (index, wire) in wires.into_iter().enumerate() {
            let owner = format!("ext{index}");
            installed.add(
                &mut tools,
                worker(wire, &owner),
                Bound {
                    bound: Vec::new(),
                    grants: None,
                },
                &Manifest::default(),
            );
        }
        assert_eq!(installed.live_workers(), 4);
        assert_eq!(installed.live_processes(), 3);
        installed.workers[2].peer.abort();
        assert_eq!(installed.live_processes(), 2);
    }

    #[tokio::test]
    async fn dispatches_only_bound_callbacks_to_the_reviewed_worker() {
        let decl = Declaration::read(json!({"providers":[{"id":"fixture","label":"Fixture",
            "callbacks":{"get_token_fn":"token","status_fn":"status"}}]}))
        .unwrap();
        let bound = Bound {
            bound: vec![target("fixture", "status_fn")],
            grants: None,
        };
        check_bind(&decl, &bound).unwrap();
        let mut installed = Extensions::default();
        let mut tools = std::collections::BTreeMap::new();
        for name in ["first", "second"] {
            installed.add(
                &mut tools,
                worker(Box::new(Fake(name)), name),
                bound.clone(),
                &decl,
            );
        }
        assert_eq!(
            installed.provider("fixture").unwrap()["callbacks"],
            json!({"status_fn":"status"})
        );
        assert!(
            installed
                .provider_call(
                    "fixture",
                    "get_token_fn",
                    Object::new(),
                    CallContext::default(),
                    None
                )
                .await
                .is_err()
        );
        assert!(
            installed
                .provider_call(
                    "other",
                    "status_fn",
                    Object::new(),
                    CallContext::default(),
                    None
                )
                .await
                .is_err()
        );
        let response = installed
            .provider_call(
                "fixture",
                "status_fn",
                Object::new(),
                CallContext::of_session("s1"),
                None,
            )
            .await
            .unwrap();
        assert_eq!(
            response,
            json!({"worker":"first","target":"providers/fixture/status_fn","arguments":{},"context":{"session":{"id":"s1"}}})
        );
    }
}
