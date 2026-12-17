//! Serialize worker View events with ordinary worker calls.

use crate::store::guest_files::Active;
use serde_json::Value;
use std::{
    cell::{Cell, RefCell},
    path::{Path, PathBuf},
    rc::{Rc, Weak},
};
use tokio::sync::RwLock;
use vis_gateway_core::{
    ApiError, Gateway,
    views::{WorkerListener, WorkerViews},
};
use vis_guest::{
    CallId,
    runtime::{
        CALL_OWNED_INPUT, Call, CallKind, Capabilities, Fault, INPUT_VALIDATORS, Object, Operation,
        RuntimeFuture, RuntimeWorker, VIEW_EVENTS,
    },
};

pub(in super::super) struct WorkerPeer {
    wire: Box<dyn RuntimeWorker>,
    connection: RwLock<()>,
    tools: Cell<usize>,
    identity: RefCell<Option<Rc<()>>>,
    root: Option<PathBuf>,
    sid: String,
    turn_context: RefCell<Option<(Active, Weak<Relay>)>>,
}

impl WorkerPeer {
    pub(in super::super) fn new(
        wire: Box<dyn RuntimeWorker>,
        root: Option<PathBuf>,
        sid: String,
    ) -> Rc<Self> {
        let peer = Rc::new(Self {
            wire,
            connection: RwLock::new(()),
            tools: Cell::new(0),
            identity: RefCell::new(Some(Rc::new(()))),
            root,
            sid,
            turn_context: RefCell::default(),
        });
        if !peer.sid.is_empty() {
            PEERS.with_borrow_mut(|peers| {
                peers.retain(|peer| peer.strong_count() > 0);
                peers.push(Rc::downgrade(&peer));
            });
        }
        peer
    }

    pub(in super::super) fn is_revoked(&self) -> bool {
        self.identity.borrow().is_none()
    }

    pub(in super::super) fn abort(&self) {
        self.identity.take();
        self.wire.abort();
    }

    pub(in super::super) async fn request(&self, op: Operation) -> Result<Value, Fault> {
        if matches!(&op, Operation::Call(call) if call.kind == CallKind::Tool) {
            let _admitted = self.connection.read().await;
            let turn = self
                .turn_context
                .borrow()
                .as_ref()
                .and_then(|(active, relay)| {
                    active
                        .invocation(&self.sid)
                        .map(|(run, _)| (relay.clone(), run.turn_id))
                });
            self.tools.set(self.tools.get().saturating_add(1));
            let mut work = RunningTool {
                peer: self,
                finished: false,
                turn,
            };
            let reply = self.wire.request(op).await;
            work.finished = true;
            reply
        } else {
            let _admitted = self.connection.write().await;
            self.wire.request(op).await
        }
    }
}

// The socket exchange runs on a host thread. Dropping its future alone does not
// stop a worker blocked in native code. Only an admitted tool owns this stop.
struct RunningTool<'a> {
    peer: &'a WorkerPeer,
    finished: bool,
    turn: Option<(Weak<Relay>, String)>,
}

impl Drop for RunningTool<'_> {
    fn drop(&mut self) {
        let peer = self.peer;
        peer.tools.set(peer.tools.get().saturating_sub(1));
        if !self.finished && peer.tools.get() == 0 {
            if let Some((relay, turn)) = self.turn.take()
                && let Some(relay) = relay.upgrade()
            {
                relay.closing_turn.replace(Some(turn));
            }
            peer.abort();
        }
    }
}

impl RuntimeWorker for WorkerPeer {
    fn abort(&self) {
        self.abort();
    }
    fn request(&self, op: Operation) -> RuntimeFuture<'_, Value> {
        Box::pin(self.request(op))
    }
    fn is_active(&self) -> bool {
        self.identity.borrow().is_some() && self.wire.is_active()
    }
    fn process_key(&self) -> usize {
        self.wire.process_key()
    }
    fn is_busy(&self) -> bool {
        self.wire.is_busy()
    }
    fn timed_call(&self, call: Call, timeout_ms: u64) -> RuntimeFuture<'_, Value> {
        Box::pin(async move {
            let _admitted = self.connection.write().await;
            self.wire.timed_call(call, timeout_ms).await
        })
    }
    fn nested_call(&self, call: Call, parent: Option<CallId>) -> RuntimeFuture<'_, Value> {
        Box::pin(async move {
            if parent.is_none() {
                // The worker is not in this chain. Admit it through the ordinary lock.
                return self.request(Operation::Call(call)).await;
            }
            // Its admitted parent already owns teardown of this connection.
            self.wire.nested_call(call, parent).await
        })
    }
}

thread_local! {
    static PEERS: RefCell<Vec<Weak<WorkerPeer>>> = const { RefCell::new(Vec::new()) };
}

/// Revoke workers in the scope that reloads. No request waits on its old connection.
pub(in crate::host) fn reload(root: Option<&Path>) {
    stop_matching(|peer| root.is_none_or(|root| peer.root.as_deref() == Some(root)));
}

pub(in crate::host) fn release_session(sid: &str) {
    stop_matching(|peer| peer.sid == sid);
}

fn stop_matching(matches: impl Fn(&WorkerPeer) -> bool) {
    PEERS.with_borrow_mut(|peers| {
        peers.retain(|peer| {
            let Some(peer) = peer.upgrade() else {
                return false;
            };
            if matches(&peer) {
                peer.abort();
                false
            } else {
                true
            }
        })
    });
}

#[derive(Default)]
pub(in super::super) struct Relay {
    peer: RefCell<Weak<WorkerPeer>>,
    input_validators: Cell<bool>,
    call_owned_input: Cell<bool>,
    closing_turn: RefCell<Option<String>>,
    inline: RefCell<Option<Rc<WorkerViews>>>,
}

impl Relay {
    pub(in super::super) fn install(
        self: &Rc<Self>,
        peer: &Rc<WorkerPeer>,
        caps: &Capabilities,
        active: Active,
    ) {
        peer.turn_context
            .replace(Some((active, Rc::downgrade(self))));
        self.peer.replace(Rc::downgrade(peer));
        let can_listen = caps.supports(VIEW_EVENTS);
        self.inline.replace(
            peer.identity
                .borrow()
                .as_ref()
                .map(|id| Rc::new(WorkerViews::new(id, can_listen))),
        );
        self.input_validators.set(caps.supports(INPUT_VALIDATORS));
        self.call_owned_input.set(caps.supports(CALL_OWNED_INPUT));
    }

    pub(super) async fn after_turn(&self, gw: &Gateway, sid: &str) {
        let Some(turn) = self.closing_turn.borrow().clone() else {
            return;
        };
        let hub = gw.services().events.hub();
        let clock = &*gw.ports().clock;
        if hub.current_turn(sid).as_deref() != Some(&turn) {
            return;
        }
        let mut events = hub.subscribe_raw(
            (sid.into(), gw.services().events.cursor(sid)),
            clock.wall_ms(),
            None,
        );
        // A failed terminal write must not leave the form open indefinitely.
        let timeout = clock.sleep(30_000);
        tokio::pin!(timeout);
        loop {
            tokio::select! {
                _ = &mut timeout => break,
                event = std::future::poll_fn(|cx| events.poll_event(cx, clock.wall_ms())) => {
                    if event.is_none() || hub.current_turn(sid).as_deref() != Some(&turn) {
                        break;
                    }
                }
            }
        }
    }

    pub(super) async fn disconnected(&self, gateway: &Weak<Gateway>, sid: &str) {
        if let Some(gw) = gateway.upgrade() {
            self.close_inline(&gw, sid).await;
        }
        if let Some(peer) = self.peer.borrow().upgrade() {
            peer.identity.take();
        }
    }

    pub(super) async fn close_inline(&self, gw: &Gateway, sid: &str) {
        let worker = self.inline.borrow().clone();
        if let Some(worker) = worker {
            self.after_turn(gw, sid).await;
            let _ = worker.close_inline(gw, sid).await;
        }
    }

    pub(super) fn can_validate(&self) -> bool {
        self.input_validators.get()
    }

    pub(super) fn call_owned_input(&self) -> bool {
        self.call_owned_input.get()
    }

    pub(super) async fn live(
        &self,
        gw: &Rc<Gateway>,
        sid: &str,
        owner: &str,
        payload: Value,
    ) -> Result<Value, ApiError> {
        let stopped = || ApiError::new(410, "view-not-found", "The View worker stopped.");
        let peer = self.peer.borrow().upgrade().ok_or_else(stopped)?;
        let worker = self.inline.borrow().clone().ok_or_else(stopped)?;
        let (value, listener) = worker.live(gw, sid, owner, payload).await?;
        if peer.identity.borrow().is_none() {
            self.close_inline(gw, sid).await;
            return Err(stopped());
        }
        if let Some(listener) = listener {
            crate::server::spawn_local(Box::pin(forward(
                peer,
                Rc::downgrade(gw),
                sid.to_owned(),
                listener,
            )));
        }
        Ok(value)
    }
}

async fn forward(
    peer: Rc<WorkerPeer>,
    gateway: Weak<Gateway>,
    sid: String,
    listener: WorkerListener,
) {
    let Some(clock) = gateway.upgrade().map(|gw| gw.ports().clock.clone()) else {
        return;
    };
    let mut after = 0;
    while let Some((cursor, events)) = listener.next(after, &*clock).await {
        after = cursor;
        if !gateway
            .upgrade()
            .is_some_and(|gw| listener.is_current(gw.views()))
        {
            return;
        }
        for event in events {
            let Some(gw) = gateway.upgrade() else { return };
            let _admitted = peer.connection.write().await;
            if !listener.is_current(gw.views()) {
                return;
            }
            let Some(id) = gw.ports().random.uuid() else {
                return;
            };
            drop(gw);
            let _ = peer
                .wire
                .call(Call {
                    package: None,
                    call: CallId(id),
                    kind: CallKind::Callback,
                    target: "view_event".into(),
                    arguments: Object::from_iter([("event".into(), event)]),
                    context: vis_engine::context::SessionContext::extension(&sid),
                })
                .await;
        }
    }
}

#[cfg(test)]
mod tests {
    use super::super::input::{Inputs, Secrets};
    use super::*;
    use serde_json::json;
    use std::{
        future::Future,
        task::{Context, Waker},
    };
    use vis_events::Kind;
    use vis_gateway_core::views::Owner;
    use vis_gateway_core::{
        Config, Ports,
        ports::Readiness,
        services::Services,
        store::{SessionFacts, Store, StoreFuture},
        testing::{CountedIds, InlineSpawner, ManualClock, ready},
    };

    #[test]
    fn lint_runs_while_tests_wait_and_dropping_lint_keeps_tests_alive() {
        struct Waiting(Rc<Cell<usize>>);
        impl RuntimeWorker for Waiting {
            fn abort(&self) {
                self.0.set(0);
            }
            fn request(&self, _: Operation) -> RuntimeFuture<'_, Value> {
                self.0.set(self.0.get() + 1);
                Box::pin(std::future::pending())
            }
        }
        let count = Rc::new(Cell::new(0));
        let peer = WorkerPeer::new(Box::new(Waiting(count.clone())), None, String::new());
        let tool = |name: &str| {
            Operation::Call(Call {
                package: None,
                call: CallId(name.into()),
                target: name.into(),
                kind: CallKind::Tool,
                arguments: Object::new(),
                context: Object::new(),
            })
        };
        let mut cx = Context::from_waker(Waker::noop());
        let mut tests = Box::pin(peer.request(tool("run_tests")));
        let mut lint = Box::pin(peer.request(tool("check")));
        assert!(tests.as_mut().poll(&mut cx).is_pending());
        assert!(lint.as_mut().poll(&mut cx).is_pending());
        assert_eq!(count.get(), 2);
        drop(lint);
        assert!(peer.is_active());
        assert!(tests.as_mut().poll(&mut cx).is_pending());
        assert_eq!(count.get(), 2);
        drop(tests);
        assert_eq!(count.get(), 0);
    }

    struct EmptyStore;
    impl Store for EmptyStore {
        fn session_get(&self, _: String) -> StoreFuture<'_, Option<SessionFacts>> {
            Box::pin(async { Ok(None) })
        }
    }

    #[test]
    fn cancelled_turn_precedes_the_exact_input_and_live_view_closes() {
        let gw = Rc::new(Gateway::with_services(
            Config::default(),
            Ports {
                clock: Rc::new(ManualClock::new(1)),
                random: Rc::new(CountedIds::default()),
                spawner: Rc::new(InlineSpawner),
            },
            Readiness::Ready,
            Services {
                store: Rc::new(EmptyStore),
                ..Services::default()
            },
        ));
        let sid = "00000000-0000-4000-8000-000000000001";
        let events = &gw.services().events;
        let hub = events.hub();
        let turn = [("turn_id".into(), json!("turn"))].into_iter().collect();
        hub.publish(Kind::TurnStarted, sid, 1, turn, true).unwrap();

        let weak = Rc::downgrade(&gw);
        let relay = Relay::default();
        let identity = Rc::new(());
        let worker = Rc::new(WorkerViews::new(&identity, true));
        relay.inline.replace(Some(worker.clone()));
        let (live, _) = ready(worker.live(
            &gw,
            sid,
            "test",
            json!({
                "op":"open", "view":{"title":"Progress", "placement":"inline", "nodes":[{"id":"title","type":"heading","text":"Test"}]}
            }),
        ))
        .unwrap();
        let inputs = Inputs::new(Secrets::default());
        let input = ready(gw.views().open_worker_input(
            &gw,
            sid,
            Owner::Extension("test".into()),
            json!({"title":"Input", "timeout_ms":0, "nodes":[{"id":"value","type":"plaintext","label":"Value"}]}),
            &Value::Null,
        ))
        .unwrap();
        let input = json!(inputs.register(Some(CallId("call".into())), input));
        let cursor = events.cursor(sid);
        relay.closing_turn.replace(Some("turn".into()));
        drop(identity);

        let mut close = Box::pin(async {
            inputs.close(&weak, sid, &relay, None).await;
            relay.disconnected(&weak, sid).await;
        });
        let mut cx = Context::from_waker(Waker::noop());
        assert!(close.as_mut().poll(&mut cx).is_pending());
        assert_eq!(events.cursor(sid), cursor);
        let terminal = [("turn_id".into(), json!("turn"))].into_iter().collect();
        hub.publish(Kind::TurnCancelled, sid, 1, terminal, true)
            .unwrap();
        ready(close);
        let page = hub.raw_since(sid, cursor, 1).unwrap();
        assert_eq!(page.events.len(), 3);
        assert_eq!(page.events[0]["type"], "turn.cancelled");
        for (closed, id) in page.events[1..].iter().zip([&input, &live["view_id"]]) {
            assert_eq!(closed["type"], "view.close");
            assert_eq!(&closed["view_id"], id);
            assert_eq!(closed["result"]["reason"], "interrupted");
        }
    }
}
