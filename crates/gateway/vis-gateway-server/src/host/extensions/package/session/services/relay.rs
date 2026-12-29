//! Serialize worker View events with ordinary worker calls.

use super::super::views::EventArguments;
use crate::store::guest_files::Active;
use serde_json::Value;
use std::sync::{
    Arc, Weak,
    atomic::{AtomicBool, AtomicUsize, Ordering},
};
use tokio::sync::RwLock;
use vis_codec::lock::Lock;
use vis_contract::{
    open::fields_of,
    worker::{
        CALL_OWNED_INPUT, Call, CallId, CallKind, Capabilities, Fault, INPUT_VALIDATORS, Operation,
        VIEW_EVENTS,
    },
};
use vis_gateway_core::{
    ApiError, Gateway,
    views::{WorkerListener, WorkerViews},
};
use vis_tools::worker::HostValue;
use vis_tools::worker::runtime::{RuntimeFuture, RuntimeWorker};

pub(in super::super) struct WorkerPeer {
    wire: Box<dyn RuntimeWorker>,
    connection: RwLock<()>,
    tools: AtomicUsize,
    identity: Lock<Option<Arc<()>>>,
    sid: String,
    turn_context: Lock<Option<(Active, Weak<Relay>)>>,
}

impl WorkerPeer {
    pub(in super::super) fn new(wire: Box<dyn RuntimeWorker>, sid: String) -> Arc<Self> {
        let peer = Arc::new(Self {
            wire,
            connection: RwLock::new(()),
            tools: AtomicUsize::new(0),
            identity: Lock::new(Some(Arc::new(()))),
            sid,
            turn_context: Lock::default(),
        });
        if !peer.sid.is_empty() {
            let mut peers = PEERS.lock();
            peers.retain(|peer| peer.strong_count() > 0);
            peers.push(Arc::downgrade(&peer));
        }
        peer
    }

    pub(in super::super) fn is_revoked(&self) -> bool {
        self.identity.lock().is_none()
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
                .lock()
                .as_ref()
                .and_then(|(active, relay)| {
                    active
                        .invocation(&self.sid)
                        .map(|(run, _)| (relay.clone(), run.turn_id.clone()))
                });
            self.tools.fetch_add(1, Ordering::SeqCst);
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
        let last = peer.tools.fetch_sub(1, Ordering::SeqCst) == 1;
        if !self.finished && last {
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
        self.identity.lock().is_some() && self.wire.is_active()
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

static PEERS: Lock<Vec<Weak<WorkerPeer>>> = Lock::new(Vec::new());

/// Stop every worker of a session that closed or moved, also in the middle of a call.
/// A reload does not come here: it lets the running work finish.
pub(in crate::host) fn release_session(sid: &str) {
    let mut closed = Vec::new();
    PEERS.lock().retain(|peer| {
        let Some(peer) = peer.upgrade() else {
            return false;
        };
        let keep = peer.sid != sid;
        if !keep {
            closed.push(peer);
        }
        keep
    });
    // Stop them when the list is open again: a stop can take time.
    for peer in closed {
        peer.abort();
    }
}

#[derive(Default)]
pub(in super::super) struct Relay {
    peer: Lock<Weak<WorkerPeer>>,
    input_validators: AtomicBool,
    call_owned_input: AtomicBool,
    closing_turn: Lock<Option<String>>,
    inline: Lock<Option<Arc<WorkerViews>>>,
}

impl Relay {
    pub(in super::super) fn install(
        self: &Arc<Self>,
        peer: &Arc<WorkerPeer>,
        caps: &Capabilities,
        active: Active,
    ) {
        peer.turn_context
            .replace(Some((active, Arc::downgrade(self))));
        self.peer.replace(Arc::downgrade(peer));
        let can_listen = caps.supports(VIEW_EVENTS);
        self.inline.replace(
            peer.identity
                .lock()
                .as_ref()
                .map(|id| Arc::new(WorkerViews::new(id, can_listen))),
        );
        self.input_validators
            .store(caps.supports(INPUT_VALIDATORS), Ordering::SeqCst);
        self.call_owned_input
            .store(caps.supports(CALL_OWNED_INPUT), Ordering::SeqCst);
    }

    pub(super) async fn after_turn(&self, gw: &Gateway, sid: &str) {
        let Some(turn) = self.closing_turn.lock().clone() else {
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
        // End the identity first. A view that opens at the same time then either is
        // there for the close below, or sees the end and closes itself.
        let peer = self.peer.lock().upgrade();
        if let Some(peer) = peer {
            peer.identity.take();
        }
        if let Some(gw) = gateway.upgrade() {
            self.close_inline(&gw, sid).await;
        }
    }

    pub(super) async fn close_inline(&self, gw: &Gateway, sid: &str) {
        let worker = self.inline.lock().clone();
        if let Some(worker) = worker {
            self.after_turn(gw, sid).await;
            let _ = worker.close_inline(gw, sid).await;
        }
    }

    pub(super) fn can_validate(&self) -> bool {
        self.input_validators.load(Ordering::SeqCst)
    }

    pub(super) fn call_owned_input(&self) -> bool {
        self.call_owned_input.load(Ordering::SeqCst)
    }

    pub(super) async fn live(
        &self,
        gw: &Arc<Gateway>,
        sid: &str,
        owner: &str,
        payload: Value,
    ) -> Result<HostValue, ApiError> {
        let stopped = || ApiError::new(410, "view-not-found", "The View worker stopped.");
        let peer = self.peer.lock().upgrade().ok_or_else(stopped)?;
        let worker = self.inline.lock().clone().ok_or_else(stopped)?;
        let (answer, listener) = worker.live(gw, sid, owner, payload).await?;
        if peer.identity.lock().is_none() {
            self.close_inline(gw, sid).await;
            return Err(stopped());
        }
        if let Some(listener) = listener {
            crate::server::spawn(Box::pin(forward(
                peer,
                Arc::downgrade(gw),
                sid.to_owned(),
                listener,
            )));
        }
        Ok(HostValue::new(answer))
    }
}

async fn forward(
    peer: Arc<WorkerPeer>,
    gateway: Weak<Gateway>,
    sid: String,
    listener: WorkerListener,
) {
    let Some(clock) = gateway.upgrade().map(|gw| gw.ports().clock.clone()) else {
        return;
    };
    let mut after = listener.start;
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
            let (event, delivery) = listener.deliver(&gw, &event);
            drop(gw);
            let called = peer
                .wire
                .call(Call {
                    package: None,
                    call: CallId(id),
                    kind: CallKind::Callback,
                    target: "view_event".into(),
                    arguments: fields_of(EventArguments { event }),
                    context: vis_engine::context::SessionContext::extension(&sid),
                })
                .await;
            if let (Ok(_), Some(delivery)) = (called, delivery) {
                delivery.done().await;
            }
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
        sync::atomic::{AtomicU64, Ordering},
        task::{Context, Waker},
        time::{Duration, Instant},
    };
    use vis_contract::{
        event::{Payload, TurnEnded, TurnStarted},
        open::Object,
        turns::TurnSettledStatus,
    };
    use vis_gateway_core::views::{FormOpening, Owner};
    use vis_gateway_core::{
        Config, Ports,
        ports::Readiness,
        services::Services,
        store::{SessionFacts, Store, StoreFuture},
        testing::{CountedIds, InlineSpawner, ManualClock, race, ready},
    };

    struct Idle;
    impl RuntimeWorker for Idle {
        fn abort(&self) {}
        fn request(&self, _: Operation) -> RuntimeFuture<'_, Value> {
            Box::pin(std::future::pending())
        }
    }

    #[test]
    fn lint_runs_while_tests_wait_and_dropping_lint_keeps_tests_alive() {
        struct Waiting(Arc<AtomicUsize>);
        impl RuntimeWorker for Waiting {
            fn abort(&self) {
                self.0.store(0, Ordering::SeqCst);
            }
            fn request(&self, _: Operation) -> RuntimeFuture<'_, Value> {
                self.0.fetch_add(1, Ordering::SeqCst);
                Box::pin(std::future::pending())
            }
        }
        let count = Arc::new(AtomicUsize::new(0));
        let peer = WorkerPeer::new(Box::new(Waiting(count.clone())), String::new());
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
        assert_eq!(count.load(Ordering::SeqCst), 2);
        drop(lint);
        assert!(peer.is_active());
        assert!(tests.as_mut().poll(&mut cx).is_pending());
        assert_eq!(count.load(Ordering::SeqCst), 2);
        drop(tests);
        assert_eq!(count.load(Ordering::SeqCst), 0);
    }

    struct EmptyStore;
    impl Store for EmptyStore {
        fn session_get(&self, _: String) -> StoreFuture<'_, Option<SessionFacts>> {
            Box::pin(async { Ok(None) })
        }
    }

    /// As the real events: the publishers of a session go one by one.
    #[derive(Default)]
    struct InOrder(vis_events::Hub, Lock<()>);
    impl vis_gateway_core::services::Events for InOrder {
        fn hub(&self) -> &vis_events::Hub {
            &self.0
        }
        fn publish_view<'a>(
            &'a self,
            sid: Option<&'a str>,
            ts: u64,
            payload: Payload,
            durable: bool,
        ) -> vis_gateway_core::services::ApiFuture<'a, ()> {
            let _turn = self.1.lock();
            let sent = self.0.publish(sid.unwrap(), ts, payload, durable);
            sent.unwrap();
            Box::pin(std::future::ready(Ok(())))
        }
    }

    fn gateway() -> Arc<Gateway> {
        Arc::new(Gateway::with_services(
            Config::default(),
            Ports {
                clock: Arc::new(ManualClock::new(1)),
                random: Arc::new(CountedIds::default()),
                spawner: Arc::new(InlineSpawner),
            },
            Readiness::Ready,
            Services {
                store: Arc::new(EmptyStore),
                events: Arc::new(InOrder::default()),
                ..Services::default()
            },
        ))
    }

    fn open_input(gw: &Gateway, sid: &str) -> vis_gateway_core::views::WorkerReceipt {
        ready(gw.views().open_worker_input(
            gw,
            sid,
            Owner::Extension("test".into()),
            FormOpening::read(json!({"title":"Input", "timeout_ms":0, "nodes":[{"id":"value","type":"plaintext","label":"Value"}]})),
            None,
        ))
        .unwrap()
    }

    const SID: &str = "00000000-0000-4000-8000-000000000001";

    /// The views that a client of the events has open.
    fn open_views(gw: &Gateway) -> usize {
        let mut open = std::collections::BTreeSet::new();
        let page = gw.services().events.hub().raw_since(SID, 0, 1);
        for event in &page.events {
            let id = event.payload().view_id().unwrap();
            if event.kind() == vis_events::Kind::ViewOpen {
                open.insert(id);
            } else {
                open.remove(id);
            }
        }
        open.len()
    }

    #[test]
    fn a_view_that_opens_while_its_worker_ends_closes() {
        let round = AtomicU64::new(0);
        race(
            || {
                let (gw, relay) = (gateway(), Relay::default());
                let peer = WorkerPeer::new(Box::new(Idle), String::new());
                let views = WorkerViews::new(peer.identity.lock().as_ref().unwrap(), false);
                relay.inline.replace(Some(Arc::new(views)));
                relay.peer.replace(Arc::downgrade(&peer));
                (gw, relay, peer)
            },
            |(gw, relay, _)| {
                let view = json!({
                    "op":"open", "view":{"title":"Progress", "placement":"inline", "nodes":[{"id":"title","type":"heading","text":"Test"}]}
                });
                drop(ready(relay.live(gw, SID, "test", view)));
            },
            |(gw, relay, _)| {
                // An open takes about 0.1 ms and an end much less: meet each part of it.
                let wait = Duration::from_nanos(round.fetch_add(50, Ordering::SeqCst));
                let start = Instant::now();
                while start.elapsed() < wait {
                    std::hint::spin_loop();
                }
                ready(relay.disconnected(&Arc::downgrade(gw), SID));
            },
            |(gw, ..)| {
                assert_eq!(open_views(&gw), 0, "a view has no worker");
            },
        );
    }

    #[test]
    fn an_input_that_opens_while_its_call_ends_closes() {
        for ended in [Some(CallId("call".into())), None] {
            race(
                || {
                    let gw = gateway();
                    let input = open_input(&gw, SID);
                    let inputs = Inputs::new(Secrets::default());
                    let cancel = vis_tools::worker::host::CallbackCancel::default();
                    (gw, Lock::new(Some(input)), inputs, cancel)
                },
                |(gw, input, inputs, cancel)| {
                    let input = input.take().unwrap();
                    if let Err(input) = inputs.register(Some(CallId("call".into())), input, cancel)
                    {
                        ready(input.close(gw, true)).unwrap();
                    }
                },
                |(gw, _, inputs, cancel)| {
                    cancel.cancel();
                    let weak = Arc::downgrade(gw);
                    ready(inputs.close(&weak, SID, &Relay::default(), ended.as_ref()));
                },
                |(gw, ..)| {
                    assert_eq!(open_views(&gw), 0, "an input has no call");
                },
            );
        }
    }

    #[test]
    fn cancelled_turn_precedes_the_exact_input_and_live_view_closes() {
        let (gw, sid) = (gateway(), SID);
        let events = &gw.services().events;
        let hub = events.hub();
        let turn = Payload::TurnStarted(TurnStarted::new("turn".into()).into());
        hub.publish(sid, 1, turn, true).unwrap();

        let weak = Arc::downgrade(&gw);
        let relay = Relay::default();
        let identity = Arc::new(());
        let worker = Arc::new(WorkerViews::new(&identity, true));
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
        let live = json!(live);
        let inputs = Inputs::new(Secrets::default());
        let input = open_input(&gw, sid);
        let cancel = vis_tools::worker::host::CallbackCancel::default();
        let input = inputs.register(Some(CallId("call".into())), input, &cancel);
        let input = json!(input.ok().unwrap());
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
        let end = TurnEnded::new("turn".into(), TurnSettledStatus::Cancelled);
        hub.publish(sid, 1, Payload::from(end), true).unwrap();
        ready(close);
        let page = json!(hub.raw_since(sid, cursor, 1));
        let events = page["events"].as_array().unwrap();
        assert_eq!(events.len(), 3);
        assert_eq!(events[0]["type"], "turn.cancelled");
        for (closed, id) in events[1..].iter().zip([&input, &live["view_id"]]) {
            assert_eq!(closed["type"], "view.close");
            assert_eq!(&closed["view_id"], id);
            assert_eq!(closed["result"]["reason"], "interrupted");
        }
    }
}
