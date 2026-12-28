use super::*;
use crate::{server::NativeRandom, store::NativeStore};
use serde_json::{Value, json};
use std::{
    fs,
    path::PathBuf,
    sync::atomic::{AtomicBool, Ordering},
    task::{Context, Poll, Waker},
};
use vis_contract::{
    activity::{Projection, Row, Signal},
    event::{StepText, StepTextField},
    nullable::Nullable,
    turns::{QueuePauseReason, RequestKind, TurnCouncil, TurnStatus},
};
use vis_events::{Sleep, Sse, StreamClock, Subscription};
use vis_gateway_core::{
    events::ByteStream, ports::Random, store::NewSession, testing::ManualClock,
};
use vis_testkit::assert_schema;

struct Home(PathBuf);

impl Home {
    fn new() -> Self {
        let path = std::env::temp_dir().join(format!(
            "vis-native-events-{}",
            NativeRandom.uuid().unwrap()
        ));
        fs::create_dir(&path).unwrap();
        Self(path)
    }
}

impl Drop for Home {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

#[cfg(feature = "identity-bootstrap")]
#[test]
fn a_member_sends_no_progress_to_a_second_unchecked_publication() {
    let owner = "row-for-child-progress";
    assert!(forward_progress(Some(owner), || true));
    crate::host::runtime::member::end(owner);
    assert!(!forward_progress(Some(owner), || true));
    assert!(forward_progress(None, || true));
    assert!(!forward_progress(None, || false));
}

async fn setup() -> (NativeEvents, SessionFacts, Home) {
    let home = Home::new();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    assert_eq!(opened.await.unwrap(), Ok(()));
    let facts = store
        .session_create(NewSession {
            root: Some(home.0.to_string_lossy().into_owned()),
            ..NewSession::default()
        })
        .await
        .unwrap();
    drop(worker);
    let native = NativeEvents::new(Arc::new(store), Arc::new(ManualClock::new(900)));
    (native, facts.facts, home)
}

#[tokio::test]
async fn a_project_change_stops_progress_waiting_for_the_leader() {
    let (native, facts, _home) = setup().await;
    let leader = facts.session.id;
    let child = format!("child-{leader}");
    let lock = native.lock(&leader);
    let order = lock.lock().await;
    let mut event = std::pin::pin!(CHILD.scope(
        (child.clone(), 0),
        native.publish_view(Some(&leader), 900, question(&leader, "old"), true)
    ));
    assert!(
        std::future::poll_fn(|cx| std::task::Poll::Ready(event.as_mut().poll(cx).is_pending()))
            .await
    );
    drop(crate::host::project_work::Fence::close(vec![child]).unwrap());
    drop(order);
    event.await.unwrap();
    assert!(!native.awaiting(&leader));
}

#[tokio::test]
async fn a_project_change_rejects_an_event_waiting_for_its_session() {
    let (native, facts, _home) = setup().await;
    let sid = facts.session.id;
    let lock = native.lock(&sid);
    let order = lock.lock().await;
    let mut event = std::pin::pin!(native.publish(&sid, question(&sid, "old"), true));
    assert!(
        std::future::poll_fn(|cx| std::task::Poll::Ready(event.as_mut().poll(cx).is_pending()))
            .await
    );
    drop(crate::host::project_work::Fence::close(vec![sid.clone()]).unwrap());
    drop(order);
    event.await.unwrap();
    assert!(!native.awaiting(&sid));
    native
        .publish(&sid, question(&sid, "new"), true)
        .await
        .unwrap();
    assert!(native.awaiting(&sid));
}

#[tokio::test]
async fn event_session_checks_use_scope_without_loading_transcript_stats() {
    struct ScopeOnly(SessionFacts);
    impl Store for ScopeOnly {
        fn session_scope(&self, id: String) -> StoreFuture<'_, Option<SessionFacts>> {
            Box::pin(async move { Ok((id == self.0.session.id).then(|| self.0.clone())) })
        }
    }

    impl EventStore for ScopeOnly {
        fn sessions_known(&self, ids: Vec<String>) -> StoreFuture<'_, BTreeSet<String>> {
            let known = ids.into_iter().filter(|id| *id == self.0.session.id);
            Box::pin(std::future::ready(Ok(known.collect())))
        }
        fn saved_turn(&self, _: String, _: String) -> StoreFuture<'_, Option<vis_store::Turn>> {
            panic!("a new session has no turns");
        }
    }

    let (mut native, facts, _home) = setup().await;
    let sid = facts.session.id.clone();
    native.store = Arc::new(ScopeOnly(facts));
    assert!(native.session_exists(&sid).await.unwrap());
    assert!(!native.session_exists("unknown").await.unwrap());
    assert!(native.load_session(&sid).await.unwrap().is_some());
    assert!(native.load_session("unknown").await.unwrap().is_none());
    assert!(native.load_attach(&sid).await.unwrap().is_some());
    assert!(native.load_attach("unknown").await.unwrap().is_none());
}

fn payload(kind: Kind, body: Value) -> Payload {
    Payload::read(kind, &body).unwrap()
}

/// An event that opens a question.
fn question(sid: &str, id: &str) -> Payload {
    let mut view = vis_testkit::load_fixture("view")["input"].clone();
    view["id"] = json!(id);
    view["session_id"] = json!(sid);
    payload(
        Kind::ViewOpen,
        json!({"kind":"input","view_id":id,"view":view}),
    )
}

fn next(sub: &mut Subscription) -> Value {
    let Poll::Ready(Some(frame)) = sub.poll_event(&mut Context::from_waker(Waker::noop()), 900)
    else {
        panic!("expected a subscription frame")
    };
    json!(frame)
}

struct FleetClock;

impl StreamClock for FleetClock {
    fn wall_ms(&self) -> u64 {
        900
    }
    fn sleep(&self, _: u64) -> Sleep {
        Box::pin(std::future::pending())
    }
}

fn open_fleet(native: &NativeEvents) -> ByteStream {
    let attach = native
        .hub
        .open_attach("fleet".into(), "epoch".into(), None, true, 900)
        .unwrap();
    Box::pin(Sse::attach(attach, Arc::new(FleetClock)))
}

fn fleet_next(stream: &mut ByteStream) -> Value {
    let Poll::Ready(Some(frame)) = stream
        .as_mut()
        .poll_next(&mut Context::from_waker(Waker::noop()))
    else {
        panic!("expected a fleet frame")
    };
    let mut decoder = vis_codec::sse::Decoder::default();
    let items = decoder.push(&frame).unwrap();
    let vis_codec::sse::Item::Event(event) = &items[0] else {
        panic!("expected an SSE event")
    };
    serde_json::from_str(&event.data).unwrap()
}

#[tokio::test]
async fn sdk_notices_wait_for_a_live_stream_and_never_replay() {
    use vis_gateway_core::{
        Body, Config, Gateway, Ports, Request,
        ports::Readiness,
        services::Services,
        testing::{CountedIds, InlineSpawner},
    };
    let (native, facts, _home) = setup().await;
    native.created(&facts);
    let sid = &facts.session.id;
    let g = Gateway::with_services(
        Config::default(),
        Ports {
            clock: Arc::new(ManualClock::new(900)),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Readiness::Ready,
        Services {
            store: native.store.clone(),
            events: Arc::new(native),
            ..Default::default()
        },
    );
    let req = |method, path, body| {
        let mut r = Request::new(method, path).owned_stdio().with_body(body);
        r.headers
            .insert("x-vis-protocol", crate::client::PROTOCOL.to_string());
        r
    };
    let register = g
        .handle(req(
            "POST",
            "/v1/clients",
            br#"{"name":"sdk-notices"}"#.to_vec(),
        ))
        .await;
    let Body::Bytes(body) = register.body else {
        panic!("expected a lease")
    };
    let lease: Value = serde_json::from_slice(&body).unwrap();
    let lease = lease["client_id"].as_str().unwrap();
    for (id, text) in [("repeat", "old"), ("other", "other"), ("repeat", "new")] {
        let mut r = req(
            "POST",
            "/v1/notifications",
            serde_json::to_vec(&json!({
                "text":text,"level":"success","scope":"session","session":sid,"notice_id":id
            }))
            .unwrap(),
        );
        r.headers.insert("x-vis-client-id", lease.to_owned());
        assert_eq!(g.handle(r).await.status, 200);
    }
    let path = format!("/v1/events?sids={sid}&replay=full");
    let open = || {
        let mut r = Request::new("GET", &path);
        r.headers
            .insert("x-vis-protocol", crate::client::PROTOCOL.to_string());
        r.headers.insert("x-vis-client-id", lease.to_owned());
        g.handle(r)
    };
    let Body::Stream(mut stream) = open().await.body else {
        panic!("expected SSE")
    };
    let mut cx = Context::from_waker(Waker::noop());
    let read = |stream: &mut vis_gateway_core::events::ByteStream, cx: &mut Context<'_>| {
        let Poll::Ready(Some(frame)) = stream.as_mut().poll_next(cx) else {
            panic!("expected an SSE frame")
        };
        let mut decoder = vis_codec::sse::Decoder::default();
        let frames = decoder.push(&frame).unwrap();
        let vis_codec::sse::Item::Event(event) = &frames[0] else {
            panic!("expected an event")
        };
        serde_json::from_str::<Value>(&event.data).unwrap()
    };
    assert_eq!(read(&mut stream, &mut cx)["type"], "subscription.ready");
    for text in ["other", "new"] {
        let wire = read(&mut stream, &mut cx);
        assert_schema("gateway", "notification_event", &wire);
        assert_eq!(wire["text"], text);
    }
    drop(stream);
    let Body::Stream(mut again) = open().await.body else {
        panic!("expected SSE")
    };
    assert_eq!(read(&mut again, &mut cx)["type"], "subscription.ready");
    assert!(again.as_mut().poll_next(&mut cx).is_pending());
}

#[tokio::test]
async fn extension_stream_replays_only_the_bound_session_after_the_cursor() {
    use vis_gateway_core::{
        Gateway, Ports,
        ports::Readiness,
        services::Services,
        testing::{CountedIds, InlineSpawner},
    };
    let (native, facts, home) = setup().await;
    native.created(&facts);
    let sid = &facts.session.id;
    let foreign = native
        .store
        .session_create(NewSession {
            root: Some(home.0.to_string_lossy().into_owned()),
            ..NewSession::default()
        })
        .await
        .unwrap()
        .facts
        .session
        .id;
    for (session, turn) in [
        (sid.as_str(), "skip"),
        (foreign.as_str(), "private"),
        (sid.as_str(), "keep"),
    ] {
        native
            .publish(
                session,
                payload(Kind::TurnStarted, json!({"turn_id":turn})),
                true,
            )
            .await
            .unwrap();
    }
    let g = Gateway::with_services(
        Default::default(),
        Ports {
            clock: Arc::new(ManualClock::new(900)),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Readiness::Ready,
        Services {
            store: native.store.clone(),
            events: Arc::new(native),
            ..Default::default()
        },
    );
    let mut stream = g
        .extension_session(sid, Arc::new(|| true))
        .unwrap()
        .stream(1)
        .await
        .unwrap();
    let mut cx = Context::from_waker(Waker::noop());
    let mut read = || {
        let Poll::Ready(Some(frame)) = stream.as_mut().poll_next(&mut cx) else {
            panic!("expected event")
        };
        let mut decoder = vis_codec::sse::Decoder::default();
        let frames = decoder.push(&frame).unwrap();
        let vis_codec::sse::Item::Event(event) = &frames[0] else {
            panic!("expected event")
        };
        serde_json::from_str::<Value>(&event.data).unwrap()
    };
    assert_eq!(read()["type"], "subscription.ready");
    let event = read();
    assert_eq!(event["turn_id"], "keep");
    assert_eq!(event["seq"], 2);
    assert!(stream.as_mut().poll_next(&mut cx).is_pending());
}

#[tokio::test]
async fn metrics_count_finished_turns_and_their_persisted_usage() {
    use vis_store::{FinishTurn, Tokens, TurnCost, TurnStatus};
    let (native, facts, _home) = setup().await;
    let sid = &facts.session.id;
    assert_eq!(native.metrics().turns_total, 0);
    assert_eq!(native.metrics().sessions_tracked, 0);
    assert_eq!(native.metrics().replay_events_retained, 0);
    let started = payload(Kind::TurnStarted, json!({"turn_id":"t"}));
    let notice = json!({"text":"Saved.","level":"info","scope":"session"});
    let notice = payload(Kind::Notification, notice);
    for (event, stored) in [(started, true), (notice, false)] {
        native.publish(sid, event, stored).await.unwrap();
    }
    assert_eq!(native.metrics().sessions_tracked, 1);
    assert_eq!(native.metrics().replay_events_retained, 1);
    native.set_queue(sid, vec![turn(sid, "queued")], None);
    assert_eq!(native.metrics().turns_queued, 1);
    native.set_queue(sid, vec![], None);
    assert_eq!(native.metrics().turns_queued, 0);
    native.hub.forget(sid);
    assert_eq!(native.metrics().sessions_tracked, 0);
    assert_eq!(native.metrics().replay_events_retained, 0);
    native.record_turn(
        sid,
        &FinishTurn {
            status: Some(TurnStatus::Done),
            tokens: Some(Tokens {
                input: Some(12),
                output: Some(4),
                ..Default::default()
            }),
            cost: Some(TurnCost {
                total_cost: Some(0.25),
                ..Default::default()
            }),
            duration_ms: Some(30),
            ..Default::default()
        },
    );
    native.record_turn(
        sid,
        &FinishTurn {
            status: Some(TurnStatus::Interrupted),
            ..Default::default()
        },
    );
    let metrics = native.metrics();
    assert_eq!(metrics.turns_total, 2);
    assert_eq!(metrics.turns_failed, 1);
    assert_eq!(metrics.duration_ms_total, 30);
    assert_eq!(json!(metrics.cost_total), 0.25);
    assert_eq!(
        json!(metrics.per_session[sid]),
        json!({"turns":2,"tokens_input":12,"tokens_output":4,"cost_total":0.25})
    );
}

#[tokio::test]
async fn deletion_reclaims_session_usage_and_keeps_fleet_totals() {
    use vis_store::FinishTurn;
    let (native, _, _home) = setup().await;
    let finish = FinishTurn::default();
    // More sessions than an attach stream can hold (32).
    for i in 0..41 {
        let sid = format!("00000000-0000-4000-8000-{i:012x}");
        for _ in 0..4 {
            native.record_turn(&sid, &finish);
        }
        native.deleted(std::slice::from_ref(&sid)).await;
    }
    let metrics = native.metrics();
    assert_eq!(metrics.turns_total, 164);
    assert_eq!(metrics.sessions_tracked, 0);
    assert!(metrics.per_session.is_empty());
}

#[tokio::test]
async fn a_project_change_settles_the_hub_without_old_output() {
    let (native, facts, _home) = setup().await;
    let sid = &facts.session.id;
    native
        .publish(
            sid,
            payload(Kind::TurnStarted, json!({"turn_id":"t"})),
            true,
        )
        .await
        .unwrap();
    let cursor = native.hub.turn_start_seq(sid, "t").unwrap();
    let _fence = crate::host::project_work::Fence::close(vec![sid.clone()]).unwrap();
    let mut end = TurnEnded::new("t".into(), TurnSettledStatus::Cancelled);
    end.error = Some("old output".into());
    native.publish(sid, end.into(), true).await.unwrap();
    assert!(native.hub.head(sid).unwrap() > cursor);
    let mut stream = native
        .hub
        .subscribe_raw((sid.clone(), cursor as i64), 900, None);
    assert_eq!(next(&mut stream)["type"], "subscription.ready");
    let frame = next(&mut stream);
    assert_eq!(frame["status"], "cancelled");
    assert!(!frame.to_string().contains("old output"));
    drop(stream);
    assert!(native.release_session(sid));
}

#[tokio::test]
async fn session_release_drops_usage_but_keeps_a_running_turn() {
    let (native, facts, _home) = setup().await;
    let sid = &facts.session.id;
    native.record_turn(sid, &vis_store::FinishTurn::default());
    let publish = |kind, body| native.publish(sid, payload(kind, body), true);
    let start = json!({"turn_id":"t"});
    publish(Kind::TurnStarted, start).await.unwrap();
    native.clear_session_metrics(sid);
    assert!(!native.release_session(sid));
    assert!(!native.metrics().per_session.contains_key(sid));
    assert_eq!(native.metrics().turns_total, 1);
    let end = json!({"turn_id":"t","status":"completed"});
    publish(Kind::TurnCompleted, end).await.unwrap();
    assert!(native.release_session(sid));
}

/// A release between the load and the subscription would tell the reader that the
/// session is deleted.
#[tokio::test]
async fn a_loaded_session_stays_until_its_reader_subscribes() {
    let (native, facts, _home) = setup().await;
    let sid = &facts.session.id;
    for attach in [false, true] {
        let loaded = if attach {
            native.load_attach(sid).await
        } else {
            native.load_session(sid).await
        };
        assert!(!native.release_session(sid), "attach: {attach}");
        assert!(native.hub.head(sid).is_some());
        drop(loaded.unwrap().unwrap());
        assert!(native.release_session(sid), "attach: {attach}");
        assert!(native.hub.head(sid).is_none());
    }
}

/// Retention runs on another thread. It must not take the state of a session in use.
#[tokio::test]
async fn a_release_keeps_the_session_of_a_publisher() {
    let (native, facts, _home) = setup().await;
    let (native, sid) = (Arc::new(native), facts.session.id);
    let done = Arc::new(AtomicBool::new(false));
    let release = std::thread::spawn({
        let (native, sid, done) = (native.clone(), sid.clone(), done.clone());
        move || {
            while !done.load(Ordering::SeqCst) {
                native.release_session(&sid);
            }
        }
    });
    let mut lost = 0;
    for _ in 0..20_000 {
        let lock = native.lock(&sid);
        let _order = lock.lock().await;
        native.hub.ensure_session(&sid);
        let same = Arc::ptr_eq(&lock, &native.lock(&sid));
        lost += usize::from(!same || native.hub.head(&sid).is_none());
    }
    done.store(true, Ordering::SeqCst);
    release.join().unwrap();
    assert_eq!(lost, 0);
}

#[tokio::test]
async fn a_block_changes_only_when_its_event_can_go_out() {
    check_block(false).await;
}

#[cfg(feature = "identity-bootstrap")]
#[tokio::test]
async fn a_removed_member_has_no_late_session_events() {
    let (native, mut facts, _home) = setup().await;
    let sid = &facts.session.id;
    let owner = "row-for-a-late-event";
    facts.session.owner_id = Some(owner.into());
    native.created(&facts);
    native.renamed(sid, "early").await;
    let head = native.hub.head(sid);
    assert_eq!(head, Some(1));
    crate::host::runtime::member::end(owner);
    native.renamed(sid, "late").await;
    assert_eq!(native.hub.head(sid), head);
    let mut stream = native
        .hub
        .subscribe_raw((sid.clone(), native.cursor(sid)), 900, None);
    assert_eq!(next(&mut stream)["type"], "subscription.ready");
    native.end_session(sid).await;
    if let Poll::Ready(Some(frame)) =
        stream.poll_event(&mut Context::from_waker(Waker::noop()), 900)
    {
        assert!(!json!(frame).to_string().contains("session.deleted"));
    }
}

#[cfg(feature = "identity-bootstrap")]
#[tokio::test]
async fn a_removal_before_a_block_update_stops_the_update() {
    check_block(true).await;
}

async fn check_block(removed: bool) {
    let (native, mut facts, _home) = setup().await;
    if removed {
        facts.session.owner_id = Some("row-for-a-block".into());
        native.created(&facts);
    }
    let sid = &facts.session.id;
    let steps = vis_engine::step_view::Steps::new(Lock::new(
        vis_engine::step_view::StepViews::new("t".into(), &[]),
    ));
    steps.lock().open(1, 0, Vec::new());
    let block = vis_contract::steps::StepBlock::new(
        "t:1:0".into(),
        0,
        vis_contract::steps::StepStatus::Running,
    );
    steps.lock().block(block, false);
    native.set_steps(sid, steps.clone());
    let before = steps.lock().current().cloned();
    let lock = native.lock(sid);
    let order = lock.lock().await;
    let call = Row::quiet("a".into(), Signal::Generic, String::new());
    let activity = BlockActivity {
        position: 1,
        index: 0,
        activity: Projection::of(vec![call]).unwrap(),
    };
    let mut send = native.block_activity(sid, activity);
    let mut cx = Context::from_waker(Waker::noop());
    assert!(send.as_mut().poll(&mut cx).is_pending());
    // An event that goes out first must not follow a change that it does not know.
    assert_eq!(steps.lock().current(), before.as_ref());
    #[cfg(feature = "identity-bootstrap")]
    if removed {
        crate::host::runtime::member::end("row-for-a-block");
    }
    let head = native.hub.head(sid);
    drop(order);
    send.await.unwrap();
    if removed {
        assert_eq!(native.hub.head(sid), head);
        assert_eq!(steps.lock().current(), before.as_ref());
    } else {
        assert_ne!(steps.lock().current(), before.as_ref());
    }
}

#[tokio::test]
async fn turn_slots_wait_in_order_and_release_cancelled_waiters() {
    assert_eq!(TurnSlots::new(None).limit, 50);
    assert_eq!(TurnSlots::new(Some("0")).limit, 50);
    let slots = TurnSlots::new(Some(" 1 "));
    let held = slots.try_enter(false).unwrap();
    let cancelled = vis_engine::driver::Cancel::default();
    let next = vis_engine::driver::Cancel::default();
    let mut wait_cancelled = std::pin::pin!(slots.enter(&cancelled, false));
    let mut wait_next = std::pin::pin!(slots.enter(&next, false));
    let mut cx = Context::from_waker(Waker::noop());
    assert!(wait_cancelled.as_mut().poll(&mut cx).is_pending());
    assert!(wait_next.as_mut().poll(&mut cx).is_pending());
    assert_eq!(slots.waiting.load(Ordering::SeqCst), 2);
    assert!(slots.try_enter(false).is_none());
    cancelled.stop();
    assert!(wait_cancelled.await.is_none());
    assert_eq!(slots.waiting.load(Ordering::SeqCst), 1);
    drop(held);
    assert!(wait_next.await.is_some());
    assert_eq!(slots.waiting.load(Ordering::SeqCst), 0);
}

#[tokio::test]
async fn members_leave_turn_slots_for_the_owner() {
    let cancel = vis_engine::driver::Cancel::default();
    let slots = TurnSlots::new(Some("4"));
    let first = slots.try_enter(true).unwrap();
    let _second = slots.try_enter(true).unwrap();
    assert!(slots.try_enter(true).is_none());
    let _owner = (
        slots.try_enter(false).unwrap(),
        slots.try_enter(false).unwrap(),
    );
    assert!(slots.try_enter(false).is_none());
    // A member that waits takes the slot of a member.
    let mut wait = std::pin::pin!(slots.enter(&cancel, true));
    let mut cx = Context::from_waker(Waker::noop());
    assert!(wait.as_mut().poll(&mut cx).is_pending());
    drop(first);
    assert!(wait.await.is_some());
    // The owner can use each slot, and one slot still serves a member.
    let slots = TurnSlots::new(Some("2"));
    let all = (slots.try_enter(false), slots.try_enter(false));
    assert!(all.0.is_some() && all.1.is_some());
    assert!(TurnSlots::new(Some("1")).try_enter(true).is_some());
}

#[tokio::test]
async fn a_dead_turn_ends_with_its_closed_steps() {
    let home = Home::new();
    let (store, opened, _worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let facts = store.session_create(NewSession::default()).await.unwrap();
    let sid = facts.facts.session.id;
    let dead = i64::from(i32::MAX);
    let tid = store.running_turn(sid.clone(), dead).await.unwrap();
    store.dead_step(tid.clone(), false).await.unwrap();
    let native = NativeEvents::new(Arc::new(store.clone()), Arc::new(ManualClock::new(900)));
    let abandoned = store.recover_turns(false).await.unwrap();
    assert!(abandoned.owners.is_empty());
    native.end_dead_turns(abandoned.closed).await;
    let page = native.hub.raw_since(&sid, 900, 900);
    let [end] = page.events.as_slice() else {
        panic!("expected one event: {:?}", page.events)
    };
    let end = json!(end);
    assert_schema("gateway.json", "session_event", &end);
    assert_eq!(end["type"], "turn.interrupted");
    assert_eq!(end["turn_id"], json!(tid));
    assert_eq!(end["status"], "interrupted");
    assert_eq!(end["steps"][0]["status"], "interrupted", "{end}");
    let row = store.session_turn(sid.clone(), tid).await.unwrap().unwrap();
    assert_eq!(row.status.wire(), "interrupted");
    assert_eq!(json!(row).get("error"), end.get("error"));
    // The store tells of each turn once.
    let again = store.recover_turns(false).await.unwrap();
    assert!(again.closed.is_empty());
}

/// Reads the fleet at the moment of an event, as a client on another thread can.
struct ReadOnWake {
    native: Arc<NativeEvents>,
    sid: String,
    seen: Lock<Option<usize>>,
}

impl std::task::Wake for ReadOnWake {
    fn wake(self: Arc<Self>) {
        self.seen.set(Some(self.native.awaiting_count(&self.sid)));
    }
}

#[tokio::test]
async fn a_fleet_event_never_comes_before_the_state_it_reports() {
    let (native, facts, _home) = setup().await;
    let (native, sid) = (Arc::new(native), facts.session.id);
    let mut stream = open_fleet(&native);
    assert_eq!(fleet_next(&mut stream)["type"], "stream.ready");
    let question = question(&sid, "a");
    let reader = Arc::new(ReadOnWake {
        native: native.clone(),
        sid: sid.clone(),
        seen: Lock::default(),
    });
    let waker = Waker::from(reader.clone());
    let mut cx = Context::from_waker(&waker);
    assert!(stream.as_mut().poll_next(&mut cx).is_pending());
    native.publish(&sid, question, true).await.unwrap();
    assert_eq!(reader.seen.get(), Some(1));
}

#[tokio::test]
async fn fleet_reports_store_lifecycle_and_busy_sessions() {
    let (native, facts, _home) = setup().await;
    let sid = &facts.session.id;
    let mut stream = open_fleet(&native);
    assert_eq!(fleet_next(&mut stream)["type"], "stream.ready");
    native.created(&facts);
    let created = fleet_next(&mut stream);
    assert_eq!(created["type"], "session.created");
    assert_eq!(created["project_id"], json!(facts.session.project_id));
    let publish = |payload| native.publish(sid, payload, true);
    let start = payload(Kind::TurnStarted, json!({"turn_id":"t"}));
    publish(start).await.unwrap();
    let busy = fleet_next(&mut stream);
    assert_eq!(busy["type"], "session.status");
    assert_eq!(busy["current_turn_id"], "t");
    assert_eq!(busy["awaiting_input_count"], 0);
    publish(question(sid, "a")).await.unwrap();
    assert_eq!(fleet_next(&mut stream)["awaiting_input_count"], 1);
    assert_eq!(native.awaiting_count(sid), 1);
    let end = json!({"turn_id":"t", "status":"completed"});
    publish(payload(Kind::TurnCompleted, end)).await.unwrap();
    let idle = fleet_next(&mut stream);
    assert_eq!(idle["is_live"], false);
    assert_eq!(idle["awaiting_input_count"], 0);
    native.renamed(sid, "Next").await;
    let title = fleet_next(&mut stream);
    assert_eq!(title["type"], "session.title_updated");
    assert_eq!(title["title"], "Next");
    native.deleted(std::slice::from_ref(sid)).await;
    assert_eq!(fleet_next(&mut stream)["type"], "session.deleted");
}

#[tokio::test]
async fn concurrent_publishers_share_one_session_sequence() {
    let (native, facts, _home) = setup().await;
    let sid = &facts.session.id;
    let title = |title: &str| payload(Kind::SessionTitleUpdated, json!({"title":title}));
    let (a, b, c) = tokio::join!(
        native.publish(sid, title("A"), true),
        native.publish(sid, title("B"), true),
        native.publish(sid, title("C"), true),
    );
    a.and(b).and(c).unwrap();
    // The numbers start at the start of the process.
    let page = json!(native.hub.raw_since(sid, 900, 900));
    let events = page["events"].as_array().unwrap();
    let seqs: Vec<_> = events.iter().map(|event| &event["seq"]).collect();
    assert_eq!(seqs, [901, 902, 903]);
    assert_eq!(native.cursor(sid), 903);
}

#[tokio::test]
async fn an_open_question_publishes_the_waiting_status() {
    let (native, facts, _home) = setup().await;
    let sid = &facts.session.id;
    let mut fleet = open_fleet(&native);
    assert_eq!(fleet_next(&mut fleet)["type"], "stream.ready");
    let input = |kind, id: &str| {
        let payload = if kind == Kind::ViewOpen {
            question(sid, id)
        } else {
            let result = json!({"reason":"submitted"});
            let body = json!({"kind":"input","view_id":id,"result":result});
            payload(kind, body)
        };
        native.publish_view(Some(sid), 900, payload, true)
    };
    for (kind, id, count) in [
        (Kind::ViewOpen, "a", 1),
        (Kind::ViewOpen, "b", 2),
        (Kind::ViewClose, "a", 1),
        (Kind::ViewClose, "b", 0),
    ] {
        input(kind, id).await.unwrap();
        assert_eq!(native.awaiting_count(sid), count);
        let frame = fleet_next(&mut fleet);
        assert_schema("gateway", "session_event", &frame);
        assert_eq!(frame["session_id"], *sid);
        assert_eq!(frame["awaiting_input_count"], count);
    }
}

#[tokio::test]
async fn extension_reload_reaches_fleet_and_replays_for_each_session() {
    let (native, facts, home) = setup().await;
    native.created(&facts);
    let sid = &facts.session.id;
    let other = native
        .store
        .session_create(NewSession {
            root: Some(home.0.to_string_lossy().into_owned()),
            ..NewSession::default()
        })
        .await
        .unwrap()
        .facts;
    let idle = other.session.id.as_str();
    native.hub.ensure_session(idle);
    let mut fleet = open_fleet(&native);
    let mut session = native.hub.subscribe_raw((sid.clone(), 0), 900, None);
    assert_eq!(fleet_next(&mut fleet)["type"], "stream.ready");
    assert_eq!(next(&mut session)["type"], "subscription.ready");
    let id = NativeRandom.uuid().unwrap();
    native
        .publish_view(
            None,
            900,
            payload(Kind::ExtensionsReloaded, json!({"reload_id":id})),
            false,
        )
        .await
        .unwrap();
    let fleet = fleet_next(&mut fleet);
    assert_schema(
        "gateway",
        "extensions_reloaded_payload",
        &json!({"reload_id":fleet["reload_id"]}),
    );
    assert_eq!(fleet["type"], "extensions.reloaded");
    assert_eq!(fleet["reload_id"], id);
    assert!(fleet.get("session_id").is_none());
    let frame = next(&mut session);
    assert_schema("gateway", "session_event", &frame);
    assert_eq!(frame["session_id"], *sid);
    assert_eq!(frame["reload_id"], id);
    for (id, cursor) in [(sid.as_str(), 0), (idle, 900)] {
        let page = json!(native.hub.raw_since(id, cursor, 900));
        let events = page["events"].as_array().unwrap();
        assert_eq!(events.len(), 1);
        assert_eq!(events[0]["type"], "extensions.reloaded");
        assert_eq!(events[0]["session_id"], id);
        assert_eq!(events[0]["reload_id"], frame["reload_id"]);
    }
}

#[tokio::test]
async fn inline_view_events_replay_but_app_events_do_not() {
    let (native, facts, _home) = setup().await;
    let sid = &facts.session.id;
    assert!(native.load_session(sid).await.unwrap().is_some());
    let mut subscription = native
        .hub
        .subscribe_raw((sid.clone(), native.cursor(sid)), 900, None);
    assert_eq!(next(&mut subscription)["type"], "subscription.ready");
    let live = vis_testkit::load_fixture("view")["live"].clone();
    for durable in [true, false] {
        native
            .publish_view(
                Some(sid),
                900,
                payload(
                    Kind::ViewOpen,
                    json!({"kind":"live", "view_id":live["id"], "view":live}),
                ),
                durable,
            )
            .await
            .unwrap();
        let frame = next(&mut subscription);
        assert_eq!(frame["type"], "view.open");
        assert_schema("gateway", "session_event", &frame);
    }
    let page = native.hub.raw_since(sid, 900, 900);
    assert_eq!(page.events.len(), 1);
    assert_eq!(json!(page.events[0])["view"], live);
}

fn turn(sid: &str, id: &str) -> Turn {
    Turn::new(
        id.into(),
        sid.into(),
        TurnStatus::Queued,
        RequestKind::User,
        1,
    )
}

#[tokio::test]
async fn live_start_carries_only_the_running_turns_author() {
    use vis_contract::turns::MessageAuthor;

    let (native, facts, _home) = setup().await;
    let sid = &facts.session.id;
    let mut running = turn(sid, "task");
    let author = vis_store::MessageAuthors::member(sid, "private-member-principal");
    running.author = Some(author.clone());
    native.set_running_turn(sid, running);
    native
        .publish(
            sid,
            payload(
                Kind::TurnStarted,
                json!({"turn_id":"task", "request_kind":"user", "author":MessageAuthor::Unknown}),
            ),
            true,
        )
        .await
        .unwrap();
    let cursor = native.hub.turn_start_seq(sid, "task").unwrap() - 1;
    let mut stream = native
        .hub
        .subscribe_raw((sid.clone(), cursor as i64), 900, None);
    assert_eq!(next(&mut stream)["type"], "subscription.ready");
    let frame = next(&mut stream);
    assert_schema("gateway", "session_event", &frame);
    let start: vis_contract::event::TurnStarted = serde_json::from_value(frame).unwrap();
    assert_eq!(start.author, Some(author));
}

#[tokio::test]
async fn live_council_start_carries_the_sending_session_title() {
    let (native, facts, _home) = setup().await;
    let sid = &facts.session.id;
    let parent = "parent".into();
    let mut council = TurnCouncil::new(1, 1, parent, "agent".into(), "Entry".into());
    council.author_title = Some("Parser work".into());
    let mut running = turn(sid, "task");
    running.council = Nullable::Value(council.clone());
    native.set_running_turn(sid, running);
    native
        .publish(
            sid,
            payload(
                Kind::TurnStarted,
                json!({"turn_id":"task", "request_kind":"council", "council":null}),
            ),
            true,
        )
        .await
        .unwrap();
    let cursor = native.hub.turn_start_seq(sid, "task").unwrap() - 1;
    let mut stream = native
        .hub
        .subscribe_raw((sid.clone(), cursor as i64), 900, None);
    assert_eq!(next(&mut stream)["type"], "subscription.ready");
    assert_eq!(next(&mut stream)["council"], json!(council));
}

#[tokio::test]
async fn session_queue_snapshot_is_scoped_and_replaced() {
    let (native, facts, _home) = setup().await;
    let sid = &facts.session.id;
    assert!(native.queued(sid).is_empty());
    native.set_queue(
        sid,
        vec![turn(sid, "one"), turn(sid, "two")],
        Some(vis_contract::turns::QueueHold {
            reason: vis_contract::turns::QueuePauseReason::TurnFailed,
            generation: 1,
            at: 7,
        }),
    );
    assert_eq!(native.queued(sid)[1].turn_id.as_str(), "two");
    assert_eq!(
        native.queue_paused(sid),
        Some(QueuePaused {
            r#gen: Some(1),
            at: Some(7),
            ..QueuePaused::new(QueuePauseReason::TurnFailed, 2)
        })
    );
    assert!(native.queued("other").is_empty());
    native.set_queue(sid, vec![], None);
    assert!(native.queued(sid).is_empty());
    assert_eq!(native.queue_paused(sid), None);
}

// A client ignores each task event up to `tasks_seq`, because the rows contain it.
#[tokio::test]
async fn a_task_that_starts_during_the_load_is_newer_than_the_snapshot() {
    use vis_contract::task::{Task, TaskKind, TaskOrigin, TaskState};
    use vis_gateway_core::{
        Config, Gateway, Ports,
        ports::Readiness,
        services::{Services, ShellHost, WorkAnswer},
        testing::{CountedIds, InlineSpawner},
    };
    /// Reads the rows, then a task starts before the caller goes on.
    struct Starts(Arc<NativeEvents>, Vec<Task>);
    impl ShellHost for Starts {
        fn work<'a>(&'a self, sid: String, _: WorkCall) -> ApiFuture<'a, WorkAnswer> {
            Box::pin(async move {
                let start = json!({"task":task("new")});
                let start = payload(Kind::TaskStarted, start);
                self.0.publish(&sid, start, false).await.unwrap();
                Ok(WorkAnswer::tasks(self.1.clone()))
            })
        }
    }
    fn task(id: &str) -> Task {
        Task {
            id: id.into(),
            session_id: "s".into(),
            kind: TaskKind::Shell,
            name: "Build".into(),
            label: None,
            state: TaskState::Running,
            origin: TaskOrigin::default(),
            started_at: 1,
            ended_at: None,
            cancel_reason: None,
            error: None,
            view_ids: Vec::new(),
            detached: false,
        }
    }
    for rows in [vec![], vec![task("old")]] {
        let (native, facts, _home) = setup().await;
        let sid = facts.session.id;
        let native = Arc::new(native);
        let g = Arc::new(Gateway::with_services(
            Config::default(),
            Ports {
                clock: Arc::new(ManualClock::new(900)),
                random: Arc::new(CountedIds::default()),
                spawner: Arc::new(InlineSpawner),
            },
            Readiness::Ready,
            Services {
                store: native.store.clone(),
                events: native.clone(),
                shell: Arc::new(Starts(native.clone(), rows.clone())),
                ..Default::default()
            },
        ));
        native.attach_push(&g);
        assert!(native.load_session(&sid).await.unwrap().is_some());
        let page = json!(native.hub.tasks_since(&sid, -1, 900).unwrap());
        let ready = &page["events"][0];
        assert_eq!(ready["tasks"], json!(rows));
        assert!(ready["tasks_seq"].as_u64() < native.hub.head(&sid));
    }
}

#[tokio::test]
async fn the_fleet_of_the_owner_hears_no_new_session_of_a_member() {
    let (native, facts, _home) = setup().await;
    let mut fleet = open_fleet(&native);
    let mut members = facts.clone();
    members.session.owner_id = Some("bob-row".into());
    let mut heard = Vec::new();
    for facts in [&members, &facts] {
        native.created(facts);
        let mut is_heard = false;
        while let Poll::Ready(Some(frame)) = fleet
            .as_mut()
            .poll_next(&mut Context::from_waker(Waker::noop()))
        {
            is_heard |= String::from_utf8(frame)
                .unwrap()
                .contains("session.created");
        }
        heard.push(is_heard);
    }
    assert_eq!(heard, [false, true]);
}

/// Counts the alerts that would go to the devices of the owner.
#[cfg(feature = "identity-bootstrap")]
#[derive(Default)]
struct Phones(std::sync::atomic::AtomicUsize);
#[cfg(feature = "identity-bootstrap")]
impl vis_gateway_core::devices::Devices for Phones {
    fn devices(&self) -> ApiFuture<'_, Vec<vis_gateway_core::devices::Device>> {
        unreachable!()
    }
    fn register(
        &self,
        _: vis_gateway_core::devices::Device,
    ) -> ApiFuture<'_, vis_gateway_core::devices::Device> {
        unreachable!()
    }
    fn remove(&self, _: String) -> ApiFuture<'_, bool> {
        unreachable!()
    }
    fn machine_order(&self, _: String, _: Vec<String>) -> ApiFuture<'_, Vec<String>> {
        unreachable!()
    }
    fn status(&self) -> ApiFuture<'_, vis_contract::push::PushStatus> {
        unreachable!()
    }
    fn sender(&self) -> Option<&dyn vis_gateway_core::devices::PushSender> {
        self.0.fetch_add(1, Ordering::SeqCst);
        None
    }
}

#[cfg(feature = "identity-bootstrap")]
#[tokio::test]
async fn the_owner_hears_nothing_about_the_work_of_a_member() {
    use vis_store::{NavigationStore as _, SessionStore as _};
    let home = Home::new();
    let path = home.0.join("vis.mdb");
    let [alices, bobs] = {
        let db = vis_store_sqlite::SqliteStore::open(&path).unwrap();
        let bob = vis_store_sqlite::ownership::session::provision(&db, "bob").unwrap();
        ["local", &bob].map(|owner| {
            let root = home.0.join(owner).to_string_lossy().into_owned();
            fs::create_dir(&root).unwrap();
            let project = db
                .project_create(&vis_store::NewProject {
                    owner_id: Some(owner.into()),
                    name: "Project".into(),
                    root: Some(root.clone()),
                    ..Default::default()
                })
                .unwrap();
            let id = db
                .session_create(&vis_store::NewSession {
                    root,
                    owner_id: Some(owner.into()),
                    claimed: Some(true),
                    ..Default::default()
                })
                .unwrap();
            db.session_set_project(&id, Some(&project.id)).unwrap();
            id
        })
    };
    let (store, opened, _worker) =
        NativeStore::start(path.to_string_lossy().into_owned(), home.0.clone()).unwrap();
    assert_eq!(opened.await.unwrap(), Ok(()));
    let store = Arc::new(store);
    let native = NativeEvents::new(store.clone(), Arc::new(ManualClock::new(900)));
    let phones = Arc::new(Phones::default());
    let gateway = Arc::new(vis_gateway_core::Gateway::with_services(
        vis_gateway_core::Config::default(),
        vis_gateway_core::Ports {
            clock: Arc::new(ManualClock::new(900)),
            random: Arc::new(vis_gateway_core::testing::CountedIds::default()),
            spawner: Arc::new(vis_gateway_core::testing::InlineSpawner),
        },
        vis_gateway_core::ports::Readiness::Ready,
        vis_gateway_core::services::Services {
            devices: Some(phones.clone()),
            ..Default::default()
        },
    ));
    native.attach_push(&gateway);
    let mut fleet = open_fleet(&native);
    let mut heard = Vec::new();
    for sid in [&bobs, &alices] {
        native.renamed(sid, "Private title").await;
        native
            .publish(sid, question(sid, "q1"), true)
            .await
            .unwrap();
        // The session itself still knows that it waits.
        assert!(native.awaiting(sid));
        // A gateway that has just started knows nothing about the session yet.
        native.members.lock().clear();
        let tree = std::slice::from_ref(sid);
        native.deleting(tree).await;
        assert_eq!(store.session_delete(sid.clone()).await.unwrap(), tree);
        native.deleted(tree).await;
        assert!(native.members.lock().is_empty());
        // A question that was on its way when the session went.
        let _ = native.publish(sid, question(sid, "late"), true).await;
        let mut frames = String::new();
        while let Poll::Ready(Some(frame)) = fleet
            .as_mut()
            .poll_next(&mut Context::from_waker(Waker::noop()))
        {
            frames.push_str(&String::from_utf8(frame).unwrap());
        }
        heard.push((
            frames.contains("Private title"),
            frames.contains("session.status"),
            frames.contains("session.deleted"),
            phones.0.swap(0, Ordering::SeqCst) > 0,
        ));
    }
    assert_eq!(
        heard,
        [(false, false, false, false), (true, true, true, true)]
    );
}

#[cfg(feature = "identity-bootstrap")]
#[tokio::test]
async fn a_failed_read_before_a_deletion_is_not_kept() {
    struct Down;
    impl vis_gateway_core::store::Store for Down {}
    impl EventStore for Down {
        fn sessions_known(&self, _: Vec<String>) -> StoreFuture<'_, BTreeSet<String>> {
            panic!("no session is asked for");
        }
        fn saved_turn(&self, _: String, _: String) -> StoreFuture<'_, Option<vis_store::Turn>> {
            panic!("no turn is asked for");
        }
    }
    let native = NativeEvents::new(Arc::new(Down), Arc::new(ManualClock::new(900)));
    native.deleting(&["one".into()]).await;
    assert!(native.members.lock().is_empty());
}

#[tokio::test]
async fn a_release_during_a_deletion_keeps_the_news_for_the_owner() {
    let (native, facts, _home) = setup().await;
    let mut fleet = open_fleet(&native);
    let tree = [facts.session.id.clone()];
    native.deleting(&tree).await;
    native.release_session(&tree[0]);
    native.store.session_delete(tree[0].clone()).await.unwrap();
    native.deleted(&tree).await;
    let mut heard = String::new();
    while let Poll::Ready(Some(frame)) = fleet
        .as_mut()
        .poll_next(&mut Context::from_waker(Waker::noop()))
    {
        heard.push_str(&String::from_utf8(frame).unwrap());
    }
    assert!(heard.contains("session.deleted"), "{heard}");
}

#[cfg(feature = "identity-bootstrap")]
#[tokio::test]
async fn a_removal_waits_for_an_event_that_already_passed_the_check() {
    use std::sync::atomic::{AtomicBool, Ordering};
    let (native, facts, _home) = setup().await;
    let sid = facts.session.id.clone();
    let is_removed = Arc::new(AtomicBool::new(false));
    let was_early = Arc::new(AtomicBool::new(false));
    let (removed, early) = (is_removed.clone(), was_early.clone());
    // The removal starts between the check and the hand-over of the event.
    let keep = move |_: &mut Payload| {
        let done = removed.clone();
        std::thread::spawn(move || {
            crate::host::runtime::member::end("row-of-a-late-event");
            done.store(true, Ordering::SeqCst);
        });
        std::thread::sleep(std::time::Duration::from_millis(300));
        early.store(removed.load(Ordering::SeqCst), Ordering::SeqCst);
        true
    };
    native
        .publish_if(&sid, question(&sid, "q1"), true, keep)
        .await
        .unwrap();
    assert!(
        !was_early.load(Ordering::SeqCst),
        "the removal overtook the event"
    );
    let end = std::time::Instant::now() + std::time::Duration::from_secs(10);
    while !is_removed.load(Ordering::SeqCst) {
        assert!(std::time::Instant::now() < end, "the removal never ended");
        tokio::time::sleep(std::time::Duration::from_millis(5)).await;
    }
}

#[test]
fn a_piece_of_text_asks_for_little_memory_in_a_host_with_many_sessions() {
    let runtime = tokio::runtime::Builder::new_current_thread()
        .build()
        .unwrap();
    let (native, facts, _home) = runtime.block_on(setup());
    let sid = facts.session.id;
    let piece = |number: u64| {
        Payload::StepText(StepText {
            turn_id: "t".into(),
            step_id: "t:1".into(),
            base_revision: number,
            revision: number + 1,
            field: StepTextField::Thinking,
            offset: (number - 1) * 4,
            text: "word".into(),
            run: None,
        })
    };
    for n in 0..500 {
        drop(native.lock(&format!("other-{n}")));
    }
    runtime
        .block_on(native.publish(&sid, piece(1), true))
        .unwrap();
    let (_, lock) = vis_testkit::heap::used(|| native.lock(&sid));
    assert_eq!(lock.requests, 0, "a known session has its lock");
    assert!(!native.session_busy(&sid), "a lock that nobody holds");
    assert!(
        native.locks.lock().by_session.len() < 200,
        "old locks go away"
    );

    let next = piece(2);
    let future = size_of_val(&native.publish(&sid, next.clone(), true));
    assert!(future <= 1700, "the usual future is small: {future}");
    let (sent, used) =
        vis_testkit::heap::used(|| runtime.block_on(native.publish(&sid, next, true)));
    sent.unwrap();
    assert!(used.requests <= 12, "{used:?}");
}
