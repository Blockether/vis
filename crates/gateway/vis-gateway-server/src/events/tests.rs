use super::*;
use crate::{server::NativeRandom, store::NativeStore};
use std::{
    fs,
    sync::atomic::{AtomicBool, Ordering},
    task::{Context, Poll, Waker},
};
use vis_contract::{
    activity::{Projection, Row, Signal},
    gateway::{QueuePauseReason, RequestKind, TurnCouncil},
    nullable::Nullable,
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
    let native = NativeEvents::new(
        &home.0,
        "local".into(),
        Arc::new(store),
        Arc::new(ManualClock::new(900)),
    );
    (native, facts.facts, home)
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
        fn publisher_parked(&self, _: String, _: String) -> StoreFuture<'_, bool> {
            panic!("a new session has no publisher state");
        }
        fn close_dead_turns(&self) -> StoreFuture<'_, Vec<i64>> {
            panic!("a new session has no turns");
        }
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
    frame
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
        r.headers.insert("x-vis-client-id", lease);
        assert_eq!(g.handle(r).await.status, 200);
    }
    let path = format!("/v1/events?sids={sid}&replay=full");
    let open = || {
        let mut r = Request::new("GET", &path);
        r.headers
            .insert("x-vis-protocol", crate::client::PROTOCOL.to_string());
        r.headers.insert("x-vis-client-id", lease);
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
                false,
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
    assert_eq!(native.metrics()["turns_total"], 0);
    assert_eq!(native.metrics()["sessions_tracked"], 0);
    assert_eq!(native.metrics()["replay_events_retained"], 0);
    let started = payload(Kind::TurnStarted, json!({"turn_id":"t"}));
    let notice = json!({"text":"Saved.","level":"info","scope":"session"});
    let notice = payload(Kind::Notification, notice);
    for (event, stored) in [(started, true), (notice, false)] {
        native.publish(sid, event, stored, false).await.unwrap();
    }
    assert_eq!(native.metrics()["sessions_tracked"], 1);
    assert_eq!(native.metrics()["replay_events_retained"], 1);
    native.set_queue(sid, vec![turn(sid, "queued")], None);
    assert_eq!(native.metrics()["turns_queued"], 1);
    native.set_queue(sid, vec![], None);
    assert_eq!(native.metrics()["turns_queued"], 0);
    native.hub.forget(sid);
    assert_eq!(native.metrics()["sessions_tracked"], 0);
    assert_eq!(native.metrics()["replay_events_retained"], 0);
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
    assert_eq!(metrics["turns_total"], 2);
    assert_eq!(metrics["turns_failed"], 1);
    assert_eq!(metrics["duration_ms_total"], 30);
    assert_eq!(metrics["cost_total"], 0.25);
    assert_eq!(
        metrics["per_session"][sid],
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
        native.resuming(&sid, "turn");
        native.deleted(std::slice::from_ref(&sid)).await;
    }
    let metrics = native.metrics();
    let rows = metrics["per_session"].as_object().unwrap();
    assert_eq!(metrics["turns_total"], 164);
    assert_eq!(metrics["sessions_tracked"], 0);
    assert!(rows.is_empty());
    assert!(native.resumed.lock().is_empty());
}

#[tokio::test]
async fn session_release_drops_usage_but_keeps_live_recovery_state() {
    let (native, facts, _home) = setup().await;
    let sid = &facts.session.id;
    native.record_turn(sid, &vis_store::FinishTurn::default());
    native.resuming(sid, "turn");
    native.clear_session_metrics(sid);
    assert!(!native.release_session(sid));
    assert!(native.metrics()["per_session"][sid].is_null());
    assert_eq!(native.metrics()["turns_total"], 1);
    assert!(native.resumed.lock().contains_key(sid));
    native.clear_resumed(sid);
    assert!(native.release_session(sid));
    assert!(!native.resumed.lock().contains_key(sid));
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
        native.hub.ensure_session(&sid, 0);
        let same = Arc::ptr_eq(&lock, &native.lock(&sid));
        lost += usize::from(!same || native.hub.head(&sid).is_none());
    }
    done.store(true, Ordering::SeqCst);
    release.join().unwrap();
    assert_eq!(lost, 0);
}

#[tokio::test]
async fn a_block_changes_only_when_its_event_can_go_out() {
    let (native, facts, _home) = setup().await;
    let sid = &facts.session.id;
    let steps = vis_engine::step_view::Steps::new(Lock::new(
        vis_engine::step_view::StepViews::new("t".into(), &[]),
    ));
    steps.lock().open(1, 0, Vec::new());
    let block = vis_contract::gateway::StepBlock::new(
        "t:1:0".into(),
        0,
        vis_contract::gateway::StepStatus::Running,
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
    drop(order);
    send.await.unwrap();
    assert_ne!(steps.lock().current(), before.as_ref());
}

#[tokio::test]
async fn turn_slots_wait_in_order_and_release_cancelled_waiters() {
    assert_eq!(TurnSlots::new(None).limit, 50);
    assert_eq!(TurnSlots::new(Some("0")).limit, 50);
    let slots = TurnSlots::new(Some(" 1 "));
    let held = slots.try_enter().unwrap();
    let cancelled = vis_engine::driver::Cancel::default();
    let next = vis_engine::driver::Cancel::default();
    let mut wait_cancelled = std::pin::pin!(slots.enter(&cancelled));
    let mut wait_next = std::pin::pin!(slots.enter(&next));
    let mut cx = Context::from_waker(Waker::noop());
    assert!(wait_cancelled.as_mut().poll(&mut cx).is_pending());
    assert!(wait_next.as_mut().poll(&mut cx).is_pending());
    assert_eq!(slots.waiting.load(Ordering::SeqCst), 2);
    assert!(slots.try_enter().is_none());
    cancelled.stop();
    assert!(wait_cancelled.await.is_none());
    assert_eq!(slots.waiting.load(Ordering::SeqCst), 1);
    drop(held);
    assert!(wait_next.await.is_some());
    assert_eq!(slots.waiting.load(Ordering::SeqCst), 0);
}

#[tokio::test]
async fn startup_reaps_a_dead_producer_without_replaying_the_torn_turn() {
    let (native, facts, home) = setup().await;
    let sid = &facts.session.id;
    let dead = i64::from(i32::MAX);
    assert!(!pid_alive(dead));
    let foreign = FileJournal::new(&home.0, "gone".into(), dead);
    let seq = foreign.reserve(sid, 0).await.unwrap();
    assert!(
        foreign
            .append(
                Event::new(
                    sid,
                    seq,
                    1,
                    &payload(Kind::TurnStarted, json!({"turn_id":"dead"}))
                ),
                true
            )
            .await
            .unwrap()
    );
    use std::io::Write;
    let file = home.0.join("gateway/events").join(format!("{sid}.ndjson"));
    std::fs::OpenOptions::new()
        .append(true)
        .open(file)
        .unwrap()
        .write_all(b"{\"type\":\"turn.completed\",")
        .unwrap();
    native.recover().await;
    native.recover().await;
    assert!(native.load_session(sid).await.unwrap().is_some());
    assert_eq!(native.current_turn(sid), None);
    let snapshot = native.journal.read(sid).await.unwrap();
    let disk = snapshot.after(&mut JournalCursor::default(), sid, "reader");
    assert_eq!(disk.len(), 2);
    let terminal = disk[1].event.as_wire();
    assert_eq!(terminal["type"], "turn.interrupted");
    assert_eq!(terminal["turn_id"], "dead");
    assert_eq!(terminal["status"], "interrupted");
    assert_schema("gateway.json", "session_event", terminal);
    let head = native.hub.head(sid).unwrap();
    assert!(head > seq);
    let replay = native.hub.raw_since(sid, (head - 1) as i64, 900).unwrap();
    assert_eq!(replay.events, vec![terminal.clone()]);
}

// After a crash the row of the start is the only sign of the turn. Without it no client gets the end.
#[tokio::test]
async fn a_turn_waits_for_the_journal_only_at_its_start_and_end() {
    let (native, facts, home) = setup().await;
    let sid = &facts.session.id;
    let file = home.0.join("gateway/events").join(format!("{sid}.ndjson"));
    // The writer runs only while this test waits, so the file shows what a call waited for.
    let rows = || {
        let text = std::fs::read_to_string(&file).unwrap_or_default();
        let kind = |row: &str| serde_json::from_str::<Value>(row).unwrap()["type"].take();
        text.lines().map(kind).collect::<Vec<_>>()
    };
    let publish = |kind, body: Value| native.publish_turn(sid, payload(kind, body), true);
    let text = json!({"turn_id":"t","step_id":"t:1","base_revision":1,"revision":2,
        "field":"assistant_prose","offset":0,"text":"Hi"});
    let step = json!({"turn_id":"t","step":{"id":"t:1","position":1,"revision":2,
        "status":"running","blocks":[]}});
    let start = json!({"turn_id":"t"});
    publish(Kind::TurnStarted, start).await.unwrap();
    assert_eq!(rows(), ["turn.started"]);
    publish(Kind::StepText, text).await.unwrap();
    publish(Kind::StepUpdated, step).await.unwrap();
    assert_eq!(rows(), ["turn.started"]);
    let end = json!({"turn_id":"t","status":"completed"});
    publish(Kind::TurnCompleted, end).await.unwrap();
    let turn = [
        "turn.started",
        "step.text",
        "step.updated",
        "turn.completed",
    ];
    assert_eq!(rows(), turn);
    let context = json!({"utilization":{}});
    publish(Kind::ContextUpdated, context).await.unwrap();
    assert_eq!(rows(), turn);
    native.flush().await;
    assert_eq!(rows().last().unwrap(), "context.updated");
}

#[tokio::test]
async fn a_dead_turn_ends_with_its_closed_steps_and_its_stored_end() {
    let home = Home::new();
    let (store, opened, _worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let dead = i64::from(i32::MAX);
    let mut ends = Vec::new();
    for is_saved in [false, true] {
        let facts = store.session_create(NewSession::default()).await.unwrap();
        let sid = facts.facts.session.id;
        let tid = store.running_turn(sid.clone(), dead).await.unwrap();
        store.dead_step(tid.clone(), is_saved).await.unwrap();
        let foreign = FileJournal::new(&home.0, "gone".into(), dead);
        let started = Event::new(
            &sid,
            foreign.reserve(&sid, 0).await.unwrap(),
            1,
            &payload(Kind::TurnStarted, json!({"turn_id":tid})),
        );
        assert!(foreign.append(started, true).await.unwrap());
        ends.push((sid, tid));
    }
    let native = NativeEvents::new(
        &home.0,
        "local".into(),
        Arc::new(store.clone()),
        Arc::new(ManualClock::new(900)),
    );
    native.recover().await;
    let expected = [
        ("turn.interrupted", "interrupted", "interrupted"),
        ("turn.completed", "completed", "done"),
    ];
    for ((sid, tid), (kind, status, step)) in ends.iter().zip(expected) {
        let snapshot = native.journal.read(sid).await.unwrap();
        let rows = snapshot.after(&mut JournalCursor::default(), sid, "reader");
        let end = rows.last().unwrap().event.as_wire();
        assert_schema("gateway.json", "session_event", end);
        assert_eq!(
            (&end["type"], &end["status"]),
            (&json!(kind), &json!(status))
        );
        assert_eq!(end["steps"][0]["status"], step, "{end}");
        let row = store.session_turn(sid.clone(), tid.clone()).await.unwrap();
        let row = row.unwrap();
        assert_eq!(row.status.wire(), status);
        assert_eq!(json!(row).get("error"), end.get("error"));
    }
}

#[tokio::test]
async fn a_live_sibling_hydrates_once_and_tails_without_mirroring_back() {
    let (native, facts, home) = setup().await;
    let sid = &facts.session.id;
    let foreign = FileJournal::new(&home.0, "peer".into(), i64::from(std::process::id()));
    let start = foreign.reserve(sid, 0).await.unwrap();
    assert!(
        foreign
            .append(
                Event::new(
                    sid,
                    start,
                    1,
                    &payload(Kind::TurnStarted, json!({"turn_id":"running"}))
                ),
                true
            )
            .await
            .unwrap()
    );
    native.recover().await;
    assert!(native.load_session(sid).await.unwrap().is_some());
    assert!(native.load_session(sid).await.unwrap().is_some());
    assert_eq!(native.current_turn(sid).as_deref(), Some("running"));
    let start_cursor = native.hub.turn_start_seq(sid, "running").unwrap() - 1;
    let mut stream = native
        .hub
        .subscribe_raw((sid.clone(), start_cursor as i64), 900, None);
    assert_eq!(next(&mut stream)["type"], "subscription.ready");
    let mirrored_start = next(&mut stream);
    assert_eq!(mirrored_start["type"], "turn.started");
    assert!(mirrored_start["seq"].as_u64().unwrap() > start);
    let end = foreign.reserve(sid, start).await.unwrap();
    assert!(
        foreign
            .append(
                Event::new(
                    sid,
                    end,
                    2,
                    &payload(
                        Kind::TurnCompleted,
                        json!({"turn_id":"running", "status":"completed"})
                    )
                ),
                true
            )
            .await
            .unwrap()
    );
    assert!(native.tail(sid).await.unwrap());
    assert!(!native.tail(sid).await.unwrap());
    let completed = next(&mut stream);
    assert_eq!(completed["type"], "turn.completed");
    assert!(completed["seq"].as_u64().unwrap() > mirrored_start["seq"].as_u64().unwrap());
    assert_eq!(native.hub().current_turn(sid), None);
    let snapshot = native.journal.read(sid).await.unwrap();
    assert_eq!(
        snapshot
            .after(&mut JournalCursor::default(), sid, "reader")
            .len(),
        2
    );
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
    native
        .publish(&sid, question(&sid, "a"), true, true)
        .await
        .unwrap();
    let reader = Arc::new(ReadOnWake {
        native: native.clone(),
        sid,
        seen: Lock::default(),
    });
    let waker = Waker::from(reader.clone());
    let mut cx = Context::from_waker(&waker);
    assert!(stream.as_mut().poll_next(&mut cx).is_pending());
    native.refresh_fleet().await;
    assert_eq!(reader.seen.get(), Some(1));
}

#[tokio::test]
async fn fleet_reports_store_lifecycle_and_durable_busy_markers() {
    let (native, facts, _home) = setup().await;
    let sid = &facts.session.id;
    let mut stream = open_fleet(&native);
    assert_eq!(fleet_next(&mut stream)["type"], "stream.ready");
    native.created(&facts);
    let created = fleet_next(&mut stream);
    assert_eq!(created["type"], "session.created");
    assert_eq!(created["project_id"], json!(facts.session.project_id));
    assert!(
        native
            .publish(
                sid,
                payload(Kind::TurnStarted, json!({"turn_id":"t"})),
                true,
                true
            )
            .await
            .unwrap()
    );
    assert!(
        native
            .publish(sid, question(sid, "a"), true, true)
            .await
            .unwrap()
    );
    native.refresh_fleet().await;
    let busy = fleet_next(&mut stream);
    assert_eq!(busy["type"], "session.status");
    assert_eq!(busy["current_turn_id"], "t");
    assert_eq!(busy["awaiting_input_count"], 1);
    assert_eq!(native.awaiting_count(sid), 1);
    assert!(
        native
            .publish(
                sid,
                payload(
                    Kind::TurnCompleted,
                    json!({"turn_id":"t", "status":"completed"})
                ),
                true,
                true
            )
            .await
            .unwrap()
    );
    native.refresh_fleet().await;
    let idle = fleet_next(&mut stream);
    assert_eq!(idle["is_live"], false);
    assert_eq!(idle["awaiting_input_count"], 0);
    native.renamed(sid, "Next").await;
    let title = fleet_next(&mut stream);
    assert_eq!(title["type"], "session.title_updated");
    assert_eq!(title["title"], "Next");
    native.deleted(std::slice::from_ref(sid)).await;
    assert_eq!(fleet_next(&mut stream)["type"], "session.deleted");
    assert_eq!(native.journal.high_water(sid).await.unwrap(), 0);
}

#[tokio::test]
async fn concurrent_publishers_share_one_session_sequence_and_journal_order() {
    let (native, facts, _home) = setup().await;
    let sid = &facts.session.id;
    let (a, b, c) = tokio::join!(
        native.publish(
            sid,
            payload(Kind::SessionTitleUpdated, json!({"title":"A"})),
            true,
            true
        ),
        native.publish(
            sid,
            payload(Kind::SessionTitleUpdated, json!({"title":"B"})),
            true,
            true
        ),
        native.publish(
            sid,
            payload(Kind::SessionTitleUpdated, json!({"title":"C"})),
            true,
            true
        ),
    );
    assert!(a.unwrap() && b.unwrap() && c.unwrap());
    let records =
        native
            .journal
            .read(sid)
            .await
            .unwrap()
            .after(&mut JournalCursor::default(), sid, "reader");
    assert_eq!(
        records
            .iter()
            .map(|row| row.event.seq())
            .collect::<Vec<_>>(),
        vec![1, 2, 3]
    );
    assert_eq!(native.cursor(sid), 3);
}

#[tokio::test]
async fn input_receipts_publish_waiting_status_without_a_poll() {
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
    let (native, facts, _home) = setup().await;
    native.created(&facts);
    let sid = &facts.session.id;
    let idle = "00000000-0000-4000-8000-000000000033";
    native.hub.ensure_session(idle, 0);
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
    for id in [sid.as_str(), idle] {
        let page = native.hub.raw_since(id, 0, 900).unwrap().into_wire();
        let events = page["events"].as_array().unwrap();
        assert_eq!(events.len(), 1);
        assert_eq!(events[0]["type"], "extensions.reloaded");
        assert_eq!(events[0]["session_id"], id);
        assert_eq!(events[0]["reload_id"], frame["reload_id"]);
    }
}

#[tokio::test]
async fn inline_view_events_replay_but_app_events_do_not_enter_the_journal() {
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
    let rows =
        native
            .journal
            .read(sid)
            .await
            .unwrap()
            .after(&mut JournalCursor::default(), sid, "reader");
    assert_eq!(rows.len(), 1);
    assert!(rows[0].stored);
    assert_eq!(rows[0].event.as_wire()["view"], live);
}

fn turn(sid: &str, id: &str) -> Turn {
    Turn::new(id.into(), sid.into(), Status::Queued, RequestKind::User, 1)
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
            false,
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
async fn a_terminal_event_takes_precedence_over_a_stale_fleet_turn() {
    let (native, facts, _home) = setup().await;
    let sid = &facts.session.id;
    native.hub.ensure_session(sid, 0);
    let start = payload(Kind::TurnStarted, json!({"turn_id":"old"}));
    let end = json!({"turn_id":"old","status":"completed"});
    let end = payload(Kind::TurnCompleted, end);
    native.hub.publish(sid, 10, &start, true).unwrap();
    assert_eq!(native.current_turn(sid).as_deref(), Some("old"));
    native.fleet.lock().insert(
        sid.clone(),
        vis_events::FleetStatus {
            current_turn_id: Some("old".into()),
            ..Default::default()
        },
    );
    native.hub.publish(sid, 20, &end, true).unwrap();
    assert_eq!(native.current_turn(sid), None);
}

#[tokio::test]
async fn session_queue_snapshot_is_scoped_and_replaced() {
    let (native, facts, _home) = setup().await;
    let sid = &facts.session.id;
    assert!(native.queued(sid).is_empty());
    native.set_queue(
        sid,
        vec![turn(sid, "one"), turn(sid, "two")],
        Some(vis_engine::queue::Hold {
            reason: vis_engine::queue::HoldReason::TurnFailed,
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
    use vis_gateway_core::{
        Config, Gateway, Ports,
        ports::Readiness,
        services::{Services, ShellHost},
        testing::{CountedIds, InlineSpawner},
    };
    /// Reads the rows, then a task starts before the caller goes on.
    struct Starts(Arc<NativeEvents>, Vec<Value>);
    impl ShellHost for Starts {
        fn work<'a>(&'a self, sid: String, _: WorkCall) -> ApiFuture<'a, Value> {
            Box::pin(async move {
                let start = json!({"task":task("new")});
                let start = payload(Kind::TaskStarted, start);
                self.0.publish(&sid, start, false, false).await.unwrap();
                Ok(json!({"tasks":self.1}))
            })
        }
    }
    fn task(id: &str) -> Value {
        json!({"id":id,"session_id":"s","kind":"shell","name":"Build","state":"running",
            "origin":{},"started_at":1,"view_ids":[],"detached":false})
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
        let page = native.hub.tasks_since(&sid, -1, 900).unwrap();
        assert_eq!(page.events[0]["tasks"], json!(rows));
        assert!(page.events[0]["tasks_seq"].as_u64() < native.hub.head(&sid));
    }
}
