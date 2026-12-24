use super::*;

use serde::Deserialize;
use vis_contract::gateway::Step;
use vis_gateway_core::store::{Session, SessionFacts, Store, StoreFuture};

struct Sessions;
impl Store for Sessions {
    fn session_get(&self, id: String) -> StoreFuture<'_, Option<SessionFacts>> {
        Box::pin(async move {
            Ok(Some(SessionFacts {
                session: Session {
                    id,
                    kind: "main".into(),
                    channel: "tui".into(),
                    runtime_id: "fixture".into(),
                    external_id: None,
                    title: None,
                    goal: None,
                    model: None,
                    version: 1,
                    created_at: 0,
                    owner_id: None,
                    project_id: None,
                    project_position: 0,
                    space_ids: Vec::new(),
                    favorite_rank: None,
                    archived_at: None,
                    origin: None,
                    imported_from: None,
                    provider: None,
                    project_name: None,
                    model_pref: None,
                    forked_from: None,
                },
                root: None,
                last_activity_ms: 0,
                answer_count: 0,
                turn_count: 0,
                is_claimed: false,
                was_failed: false,
                was_interrupted: false,
                team: vis_contract::agents::TeamCounts::default(),
            }))
        })
    }
}

const TURN: &str = "00000000-0000-0000-0000-000000000003";

fn wire(stream: &mut Pin<Box<dyn Stream<Item = Vec<u8>>>>) -> Value {
    let mut frames = Decoder::default().push(&bytes(stream)).unwrap();
    let Item::Event(frame) = frames.pop().unwrap() else {
        panic!("expected a wire event")
    };
    assert!(frames.is_empty());
    let value: Value = serde_json::from_str(&frame.data).unwrap();
    assert_eq!(frame.event, value["type"]);
    value
}

fn start(
    gw: &Gateway,
    fleet: bool,
    client: Option<&str>,
) -> (Pin<Box<dyn Stream<Item = Vec<u8>>>>, Value) {
    let headers: Vec<_> = client
        .into_iter()
        .map(|id| ("x-vis-client-id", id))
        .collect();
    let path = if fleet {
        "/v1/attach?fleet=true"
    } else {
        "/v1/attach"
    };
    let mut stream = open(ready(gw.handle(get(path, &headers))));
    let hello = wire(&mut stream);
    vis_testkit::assert_schema("gateway", "stream_ready", &hello);
    assert_eq!(hello["stream_id"].as_str().unwrap().len(), 22);
    (stream, hello)
}

fn control_bytes(gw: &Gateway, hello: &Value, bytes: Vec<u8>, client: Option<&str>) -> Response {
    let mut request = Request::new(
        "POST",
        &format!("/v1/attach/{}", hello["stream_id"].as_str().unwrap()),
    )
    .with_body(bytes);
    request.headers.insert("x-vis-protocol", "26");
    if let Some(client) = client {
        request.headers.insert("x-vis-client-id", client);
    }
    ready(gw.handle(request))
}

fn control(gw: &Gateway, hello: &Value, value: Value) -> Response {
    control_bytes(gw, hello, serde_json::to_vec(&value).unwrap(), None)
}

fn selector(session: &str, id: u64) -> Value {
    json!({"session_id":session,"attach_id":id})
}

fn publish(gw: &Gateway, sid: &str, kind: Kind, payload: Value, store: bool) -> u64 {
    let payload = Payload::read(kind, &payload).unwrap();
    gw.events()
        .publish(sid, 10_000, &payload, store)
        .unwrap()
        .seq()
}

#[test]
fn sends_open_step_before_detail_and_changes_watches() {
    let (gw, clock) = setup();
    gw.events().ensure_session(A, 0);
    gw.events().ensure_session(B, 0);
    let (mut stream, hello) = start(&gw, true, None);
    assert!(poll(&mut stream).is_pending());
    clock.advance(sse::HEARTBEAT_MS);
    assert_eq!(bytes(&mut stream), sse::HEARTBEAT.as_bytes());
    publish(
        &gw,
        A,
        Kind::TurnStarted,
        json!({"turn_id":TURN,"request":"Check.","created_at":0,"started_at":0}),
        true,
    );
    let step = json!({"id":format!("{TURN}:420"),"position":420,"revision":1,"status":"running","blocks":[]});
    publish(
        &gw,
        A,
        Kind::StepUpdated,
        json!({"turn_id":TURN,"step":step}),
        true,
    );
    publish(
        &gw,
        A,
        Kind::TurnProgress,
        json!({"turn_id":TURN,"iteration":1,"progress":"early"}),
        false,
    );
    let seq = publish(
        &gw,
        A,
        Kind::TurnProgress,
        json!({"turn_id":TURN,"iteration":420,"progress":"running-block"}),
        false,
    );
    let chosen = selector(A, 1);
    let reply = control(&gw, &hello, json!({"attach":[chosen]}));
    assert_eq!(reply.status, 200);
    let reply = json_body(reply);
    vis_testkit::assert_schema("gateway", "attach_response", &reply);
    assert_eq!(reply["attached"], json!([chosen]));
    let next = publish(
        &gw,
        A,
        Kind::TaskStarted,
        json!({"task":vis_testkit::load_fixture("task")}),
        true,
    );
    let snap = wire(&mut stream);
    vis_testkit::assert_schema("gateway", "session_attached", &snap);
    assert_eq!(snap["seq"], seq);
    assert_eq!(snap["turn"]["start"]["turn_id"], TURN);
    assert_eq!(snap["turn"]["open_step"], step);
    // Only the last progress is in the snapshot.
    assert_eq!(snap["turn"]["progress"]["iteration"], 420);
    assert_eq!(snap["turn"]["progress"]["progress"], "running-block");
    let detail = wire(&mut stream);
    vis_testkit::assert_schema("gateway", "session_detail", &detail);
    assert_eq!(detail["attach_id"], 1);
    assert_eq!(wire(&mut stream)["seq"], next);
    gw.events()
        .publish_fleet(
            Some(B),
            10_000,
            &Payload::SessionCreated(SessionCreated::default()),
        )
        .unwrap();
    assert_eq!(wire(&mut stream)["scope"], "fleet");
    let reply = json_body(control(
        &gw,
        &hello,
        json!({"detach":[A],"attach":[selector(B,2)]}),
    ));
    assert_eq!(reply["detached"], json!([A]));
    publish(
        &gw,
        A,
        Kind::Notification,
        json!({"text":"No buyer","level":"info","scope":"session"}),
        false,
    );
    assert_eq!(wire(&mut stream)["session_id"], B);
    assert_eq!(wire(&mut stream)["type"], "session.detail");
    assert!(poll(&mut stream).is_pending());
}

#[test]
fn rejects_malformed_unordered_and_over_limit_controls_atomically() {
    let (gw, _) = setup();
    gw.events().ensure_session(A, 0);
    gw.events().ensure_session(B, 0);
    let (mut stream, hello) = start(&gw, false, None);
    assert_eq!(
        control(&gw, &hello, json!({"attach":[selector(A,7)]})).status,
        200
    );
    wire(&mut stream);
    wire(&mut stream);
    for value in [
        json!({"attach":[selector(A,8),selector(A,9)]}),
        json!({"detach":[A],"attach":[selector(A,8)]}),
        json!({"detach":[A],"attach":[selector(B,7)]}),
        json!({"attach":[{"session_id":B,"attach_id":8,"after":0}]}),
        json!({"attach":[{"session_id":B,"attach_id":8,"after":-1,"epoch":"e"}]}),
        json!({"attach":[{"session_id":B,"attach_id":8.5}]}),
        json!({"attach":[{"session_id":B,"attach_id":8,"after":0.5,"epoch":"e"}]}),
        json!({"extra":[]}),
    ] {
        assert_eq!(control(&gw, &hello, value).status, 400);
    }
    let many: Vec<_> = (0..32)
        .map(|id| {
            selector(
                &format!("00000000-0000-0000-0000-{:012x}", id + 100),
                id + 8,
            )
        })
        .collect();
    assert_eq!(control(&gw, &hello, json!({"attach":many})).status, 409);
    assert_eq!(
        control(&gw, &hello, json!({"attach":[selector(A,7)]})).status,
        200
    );
    assert!(poll(&mut stream).is_pending());
    assert_eq!(
        control(&gw, &hello, json!({"attach":[selector(B,8)]})).status,
        200
    );
    assert_eq!(wire(&mut stream)["attach_id"], 8);
}

#[test]
fn drops_queued_snapshots_for_replaced_and_detached_generations() {
    let (gw, _) = setup();
    gw.events().ensure_session(A, 0);
    let (mut stream, hello) = start(&gw, false, None);
    assert_eq!(
        control(&gw, &hello, json!({"attach":[selector(A,1)]})).status,
        200
    );
    publish(&gw, A, Kind::TurnStarted, json!({"turn_id":TURN}), true);
    assert_eq!(
        control(&gw, &hello, json!({"attach":[selector(A,2)]})).status,
        200
    );
    let snap = wire(&mut stream);
    assert_eq!(snap["attach_id"], 2);
    assert_eq!(snap["turn"]["turn_id"], TURN);
    assert_eq!(wire(&mut stream)["attach_id"], 2);
    assert!(poll(&mut stream).is_pending());
}

#[test]
fn fleet_and_session_share_the_owner_connection() {
    let (gw, _) = setup();
    gw.events().ensure_session(A, 0);
    let lease = || {
        let mut req = Request::new("POST", "/v1/clients");
        req.headers.insert("x-vis-protocol", "26");
        json_body(ready(gw.handle(req)))["client_id"]
            .as_str()
            .unwrap()
            .to_owned()
    };
    let owner = lease();
    let other = lease();
    let (mut stream, hello) = start(&gw, true, Some(&owner));
    let body = serde_json::to_vec(&json!({"attach":[selector(A,1)]})).unwrap();
    assert_eq!(
        control_bytes(&gw, &hello, body.clone(), Some(&other)).status,
        404
    );
    assert_eq!(
        control_bytes(&gw, &hello, body.clone(), Some(&owner)).status,
        200
    );
    wire(&mut stream);
    wire(&mut stream);
    for (live, turn) in [(true, json!(TURN)), (false, Value::Null)] {
        let status = json!({"is_live":live,"is_awaiting_input":false,"awaiting_input_count":0,"current_turn_id":turn});
        let status = Payload::read(Kind::SessionStatus, &status).unwrap();
        gw.events().publish_fleet(Some(B), 10_000, &status).unwrap();
        let status = wire(&mut stream);
        assert_eq!(status["type"], "session.status");
        assert_eq!(status["scope"], "fleet");
        assert_eq!(status["session_id"], B);
        assert_eq!(status["current_turn_id"], turn);
        assert_eq!(status["is_live"], live);
    }
    let seq = publish(&gw, A, Kind::TurnStarted, json!({"turn_id":TURN}), true);
    let event = wire(&mut stream);
    assert_eq!(event["session_id"], A);
    assert_eq!(event["seq"], seq);
    gw.events().release_client(&owner);
    assert_eq!(control_bytes(&gw, &hello, body, Some(&owner)).status, 404);
    assert_eq!(poll(&mut stream), Poll::Ready(None));
}

#[test]
fn a_late_terminal_event_does_not_replace_the_current_turn() {
    let (gw, _) = setup();
    publish(&gw, A, Kind::TurnStarted, json!({"turn_id":"old"}), true);
    publish(&gw, A, Kind::TurnStarted, json!({"turn_id":TURN}), true);
    publish(
        &gw,
        A,
        Kind::TurnCompleted,
        json!({"turn_id":"old","status":"completed"}),
        true,
    );
    publish(
        &gw,
        A,
        Kind::TurnProgress,
        json!({"turn_id":TURN,"iteration":2,"progress":"running-block"}),
        false,
    );
    let (mut stream, hello) = start(&gw, false, None);
    assert_eq!(
        control(&gw, &hello, json!({"attach":[selector(A,1)]})).status,
        200
    );
    let attached = wire(&mut stream);
    assert_eq!(attached["turn"]["turn_id"], TURN);
    assert_eq!(attached["turn"]["progress"]["iteration"], 2);
}

#[test]
fn body_cap_stream_secret_and_disconnect() {
    let (gw, _) = setup();
    let mut lease = Request::new("POST", "/v1/clients");
    lease.headers.insert("x-vis-protocol", "26");
    let lease = json_body(ready(gw.handle(lease)));
    let client = lease["client_id"].as_str().unwrap();
    let (stream, hello) = start(&gw, false, Some(client));
    let refused = control(&gw, &hello, json!({}));
    assert_eq!(refused.status, 404);
    assert_eq!(refused.headers.get("connection"), Some("close"));
    let mut body = b"{}".to_vec();
    body.resize(vis_events::ATTACH_CONTROL_BODY_BYTES, b' ');
    assert_eq!(
        control_bytes(&gw, &hello, body.clone(), Some(client)).status,
        200
    );
    body.push(b' ');
    assert_eq!(control_bytes(&gw, &hello, body, Some(client)).status, 413);
    assert_eq!(gw.events().activity_counts().0, 1);
    drop(stream);
    assert_eq!(gw.events().activity_counts().0, 0);
    assert_eq!(
        control_bytes(&gw, &hello, b"{}".to_vec(), Some(client)).status,
        404
    );
}

#[test]
fn resumes_stored_queue_and_terminal_before_open_next_turn() {
    let (gw, _) = setup();
    let (mut stream, hello) = start(&gw, false, None);
    let before = publish(&gw, A, Kind::TurnStarted, json!({"turn_id":TURN}), true);
    publish(
        &gw,
        A,
        Kind::TurnProgress,
        json!({"turn_id":TURN,"iteration":1,"progress":"running-block"}),
        true,
    );
    publish(
        &gw,
        A,
        Kind::TurnQueued,
        json!({"turn_id":B,"request":"Next.","deliver":"turn_end"}),
        true,
    );
    publish(
        &gw,
        A,
        Kind::TurnCompleted,
        json!({"turn_id":TURN,"status":"completed"}),
        true,
    );
    publish(&gw, A, Kind::TurnStarted, json!({"turn_id":B}), true);
    let request = json!({"session_id":A,"attach_id":1,"after":before,"epoch":hello["epoch"]});
    assert_eq!(
        control(&gw, &hello, json!({"attach":[request]})).status,
        200
    );
    let attached = wire(&mut stream);
    assert_eq!(attached["reset"], false);
    assert_eq!(attached["turn"]["turn_id"], B);
    let kinds: Vec<_> = attached["missed"]
        .as_array()
        .unwrap()
        .iter()
        .map(|v| v["type"].as_str().unwrap())
        .collect();
    assert_eq!(kinds, ["turn.queued", "turn.completed", "turn.started"]);
}

#[test]
fn mirrored_delete_removes_sink() {
    let (gw, _) = setup();
    let (mut stream, hello) = start(&gw, false, None);
    gw.events().ensure_session(A, 0);
    assert_eq!(
        control(&gw, &hello, json!({"attach":[selector(A,1)]})).status,
        200
    );
    wire(&mut stream);
    wire(&mut stream);
    gw.events()
        .ingest(
            vis_events::Event::new(A, 999, 1, &Payload::SessionDeleted(SessionDeleted {})),
            true,
            None,
        )
        .unwrap();
    assert_eq!(wire(&mut stream)["type"], "session.deleted");
    let raw = gw.events().raw_since(A, 0, 1000).unwrap();
    assert_eq!(raw.events[0]["type"], "session.deleted");
    let reply = json_body(control(&gw, &hello, json!({"attach":[selector(A,2)]})));
    assert_eq!(reply["missing"], json!([A]));
    assert!(poll(&mut stream).is_pending());
}

#[test]
fn projects_live_and_missed_app_frames_before_measuring() {
    let (gw, _) = setup();
    gw.events().ensure_session(A, 0);
    let mut stream = open(ready(
        gw.handle(get("/v1/attach?app_opens=summary&app_patches=elided", &[])),
    ));
    let hello = wire(&mut stream);
    assert_eq!(
        control(&gw, &hello, json!({"attach":[selector(A,1)]})).status,
        200
    );
    wire(&mut stream);
    wire(&mut stream);
    let mut view = load_fixture("view")["live"].clone();
    view["placement"] = json!("attachment");
    view["nodes"] = json!(["x".repeat(1_100_000)]);
    let mut patch = load_fixture("view")["patch"].clone();
    patch["seq"] = json!(1);
    patch["ops"] = json!([{"op":"append","id":"log","text":"x".repeat(1_120_000)}]);
    publish(
        &gw,
        A,
        Kind::ViewOpen,
        json!({"kind":"live","view_id":"app","view":view}),
        true,
    );
    let frame = wire(&mut stream);
    assert_eq!(frame["type"], "view.open");
    assert_eq!(frame["view"]["is_summary"], true);
    assert!(frame["view"].get("nodes").is_none());
    publish(
        &gw,
        A,
        Kind::ViewPatch,
        json!({"kind":"live","view_id":"app","first_seq":1,"patch":patch}),
        true,
    );
    assert_eq!(wire(&mut stream)["is_elided"], true);
    let desired = json!({"session_id":A,"attach_id":2,"after":0,"epoch":hello["epoch"]});
    assert_eq!(
        control(&gw, &hello, json!({"attach":[desired]})).status,
        200
    );
    let attached = wire(&mut stream);
    assert_eq!(attached["reset"], false);
    assert_eq!(attached["missed"][0]["view"]["is_summary"], true);
    assert_eq!(attached["missed"][1]["last_seq"], 1);
}

#[test]
fn slow_reader_is_closed_without_affecting_other_streams() {
    let service = Arc::new(vis_events::Hub::new(vis_events::Limits {
        queue_count: 4,
        ..Default::default()
    }));
    service.ensure_session(A, 0);
    let (gw, _) = setup_with(vis_gateway_core::services::Services {
        events: service,
        ..Default::default()
    });
    let (mut slow, hello) = start(&gw, false, None);
    let (mut fast, healthy) = start(&gw, false, None);
    for key in [&hello, &healthy] {
        assert_eq!(
            control(&gw, key, json!({"attach":[selector(A,1)]})).status,
            200
        );
    }
    wire(&mut fast);
    wire(&mut fast);
    for seq in 1..=12 {
        publish(
            &gw,
            A,
            Kind::Notification,
            json!({"text":"Check.","level":"info","scope":"session"}),
            false,
        );
        assert_eq!(wire(&mut fast)["seq"], seq);
    }
    assert_eq!(poll(&mut slow), Poll::Ready(None));
    assert_eq!(control(&gw, &hello, json!({})).status, 404);
    assert_eq!(gw.events().activity_counts().0, 1);
}

#[test]
fn delete_tree_fences_descendants_and_failed_delete_releases_fence() {
    use std::{
        future::poll_fn,
        sync::atomic::{AtomicBool, Ordering},
    };
    use vis_gateway_core::store::{Store, StoreError, StoreFuture};
    #[derive(Debug, Default)]
    struct Delete(AtomicBool);
    impl Store for Delete {
        fn session_delete_scope(&self, roots: Vec<String>) -> StoreFuture<'_, Vec<String>> {
            assert_eq!(roots, [A]);
            Box::pin(async { Ok(vec![A.into(), B.into()]) })
        }
        fn session_delete(&self, id: String) -> StoreFuture<'_, Vec<String>> {
            assert_eq!(id, A);
            Box::pin(poll_fn(|_| {
                if self.0.load(Ordering::SeqCst) {
                    Poll::Ready(Err(StoreError::Conflict))
                } else {
                    Poll::Pending
                }
            }))
        }
    }
    let store = Arc::new(Delete::default());
    let (gw, _) = setup_with(vis_gateway_core::services::Services {
        store: store.clone(),
        ..Default::default()
    });
    for sid in [A, B, TURN] {
        gw.events().ensure_session(sid, 0);
    }
    let (mut stream, hello) = start(&gw, false, None);
    let mut delete = Request::new("DELETE", &format!("/v1/sessions/{A}"));
    delete.headers.insert("x-vis-protocol", "26");
    let mut delete = std::pin::pin!(gw.handle(delete));
    let mut cx = Context::from_waker(Waker::noop());
    assert!(delete.as_mut().poll(&mut cx).is_pending());
    let result = json_body(control(
        &gw,
        &hello,
        json!({"attach":[selector(A,1),selector(B,2),selector(TURN,3)]}),
    ));
    assert_eq!(result["missing"], json!([A, B]));
    assert_eq!(wire(&mut stream)["session_id"], TURN);
    wire(&mut stream);
    let retry = json_body(control(&gw, &hello, json!({"attach":[selector(TURN,3)]})));
    assert_eq!(retry["attached"], json!([selector(TURN, 3)]));
    assert!(poll(&mut stream).is_pending());
    store.0.store(true, Ordering::SeqCst);
    assert!(
        matches!(delete.as_mut().poll(&mut cx),Poll::Ready(response) if response.status >= 400)
    );
    let result = json_body(control(&gw, &hello, json!({"attach":[selector(B,4)]})));
    assert_eq!(result["attached"], json!([selector(B, 4)]));
    assert_eq!(wire(&mut stream)["session_id"], B);
}

#[test]
fn starts_live_activity_diffs_from_the_snapshot_receipt() {
    let (gw, _) = setup();
    let (mut stream, hello) = start(&gw, false, None);
    publish(&gw, A, Kind::TurnStarted, json!({"turn_id":TURN}), true);
    let mut receipt = load_fixture("activity");
    let step_id = format!("{TURN}:1");
    publish(
        &gw,
        A,
        Kind::StepUpdated,
        json!({"turn_id":TURN,"step":{"id":step_id,"position":1,"revision":1,"status":"running","blocks":[]}}),
        true,
    );
    let send = |revision: u64, activity: &Value| {
        publish(
            &gw,
            A,
            Kind::BlockUpdated,
            json!({"turn_id":TURN,"step_id":step_id,"base_revision":revision,"revision":revision + 1,
                "block":{"id":format!("{step_id}:0"),"index":0,"status":"running","activity":activity}}),
            false,
        )
    };
    let baseline = send(1, &receipt);
    assert_eq!(
        control(&gw, &hello, json!({"attach":[selector(A,1)]})).status,
        200
    );
    let snap = wire(&mut stream);
    vis_testkit::assert_schema("gateway", "session_attached", &snap);
    assert_eq!(snap["seq"], baseline);
    let step = &snap["turn"]["open_step"];
    assert_eq!(step["revision"], 2);
    assert_eq!(step["blocks"][0]["activity"], receipt);
    wire(&mut stream);
    receipt["rows"][1]["summary"] = json!("Working");
    send(2, &receipt);
    let live = wire(&mut stream);
    assert_eq!(live["row_ids"], json!(["call-1", "call-2"]));
    assert_eq!(live["base_revision"], step["revision"]);
    assert_eq!(
        live["block"]["activity"]["rows"],
        json!([receipt["rows"][1]])
    );
}

#[test]
fn delete_or_close_wins_while_capture_is_loading() {
    use std::{
        future::poll_fn,
        sync::atomic::{AtomicBool, Ordering},
    };
    use vis_gateway_core::services::{ApiFuture, Events, LoadedSession, Services};
    #[derive(Default)]
    struct Load {
        hub: vis_events::Hub,
        resolve: AtomicBool,
    }
    impl Events for Load {
        fn hub(&self) -> &vis_events::Hub {
            &self.hub
        }
        fn load_attach<'a>(&'a self, _: &'a str) -> ApiFuture<'a, Option<LoadedSession>> {
            Box::pin(poll_fn(|_| {
                if self.resolve.load(Ordering::SeqCst) {
                    Poll::Ready(Ok(Some(LoadedSession::default())))
                } else {
                    Poll::Pending
                }
            }))
        }
    }
    for close in [false, true] {
        let load = Arc::new(Load::default());
        let (gw, _) = setup_with(Services {
            events: load.clone(),
            ..Default::default()
        });
        let (stream, hello) = start(&gw, false, None);
        let mut request = Request::new(
            "POST",
            &format!("/v1/attach/{}", hello["stream_id"].as_str().unwrap()),
        )
        .with_body(serde_json::to_vec(&json!({"attach":[selector(A,1)]})).unwrap());
        request.headers.insert("x-vis-protocol", "26");
        let mut future = std::pin::pin!(gw.handle(request));
        let mut cx = Context::from_waker(Waker::noop());
        assert!(future.as_mut().poll(&mut cx).is_pending());
        let mut stream = Some(stream);
        let _fence = if close {
            drop(stream.take());
            None
        } else {
            Some(load.hub.attach_delete_fence(&[A.into()]))
        };
        load.resolve.store(true, Ordering::SeqCst);
        let Poll::Ready(response) = future.as_mut().poll(&mut cx) else {
            panic!("expected control response")
        };
        if close {
            assert_eq!(response.status, 404);
        } else {
            assert_eq!(json_body(response)["missing"], json!([A]));
            assert!(poll(stream.as_mut().unwrap()).is_pending());
        }
        assert!(load.hub.head(A).is_none());
    }
}

#[test]
fn resets_a_resume_that_exceeds_the_missed_budget() {
    let (gw, _) = setup();
    let (mut stream, hello) = start(&gw, false, None);
    let kind = Kind::SessionTitleUpdated;
    for i in 0..5 {
        publish(
            &gw,
            A,
            kind,
            json!({"title":format!("{i}: {}", "x".repeat(245_000))}),
            true,
        );
    }
    assert_eq!(
        control(
            &gw,
            &hello,
            json!({"attach":[{"session_id":A,"attach_id":1,"after":0,"epoch":hello["epoch"]}]})
        )
        .status,
        200
    );
    let snap = wire(&mut stream);
    assert_eq!(snap["reset"], true);
    assert!(snap.get("missed").is_none());
    assert_eq!(snap["seq"], 5);
    let next = publish(&gw, A, kind, json!({"title":"Ready"}), true);
    wire(&mut stream); // session.detail
    assert_eq!(wire(&mut stream)["seq"], next);
}

#[test]
fn drops_open_step_after_the_matching_publisher_parks() {
    let (gw, _) = setup();
    let (mut stream, hello) = start(&gw, false, None);
    let seq = publish(&gw, A, Kind::TurnStarted, json!({"turn_id":TURN}), true);
    gw.events().park_attach_turn(A, TURN, seq - 1);
    assert_eq!(
        control(&gw, &hello, json!({"attach":[selector(A,1)]})).status,
        200
    );
    assert_eq!(wire(&mut stream)["turn"]["turn_id"], TURN);
    wire(&mut stream);
    gw.events().park_attach_turn(A, TURN, seq);
    assert_eq!(
        control(&gw, &hello, json!({"attach":[selector(A,2)]})).status,
        200
    );
    let parked = wire(&mut stream);
    assert!(parked["turn"].is_null());
    assert_eq!(parked["is_live"], false);
    assert_eq!(gw.events().current_turn(A), None);
}

#[test]
fn rejects_oversized_start_fields_but_accepts_long_prompt_text() {
    use std::sync::atomic::{AtomicUsize, Ordering};
    use vis_gateway_core::{
        services::{ApiFuture, Services},
        turns::{Call, Operation, Turns},
    };
    struct Admit {
        hub: Arc<vis_events::Hub>,
        calls: AtomicUsize,
    }
    impl Turns for Admit {
        fn call(&self, call: Call) -> ApiFuture<'_, Response> {
            Box::pin(async move {
                assert_eq!(call.op, Operation::Submit);
                self.calls.fetch_add(1, Ordering::SeqCst);
                let mut start = call.body.as_object().unwrap().clone();
                start.insert("turn_id".into(), json!(TURN));
                let start = Payload::read(Kind::TurnStarted, &Value::Object(start)).unwrap();
                self.hub
                    .publish(&call.session.session.id, 0, &start, true)
                    .unwrap();
                Ok(Response::json(202, &json!({"turn_id":TURN})))
            })
        }
    }
    let hub = Arc::new(vis_events::Hub::default());
    let turns = Arc::new(Admit {
        hub: hub.clone(),
        calls: AtomicUsize::new(0),
    });
    let (gw, _) = setup_with(Services {
        events: hub.clone(),
        turns: turns.clone(),
        store: Arc::new(Sessions),
        ..Default::default()
    });
    hub.ensure_session(A, 0);
    let post = |body: Value| {
        let mut r = Request::new("POST", &format!("/v1/sessions/{A}/turns"))
            .with_body(serde_json::to_vec(&body).unwrap());
        r.headers.insert("x-vis-protocol", "26");
        ready(gw.handle(r))
    };
    let bad_key = "漢".repeat(1025);
    for input in [
        json!({"request":"Check.","idempotency_key":bad_key}),
        json!({"request":"Check.","attachments":[{"metadata":{(bad_key):"value"}}]}),
    ] {
        let response = post(input);
        assert_eq!(response.status, 400);
        assert_eq!(json_body(response)["error"]["type"], "invalid-request");
    }
    assert_eq!(turns.calls.load(Ordering::SeqCst), 0);
    let (mut stream, hello) = start(&gw, false, None);
    assert_eq!(
        control(&gw, &hello, json!({"attach":[selector(A,1)]})).status,
        200
    );
    assert!(wire(&mut stream)["turn"].is_null());
    wire(&mut stream);
    let payload = |mut event: Value| {
        for field in ["schema", "seq", "ts", "session_id", "type"] {
            event.as_object_mut().unwrap().shift_remove(field);
        }
        event
    };
    let key = "漢".repeat(1024);
    for (i, count) in [70_000, 1_200_000].into_iter().enumerate() {
        let text = "a".repeat(count);
        let response = post(json!({"request":text,"display_request":text,"idempotency_key":key}));
        assert_eq!(response.status, 202);
        let started = wire(&mut stream);
        if count < 1_000_000 {
            vis_testkit::assert_schema("gateway", "turn_started_payload", &payload(started));
        } else {
            assert_eq!(started["type"], "event.elided");
            assert_eq!(started["event_type"], "turn.started");
        }
        assert_eq!(
            control(&gw, &hello, json!({"attach":[selector(A,2 + i as u64)]})).status,
            200
        );
        let snap = wire(&mut stream);
        vis_testkit::assert_schema("gateway", "session_attached", &snap);
        let seed = &snap["turn"]["start"];
        assert_eq!(seed["turn_id"], json_body(response)["turn_id"]);
        assert_eq!(seed["idempotency_key"], key);
        assert!(vis_codec::wire::canonical_json_len(seed) <= 65_536);
        assert!(seed["request"].as_str().unwrap().len() < count);
        vis_testkit::assert_schema("gateway", "turn_started_payload", seed);
        wire(&mut stream);
    }
    assert_eq!(turns.calls.load(Ordering::SeqCst), 2);
}

#[test]
fn a_direct_block_holds_its_activation_while_it_runs() {
    use vis_codec::lock::Lock;
    use vis_gateway_core::{
        services::{ApiFuture, Services, SessionHost},
        turns::Turns,
    };
    #[derive(Default)]
    struct Held(Lock<Vec<(String, String)>>);
    impl Turns for Held {
        fn begin_block(&self, session: &str, activation: &str) {
            self.0.lock().push((session.into(), activation.into()));
        }
        fn end_block(&self, session: &str, activation: &str) {
            self.0
                .lock()
                .retain(|row| row != &(session.into(), activation.into()));
        }
        fn active_activation(&self, session: &str, activation: &str) -> bool {
            self.0.lock().contains(&(session.into(), activation.into()))
        }
    }
    struct Guest(Arc<Held>);
    impl SessionHost for Guest {
        fn run_block(
            &self,
            session: vis_gateway_core::store::SessionFacts,
            activation: String,
            _code: String,
        ) -> ApiFuture<'_, (String, bool)> {
            // Extension callbacks of the block check this activation.
            let active = self.0.active_activation(&session.session.id, &activation);
            Box::pin(async move { Ok((active.to_string(), false)) })
        }
    }
    let turns = Arc::new(Held::default());
    let (gw, _) = setup_with(Services {
        turns: turns.clone(),
        sessions: Arc::new(Guest(turns.clone())),
        store: Arc::new(Sessions),
        ..Default::default()
    });
    let mut request = Request::new("POST", &format!("/v1/sessions/{A}/run"))
        .with_body(serde_json::to_vec(&json!({"code":"print(1)"})).unwrap());
    request.headers.insert("x-vis-protocol", "26");
    let response = ready(gw.handle(request));
    assert_eq!(response.status, 200);
    assert_eq!(json_body(response)["result"], "true");
    assert!(
        turns.0.lock().is_empty(),
        "The block must release its activation."
    );
}

#[test]
fn a_queued_capture_does_not_keep_evicted_frames_alive() {
    let hub = Arc::new(vis_events::Hub::new(vis_events::Limits {
        ring_count: 2,
        ..Default::default()
    }));
    let (gw, _) = setup_with(vis_gateway_core::services::Services {
        events: hub.clone(),
        ..Default::default()
    });
    let evicted = hub.publish(A, 0, &title("1"), true).unwrap();
    let weak = Arc::downgrade(&evicted);
    drop(evicted);
    let (mut stream, hello) = start(&gw, false, None);
    let watch = json!({"session_id":A,"attach_id":1,"after":0,"epoch":hello["epoch"]});
    assert_eq!(control(&gw, &hello, json!({"attach":[watch]})).status, 200);
    for i in 2..=3 {
        assert_eq!(
            publish(
                &gw,
                A,
                Kind::SessionTitleUpdated,
                json!({"title":i.to_string()}),
                true
            ),
            i
        );
    }
    assert!(weak.upgrade().is_none());
    assert_eq!(
        hub.raw_since(A, 1, 0).unwrap().into_wire()["events"]
            .as_array()
            .unwrap()
            .len(),
        2
    );
    let snap = wire(&mut stream);
    assert_eq!(snap["reset"], true);
    assert_eq!(snap["seq"], 1);
    assert_eq!(wire(&mut stream)["type"], "session.detail");
    assert_eq!(wire(&mut stream)["seq"], 2);
    assert_eq!(wire(&mut stream)["seq"], 3);
}

#[derive(Default)]
struct HeldJournal {
    hub: vis_events::Hub,
    workers: Arc<vis_codec::lock::Lock<Vec<vis_events::AttachReadPermit>>>,
    outcome: Arc<vis_codec::lock::Lock<ReadOutcome>>,
}

#[derive(Default)]
enum ReadOutcome {
    #[default]
    Held,
    Damaged,
    Ready(Vec<vis_events::Event>),
}

impl vis_gateway_core::services::Events for HeldJournal {
    fn hub(&self) -> &vis_events::Hub {
        &self.hub
    }

    fn attach_reader(&self) -> Option<vis_events::AttachReader> {
        let workers = self.workers.clone();
        let outcome = self.outcome.clone();
        Some(Arc::new(move |read, permit| match read {
            vis_events::AttachRead::Range { .. } => {
                // The worker stays stuck after the wait future is dropped.
                workers.lock().push(permit);
                let outcome = outcome.clone();
                Some(Box::pin(std::future::poll_fn(
                    move |_| match std::mem::take(&mut *outcome.lock()) {
                        ReadOutcome::Held => Poll::Pending,
                        ReadOutcome::Damaged => Poll::Ready(None),
                        ReadOutcome::Ready(rows) => Poll::Ready(Some(rows)),
                    },
                )))
            }
            vis_events::AttachRead::Reference { .. } => None,
        }))
    }
}

fn held_read() -> (Arc<HeldJournal>, Gateway, Arc<ManualClock>) {
    let journal = Arc::new(HeldJournal::default());
    let (gw, clock) = setup_with(vis_gateway_core::services::Services {
        events: journal.clone(),
        ..Default::default()
    });
    publish(
        &gw,
        A,
        Kind::SessionTitleUpdated,
        json!({"title":"Saved"}),
        true,
    );
    gw.events().ensure_session(B, 0);
    (journal, gw, clock)
}

fn resume(gw: &Gateway, hello: &Value, id: u64) {
    assert_eq!(
        control(
            gw,
            hello,
            json!({"attach":[{
                "session_id":A,"attach_id":id,"after":0,"epoch":hello["epoch"]
            }]})
        )
        .status,
        200
    );
}

#[test]
fn resets_a_slow_read_and_sends_the_other_session_within_the_read_limit() {
    let (journal, gw, clock) = held_read();
    let (mut stream, hello) = start(&gw, false, None);
    assert_eq!(
        control(&gw, &hello, json!({"attach":[selector(B,1)]})).status,
        200
    );
    wire(&mut stream);
    wire(&mut stream);
    resume(&gw, &hello, 2);
    assert!(poll(&mut stream).is_pending());
    let end = (0..100)
        .map(|i| {
            publish(
                &gw,
                B,
                Kind::SessionTitleUpdated,
                json!({"title":i.to_string()}),
                false,
            )
        })
        .last()
        .unwrap();
    clock.advance(vis_events::ATTACH_MATERIALIZE_MS - 1);
    assert!(poll(&mut stream).is_pending());
    clock.advance(1);
    let snapshot = wire(&mut stream);
    assert_eq!(snapshot["session_id"], A);
    assert_eq!(snapshot["reset"], true);
    assert!(snapshot.get("missed").is_none());
    assert!(journal.workers.lock()[0].cancelled());
    assert_eq!(wire(&mut stream)["type"], "session.detail");
    for seq in end - 99..=end {
        let event = wire(&mut stream);
        assert_eq!(event["session_id"], B);
        assert_eq!(event["seq"], seq);
    }
}

#[test]
fn completed_read_precedes_all_queued_live_frames_and_damage_only_resets_attach() {
    let (journal, gw, _) = held_read();
    let (mut stream, hello) = start(&gw, false, None);
    resume(&gw, &hello, 1);
    assert!(poll(&mut stream).is_pending());
    let good =
        vis_events::Event::from_wire(gw.events().raw_since(A, 0, 0).unwrap().events[0].clone())
            .unwrap();
    let live = (0..100)
        .map(|i| {
            publish(
                &gw,
                A,
                Kind::SessionTitleUpdated,
                json!({"title":i.to_string()}),
                false,
            )
        })
        .collect::<Vec<_>>();
    *journal.outcome.lock() = ReadOutcome::Ready(vec![good.clone()]);
    let snapshot = wire(&mut stream);
    assert_eq!(snapshot["reset"], false);
    assert_eq!(snapshot["missed"], json!([good.as_wire()]));
    assert_eq!(wire(&mut stream)["type"], "session.detail");
    for seq in live {
        assert_eq!(wire(&mut stream)["seq"], seq);
    }
    *journal.outcome.lock() = ReadOutcome::Damaged;
    resume(&gw, &hello, 2);
    let reset = wire(&mut stream);
    assert_eq!(reset["reset"], true);
    assert!(reset.get("missed").is_none());
    let raw = gw.events().raw_since(A, 0, 0).unwrap();
    assert_eq!(raw.events, [good.into_wire()]);
}

#[test]
fn bounds_reads_that_ignore_cancellation_through_ten_generations() {
    let (journal, gw, _) = held_read();
    let (mut stream, hello) = start(&gw, false, None);
    resume(&gw, &hello, 1);
    assert!(poll(&mut stream).is_pending());
    resume(&gw, &hello, 2);
    assert!(poll(&mut stream).is_pending());
    assert!(journal.workers.lock()[0].cancelled());
    assert!(!journal.workers.lock()[1].cancelled());
    for id in 3..=10 {
        resume(&gw, &hello, id);
        let snapshot = wire(&mut stream);
        assert_eq!(snapshot["attach_id"], id);
        assert_eq!(snapshot["reset"], true);
        assert_eq!(wire(&mut stream)["type"], "session.detail");
    }
    assert_eq!(
        journal.workers.lock().len(),
        vis_events::ATTACH_MATERIALIZE_READS
    );
    assert!(
        journal
            .workers
            .lock()
            .iter()
            .all(vis_events::AttachReadPermit::cancelled)
    );
    let (mut other, other_id) = start(&gw, false, None);
    resume(&gw, &other_id, 1);
    assert!(poll(&mut other).is_pending());
    assert_eq!(journal.workers.lock().len(), 3, "The limit is per stream.");
    drop(other);
    assert!(journal.workers.lock()[2].cancelled());
    journal.workers.lock().remove(0);
    resume(&gw, &hello, 11);
    assert!(
        poll(&mut stream).is_pending(),
        "A worker exit returns its slot."
    );
    assert_eq!(control(&gw, &hello, json!({"detach":[A]})).status, 200);
    assert!(poll(&mut stream).is_pending());
    assert!(journal.workers.lock().last().unwrap().cancelled());
    drop(stream);
    assert_eq!(gw.events().activity_counts().0, 0);
}

#[test]
fn a_full_ring_resumes_after_a_diagnostic_and_terminal() {
    let (gw, _) = setup();
    let (mut stream, hello) = start(&gw, false, None);
    publish(&gw, A, Kind::TurnStarted, json!({"turn_id":TURN}), true);
    for _ in 1..2000 {
        publish(
            &gw,
            A,
            Kind::StepText,
            json!({"turn_id":TURN,"step_id":format!("{TURN}:1"),"base_revision":1,"revision":2,"field":"thinking","offset":0,"text":"x"}),
            true,
        );
    }
    let after = gw.events().head(A).unwrap();
    assert_eq!(after, 2000);
    // An older gateway wrote this row.
    let diagnostic =
        json!({"schema":1,"seq":0,"ts":10_000,"session_id":A,"type":"chunk.response-parse"});
    let diagnostic = vis_events::Event::from_wire(diagnostic).unwrap();
    gw.events().ingest(diagnostic, true, None).unwrap();
    publish(
        &gw,
        A,
        Kind::StepUpdated,
        json!({"turn_id":TURN,"step":{"id":format!("{TURN}:1"),"position":1,"revision":2001,"status":"done","blocks":[]}}),
        true,
    );
    let terminal = publish(
        &gw,
        A,
        Kind::TurnCompleted,
        json!({"turn_id":TURN,"status":"completed"}),
        true,
    );
    assert_eq!(terminal, 2003);
    let reply = control(
        &gw,
        &hello,
        json!({"attach":[{"session_id":A,"attach_id":1,"after":after,"epoch":hello["epoch"]}]}),
    );
    assert_eq!(reply.status, 200);
    let snapshot = wire(&mut stream);
    assert_eq!(snapshot["reset"], false);
    assert_eq!(snapshot["turn"], Value::Null);
    assert_eq!(snapshot["missed"].as_array().unwrap().len(), 1);
    assert_eq!(snapshot["missed"][0]["seq"], terminal);
}

#[test]
fn live_close_loses_only_the_picture_on_attach_and_raw_sockets() {
    let (gw, _) = setup();
    gw.events().ensure_session(A, 0);
    let (mut first, hello) = start(&gw, false, None);
    let (mut second, other) = start(&gw, false, None);
    for (stream, id) in [(&mut first, &hello), (&mut second, &other)] {
        assert_eq!(
            control(&gw, id, json!({"attach":[selector(A,1)]})).status,
            200
        );
        assert_eq!(wire(stream)["type"], "session.attached");
        assert_eq!(wire(stream)["type"], "session.detail");
    }
    let raw = format!("/v1/events?sids={A}:0");
    let mut raw_live = open(ready(gw.handle(get(&raw, &[]))));
    assert_eq!(wire(&mut raw_live)["type"], "subscription.ready");
    let result = json!({"view_id":"v1","view":{"title":"Activity","nodes":[]},"reason":"completed","is_completed":true,"is_from_human":false});
    let closed = publish(
        &gw,
        A,
        Kind::ViewClose,
        json!({"kind":"live","view_id":"v1","result":result}),
        true,
    );
    let untouched = publish(
        &gw,
        A,
        Kind::ViewClose,
        json!({"kind":"input","view_id":"v1","result":{"reason":"submitted"}}),
        true,
    );
    let check = |frame: &Value| {
        assert_eq!(frame["seq"], closed);
        assert_eq!(frame["type"], "view.close");
        assert_eq!(frame["result"]["reason"], "completed");
        assert!(frame["result"].get("view").is_none());
    };
    for stream in [&mut first, &mut second, &mut raw_live] {
        check(&wire(stream));
        let event = wire(stream);
        assert_eq!(event["seq"], untouched);
        assert_eq!(event["result"], json!({"reason":"submitted"}));
    }
    let mut raw_replay = open(ready(gw.handle(get(&raw, &[]))));
    assert_eq!(wire(&mut raw_replay)["type"], "subscription.ready");
    check(&wire(&mut raw_replay));
    assert_eq!(
        control(
            &gw,
            &hello,
            json!({"attach":[{"session_id":A,"attach_id":2,"after":0,"epoch":hello["epoch"]}]})
        )
        .status,
        200
    );
    let snapshot = wire(&mut first);
    assert_eq!(snapshot["reset"], false);
    check(&snapshot["missed"][0]);
    assert_eq!(
        gw.events().raw_since(A, 0, 0).unwrap().events[0]["result"],
        result
    );
}

#[test]
fn live_close_with_artifact_keeps_explicit_null_on_all_sockets() {
    let gw = Gateway::with_services(
        Config {
            token: "test-token".into(),
            ..Default::default()
        },
        Ports {
            clock: Arc::new(ManualClock::new(10_000)),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Readiness::Ready,
        vis_gateway_core::services::Services {
            store: Arc::new(Sessions),
            ..Default::default()
        },
    );
    gw.events().ensure_session(A, 0);
    let post = |path: &str, body: Value, client: Option<&str>, status| {
        let mut req = Request::new("POST", path).with_body(serde_json::to_vec(&body).unwrap());
        req.headers.insert("x-vis-protocol", "26");
        req.headers.insert("authorization", "Bearer test-token");
        if let Some(client) = client {
            req.headers.insert("x-vis-client-id", client);
        }
        let response = ready(gw.handle(req));
        let actual = response.status;
        let value = json_body(response);
        assert_eq!(actual, status, "{value}");
        value
    };
    let lease = post("/v1/clients", json!({"name":"views-test"}), None, 200);
    let client = lease["client_id"].as_str().unwrap();
    let (mut attached, hello) = start(&gw, false, None);
    assert_eq!(
        control(&gw, &hello, json!({"attach":[selector(A,1)]})).status,
        200
    );
    assert_eq!(wire(&mut attached)["type"], "session.attached");
    assert_eq!(wire(&mut attached)["type"], "session.detail");
    let raw = format!("/v1/events?sids={A}:0");
    let mut raw_live = open(ready(gw.handle(get(&raw, &[]))));
    assert_eq!(wire(&mut raw_live)["type"], "subscription.ready");

    let live = format!("/v1/sessions/{A}/views/live");
    let opened = post(
        &live,
        json!({"title":"Activity","nodes":load_fixture("view")["live"]["nodes"]}),
        Some(client),
        200,
    );
    let id = opened["view_id"].as_str().unwrap();
    let artifact = "8e4bd5e7-6408-4a14-8dc6-7dc5e5649408";
    let receipt = post(
        &format!("{live}/{id}/close"),
        json!({"reason":"completed","artifact_id":artifact}),
        Some(client),
        200,
    );
    assert!(receipt["result"]["view"].is_object());
    let mut raw_replay = open(ready(gw.handle(get(&raw, &[]))));
    assert_eq!(wire(&mut raw_replay)["type"], "subscription.ready");
    for stream in [&mut attached, &mut raw_live, &mut raw_replay] {
        assert_eq!(wire(stream)["type"], "view.open");
        let close = wire(stream);
        assert_schema("gateway", "session_event", &close);
        assert_eq!(close["type"], "view.close");
        assert_eq!(close["view_id"], id);
        assert_eq!(close["result"]["artifact_id"], artifact);
        assert!(close["result"].get("view").is_none());
        assert_eq!(close.get("record_turn_id"), Some(&Value::Null));
    }
}

#[test]
fn stale_lease_ends_attach_before_ready() {
    let (gw, _) = setup();
    let retired = "expired-client";
    let response = ready(gw.handle(get("/v1/attach", &[("x-vis-client-id", retired)])));
    assert_eq!(
        response.headers.get("x-vis-client-lease-unknown"),
        Some(retired)
    );
    assert_eq!(response.status, 200);
    assert_eq!(
        response.headers.get("content-type"),
        Some("text/event-stream")
    );
    assert!(matches!(response.body, Body::Empty));
    assert_eq!(gw.events().activity_counts().0, 0);
}

#[test]
fn attach_accepts_integer_values_spelled_with_a_decimal() {
    let (gw, _) = setup();
    gw.events().ensure_session(A, 0);
    let (mut stream, hello) = start(&gw, false, None);
    let body = |id: &str| {
        format!(
            r#"{{"attach":[{{"session_id":"{A}","attach_id":{id},"after":-0.0,"epoch":"{}"}}]}}"#,
            hello["epoch"].as_str().unwrap()
        )
        .into_bytes()
    };
    for id in ["3.5", "9007199254740992.0"] {
        assert_eq!(control_bytes(&gw, &hello, body(id), None).status, 400);
    }
    for (id, expected) in [
        ("3.0", 3),
        ("9007199254740991e0", vis_events::ATTACH_MAX_WIRE_INTEGER),
    ] {
        let result = control_bytes(&gw, &hello, body(id), None);
        assert_eq!(result.status, 200);
        assert_eq!(
            json_body(result)["attached"],
            json!([selector(A, expected)])
        );
        assert_eq!(wire(&mut stream)["reset"], false);
        assert_eq!(wire(&mut stream)["type"], "session.detail");
    }
}

#[test]
fn a_steps_read_joins_the_stored_steps_with_the_newer_live_step() {
    #[derive(Debug)]
    struct Steps(Vec<Step>);
    impl Store for Steps {
        fn turn_steps(&self, _: String, turn: String) -> StoreFuture<'_, Option<Vec<Step>>> {
            Box::pin(async move { Ok((turn == TURN).then(|| self.0.clone())) })
        }
    }
    let step = |position: u64, revision: u64, status: &str| {
        json!({"id":format!("{TURN}:{position}"),"position":position,"revision":revision,
            "status":status,"blocks":[]})
    };
    let (gw, _) = setup_with(vis_gateway_core::services::Services {
        store: Arc::new(Steps(
            [step(1, 4, "done"), step(2, 1, "running")]
                .map(|step| Step::deserialize(step).unwrap())
                .into(),
        )),
        ..Default::default()
    });
    let read = |turn: &str, query: &str| {
        let path = format!("/v1/sessions/{A}/turns/{turn}/steps{query}");
        let response = ready(gw.handle(get(&path, &[])));
        (response.status, json_body(response))
    };
    let (status, saved) = read(TURN, "");
    assert_eq!(status, 200);
    vis_testkit::assert_schema("gateway", "turn_steps", &saved);
    assert_eq!(
        saved["steps"],
        json!([step(1, 4, "done"), step(2, 1, "running")])
    );

    publish(&gw, A, Kind::TurnStarted, json!({"turn_id":TURN}), true);
    publish(
        &gw,
        A,
        Kind::StepUpdated,
        json!({"turn_id":TURN,"step":step(2, 1, "running")}),
        true,
    );
    publish(
        &gw,
        A,
        Kind::StepText,
        json!({"turn_id":TURN,"step_id":format!("{TURN}:2"),"base_revision":1,"revision":2,
            "field":"thinking","offset":0,"text":"Look."}),
        true,
    );
    let mut live = step(2, 2, "running");
    live["thinking"] = json!("Look.");
    let (_, whole) = read(TURN, "");
    vis_testkit::assert_schema("gateway", "turn_steps", &whole);
    assert_eq!(whole["steps"], json!([step(1, 4, "done"), live]));
    let (_, one) = read(TURN, "?positions=2");
    assert_eq!(one["steps"], json!([live]));
    assert_eq!(one["revisions"], whole["revisions"]);
    assert_eq!(one["revisions"][1]["revision"], 2);
    // A next step that is not stored yet is there too.
    publish(
        &gw,
        A,
        Kind::StepUpdated,
        json!({"turn_id":TURN,"step":step(3, 1, "running")}),
        true,
    );
    let (_, next) = read(TURN, "?positions=3");
    assert_eq!(next["steps"], json!([step(3, 1, "running")]));
    assert_eq!(read(TURN, "?positions=0").0, 400);
    assert_eq!(read(B, "").0, 404);
}
