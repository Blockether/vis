use futures_core::Stream;
use serde_json::{Value, json};
use std::{
    future::Future,
    pin::Pin,
    rc::Rc,
    task::{Context, Poll, Waker},
};
use vis_codec::sse::{self, Decoder, Item};
use vis_core::{
    Body, Config, Gateway, Ports, Request, Response,
    ports::Readiness,
    testing::{CountedIds, InlineSpawner, ManualClock, ready},
};
use vis_events::{Fields, Kind};
use vis_testkit::{assert_schema, load_fixture};

const A: &str = "00000000-0000-0000-0000-000000000001";
const B: &str = "00000000-0000-0000-0000-000000000002";

fn setup() -> (Gateway, Rc<ManualClock>) {
    setup_with(vis_core::services::Services::default())
}

fn setup_with(services: vis_core::services::Services) -> (Gateway, Rc<ManualClock>) {
    let clock = Rc::new(ManualClock::new(10_000));
    let gw = Gateway::with_services(
        Config::default(),
        Ports {
            clock: clock.clone(),
            random: Rc::new(CountedIds::default()),
            spawner: Rc::new(InlineSpawner),
        },
        Readiness::Ready,
        services,
    );
    (gw, clock)
}

fn get(target: &str, headers: &[(&str, &str)]) -> Request {
    let mut request = Request::new("GET", target);
    request.headers.insert("x-vis-protocol", "23");
    for (name, value) in headers {
        request.headers.insert(name, *value);
    }
    request
}

fn open(response: Response) -> Pin<Box<dyn Stream<Item = Vec<u8>>>> {
    assert_eq!(response.status, 200);
    assert_eq!(
        response.headers.get("content-type"),
        Some("text/event-stream")
    );
    assert_eq!(
        response.headers.get("cache-control"),
        Some("no-cache, no-transform")
    );
    assert_eq!(response.headers.get("x-accel-buffering"), Some("no"));
    let Body::Stream(stream) = response.body else {
        panic!("expected a stream")
    };
    stream
}

fn poll(stream: &mut Pin<Box<dyn Stream<Item = Vec<u8>>>>) -> Poll<Option<Vec<u8>>> {
    stream
        .as_mut()
        .poll_next(&mut Context::from_waker(Waker::noop()))
}

fn bytes(stream: &mut Pin<Box<dyn Stream<Item = Vec<u8>>>>) -> Vec<u8> {
    let Poll::Ready(Some(frame)) = poll(stream) else {
        panic!("expected a frame")
    };
    frame
}

fn frame(stream: &mut Pin<Box<dyn Stream<Item = Vec<u8>>>>) -> (String, Value) {
    let mut frames = Decoder::default().push(&bytes(stream)).unwrap();
    assert_eq!(frames.len(), 1);
    let Item::Event(frame) = frames.pop().unwrap() else {
        panic!("expected an SSE event")
    };
    let wire: Value = serde_json::from_str(&frame.data).unwrap();
    assert_eq!(frame.event, wire["type"]);
    if wire["scope"] != "fleet" {
        let def = if wire["type"] == "subscription.ready" {
            "subscription_ready"
        } else {
            "session_event"
        };
        assert_schema("gateway.json", def, &wire);
    }
    (frame.id, wire)
}

fn json_body(response: Response) -> Value {
    let Body::Bytes(bytes) = response.body else {
        panic!("expected JSON")
    };
    serde_json::from_slice(&bytes).unwrap()
}

fn emit(gw: &Gateway, sid: &str) {
    gw.events()
        .publish(
            Kind::SessionTitleUpdated,
            sid,
            10_000,
            json!({"title":"Ready"}).as_object().unwrap().clone(),
            true,
        )
        .unwrap();
}

#[test]
fn releasing_a_client_closes_only_its_event_streams() {
    let (gw, _) = setup();
    let mut request = Request::new("POST", "/v1/clients");
    request.headers.insert("x-vis-protocol", "23");
    let lease = json_body(ready(gw.handle(request)));
    let id = lease["client_id"].as_str().unwrap();
    let mut owned = open(ready(
        gw.handle(get("/v1/events?scope=fleet", &[("x-vis-client-id", id)])),
    ));
    let mut anonymous = open(ready(gw.handle(get("/v1/events?scope=fleet", &[]))));
    frame(&mut owned);
    frame(&mut anonymous);
    assert!(poll(&mut owned).is_pending());
    let mut request = Request::new("DELETE", &format!("/v1/clients/{id}"));
    request.headers.insert("x-vis-protocol", "23");
    assert_eq!(ready(gw.handle(request)).status, 200);
    assert_eq!(poll(&mut owned), Poll::Ready(None));
    assert!(poll(&mut anonymous).is_pending());
}

#[test]
fn last_event_id_resumes_one_session_but_not_a_mux() {
    let (gw, _) = setup();
    for sid in [A, B] {
        emit(&gw, sid);
        emit(&gw, sid);
    }
    let mut one = open(ready(gw.handle(get(
        &format!("/v1/events?sids={A}:0,{A}:0"),
        &[("Last-Event-ID", " 1 ")],
    ))));
    let (id, ready) = frame(&mut one);
    assert_eq!(id, "1");
    assert_eq!(ready["cursor"], 1);
    assert_eq!(frame(&mut one).0, "2");
    assert!(poll(&mut one).is_pending());

    let mut both = open(vis_core::testing::ready(gw.handle(get(
        &format!("/v1/events?sids={A}:1,invalid,{B}:0&scope=both"),
        &[("Last-Event-ID", "2")],
    ))));
    for (sid, id) in [(A, "1"), (A, "2"), (B, "0"), (B, "1"), (B, "2")] {
        let (got, data) = frame(&mut both);
        assert_eq!((got.as_str(), data["session_id"].as_str()), (id, Some(sid)));
    }
    let (id, ready) = frame(&mut both);
    assert!(id.is_empty());
    assert_eq!(ready["scope"], "fleet");
    assert_schema(
        "gateway.json",
        "session_status_payload",
        &json!({"is_live":false,"is_awaiting_input":false,"awaiting_input_count":0,"current_turn_id":null}),
    );
    gw.events()
        .publish_fleet(Kind::SessionDeleted, Some(B), 10_000, Fields::new())
        .unwrap();
    assert_eq!(frame(&mut both).0, "");
    assert!(poll(&mut both).is_pending());
}

#[test]
fn ahead_cursor_gets_ready_and_reset_then_live_and_heartbeat() {
    let (gw, clock) = setup();
    emit(&gw, A);
    let mut stream = open(ready(
        gw.handle(get(&format!("/v1/events?sids={A}:50"), &[])),
    ));
    assert_eq!(frame(&mut stream).1["cursor"], 1);
    let (id, gap) = frame(&mut stream);
    assert_eq!(id, "1");
    assert_eq!(gap["cursor"], 1);
    assert_eq!(gap["event_type"], "replay");
    assert_eq!(gap["reason"], "replay_unavailable");
    assert!(poll(&mut stream).is_pending());
    clock.advance(sse::HEARTBEAT_MS - 1);
    assert!(poll(&mut stream).is_pending());
    clock.advance(1);
    assert_eq!(bytes(&mut stream), b": ping\n\n");
    emit(&gw, A);
    assert_eq!(frame(&mut stream).0, "2");
}

#[test]
fn json_repair_reports_gap_and_snapshot_takes_precedence() {
    let (gw, _) = setup();
    gw.events().ensure_session(A, 0);
    let path = format!("/v1/sessions/{A}/events-since");
    let empty = json_body(ready(gw.handle(get(&path, &[]))));
    assert_schema("gateway.json", "session_events", &empty);
    assert_eq!(
        empty["events"],
        load_fixture("gateway-answers")["answers"]["GET /v1/sessions/:sid/events-since"]["events"]
    );
    emit(&gw, A);
    let gap = json_body(ready(
        gw.handle(get(&format!("{path}?cursor=0"), &[("Last-Event-ID", "9")])),
    ));
    assert_schema("gateway.json", "session_events", &gap);
    assert_eq!(gap["cursor"], 1);
    assert_eq!(gap["events"][0]["cursor"], 1);
    let snapshot = json_body(ready(
        gw.handle(get(&format!("{path}?snapshot=true&tasks=true"), &[])),
    ));
    assert_schema("gateway.json", "session_events", &snapshot);
    assert_eq!(snapshot["events"][0]["tasks_seq"], 1);
    assert_eq!(snapshot["events"][0]["cursor"], 1);
    assert_eq!(snapshot["events"][0]["audit_after_ms"], 300_000);
    let task_gap = json_body(ready(
        gw.handle(get(&format!("{path}?tasks=true&cursor=9"), &[])),
    ));
    assert_schema("gateway.json", "session_events", &task_gap);
    assert_eq!(task_gap["events"][0]["tasks"], json!([]));
}

#[test]
fn fleet_missing_session_and_seq_match_recorded_answers() {
    let fixtures: Value =
        serde_json::from_str(include_str!("../../../../tests/golden/m1.json")).unwrap();
    let answers = fixtures["exchanges"].as_array().unwrap();
    let recorded = |path: &str, query: &str| {
        answers
            .iter()
            .find(|x| {
                x["request"]["path"] == path
                    && x["request"]["query"]
                        .as_str()
                        .unwrap_or_default()
                        .starts_with(query)
            })
            .unwrap()
    };
    let (gw, _) = setup();
    let seq = json_body(ready(gw.handle(get(&format!("/v1/sessions/{A}/seq"), &[]))));
    assert_schema("gateway.json", "session_seq", &seq);
    assert_eq!(
        seq,
        recorded("/v1/sessions/${session}/seq", "")["response"]["body"]["json"]
    );
    for (query, expected) in [
        (format!("sids={A}:0"), "sids="),
        ("scope=fleet".into(), "scope=fleet"),
    ] {
        let mut stream = open(ready(gw.handle(get(&format!("/v1/events?{query}"), &[]))));
        let raw = String::from_utf8(bytes(&mut stream)).unwrap();
        let fields: Vec<_> = raw
            .lines()
            .take_while(|line| !line.starts_with("data:"))
            .collect();
        let data = raw
            .lines()
            .find_map(|line| line.strip_prefix("data: "))
            .unwrap();
        let mut data: Value = serde_json::from_str(data).unwrap();
        data["ts"] = json!("<timestamp-ms>");
        if data.get("session_id").is_some() {
            data["session_id"] = json!("<uuid-4>");
        }
        let golden = &recorded("/v1/events", expected)["response"]["body"]["sse"][0];
        assert_eq!(json!(fields), golden["fields"]);
        assert_eq!(data, golden["data"]["json"]);
    }
}

#[test]
fn missing_event_resources_report_public_errors() {
    let (gw, _) = setup();
    let response = ready(gw.handle(get(&format!("/v1/sessions/{A}/events-since"), &[])));
    assert_eq!(response.status, 404);
    let body = json_body(response);
    assert_schema("gateway.json", "error_response", &body);
    assert_eq!(body["error"]["type"], "session-not-found");
    assert_eq!(body["error"]["is_public"], true);

    let path = format!("/v1/events/subscriptions/{B}");
    let response = ready(gw.handle(get(&path, &[])));
    assert_eq!(response.status, 403);
    assert_eq!(json_body(response)["error"]["type"], "permission-denied");

    let mut register = Request::new("POST", "/v1/clients")
        .owned_stdio()
        .with_body(br#"{"name":"sdk"}"#.to_vec());
    register.headers.insert("x-vis-protocol", "23");
    let response = ready(gw.handle(register));
    assert_eq!(response.status, 200);
    let lease = json_body(response);
    let client_id = lease["client_id"].as_str().unwrap();
    for method in ["GET", "DELETE"] {
        let mut request = Request::new(method, &path);
        request.headers.insert("x-vis-protocol", "23");
        request.headers.insert("x-vis-client-id", client_id);
        let response = ready(gw.handle(request));
        assert_eq!(response.status, 404);
        let body = json_body(response);
        assert_schema("gateway.json", "error_response", &body);
        assert_eq!(body["error"]["type"], "subscription-not-found");
        assert_eq!(
            body["error"]["message"],
            "No such subscription for this caller."
        );
        assert_eq!(body["error"]["is_public"], true);
    }
}

#[test]
fn gzip_flushes_ready_and_live_frames_without_waiting_for_close() {
    let (gw, _) = setup();
    gw.events().ensure_session(A, 0);
    let path = format!("/v1/events?sids={A}");
    let request = get(&path, &[("Accept-Encoding", "gzip"), ("CF-Ray", "example")]);
    let resp = ready(gw.handle(request));
    assert_eq!(resp.headers.get("content-encoding"), Some("gzip"));
    let mut stream = open(resp);
    let pad = bytes(&mut stream);
    assert!(pad.len() >= 8192);
    assert_eq!(&pad[..2], &[31, 139]);
    let mut inflate =
        miniz_oxide::inflate::stream::InflateState::new_boxed(miniz_oxide::DataFormat::Raw);
    let mut received = [0; 32_768];
    let mut yield_chunk = |compressed: &[u8]| {
        let result = miniz_oxide::inflate::stream::inflate(
            &mut inflate,
            compressed,
            &mut received,
            miniz_oxide::MZFlush::None,
        );
        assert!(result.status.is_ok());
        assert_eq!(result.bytes_consumed, compressed.len());
        String::from_utf8(received[..result.bytes_written].to_vec()).unwrap()
    };
    assert!(yield_chunk(&pad[10..]).starts_with(": "));
    assert!(yield_chunk(&bytes(&mut stream)).contains("event: subscription.ready\n"));
    assert!(poll(&mut stream).is_pending());
    emit(&gw, A);
    assert!(yield_chunk(&bytes(&mut stream)).contains("event: session.title_updated\n"));
    let plain = ready(gw.handle(get(&path, &[("Accept-Encoding", "gzip;q=0.000")])));
    assert_eq!(plain.headers.get("content-encoding"), None);
}

#[derive(Debug, Default)]
struct Producers {
    reader: Rc<TestView>,
}

#[derive(Default)]
struct ProducerEvents {
    hub: vis_events::Hub,
    source: Rc<Producers>,
}

impl vis_core::services::Events for ProducerEvents {
    fn hub(&self) -> &vis_events::Hub {
        &self.hub
    }

    fn sources(&self) -> Option<Rc<dyn vis_core::events::Sources>> {
        Some(self.source.clone())
    }
}

fn producer_gateway(source: Rc<Producers>) -> Gateway {
    setup_with(vis_core::services::Services {
        events: Rc::new(ProducerEvents {
            source,
            ..ProducerEvents::default()
        }),
        ..vis_core::services::Services::default()
    })
    .0
}

#[derive(Debug, Default)]
struct TestView(std::cell::RefCell<Vec<(u64, u64, bool)>>);

impl vis_core::events::ViewReader for TestView {
    fn read(
        &self,
        after: u64,
        timeout_ms: u64,
        public_only: bool,
    ) -> vis_core::ports::LocalBoxFuture<'_, Result<Value, vis_core::ApiError>> {
        self.0.borrow_mut().push((after, timeout_ms, public_only));
        Box::pin(async move {
            Ok(json!({
                "events": [{"type":"submit", "seq":after + 1, "at":10_000}],
                "cursor":after + 1, "seq":after + 1, "is_open":false,
                "internal_field":"not public"
            }))
        })
    }
}

impl vis_core::events::Sources for Producers {
    fn topic<'a>(
        &'a self,
        _: &'a Request,
    ) -> vis_core::ports::LocalBoxFuture<'a, Result<vis_core::events::ByteStream, vis_core::ApiError>>
    {
        unreachable!()
    }

    fn sdk<'a>(
        &'a self,
        _: &'a Request,
        _: vis_core::Params<'a>,
    ) -> vis_core::ports::LocalBoxFuture<'a, Result<Response, vis_core::ApiError>> {
        unreachable!()
    }

    fn view<'a>(
        &'a self,
        _: &'a Request,
        _: Option<&'a str>,
        _: &'a str,
    ) -> vis_core::ports::LocalBoxFuture<
        'a,
        Result<Rc<dyn vis_core::events::ViewReader>, vis_core::ApiError>,
    > {
        Box::pin(async move { Ok(self.reader.clone() as Rc<dyn vis_core::events::ViewReader>) })
    }

    fn job<'a>(
        &'a self,
        kind: vis_events::JobKind,
        id: &'a str,
    ) -> vis_core::ports::LocalBoxFuture<
        'a,
        Result<Option<vis_core::events::JobWatch>, vis_core::ApiError>,
    > {
        use vis_core::events::{JobWatch, ValueStream};
        Box::pin(async move {
            if kind != vis_events::JobKind::Voice {
                return Ok(None);
            }
            struct Updates(Option<Value>);
            impl Stream for Updates {
                type Item = Value;
                fn poll_next(mut self: Pin<&mut Self>, _: &mut Context<'_>) -> Poll<Option<Value>> {
                    Poll::Ready(self.0.take())
                }
            }
            Ok(Some(JobWatch {
                current: Some(json!({"id":id, "is_done":false, "phase":"running"})),
                updates: Box::pin(Updates(Some(
                    json!({"id":id, "is_done":true, "phase":"completed"}),
                ))) as ValueStream,
            }))
        })
    }
}

fn producer_frame(stream: &mut Pin<Box<dyn Stream<Item = Vec<u8>>>>, name: &str) -> Value {
    let mut frames = Decoder::default().push(&bytes(stream)).unwrap();
    assert_eq!(frames.len(), 1);
    let Item::Event(frame) = frames.pop().unwrap() else {
        panic!("expected a producer frame")
    };
    assert_eq!(frame.event, name);
    assert!(frame.id.is_empty());
    serde_json::from_str(&frame.data).unwrap()
}

#[test]
fn view_json_bounds_wait_and_sse_closes_after_last_event() {
    let source = Rc::new(Producers::default());
    let gw = producer_gateway(source.clone());
    let path = "/v1/apps/app/events";
    let response = ready(gw.handle(get(
        &format!("{path}?after=3&wait_ms=31000&include_validations=true"),
        &[],
    )));
    assert_eq!(response.status, 200);
    let page = json_body(response);
    assert_schema("gateway.json", "sdk_view_events", &page);
    assert_eq!(page["cursor"], 4);
    assert_eq!(&*source.reader.0.borrow(), &[(3, 30_000, false)]);
    for wait in ["-1", "bad", ""] {
        assert_eq!(
            ready(gw.handle(get(&format!("{path}?wait_ms={wait}"), &[]))).status,
            400
        );
    }
    let mut stream = open(ready(gw.handle(get(
        &format!("{path}?after=4&wait_ms=bad"),
        &[(
            "Accept",
            "application/json, text/event-stream; charset=utf-8",
        )],
    ))));
    let event = producer_frame(&mut stream, "view.event");
    assert_schema("gateway.json", "sdk_view_event", &event);
    assert_eq!(event["seq"], 5);
    assert_eq!(poll(&mut stream), Poll::Ready(None));
    assert_eq!(
        &*source.reader.0.borrow(),
        &[(3, 30_000, false), (4, sse::HEARTBEAT_MS, true)]
    );
}

#[test]
fn voice_stream_sends_current_and_terminal_snapshots() {
    let gw = producer_gateway(Rc::new(Producers::default()));
    let mut stream = open(ready(gw.handle(get("/v1/voice/jobs/job/events", &[]))));
    for done in [false, true] {
        let event = producer_frame(&mut stream, "voice.job");
        assert_schema("gateway.json", "job_event_payload", &event);
        assert_eq!(event["id"], "job");
        assert_eq!(event["is_done"], done);
    }
    assert_eq!(poll(&mut stream), Poll::Ready(None));
    assert_eq!(
        ready(gw.handle(get("/v1/speech/jobs/job/events", &[]))).status,
        404
    );
}

#[test]
fn sdk_topic_stream_shares_the_lease_bus_with_publish() {
    ready(async {
        let (g, _) = setup();
        async fn post(g: &Gateway, path: &str, lease: Option<&str>, body: Value) -> Response {
            let mut r = Request::new("POST", path).with_body(serde_json::to_vec(&body).unwrap());
            if path == "/v1/clients" {
                r = r.owned_stdio();
            }
            r.headers.insert("x-vis-protocol", "23");
            r.headers.insert("content-type", "application/json");
            if let Some(id) = lease {
                r.headers.insert("x-vis-client-id", id);
            }
            g.handle(r).await
        }
        let register = |name| {
            post(
                &g,
                "/v1/clients",
                None,
                json!({"kind":"sdk-fixture","name":name}),
            )
        };
        let a = json_body(register("first").await)["client_id"]
            .as_str()
            .unwrap()
            .to_owned();
        let b = json_body(register("second").await)["client_id"]
            .as_str()
            .unwrap()
            .to_owned();
        let path = "/v1/events?topic=board.*&scope=global";
        assert_eq!(g.handle(get(path, &[])).await.status, 403);
        let headers = [("x-vis-client-id", a.as_str())];
        let mut stream = open(g.handle(get(path, &headers)).await);
        assert_eq!(bytes(&mut stream), b": ready\n\n");
        assert!(poll(&mut stream).is_pending());
        let publish = |lease| {
            post(
                &g,
                "/v1/events",
                Some(lease),
                json!({
                    "topic":"board.updated", "scope":"global", "data":{"n":42}
                }),
            )
        };
        assert_eq!(json_body(publish(&b).await)["delivered"], 0);
        assert_eq!(json_body(publish(&a).await)["delivered"], 1);
        let mut frames = Decoder::default().push(&bytes(&mut stream)).unwrap();
        let Some(Item::Event(frame)) = frames.pop() else {
            panic!("expected a signal");
        };
        assert_eq!(frame.event, "signal");
        let wire: Value = serde_json::from_str(&frame.data).unwrap();
        assert_schema("gateway", "bus_signal", &wire);
        assert_eq!(wire["data"]["n"], 42);
        drop(stream);
        assert_eq!(json_body(publish(&a).await)["delivered"], 0);
        let mut stream = open(g.handle(get(path, &headers)).await);
        bytes(&mut stream);
        g.release_lease_resources(vec![a]).await;
        assert_eq!(poll(&mut stream), Poll::Ready(None));
    });
}

#[test]
fn sdk_subscriptions_are_lease_scoped() {
    ready(async {
        let (g, _) = setup();
        async fn sdk(
            g: &Gateway,
            method: &str,
            path: &str,
            lease: Option<&str>,
            body: Value,
        ) -> Response {
            let mut r = Request::new(method, path)
                .owned_stdio()
                .with_body(serde_json::to_vec(&body).unwrap());
            r.headers.insert("x-vis-protocol", "23");
            if let Some(id) = lease {
                r.headers.insert("x-vis-client-id", id);
            }
            g.handle(r).await
        }
        let register = |name| {
            sdk(
                &g,
                "POST",
                "/v1/clients",
                None,
                json!({"kind":"sdk-fixture","name":name}),
            )
        };
        let a = json_body(register("first").await)["client_id"]
            .as_str()
            .unwrap()
            .to_owned();
        let b = json_body(register("second").await)["client_id"]
            .as_str()
            .unwrap()
            .to_owned();
        const SUBS: &str = "/v1/events/subscriptions";
        let r = sdk(&g, "POST", SUBS, Some(&a), json!({"topic":"board.#"})).await;
        assert_eq!(r.status, 201);
        let id = json_body(r);
        assert_schema("gateway", "sdk_subscription_created", &id);
        let target = format!("{SUBS}/{}", id["subscription_id"].as_str().unwrap());
        assert_eq!(
            sdk(&g, "GET", &target, Some(&b), Value::Null).await.status,
            404
        );
        let event = json!({"topic":"board","scope":"global","data":{"n":42}});
        for (lease, n) in [(&b, 0), (&a, 1)] {
            let r = sdk(&g, "POST", "/v1/events", Some(lease), event.clone()).await;
            assert_eq!(r.status, 200);
            let body = json_body(r);
            assert_schema("gateway", "sdk_event_receipt", &body);
            assert_eq!(body["delivered"], n);
        }
        let body = json_body(sdk(&g, "GET", &target, Some(&a), Value::Null).await);
        assert_schema("gateway", "sdk_subscription_page", &body);
        assert_eq!(body["events"][0]["data"]["n"], 42);
        assert_eq!(
            sdk(&g, "DELETE", &target, Some(&a), Value::Null)
                .await
                .status,
            200
        );
        assert_eq!(
            sdk(&g, "GET", &target, Some(&a), Value::Null).await.status,
            404
        );
    });
}

fn signal_owner<'a>(
    who: (&'a str, &'a str, Option<&'a str>, Option<&'a str>),
) -> vis_core::events::ExtensionSignalOwner<'a> {
    let (name, peer, call, session) = who;
    vis_core::events::ExtensionSignalOwner {
        name,
        peer,
        session,
        call,
        closed: None,
    }
}

fn extension_signal(
    gateway: &Gateway,
    who: (&str, &str, Option<&str>, Option<&str>),
    payload: Value,
) -> Result<Value, vis_core::ApiError> {
    let publish = payload.get("topic").is_some();
    let result = ready(gateway.extension_signal(signal_owner(who), publish, payload.clone()));
    if let Ok(result) = &result {
        let def = if publish {
            "bus-publish_service"
        } else {
            "bus-subscribe_service"
        };
        assert_schema(
            "extension-host",
            def,
            &json!({"payload": payload, "result": result}),
        );
    }
    result
}

#[test]
fn extension_signal_checks_peer_session_call_and_owner() {
    let (gateway, _) = setup();
    let owned = ("example", "peer-a", Some("call-a"), Some(A));
    let legacy = ("example", "peer-b", None, Some(A));
    let foreign = ("other", "peer-c", None, Some(A));
    let other_session = ("example", "peer-d", None, Some(B));
    let open = || json!({"op":"open","pattern":"tool.*"});
    let id = extension_signal(&gateway, owned, open()).unwrap()["id"].clone();
    let old_id = extension_signal(&gateway, legacy, open()).unwrap()["id"].clone();
    extension_signal(&gateway, foreign, open()).unwrap();
    extension_signal(&gateway, other_session, open()).unwrap();
    let poll = || json!({"op":"poll","id":id});
    let close = || json!({"op":"close","id":id});
    for wrong in [
        legacy,
        foreign,
        ("other", "peer-a", Some("call-a"), Some(A)),
        ("example", "peer-a", Some("call-a"), Some(B)),
        ("example", "peer-a", Some("call-b"), Some(A)),
        ("example", "peer-a", None, Some(A)),
    ] {
        for body in [poll(), close()] {
            let error = extension_signal(&gateway, wrong, body).unwrap_err();
            assert_eq!(
                error.envelope()["error"]["message"],
                "This worker and call do not own that subscription in this session."
            );
        }
    }
    let send = |scope| json!({"topic":"tool.signal","data":[1,null],"scope":scope});
    assert_eq!(
        extension_signal(&gateway, owned, send("session")).unwrap()["delivered"],
        2
    );
    assert_eq!(
        extension_signal(&gateway, owned, send("global")).unwrap()["delivered"],
        3
    );
    for scope in ["session", "global"] {
        let signal = extension_signal(&gateway, owned, poll()).unwrap()["signal"].clone();
        assert_eq!(signal["data"], json!([1, null]));
        assert_eq!(signal["scope"], scope);
    }
    assert_eq!(
        extension_signal(&gateway, owned, poll()).unwrap()["signal"],
        Value::Null
    );
    let reserved = json!({"topic":"vis.automation.changed","data":{},"scope":"global"});
    assert!(extension_signal(&gateway, owned, reserved).is_err());
    let system = extension_signal(
        &gateway,
        owned,
        json!({"op":"open","pattern":"vis.automation.*"}),
    )
    .unwrap()["id"]
        .clone();
    gateway.publish_automation_signal("vis.automation.changed", json!({}));
    let signal = extension_signal(&gateway, owned, json!({"op":"poll","id":system})).unwrap();
    assert_eq!(signal["signal"]["topic"], "vis.automation.changed");
    assert_eq!(
        extension_signal(&gateway, owned, close()).unwrap()["is_closed"],
        true
    );
    assert!(extension_signal(&gateway, owned, poll()).is_err());
    gateway.close_extension_signals("peer-b", Some("later-call"));
    assert!(extension_signal(&gateway, legacy, json!({"op":"poll","id":old_id})).is_ok());
    gateway.close_extension_signals("peer-b", None);
    assert!(extension_signal(&gateway, legacy, json!({"op":"poll","id":old_id})).is_err());
    assert!(extension_signal(&gateway, owned, json!({"op":"poll","id":system})).is_ok());
    gateway.close_extension_signals("peer-a", Some("call-a"));
    assert!(extension_signal(&gateway, owned, json!({"op":"poll","id":system})).is_err());
}

#[test]
fn extension_call_close_wakes_its_pending_poll_and_frees_the_cap() {
    let (gateway, _) = setup();
    let owner = ("example", "peer", Some("call"), None);
    let open = || json!({"op":"open","pattern":"task.#"});
    let last = (0..64)
        .map(|_| ready(gateway.extension_signal(signal_owner(owner), false, open())).unwrap())
        .last()
        .unwrap();
    assert!(extension_signal(&gateway, owner, open()).is_err());
    let mut pending = Box::pin(gateway.extension_signal(
        signal_owner(owner),
        false,
        json!({"op":"poll","id":last["id"],"wait_ms":60000}),
    ));
    assert!(
        pending
            .as_mut()
            .poll(&mut Context::from_waker(Waker::noop()))
            .is_pending()
    );
    gateway.close_extension_signals("peer", Some("call"));
    assert_eq!(ready(pending).unwrap()["signal"], Value::Null);
    assert!(extension_signal(&gateway, owner, open()).is_ok());
}

#[test]
fn a_closed_extension_call_stops_delivery_before_host_cleanup() {
    use std::sync::{
        Arc,
        atomic::{AtomicBool, Ordering},
    };
    let (gateway, _) = setup();
    let owner = ("example", "peer-a", Some("call-a"), None);
    let closed = Arc::new(AtomicBool::new(false));
    let receipt = ready(gateway.extension_signal(
        vis_core::events::ExtensionSignalOwner {
            closed: Some(Arc::downgrade(&closed)),
            ..signal_owner(owner)
        },
        false,
        json!({"op":"open","pattern":"tool.*"}),
    ))
    .unwrap();
    let sender = ("example", "peer-b", None, None);
    let data = || json!({"topic":"tool.signal","data":{},"scope":"global"});
    assert_eq!(
        extension_signal(&gateway, sender, data()).unwrap()["delivered"],
        1
    );
    closed.store(true, Ordering::Release);
    assert_eq!(
        extension_signal(&gateway, sender, data()).unwrap()["delivered"],
        0
    );
    assert!(extension_signal(&gateway, owner, json!({"op":"poll","id":receipt["id"]})).is_err());
}
