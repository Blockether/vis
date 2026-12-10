use super::*;
use crate::{
    Target,
    model::{MIN_CLIENT_PROTOCOL, MIN_GATEWAY_PROTOCOL, PROTOCOL},
};
use serde_json::json;
use std::path::PathBuf;
use tokio::{
    io::{AsyncReadExt, AsyncWriteExt},
    net::{TcpListener, TcpStream},
    task::JoinHandle,
};

const S1: &str = "5adc5b34-3731-47af-8284-f8e1de11c426";
const S2: &str = "a43e2fd6-ecf0-4202-8aca-dbfc0e447496";
fn watched(s: &str, token: u64) -> Watch {
    Watch {
        session: s.into(),
        token,
        floor: None,
    }
}
async fn accept(server: &TcpListener) -> (TcpStream, String, Value) {
    timeout(Duration::from_secs(8), async {
        let (mut socket, _) = server.accept().await.unwrap();
        let mut headers = Vec::new();
        while !headers.ends_with(b"\r\n\r\n") {
            headers.push(socket.read_u8().await.unwrap());
        }
        let headers = String::from_utf8(headers).unwrap();
        let length = headers
            .lines()
            .find_map(|line| {
                let (name, value) = line.split_once(':')?;
                name.eq_ignore_ascii_case("content-length")
                    .then(|| value.trim().parse::<usize>().unwrap())
            })
            .unwrap_or(0);
        let mut body = vec![0; length];
        socket.read_exact(&mut body).await.unwrap();
        (
            socket,
            headers,
            if length == 0 {
                Value::Null
            } else {
                serde_json::from_slice(&body).unwrap()
            },
        )
    })
    .await
    .expect("request")
}
async fn reply(mut socket: TcpStream, status: &str, data: Value) {
    let body = data.to_string();
    socket.write_all(format!("HTTP/1.1 {status}\r\nContent-Type: application/json\r\nContent-Length: {}\r\nConnection: close\r\n\r\n{body}",body.len()).as_bytes()).await.unwrap();
}
fn ok(plan: &Value) -> Value {
    let attached = plan["attach"]
        .as_array()
        .unwrap()
        .iter()
        .map(|a| json!({"session_id":a["session_id"],"attach_id":a["attach_id"]}))
        .collect::<Vec<_>>();
    json!({"attached":attached,"detached":plan["detach"],"missing":[]})
}
async fn frame(socket: &mut TcpStream, data: Value) {
    let record = format!("data: {data}\n\n");
    socket
        .write_all(format!("{:x}\r\n{record}\r\n", record.len()).as_bytes())
        .await
        .unwrap();
}
async fn open(server: &TcpListener, name: &str) -> TcpStream {
    let (mut socket, line, _) = accept(server).await;
    assert!(line.starts_with("GET /v1/attach?"), "{line}");
    socket.write_all(b"HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\nTransfer-Encoding: chunked\r\nConnection: close\r\n\r\n").await.unwrap();
    frame(&mut socket,json!({"type":"stream.ready","epoch":"same","stream_id":name,"server_time_ms":0,"max_sessions":32})).await;
    socket
}
async fn snapshot(socket: &mut TcpStream, id: &str, attach: u64, seq: u64, reset: bool) {
    let mut value = json!({"type":"session.attached","session_id":id,"attach_id":attach,"seq":seq,"epoch":"same","reset":reset,"turn":null});
    if !reset {
        value["missed"] = json!([]);
    }
    frame(socket, value).await;
}
struct Rig {
    server: TcpListener,
    wanted: watch::Sender<Vec<Watch>>,
    acks: mpsc::UnboundedSender<Ack>,
    rx: mpsc::Receiver<Signal>,
    task: JoinHandle<()>,
    resync: watch::Sender<u64>,
}
impl Drop for Rig {
    fn drop(&mut self) {
        self.task.abort();
    }
}
impl Rig {
    async fn start(wants: Vec<Watch>) -> Self {
        let server = TcpListener::bind("127.0.0.1:0").await.unwrap();
        let addr = server.local_addr().unwrap().to_string();
        let target =
            Target::resolve(Some(&addr), Some("local-probe"), None, PathBuf::new()).unwrap();
        let (wanted, want) = watch::channel(wants);
        let (acks, ack) = mpsc::unbounded_channel();
        let (out, rx) = mpsc::channel(32);
        let (resync, refresh) = watch::channel(0);
        let task = tokio::spawn(async move {
            run(
                &Client::connect(target, "attach-probe").await.unwrap(),
                want,
                ack,
                refresh,
                out,
            )
            .await
        });
        let (health, line, _) = accept(&server).await;
        assert!(line.starts_with("GET /healthz "));
        reply(health,"200 OK",json!({"status":"ok","id":"fixture","protocol":{"protocol":PROTOCOL,"min_client":MIN_CLIENT_PROTOCOL,"min_gateway":MIN_GATEWAY_PROTOCOL,"version":null,"build":null}})).await;
        let (lease, line, _) = accept(&server).await;
        assert!(line.starts_with("POST /v1/clients "));
        reply(
            lease,
            "200 OK",
            json!({"client_id":"fixture-client","status":{"status":"running"}}),
        )
        .await;
        Self {
            server,
            wanted,
            acks,
            rx,
            task,
            resync,
        }
    }
    async fn next(&mut self) -> Signal {
        timeout(Duration::from_secs(8), self.rx.recv())
            .await
            .unwrap()
            .unwrap()
    }
    async fn session(&mut self, kind: &str, seq: u64, resume: ResumeStatus) -> Stamp {
        let Signal::Session { stamp, frame, .. } = self.next().await else {
            panic!("expected {kind}");
        };
        assert_eq!(frame["type"], kind);
        assert_eq!(frame["seq"], seq);
        self.acks
            .send(Ack {
                session: frame["session_id"].as_str().unwrap().into(),
                stamp,
                seq: Some(seq),
                resume,
            })
            .unwrap();
        stamp
    }
    async fn stream(&mut self, name: &str) -> TcpStream {
        let stream = open(&self.server, name).await;
        assert_eq!(self.next().await, Signal::Connected);
        stream
    }
    async fn control(&self, name: &str) -> (TcpStream, Value) {
        let (socket, line, plan) = accept(&self.server).await;
        assert_eq!(
            line.lines().next().unwrap(),
            format!("POST /v1/attach/{name} HTTP/1.1")
        );
        (socket, plan)
    }
}

#[tokio::test]
async fn cut_success_reply_does_not_count_as_a_silent_control() {
    let mut rig = Rig::start(vec![watched(S1, 1)]).await;
    let _stream = rig.stream("first").await;
    for id in 1..=4 {
        let (mut socket, plan) = rig.control("first").await;
        assert_eq!(plan["attach"][0]["attach_id"], id);
        if id == 4 {
            break;
        }
        socket.write_all(b"HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: 42\r\nConnection: close\r\n\r\n{").await.unwrap();
        drop(socket);
        assert!(matches!(rig.next().await, Signal::NotLive(_)));
    }
}

#[tokio::test]
async fn cold_failure_keeps_cursor_cold_on_same_epoch_reconnect() {
    let mut rig = Rig::start(vec![watched(S1, 1)]).await;
    let mut stream = rig.stream("first").await;
    let (req, plan) = rig.control("first").await;
    snapshot(&mut stream, S1, 1, 7, true).await;
    reply(req, "200 OK", ok(&plan)).await;
    rig.session("session.attached", 7, ResumeStatus::Unchanged)
        .await;
    drop(stream);
    assert_eq!(rig.next().await, Signal::Disconnected);
    let _next = rig.stream("next").await;
    let (_, plan) = rig.control("next").await;
    assert!(plan["attach"][0].get("after").is_none());
}

#[tokio::test]
async fn clean_400_retries_with_a_larger_id_on_the_same_stream() {
    let mut rig = Rig::start(vec![watched(S1, 1)]).await;
    let _stream = rig.stream("first").await;
    let (req, plan) = rig.control("first").await;
    assert_eq!(plan["attach"][0]["attach_id"], 1);
    reply(req, "400 Bad Request", json!({})).await;
    assert_eq!(rig.next().await, Signal::NotLive(watched(S1, 1)));
    let (_, plan) = rig.control("first").await;
    assert_eq!(plan["attach"], json!([{"session_id":S1,"attach_id":2}]));
}

#[tokio::test]
async fn refusals_and_unknown_results_keep_a_proven_sibling_on_the_stream() {
    for case in ["409 Conflict", "500 Internal Server Error", "lost"] {
        let mut rig = Rig::start(vec![watched(S1, 1)]).await;
        let mut stream = rig.stream("first").await;
        let (req, plan) = rig.control("first").await;
        snapshot(&mut stream, S1, 1, 7, true).await;
        reply(req, "200 OK", ok(&plan)).await;
        rig.session("session.attached", 7, ResumeStatus::Ready)
            .await;
        rig.wanted
            .send(vec![watched(S1, 1), watched(S2, 1)])
            .unwrap();
        let (req, plan) = rig.control("first").await;
        assert_eq!(plan["attach"], json!([{"session_id":S2,"attach_id":2}]));
        if case == "lost" {
            drop(req);
        } else {
            reply(req, case, json!({})).await;
        }
        assert_eq!(rig.next().await, Signal::NotLive(watched(S2, 1)), "{case}");
        frame(
            &mut stream,
            json!({"type":"turn.queued.deleted","session_id":S1,"seq":8,"turn_id":"t"}),
        )
        .await;
        rig.session("turn.queued.deleted", 8, ResumeStatus::Ready)
            .await;
        let (_, plan) = rig.control("first").await;
        assert_eq!(plan["attach"], json!([{"session_id":S2,"attach_id":3}]));
    }
}

#[tokio::test]
async fn replacement_keeps_prior_frames_tagged_until_a_new_snapshot() {
    let mut rig = Rig::start(vec![watched(S1, 1)]).await;
    let mut stream = rig.stream("first").await;
    let (req, plan) = rig.control("first").await;
    snapshot(&mut stream, S1, 1, 7, true).await;
    reply(req, "200 OK", ok(&plan)).await;
    rig.session("session.attached", 7, ResumeStatus::Ready)
        .await;
    rig.wanted.send(vec![watched(S1, 2)]).unwrap();
    let (req, plan) = rig.control("first").await;
    assert_eq!(plan["attach"][0]["attach_id"], 2);
    frame(
        &mut stream,
        json!({"type":"turn.queued.deleted","session_id":S1,"seq":8,"turn_id":"t"}),
    )
    .await;
    assert_eq!(
        rig.session("turn.queued.deleted", 8, ResumeStatus::Ready)
            .await
            .token,
        1
    );
    reply(req, "500 Internal Server Error", json!({})).await;
    assert_eq!(rig.next().await, Signal::NotLive(watched(S1, 2)));
    let (_, plan) = rig.control("first").await;
    assert_eq!(plan["attach"], json!([{"session_id":S1,"attach_id":3}]));
}

#[tokio::test]
async fn uncertain_batch_splits_and_proves_the_second_watch() {
    for lose_answer in [false, true] {
        let mut rig = Rig::start(vec![watched(S1, 1), watched(S2, 1)]).await;
        let mut stream = rig.stream("first").await;
        let (req, plan) = rig.control("first").await;
        assert_eq!(plan["attach"].as_array().unwrap().len(), 2);
        if lose_answer {
            drop(req)
        } else {
            reply(req, "500 Internal Server Error", json!({})).await
        }
        assert!(matches!(rig.next().await, Signal::NotLive(_)));
        assert!(matches!(rig.next().await, Signal::NotLive(_)));
        let mut proved_second = false;
        for id in 3..=4 {
            let (req, plan) = rig.control("first").await;
            assert_eq!(plan["attach"].as_array().unwrap().len(), 1);
            let sid = plan["attach"][0]["session_id"].as_str().unwrap();
            assert_eq!(plan["attach"][0]["attach_id"], id);
            if sid == S2 {
                snapshot(&mut stream, sid, id, 1, true).await;
                reply(req, "200 OK", ok(&plan)).await;
                rig.session("session.attached", 1, ResumeStatus::Ready)
                    .await;
                proved_second = true;
                break;
            }
            reply(req, "500 Internal Server Error", json!({})).await;
            assert_eq!(rig.next().await, Signal::NotLive(watched(S1, 1)));
        }
        assert!(proved_second);
    }
}

#[tokio::test]
async fn a_late_snapshot_gates_following_frames_but_not_the_new_snapshot() {
    let mut rig = Rig::start(vec![watched(S1, 1)]).await;
    let mut stream = rig.stream("first").await;
    let (req, plan) = rig.control("first").await;
    snapshot(&mut stream, S1, 1, 7, true).await;
    reply(req, "200 OK", ok(&plan)).await;
    rig.session("session.attached", 7, ResumeStatus::Ready)
        .await;
    rig.wanted.send(vec![watched(S1, 2)]).unwrap();
    let (req, plan) = rig.control("first").await;
    assert_eq!(plan["attach"][0]["attach_id"], 2);
    reply(req, "200 OK", ok(&plan)).await;
    rig.wanted.send(vec![watched(S1, 3)]).unwrap();
    let (req, plan) = rig.control("first").await;
    assert_eq!(plan["attach"][0]["attach_id"], 3);
    reply(req, "200 OK", ok(&plan)).await;
    snapshot(&mut stream, S1, 2, 9, true).await;
    assert_eq!(rig.next().await, Signal::NotLive(watched(S1, 3)));
    frame(
        &mut stream,
        json!({"type":"turn.queued.deleted","session_id":S1,"seq":10,"turn_id":"t"}),
    )
    .await;
    assert!(
        timeout(Duration::from_millis(60), rig.rx.recv())
            .await
            .is_err()
    );
    assert!(
        timeout(Duration::from_millis(60), rig.server.accept())
            .await
            .is_err()
    );
    snapshot(&mut stream, S1, 3, 11, true).await;
    rig.session("session.attached", 11, ResumeStatus::Ready)
        .await;
}

#[test]
fn a_200_without_snapshot_is_due_despite_fleet_frames() {
    let now = Instant::now();
    let mut feed = Feed::new(1, 32);
    let mut held = Held::new();
    let watches = [watched(S1, 1)];
    feed.observe(&watches, &mut held, now);
    let plan = feed.plan_at(&watches, &held, now);
    assert!(
        feed.finish(&plan, Control::Accepted(vec![]), now)
            .is_empty()
    );
    assert!(matches!(
        feed.frame(json!({"type":"session.status","scope":"fleet"}), &mut held),
        Some(Signal::Fleet(_))
    ));
    let due = feed.due(false, false).unwrap();
    assert_eq!(due, now + Duration::from_secs(70));
    let mut signals = vec![];
    assert!(!feed.expire(due, &mut signals));
    assert_eq!(signals, [Signal::NotLive(watched(S1, 1))]);
    let retry = feed.plan_at(&watches, &held, feed.due(false, false).unwrap());
    assert_eq!(retry.attach.unwrap()[0].attach_id, 2);
}

#[tokio::test]
async fn slow_control_keeps_one_flight_and_applies_its_snapshot() {
    let mut rig = Rig::start(vec![watched(S1, 1)]).await;
    let mut stream = rig.stream("first").await;
    let (req, plan) = rig.control("first").await;
    rig.wanted
        .send(vec![watched(S1, 1), watched(S2, 1)])
        .unwrap();
    assert!(
        timeout(Duration::from_millis(60), rig.server.accept())
            .await
            .is_err()
    );
    snapshot(&mut stream, S1, 1, 7, true).await;
    reply(req, "200 OK", ok(&plan)).await;
    rig.session("session.attached", 7, ResumeStatus::Ready)
        .await;
    let (req, plan) = rig.control("first").await;
    assert_eq!(plan["attach"], json!([{"session_id":S2,"attach_id":2}]));
    sleep(Duration::from_millis(60)).await;
    snapshot(&mut stream, S2, 2, 12, true).await;
    reply(req, "200 OK", ok(&plan)).await;
    rig.session("session.attached", 12, ResumeStatus::Ready)
        .await;
}

#[tokio::test]
async fn first_use_missing_and_access_refusals_do_not_retry_automatically() {
    for case in [
        "200 OK",
        "401 Unauthorized",
        "403 Forbidden",
        "426 Upgrade Required",
    ] {
        let mut rig = Rig::start(vec![watched(S1, 1)]).await;
        let _stream = rig.stream("first").await;
        let (req, _) = rig.control("first").await;
        reply(
            req,
            case,
            json!({"missing":[S1],"attached":[],"detached":[]}),
        )
        .await;
        if case == "200 OK" {
            assert_eq!(rig.next().await, Signal::Missing(watched(S1, 1)));
            assert!(
                timeout(Duration::from_millis(700), rig.server.accept())
                    .await
                    .is_err()
            );
        } else {
            assert_eq!(rig.next().await, Signal::NotLive(watched(S1, 1)));
            assert_eq!(
                rig.next().await,
                Signal::Blocked(if case.starts_with("426") {
                    UPGRADE
                } else {
                    AUTH
                })
            );
            assert!(
                timeout(Duration::from_millis(320), rig.server.accept())
                    .await
                    .is_err()
            );
            rig.resync.send(1).unwrap();
            assert_eq!(rig.next().await, Signal::Disconnected);
            let _next = rig.stream("next").await;
            let _ = rig.control("next").await;
        }
    }
}

#[tokio::test]
async fn the_snapshot_proves_the_registration_even_if_its_reply_is_lost() {
    let mut rig = Rig::start(vec![watched(S1, 1)]).await;
    let mut stream = rig.stream("first").await;
    let (req, _) = rig.control("first").await;
    snapshot(&mut stream, S1, 1, 7, true).await;
    rig.session("session.attached", 7, ResumeStatus::Ready)
        .await;
    drop(req);
    frame(
        &mut stream,
        json!({"type":"turn.queued.deleted","session_id":S1,"seq":8,"turn_id":"t"}),
    )
    .await;
    rig.session("turn.queued.deleted", 8, ResumeStatus::Ready)
        .await;
    assert!(
        timeout(Duration::from_millis(320), rig.server.accept())
            .await
            .is_err()
    );
}

#[tokio::test]
async fn only_the_404_reopens_the_stream_and_an_unknown_detach_is_retried() {
    for case in ["404 Not Found", "lost"] {
        let mut rig = Rig::start(vec![watched(S1, 1), watched(S2, 1)]).await;
        let mut stream = rig.stream("first").await;
        let (req, plan) = rig.control("first").await;
        snapshot(&mut stream, S1, 1, 7, true).await;
        snapshot(&mut stream, S2, 2, 12, true).await;
        reply(req, "200 OK", ok(&plan)).await;
        rig.session("session.attached", 7, ResumeStatus::Ready)
            .await;
        rig.session("session.attached", 12, ResumeStatus::Ready)
            .await;
        rig.wanted.send(vec![watched(S2, 1)]).unwrap();
        let (req, plan) = rig.control("first").await;
        assert_eq!(plan["detach"], json!([S1]));
        if case == "lost" {
            drop(req);
            let (_, retry) = rig.control("first").await;
            assert_eq!(retry, plan);
        } else {
            reply(req, case, json!({})).await;
            assert_eq!(rig.next().await, Signal::Disconnected);
            let _next = rig.stream("next").await;
            let (_, plan) = rig.control("next").await;
            assert_eq!(plan["attach"][0]["after"], 12);
            assert_eq!(plan["attach"][0]["session_id"], S2);
        }
    }
}

#[tokio::test]
async fn elided_start_queue_and_terminal_are_delivered_but_pin_the_cursor() {
    let mut rig = Rig::start(vec![watched(S1, 1)]).await;
    let mut stream = rig.stream("first").await;
    let (req, plan) = rig.control("first").await;
    snapshot(&mut stream, S1, 1, 7, true).await;
    reply(req, "200 OK", ok(&plan)).await;
    rig.session("session.attached", 7, ResumeStatus::Ready)
        .await;
    for (seq, event) in [
        (8, "turn.started"),
        (9, "turn.queued"),
        (10, "turn.completed"),
    ] {
        frame(&mut stream,json!({"type":"event.elided","reason":"frame_size","event_type":event,"session_id":S1,"seq":seq,"turn_id":"t"})).await;
        // The wire cannot resume while the reducer is still awaiting proof.
        rig.session("event.elided", seq, ResumeStatus::Unchanged)
            .await;
    }
    drop(stream);
    assert_eq!(rig.next().await, Signal::Disconnected);
    let _next = rig.stream("next").await;
    let (_, plan) = rig.control("next").await;
    assert!(plan["attach"][0].get("after").is_none());
}

#[tokio::test]
async fn an_unknown_lease_header_before_eof_registers_a_new_client_and_attaches() {
    let mut rig = Rig::start(vec![watched(S1, 1)]).await;
    let mut old = rig.stream("old").await;
    let (req, plan) = rig.control("old").await;
    snapshot(&mut old, S1, 1, 7, true).await;
    reply(req, "200 OK", ok(&plan)).await;
    rig.session("session.attached", 7, ResumeStatus::Ready)
        .await;
    drop(old);
    assert_eq!(rig.next().await, Signal::Disconnected);
    let (mut stale, head, _) = accept(&rig.server).await;
    assert!(head.starts_with("GET /v1/attach?"));
    assert!(
        head.contains("x-vis-client-id: fixture-client\r\n"),
        "{head}"
    );
    stale.write_all(format!("HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\n{}: fixture-client\r\nContent-Length: 0\r\nConnection: close\r\n\r\n", crate::model::UNKNOWN_LEASE_HEADER).as_bytes()).await.unwrap();
    drop(stale);
    assert_eq!(rig.next().await, Signal::Disconnected);
    let (registration, head, _) = accept(&rig.server).await;
    assert!(head.starts_with("POST /v1/clients "), "{head}");
    assert!(!head.contains("x-vis-client-id:"), "{head}");
    reply(
        registration,
        "200 OK",
        json!({"client_id":"new-client","status":{"status":"running"}}),
    )
    .await;
    let (mut stream, head, _) = accept(&rig.server).await;
    assert!(head.starts_with("GET /v1/attach?"));
    assert!(head.contains("x-vis-client-id: new-client\r\n"), "{head}");
    stream.write_all(b"HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\nTransfer-Encoding: chunked\r\nConnection: close\r\n\r\n").await.unwrap();
    frame(&mut stream,json!({"type":"stream.ready","epoch":"new","stream_id":"restored","server_time_ms":0,"max_sessions":32})).await;
    assert_eq!(rig.next().await, Signal::Connected);
    let (req, plan) = rig.control("restored").await;
    assert_eq!(
        plan["attach"],
        json!([{"session_id":S1,"attach_id":1,"after":7,"epoch":"same"}])
    );
    frame(&mut stream,json!({"type":"session.attached","session_id":S1,"attach_id":1,"seq":1,"epoch":"new","reset":true,"turn":null})).await;
    reply(req, "200 OK", ok(&plan)).await;
    rig.session("session.attached", 1, ResumeStatus::Ready)
        .await;
}

#[tokio::test]
async fn reconnect_backoff_increases_until_snapshot_proof() {
    let mut rig = Rig::start(vec![watched(S1, 1)]).await;
    let stream = rig.stream("first").await;
    let (req, plan) = rig.control("first").await;
    reply(req, "200 OK", ok(&plan)).await;
    drop(stream);
    assert_eq!(rig.next().await, Signal::Disconnected);
    let stream = rig.stream("next").await;
    let (req, plan) = rig.control("next").await;
    reply(req, "200 OK", ok(&plan)).await;
    sleep(Duration::from_millis(5200)).await;
    drop(stream);
    assert_eq!(rig.next().await, Signal::Disconnected);
    let started = Instant::now();
    let _ = rig.stream("third").await;
    assert!(
        started.elapsed() >= Duration::from_millis(450),
        "second unproved stream reset backoff at {} ms",
        started.elapsed().as_millis()
    );
}
