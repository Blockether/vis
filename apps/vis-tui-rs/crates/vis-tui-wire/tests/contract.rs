use serde_json::{Value, json};
use std::{path::PathBuf, time::Duration};
use tokio::{
    io::{AsyncReadExt, AsyncWriteExt},
    net::TcpListener,
    sync::{mpsc, oneshot, watch},
    time::timeout,
};
use vis_tui_wire::{
    Client, Target,
    events::{self, Signal, Subscription},
    model::{
        ClientLease, ClientLeaseRequest, MIN_GATEWAY_PROTOCOL, PROTOCOL, RuntimeList, SessionSeq,
    },
};

const GATEWAY: &str = include_str!(
    "../../../../../packages/vis-contract/resources/vis-contract/fixtures/gateway-answers.json"
);

fn answers() -> Value {
    serde_json::from_str::<Value>(GATEWAY).unwrap()["answers"].clone()
}

#[test]
fn reads_the_contracts_startup_answers() {
    let rows = answers();
    let lease: ClientLease = serde_json::from_value(rows["POST /v1/clients"].clone()).unwrap();
    let runtimes: RuntimeList = serde_json::from_value(rows["GET /v1/runtimes"].clone()).unwrap();
    let seq: SessionSeq =
        serde_json::from_value(rows["GET /v1/sessions/:sid/seq"].clone()).unwrap();
    assert!(!lease.client_id.is_empty());
    assert!(!runtimes.runtimes[0].display_name.is_empty());
    assert_eq!(json!(seq.seq), rows["GET /v1/sessions/:sid/seq"]["seq"]);
    let request = ClientLeaseRequest {
        kind: Some("tui-client".into()),
        ..Default::default()
    };
    assert_eq!(
        serde_json::to_value(request).unwrap(),
        json!({"kind":"tui-client"})
    );
}

#[tokio::test]
async fn http_uses_bearer_lease_and_protocol_headers_and_sse_resumes_after_rewind() {
    let server = TcpListener::bind("127.0.0.1:0").await.unwrap();
    let address = server.local_addr().unwrap();
    let fixture = answers();
    let id = fixture["POST /v1/clients"]["client_id"]
        .as_str()
        .unwrap()
        .to_owned();
    let protocol = fixture["GET /v1/admin/status"]["protocol"].clone();
    let (release, released) = oneshot::channel();
    let mock = tokio::spawn(async move {
        let mut feed_number = 0;
        let mut release = Some(release);
        loop {
            let (mut socket, _) = server.accept().await.unwrap();
            let mut input = Vec::new();
            let mut byte = [0];
            while !input.ends_with(b"\r\n\r\n") {
                socket.read_exact(&mut byte).await.unwrap();
                input.push(byte[0]);
            }
            let input = String::from_utf8(input).unwrap().to_ascii_lowercase();
            for header in [
                "authorization: bearer test-value\r\n".to_owned(),
                "x-vis-gateway-secret: test-value\r\n".into(),
                format!("x-vis-protocol: {PROTOCOL}\r\n"),
                format!("x-vis-min-gateway-protocol: {MIN_GATEWAY_PROTOCOL}\r\n"),
            ] {
                assert!(input.contains(&header), "missing test header {header}");
            }
            let request = input.lines().next().unwrap();
            let response = if request.starts_with("get /healthz ") {
                json!({"status":"ok", "id":"test", "protocol":protocol}).to_string()
            } else if request.starts_with("post /v1/clients ") {
                fixture["POST /v1/clients"].to_string()
            } else {
                assert!(
                    input.contains(&format!("x-vis-client-id: {}\r\n", id.to_ascii_lowercase()))
                );
                if request.starts_with("get /v1/runtimes ") {
                    fixture["GET /v1/runtimes"].to_string()
                } else if request.starts_with("put /v1/sessions/session/read ") {
                    let mut body = [0; 2];
                    socket.read_exact(&mut body).await.unwrap();
                    assert_eq!(&body, b"{}");
                    fixture["PUT /v1/sessions/:sid/read"].to_string()
                } else if request.starts_with("get /v1/events?") {
                    feed_number += 1;
                    assert!(input.contains("accept: text/event-stream\r\n"));
                    assert!(request.contains("app_patches=elided&app_opens=summary"));
                    let frame = if feed_number == 1 {
                        assert!(request.contains("sids=session%3a7"), "{request}");
                        "data:{\"type\":\"subscription.ready\",\"session_id\":\"session\",\"cursor\":4}\n\n"
                    } else {
                        assert_eq!(feed_number, 2);
                        assert!(request.contains("sids=session%3a4"), "{request}");
                        "data: {\"type\":\"turn.completed\",\"session_id\":\"session\",\"seq\":5}\n\n"
                    };
                    let response = format!(
                        "HTTP/1.1 200 OK\r\ncontent-type: text/event-stream\r\ncontent-length: {}\r\nconnection: close\r\n\r\n{frame}",
                        frame.len()
                    );
                    socket.write_all(response.as_bytes()).await.unwrap();
                    continue;
                } else {
                    assert!(
                        request.starts_with(&format!(
                            "delete /v1/clients/{} ",
                            id.to_ascii_lowercase()
                        )),
                        "{request}"
                    );
                    release.take().unwrap().send(()).unwrap();
                    json!({"released":true}).to_string()
                }
            };
            let size = response.len();
            socket.write_all(format!("HTTP/1.1 200 OK\r\ncontent-type: application/json\r\ncontent-length: {size}\r\nconnection: close\r\n\r\n{response}").as_bytes()).await.unwrap();
        }
    });
    let target = Target::resolve(
        Some(&address.to_string()),
        Some("test-value"),
        None,
        PathBuf::new(),
    )
    .unwrap();
    timeout(Duration::from_secs(8), async {
        let client = Client::connect(target, "dev").await.unwrap();
        assert!(!client.runtimes().await.unwrap().runtimes.is_empty());
        client.state_mark_session_read("session").await.unwrap();
        let (control, subscriptions) =
            watch::channel(Subscription::Sessions([("session".to_owned(), 7)].into()));
        let (out, mut messages) = mpsc::channel(8);
        let reader = events::run(&client, subscriptions, out);
        let assertions = async {
            assert_eq!(messages.recv().await, Some(Signal::Connected));
            let Some(Signal::Event(event)) = messages.recv().await else {
                panic!("expected repair")
            };
            assert_eq!(event["is_repair"], true);
            assert_eq!(messages.recv().await, Some(Signal::Disconnected));
            assert_eq!(messages.recv().await, Some(Signal::Connected));
            let Some(Signal::Event(event)) = messages.recv().await else {
                panic!("expected next event")
            };
            assert_eq!(event["seq"], 5);
            drop(control);
        };
        tokio::join!(reader, assertions);
        client.release().await.unwrap();
        released.await.unwrap();
    })
    .await
    .unwrap();
    mock.abort();
}
