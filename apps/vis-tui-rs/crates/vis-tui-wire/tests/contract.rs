use serde_json::{Value, json};
use std::{path::PathBuf, sync::LazyLock, time::Duration};
use tokio::{
    io::{AsyncReadExt, AsyncWriteExt},
    net::TcpListener,
    sync::{mpsc, oneshot, watch},
    time::timeout,
};
use vis_tui_wire::{
    ActivityExport, Client, Error, Target,
    events::{self, Signal, Subscription},
    model::{
        ClientLease, ClientLeaseRequest, MIN_GATEWAY_PROTOCOL, PROTOCOL, RuntimeList, SessionSeq,
    },
    navigator::{Mutation, Query},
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

static EXCHANGES: LazyLock<Value> = LazyLock::new(|| {
    serde_json::from_str(include_str!(
        "../../../../../packages/vis-contract/resources/vis-contract/fixtures/sdk-exchanges.json"
    ))
    .unwrap()
});

struct Exchange {
    request: String,
    body: Value,
    status: u16,
    content_type: &'static str,
    response: String,
    header: Option<&'static str>,
    extra: Option<&'static str>,
}

impl Exchange {
    fn json(request: &str, body: Value, response: &Value) -> Self {
        Self {
            request: request.into(),
            body,
            status: 200,
            content_type: "application/json",
            response: response.to_string(),
            header: None,
            extra: None,
        }
    }

    fn recorded(route: &str, index: usize, query: &str) -> Self {
        let recorded = &EXCHANGES["exchanges"][route][index];
        let path = recorded["request"]["path"].as_str().unwrap();
        let mut step = Self::json(
            &format!("{} {path}{query}", route.split_once(' ').unwrap().0),
            recorded["request"]["body"]["json"].clone(),
            &recorded["response"]["body"]["json"],
        );
        step.status = recorded["response"]["status"].as_u64().unwrap() as u16;
        if let Some(text) = recorded["response"]["body"]["text"].as_str() {
            step.response = text.to_owned();
            step.content_type = "text/plain";
        }
        step
    }

    fn segment(&self, n: usize) -> String {
        self.request
            .split_once(' ')
            .unwrap()
            .1
            .split('?')
            .next()
            .unwrap()
            .split('/')
            .nth(n)
            .unwrap()
            .to_owned()
    }

    fn value(&self) -> Value {
        serde_json::from_str(&self.response).unwrap()
    }
}

async fn mock_calls(steps: Vec<Exchange>, run: impl AsyncFnOnce(Client)) {
    let listener = TcpListener::bind("127.0.0.1:0").await.unwrap();
    let target = Target::resolve(
        Some(&listener.local_addr().unwrap().to_string()),
        Some("fixture"),
        None,
        PathBuf::new(),
    )
    .unwrap();
    let fixture = answers();
    let startup = [
        Exchange::json(
            "GET /healthz",
            Value::Null,
            &EXCHANGES["exchanges"]["GET /healthz"][0]["response"]["body"]["json"],
        ),
        Exchange::json(
            "POST /v1/clients",
            json!({"kind":"tui-client"}),
            &fixture["POST /v1/clients"],
        ),
    ];
    timeout(Duration::from_secs(5), async {
        let server = async {
            for exchange in startup.into_iter().chain(steps) {
                let (mut socket, _) = listener.accept().await.unwrap();
                let mut head = Vec::new();
                let mut byte = [0];
                while !head.ends_with(b"\r\n\r\n") {
                    socket.read_exact(&mut byte).await.unwrap();
                    head.push(byte[0]);
                }
                let head = String::from_utf8(head).unwrap();
                assert_eq!(head.lines().next(), Some(format!("{} HTTP/1.1", exchange.request).as_str()));
                let headers = head.to_ascii_lowercase();
                let accept = if exchange.content_type == "text/event-stream" { "text/event-stream" } else { "application/json" };
                assert!(headers.contains(&format!("accept: {accept}\r\n")));
                assert!(headers.contains("accept-encoding: gzip\r\n"));
                if let Some(header) = exchange.header { assert!(headers.contains(header)); }
                let len = head.lines().find_map(|line| {
                    let (key, value) = line.split_once(':')?;
                    key.eq_ignore_ascii_case("content-length").then(|| value.trim().parse::<usize>().unwrap())
                }).unwrap_or(0);
                let mut bytes = vec![0; len];
                socket.read_exact(&mut bytes).await.unwrap();
                if exchange.body.is_null() {
                    assert!(bytes.is_empty());
                } else {
                    assert_eq!(serde_json::from_slice::<Value>(&bytes).unwrap(), exchange.body);
                    assert!(headers.contains("content-type: application/json\r\n"));
                }
                let text = format!("HTTP/1.1 {} Fixture\r\ncontent-type: {}\r\ncontent-length: {}\r\nconnection: close\r\n{}\r\n{}", exchange.status, exchange.content_type, exchange.response.len(), exchange.extra.unwrap_or_default(), exchange.response);
                socket.write_all(text.as_bytes()).await.unwrap();
            }
        };
        tokio::join!(server, async { run(Client::connect(target, "dev").await.unwrap()).await; });
    }).await.unwrap();
}

fn stream_exchange(cursor: i64, events: &[Value]) -> Exchange {
    let mut step = Exchange::json(
        &format!("GET /v1/events?app_patches=elided&app_opens=summary&sids=s%3A{cursor}"),
        Value::Null,
        &Value::Null,
    );
    step.content_type = "text/event-stream";
    step.response = events
        .iter()
        .map(|event| format!("data: {event}\n\n"))
        .collect();
    step
}

#[tokio::test]
async fn blocking_turn_resumes_after_the_last_seen_event_and_reads_saved_content() {
    let first = stream_exchange(
        0,
        &[
            json!({"type":"subscription.ready","session_id":"s","cursor":0,"current_turn_id":"t"}),
            json!({"type":"turn.started","session_id":"s","turn_id":"t","seq":1}),
            json!({"type":"turn.queued","session_id":"s","turn_id":"other","seq":2}),
            json!({"type":"turn.progress","session_id":"s","turn_id":"other","seq":3}),
        ],
    );
    let mut retry = stream_exchange(3, &[]);
    retry.status = 503;
    let last = stream_exchange(
        3,
        &[
            json!({"type":"turn.completed","session_id":"s","turn_id":"t","seq":4,"model":"terminal-model","status":"completed"}),
        ],
    );
    let saved = Exchange::json(
        "GET /v1/sessions/s/turns/t",
        Value::Null,
        &json!({"turn_id":"t","status":"completed","model":"saved-model","content":[{"type":"prose","markdown":"Saved answer"}]}),
    );
    mock_calls(vec![first, retry, last, saved], async |client| {
        let output = std::cell::RefCell::new(Vec::new());
        let result = events::wait_for_turn(&client, "s", "t", |event| {
            output.borrow_mut().push(event);
            std::future::ready(())
        })
        .await
        .unwrap();
        let output = output.into_inner();
        assert_eq!(output.len(), 2);
        assert_eq!(output[0]["seq"], 1);
        assert_eq!(output[1]["seq"], 2);
        assert_eq!(result["model"], "terminal-model");
        assert_eq!(result["content"][0]["markdown"], "Saved answer");
    })
    .await;
}

#[tokio::test]
async fn blocking_turn_stops_after_five_reconnects() {
    let steps = (0..6).map(|_| stream_exchange(0, &[])).collect();
    mock_calls(steps, async |client| {
        let started = tokio::time::Instant::now();
        let result = events::wait_for_turn(&client, "s", "t", |_| std::future::ready(())).await;
        let error = result.unwrap_err();
        assert!(matches!(error, events::WaitError::Disconnected));
        assert_eq!(
            error.to_string(),
            "Lost connection to the gateway daemon before the turn finished."
        );
        assert!(started.elapsed() >= Duration::from_millis(3750));
    })
    .await;
}

#[tokio::test]
async fn blocking_turn_reads_the_settled_row_after_a_ready_rewind() {
    let first = stream_exchange(
        0,
        &[json!({"type":"turn.started","session_id":"s","turn_id":"t","seq":4})],
    );
    let next = stream_exchange(
        4,
        &[json!({"type":"subscription.ready","session_id":"s","current_turn_id":"t","cursor":1})],
    );
    let saved = Exchange::json(
        "GET /v1/sessions/s/turns/t",
        Value::Null,
        &json!({"turn_id":"t","status":"sent","into_turn_id":"u","iteration":2}),
    );
    mock_calls(vec![first, next, saved], async |client| {
        let result = events::wait_for_turn(&client, "s", "t", |event| {
            if event["type"] == "subscription.ready" {
                assert_eq!(event["is_repair"], true);
            }
            std::future::ready(())
        })
        .await
        .unwrap();
        assert_eq!(result["status"], "sent");
        assert_eq!(result["iteration"], 2);
    })
    .await;
}

#[tokio::test]
async fn repeated_create_takes_the_unanswered_key_once() {
    let mut recorded = Exchange::recorded("POST /v1/sessions", 0, "?include=resume");
    let mut options = recorded.body.clone();
    options["idempotency_key"] = json!("tui:first");
    recorded.body = options.clone();
    let answer = recorded.value();
    let mut refusal = Exchange::json(
        &recorded.request,
        options.clone(),
        &json!({"message":"Try again later."}),
    );
    refusal.status = 503;
    let second_key = "tui:second";
    options["idempotency_key"] = json!(second_key);
    let next = Exchange::json(&recorded.request, options.clone(), &answer);
    mock_calls(vec![refusal, recorded, next], async |client| {
        let mut first = options.clone();
        first["idempotency_key"] = json!("tui:first");
        let first = serde_json::from_value(first).unwrap();
        let second = serde_json::from_value(options).unwrap();
        assert_eq!(
            client.create_session(&first).await.unwrap_err().to_string(),
            "Try again later."
        );
        assert_eq!(
            client.create_session(&second).await.unwrap().id,
            answer["id"]
        );
        assert_eq!(
            client.create_session(&second).await.unwrap().id,
            answer["id"]
        );
    })
    .await;
}

#[tokio::test]
async fn group_session_create_sends_the_group_in_the_request() {
    let mut created = Exchange::recorded("POST /v1/sessions", 0, "?include=resume");
    let group = "e16dc963-9bfe-4fd8-86c7-180c7b1ea135";
    let options = serde_json::from_value(created.body.clone()).unwrap();
    created.body["group_id"] = json!(group);
    let id = created.value()["id"].as_str().unwrap().to_owned();
    mock_calls(vec![created], async |client| {
        let session = client
            .create_session_in_group(&options, Some(group))
            .await
            .unwrap();
        assert_eq!(session.id, id);
    })
    .await;
}

#[tokio::test]
async fn runtimes_hides_unavailable_entries_and_accepts_a_missing_catalog() {
    let mut catalog = answers()["GET /v1/runtimes"].clone();
    let mut unavailable = catalog["runtimes"][0].clone();
    unavailable["id"] = json!("unavailable");
    unavailable["available"] = json!(false);
    catalog["runtimes"]
        .as_array_mut()
        .unwrap()
        .push(unavailable);
    let listed = Exchange::json("GET /v1/runtimes", Value::Null, &catalog);
    let mut missing = Exchange::json("GET /v1/runtimes", Value::Null, &json!({}));
    missing.status = 404;
    mock_calls(vec![listed, missing], async |client| {
        assert_eq!(client.runtimes().await.unwrap().runtimes.len(), 1);
        assert!(client.runtimes().await.unwrap().runtimes.is_empty());
    })
    .await;
}

#[tokio::test]
async fn refresh_revalidates_windows_by_full_url() {
    let a = "/v1/projects/overview?dirty=one%2Ctwo";
    let b = "/v1/projects/overview?dirty=three";
    let mut first = Exchange::json(
        &format!("GET {a}"),
        Value::Null,
        &json!({"projects":[{"id":"a"}]}),
    );
    first.extra = Some("ETag: \"v1\"\r\n");
    let mut unchanged = Exchange::json(&format!("GET {a}"), Value::Null, &Value::Null);
    unchanged.status = 304;
    unchanged.header = Some("if-none-match: \"v1\"\r\n");
    unchanged.response.clear();
    let second = Exchange::json(&format!("GET {b}"), Value::Null, &json!({"projects":[]}));
    let original = first.value();
    let distinct = second.value();
    mock_calls(vec![first, second, unchanged], async move |client| {
        let first = Query::Overview {
            dirty: vec!["one".into(), "two".into()],
        };
        let second = Query::Overview {
            dirty: vec!["three".into()],
        };
        assert_eq!(client.navigator_query(&first).await.unwrap(), original);
        assert_eq!(client.navigator_query(&second).await.unwrap(), distinct);
        assert_eq!(client.navigator_query(&first).await.unwrap(), original);
    })
    .await;
}

#[tokio::test]
async fn reads_capabilities() {
    let step = Exchange::recorded("GET /v1/capabilities", 0, "");
    let expected = step.value();
    mock_calls(vec![step], async move |client| {
        assert_eq!(client.capabilities().await.unwrap(), expected)
    })
    .await;
}

#[tokio::test]
async fn artifact_revision_requires_a_positive_integer_version() {
    // Same UTF-8 input and invalid receipts as the reference client fixture.
    let body = json!({"filename":"PLAN-search.md", "media_type":"text/markdown", "base64":"WmHFvMOzxYLEhw=="});
    let step = |response: Value| {
        Exchange::json(
            "POST /v1/sessions/s1/iterations/i1/attachments",
            body.clone(),
            &response,
        )
    };
    let mut missing = step(json!({}));
    missing.status = 404;
    mock_calls(
        vec![
            step(json!({"version":4})),
            step(json!({"version":"4"})),
            step(json!({"version":0})),
            step(json!({})),
            missing,
        ],
        async |client| {
            let write = || {
                client.save_artifact_text("s1", "i1", "PLAN-search.md", "text/markdown", "Zażółć")
            };
            assert_eq!(write().await.unwrap()["version"], 4);
            for _ in 0..3 {
                assert_eq!(
                    write().await.unwrap_err().to_string(),
                    "The artifact revision could not be saved"
                );
            }
            assert_eq!(write().await.unwrap_err().to_string(), "gateway HTTP 404");
        },
    )
    .await;
}

#[tokio::test]
async fn reads_workspace() {
    let step = Exchange::recorded("GET /v1/sessions/:sid/workspace", 0, "");
    let sid = step.segment(3);
    let expected = step.value()["workspace"].clone();
    mock_calls(vec![step], async move |client| {
        assert_eq!(client.session_workspace(&sid).await.unwrap(), expected)
    })
    .await;
}

#[tokio::test]
async fn reads_keybindings_and_treats_an_absent_route_as_empty() {
    let step = Exchange::recorded("GET /v1/sessions/:sid/keybindings", 0, "");
    let sid = step.segment(3);
    let mut absent = Exchange::json(
        &step.request,
        Value::Null,
        &json!({"error":{"type":"not-found"}}),
    );
    absent.status = 404;
    mock_calls(vec![step, absent], async move |client| {
        assert!(client.session_keybindings(&sid).await.unwrap().is_empty());
        assert!(client.session_keybindings(&sid).await.unwrap().is_empty());
    })
    .await;
}

#[tokio::test]
async fn runs_the_named_extension_binding() {
    let step = Exchange::recorded("POST /v1/sessions/:sid/keybindings/run", 0, "");
    let sid = step.segment(3);
    let expected = step.value();
    mock_calls(vec![step], async move |client| {
        assert_eq!(
            client
                .run_session_keybinding(&sid, "fixture", "a", None)
                .await
                .unwrap(),
            expected
        )
    })
    .await;
}

#[tokio::test]
async fn ensures_the_project_at_a_workspace_root() {
    let step = Exchange::recorded("POST /v1/projects/actions/ensure", 0, "");
    let expected = step.value();
    mock_calls(vec![step], async move |client| {
        let mutation = Mutation::EnsureProject {
            root: "/fixture/work".into(),
            name: None,
        };
        assert_eq!(
            client.navigator_mutation(&mutation).await.unwrap(),
            expected
        );
    })
    .await;
}

#[tokio::test]
async fn reorders_a_project_in_one_write() {
    let step = Exchange::recorded("PATCH /v1/projects/:pid/sessions", 0, "");
    let id = step.segment(3);
    let ordered_ids = serde_json::from_value(step.body["order"].clone()).unwrap();
    let expected = step.value();
    mock_calls(vec![step], async move |client| {
        let mutation = Mutation::ReorderProjectSessions { id, ordered_ids };
        assert_eq!(
            client.navigator_mutation(&mutation).await.unwrap(),
            expected
        );
    })
    .await;
}

#[tokio::test]
async fn cancel_current_always_sends_the_original_owner_key() {
    let step = Exchange::recorded("POST /v1/sessions/:sid/cancel-current", 0, "");
    let sid = step.segment(3);
    let expected = step.value();
    mock_calls(vec![step], async move |client| {
        assert!(client.state_cancel_current(&sid, "").await.is_err());
        assert_eq!(
            client.state_cancel_current(&sid, "owner").await.unwrap(),
            expected
        );
    })
    .await;
}

#[tokio::test]
async fn drains_idle_queue_without_a_body() {
    let step = Exchange::recorded("POST /v1/sessions/:sid/drain-queue", 0, "");
    let sid = step.segment(3);
    let expected = step.value();
    mock_calls(vec![step], async move |client| {
        assert_eq!(client.state_drain_idle(&sid).await.unwrap(), expected)
    })
    .await;
}

#[tokio::test]
async fn detached_cancel_can_list_all_turns_not_just_the_queue() {
    let step = Exchange::recorded("GET /v1/sessions/:sid/turns", 0, "");
    let sid = step.segment(3);
    let expected = step.value();
    mock_calls(vec![step], async move |client| {
        assert_eq!(client.state_turns(&sid).await.unwrap(), expected)
    })
    .await;
}

#[tokio::test]
async fn history_export_rejects_conflict_and_only_the_terminal_incomplete_marker() {
    let step = Exchange::recorded(
        "GET /v1/sessions/:sid/activity/:aid/export",
        0,
        "?revision=2",
    );
    let sid = step.segment(3);
    let id = step.segment(5);
    let marker = "\n\nINCOMPLETE EXPORT: Activity changed. Reload and retry.\n";
    let mut complete = Exchange::recorded(
        "GET /v1/sessions/:sid/activity/:aid/export",
        0,
        "?revision=2",
    );
    complete.response.push_str(marker);
    complete.response.push_str("still complete");
    let mut incomplete = Exchange::recorded(
        "GET /v1/sessions/:sid/activity/:aid/export",
        0,
        "?revision=2",
    );
    incomplete.response.push_str(marker);
    let mut conflict = Exchange::json(
        &step.request,
        Value::Null,
        &json!({"error":{"type":"activity-changed"}}),
    );
    conflict.status = 409;
    let expected = [
        ActivityExport::Complete(step.response.clone()),
        ActivityExport::Complete(complete.response.clone()),
        ActivityExport::Changed,
        ActivityExport::Changed,
    ];
    mock_calls(
        vec![step, complete, incomplete, conflict],
        async move |client| {
            for expected in expected {
                assert_eq!(
                    client
                        .state_activity_export(&sid, &id, Some(2))
                        .await
                        .unwrap(),
                    expected
                );
            }
        },
    )
    .await;
}

#[tokio::test]
async fn moving_a_saved_session_reads_authority_and_writes_the_full_order() {
    let rows = json!({"sessions":[{"id":"last","project_position":3}, {"id":"first","project_position":1}, {"id":"chosen","project_position":2}]});
    let soul = || {
        Exchange::json(
            "GET /v1/sessions/chosen",
            Value::Null,
            &json!({"project_id":"p"}),
        )
    };
    let members = || Exchange::json("GET /v1/sessions?project_id=p", Value::Null, &rows);
    let write = Exchange::json(
        "PATCH /v1/projects/p/sessions",
        json!({"order":["chosen","first","last"]}),
        &json!({}),
    );
    mock_calls(vec![soul(), members(), write], async |client| {
        assert!(client.reorder_project_session("chosen", -1).await);
    })
    .await;
}

#[tokio::test]
async fn refused_background_cancel_reads_the_task_after_post() {
    let found = Exchange::recorded("GET /v1/sessions/:sid/tasks/:task-id", 0, "");
    let accepted = Exchange::recorded("POST /v1/sessions/:sid/tasks/:task-id/cancel", 0, "");
    let sid = found.segment(3);
    let refused = Exchange::json(&accepted.request, Value::Null, &json!({"requested": false}));
    let expected = found.value()["task"].clone();
    mock_calls(vec![accepted, refused, found], async move |client| {
        assert_eq!(
            client.cancel_background_task(&sid, "t1").await.unwrap(),
            json!({"accepted": true})
        );
        assert_eq!(
            client.cancel_background_task(&sid, "t1").await.unwrap(),
            json!({"row": expected})
        );
    })
    .await;
}

#[tokio::test]
async fn absent_task_is_not_a_transport_failure() {
    let found = Exchange::recorded("GET /v1/sessions/:sid/tasks/:task-id", 0, "");
    let gone = Exchange::recorded("GET /v1/sessions/:sid/tasks/:task-id", 1, "");
    let first_sid = found.segment(3);
    let second_sid = gone.segment(3);
    let expected = found.value()["task"].clone();
    mock_calls(vec![found, gone], async move |client| {
        assert_eq!(
            client.state_task(&first_sid, "t1").await.unwrap(),
            Some(expected)
        );
        assert_eq!(client.state_task(&second_sid, "t1").await.unwrap(), None);
    })
    .await;
}

#[tokio::test]
async fn reads_provider_limits_report_without_the_envelope() {
    let step = Exchange::recorded(
        "GET /v1/providers/:provider-id/limits",
        0,
        "?context_session_id=s1",
    );
    let provider = step.segment(3);
    let report = step.value()["report"].clone();
    mock_calls(vec![step], async move |client| {
        assert_eq!(
            client.state_provider_limits("s1", &provider).await.unwrap(),
            report
        );
    })
    .await;
}

#[tokio::test]
async fn list_global_app_summaries() {
    let step = Exchange::recorded("GET /v1/apps", 0, "?summary=true");
    let expected = step.value()["views"].clone();
    mock_calls(vec![step], async move |client| {
        assert_eq!(client.global_apps().await.unwrap(), expected)
    })
    .await;
}

#[tokio::test]
async fn read_global_app_can_ask_for_a_delta() {
    let step = Exchange::recorded("GET /v1/apps/:view-id", 0, "?since=0");
    let id = step.segment(3);
    let expected = step.value();
    mock_calls(vec![step], async move |client| {
        assert_eq!(client.app_read(None, &id, Some(0)).await.unwrap(), expected)
    })
    .await;
}

#[tokio::test]
async fn global_app_action_keeps_semantic_refusal() {
    let step = Exchange::recorded("POST /v1/apps/:view-id/actions", 0, "");
    let id = step.segment(3);
    let action = step.body.clone();
    let mut refused = Exchange::json(
        &step.request,
        action.clone(),
        &json!({"is_accepted":true,"reason":"revision-conflict"}),
    );
    refused.status = 409;
    mock_calls(vec![step, refused], async move |client| {
        let good = client.app_action(None, &id, &action).await;
        assert_eq!(good["is_accepted"], true);
        let refused = client.app_action(None, &id, &action).await;
        assert_eq!(refused["is_accepted"], false);
        assert_eq!(refused["reason"], "revision-conflict");
        assert_eq!(refused["http_status"], 409);
    })
    .await;
}

#[tokio::test]
async fn browser_launch_keeps_the_receipt_in_the_fragment() {
    let step = Exchange::recorded("POST /v1/web/launches", 0, "");
    let absent = Exchange::json(&step.request, Value::Null, &json!({}));
    mock_calls(vec![step, absent], async move |client| {
        let launch = client
            .mcp_app_url("session one", "iteration", 3)
            .await
            .unwrap();
        let (_, fragment) = launch.split_once("/#").unwrap();
        assert!(fragment.starts_with("launch=%5Bredacted%5D&gw="));
        assert!(fragment.ends_with("&open=%23%2Fs%2Fsession%2520one%3Fapp%3Diteration%252F3"));
        assert!(matches!(
            client.mcp_app_url("session one", "iteration", 3).await,
            Err(Error::Http(_))
        ));
    })
    .await;
}
