use serde_json::{Value, json};
use std::{path::PathBuf, sync::LazyLock, time::Duration};
use tokio::{
    io::{AsyncReadExt, AsyncWriteExt},
    net::TcpListener,
    sync::oneshot,
    time::timeout,
};
use vis_tui_wire::{
    ActivityExport, Client, Error, Target,
    model::{
        ClientLease, ClientLeaseRequest, MIN_CLIENT_PROTOCOL, MIN_GATEWAY_PROTOCOL, PROTOCOL,
        RuntimeList, SessionCreateRequest,
    },
    navigator::{Mutation, Query},
};

const GATEWAY: &str = include_str!("../../../../../contract/fixtures/gateway-answers.json");

fn answers() -> Value {
    serde_json::from_str::<Value>(GATEWAY).unwrap()["answers"].clone()
}

#[test]
fn reads_the_contracts_startup_answers() {
    let rows = answers();
    let lease: ClientLease = serde_json::from_value(rows["POST /v1/clients"].clone()).unwrap();
    let runtimes: RuntimeList = serde_json::from_value(rows["GET /v1/runtimes"].clone()).unwrap();
    assert!(!lease.client_id.is_empty());
    assert!(!runtimes.runtimes[0].display_name.is_empty());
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
async fn http_uses_bearer_lease_and_protocol_headers() {
    let server = TcpListener::bind("127.0.0.1:0").await.unwrap();
    let address = server.local_addr().unwrap();
    let fixture = answers();
    let id = fixture["POST /v1/clients"]["client_id"]
        .as_str()
        .unwrap()
        .to_owned();
    let protocol = json!({"protocol":PROTOCOL, "min_client":MIN_CLIENT_PROTOCOL, "min_gateway":MIN_GATEWAY_PROTOCOL, "version":null, "build":null});
    let (release, released) = oneshot::channel();
    let mock = tokio::spawn(async move {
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
        client.release().await.unwrap();
        released.await.unwrap();
    })
    .await
    .unwrap();
    mock.abort();
}

// Answers of routes outside the SDK catalog, such as the browser launch.
static ANSWERS: LazyLock<Value> = LazyLock::new(|| {
    let text = include_str!("../../../../../contract/fixtures/gateway-answers.json");
    serde_json::from_str(text).unwrap()
});

static EXCHANGES: LazyLock<Value> = LazyLock::new(|| {
    let text = include_str!("../../../../../contract/fixtures/sdk-exchanges.json");
    serde_json::from_str(text).unwrap()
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
            &json!({"status":"ok", "id":"test", "protocol":json!({"protocol":PROTOCOL, "min_client":MIN_CLIENT_PROTOCOL, "min_gateway":MIN_GATEWAY_PROTOCOL, "version":null, "build":null})}),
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

const SESSION_BASELINE: &str = "?include=resume%2Cqueued%2Ctranscript%2Clive_views%2Cinput_views%2Cmodel%2Cslashes%2Ckeybindings&channel=tui&limit=10&attachments=descriptors&summary=true";

#[tokio::test]
async fn repeated_create_takes_the_unanswered_key_once() {
    let mut recorded = Exchange::recorded("POST /v1/sessions", 0, SESSION_BASELINE);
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
async fn session_create_sends_the_group_and_launch_options() {
    let mut created = Exchange::recorded("POST /v1/sessions", 0, SESSION_BASELINE);
    let group = "e16dc963-9bfe-4fd8-86c7-180c7b1ea135";
    let project = "a43e2fd6-ecf0-4202-8aca-dbfc0e447496";
    created.body["group_id"] = json!(group);
    created.body["project_id"] = json!(project);
    created.body["sources"] = json!(["project"]);
    created.body["extensions"] = json!([]);
    created.body["tools"] = json!(["-sample.read_*"]);
    let options = SessionCreateRequest {
        group_id: Some(group.into()),
        project_id: Some(project.into()),
        sources: Some(vec!["project".into()]),
        extensions: Some(vec![]),
        tools: Some(vec!["-sample.read_*".into()]),
        ..serde_json::from_value(created.body.clone()).unwrap()
    };
    let id = created.value()["id"].as_str().unwrap().to_owned();
    mock_calls(vec![created], async |client| {
        let session = client.create_session(&options).await.unwrap();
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
    // Same UTF-8 input and invalid receipts as the client fixture.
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
async fn reads_keybindings_and_treats_an_absent_route_as_empty() {
    let step = Exchange::recorded("GET /v1/sessions/:sid", 0, "");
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
async fn ensures_the_project_at_a_root() {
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
async fn browser_launch_keeps_the_receipt_in_the_fragment() {
    let launch = &ANSWERS["answers"]["POST /v1/web/launches"];
    let step = Exchange::json("POST /v1/web/launches", Value::Null, launch);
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

// An MCP edit names the saved env values that stay. The body uses only keys of the
// `mcp_server_write` schema.
#[tokio::test]
async fn mcp_edit_names_the_saved_values_that_stay() {
    use vis_tui_wire::settings::{McpChange, Scope};
    let schema: Value =
        serde_json::from_str(include_str!("../../../../../contract/schema/gateway.json")).unwrap();
    let body = json!({"name":"docs","server":{"transport":"stdio","command":"tool","env":{"C":"new"}},
        "keep_env":["A"],"scope":"global"});
    let allowed = &schema["$defs"]["mcp_server_write"]["properties"];
    for key in body.as_object().unwrap().keys() {
        assert!(allowed.get(key).is_some(), "{key} is not in the schema");
    }
    let row = json!({"name":"docs","transport":"stdio","enabled":true,"is_connected":false,"status":"connecting","is_managed":true,"env_names":["A","C"]});
    let step = Exchange::json("POST /v1/mcp/servers", body.clone(), &row);
    mock_calls(vec![step], async move |client| {
        let answer = client
            .change_mcp(
                Scope {
                    name: "global",
                    target_id: None,
                },
                "docs",
                McpChange::Edit {
                    server: &body["server"],
                    keep_env: &["A".to_owned()],
                    keep_headers: &[],
                },
            )
            .await
            .unwrap();
        assert_eq!(answer["env_names"], json!(["A", "C"]));
    })
    .await;
}

#[tokio::test]
async fn reads_the_requested_file_window_from_the_session_gateway() {
    let path = "/remote/c++/a b.rs";
    let window = json!({"kind":"text","path":path,"size_bytes":300,"first_line":41,"line":42,"lines":["before","here"],"is_truncated":false});
    let step = Exchange::json(
        "GET /v1/sessions/remote-session/fs/file?path=%2Fremote%2Fc%2B%2B%2Fa+b.rs&line=42",
        Value::Null,
        &window,
    );
    mock_calls(vec![step], async move |client| {
        assert_eq!(
            client
                .session_file("remote-session", path, Some(42))
                .await
                .unwrap(),
            window
        );
    })
    .await;
}

#[tokio::test]
async fn alibaba_sign_ins_send_the_purpose_and_the_access_key_fields() {
    use vis_tui_wire::settings::{AuthOwner, AuthStep};
    let root = "/v1/providers/alibaba-coding-plan";
    let steps = vec![
        Exchange::json(
            &format!("POST {root}/auth/start"),
            json!({"purpose":"console"}),
            &json!({"kind":"pkce","flow_id":"f1","purpose":"console"}),
        ),
        Exchange::json(
            &format!("POST {root}/logout"),
            json!({"purpose":"console"}),
            &json!({"status":"logged-out"}),
        ),
        Exchange::json(
            &format!("POST {root}/auth/start"),
            Value::Null,
            &json!({"kind":"api-key","flow_id":"f2"}),
        ),
        Exchange::json(
            &format!("POST {root}/auth/complete"),
            json!({"flow_id":"f2","api_key":"sk-1","access_key_id":"LTAI1","access_key_secret":"s3"}),
            &json!({"status":"ok"}),
        ),
    ];
    mock_calls(steps, async move |client| {
        let owner = AuthOwner::Provider("alibaba-coding-plan");
        let start = |purpose| AuthStep::Start {
            session: None,
            purpose,
        };
        assert_eq!(
            client
                .settings_auth(owner, start(Some("console")))
                .await
                .unwrap()["flow_id"],
            "f1"
        );
        let logout = AuthStep::Logout {
            session: None,
            purpose: Some("console"),
        };
        assert_eq!(
            client.settings_auth(owner, logout).await.unwrap()["status"],
            "logged-out"
        );
        assert_eq!(
            client.settings_auth(owner, start(None)).await.unwrap()["flow_id"],
            "f2"
        );
        let fields = [
            ("access_key_id".to_owned(), "LTAI1".to_owned()),
            ("access_key_secret".to_owned(), "s3".to_owned()),
        ];
        let key = AuthStep::ApiKey {
            flow_id: "f2",
            key: "sk-1",
            fields: &fields,
        };
        assert_eq!(
            client.settings_auth(owner, key).await.unwrap()["status"],
            "ok"
        );
    })
    .await;
}

#[tokio::test]
async fn a_confirm_account_answer_sends_the_persons_choice() {
    use vis_tui_wire::settings::{AuthOwner, AuthStep};
    let root = "/v1/providers/openai-codex/accounts/9b8a7c6d-5e4f-4a3b-8c2d-1e0f9a8b7c6d";
    let asked = json!({"status":"confirm-account","account":"5f1c2a3e-8d4b-4c6a-9e1f-0a2b3c4d5e6f","label":"work"});
    let steps = vec![
        Exchange::json(
            &format!("POST {root}/auth/poll"),
            json!({"flow_id":"f1"}),
            &asked,
        ),
        Exchange::json(
            &format!("POST {root}/auth/complete"),
            json!({"flow_id":"f1","confirm":"new"}),
            &json!({"status":"ok"}),
        ),
        Exchange::json(
            &format!("POST {root}/auth/complete"),
            json!({"flow_id":"f2","confirm":"same"}),
            &json!({"status":"ok"}),
        ),
    ];
    mock_calls(steps, async move |client| {
        let owner = AuthOwner::Account("openai-codex", "9b8a7c6d-5e4f-4a3b-8c2d-1e0f9a8b7c6d");
        let polled = client
            .settings_auth(owner, AuthStep::Poll { flow_id: "f1" })
            .await
            .unwrap();
        assert_eq!(polled, asked);
        for (flow_id, same) in [("f1", false), ("f2", true)] {
            let done = client
                .settings_auth(owner, AuthStep::Confirm { flow_id, same })
                .await
                .unwrap();
            assert_eq!(done["status"], "ok");
        }
    })
    .await;
}

const ACCOUNTS: &str = include_str!("../../../../../contract/fixtures/provider-accounts.json");

#[test]
fn pin_text_reads_and_prints_as_the_contract_says() {
    use vis_tui_wire::settings::Pin;
    let fixture: Value = serde_json::from_str(ACCOUNTS).unwrap();
    for case in fixture["pins"].as_array().unwrap() {
        let text = case["text"].as_str().unwrap();
        let pin = Pin::parse(text);
        let want = &case["pin"];
        if want.is_null() {
            assert_eq!(pin, None, "{text}");
            continue;
        }
        let pin = pin.unwrap_or_else(|| panic!("{text} is a pin"));
        assert_eq!(pin.provider, want["provider"], "{text}");
        assert_eq!(pin.label.as_deref(), want["label"].as_str(), "{text}");
        assert_eq!(pin.model, want["model"], "{text}");
        assert_eq!(pin.to_string(), text);
    }
}

#[tokio::test]
async fn account_routes_name_the_chosen_account_and_never_retry_on_another() {
    use vis_tui_wire::settings::{AuthOwner, AuthStep};
    let fixture: Value = serde_json::from_str(ACCOUNTS).unwrap();
    let account = fixture["row"]["accounts"][1]["account"]
        .as_str()
        .unwrap()
        .to_owned();
    let root = format!("/v1/providers/openai-codex/accounts/{account}");
    let mut refused = Exchange::json(
        "POST /v1/providers/openai-codex/accounts",
        fixture["add"].clone(),
        &json!({"error":{"code":"not_implemented","message":"Not Implemented"}}),
    );
    refused.status = 501;
    let steps = vec![
        Exchange::json(
            "POST /v1/providers/openai-codex/accounts",
            fixture["add"].clone(),
            &fixture["row"]["accounts"][1],
        ),
        Exchange::json(
            &format!("POST {root}/auth/start"),
            Value::Null,
            &json!({"kind":"device","flow_id":"f1"}),
        ),
        Exchange::json(
            &format!("POST {root}/auth/poll"),
            json!({"flow_id":"f1"}),
            &json!({"status":"ok"}),
        ),
        Exchange::json(
            &format!("POST {root}/logout"),
            Value::Null,
            &json!({"status":"logged-out"}),
        ),
        Exchange::json(
            &format!("GET {root}/limits"),
            Value::Null,
            &json!({"report":{"dynamic":{"limits":[]}}}),
        ),
        refused,
    ];
    mock_calls(steps, async move |client| {
        let added = client
            .add_provider_account("openai-codex", "private")
            .await
            .unwrap();
        assert_eq!(added["account"], account.as_str());
        let owner = AuthOwner::Account("openai-codex", &account);
        let start = AuthStep::Start {
            session: None,
            purpose: None,
        };
        assert_eq!(
            client.settings_auth(owner, start).await.unwrap()["flow_id"],
            "f1"
        );
        let poll = AuthStep::Poll { flow_id: "f1" };
        assert_eq!(
            client.settings_auth(owner, poll).await.unwrap()["status"],
            "ok"
        );
        let logout = AuthStep::Logout {
            session: None,
            purpose: None,
        };
        assert_eq!(
            client.settings_auth(owner, logout).await.unwrap()["status"],
            "logged-out"
        );
        let limits = client
            .provider_account_limits("openai-codex", &account)
            .await
            .unwrap();
        assert!(limits["report"]["dynamic"]["limits"].is_array());
        let error = client
            .add_provider_account("openai-codex", "private")
            .await
            .unwrap_err();
        assert!(error.is_not_implemented(), "{error:?}");
    })
    .await;
}

#[tokio::test]
async fn a_model_pin_names_the_chosen_account_and_auto_clears_it() {
    let fixture: Value = serde_json::from_str(ACCOUNTS).unwrap();
    let account = fixture["row"]["accounts"][1]["account"]
        .as_str()
        .unwrap()
        .to_owned();
    let pin = json!({"provider":"openai-codex","model":"gpt-5","account":account});
    let mut unknown = Exchange::json(
        "PATCH /v1/sessions/s/model",
        json!({"provider":"openai-codex","model":"gpt-5","account":"gone"}),
        &json!({"error":{"code":"unknown-account","message":"The provider has no account with this id."}}),
    );
    unknown.status = 404;
    let steps = vec![
        Exchange::json(
            "PATCH /v1/sessions/s/model",
            pin.clone(),
            &json!({"model":pin}),
        ),
        Exchange::json(
            "PATCH /v1/sessions/s/model",
            json!({"provider":null,"model":null}),
            &json!({"model":null}),
        ),
        unknown,
    ];
    mock_calls(steps, async move |client| {
        let answer = client
            .change_session_model("s", Some(("openai-codex", "gpt-5")), Some(&account))
            .await
            .unwrap();
        assert_eq!(answer["model"]["account"], account.as_str());
        let auto = client.change_session_model("s", None, None).await.unwrap();
        assert!(auto["model"].is_null());
        // A refused account is an error for the person; the client never tries another.
        assert!(
            client
                .change_session_model("s", Some(("openai-codex", "gpt-5")), Some("gone"))
                .await
                .is_err()
        );
    })
    .await;
}
