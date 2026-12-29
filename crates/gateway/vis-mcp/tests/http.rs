use serde_json::{Value, json};
use std::{
    collections::VecDeque,
    future::Future,
    pin::{Pin, pin},
    sync::{
        Arc,
        atomic::{AtomicBool, AtomicU8, AtomicUsize, Ordering},
    },
    task::{Context, Poll, Waker},
};
use vis_codec::lock::Lock;
use vis_contract::{config::McpServer, mcp::McpMethod};
use vis_gateway_core::{
    mcp::{Definition, FormAnswer, Root, Sampled},
    ports::{BoxFuture, Spawner},
    testing::{InlineSpawner, ManualClock, ready},
};
use vis_llm_providers::ports::{
    Abort, ByteStream, Header, Headers, HttpPort, HttpRequest, HttpResponse, Method, PortError,
};
use vis_mcp::HttpMcp;

struct Bytes(VecDeque<Vec<u8>>);
impl ByteStream for Bytes {
    fn poll_chunk(
        mut self: Pin<&mut Self>,
        _: &mut Context<'_>,
    ) -> Poll<Option<Result<Vec<u8>, PortError>>> {
        Poll::Ready(self.0.pop_front().map(Ok))
    }
}
struct Stop;
impl Abort for Stop {
    fn abort(&self) {}
}

fn response(status: u16, headers: &[(&str, &str)], data: &[u8]) -> HttpResponse {
    HttpResponse {
        status,
        headers: headers
            .iter()
            .map(|(k, v)| (*k, v.to_string()))
            .collect::<Headers>(),
        chunks: Box::pin(Bytes(data.chunks(13).map(<[u8]>::to_vec).collect())),
        abort: Box::new(Stop),
    }
}

#[derive(Default)]
struct Peer {
    requests: Lock<Vec<String>>,
    cursor: AtomicBool,
}
impl HttpPort for Peer {
    fn send(&self, r: HttpRequest) -> BoxFuture<'_, Result<HttpResponse, PortError>> {
        Box::pin(async move {
            assert_eq!(r.method, Method::Post);
            if r.url.ends_with("/auth") {
                return Ok(response(
                    401,
                    &[("www-authenticate", "Bearer realm=fixture")],
                    &[],
                ));
            }
            let m: Value = serde_json::from_slice(&r.body).unwrap();
            let method = m["method"].as_str().unwrap();
            self.requests.lock().push(method.into());
            if method == "server/discover" {
                assert_eq!(r.headers.get(Header::McpMethod).unwrap(), method);
                return Ok(response(200, &[("content-type", "application/json")],
                    json!({"jsonrpc":"2.0","id":m["id"],"error":{"code":-32601,"message":"Method not found"}}).to_string().as_bytes()));
            }
            if method == "initialize" {
                assert!(!r.headers.has(Header::McpProtocolVersion));
                assert!(!r.headers.has(Header::McpSessionId));
            } else {
                assert_eq!(r.headers.get(Header::McpSessionId).unwrap(), "example");
                assert_eq!(
                    r.headers.get(Header::McpProtocolVersion).unwrap(),
                    "2025-06-18"
                );
            }
            let result = match method {
                "initialize" => json!({"protocolVersion":"2025-06-18","capabilities":{"tools":{}}}),
                "notifications/initialized" => return Ok(response(202, &[], &[])),
                "tools/list" => {
                    if self.cursor.swap(true, Ordering::SeqCst) {
                        assert_eq!(m["params"]["cursor"], "more");
                        json!({"tools":[{"name":"second"}]})
                    } else {
                        json!({"tools":[{"name":"echo"}],"nextCursor":"more"})
                    }
                }
                "tools/call" => {
                    json!({"content":[{"type":"text","text":m["params"]["arguments"]["text"]}]})
                }
                _ => panic!("unexpected method"),
            };
            let payload = json!({"jsonrpc":"2.0","id":m["id"],"result":result}).to_string();
            if method == "tools/call" {
                return Ok(response(200,&[("content-type","text/event-stream")],format!("event: message\ndata: {{\"jsonrpc\":\"2.0\",\"method\":\"notifications/progress\"}}\n\ndata: {payload}\n\n").as_bytes()));
            }
            Ok(response(
                200,
                &[
                    ("content-type", "application/json"),
                    ("mcp-session-id", "example"),
                ],
                payload.as_bytes(),
            ))
        })
    }
}

fn def(path: &str, transport: &str) -> Definition {
    Definition {
        name: "fixture".into(),
        managed: true,
        spec: McpServer::read(
            &json!({"url":format!("http://127.0.0.1:19001/{path}"),"transport":transport}),
        )
        .unwrap(),
    }
}

#[test]
fn streamable_handshake_catalog_tool_call_and_bearer_refusal() {
    let peer = Arc::new(Peer::default());
    let host = HttpMcp::new(peer.clone(), Arc::new(ManualClock::default()));
    let c = ready(host.connect(&def("mcp", "streamable_http"))).unwrap();
    assert_eq!(c.catalog().tools.len(), 2);
    let result = ready(c.call(
        McpMethod::CallTool,
        json!({"name":"echo","arguments":{"text":"hello"}}),
    ))
    .unwrap();
    assert_eq!(result["content"][0]["text"], "hello");
    assert_eq!(
        &peer.requests.lock()[..2],
        ["server/discover", "initialize"]
    );
    assert_eq!(peer.requests.lock().len(), 6);
    let auth = ready(host.connect(&def("auth", "streamable_http"))).unwrap();
    assert!(auth.catalog().needs_auth);
    assert!(auth.catalog().tools.is_empty());
}

#[derive(Default)]
struct TaskPeer {
    calls: Lock<Vec<String>>,
    wrong_task: AtomicBool,
}

impl HttpPort for TaskPeer {
    fn send(&self, request: HttpRequest) -> BoxFuture<'_, Result<HttpResponse, PortError>> {
        Box::pin(async move {
            let frame: Value = serde_json::from_slice(&request.body).unwrap();
            let method = frame["method"].as_str().unwrap();
            let params = &frame["params"];
            let meta = &params["_meta"];
            assert_eq!(
                request.headers.get(Header::McpProtocolVersion).unwrap(),
                "2026-07-28"
            );
            assert_eq!(request.headers.get(Header::McpMethod).unwrap(), method);
            assert!(!request.headers.has(Header::McpSessionId));
            assert_eq!(
                meta["io.modelcontextprotocol/protocolVersion"],
                "2026-07-28"
            );
            assert_eq!(
                meta["io.modelcontextprotocol/clientCapabilities"]["extensions"]["io.modelcontextprotocol/tasks"],
                json!({})
            );
            assert_eq!(meta["io.modelcontextprotocol/clientInfo"]["name"], "vis");
            self.calls.lock().push(method.into());
            let result = match method {
                "server/discover" => {
                    json!({"supportedVersions":["2026-07-28"],"capabilities":{"tools":{}}})
                }
                "tools/list" => json!({"tools":[
                    {"name":"café","inputSchema":{"properties":{
                        "settings":{"properties":{
                            "text":{"type":"string","x-mcp-header":"Text"},
                            "count":{"type":"integer","x-mcp-header":"Count"},
                            "enabled":{"type":"boolean","x-mcp-header":"Enabled"},
                            "absent":{"type":"string","x-mcp-header":"Absent"}
                        }}}}},
                    {"name":"duplicate","inputSchema":{"properties":{
                        "a":{"type":"string","x-mcp-header":"A"},
                        "b":{"type":"string","x-mcp-header":"a"}
                    }}},
                    {"name":"not-a-property","inputSchema":{"items":{"properties":{
                        "a":{"type":"string","x-mcp-header":"A"}
                    }}}},
                    {"name":"invalid-name","inputSchema":{"properties":{
                        "a":{"type":"string","x-mcp-header":"Bad Name"}
                    }}}
                ]}),
                "tools/call" => {
                    assert_eq!(
                        request.headers.get(Header::McpName).unwrap(),
                        "=?base64?Y2Fmw6k=?="
                    );
                    assert_eq!(
                        request.headers.get_named("mcp-param-text").unwrap(),
                        "=?base64?IGhpIA==?="
                    );
                    assert_eq!(request.headers.get_named("mcp-param-count").unwrap(), "-2");
                    assert_eq!(
                        request.headers.get_named("mcp-param-enabled").unwrap(),
                        "false"
                    );
                    assert!(request.headers.get_named("mcp-param-absent").is_none());
                    assert_eq!(params["name"], "café");
                    // The caller keeps its own words. The words of Vis stay true.
                    assert_eq!(meta["progressToken"], "caller");
                    json!({"resultType":"task","taskId":"fixture","status":"working","pollIntervalMs":1})
                }
                "tasks/get" => {
                    assert_eq!(params["taskId"], "fixture");
                    let id = if self.wrong_task.load(Ordering::SeqCst) {
                        "other"
                    } else {
                        "fixture"
                    };
                    json!({"taskId":id,"status":"completed","result":{"content":[{"type":"text","text":"done"}]}})
                }
                "tasks/cancel" => {
                    assert_eq!(params["taskId"], "fixture");
                    json!({"taskId":"fixture","status":"cancelled"})
                }
                _ => panic!("Unexpected MCP method: {method}"),
            };
            let payload = json!({"jsonrpc":"2.0","id":frame["id"],"result":result}).to_string();
            Ok(response(
                200,
                &[("content-type", "application/json")],
                payload.as_bytes(),
            ))
        })
    }
}

#[test]
fn stateless_task_polls_with_a_floor_and_returns_only_its_result() {
    let peer = Arc::new(TaskPeer::default());
    let clock = Arc::new(ManualClock::default());
    let host = HttpMcp::new(peer.clone(), clock.clone()).with_spawner(Arc::new(InlineSpawner));
    let conn = ready(host.connect(&def("mcp", "streamable_http"))).unwrap();
    assert_eq!(conn.catalog().tools.len(), 1);
    assert_eq!(conn.catalog().tools[0]["name"], "café");
    let mut context = Context::from_waker(Waker::noop());
    let request = json!({
        "name":"café",
        "arguments":{"settings":{"text":" hi ","count":-2,"enabled":false}},
        "_meta":{"progressToken":"caller","io.modelcontextprotocol/protocolVersion":"other"},
    });
    for wrong_task in [false, true] {
        peer.wrong_task.store(wrong_task, Ordering::SeqCst);
        let mut call = pin!(conn.call(McpMethod::CallTool, request.clone()));
        assert!(call.as_mut().poll(&mut context).is_pending());
        clock.advance(99);
        assert!(call.as_mut().poll(&mut context).is_pending());
        assert_eq!(peer.calls.lock().last().unwrap(), "tools/call");
        clock.advance(1);
        match call.as_mut().poll(&mut context) {
            Poll::Ready(Ok(result)) if !wrong_task => {
                assert_eq!(result["content"][0]["text"], "done")
            }
            Poll::Ready(Err(error)) if wrong_task => {
                assert_eq!(error.envelope()["error"]["type"], "rpc-invalid-response")
            }
            result => panic!("Unexpected task result: {result:?}"),
        }
        assert_eq!(peer.calls.lock().last().unwrap(), "tasks/get");
    }
    assert_eq!(&peer.calls.lock()[..2], ["server/discover", "tools/list"]);
    assert!(!peer.calls.lock().iter().any(|name| name == "tasks/cancel"));
    let mut pending = conn.call(McpMethod::CallTool, request);
    assert!(pending.as_mut().poll(&mut context).is_pending());
    drop(pending);
    assert_eq!(peer.calls.lock().last().unwrap(), "tasks/cancel");
}

struct CrossOrigin(AtomicUsize);
impl HttpPort for CrossOrigin {
    fn send(&self, r: HttpRequest) -> BoxFuture<'_, Result<HttpResponse, PortError>> {
        Box::pin(async move {
            self.0.fetch_add(1, Ordering::SeqCst);
            assert_eq!(r.method, Method::Get);
            Ok(response(
                200,
                &[("content-type", "text/event-stream")],
                b"event: endpoint\ndata: http://127.0.0.1:19002/other\n\n",
            ))
        })
    }
}

#[test]
fn legacy_sse_never_posts_credentials_to_an_endpoint_at_another_origin() {
    let peer = Arc::new(CrossOrigin(AtomicUsize::new(0)));
    let host = HttpMcp::new(peer.clone(), Arc::new(ManualClock::default()));
    let mut definition = def("mcp", "sse");
    let headers = [("authorization".into(), "Bearer fixture-private".into())];
    definition.spec.remote_mut().unwrap().headers = Some(headers.into());
    assert!(ready(host.connect(&definition)).is_err());
    assert_eq!(peer.0.load(Ordering::SeqCst), 1);
}

struct FormPeer {
    calls: Lock<Vec<String>>,
    task_mode: bool,
    asked: Value,
}

impl HttpPort for FormPeer {
    fn send(&self, r: HttpRequest) -> BoxFuture<'_, Result<HttpResponse, PortError>> {
        Box::pin(async move {
            let frame: Value = serde_json::from_slice(&r.body).unwrap();
            let method = frame["method"].as_str().unwrap();
            let params = &frame["params"];
            let ask = &self.asked;
            let result = match method {
                "server/discover" => json!({"supportedVersions":["2026-07-28"],"capabilities":{}}),
                "tools/call" if self.task_mode => {
                    json!({"resultType":"task","taskId":"job","status":"input_required","pollIntervalMs":100,"inputRequests":{"form":ask}})
                }
                "tools/call" if params["requestState"].is_null() => {
                    assert!(params["_meta"]["io.modelcontextprotocol/clientCapabilities"]["elicitation"]["form"].is_object());
                    json!({"resultType":"input_required","requestState":{"key":"fixture"},"inputRequests":{"form":ask}})
                }
                "tools/call" => {
                    assert_eq!(params["name"], "fixture");
                    assert_eq!(params["arguments"], json!({"x":1}));
                    assert_eq!(params["requestState"], json!({"key":"fixture"}));
                    assert_eq!(
                        params["inputResponses"]["form"],
                        json!({"action":"accept","content":{"value":"d"}})
                    );
                    json!({"resultType":"complete","content":[]})
                }
                "tasks/update" => {
                    assert_eq!(params["taskId"], "job");
                    assert_eq!(
                        params["inputResponses"]["form"],
                        json!({"action":"accept","content":{"value":"d"}})
                    );
                    json!({"taskId":"job","status":"working"})
                }
                "tasks/get"
                    if self
                        .calls
                        .lock()
                        .last()
                        .is_some_and(|s| s == "tasks/update") =>
                {
                    json!({"taskId":"job","status":"input_required","pollIntervalMs":100,"inputRequests":{"form":ask}})
                }
                "tasks/get" => json!({"taskId":"job","status":"completed","result":{"content":[]}}),
                _ => panic!("Unexpected MCP method: {method}"),
            };
            self.calls.lock().push(method.into());
            let payload = json!({"jsonrpc":"2.0","id":frame["id"],"result":result}).to_string();
            Ok(response(
                200,
                &[("content-type", "application/json")],
                payload.as_bytes(),
            ))
        })
    }
}

#[derive(Default)]
struct Answers(AtomicUsize);

impl vis_gateway_core::mcp::CallInput for Answers {
    fn form(&self, params: Value) -> vis_gateway_core::services::ApiFuture<'_, FormAnswer> {
        Box::pin(async move {
            assert_eq!(params["message"], "One value");
            self.0.fetch_add(1, Ordering::SeqCst);
            Ok(FormAnswer::Accept {
                content: serde_json::Map::from_iter([("value".into(), json!("d"))]),
            })
        })
    }
}

#[test]
fn modern_forms_replay_request_state_and_answer_task_inputs_once() {
    for task_mode in [false, true] {
        let peer = Arc::new(FormPeer {
            calls: Lock::default(),
            task_mode,
            asked: json!({"method":"elicitation/create","params":{"message":"One value","requestedSchema":{"type":"object"}}}),
        });
        let clock = Arc::new(ManualClock::default());
        let host = HttpMcp::new(peer.clone(), clock.clone());
        let conn = ready(host.connect(&def("mcp", "streamable_http"))).unwrap();
        let answers = Answers::default();
        let mut call = conn.call_with_input(
            McpMethod::CallTool,
            json!({"name":"fixture","arguments":{"x":1}}),
            Some(&answers),
        );
        let mut context = Context::from_waker(Waker::noop());
        let result = if task_mode {
            assert!(call.as_mut().poll(&mut context).is_pending());
            assert_eq!(
                &*peer.calls.lock(),
                &["server/discover", "tools/call", "tasks/update", "tasks/get"]
            );
            clock.advance(100);
            ready(call)
        } else {
            ready(call)
        }
        .unwrap();
        assert_eq!(result["content"], json!([]));
        assert_eq!(answers.0.load(Ordering::SeqCst), 1);
    }
}

#[test]
fn modern_server_cannot_open_an_undeclared_input() {
    let peer = Arc::new(FormPeer {
        calls: Lock::default(),
        task_mode: false,
        asked: json!({"method":"sampling/createMessage","params":{"message":"One value"}}),
    });
    let host = HttpMcp::new(peer.clone(), Arc::new(ManualClock::default()));
    let conn = ready(host.connect(&def("mcp", "streamable_http"))).unwrap();
    let answers = Answers::default();
    let error = ready(conn.call_with_input(
        McpMethod::CallTool,
        json!({"name":"fixture"}),
        Some(&answers),
    ))
    .unwrap_err();
    assert_eq!(error.envelope()["error"]["type"], "protocol");
    assert_eq!(answers.0.load(Ordering::SeqCst), 0);
    assert_eq!(&*peer.calls.lock(), &["server/discover", "tools/call"]);
}

// The listener is not Send. This test runs it on its own thread.
thread_local! {
    static TASK: std::cell::RefCell<Option<BoxFuture<'static, ()>>> =
        const { std::cell::RefCell::new(None) };
}

struct LocalTask;
impl Spawner for LocalTask {
    fn spawn(&self, work: BoxFuture<'static, ()>) {
        assert!(TASK.replace(Some(work)).is_none());
    }
}
impl LocalTask {
    fn step(&self) -> Poll<()> {
        TASK.with_borrow_mut(|task| {
            let result = task
                .as_mut()
                .expect("listener task")
                .as_mut()
                .poll(&mut Context::from_waker(Waker::noop()));
            if result.is_ready() {
                task.take();
            }
            result
        })
    }
}

#[derive(Default)]
struct ListenPeer {
    replies: Lock<Vec<Value>>,
    calls: Lock<Vec<Value>>,
    stopped: Arc<AtomicBool>,
    resume: bool,
    direct: bool,
    resume_gets: AtomicU8,
    /// The connection of a call breaks after these bytes.
    cut: Option<&'static str>,
    /// The first connections after the break that fail.
    refused_gets: u8,
}

/// A stream whose connection breaks after its bytes.
struct CutStream(Option<Vec<u8>>);
impl ByteStream for CutStream {
    fn poll_chunk(
        mut self: Pin<&mut Self>,
        _: &mut Context<'_>,
    ) -> Poll<Option<Result<Vec<u8>, PortError>>> {
        Poll::Ready(Some(self.0.take().ok_or(PortError::Transport)))
    }
}

struct OpenStream(Option<Vec<u8>>);
impl ByteStream for OpenStream {
    fn poll_chunk(
        mut self: Pin<&mut Self>,
        _: &mut Context<'_>,
    ) -> Poll<Option<Result<Vec<u8>, PortError>>> {
        self.0
            .take()
            .map_or(Poll::Pending, |bytes| Poll::Ready(Some(Ok(bytes))))
    }
}

struct WatchAbort(Arc<AtomicBool>);
impl Abort for WatchAbort {
    fn abort(&self) {
        self.0.store(true, Ordering::SeqCst);
    }
}

impl HttpPort for ListenPeer {
    fn send(&self, req: HttpRequest) -> BoxFuture<'_, Result<HttpResponse, PortError>> {
        Box::pin(async move {
            if req.method == Method::Get {
                assert_eq!(req.url, "http://127.0.0.1:19001/listen");
                assert_eq!(req.headers.get(Header::McpSessionId).unwrap(), "fixture");
                assert_eq!(
                    req.headers.get(Header::McpProtocolVersion).unwrap(),
                    "2025-11-25"
                );
                assert_eq!(
                    req.headers.get(Header::Accept).unwrap(),
                    "text/event-stream"
                );
                if self.resume {
                    let attempt = self.resume_gets.load(Ordering::SeqCst);
                    self.resume_gets.store(attempt + 1, Ordering::SeqCst);
                    assert_eq!(req.headers.get(Header::LastEventId).unwrap(), "call-2");
                    if attempt < self.refused_gets {
                        return Err(PortError::Transport);
                    }
                    let events = if attempt == 0 {
                        "id: call-2\n\n".to_owned()
                    } else {
                        format!(
                            "data: {}\n\n",
                            json!({"jsonrpc":"2.0","id":self.calls.lock()[0],"result":{"content":[]}})
                        )
                    };
                    return Ok(response(
                        200,
                        &[("content-type", "text/event-stream")],
                        events.as_bytes(),
                    ));
                }
                assert!(!req.headers.has(Header::LastEventId));
                let request = elicitation();
                return Ok(HttpResponse {
                    status: 200,
                    headers: [(Header::ContentType, "text/event-stream".into())].into(),
                    chunks: Box::pin(OpenStream(Some(
                        format!("data: {request}\n\n").into_bytes(),
                    ))),
                    abort: Box::new(WatchAbort(self.stopped.clone())),
                });
            }
            assert_eq!(req.method, Method::Post);
            let frame: Value = serde_json::from_slice(&req.body).unwrap();
            let id = &frame["id"];
            let body = match frame["method"].as_str() {
                Some("server/discover") => {
                    json!({"jsonrpc":"2.0","id":id,"error":{"code":-32601,"message":"Method not found"}})
                }
                Some("initialize") => {
                    assert!(frame["params"]["capabilities"]["elicitation"]["form"].is_object());
                    json!({"jsonrpc":"2.0","id":id,"result":{"capabilities":{}}})
                }
                Some("notifications/initialized") => return Ok(response(202, &[], &[])),
                Some("tools/call") => {
                    self.calls.lock().push(id.clone());
                    if let Some(bytes) = self.cut {
                        return Ok(HttpResponse {
                            status: 200,
                            headers: [(Header::ContentType, "text/event-stream".into())].into(),
                            chunks: Box::pin(CutStream(Some(bytes.into()))),
                            abort: Box::new(Stop),
                        });
                    }
                    if self.resume {
                        return Ok(response(
                            200,
                            &[("content-type", "text/event-stream")],
                            b"id: call-2\nretry: 25\n\n",
                        ));
                    }
                    return Ok(HttpResponse {
                        status: 200,
                        headers: [(Header::ContentType, "text/event-stream".into())].into(),
                        chunks: Box::pin(OpenStream(
                            self.direct
                                .then(|| format!("data: {}\n\n", elicitation()).into_bytes()),
                        )),
                        abort: Box::new(Stop),
                    });
                }
                None => {
                    assert_eq!(req.url, "http://127.0.0.1:19001/listen");
                    assert_eq!(req.headers.get(Header::McpSessionId).unwrap(), "fixture");
                    self.replies.lock().push(frame);
                    return Ok(response(202, &[], &[]));
                }
                _ => panic!("unexpected method"),
            };
            Ok(response(
                200,
                &[
                    ("content-type", "application/json"),
                    ("mcp-session-id", "fixture"),
                ],
                body.to_string().as_bytes(),
            ))
        })
    }
}

#[test]
fn streamable_listener_cancels_when_no_person_is_waiting() {
    let (peer, tasks) = (Arc::new(ListenPeer::default()), Arc::new(LocalTask));
    let transport =
        HttpMcp::new(peer.clone(), Arc::new(ManualClock::default())).with_spawner(tasks.clone());
    let connection = ready(transport.connect(&def("listen", "streamable_http"))).unwrap();
    assert!(tasks.step().is_pending());
    assert!(!peer.stopped.load(Ordering::SeqCst));
    assert_eq!(
        *peer.replies.lock(),
        [json!({"jsonrpc":"2.0","id":"person-1","result":{"action":"cancel"}})]
    );
    drop(connection);
    assert!(tasks.step().is_ready());
    assert!(peer.stopped.load(Ordering::SeqCst));
}

fn elicitation() -> Value {
    json!({
        "jsonrpc":"2.0","id":"person-1","method":"elicitation/create",
        "params":{"message":"One value","requestedSchema":{"type":"object"}}
    })
}

#[test]
fn a_stateful_call_resumes_an_id_only_event_without_reposting() {
    let peer = Arc::new(ListenPeer {
        resume: true,
        ..Default::default()
    });
    let clock = Arc::new(ManualClock::default());
    let transport = HttpMcp::new(peer.clone(), clock.clone());
    let connection = ready(transport.connect(&def("listen", "streamable_http"))).unwrap();
    let mut call = connection.call(McpMethod::CallTool, json!({"name":"fixture"}));
    let context = &mut Context::from_waker(Waker::noop());
    assert!(call.as_mut().poll(context).is_pending());
    assert_eq!(peer.calls.lock().len(), 1);
    clock.advance(24);
    assert!(call.as_mut().poll(context).is_pending());
    assert_eq!(peer.resume_gets.load(Ordering::SeqCst), 0);
    clock.advance(1);
    assert!(call.as_mut().poll(context).is_pending());
    assert_eq!(peer.resume_gets.load(Ordering::SeqCst), 1);
    clock.advance(25);
    assert_eq!(ready(call).unwrap()["content"], json!([]));
    assert_eq!(peer.calls.lock().len(), 1);
    assert_eq!(peer.resume_gets.load(Ordering::SeqCst), 2);
}

/// Make one call whose connection breaks after `cut`. Give each pause before its answer.
fn broken_call(cut: &'static str, refused_gets: u8) -> (Arc<ListenPeer>, Vec<u64>, bool) {
    let peer = Arc::new(ListenPeer {
        resume: true,
        cut: Some(cut),
        refused_gets,
        ..Default::default()
    });
    let clock = Arc::new(ManualClock::default());
    let transport = HttpMcp::new(peer.clone(), clock.clone());
    let connection = ready(transport.connect(&def("listen", "streamable_http"))).unwrap();
    let mut call = connection.call(McpMethod::CallTool, json!({"name":"fixture"}));
    let context = &mut Context::from_waker(Waker::noop());
    let mut pauses = Vec::new();
    let mut waited = 0;
    loop {
        let gets = peer.resume_gets.load(Ordering::SeqCst);
        if let Poll::Ready(answer) = call.as_mut().poll(context) {
            assert_eq!(peer.calls.lock().len(), 1, "The call ran twice.");
            return (peer, pauses, answer.is_ok());
        }
        if peer.resume_gets.load(Ordering::SeqCst) != gets {
            pauses.push(waited);
            waited = 0;
        }
        clock.advance(25);
        waited += 25;
    }
}

const CUT: &str = "id: call-2\nretry: 25\n\nid: call-3\ndata: {\"json";

#[test]
fn a_call_resumes_a_broken_stream_after_its_last_whole_event() {
    let (_, pauses, is_answered) = broken_call(CUT, 0);
    assert!(is_answered);
    assert_eq!(pauses, [25]);
}

#[test]
fn a_call_waits_longer_after_each_lost_connection_and_then_gives_up() {
    let (_, pauses, is_answered) = broken_call(CUT, 2);
    assert!(is_answered);
    assert_eq!(pauses, [25, 50]);
    let (peer, _, is_answered) = broken_call(CUT, u8::MAX);
    assert!(!is_answered);
    assert_eq!(peer.resume_gets.load(Ordering::SeqCst), 4);
}

#[test]
fn a_broken_stream_without_a_cursor_fails_the_call() {
    let (peer, _, is_answered) = broken_call("retry: 25\n\n", 0);
    assert!(!is_answered);
    assert_eq!(peer.resume_gets.load(Ordering::SeqCst), 0);
}

#[test]
fn a_listener_delivers_input_only_when_one_call_has_an_asker() {
    for count in [1, 2] {
        let peer = Arc::new(ListenPeer::default());
        let task = Arc::new(LocalTask);
        let transport =
            HttpMcp::new(peer.clone(), Arc::new(ManualClock::default())).with_spawner(task.clone());
        let connection = ready(transport.connect(&def("listen", "streamable_http"))).unwrap();
        let answers = Answers::default();
        let mut calls: Vec<_> = (0..count)
            .map(|_| {
                connection.call_with_input(
                    McpMethod::CallTool,
                    json!({"name":"fixture"}),
                    Some(&answers),
                )
            })
            .collect();
        let context = &mut Context::from_waker(Waker::noop());
        for call in &mut calls {
            assert!(call.as_mut().poll(context).is_pending());
        }
        assert!(task.step().is_pending());
        for call in &mut calls {
            assert!(call.as_mut().poll(context).is_pending());
        }
        assert_eq!(peer.replies.lock().len(), 1);
        assert_eq!(peer.replies.lock()[0]["id"], "person-1");
        if count == 1 {
            assert_eq!(answers.0.load(Ordering::SeqCst), 1);
            assert_eq!(peer.replies.lock()[0]["result"]["content"]["value"], "d");
        } else {
            assert_eq!(answers.0.load(Ordering::SeqCst), 0);
            assert_eq!(peer.replies.lock()[0]["result"]["action"], "cancel");
        }
        drop(calls);
        drop(connection);
        assert!(task.step().is_ready());
        assert!(peer.stopped.load(Ordering::SeqCst));
    }
}

#[test]
fn a_call_stream_delivers_input_to_its_own_asker() {
    let peer = Arc::new(ListenPeer {
        direct: true,
        ..Default::default()
    });
    let transport = HttpMcp::new(peer.clone(), Arc::new(ManualClock::default()));
    let connection = ready(transport.connect(&def("listen", "streamable_http"))).unwrap();
    let answers = Answers::default();
    let mut call = connection.call_with_input(
        McpMethod::CallTool,
        json!({"name":"fixture"}),
        Some(&answers),
    );
    assert!(
        call.as_mut()
            .poll(&mut Context::from_waker(Waker::noop()))
            .is_pending()
    );
    assert_eq!(answers.0.load(Ordering::SeqCst), 1);
    assert_eq!(peer.replies.lock()[0]["result"]["action"], "accept");
}

/// A server that wants DPoP proofs with its nonce and refuses `tools/call` for scope.
#[derive(Default)]
struct DpopPeer {
    seen: Lock<Vec<(String, String, String)>>,
}
impl HttpPort for DpopPeer {
    fn send(&self, r: HttpRequest) -> BoxFuture<'_, Result<HttpResponse, PortError>> {
        Box::pin(async move {
            let m: Value = serde_json::from_slice(&r.body).unwrap();
            let method = m["method"].as_str().unwrap().to_owned();
            let proof = r.headers.get(Header::Dpop).unwrap_or_default().to_owned();
            self.seen.lock().push((
                method.clone(),
                r.headers.get(Header::Authorization).unwrap().to_owned(),
                proof.clone(),
            ));
            if !proof.ends_with("|abc") {
                return Ok(response(
                    401,
                    &[
                        ("www-authenticate", "DPoP error=\"use_dpop_nonce\""),
                        ("dpop-nonce", "abc"),
                    ],
                    &[],
                ));
            }
            let result = match method.as_str() {
                "server/discover" => {
                    json!({"supportedVersions":["2026-07-28"],"capabilities":{"tools":{}}})
                }
                "tools/list" => json!({"tools":[{"name":"echo"}]}),
                _ => {
                    return Ok(response(
                        403,
                        &[(
                            "www-authenticate",
                            "Bearer error=\"insufficient_scope\", scope=\"files:write\"",
                        )],
                        &[],
                    ));
                }
            };
            let payload = json!({"jsonrpc":"2.0","id":m["id"],"result":result}).to_string();
            Ok(response(
                200,
                &[("content-type", "application/json")],
                payload.as_bytes(),
            ))
        })
    }
}

#[test]
fn a_bound_token_sends_a_proof_per_request_and_retries_once_for_the_nonce() {
    let peer = Arc::new(DpopPeer::default());
    let host = HttpMcp::new(peer.clone(), Arc::new(ManualClock::default()));
    let prover: vis_mcp::Prover =
        Arc::new(|method, url, nonce| Some(format!("{method}|{url}|{}", nonce.unwrap_or("-"))));
    let definition = def("mcp", "streamable_http");
    let c = ready(host.connect_bound(&definition, "tok", prover)).unwrap();
    assert_eq!(c.catalog().tools.len(), 1);
    let seen = peer.seen.lock().clone();
    let url = "http://127.0.0.1:19001/mcp";
    assert_eq!(
        seen[..3],
        [
            (
                "server/discover".into(),
                "DPoP tok".into(),
                format!("POST|{url}|-")
            ),
            (
                "server/discover".into(),
                "DPoP tok".into(),
                format!("POST|{url}|abc")
            ),
            (
                "tools/list".into(),
                "DPoP tok".into(),
                format!("POST|{url}|abc")
            ),
        ]
    );
    let refused =
        ready(c.call(McpMethod::CallTool, json!({"name":"echo","arguments":{}}))).unwrap_err();
    assert_eq!(
        refused.envelope()["error"]["message"],
        "MCP server refused the call: the sign-in does not grant the scope 'files:write'. Sign in again."
    );
    assert_eq!(refused.envelope()["error"]["upstream_status"], 403);
    let challenge = host.challenge(url).unwrap();
    assert_eq!(
        vis_mcp::challenge_param(&challenge, "scope").as_deref(),
        Some("files:write")
    );
    assert_eq!(
        vis_mcp::challenge_param(&challenge, "error").as_deref(),
        Some("insufficient_scope")
    );
}

#[test]
fn a_challenge_parameter_is_read_quoted_or_bare() {
    let read = vis_mcp::challenge_param;
    let header = "Bearer realm=\"x\", error=insufficient_scope,scope=\"a b\", xscope=no";
    for (header, key, expected) in [
        (header, "error", Some("insufficient_scope")),
        (header, "scope", Some("a b")),
        (header, "SCOPE", Some("a b")),
        ("Bearer xscope=no", "scope", None),
        (
            "Bearer resource_metadata=\"https://a.test/m\"",
            "resource_metadata",
            Some("https://a.test/m"),
        ),
    ] {
        assert_eq!(read(header, key).as_deref(), expected, "{header}, {key}");
    }
}

/// A server that asks `roots/list` (or for a model answer) in each call.
#[derive(Default)]
struct InputPeer {
    stateless: bool,
    asked: Value,
    capabilities: Lock<Vec<Value>>,
    methods: Lock<Vec<String>>,
    replies: Lock<Vec<Value>>,
}

impl HttpPort for InputPeer {
    fn send(&self, r: HttpRequest) -> BoxFuture<'_, Result<HttpResponse, PortError>> {
        Box::pin(async move {
            let frame: Value = serde_json::from_slice(&r.body).unwrap();
            let id = &frame["id"];
            let params = &frame["params"];
            let json = |body: Value| {
                response(
                    200,
                    &[
                        ("content-type", "application/json"),
                        ("mcp-session-id", "fixture"),
                    ],
                    body.to_string().as_bytes(),
                )
            };
            let Some(method) = frame["method"].as_str() else {
                self.replies.lock().push(frame.clone());
                return Ok(response(202, &[], &[]));
            };
            self.methods.lock().push(method.into());
            if self.stateless {
                self.capabilities
                    .lock()
                    .push(params["_meta"]["io.modelcontextprotocol/clientCapabilities"].clone());
            }
            let result = match method {
                "server/discover" if self.stateless => {
                    json!({"supportedVersions":["2026-07-28"],"capabilities":{}})
                }
                "server/discover" => {
                    return Ok(json(
                        json!({"jsonrpc":"2.0","id":id,"error":{"code":-32601,"message":"Method not found"}}),
                    ));
                }
                "initialize" => {
                    self.capabilities
                        .lock()
                        .push(params["capabilities"].clone());
                    json!({"protocolVersion":"2025-11-25","capabilities":{}})
                }
                "notifications/initialized" | "notifications/roots/list_changed" => {
                    return Ok(response(202, &[], &[]));
                }
                "tools/call" if self.stateless && params["inputResponses"].is_null() => {
                    json!({"resultType":"input_required","inputRequests":{"ask":self.asked}})
                }
                "tools/call" if self.stateless => {
                    self.replies
                        .lock()
                        .push(params["inputResponses"]["ask"].clone());
                    json!({"resultType":"complete","content":[]})
                }
                "tools/call" => {
                    let mut request = self.asked.clone();
                    request["jsonrpc"] = json!("2.0");
                    request["id"] = json!("ask-1");
                    if request["method"] == "sampling/createMessage" {
                        // The server waits for the answer of the person.
                        return Ok(HttpResponse {
                            status: 200,
                            headers: [(Header::ContentType, "text/event-stream".into())].into(),
                            chunks: Box::pin(OpenStream(Some(
                                format!("data: {request}\n\n").into_bytes(),
                            ))),
                            abort: Box::new(Stop),
                        });
                    }
                    let result = json!({"jsonrpc":"2.0","id":id,"result":{"content":[]}});
                    return Ok(response(
                        200,
                        &[("content-type", "text/event-stream")],
                        format!("data: {request}\n\ndata: {result}\n\n").as_bytes(),
                    ));
                }
                _ => panic!("unexpected method"),
            };
            Ok(json(json!({"jsonrpc":"2.0","id":id,"result":result})))
        })
    }
}

struct SessionInput {
    roots: Vec<Root>,
    sample: Option<Sampled>,
    sampled: Lock<Vec<Value>>,
}

impl SessionInput {
    fn new(sample: Option<Sampled>) -> Self {
        Self {
            roots: vec![Root {
                uri: "file:///work/app".into(),
                name: "app".into(),
            }],
            sample,
            sampled: Lock::default(),
        }
    }
}

impl vis_gateway_core::mcp::CallInput for SessionInput {
    fn form(&self, _: Value) -> vis_gateway_core::services::ApiFuture<'_, FormAnswer> {
        Box::pin(async { Ok(FormAnswer::Cancel) })
    }
    fn roots(&self) -> Option<Vec<Root>> {
        Some(self.roots.clone())
    }
    fn sample(&self, params: Value) -> vis_gateway_core::services::ApiFuture<'_, Option<Sampled>> {
        Box::pin(async move {
            self.sampled.lock().push(params);
            Ok(self.sample.clone())
        })
    }
}

fn input_definition(roots: Option<bool>, sampling: Option<bool>) -> Definition {
    let mut definition = def("mcp", "streamable_http");
    definition.spec.roots = roots;
    definition.spec.sampling = sampling;
    definition
}

#[test]
fn http_roots_answer_the_roots_of_the_calling_session() {
    for stateless in [false, true] {
        let peer = Arc::new(InputPeer {
            stateless,
            asked: json!({"method":"roots/list"}),
            ..InputPeer::default()
        });
        let host = HttpMcp::new(peer.clone(), Arc::new(ManualClock::default()));
        let conn = ready(host.connect(&input_definition(Some(true), None))).unwrap();
        let input = SessionInput::new(None);
        let result =
            ready(conn.call_with_input(McpMethod::CallTool, json!({"name":"x"}), Some(&input)));
        assert_eq!(result.unwrap()["content"], json!([]));
        assert!(
            peer.capabilities
                .lock()
                .iter()
                .all(|c| c["roots"] == json!({"listChanged":true}) && c.get("sampling").is_none())
        );
        let roots = json!({"roots":[{"uri":"file:///work/app","name":"app"}]});
        let reply = peer.replies.lock()[0].clone();
        if stateless {
            assert_eq!(reply, roots);
            assert!(
                !peer
                    .methods
                    .lock()
                    .iter()
                    .any(|m| m.starts_with("notifications/roots"))
            );
        } else {
            assert_eq!(reply, json!({"jsonrpc":"2.0","id":"ask-1","result":roots}));
            assert!(
                peer.methods
                    .lock()
                    .iter()
                    .any(|m| m == "notifications/roots/list_changed")
            );
        }
    }
}

#[test]
fn a_remote_server_gets_no_roots_unless_its_definition_asks() {
    for stateless in [false, true] {
        let peer = Arc::new(InputPeer {
            stateless,
            asked: json!({"method":"roots/list"}),
            ..InputPeer::default()
        });
        let host = HttpMcp::new(peer.clone(), Arc::new(ManualClock::default()));
        let conn = ready(host.connect(&input_definition(None, None))).unwrap();
        let input = SessionInput::new(None);
        let result =
            ready(conn.call_with_input(McpMethod::CallTool, json!({"name":"x"}), Some(&input)));
        assert!(
            peer.capabilities
                .lock()
                .iter()
                .all(|c| c.get("roots").is_none())
        );
        if stateless {
            assert_eq!(result.unwrap_err().envelope()["error"]["type"], "protocol");
        } else {
            assert_eq!(result.unwrap()["content"], json!([]));
            assert_eq!(peer.replies.lock()[0]["error"]["code"], -32601);
        }
    }
}

#[test]
fn sampling_goes_to_the_calling_turn_only_when_the_definition_asks() {
    let ask = json!({"method":"sampling/createMessage","params":{"messages":[{"role":"user","content":{"type":"text","text":"Hi"}}]}});
    let answer = json!({"role":"assistant","content":{"type":"text","text":"Hello"},"model":"fixture","stopReason":"endTurn"});
    for stateless in [false, true] {
        let sampled = Some(Sampled::new("fixture".into(), "Hello".into(), false));
        for (sampling, sample) in [(true, sampled.clone()), (true, None), (false, sampled)] {
            let peer = Arc::new(InputPeer {
                stateless,
                asked: ask.clone(),
                ..InputPeer::default()
            });
            let host = HttpMcp::new(peer.clone(), Arc::new(ManualClock::default()));
            let conn = ready(host.connect(&input_definition(None, Some(sampling)))).unwrap();
            let input = SessionInput::new(sample.clone());
            let mut call =
                conn.call_with_input(McpMethod::CallTool, json!({"name":"x"}), Some(&input));
            let result = match call.as_mut().poll(&mut Context::from_waker(Waker::noop())) {
                Poll::Ready(result) => result,
                Poll::Pending => Ok(Value::Null),
            };
            assert!(
                peer.capabilities
                    .lock()
                    .iter()
                    .all(|c| c.get("sampling").is_some() == sampling)
            );
            assert_eq!(input.sampled.lock().len(), usize::from(sampling));
            match (stateless, sampling, sample.is_some()) {
                (true, true, true) => {
                    assert_eq!(result.unwrap()["content"], json!([]));
                    assert_eq!(peer.replies.lock()[0], answer);
                }
                (true, true, false) => {
                    assert_eq!(
                        result.unwrap_err().envelope()["error"]["type"],
                        "input-refused"
                    );
                }
                (true, false, _) => {
                    assert_eq!(result.unwrap_err().envelope()["error"]["type"], "protocol");
                }
                (false, true, true) => {
                    assert_eq!(peer.replies.lock()[0]["result"], answer);
                }
                (false, true, false) => {
                    assert_eq!(peer.replies.lock()[0]["error"]["code"], -1);
                }
                (false, false, _) => {
                    assert_eq!(peer.replies.lock()[0]["error"]["code"], -32601);
                }
            }
        }
    }
}
