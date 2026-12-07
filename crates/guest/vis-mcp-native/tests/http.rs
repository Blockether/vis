use serde_json::{Value, json};
use std::{
    cell::{Cell, RefCell},
    collections::VecDeque,
    future::Future,
    pin::{Pin, pin},
    rc::Rc,
    task::{Context, Poll, Waker},
};
use vis_core::{
    mcp::Definition,
    ports::{LocalBoxFuture, Spawner},
    testing::{InlineSpawner, ManualClock, ready},
};
use vis_mcp_native::HttpMcp;
use vis_providers::ports::{
    Abort, ByteStream, Headers, HttpPort, HttpRequest, HttpResponse, LocalFuture, Method, PortError,
};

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
            .map(|(k, v)| (k.to_string(), v.to_string()))
            .collect::<Headers>(),
        chunks: Box::pin(Bytes(data.chunks(13).map(<[u8]>::to_vec).collect())),
        abort: Box::new(Stop),
    }
}

#[derive(Default)]
struct Peer {
    requests: RefCell<Vec<String>>,
    cursor: Cell<bool>,
}
impl HttpPort for Peer {
    fn send(&self, r: HttpRequest) -> LocalFuture<'_, Result<HttpResponse, PortError>> {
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
            self.requests.borrow_mut().push(method.into());
            if method == "server/discover" {
                assert_eq!(r.headers["mcp-method"], method);
                return Ok(response(200, &[("content-type", "application/json")],
                    json!({"jsonrpc":"2.0","id":m["id"],"error":{"code":-32601,"message":"Method not found"}}).to_string().as_bytes()));
            }
            if method == "initialize" {
                assert!(!r.headers.contains_key("mcp-protocol-version"));
                assert!(!r.headers.contains_key("mcp-session-id"));
            } else {
                assert_eq!(r.headers["mcp-session-id"], "example");
                assert_eq!(r.headers["mcp-protocol-version"], "2025-06-18");
            }
            let result = match method {
                "initialize" => json!({"protocolVersion":"2025-06-18","capabilities":{"tools":{}}}),
                "notifications/initialized" => return Ok(response(202, &[], &[])),
                "tools/list" => {
                    if self.cursor.replace(true) {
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
        spec: json!({"url":format!("http://127.0.0.1:19001/{path}"),"transport":transport}),
    }
}

#[test]
fn streamable_handshake_catalog_tool_call_and_bearer_refusal() {
    let peer = Rc::new(Peer::default());
    let host = HttpMcp::new(peer.clone(), Rc::new(ManualClock::default()));
    let c = ready(host.connect(&def("mcp", "streamable_http"))).unwrap();
    assert_eq!(c.catalog().tools.len(), 2);
    let result = ready(c.call(
        "tools/call",
        json!({"name":"echo","arguments":{"text":"hello"}}),
    ))
    .unwrap();
    assert_eq!(result["content"][0]["text"], "hello");
    assert_eq!(
        &peer.requests.borrow()[..2],
        ["server/discover", "initialize"]
    );
    assert_eq!(peer.requests.borrow().len(), 6);
    let auth = ready(host.connect(&def("auth", "streamable_http"))).unwrap();
    assert!(auth.catalog().needs_auth);
    assert!(auth.catalog().tools.is_empty());
}

#[derive(Default)]
struct TaskPeer {
    calls: RefCell<Vec<String>>,
    wrong_task: Cell<bool>,
}

impl HttpPort for TaskPeer {
    fn send(&self, request: HttpRequest) -> LocalFuture<'_, Result<HttpResponse, PortError>> {
        Box::pin(async move {
            let frame: Value = serde_json::from_slice(&request.body).unwrap();
            let method = frame["method"].as_str().unwrap();
            let params = &frame["params"];
            let meta = &params["_meta"];
            assert_eq!(request.headers["mcp-protocol-version"], "2026-07-28");
            assert_eq!(request.headers["mcp-method"], method);
            assert!(!request.headers.contains_key("mcp-session-id"));
            assert_eq!(
                meta["io.modelcontextprotocol/protocolVersion"],
                "2026-07-28"
            );
            assert_eq!(
                meta["io.modelcontextprotocol/clientCapabilities"]["extensions"]["io.modelcontextprotocol/tasks"],
                json!({})
            );
            assert_eq!(meta["io.modelcontextprotocol/clientInfo"]["name"], "vis");
            self.calls.borrow_mut().push(method.into());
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
                    assert_eq!(request.headers["mcp-name"], "=?base64?Y2Fmw6k=?=");
                    assert_eq!(request.headers["mcp-param-text"], "=?base64?IGhpIA==?=");
                    assert_eq!(request.headers["mcp-param-count"], "-2");
                    assert_eq!(request.headers["mcp-param-enabled"], "false");
                    assert!(!request.headers.contains_key("mcp-param-absent"));
                    assert_eq!(params["name"], "café");
                    json!({"resultType":"task","taskId":"fixture","status":"working","pollIntervalMs":1})
                }
                "tasks/get" => {
                    assert_eq!(params["taskId"], "fixture");
                    let id = if self.wrong_task.get() {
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
    let peer = Rc::new(TaskPeer::default());
    let clock = Rc::new(ManualClock::default());
    let host = HttpMcp::new(peer.clone(), clock.clone()).with_spawner(Rc::new(InlineSpawner));
    let conn = ready(host.connect(&def("mcp", "streamable_http"))).unwrap();
    assert_eq!(conn.catalog().tools.len(), 1);
    assert_eq!(conn.catalog().tools[0]["name"], "café");
    let mut context = Context::from_waker(Waker::noop());
    for wrong_task in [false, true] {
        peer.wrong_task.set(wrong_task);
        let mut call = pin!(conn.call(
            "tools/call",
            json!({"name":"café","arguments":{"settings":{"text":" hi ","count":-2,"enabled":false}}}),
        ));
        assert!(call.as_mut().poll(&mut context).is_pending());
        clock.advance(99);
        assert!(call.as_mut().poll(&mut context).is_pending());
        assert_eq!(peer.calls.borrow().last().unwrap(), "tools/call");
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
        assert_eq!(peer.calls.borrow().last().unwrap(), "tasks/get");
    }
    assert_eq!(&peer.calls.borrow()[..2], ["server/discover", "tools/list"]);
    assert!(
        !peer
            .calls
            .borrow()
            .iter()
            .any(|name| name == "tasks/cancel")
    );
    let mut pending = conn.call(
        "tools/call",
        json!({"name":"café","arguments":{"settings":{"text":" hi ","count":-2,"enabled":false}}}),
    );
    assert!(pending.as_mut().poll(&mut context).is_pending());
    drop(pending);
    assert_eq!(peer.calls.borrow().last().unwrap(), "tasks/cancel");
}

struct CrossOrigin(Cell<usize>);
impl HttpPort for CrossOrigin {
    fn send(&self, r: HttpRequest) -> LocalFuture<'_, Result<HttpResponse, PortError>> {
        Box::pin(async move {
            self.0.set(self.0.get() + 1);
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
    let peer = Rc::new(CrossOrigin(Cell::new(0)));
    let host = HttpMcp::new(peer.clone(), Rc::new(ManualClock::default()));
    let mut definition = def("mcp", "sse");
    definition.spec["headers"] = json!({"Authorization":"Bearer fixture-private"});
    assert!(ready(host.connect(&definition)).is_err());
    assert_eq!(peer.0.get(), 1);
}

struct FormPeer {
    calls: RefCell<Vec<String>>,
    task_mode: bool,
    asked: Value,
}

impl HttpPort for FormPeer {
    fn send(&self, r: HttpRequest) -> LocalFuture<'_, Result<HttpResponse, PortError>> {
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
                        .borrow()
                        .last()
                        .is_some_and(|s| s == "tasks/update") =>
                {
                    json!({"taskId":"job","status":"input_required","pollIntervalMs":100,"inputRequests":{"form":ask}})
                }
                "tasks/get" => json!({"taskId":"job","status":"completed","result":{"content":[]}}),
                _ => panic!("Unexpected MCP method: {method}"),
            };
            self.calls.borrow_mut().push(method.into());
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
struct Answers(Cell<usize>);

impl vis_core::mcp::CallInput for Answers {
    fn form(&self, params: Value) -> vis_core::services::ApiFuture<'_, Value> {
        Box::pin(async move {
            assert_eq!(params["message"], "One value");
            self.0.set(self.0.get() + 1);
            Ok(json!({"action":"accept","content":{"value":"d"},"fields":["value"]}))
        })
    }
}

#[test]
fn modern_forms_replay_request_state_and_answer_task_inputs_once() {
    for task_mode in [false, true] {
        let peer = Rc::new(FormPeer {
            calls: RefCell::default(),
            task_mode,
            asked: json!({"method":"elicitation/create","params":{"message":"One value","requestedSchema":{"type":"object"}}}),
        });
        let clock = Rc::new(ManualClock::default());
        let host = HttpMcp::new(peer.clone(), clock.clone());
        let conn = ready(host.connect(&def("mcp", "streamable_http"))).unwrap();
        let answers = Answers::default();
        let mut call = conn.call_with_input(
            "tools/call",
            json!({"name":"fixture","arguments":{"x":1}}),
            Some(&answers),
        );
        let mut context = Context::from_waker(Waker::noop());
        let result = if task_mode {
            assert!(call.as_mut().poll(&mut context).is_pending());
            assert_eq!(
                &*peer.calls.borrow(),
                &["server/discover", "tools/call", "tasks/update", "tasks/get"]
            );
            clock.advance(100);
            ready(call)
        } else {
            ready(call)
        }
        .unwrap();
        assert_eq!(result["content"], json!([]));
        assert_eq!(answers.0.get(), 1);
    }
}

#[test]
fn modern_server_cannot_open_an_undeclared_input() {
    let peer = Rc::new(FormPeer {
        calls: RefCell::default(),
        task_mode: false,
        asked: json!({"method":"sampling/createMessage","params":{"message":"One value"}}),
    });
    let host = HttpMcp::new(peer.clone(), Rc::new(ManualClock::default()));
    let conn = ready(host.connect(&def("mcp", "streamable_http"))).unwrap();
    let answers = Answers::default();
    let error =
        ready(conn.call_with_input("tools/call", json!({"name":"fixture"}), Some(&answers)))
            .unwrap_err();
    assert_eq!(error.envelope()["error"]["type"], "protocol");
    assert_eq!(answers.0.get(), 0);
    assert_eq!(&*peer.calls.borrow(), &["server/discover", "tools/call"]);
}

#[derive(Default)]
struct LocalTask(RefCell<Option<LocalBoxFuture<'static, ()>>>);
impl Spawner for LocalTask {
    fn spawn(&self, work: LocalBoxFuture<'static, ()>) {
        assert!(self.0.borrow_mut().replace(work).is_none());
    }
}
impl LocalTask {
    fn step(&self) -> Poll<()> {
        let mut task = self.0.borrow_mut();
        let result = task
            .as_mut()
            .expect("listener task")
            .as_mut()
            .poll(&mut Context::from_waker(Waker::noop()));
        if result.is_ready() {
            task.take();
        }
        result
    }
}

#[derive(Default)]
struct ListenPeer {
    replies: RefCell<Vec<Value>>,
    calls: RefCell<Vec<Value>>,
    stopped: Rc<Cell<bool>>,
    resume: bool,
    direct: bool,
    resume_gets: Cell<u8>,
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

struct WatchAbort(Rc<Cell<bool>>);
impl Abort for WatchAbort {
    fn abort(&self) {
        self.0.set(true);
    }
}

impl HttpPort for ListenPeer {
    fn send(&self, req: HttpRequest) -> LocalFuture<'_, Result<HttpResponse, PortError>> {
        Box::pin(async move {
            if req.method == Method::Get {
                assert_eq!(req.url, "http://127.0.0.1:19001/listen");
                assert_eq!(req.headers["mcp-session-id"], "fixture");
                assert_eq!(req.headers["mcp-protocol-version"], "2025-11-25");
                assert_eq!(req.headers["accept"], "text/event-stream");
                if self.resume {
                    let attempt = self.resume_gets.get();
                    self.resume_gets.set(attempt + 1);
                    assert_eq!(req.headers["last-event-id"], "call-2");
                    let events = if attempt == 0 {
                        "id: call-2\n\n".to_owned()
                    } else {
                        format!(
                            "data: {}\n\n",
                            json!({"jsonrpc":"2.0","id":self.calls.borrow()[0],"result":{"content":[]}})
                        )
                    };
                    return Ok(response(
                        200,
                        &[("content-type", "text/event-stream")],
                        events.as_bytes(),
                    ));
                }
                assert!(!req.headers.contains_key("last-event-id"));
                let request = elicitation();
                return Ok(HttpResponse {
                    status: 200,
                    headers: [("content-type".into(), "text/event-stream".into())].into(),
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
                    self.calls.borrow_mut().push(id.clone());
                    if self.resume {
                        return Ok(response(
                            200,
                            &[("content-type", "text/event-stream")],
                            b"id: call-2\nretry: 25\n\n",
                        ));
                    }
                    return Ok(HttpResponse {
                        status: 200,
                        headers: [("content-type".into(), "text/event-stream".into())].into(),
                        chunks: Box::pin(OpenStream(
                            self.direct
                                .then(|| format!("data: {}\n\n", elicitation()).into_bytes()),
                        )),
                        abort: Box::new(Stop),
                    });
                }
                None => {
                    assert_eq!(req.url, "http://127.0.0.1:19001/listen");
                    assert_eq!(req.headers["mcp-session-id"], "fixture");
                    self.replies.borrow_mut().push(frame);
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
    let (peer, tasks) = (
        Rc::new(ListenPeer::default()),
        Rc::new(LocalTask::default()),
    );
    let transport =
        HttpMcp::new(peer.clone(), Rc::new(ManualClock::default())).with_spawner(tasks.clone());
    let connection = ready(transport.connect(&def("listen", "streamable_http"))).unwrap();
    assert!(tasks.step().is_pending());
    assert!(!peer.stopped.get());
    assert_eq!(
        *peer.replies.borrow(),
        [json!({"jsonrpc":"2.0","id":"person-1","result":{"action":"cancel"}})]
    );
    drop(connection);
    assert!(tasks.step().is_ready());
    assert!(peer.stopped.get());
}

fn elicitation() -> Value {
    json!({
        "jsonrpc":"2.0","id":"person-1","method":"elicitation/create",
        "params":{"message":"One value","requestedSchema":{"type":"object"}}
    })
}

#[test]
fn a_stateful_call_resumes_an_id_only_event_without_reposting() {
    let peer = Rc::new(ListenPeer {
        resume: true,
        ..Default::default()
    });
    let clock = Rc::new(ManualClock::default());
    let transport = HttpMcp::new(peer.clone(), clock.clone());
    let connection = ready(transport.connect(&def("listen", "streamable_http"))).unwrap();
    let mut call = connection.call("tools/call", json!({"name":"fixture"}));
    let context = &mut Context::from_waker(Waker::noop());
    assert!(call.as_mut().poll(context).is_pending());
    assert_eq!(peer.calls.borrow().len(), 1);
    clock.advance(24);
    assert!(call.as_mut().poll(context).is_pending());
    assert_eq!(peer.resume_gets.get(), 0);
    clock.advance(1);
    assert!(call.as_mut().poll(context).is_pending());
    assert_eq!(peer.resume_gets.get(), 1);
    clock.advance(25);
    assert_eq!(ready(call).unwrap()["content"], json!([]));
    assert_eq!(peer.calls.borrow().len(), 1);
    assert_eq!(peer.resume_gets.get(), 2);
}

#[test]
fn a_listener_delivers_input_only_when_one_call_has_an_asker() {
    for count in [1, 2] {
        let peer = Rc::new(ListenPeer::default());
        let task = Rc::new(LocalTask::default());
        let transport =
            HttpMcp::new(peer.clone(), Rc::new(ManualClock::default())).with_spawner(task.clone());
        let connection = ready(transport.connect(&def("listen", "streamable_http"))).unwrap();
        let answers = Answers::default();
        let mut calls: Vec<_> = (0..count)
            .map(|_| {
                connection.call_with_input("tools/call", json!({"name":"fixture"}), Some(&answers))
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
        assert_eq!(peer.replies.borrow().len(), 1);
        assert_eq!(peer.replies.borrow()[0]["id"], "person-1");
        if count == 1 {
            assert_eq!(answers.0.get(), 1);
            assert_eq!(peer.replies.borrow()[0]["result"]["content"]["value"], "d");
        } else {
            assert_eq!(answers.0.get(), 0);
            assert_eq!(peer.replies.borrow()[0]["result"]["action"], "cancel");
        }
        drop(calls);
        drop(connection);
        assert!(task.step().is_ready());
        assert!(peer.stopped.get());
    }
}

#[test]
fn a_call_stream_delivers_input_to_its_own_asker() {
    let peer = Rc::new(ListenPeer {
        direct: true,
        ..Default::default()
    });
    let transport = HttpMcp::new(peer.clone(), Rc::new(ManualClock::default()));
    let connection = ready(transport.connect(&def("listen", "streamable_http"))).unwrap();
    let answers = Answers::default();
    let mut call =
        connection.call_with_input("tools/call", json!({"name":"fixture"}), Some(&answers));
    assert!(
        call.as_mut()
            .poll(&mut Context::from_waker(Waker::noop()))
            .is_pending()
    );
    assert_eq!(answers.0.get(), 1);
    assert_eq!(peer.replies.borrow()[0]["result"]["action"], "accept");
}
