//! An explicit fixture process tests the pipe without a production jail.
use serde_json::{Value, json};
use std::{
    cell::RefCell,
    collections::VecDeque,
    io::{self, BufRead, Read, Write},
    process::{Child, ChildStdin, ChildStdout, Command, Stdio},
    rc::Rc,
    task::{Context, Poll, Waker},
};
use vis_gateway_core::{
    ApiError,
    mcp::Definition,
    ports::{LocalBoxFuture, Spawner},
    services::ApiFuture,
    testing::{InlineSpawner, ManualClock, ready},
};
use vis_mcp::stdio::{ChildPipe, Jail, StdioMcp};

struct Fixture(bool);
impl Jail for Fixture {
    fn open(&self, _: Definition) -> ApiFuture<'_, Box<dyn ChildPipe>> {
        Box::pin(async {
            let mut child = Command::new(std::env::current_exe().map_err(io_error)?)
                .arg("--stdio-fixture")
                .arg(if self.0 { "modern" } else { "legacy" })
                .env_clear()
                .stdin(Stdio::piped())
                .stdout(Stdio::piped())
                .stderr(Stdio::null())
                .spawn()
                .map_err(io_error)?;
            let stdin = child.stdin.take().unwrap();
            let stdout = child.stdout.take().unwrap();
            Ok(Box::new(Pipe {
                child,
                stdin,
                stdout,
            }) as Box<dyn ChildPipe>)
        })
    }
}
struct Pipe {
    child: Child,
    stdin: ChildStdin,
    stdout: ChildStdout,
}
impl ChildPipe for Pipe {
    fn write(&mut self, frame: Vec<u8>) -> ApiFuture<'_, ()> {
        Box::pin(async move { self.stdin.write_all(&frame).map_err(io_error) })
    }
    fn read(&mut self) -> ApiFuture<'_, Option<Vec<u8>>> {
        Box::pin(async move {
            let mut bytes = [0; 19];
            let n = self.stdout.read(&mut bytes).map_err(io_error)?;
            Ok((n != 0).then(|| bytes[..n].to_vec()))
        })
    }
}
impl Drop for Pipe {
    fn drop(&mut self) {
        let _ = self.child.kill();
        let _ = self.child.wait();
    }
}
fn io_error(_: io::Error) -> ApiError {
    ApiError::new(500, "fixture-pipe", "Fixture pipe failed")
}

fn serve(modern: bool) -> io::Result<()> {
    let mut writer = io::stdout().lock();
    for input in io::stdin().lock().lines() {
        let m: Value = serde_json::from_str(&input?).map_err(io::Error::other)?;
        let method = m["method"].as_str().unwrap();
        if modern {
            assert_eq!(
                m["params"]["_meta"]["io.modelcontextprotocol/protocolVersion"],
                "2026-07-28"
            );
        } else if method == "server/discover" {
            writeln!(
                writer,
                "{}",
                json!({"jsonrpc":"2.0","id":m["id"],"error":{"code":-32601,"message":"Method not found"}})
            )?;
            writer.flush()?;
            continue;
        }
        let result = match method {
            "server/discover" if modern => {
                json!({"supportedVersions":["2026-07-28"],"capabilities":{"tools":{}}})
            }
            "initialize" if !modern => {
                json!({"protocolVersion":"2025-11-25","capabilities":{"tools":{}}})
            }
            "notifications/initialized" if !modern => continue,
            "tools/list" => json!({"tools":[{"name":"echo"}]}),
            "tools/call" => {
                if m["params"]["arguments"]["text"] == "exit" {
                    return Ok(());
                }
                if modern {
                    assert_eq!(m["params"]["arguments"]["text"], "hello");
                    json!({"resultType":"task","taskId":"local","status":"working","pollIntervalMs":100})
                } else {
                    json!({"content":[{"type":"text","text":m["params"]["arguments"]["text"]}]})
                }
            }
            "tasks/get" if modern => {
                assert_eq!(m["params"]["taskId"], "local");
                json!({"taskId":"local","status":"completed","result":{"content":[{"type":"text","text":"hello"}]}})
            }
            _ => panic!("unexpected method"),
        };
        writeln!(
            writer,
            "{}",
            json!({"jsonrpc":"2.0","id":m["id"],"result":result})
        )?;
        writer.flush()?;
    }
    Ok(())
}
fn main() {
    if std::env::args().nth(1).as_deref() == Some("--stdio-fixture") {
        serve(std::env::args().nth(2).as_deref() == Some("modern")).unwrap();
        return;
    }
    drop_during_poll();
    unsolicited_idle();
    roots_answer_the_roots_of_the_calling_session();
    roots_off_offers_no_roots();
    sampling_goes_to_the_calling_turn();
    for modern in [false, true] {
        check(modern);
    }
}

fn check(modern: bool) {
    let clock = Rc::new(ManualClock::default());
    let client = StdioMcp::new(Rc::new(Fixture(modern)), clock.clone());
    let server = ready(client.connect(Definition {
        name: "fixture".into(),
        managed: true,
        spec: json!({"transport":"stdio","command":"fixture"}),
    }))
    .unwrap();
    assert_eq!(server.catalog().tools[0]["name"], "echo");
    let mut call = server.call(
        "tools/call",
        json!({"name":"echo","arguments":{"text":"hello"}}),
    );
    if modern {
        assert!(
            call.as_mut()
                .poll(&mut Context::from_waker(Waker::noop()))
                .is_pending()
        );
        clock.advance(100);
    }
    let answer = ready(call).unwrap();
    assert_eq!(answer["content"][0]["text"], "hello");
    assert!(!server.is_closed());
    let result = ready(server.call(
        "tools/call",
        json!({"name":"echo","arguments":{"text":"exit"}}),
    ));
    assert!(result.is_err());
    assert!(server.is_closed());
}

#[derive(Default)]
struct TaskPipe {
    replies: VecDeque<Vec<u8>>,
    methods: Rc<RefCell<Vec<String>>>,
    late_id: Option<Value>,
}

impl Jail for TaskPipe {
    fn open(&self, _: Definition) -> ApiFuture<'_, Box<dyn ChildPipe>> {
        Box::pin(async move {
            Ok(Box::new(Self {
                methods: self.methods.clone(),
                ..Self::default()
            }) as Box<dyn ChildPipe>)
        })
    }
}

impl ChildPipe for TaskPipe {
    fn write(&mut self, frame: Vec<u8>) -> ApiFuture<'_, ()> {
        Box::pin(async move {
            let frame: Value = serde_json::from_slice(&frame).unwrap();
            let method = frame["method"].as_str().unwrap();
            self.methods.borrow_mut().push(method.into());
            let result = match method {
                "server/discover" => json!({"supportedVersions":["2026-07-28"],"capabilities":{}}),
                "tools/call" => {
                    json!({"resultType":"task","taskId":"local","status":"working","pollIntervalMs":100})
                }
                "tasks/get" => {
                    self.late_id = Some(frame["id"].clone());
                    return Ok(());
                }
                "tasks/cancel" => {
                    assert_eq!(frame["params"]["taskId"], "local");
                    let late = json!({"taskId":"local","status":"working"});
                    push_reply(&mut self.replies, self.late_id.take().unwrap(), late);
                    json!({"taskId":"local","status":"cancelled"})
                }
                _ => panic!("Unexpected fixture method: {method}"),
            };
            push_reply(&mut self.replies, frame["id"].clone(), result);
            Ok(())
        })
    }
    fn read(&mut self) -> ApiFuture<'_, Option<Vec<u8>>> {
        Box::pin(async move {
            if let Some(frame) = self.replies.pop_front() {
                Ok(Some(frame))
            } else {
                std::future::pending().await
            }
        })
    }
}

fn push_reply(replies: &mut VecDeque<Vec<u8>>, id: Value, result: Value) {
    let body = json!({"jsonrpc":"2.0","id":id,"result":result});
    replies.push_back(format!("{body}\n").into_bytes());
}

fn drop_during_poll() {
    let clock = Rc::new(ManualClock::default());
    let jail = Rc::new(TaskPipe::default());
    let client = StdioMcp::new(jail.clone(), clock.clone()).with_spawner(Rc::new(InlineSpawner));
    let peer = ready(client.connect(Definition {
        name: "fixture".into(),
        managed: true,
        spec: json!({"transport":"stdio","command":"fixture"}),
    }))
    .unwrap();
    let mut call = peer.call("tools/call", json!({"name":"fixture"}));
    let mut cx = Context::from_waker(Waker::noop());
    assert!(call.as_mut().poll(&mut cx).is_pending());
    clock.advance(100);
    assert!(call.as_mut().poll(&mut cx).is_pending());
    drop(call);
    assert_eq!(
        &*jail.methods.borrow(),
        &["server/discover", "tools/call", "tasks/get", "tasks/cancel"]
    );
    assert!(!peer.is_closed());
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
struct IdlePeer {
    reads: RefCell<VecDeque<Value>>,
    replies: RefCell<Vec<Value>>,
}

impl IdlePeer {
    fn push(&self, frame: Value) {
        self.reads.borrow_mut().push_back(frame);
    }
}

struct IdlePipe(Rc<IdlePeer>);
impl Jail for IdlePipe {
    fn open(&self, _: Definition) -> ApiFuture<'_, Box<dyn ChildPipe>> {
        Box::pin(async { Ok(Box::new(Self(self.0.clone())) as Box<dyn ChildPipe>) })
    }
}

impl ChildPipe for IdlePipe {
    fn write(&mut self, data: Vec<u8>) -> ApiFuture<'_, ()> {
        Box::pin(async move {
            let frame: Value = serde_json::from_slice(&data).unwrap();
            let id = &frame["id"];
            match frame["method"].as_str() {
                Some("server/discover") => self.0.push(json!({"jsonrpc":"2.0","id":id,"error":{"code":-32601,"message":"Method not found"}})),
                Some("initialize") => {
                    assert!(frame["params"]["capabilities"]["elicitation"]["form"].is_object());
                    self.0.push(json!({"jsonrpc":"2.0","id":id,"result":{"capabilities":{}}}));
                }
                Some("notifications/initialized") => self.0.push(json!({
                    "jsonrpc":"2.0","id":"person-1","method":"elicitation/create",
                    "params":{"message":"Which name?","requestedSchema":{"type":"object"}}
                })),
                Some("tools/call") => self.0.push(json!({"jsonrpc":"2.0","id":id,"result":{"content":[]}})),
                None => self.0.replies.borrow_mut().push(frame),
                _ => panic!("unexpected method"),
            }
            Ok(())
        })
    }

    fn read(&mut self) -> ApiFuture<'_, Option<Vec<u8>>> {
        Box::pin(std::future::poll_fn(|_| {
            let Some(frame) = self.0.reads.borrow_mut().pop_front() else {
                return Poll::Pending;
            };
            Poll::Ready(Ok(Some(format!("{frame}\n").into_bytes())))
        }))
    }
}

fn unsolicited_idle() {
    let (peer, tasks) = (Rc::new(IdlePeer::default()), Rc::new(LocalTask::default()));
    let host = StdioMcp::new(
        Rc::new(IdlePipe(peer.clone())),
        Rc::new(ManualClock::default()),
    )
    .with_spawner(tasks.clone());
    let connection = ready(host.connect(Definition {
        name: "idle".into(),
        managed: true,
        spec: json!({"transport":"stdio","command":"fixture"}),
    }))
    .unwrap();
    assert!(tasks.step().is_pending());
    assert_eq!(
        *peer.replies.borrow(),
        [json!({"jsonrpc":"2.0","id":"person-1","result":{"action":"cancel"}})]
    );
    assert!(!connection.is_closed());

    let mut call = connection.call("tools/call", json!({"name":"echo"}));
    assert!(
        call.as_mut()
            .poll(&mut Context::from_waker(Waker::noop()))
            .is_pending()
    );
    assert!(tasks.step().is_pending());
    assert_eq!(ready(call).unwrap(), json!({"content":[]}));
    assert!(tasks.step().is_pending());
    drop(connection);
    assert!(tasks.step().is_ready());
}

/// A legacy stdio server that asks `roots/list` in the middle of each call.
#[derive(Default)]
struct RootsPeer {
    reads: RefCell<VecDeque<Value>>,
    capabilities: RefCell<Value>,
    methods: RefCell<Vec<String>>,
    replies: RefCell<Vec<Value>>,
    pending: RefCell<Option<Value>>,
    ask: Option<Value>,
}

struct RootsPipe(Rc<RootsPeer>);
impl Jail for RootsPipe {
    fn open(&self, _: Definition) -> ApiFuture<'_, Box<dyn ChildPipe>> {
        Box::pin(async { Ok(Box::new(Self(self.0.clone())) as Box<dyn ChildPipe>) })
    }
}

impl ChildPipe for RootsPipe {
    fn write(&mut self, data: Vec<u8>) -> ApiFuture<'_, ()> {
        Box::pin(async move {
            let frame: Value = serde_json::from_slice(&data).unwrap();
            let id = frame["id"].clone();
            let peer = &self.0;
            let mut reads = peer.reads.borrow_mut();
            match frame["method"].as_str() {
                Some(method) => peer.methods.borrow_mut().push(method.into()),
                None => {
                    peer.replies.borrow_mut().push(frame);
                    let call = peer.pending.borrow_mut().take().unwrap();
                    reads.push_back(json!({"jsonrpc":"2.0","id":call,"result":{"content":[]}}));
                    return Ok(());
                }
            }
            match frame["method"].as_str() {
                Some("server/discover") => reads.push_back(json!({"jsonrpc":"2.0","id":id,"error":{"code":-32601,"message":"Method not found"}})),
                Some("initialize") => {
                    *peer.capabilities.borrow_mut() = frame["params"]["capabilities"].clone();
                    reads.push_back(json!({"jsonrpc":"2.0","id":id,"result":{"capabilities":{}}}));
                }
                Some("notifications/initialized" | "notifications/roots/list_changed") => (),
                Some("tools/call") => {
                    *peer.pending.borrow_mut() = Some(id);
                    let mut ask = peer.ask.clone().unwrap_or_else(|| json!({"method":"roots/list"}));
                    ask["jsonrpc"] = json!("2.0");
                    ask["id"] = json!("roots-1");
                    reads.push_back(ask);
                }
                _ => panic!("unexpected method"),
            }
            Ok(())
        })
    }

    fn read(&mut self) -> ApiFuture<'_, Option<Vec<u8>>> {
        Box::pin(std::future::poll_fn(|_| {
            let Some(frame) = self.0.reads.borrow_mut().pop_front() else {
                return Poll::Pending;
            };
            Poll::Ready(Ok(Some(format!("{frame}\n").into_bytes())))
        }))
    }
}

struct Roots(Vec<Value>);
impl vis_gateway_core::mcp::CallInput for Roots {
    fn form(&self, _: Value) -> ApiFuture<'_, Value> {
        Box::pin(async { Ok(json!({"action":"cancel"})) })
    }
    fn sample(&self, params: Value) -> ApiFuture<'_, Value> {
        Box::pin(async move {
            assert_eq!(params["messages"][0]["content"]["text"], "Hi");
            Ok(
                json!({"role":"assistant","content":{"type":"text","text":"Hello"},"model":"fixture","stopReason":"endTurn"}),
            )
        })
    }
    fn roots(&self) -> Option<Vec<Value>> {
        Some(self.0.clone())
    }
}

fn roots_connection(
    peer: &Rc<RootsPeer>,
    clock: Rc<ManualClock>,
    spec: Value,
) -> Rc<dyn vis_gateway_core::mcp::Connection> {
    let host = StdioMcp::new(Rc::new(RootsPipe(peer.clone())), clock);
    ready(host.connect(Definition {
        name: "roots".into(),
        managed: true,
        spec,
    }))
    .unwrap()
}

fn roots_answer_the_roots_of_the_calling_session() {
    let peer = Rc::new(RootsPeer::default());
    let clock = Rc::new(ManualClock::default());
    let connection = roots_connection(
        &peer,
        clock.clone(),
        json!({"transport":"stdio","command":"fixture"}),
    );
    assert_eq!(
        peer.capabilities.borrow()["roots"],
        json!({"listChanged":true})
    );
    assert!(peer.capabilities.borrow().get("sampling").is_none());
    let first = vec![json!({"uri":"file:///work/app","name":"app"})];
    let input = Roots(first.clone());
    let call = connection.call_with_input("tools/call", json!({"name":"echo"}), Some(&input));
    assert_eq!(ready(call).unwrap(), json!({"content":[]}));
    assert_eq!(
        *peer.replies.borrow(),
        [json!({"jsonrpc":"2.0","id":"roots-1","result":{"roots":first}})]
    );
    // The same roots again: the server hears of no change.
    let call = connection.call_with_input("tools/call", json!({"name":"echo"}), Some(&input));
    assert_eq!(ready(call).unwrap(), json!({"content":[]}));
    // Other roots: the server that read the old list gets a short time to read it again.
    let second = vec![json!({"uri":"file:///other","name":"other"})];
    let input = Roots(second.clone());
    let mut call = connection.call_with_input("tools/call", json!({"name":"echo"}), Some(&input));
    assert!(
        call.as_mut()
            .poll(&mut Context::from_waker(Waker::noop()))
            .is_pending()
    );
    clock.advance(500);
    assert_eq!(ready(call).unwrap(), json!({"content":[]}));
    assert_eq!(peer.replies.borrow()[2]["result"]["roots"], json!(second));
    assert_eq!(
        *peer.methods.borrow(),
        [
            "server/discover",
            "initialize",
            "notifications/initialized",
            "notifications/roots/list_changed",
            "tools/call",
            "tools/call",
            "notifications/roots/list_changed",
            "tools/call",
        ]
    );
}

fn roots_off_offers_no_roots() {
    let peer = Rc::new(RootsPeer::default());
    let spec = json!({"transport":"stdio","command":"fixture","roots":false});
    let connection = roots_connection(&peer, Rc::new(ManualClock::default()), spec);
    assert!(peer.capabilities.borrow().get("roots").is_none());
    let input = Roots(vec![json!({"uri":"file:///work/app","name":"app"})]);
    let call = connection.call_with_input("tools/call", json!({"name":"echo"}), Some(&input));
    assert_eq!(ready(call).unwrap(), json!({"content":[]}));
    assert_eq!(
        *peer.replies.borrow(),
        [
            json!({"jsonrpc":"2.0","id":"roots-1","error":{"code":-32601,"message":"Method not found: roots/list"}})
        ]
    );
    assert!(
        !peer
            .methods
            .borrow()
            .iter()
            .any(|m| m == "notifications/roots/list_changed")
    );
}

fn sampling_goes_to_the_calling_turn() {
    let ask = json!({"method":"sampling/createMessage","params":{"messages":[{"role":"user","content":{"type":"text","text":"Hi"}}]}});
    for sampling in [true, false] {
        let peer = Rc::new(RootsPeer {
            ask: Some(ask.clone()),
            ..RootsPeer::default()
        });
        let spec = json!({"transport":"stdio","command":"fixture","sampling":sampling});
        let connection = roots_connection(&peer, Rc::new(ManualClock::default()), spec);
        assert_eq!(
            peer.capabilities.borrow().get("sampling").is_some(),
            sampling
        );
        let input = Roots(vec![]);
        let call = connection.call_with_input("tools/call", json!({"name":"echo"}), Some(&input));
        assert_eq!(ready(call).unwrap(), json!({"content":[]}));
        let reply = peer.replies.borrow()[0].clone();
        if sampling {
            assert_eq!(reply["result"]["content"]["text"], "Hello");
        } else {
            assert_eq!(reply["error"]["code"], -32601);
        }
    }
}
