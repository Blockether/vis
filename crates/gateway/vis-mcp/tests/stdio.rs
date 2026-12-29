//! An explicit fixture process tests the pipe without a production jail.
use serde_json::{Value, json};
use std::{
    collections::VecDeque,
    io::{self, BufRead, Read, Write},
    process::{Child, ChildStdin, ChildStdout, Command, Stdio},
    sync::Arc,
    task::{Context, Poll, Waker},
};
use vis_codec::lock::Lock;
use vis_contract::{config::McpServer, mcp::McpMethod};
use vis_gateway_core::{
    ApiError,
    mcp::{Definition, FormAnswer, Root, Sampled},
    ports::{BoxFuture, Spawner},
    services::ApiFuture,
    testing::{InlineSpawner, ManualClock, block_on, ready},
};
use vis_mcp::stdio::{ChildPipe, Jail, StdioMcp};

fn fixture() -> McpServer {
    McpServer::read(&json!({"transport":"stdio","command":"fixture"})).unwrap()
}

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
    calls_and_the_listener_share_the_pipe_on_two_threads();
    roots_answer_the_roots_of_the_calling_session();
    roots_off_offers_no_roots();
    sampling_goes_to_the_calling_turn();
    for modern in [false, true] {
        check(modern);
    }
}

fn check(modern: bool) {
    let clock = Arc::new(ManualClock::default());
    let client = StdioMcp::new(Arc::new(Fixture(modern)), clock.clone());
    let server = ready(client.connect(Definition {
        name: "fixture".into(),
        managed: true,
        spec: fixture(),
    }))
    .unwrap();
    assert_eq!(server.catalog().tools[0]["name"], "echo");
    let mut call = server.call(
        McpMethod::CallTool,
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
        McpMethod::CallTool,
        json!({"name":"echo","arguments":{"text":"exit"}}),
    ));
    assert!(result.is_err());
    assert!(server.is_closed());
}

#[derive(Default)]
struct TaskPipe {
    replies: VecDeque<Vec<u8>>,
    methods: Arc<Lock<Vec<String>>>,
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
            self.methods.lock().push(method.into());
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
    let clock = Arc::new(ManualClock::default());
    let jail = Arc::new(TaskPipe::default());
    let client = StdioMcp::new(jail.clone(), clock.clone()).with_spawner(Arc::new(InlineSpawner));
    let peer = ready(client.connect(Definition {
        name: "fixture".into(),
        managed: true,
        spec: fixture(),
    }))
    .unwrap();
    let mut call = peer.call(McpMethod::CallTool, json!({"name":"fixture"}));
    let mut cx = Context::from_waker(Waker::noop());
    assert!(call.as_mut().poll(&mut cx).is_pending());
    clock.advance(100);
    assert!(call.as_mut().poll(&mut cx).is_pending());
    drop(call);
    assert_eq!(
        &*jail.methods.lock(),
        &["server/discover", "tools/call", "tasks/get", "tasks/cancel"]
    );
    assert!(!peer.is_closed());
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
struct IdlePeer {
    reads: Lock<VecDeque<Value>>,
    replies: Lock<Vec<Value>>,
}

impl IdlePeer {
    fn push(&self, frame: Value) {
        self.reads.lock().push_back(frame);
    }
}

struct IdlePipe(Arc<IdlePeer>);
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
                None => self.0.replies.lock().push(frame),
                _ => panic!("unexpected method"),
            }
            Ok(())
        })
    }

    fn read(&mut self) -> ApiFuture<'_, Option<Vec<u8>>> {
        Box::pin(std::future::poll_fn(|_| {
            let Some(frame) = self.0.reads.lock().pop_front() else {
                return Poll::Pending;
            };
            Poll::Ready(Ok(Some(format!("{frame}\n").into_bytes())))
        }))
    }
}

fn unsolicited_idle() {
    let (peer, tasks) = (Arc::new(IdlePeer::default()), Arc::new(LocalTask));
    let host = StdioMcp::new(
        Arc::new(IdlePipe(peer.clone())),
        Arc::new(ManualClock::default()),
    )
    .with_spawner(tasks.clone());
    let connection = ready(host.connect(Definition {
        name: "idle".into(),
        managed: true,
        spec: fixture(),
    }))
    .unwrap();
    assert!(tasks.step().is_pending());
    assert_eq!(
        *peer.replies.lock(),
        [json!({"jsonrpc":"2.0","id":"person-1","result":{"action":"cancel"}})]
    );
    assert!(!connection.is_closed());

    let mut call = connection.call(McpMethod::CallTool, json!({"name":"echo"}));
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

/// A legacy server that answers at once and wakes its reader.
#[derive(Default)]
struct Echo {
    replies: VecDeque<Value>,
    reader: Option<Waker>,
}

struct EchoPipe(Arc<Lock<Echo>>);
impl Jail for EchoPipe {
    fn open(&self, _: Definition) -> ApiFuture<'_, Box<dyn ChildPipe>> {
        Box::pin(async { Ok(Box::new(Self(self.0.clone())) as Box<dyn ChildPipe>) })
    }
}

impl ChildPipe for EchoPipe {
    fn write(&mut self, data: Vec<u8>) -> ApiFuture<'_, ()> {
        Box::pin(async move {
            let frame: Value = serde_json::from_slice(&data).unwrap();
            let mut reply = match frame["method"].as_str() {
                Some("server/discover") => {
                    json!({"error":{"code":-32601,"message":"Method not found"}})
                }
                Some("notifications/initialized") => return Ok(()),
                _ => json!({"result":{"capabilities":{}}}),
            };
            let mut echo = self.0.lock();
            reply["jsonrpc"] = json!("2.0");
            reply["id"] = frame["id"].clone();
            echo.replies.push_back(reply);
            let reader = echo.reader.take();
            drop(echo);
            if let Some(reader) = reader {
                reader.wake();
            }
            Ok(())
        })
    }

    fn read(&mut self) -> ApiFuture<'_, Option<Vec<u8>>> {
        Box::pin(std::future::poll_fn(|cx| {
            let mut echo = self.0.lock();
            let Some(frame) = echo.replies.pop_front() else {
                echo.reader = Some(cx.waker().clone());
                return Poll::Pending;
            };
            Poll::Ready(Ok(Some(format!("{frame}\n").into_bytes())))
        }))
    }
}

fn calls_and_the_listener_share_the_pipe_on_two_threads() {
    let host = StdioMcp::new(
        Arc::new(EchoPipe(Arc::default())),
        Arc::new(ManualClock::default()),
    )
    .with_spawner(Arc::new(LocalTask));
    let connection = ready(host.connect(Definition {
        name: "echo".into(),
        managed: true,
        spec: fixture(),
    }))
    .unwrap();
    std::thread::scope(|scope| {
        scope.spawn(move || {
            for _ in 0..20_000 {
                block_on(connection.call(McpMethod::CallTool, json!({"name":"echo"}))).unwrap();
            }
        });
        block_on(TASK.take().expect("listener task"));
    });
}

/// A legacy stdio server that asks `roots/list` in the middle of each call.
#[derive(Default)]
struct RootsPeer {
    reads: Lock<VecDeque<Value>>,
    capabilities: Lock<Value>,
    methods: Lock<Vec<String>>,
    replies: Lock<Vec<Value>>,
    pending: Lock<Option<Value>>,
    ask: Option<Value>,
}

struct RootsPipe(Arc<RootsPeer>);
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
            let mut reads = peer.reads.lock();
            match frame["method"].as_str() {
                Some(method) => peer.methods.lock().push(method.into()),
                None => {
                    peer.replies.lock().push(frame);
                    let call = peer.pending.lock().take().unwrap();
                    reads.push_back(json!({"jsonrpc":"2.0","id":call,"result":{"content":[]}}));
                    return Ok(());
                }
            }
            match frame["method"].as_str() {
                Some("server/discover") => reads.push_back(json!({"jsonrpc":"2.0","id":id,"error":{"code":-32601,"message":"Method not found"}})),
                Some("initialize") => {
                    *peer.capabilities.lock() = frame["params"]["capabilities"].clone();
                    reads.push_back(json!({"jsonrpc":"2.0","id":id,"result":{"capabilities":{}}}));
                }
                Some("notifications/initialized" | "notifications/roots/list_changed") => (),
                Some("tools/call") => {
                    *peer.pending.lock() = Some(id);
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
            let Some(frame) = self.0.reads.lock().pop_front() else {
                return Poll::Pending;
            };
            Poll::Ready(Ok(Some(format!("{frame}\n").into_bytes())))
        }))
    }
}

struct Roots(Vec<Root>);
impl vis_gateway_core::mcp::CallInput for Roots {
    fn form(&self, _: Value) -> ApiFuture<'_, FormAnswer> {
        Box::pin(async { Ok(FormAnswer::Cancel) })
    }
    fn sample(&self, params: Value) -> ApiFuture<'_, Option<Sampled>> {
        Box::pin(async move {
            assert_eq!(params["messages"][0]["content"]["text"], "Hi");
            Ok(Some(Sampled::new("fixture".into(), "Hello".into(), false)))
        })
    }
    fn roots(&self) -> Option<Vec<Root>> {
        Some(self.0.clone())
    }
}

fn root(uri: &str, name: &str) -> Vec<Root> {
    vec![Root {
        uri: uri.into(),
        name: name.into(),
    }]
}

fn roots_connection(
    peer: &Arc<RootsPeer>,
    clock: Arc<ManualClock>,
    spec: McpServer,
) -> Arc<dyn vis_gateway_core::mcp::Connection> {
    let host = StdioMcp::new(Arc::new(RootsPipe(peer.clone())), clock);
    ready(host.connect(Definition {
        name: "roots".into(),
        managed: true,
        spec,
    }))
    .unwrap()
}

fn roots_answer_the_roots_of_the_calling_session() {
    let peer = Arc::new(RootsPeer::default());
    let clock = Arc::new(ManualClock::default());
    let connection = roots_connection(&peer, clock.clone(), fixture());
    assert_eq!(
        peer.capabilities.lock()["roots"],
        json!({"listChanged":true})
    );
    assert!(peer.capabilities.lock().get("sampling").is_none());
    let first = root("file:///work/app", "app");
    let input = Roots(first.clone());
    let call =
        connection.call_with_input(McpMethod::CallTool, json!({"name":"echo"}), Some(&input));
    assert_eq!(ready(call).unwrap(), json!({"content":[]}));
    assert_eq!(
        *peer.replies.lock(),
        [json!({"jsonrpc":"2.0","id":"roots-1","result":{"roots":first}})]
    );
    // The same roots again: the server hears of no change.
    let call =
        connection.call_with_input(McpMethod::CallTool, json!({"name":"echo"}), Some(&input));
    assert_eq!(ready(call).unwrap(), json!({"content":[]}));
    // Other roots: the server that read the old list gets a short time to read it again.
    let second = root("file:///other", "other");
    let input = Roots(second.clone());
    let mut call =
        connection.call_with_input(McpMethod::CallTool, json!({"name":"echo"}), Some(&input));
    assert!(
        call.as_mut()
            .poll(&mut Context::from_waker(Waker::noop()))
            .is_pending()
    );
    clock.advance(500);
    assert_eq!(ready(call).unwrap(), json!({"content":[]}));
    assert_eq!(peer.replies.lock()[2]["result"]["roots"], json!(second));
    assert_eq!(
        *peer.methods.lock(),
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
    let peer = Arc::new(RootsPeer::default());
    let spec = McpServer {
        roots: Some(false),
        ..fixture()
    };
    let connection = roots_connection(&peer, Arc::new(ManualClock::default()), spec);
    assert!(peer.capabilities.lock().get("roots").is_none());
    let input = Roots(root("file:///work/app", "app"));
    let call =
        connection.call_with_input(McpMethod::CallTool, json!({"name":"echo"}), Some(&input));
    assert_eq!(ready(call).unwrap(), json!({"content":[]}));
    assert_eq!(
        *peer.replies.lock(),
        [
            json!({"jsonrpc":"2.0","id":"roots-1","error":{"code":-32601,"message":"Method not found: roots/list"}})
        ]
    );
    assert!(
        !peer
            .methods
            .lock()
            .iter()
            .any(|m| m == "notifications/roots/list_changed")
    );
}

fn sampling_goes_to_the_calling_turn() {
    let ask = json!({"method":"sampling/createMessage","params":{"messages":[{"role":"user","content":{"type":"text","text":"Hi"}}]}});
    for sampling in [true, false] {
        let peer = Arc::new(RootsPeer {
            ask: Some(ask.clone()),
            ..RootsPeer::default()
        });
        let spec = McpServer {
            sampling: Some(sampling),
            ..fixture()
        };
        let connection = roots_connection(&peer, Arc::new(ManualClock::default()), spec);
        assert_eq!(peer.capabilities.lock().get("sampling").is_some(), sampling);
        let input = Roots(vec![]);
        let call =
            connection.call_with_input(McpMethod::CallTool, json!({"name":"echo"}), Some(&input));
        assert_eq!(ready(call).unwrap(), json!({"content":[]}));
        let reply = peer.replies.lock()[0].clone();
        if sampling {
            assert_eq!(reply["result"]["content"]["text"], "Hello");
        } else {
            assert_eq!(reply["error"]["code"], -32601);
        }
    }
}
