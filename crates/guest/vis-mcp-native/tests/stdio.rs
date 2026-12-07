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
use vis_core::{
    ApiError,
    mcp::Definition,
    ports::{LocalBoxFuture, Spawner},
    services::ApiFuture,
    testing::{InlineSpawner, ManualClock, ready},
};
use vis_mcp_native::stdio::{ChildPipe, Jail, StdioMcp};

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
