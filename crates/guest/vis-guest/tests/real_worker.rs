#![cfg(unix)]

use serde_json::{Value, json};
use std::{
    env, fs,
    future::Future,
    io,
    path::{Path, PathBuf},
    process::{Child, Command, ExitStatus},
    sync::{
        Arc,
        atomic::{AtomicBool, AtomicU32, Ordering},
        mpsc,
    },
    task::{Context, Poll, Wake, Waker},
    thread,
    time::{Duration, Instant},
};
use vis_guest::native::{
    CallbackCancel, HostCalls, HostFailure, HostRequest, LaunchPurpose, LaunchStdio, Launcher,
    Package, PackageRuntime, StopScope, Target, WorkerProcess,
};
use vis_guest::{
    CallId, HostResult, Namespace,
    runtime::{self, Operation, Role, Runtime, ToolBinding},
};

struct Temp(PathBuf);
impl Temp {
    fn new() -> Self {
        // The socket spelling must fit even when TMPDIR is very long.
        let path = Path::new("/tmp").join(format!("vis-guest-test-{}", std::process::id()));
        use std::os::unix::fs::DirBuilderExt;
        fs::DirBuilder::new().mode(0o700).create(&path).unwrap();
        Self(path)
    }
}
impl Drop for Temp {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

/// The only unjailed launcher in this crate. The test owns its state directory.
struct TestLauncher(Arc<AtomicU32>, Arc<AtomicBool>);

impl Launcher for TestLauncher {
    fn spawn(
        &self,
        mut command: Command,
        _purpose: LaunchPurpose,
        stdio: LaunchStdio,
    ) -> io::Result<Box<dyn WorkerProcess>> {
        stdio.apply(&mut command);
        let child = command.spawn()?;
        self.0.store(child.id(), Ordering::Release);
        Ok(Box::new(ChildProcess {
            child,
            exited: self.1.clone(),
        }))
    }
}

#[derive(Debug)]
struct ChildProcess {
    child: Child,
    exited: Arc<AtomicBool>,
}

impl WorkerProcess for ChildProcess {
    fn id(&self) -> u32 {
        self.child.id()
    }
    fn try_wait(&mut self) -> io::Result<Option<ExitStatus>> {
        let status = self.child.try_wait()?;
        self.exited.store(status.is_some(), Ordering::Release);
        Ok(status)
    }
    fn capture_descendants(&mut self, _scope: StopScope) -> io::Result<()> {
        Ok(())
    }
    fn signal(&mut self, _scope: StopScope, force: bool) -> io::Result<()> {
        if self.exited.load(Ordering::Acquire) || self.try_wait()?.is_some() {
            return Ok(());
        }
        if force {
            return self.child.kill();
        }
        // SAFETY: this test owns the child and has not reaped it.
        if unsafe { libc::kill(self.id() as i32, libc::SIGTERM) } == 0 {
            Ok(())
        } else {
            Err(io::Error::last_os_error())
        }
    }
    fn wait(&mut self) -> io::Result<ExitStatus> {
        let status = self.child.wait()?;
        self.exited.store(true, Ordering::Release);
        Ok(status)
    }
}

struct Host(mpsc::SyncSender<()>);
impl HostCalls for Host {
    fn call(
        &self,
        request: HostRequest,
        _cancel: CallbackCancel,
    ) -> Result<HostResult, HostFailure> {
        assert_eq!(request.caller.0, "test-session");
        let args = request.arguments;
        let value = match (request.tool.as_str(), request.active_block.0.as_str()) {
            ("echo", "block") => json!(format!(
                "<{}>",
                args.kwargs.as_ref().unwrap()["text"].as_str().unwrap()
            )),
            ("ready", "spin") => {
                self.0.send(()).map_err(|_| HostFailure)?;
                Value::Null
            }
            _ => return Err(HostFailure),
        };
        Ok(HostResult::Value { value })
    }
}

#[test]
fn worker_pump_refuses_a_session_peer_before_spawn() {
    let root = env::temp_dir().join(format!("vis-guest-peer-{}", std::process::id()));
    fs::create_dir(&root).unwrap();
    let temp = Temp(root);
    let mut d =
        vis_testkit::load_fixture("runtime-package")["valid"]["Session role only"]["value"].clone();
    d["descriptor_version"] = json!(3);
    d.as_object_mut().unwrap().remove("protocol_version");
    d["protocols"] = json!({"session": 2});
    d["session"]["state"] = json!({"format_id": "fixture", "format_version": 1});
    fs::create_dir(temp.0.join("bin")).unwrap();
    fs::write(temp.0.join("bin/toy"), b"not an executable").unwrap();
    fs::write(temp.0.join("vis-runtime.json"), d.to_string()).unwrap();
    let package = Arc::new(Package::read_at(&temp.0, Target::host().unwrap()).unwrap());
    let descriptor = package.descriptor().clone();
    let (notify, _) = mpsc::sync_channel(1);
    let runtime = PackageRuntime::new(
        package,
        temp.0.clone(),
        temp.0.clone(),
        Arc::new(TestLauncher(Arc::default(), Arc::default())),
        Arc::new(Host(notify)),
        Namespace("test-session".into()),
    );
    let Err(fault) = wait(runtime.start(descriptor, Role::Session)) else {
        panic!("the worker pump accepted a session peer");
    };
    assert_eq!(fault.code, "runtime-protocol");
    assert_eq!(
        fault.message,
        "The native session worker protocol revision 2 is not supported by this pump."
    );
}

#[test]
fn real_session_package_reaps_the_worker_after_cancel_and_stop() {
    let Some(path) = env::var_os("VIS_TEST_SESSION_PACKAGE") else {
        eprintln!("Skip: set VIS_TEST_SESSION_PACKAGE to a native session package.");
        return;
    };
    let package = Arc::new(Package::read_at(Path::new(&path), Target::host().unwrap()).unwrap());
    let descriptor = package.descriptor().clone();
    let temp = Temp::new();
    let (notify, ready) = mpsc::sync_channel(1);
    let pid = Arc::new(AtomicU32::new(0));
    let reaped = Arc::new(AtomicBool::new(false));
    let runtime = PackageRuntime::new(
        package,
        temp.0.clone(),
        temp.0.clone(),
        Arc::new(TestLauncher(pid.clone(), reaped.clone())),
        Arc::new(Host(notify)),
        Namespace("test-session".into()),
    );
    let worker = wait(runtime.start(descriptor, Role::Session)).unwrap();
    wait(worker.hello(runtime::Hello {
        role: Role::Session,
        protocol_version: runtime::PROTOCOL_VERSION,
        limits: Default::default(),
    }))
    .unwrap();
    let run = |source: &str| {
        wait(worker.eval(runtime::Eval {
            block: "block".into(),
            source: source.into(),
            limits: Default::default(),
        }))
        .unwrap()
    };
    assert_eq!(run("print(1 + 1)").stdout, "2\n");
    assert!(run("answer = 42").stdout.is_empty());
    assert_eq!(run("print(answer)").stdout, "42\n");
    assert!(
        run("def failing_helper():\n    raise ValueError('bad')")
            .error
            .is_none()
    );
    let failed = run("print('before')\nfailing_helper()");
    assert_eq!(failed.stdout, "before\n");
    assert_eq!(
        failed.error.unwrap().message.lines().next(),
        Some("ValueError: bad")
    );
    let binding = |name: &str, parameters| ToolBinding {
        tool: name.into(),
        contract: runtime::Object::from_iter([("parameters".into(), parameters)]),
        summary: String::new(),
        public_contract: None,
    };
    wait(worker.request(Operation::BindTools {
        add: vec![
            binding("echo", json!([{"name":"text","required":true}])),
            binding("ready", json!([])),
        ],
        remove: vec![],
    }))
    .unwrap();
    assert_eq!(run("print(await echo('hi'))").stdout, "<hi>\n");
    let spinning = worker.eval(runtime::Eval {
        block: "spin".into(),
        source: "await ready()\nwhile True: pass".into(),
        limits: Default::default(),
    });
    ready.recv_timeout(Duration::from_secs(10)).unwrap();
    wait(worker.cancel(CallId("spin".into()))).unwrap();
    let result = wait(spinning).unwrap();
    assert!(result.error.is_some(), "{result:?}");
    assert_eq!(run("print(answer)").stdout, "42\n");
    wait(worker.stop()).unwrap();
    let deadline = Instant::now() + Duration::from_secs(5);
    while !reaped.load(Ordering::Acquire) {
        assert!(
            Instant::now() < deadline,
            "The process owner did not reap the worker"
        );
        thread::sleep(Duration::from_millis(10));
    }
    let pid = pid.load(Ordering::Acquire);
    assert_ne!(pid, 0);
    // SAFETY: waitpid with WNOHANG only inspects this test's known child ID.
    assert_eq!(
        unsafe { libc::waitpid(pid as i32, std::ptr::null_mut(), libc::WNOHANG) },
        -1
    );
    assert_eq!(
        io::Error::last_os_error().raw_os_error(),
        Some(libc::ECHILD)
    );
}

fn wait<T>(future: impl Future<Output = T>) -> T {
    wait_for(future, Duration::from_secs(30))
}

fn wait_for<T>(future: impl Future<Output = T>, timeout: Duration) -> T {
    struct TestWake(thread::Thread);
    impl Wake for TestWake {
        fn wake(self: Arc<Self>) {
            self.0.unpark();
        }
    }
    let mut future = std::pin::pin!(future);
    let waker = Waker::from(Arc::new(TestWake(thread::current())));
    let mut context = Context::from_waker(&waker);
    let deadline = Instant::now() + timeout;
    loop {
        if let Poll::Ready(value) = future.as_mut().poll(&mut context) {
            return value;
        }
        assert!(Instant::now() < deadline, "worker request timed out");
        thread::park_timeout(deadline.saturating_duration_since(Instant::now()));
    }
}

#[test]
#[ignore = "needs the bundled session worker and about 90 seconds of Council polling"]
fn council_watch_survives_more_than_4096_frames() {
    struct Watch(AtomicU32);
    impl HostCalls for Watch {
        fn call(&self, req: HostRequest, _: CallbackCancel) -> Result<HostResult, HostFailure> {
            let value = match req.tool.as_str() {
                "council.changed" => json!({"__vis_host_task__":{
                    "id":"watch", "name":"council.changed()", "restore_key":"ticket"}}),
                "session.council_task_operation" => {
                    let args = req.arguments.kwargs.ok_or(HostFailure)?;
                    let value = match args["operation"].as_str() {
                        Some("await") if self.0.fetch_add(1, Ordering::Relaxed) < 4100 => {
                            json!({"state":"running"})
                        }
                        Some("await") => json!({"state":"succeeded","value":"done"}),
                        Some("ack") => json!(true),
                        _ => return Err(HostFailure),
                    };
                    json!([value])
                }
                _ => return Err(HostFailure),
            };
            Ok(HostResult::Value { value })
        }
    }

    let path =
        env::var_os("VIS_TEST_SESSION_PACKAGE").expect("Set the session worker package path");
    let package = Arc::new(Package::read_at(Path::new(&path), Target::host().unwrap()).unwrap());
    let descriptor = package.descriptor().clone();
    let temp = Temp::new();
    let host = Arc::new(Watch(AtomicU32::new(0)));
    let runtime = PackageRuntime::new(
        package,
        temp.0.clone(),
        temp.0.clone(),
        Arc::new(TestLauncher(Arc::default(), Arc::default())),
        host.clone(),
        Namespace("test-session".into()),
    );
    let worker = wait(runtime.start(descriptor, Role::Session)).unwrap();
    wait(worker.hello(runtime::Hello {
        role: Role::Session,
        protocol_version: runtime::PROTOCOL_VERSION,
        limits: Default::default(),
    }))
    .unwrap();
    let binding = |name: &str, fields: &[&str]| ToolBinding {
        tool: name.into(),
        contract: runtime::Object::from_iter([(
            "parameters".into(),
            json!(
                fields
                    .iter()
                    .map(|field| json!({"name":field, "required":*field != "after"}))
                    .collect::<Vec<_>>()
            ),
        )]),
        summary: name.into(),
        public_contract: None,
    };
    wait(worker.request(Operation::BindTools {
        add: vec![
            binding("council.changed", &["after"]),
            binding("session.council_task_operation", &["operation", "requests"]),
        ],
        remove: vec![],
    }))
    .unwrap();
    let answer = wait_for(worker.eval(runtime::Eval {
        block: "watch".into(),
        source: "import asyncio\nawait asyncio.wait_for(council.changed(), timeout=900)\nprint('finished')".into(),
        limits: Default::default(),
    }), Duration::from_secs(180)).unwrap();
    assert!(answer.error.is_none(), "{:?}", answer.error);
    assert_eq!(answer.stdout, "finished\n");
    assert!(host.0.load(Ordering::Relaxed) > 4096);
    wait(worker.stop()).unwrap();
}
